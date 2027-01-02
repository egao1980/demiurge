;;;; Opens a space directory, shows it in this terminal, and lets one agent of this machine in.
;;;; It is here because no command does it yet (egao1980/demiurge#82).

(defpackage #:demiurge-tutorial
  (:use #:cl)
  (:shadow #:read)
  (:local-nicknames (#:models #:demiurge-tutorial/models)
                    (#:space #:demiurge/space)
                    (#:serve #:demiurge/serve)
                    (#:terminal #:demiurge/console/terminal)
                    (#:cap #:capability-protocol)
                    (#:json #:json-protocol)
                    (#:mcp #:mcp-protocol))
  (:export #:call-with-house #:call-with-visitors #:start #:visit))

(in-package #:demiurge-tutorial)

;;; The tools of the helper writer: the files in the directory papers of the space --------

(cap:defcapability :papers
    "The papers of the house."
  (:operation read ((name t)) :doc "The text of a paper." :effect-class '(:reads))
  (:operation save ((name t) (text t)) :doc "Save a text as a paper." :effect-class '(:writes)))

(defclass papers (papers-capability)
  ((directory :initarg :directory :reader papers-directory)))

(defun paper (papers name)
  "The file of the paper NAME, which is a plain file name and no way out of the directory."
  (unless (and (stringp name)
               (plusp (length name))
               (every (lambda (char) (or (alphanumericp char) (find char "-_."))) name)
               (char/= #\. (char name 0)))
    (error "~s is no name of a paper." name))
  (merge-pathnames name (papers-directory papers)))

(defmethod read ((papers papers) name &key)
  (uiop:read-file-string (paper papers name) :external-format :utf-8))

(defmethod save ((papers papers) name text &key)
  (let ((file (paper papers name)))
    (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
      (write-line text out))
    (format nil "saved ~a" name)))

;;; The space -----------------------------------------------------------------------------

(defun register-models (directory)
  (let ((catalogue (cap:make-capability-catalogue :name "papers")))
    (cap:register-capability
     catalogue (make-instance 'papers :directory (merge-pathnames "papers/" directory)))
    (demiurge:register-expert
     (demiurge:make-expert-domain
      :name "assistant"
      :ks-set (list (demiurge:make-agent-ks :name "assistant" :agent (models:assistant-agent)))))
    (demiurge:register-expert
     (demiurge:make-expert-domain
      :name "writer" :catalogue catalogue
      :ks-set (list (demiurge:make-agent-ks
                     :name "writer" :agent (models:writer-agent) :catalogue catalogue
                     :watch '(:errand) :prompt-key :errand :result-key :answer
                     :projection '(:sections (:repairs :calls))))))))

(defun house-directory (directory)
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (uiop:parse-native-namestring directory) (uiop:getcwd)))))
    (unless (uiop:file-exists-p (merge-pathnames "space.toml" directory))
      (error "There is no space.toml in ~a." (uiop:native-namestring directory)))
    directory))

(defun call-with-house (directory function)
  "Open the space in DIRECTORY, a text, call FUNCTION with it, and close it."
  (log-protocol:set-level :error)
  (let* ((directory (house-directory directory))
         (space nil))
    (register-models directory)
    (unwind-protect
         (progn
           (setf space (space:open-space (space:load-space directory)))
           (funcall function space))
      (when space (space:close-space space))
      (mapc #'demiurge:unregister-expert '("assistant" "writer")))))

;;; The way in for an agent ---------------------------------------------------------------

(defun visitor-file (directory)
  (merge-pathnames "visitor.json" directory))

(defun write-visitor-file (file url token)
  "The entry that MCP clients read: the address, and the token that means `visitor`."
  (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
    (write-line (json:encode
                 (mcp:json-object
                  "mcpServers"
                  (mcp:json-object
                   "house"
                   (mcp:json-object
                    "url" url
                    "headers" (mcp:json-object "Authorization" (format nil "Bearer ~a" token))))))
                out)))

(defun call-with-visitors (space function)
  "Call FUNCTION while the member visitor is let in, on this machine only. The address and a new
token are in the file visitor.json of the space meanwhile."
  (let ((file (visitor-file (space:space-directory space))))
    (multiple-value-bind (service token) (serve:serve-member space "visitor")
      (unwind-protect
           (progn
             (write-visitor-file file (serve:space-service-url service) token)
             (funcall function))
        (uiop:delete-file-if-exists file)
        (serve:stop-serving-spaces service)))))

(defun start (directory)
  "The space in DIRECTORY, in this terminal, as its owner. Ctrl+C ends it."
  (call-with-house directory
                   (lambda (space)
                     (call-with-visitors space
                                         (lambda ()
                                           (terminal:run-terminal-console space "owner"))))))
