(in-package #:demiurge/acp/tests)

;;; A space with an assistant whose model is a script, and an editor that is one too: a client of
;;; acp-protocol (docs/ACP-AGENT.md). There is no Zed here and no model.

(defparameter *manifest*
  "[space]
name = \"~a\"
description = \"What to do with a failed build.\"

[[member]]
name = \"ada\"
kind = \"person\"
roles = [\"owner\"]

[[member]]
name = \"bob\"
kind = \"person\"
roles = [\"guest\"]

[[member]]
name = \"claude\"
kind = \"agent\"
roles = [\"agent\"]
~a
[[section]]
key = \"cause\"
schema = \"string\"

[[section]]
key = \"plan\"
schema = \"string\"

[[section]]
key = \"release\"
schema = \"string\"

[[section]]
key = \"salaries\"
schema = \"string\"

[[section]]
key = \"length\"

[[tool]]
catalogue = \"editor\"
grants = [\"read-file\", \"write-file\"]

[[tool]]
catalogue = \"mcp.docs\"

[[tool]]
catalogue = \"text\"

[[expert]]
name = \"counter\"
kind = \"function\"
roles = [\"expert\"]
function = \"acp-test-count\"
watch = [\"plan\"]
section = \"length\"

[[expert]]
name = \"assistant\"
kind = \"assistant\"
bundle = \"~a\"
roles = [\"assistant\"]

[policy]
rules = \"rules/space.policy\"
")

(defparameter *policy*
  "(defpolicy operator ()
  (permit :id owner :when (role owner))
  (permit :id manifest :action read :resource (:exact \"space/manifest\"))
  (permit :id guests-read :action read :resource \"cause\" :when (role guest))
  (permit :id agents-read :action read :when (role agent))
  (permit :id agents-write :action write :when (role agent))
  (permit :id assistant-reads :action read :when (role assistant))
  (forbid :id not-the-salaries :action read :resource \"salaries\" :when (role assistant))
  (permit :id assistant-plans :action write :resource \"plan\" :when (role assistant))
  (ask :id assistant-releases :action write :resource \"release\" :when (role assistant)
       :feedback \"A release goes to customers.\")
  (permit :id experts :when (role expert))
  ~a
  (default (forbid :id no-operator-rule :feedback \"No operator rule permits this.\")))
")

(defparameter *file-rules*
  "(permit :id assistant-files :action call :resource \"editor/*\" :when (role assistant))")

(defvar *model* (constantly "Nothing.")
  "What the scripted model does with the text it is shown: a text, or an LLM-RESPONSE.")
(defvar *shown* "" "The last text the model was shown.")
(defvar *offered* '() "The names of the tools the model was offered last.")

(defun scripted-model ()
  (llm:make-mock-llm-backend
   :handler (lambda (backend turns &key tools &allow-other-keys)
              (declare (ignore backend))
              (setf *shown* (format nil "~{~a~^~%~}"
                                    (mapcar (lambda (turn) (or (llm:turn-text turn) "")) turns))
                    *offered* (map 'list #'llm:llm-tool-name tools))
              (let ((answer (funcall *model* turns)))
                (if (stringp answer)
                    (llm:make-llm-response :parts (list (llm:make-llm-text-part :text answer)))
                    answer)))))

(defun answers (text)
  "The model answers TEXT, whatever it is asked."
  (setf *model* (constantly text)))

(defun table (&rest keys-and-values)
  (let ((table (make-hash-table :test #'equal)))
    (loop for (key value) on keys-and-values by #'cddr do (setf (gethash key table) value))
    table))

(defun tool-results (turns)
  "What the tools answered, when the last of TURNS has that."
  (loop for part in (llm:llm-turn-parts (first (last turns)))
        when (typep part 'llm:llm-tool-result-part)
          collect (princ-to-string (llm:llm-tool-result-part-content part))))

(defvar *results* '() "What the tools of the last USES answered to the model.")

(defun uses (tool arguments &optional (then "That is done."))
  "The model uses TOOL with ARGUMENTS, and then answers THEN."
  (setf *results* '()
        *model* (lambda (turns)
                  (let ((results (tool-results turns)))
                    (cond (results (setf *results* results) then)
                          (t (llm:make-llm-response
                              :finish-reason :tool-calls
                              :parts (list (llm:make-llm-tool-call-part
                                            :id "use-1" :name tool :arguments arguments)))))))))

(defun write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out)))

(defun fresh-name (prefix)
  (format nil "~a-~(~36r~)" prefix (random (expt 36 8) (make-random-state t))))

(defun call-with-directory (function)
  "Call FUNCTION with a directory that is empty, and gone afterwards."
  (let* ((name (fresh-name "demiurge-acp"))
         (directory (uiop:ensure-directory-pathname
                     (merge-pathnames name (uiop:temporary-directory)))))
    (ensure-directories-exist directory)
    (unwind-protect (funcall function (truename directory))
      (uiop:delete-directory-tree directory :validate (lambda (path) (search name (namestring path)))))))

(defun write-space (directory name bundle &key (rules "") (members ""))
  (write-text (merge-pathnames "space.toml" directory) (format nil *manifest* name members bundle))
  (write-text (merge-pathnames "rules/space.policy" directory) (format nil *policy* rules)))

(defun count-letters (plan)
  "The helper: with a tool whose calls are recorded."
  (values (space:space-call-tool (space:find-space *space-name*) "counter" "text/length"
                                 (list :text plan)
                                 (lambda (id) (declare (ignore id)) (length plan))
                                 :effects :pure)))

(defvar *space-name* nil)

(defun call-with-space (function &rest options)
  "Call FUNCTION with an open space."
  (call-with-directory
   (lambda (directory)
     (let* ((name (fresh-name "builds")) (bundle (fresh-name "model"))
            (earlier (list *space-name* *model* *shown*)))
       (space:register-expert-function "acp-test-count" 'count-letters)
       (demiurge:register-expert
        (demiurge:make-expert-domain
         :name bundle
         :ks-set (list (demiurge:make-agent-ks
                        :name (intern (string-upcase bundle) :keyword)
                        :agent (agent:make-ai-agent :name bundle :backend (scripted-model))))))
       (apply #'write-space directory name bundle options)
       ;; set and not bound: they are looked at on other threads
       (setf *space-name* name)
       (unwind-protect
            (let ((space (space:open-space (space:load-space directory))))
              (unwind-protect
                   (progn
                     (space:space-write space "ada" :cause "The tests run one by one.")
                     (space:space-write space "ada" :salaries "Ada gets seven.")
                     (funcall function space))
                (when (space:space-open-p space) (space:close-space space))))
         (demiurge:unregister-expert bundle)
         (setf *space-name* (first earlier) *model* (second earlier) *shown* (third earlier)))))))

(defmacro with-space ((space &rest options) &body body)
  `(call-with-space (lambda (,space) ,@body) ,@options))

;;; The editor

(defclass editor (acp:acp-client)
  ((agent :accessor editor-agent :documentation "The agent, as the editor sees it.")
   (session :initform nil :accessor editor-session)
   (reply :initform :yes :accessor editor-reply
          :documentation "What the person says when asked: :YES, :NO, :CANCELLED, or the id of an
option; or a function of the request that returns one of these.")
   (directory :initarg :directory :initform nil :accessor editor-directory)
   (files :initform (make-hash-table :test #'equal) :reader editor-files
          :documentation "What is open: absolute path -> text.")
   (updates :initform '() :accessor editor-updates)
   (requests :initform '() :accessor editor-requests)
   (asked-for :initform '() :accessor editor-asked-for :documentation "The paths it was asked for.")
   (on-update :initform (constantly nil) :accessor editor-on-update)))

(defmethod acp:acp-session-update ((editor editor) notification)
  (let ((update (acp:update notification)))
    (push update (editor-updates editor))
    (funcall (editor-on-update editor) update)))

(defmethod acp:acp-request-permission ((editor editor) request)
  (push request (editor-requests editor))
  (let ((reply (editor-reply editor)))
    (when (functionp reply) (setf reply (funcall reply request)))
    (acp:make-acp 'acp:request-permission-response
                  :outcome (if (eq :cancelled reply)
                               (acp:make-acp 'acp:cancelled-permission-outcome)
                               (acp:make-acp 'acp:selected-permission-outcome
                                             :option-id (string-downcase reply))))))

(defmethod acp:acp-read-text-file ((editor editor) request)
  (let ((path (acp:path request)))
    (push path (editor-asked-for editor))
    (acp:make-acp 'acp:read-text-file-response
                  :content (or (gethash path (editor-files editor))
                               (and (probe-file path) (uiop:read-file-string path))
                               (error 'acp:acp-resource-not-found :message "There is no such file.")))))

(defmethod acp:acp-write-text-file ((editor editor) request)
  (push (acp:path request) (editor-asked-for editor))
  (setf (gethash (acp:path request) (editor-files editor)) (acp:content request))
  (acp:make-acp 'acp:write-text-file-response))

(defun start (editor remote &key (files-p t))
  (setf (editor-agent editor) remote)
  (acp:acp-initialize remote
                      (acp:make-acp 'acp:initialize-request
                                    :protocol-version acp:+acp-protocol-version+
                                    :client-capabilities
                                    (acp:make-acp 'acp:client-capabilities
                                                  :fs (acp:make-acp 'acp:file-system-capabilities
                                                                    :read-text-file files-p
                                                                    :write-text-file files-p)))))

(defun open-session (editor &optional (servers '()))
  (setf (editor-session editor)
        (acp:session-id (acp:acp-new-session
                         (editor-agent editor)
                         (acp:make-acp 'acp:new-session-request
                                       :cwd (path:as-namestring (editor-directory editor))
                                       :mcp-servers (coerce servers 'vector))))))

(defun call-with-editor (function space &key (member "ada") (files-p t) servers)
  "Call FUNCTION with an editor that has a session with SPACE, in an empty directory."
  (call-with-directory
   (lambda (directory)
     (let ((editor (make-instance 'editor :directory directory))
           (agent (editor:make-space-agent space :member member)))
       (unwind-protect
            (progn (start editor (acp:make-acp-loopback agent editor) :files-p files-p)
                   (open-session editor servers)
                   (funcall function editor))
         (editor:end-sessions agent))))))

(defmacro with-editor ((editor space &rest options) &body body)
  `(call-with-editor (lambda (,editor) ,@body) ,space ,@options))

(defun ask (editor question &rest more)
  "The person sends QUESTION, with the content blocks MORE. Returns the stop reason. What was said
and asked before is forgotten."
  (setf (editor-updates editor) '()
        (editor-requests editor) '())
  (acp:stop-reason
   (acp:acp-prompt (editor-agent editor)
                   (acp:make-acp 'acp:prompt-request
                                 :session-id (editor-session editor)
                                 :prompt (coerce (cons (acp:make-acp 'acp:text-content :text question)
                                                       more)
                                                 'vector)))))

(defun cancel (editor)
  (acp:acp-cancel (editor-agent editor)
                  (acp:make-acp 'acp:cancel-notification :session-id (editor-session editor))))

(defun updates (editor type)
  (reverse (remove-if-not (lambda (update) (typep update type)) (editor-updates editor))))

(defun chunks (editor type)
  (format nil "~{~a~}" (mapcar (lambda (update) (acp:text (acp:content update)))
                                (updates editor type))))

(defun said (editor)
  "All of the answer."
  (chunks editor 'acp:update-agent-message-chunk))

(defun says-p (editor &rest words)
  (let ((said (said editor)))
    (or (every (lambda (word) (search word said)) words)
        (progn (format t "~&not said: ~s~%~a~%" words said) nil))))

(defun requests (editor)
  (reverse (editor-requests editor)))

(defun request-text (request)
  "The title and the texts of a permission request."
  (let ((call (acp:tool-call request)))
    (format nil "~a~%~{~a~%~}" (acp:title call)
            (loop for part across (acp:content call)
                  when (typep part 'acp:content)
                    collect (acp:text (acp:content part))))))

(defun request-diff (request)
  (find-if (lambda (part) (typep part 'acp:diff)) (acp:content (acp:tool-call request))))

(defun old-text (diff)
  "What the difference says is there, NIL for a new file."
  (and (slot-boundp diff 'acp:old-text) (acp:old-text diff)))

(defun statuses (editor)
  "The last status of each tool call shown, in order."
  (let ((calls '()))
    (dolist (update (reverse (editor-updates editor)))
      (when (typep update '(or acp:update-tool-call acp:update-tool-call-update))
        (let ((known (assoc (acp:tool-call-id update) calls :test #'equal)))
          (if known
              (setf (cdr known) (acp:status update))
              (push (cons (acp:tool-call-id update) (acp:status update)) calls)))))
    (mapcar #'cdr (reverse calls))))

(defun value (space key)
  (space:space-read space "ada" key))

(defun states (space)
  "What the record says became of the turns, oldest first."
  (mapcar (lambda (kept) (getf kept :state)) (demiurge:assistant-turns space)))

(defun until (predicate &optional (seconds 20))
  (loop repeat (* seconds 50)
        thereis (funcall predicate)
        do (sleep 0.02)))
