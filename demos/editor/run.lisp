;;;; A space in an editor, as text: a scripted editor on the other end of the real protocol, line
;;;; by line over a pair of pipes. From the repository root (README.md):
;;;;
;;;;   cl-repo ros run --load demos/editor/run.lisp --quit

;;; Compiler and load messages are not part of the transcript.
(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (handler-bind ((warning #'muffle-warning))
    (asdf:load-system "demiurge/acp")
    (load (merge-pathnames "script.lisp" *load-truename*))))

(defpackage #:demiurge/editor-demo/run
  (:use #:cl)
  (:local-nicknames (#:acp #:acp-protocol)
                    (#:stdio #:acp-backend-stdio)
                    (#:rpc #:rpc-backend-stdio)
                    (#:space #:demiurge/space)
                    (#:demo #:demiurge/editor-demo)
                    (#:path #:cl-stack-pathlib)
                    (#:bt2 #:bordeaux-threads-2)))

(in-package #:demiurge/editor-demo/run)

(defparameter *here* (uiop:pathname-directory-pathname *load-truename*))

(defvar *project* nil "The directory of the project that is open in the editor.")
(defvar *space* nil)

(defun without-place (text)
  "TEXT without the directory of this run, which is another one each time."
  (let* ((place (string-right-trim "/" (path:as-posix (path:ensure-path *project*))))
         (at (search place text)))
    (if at
        (without-place (format nil "~aPROJECT~a" (subseq text 0 at)
                               (subseq text (+ at (length place)))))
        text)))

(defun show (who control &rest arguments)
  (let ((lines (uiop:split-string (without-place (string-trim '(#\Newline #\Space)
                                                              (apply #'format nil control arguments)))
                                  :separator '(#\Newline))))
    (format t "  ~12a ~a~%~{~15@{ ~}~a~%~}" who (first lines)
            (loop for line in (rest lines) append (append (make-list 15 :initial-element "") (list line))))
    (finish-output)))

(defun step-title (number control &rest arguments)
  (format t "~%~d. ~?~2%" number control arguments))

;;; The editor

(defclass editor (acp:acp-client)
  ((agent :accessor editor-agent)
   (session :accessor editor-session)
   (answers :initform '() :accessor editor-answers
            :documentation "What the person clicks next: :YES or :NO, or a function of no arguments
that returns one of them.")
   (text :initform '() :accessor editor-text :documentation "Chunks that are not shown yet.")
   (files :initform (make-hash-table :test #'equal) :reader editor-files)))

(defun show-text (editor)
  (let ((text (format nil "~{~a~}" (reverse (shiftf (editor-text editor) '())))))
    (loop for paragraph in (remove "" (paragraphs text) :test #'string=)
          do (show "agent:" "~a" paragraph))))

(defun paragraphs (text)
  "TEXT cut where there is an empty line."
  (loop for start = 0 then (+ end 2)
        for end = (search (format nil "~2%") text :start2 start)
        collect (subseq text start end)
        while end))

(defmethod acp:acp-session-update ((editor editor) notification)
  (let ((update (acp:update notification)))
    (typecase update
      (acp:update-agent-message-chunk
       (push (acp:text (acp:content update)) (editor-text editor)))
      (acp:update-user-message-chunk
       (show-text editor)
       (show "[you said]" "~a" (acp:text (acp:content update))))
      (acp:update-tool-call
       (show-text editor)
       (unless (equal "pending" (acp:status update))
         (show "[tool]" "~a: ~a~{~%~a~}" (acp:title update) (acp:status update)
               (and (slot-boundp update 'acp:content) (content-texts (acp:content update))))))
      (acp:update-available-commands-update
       (show-text editor)))))

(defun content-texts (content)
  (loop for part across content
        when (typep part 'acp:content)
          collect (acp:text (acp:content part))
        when (typep part 'acp:diff)
          append (list (format nil "--- ~a" (acp:path part))
                       (format nil "-  ~a" (if (and (slot-boundp part 'acp:old-text) (acp:old-text part))
                                               (acp:old-text part)
                                               "(a new file)"))
                       (format nil "+  ~a" (acp:new-text part)))))

(defmethod acp:acp-request-permission ((editor editor) request)
  (show-text editor)
  (let ((call (acp:tool-call request))
        (answer (or (pop (editor-answers editor)) :no)))
    (show "[asks you]" "~a~{~%~a~}" (acp:title call) (content-texts (acp:content call)))
    (when (functionp answer) (setf answer (funcall answer)))
    (let ((option (find (string-downcase answer) (acp:options request)
                        :key #'acp:option-id :test #'string=)))
      (show "you:" "[~a]" (acp:name option))
      (acp:make-acp 'acp:request-permission-response
                    :outcome (acp:make-acp 'acp:selected-permission-outcome
                                           :option-id (acp:option-id option))))))

(defmethod acp:acp-read-text-file ((editor editor) request)
  (acp:make-acp 'acp:read-text-file-response
                :content (or (gethash (acp:path request) (editor-files editor))
                             (and (probe-file (acp:path request))
                                  (uiop:read-file-string (acp:path request)))
                             (error 'acp:acp-resource-not-found :message "There is no such file."))))

(defmethod acp:acp-write-text-file ((editor editor) request)
  (setf (gethash (acp:path request) (editor-files editor)) (acp:content request))
  (acp:make-acp 'acp:write-text-file-response))

(defun call-with-editor (function)
  "Call FUNCTION with an editor that has started the agent. Serving is as on standard input and
output, over pipes in this process."
  (multiple-value-bind (agent-in editor-out) (rpc:make-stdio-pipe)
    (multiple-value-bind (editor-in agent-out) (rpc:make-stdio-pipe)
      (let* ((editor (make-instance 'editor))
             (space *space*)
             (serving (bt2:make-thread
                       (lambda ()
                         (demiurge/acp:serve-space-acp space :member "owner"
                                                             :input agent-in :output agent-out)))))
        (multiple-value-bind (connection remote) (stdio:connect-acp-streams editor editor-in editor-out)
          (setf (editor-agent editor) remote)
          (acp:acp-initialize
           remote (acp:make-acp 'acp:initialize-request
                                :protocol-version acp:+acp-protocol-version+
                                :client-capabilities
                                (acp:make-acp 'acp:client-capabilities
                                              :fs (acp:make-acp 'acp:file-system-capabilities
                                                                :read-text-file t :write-text-file t))))
          (unwind-protect (funcall function editor)
            (stdio:close-acp-connection connection)
            (bt2:join-thread serving)))))))

(defun open-session (editor)
  (setf (editor-session editor)
        (acp:session-id (acp:acp-new-session
                         (editor-agent editor)
                         (acp:make-acp 'acp:new-session-request
                                       :cwd (path:as-namestring *project*) :mcp-servers #())))))

(defun ask (editor question &rest answers)
  (setf (editor-answers editor) answers)
  (show "you:" "~a" question)
  (let ((reason (acp:stop-reason
                 (acp:acp-prompt (editor-agent editor)
                                 (acp:make-acp 'acp:prompt-request
                                               :session-id (editor-session editor)
                                               :prompt (vector (acp:make-acp 'acp:text-content
                                                                             :text question)))))))
    (show-text editor)
    (unless (equal "end_turn" reason) (show "[ended]" "~a" reason))))

;;; The space

(defun call-with-directory (function)
  (let* ((name (format nil "demiurge-editor-demo-~36r" (random (expt 36 6) (make-random-state t))))
         (directory (uiop:ensure-directory-pathname (merge-pathnames name (uiop:temporary-directory)))))
    (ensure-directories-exist directory)
    (unwind-protect (funcall function (truename directory))
      (uiop:delete-directory-tree directory
                                  :validate (lambda (path) (search name (namestring path)))))))

(defun copy-space (from to)
  (dolist (file '("space.toml" "rules/space.policy" "rules/triage.dl"))
    (ensure-directories-exist (merge-pathnames file to))
    (uiop:copy-file (merge-pathnames file from) (merge-pathnames file to))))

(defun write-file (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :external-format :utf-8)
    (write-string text out)))

(defun answer-in-the-console ()
  "The owner allows the request that waits, in the console: another program of theirs."
  (let ((space *space*))
    (bt2:make-thread
     (lambda ()
       (loop repeat 200
             for request = (first (space:space-approvals space "owner"))
             do (when request
                  (sleep 0.5)
                  (show "[console]" "owner allows request ~d" (getf request :id))
                  (return (space:answer-approval space "owner" (getf request :id) :approve)))
                (sleep 0.05))))))

(defun story ()
  (let ((session nil))
    (call-with-editor
     (lambda (editor)
       (setf session (open-session editor))
       (step-title 1 "A question. The answer says what is behind it")
       (ask editor "Why did the builds fail?")
       (step-title 2 "A change is asked about, and is done after the yes")
       (ask editor "Make a plan." :yes)
       (step-title 3 "A yes is for what was shown. claude changes the plan before the owner says yes")
       (ask editor "Make a plan again."
            (lambda ()
              (space:space-write *space* "claude" :plan "Ask the people who wrote ci-7 first.")
              (show "[meanwhile]" "claude writes the plan")
              :yes)
            :no)
       (step-title 4 "What is for a person is not done from here, typed or said by the model")
       (ask editor "/approve-request 1")
       (ask editor "Allow it for me.")
       (step-title 5 "A rule asks about releases. The yes in the editor is not enough")
       (let ((console (answer-in-the-console)))
         (ask editor "Write the release note." :yes)
         (bt2:join-thread console))
       (step-title 6 "Files go through the editor")
       (ask editor "What do my notes say?")
       (ask editor "Write the changelog." :yes)
       (show "[on disk]" "CHANGELOG.md is ~:[not there: the editor has it~;there~]"
             (probe-file (merge-pathnames "CHANGELOG.md" *project*)))
       (ask editor "And the secret next to the project?")
       (step-title 7 "A cancel ends the turn")
       (ask editor "Make a plan once more."
            (lambda ()
              (acp:acp-cancel (editor-agent editor)
                              (acp:make-acp 'acp:cancel-notification
                                            :session-id (editor-session editor)))
              (show "you:" "(stop)")
              :yes))
       (show "[plan]" "~a" (space:space-read *space* "owner" :plan))))
    (step-title 8 "The editor is closed and opened again. The conversation is in the record of the space")
    (call-with-editor
     (lambda (editor)
       (setf (editor-session editor) session)
       (acp:acp-load-session (editor-agent editor)
                             (acp:make-acp 'acp:load-session-request
                                           :session-id session :mcp-servers #()
                                           :cwd (path:as-namestring *project*)))
       (show-text editor)
       (ask editor "What did we do?")))))

(defun run ()
  (demo:register-model)
  (format t "An editor as a way into the space `builds`. The editor and the model are scripts.~%")
  (call-with-directory
   (lambda (directory)
     (let ((*project* (merge-pathnames "project/" directory))
           (*space* (progn (copy-space (merge-pathnames "builds/" *here*)
                                       (merge-pathnames "space/" directory))
                           (space:open-space (space:load-space (merge-pathnames "space/" directory))))))
       (write-file (merge-pathnames "notes.txt" *project*) "ci-7 has been red since Monday.")
       (write-file (merge-pathnames "secret.txt" directory) "A password.")
       (unwind-protect
            (progn
              (space:space-write *space* "owner" :incidents '((:build "ci-6" :kind "timeout")
                                                              (:build "ci-7" :kind "oom")))
              (space:run-space *space*)
              (story))
         (space:close-space *space*))))))

(run)
