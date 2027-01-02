(in-package #:demiurge/acp)

;;; A session: one person's conversation with the space, in an editor (docs/ACP-AGENT.md).

(defstruct prompt
  "A prompt under way. CANCELLED: the person, or the editor going away, ended it. What still runs
for it looks at this, and does nothing more."
  (cancelled nil))

(defclass session ()
  ((id :initarg :id :reader session-id)
   (agent :initarg :agent :reader session-agent)
   (conversation :initarg :conversation :reader session-conversation)
   (directory :initarg :directory :reader session-directory
              :documentation "The working directory the editor gave, a namestring.")
   (remote :initarg :remote :reader session-remote :documentation "The editor.")
   (connection :initarg :connection :reader session-connection)
   (mode :initform "ask" :accessor session-mode)
   (prompt :initform nil :accessor session-prompt :documentation "The PROMPT under way, or NIL.")
   (lock :initform (bt2:make-lock :name "acp session") :reader session-lock)
   (count :initform 0 :accessor session-count :documentation "Of the tool calls shown.")
   (needs :initform 0 :accessor session-needs
          :documentation "So many things waited for the person when they were last told.")
   (notices :initform '() :accessor session-notices
            :documentation "What the person is told with the next answer, texts.")
   (servers :initform '() :accessor session-servers
            :documentation "The MCP servers of the editor that a rule let in: (NAME . client).")
   (tools :initform '() :accessor session-tools))
  (:documentation "One member's conversation with the space."))

(defun session-space (session)
  (console:conversation-space (session-conversation session)))

(defun session-person (session)
  (console:conversation-person (session-conversation session)))

;;; What the editor is sent

(defun send (session update)
  (acp:acp-send-update (session-remote session) (session-id session) update))

(defun text (text)
  (acp:make-acp 'acp:text-content :text text))

(defun say (session control &rest arguments)
  "A paragraph of the answer."
  (send session (acp:make-acp 'acp:update-agent-message-chunk
                              :content (text (format nil "~?~2%" control arguments)))))

(defun next-call-id (session)
  (bt2:with-lock-held ((session-lock session))
    (format nil "call-~d" (incf (session-count session)))))

(defun texts-content (texts)
  "TEXTS as the content of a tool call."
  (mapcar (lambda (text) (acp:make-acp 'acp:content :content (text text))) texts))

(defun show-call (session id title kind status &key content locations)
  (send session (acp:make-acp 'acp:update-tool-call
                              :tool-call-id id :title title :kind kind :status status
                              :content (and content (coerce content 'vector))
                              :locations (and locations (coerce locations 'vector)))))

(defun end-call (session id status &optional texts)
  "TEXTS, when given, take the place of what the call showed."
  (send session (acp:make-acp 'acp:update-tool-call-update
                              :tool-call-id id :status status
                              :content (and texts (coerce (texts-content texts) 'vector)))))

(defun ask-person (session id title kind content &key locations (yes "Do it") (no "Cancel"))
  "Show TITLE and CONTENT and ask for a yes. Returns :YES, :NO or :CANCELLED. There is no answer
for more than this once, and one that was not offered is a no."
  (handler-case
      (let ((answer (acp:acp-ask-permission
                     (session-remote session) (session-id session)
                     (acp:make-acp 'acp:tool-call-update
                                   :tool-call-id id :title title :kind kind :status "pending"
                                   :content (coerce content 'vector)
                                   :locations (and locations (coerce locations 'vector)))
                     (list (list "yes" yes "allow_once") (list "no" no "reject_once")))))
        (case answer
          (:allow-once :yes)
          (:cancelled :cancelled)
          (t :no)))
    (acp:acp-error () :no)))

;;; Waiting for what takes its time

(defun given-up-p (session prompt)
  "Did the person cancel PROMPT, or has the editor gone away?"
  (or (prompt-cancelled prompt)
      (and (acp:acp-peer-gone-p (session-connection session))
           (setf (prompt-cancelled prompt) t))))

(defun await (session prompt function &key (meanwhile (constantly nil)) (patience 0))
  "What FUNCTION returns, called on a thread of its own, or :CANCELLED. An error in it goes on
here. MEANWHILE is called again and again, on this thread. After a cancel FUNCTION has PATIENCE
seconds to end; then it is left alone, and nobody takes what it returns."
  (let* ((lock (bt2:make-lock :name "acp await"))
         (output *standard-output*)
         (state :running) (value nil)
         (given-up nil))
    (flet ((end (new-state new-value)
             (bt2:with-lock-held (lock) (setf state new-state value new-value)))
           (state () (bt2:with-lock-held (lock) state)))
      (bt2:make-thread (lambda ()
                         (let ((*standard-output* output))
                           (handler-case (end :done (funcall function))
                             (error (condition) (end :failed condition)))))
                       :name "acp turn")
      (loop
        (case (state)
          (:done (return value))
          (:failed (error value)))
        (cond (given-up
               (when (> (get-internal-real-time) given-up) (return :cancelled)))
              ((given-up-p session prompt)
               (setf given-up (+ (get-internal-real-time)
                                 (* patience internal-time-units-per-second))))
              (t (funcall meanwhile)))
        (sleep 0.02)))))
