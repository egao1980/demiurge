(in-package #:demiurge/acp)

;;; The agent: what the editor asks for, and a prompt from the question to the last word
;;; (docs/ACP-AGENT.md, section 3).

(defparameter *version* (asdf:component-version (asdf:find-system "demiurge/acp"))
  "Read when this is loaded: a dumped program has no .asd to ask.")

(defparameter *modes*
  '(("ask" "Ask" "One answer for each prompt. The helpers of the space work when you let them, in the console.")
    ("work" "Work" "After your yes to a change the helpers work until nothing is left.")))

(defclass space-agent (acp:acp-agent)
  ((space :initarg :space :reader agent-space)
   (member :initarg :member :reader agent-member)
   (sessions :initform (make-hash-table :test #'equal) :reader agent-sessions)
   (lock :initform (bt2:make-lock :name "acp sessions") :reader agent-lock))
  (:documentation "See MAKE-SPACE-AGENT."))

(defun make-space-agent (space &key (member "local"))
  "The open SPACE as an ACP-PROTOCOL:ACP-AGENT for one editor, whose person is MEMBER: who makes
the agent says who that is, and nothing that the editor sends changes it. Another kind of member
signals DEMIURGE/CONSOLE:NOT-A-PERSON. END-SESSIONS when the editor is gone."
  (console:make-conversation space member "")
  (make-instance 'space-agent :space space :member member))

(defun session-named (agent id)
  (or (bt2:with-lock-held ((agent-lock agent)) (gethash id (agent-sessions agent)))
      (error 'acp:acp-resource-not-found :message "There is no such session.")))

(defun end-session (session)
  (let ((prompt (session-prompt session)))
    (when prompt (setf (prompt-cancelled prompt) t)))
  (close-servers session))

(defun end-sessions (agent)
  "The editor of AGENT is gone: no session goes on."
  (let ((sessions (bt2:with-lock-held ((agent-lock agent))
                    (prog1 (loop for session being the hash-values of (agent-sessions agent)
                                 collect session)
                      (clrhash (agent-sessions agent))))))
    (mapc #'end-session sessions)))

(defmethod acp:acp-initialize ((agent space-agent) request)
  (declare (ignore request))
  (acp:make-acp 'acp:initialize-response
                :agent-info (acp:make-acp 'acp:implementation :name "demiurge" :title "Demiurge"
                                                              :version *version*)
                :agent-capabilities
                (acp:make-acp 'acp:agent-capabilities
                              :load-session t
                              :prompt-capabilities (acp:make-acp 'acp:prompt-capabilities
                                                                 :embedded-context t))
                :auth-methods #()))

(defun open-session (agent id directory servers)
  "The session ID at work in DIRECTORY, as the editor says it. An earlier one of that name ends."
  (unless (and (stringp directory) (path:absolute-p directory) (path:directory-p directory))
    (error 'acp:acp-invalid-params :message "cwd has to be the absolute path of a directory."))
  (let ((session (make-instance 'session
                                :id id :agent agent :directory directory
                                :conversation (console:make-conversation
                                               (agent-space agent) (agent-member agent) id)
                                :remote acp:*acp-remote* :connection acp:*acp-connection*)))
    (connect-servers session (coerce servers 'vector))
    (let ((earlier (bt2:with-lock-held ((agent-lock agent))
                     (shiftf (gethash id (agent-sessions agent)) session))))
      (when earlier (end-session earlier)))
    session))

(defun mode-state (session)
  (acp:make-acp 'acp:session-mode-state
                :current-mode-id (session-mode session)
                :available-modes
                (coerce (loop for (id name description) in *modes*
                              collect (acp:make-acp 'acp:session-mode :id id :name name
                                                                      :description description))
                        'vector)))

(defun send-commands (session)
  (send session
        (acp:make-acp 'acp:update-available-commands-update
                      :available-commands
                      (coerce
                       (loop for (name what arguments)
                               in (console:conversation-commands (session-conversation session))
                             collect (acp:make-acp
                                      'acp:available-command :name name :description what
                                      :input (and (string/= "" arguments)
                                                  (acp:make-acp 'acp:unstructured-command-input
                                                                :hint arguments))))
                       'vector))))

(defun send-commands-later (session)
  "The editor learns of the session from the answer to the request under way."
  (acp:acp-after-answer (session-connection session) (lambda () (send-commands session))))

(defmethod acp:acp-new-session ((agent space-agent) request)
  (let ((session (open-session agent (format nil "demiurge-~(~36r~)" (random (expt 36 16) (make-random-state t)))
                               (acp:cwd request) (acp:mcp-servers request))))
    (send-commands-later session)
    (acp:make-acp 'acp:new-session-response :session-id (session-id session)
                                            :modes (mode-state session))))

(defmethod acp:acp-load-session ((agent space-agent) request)
  (let* ((id (acp:session-id request))
         (record (console:conversation-record
                  (console:make-conversation (agent-space agent) (agent-member agent) id))))
    (unless record
      (error 'acp:acp-resource-not-found :message "There is no such session."))
    (let ((session (open-session agent id (acp:cwd request) (acp:mcp-servers request))))
      (loop for exchange in record
            do (send session (acp:make-acp 'acp:update-user-message-chunk
                                           :content (text (getf exchange :question))))
               (say session "~a" (getf exchange :answer))
               (loop for outcome in (getf exchange :outcomes)
                     do (say session "~a" outcome)))
      (send-commands-later session)
      (acp:make-acp 'acp:load-session-response :modes (mode-state session)))))

(defmethod acp:acp-set-session-mode ((agent space-agent) request)
  (let ((session (session-named agent (acp:session-id request))))
    (unless (assoc (acp:mode-id request) *modes* :test #'equal)
      (error 'acp:acp-invalid-params :message "There is no such mode."))
    (setf (session-mode session) (acp:mode-id request))
    (acp:make-acp 'acp:set-session-mode-response)))

(defmethod acp:acp-cancel ((agent space-agent) notification)
  (let* ((session (session-named agent (acp:session-id notification)))
         (prompt (session-prompt session)))
    (when prompt (setf (prompt-cancelled prompt) t))))

;;; A prompt

(defmethod acp:acp-prompt ((agent space-agent) request)
  (let ((session (session-named agent (acp:session-id request)))
        (prompt (make-prompt)))
    (bt2:with-lock-held ((session-lock session))
      (when (session-prompt session)
        (error 'acp:acp-invalid-request
               :message "One prompt at a time: this session is still at the last one."))
      (setf (session-prompt session) prompt))
    (unwind-protect
         (acp:make-acp 'acp:prompt-response
                       :stop-reason (if (eq :cancelled (take-prompt session prompt (acp:prompt request)))
                                        "cancelled"
                                        "end_turn"))
      (setf (session-prompt session) nil))))

(defun read-prompt (blocks)
  "The question in BLOCKS, a text, and what the editor attached, texts."
  (let ((question '()) (attached '()))
    (loop for block across blocks
          do (typecase block
               (acp:text-content (push (acp:text block) question))
               (acp:resource-link
                (push (format nil "the person points at ~a" (acp:uri block)) attached))
               (acp:embedded-resource
                (let ((resource (acp:resource block)))
                  (push (if (typep resource 'acp:text-resource-contents)
                            (format nil "~a says: ~a" (acp:uri resource) (acp:text resource))
                            "something that is no text")
                        attached)))
               (t (push "something that is no text" attached))))
    (values (string-trim '(#\Space #\Tab #\Newline #\Return) (format nil "~{~a~}" (reverse question)))
            (reverse attached))))

(defun take-prompt (session prompt blocks)
  "One turn. Returns :CANCELLED when it was."
  (multiple-value-bind (question attached) (read-prompt blocks)
    (let* ((conversation (session-conversation session))
           (command (and (uiop:string-prefix-p "/" question) (subseq question 1)))
           (calls (length (space:space-tool-calls (session-space session)))))
      (loop for notice in (shiftf (session-notices session) '())
            do (say session "~a" notice))
      (let ((turn (handler-case
                      (await session prompt
                             (lambda ()
                               (console:converse conversation question
                                                 :command command :attached attached
                                                 :tools (and (null command)
                                                             (append (file-tools session prompt)
                                                                     (server-tools session prompt)))
                                                 :cancelled-p (lambda () (given-up-p session prompt))))
                             :meanwhile (approvals-watch session))
                    (error (condition)
                      (say session "The assistant could not answer: ~a" condition)
                      nil))))
        (cond ((or (eq :cancelled turn) (given-up-p session prompt))
               (console:give-up conversation question)
               :cancelled)
              ((null turn) nil)
              (t
               (mapc (lambda (text) (say session "~a" text)) (console:turn-texts turn))
               (when (and command (console:turn-refusal turn))
                 (say session "What is for a person only is done in the console."))
               (when (console:turn-looks-p turn)
                 (say session "~{~a~^~%~}" (console:look-texts conversation turn)))
               (let ((ended (settle session prompt turn)))
                 (show-helper-calls session calls)
                 (unless (eq :cancelled ended)
                   (tell-needs session)
                   (send-commands session))
                 ended)))))))

(defun proposal-content (session turn)
  "What the person reads before a yes, as the content of a tool call."
  (append (texts-content (console:proposal-texts (session-conversation session) turn))
          (multiple-value-bind (item new old) (console:proposal-change turn)
            (and item
                 (list (acp:make-acp 'acp:diff
                                     :path (format nil "/demiurge/~a/~a"
                                                   (space:space-name (session-space session)) item)
                                     :old-text old :new-text new))))))

(defun settle (session prompt turn)
  "Ask about the proposal of TURN until it is done, or off. Returns :CANCELLED when the prompt
was."
  (let ((conversation (session-conversation session))
        (work-p (string= "work" (session-mode session))))
    (loop while (eq :waiting (console:turn-state turn))
          do (let* ((id (next-call-id session))
                    (title (format nil "~a~:[~; The helpers then work until nothing is left.~]"
                                   (console:proposal-words turn) work-p))
                    (kind (if (console:proposal-change turn) "edit" "other"))
                    (content (proposal-content session turn)))
               (show-call session id title kind "pending" :content content)
               (let ((answer (ask-person session id title kind content)))
                 (cond
                   ((or (not (eq :yes answer)) (given-up-p session prompt))
                    (let ((dropped (console:drop-proposal conversation turn)))
                      (end-call session id "failed")
                      (when (or (eq :cancelled answer) (given-up-p session prompt))
                        (return :cancelled))
                      (say session "~a" (console:turn-outcome dropped))
                      (return nil)))
                   (t
                    (show-progress session id)
                    (let ((next (await session prompt
                                       (let ((turn turn))
                                         (lambda ()
                                           (console:confirm-proposal
                                            conversation turn
                                            :cancelled-p (lambda () (given-up-p session prompt)))))
                                       :meanwhile (approvals-watch session)
                                       ;; a write that began is told of as it ended
                                       :patience 5)))
                      (when (eq :cancelled next)
                        (end-call session id "failed")
                        (return :cancelled))
                      (setf turn next)
                      (case (console:turn-state turn)
                        (:done
                         (end-call session id "completed")
                         (say session "~a" (console:turn-outcome turn))
                         (when work-p (let-helpers-work session prompt)))
                        (:failed
                         (end-call session id "failed")
                         (say session "~a" (console:turn-outcome turn)))
                        (t (end-call session id "failed")))
                      (when (given-up-p session prompt) (return :cancelled))))))))))

(defun show-progress (session id)
  (send session (acp:make-acp 'acp:update-tool-call-update :tool-call-id id :status "in_progress")))

(defun let-helpers-work (session prompt)
  (handler-case
      (if (eq :cancelled (await session prompt
                                (lambda () (space:run-space (session-space session)) t)
                                :meanwhile (approvals-watch session)))
          (say session "The helpers end what they had begun.")
          (say session "The helpers worked until nothing was left."))
    (error (condition) (say session "The helpers could not finish: ~a" condition))))

;;; A rule that asks a person (section 5)

(defun approvals-watch (session)
  "A function to call while something runs for the assistant: each request of it that waits for a
person is asked about in the editor when a rule says that the editor will do, and else the person
is told where it waits."
  (let* ((space (session-space session))
         (person (session-person session))
         (assistant (console:conversation-assistant (session-conversation session)))
         (seen '()))
    (lambda ()
      (loop for approval in (and (space:space-open-p space) (space:space-approvals space person))
            for id = (getf approval :id)
            when (and (equal assistant (getf approval :member)) (not (member id seen)))
              do (push id seen)
                 (if (permitted-p session "answer-in-editor" "space/approval")
                     (answer-in-editor session approval)
                     (say session "A rule of this space wants a person to look at this. It waits in the console as request ~d: allow or refuse it there."
                          id))))))

(defun answer-in-editor (session approval)
  (let* ((id (next-call-id session))
         (number (getf approval :id))
         (title (format nil "Request ~d: ~a asks to ~a ~a." number (getf approval :member)
                        (getf approval :action) (getf approval :resource)))
         (content (texts-content (list (getf approval :why)
                                       (format nil "With: ~a" (getf approval :arguments))))))
    (show-call session id title "other" "pending" :content content)
    (let ((yes-p (eq :yes (ask-person session id title "other" content
                                      :yes "Allow it" :no "Refuse it"))))
      (handler-case
          (space:answer-approval (session-space session) (session-person session) number
                                 (if yes-p :approve :deny))
        (space:approval-not-open () (setf yes-p nil)))
      (end-call session id (if yes-p "completed" "failed")))))

;;; What else the person is told

(defun call-readable-p (session call)
  "May the person see with what the helper made CALL, and what came of it? When they may use the
tool themselves and read all that the helper reads."
  (let* ((space (session-space session))
         (person (session-person session))
         (expert (find (space:tool-call-author call) (space:space-experts space)
                       :key #'space:expert-entry-name :test #'equal)))
    (and expert
         (permitted-p session "call" (space:tool-call-tool call))
         (every (lambda (key) (space:section-readable-p space person key))
                (append (space:expert-entry-watch expert)
                        (space:expert-entry-sections expert)
                        (and (space:expert-entry-section expert)
                             (list (space:expert-entry-section expert)))
                        (and (eq :agent (space:expert-entry-kind expert))
                             (multiple-value-list
                              (demiurge:space-expert-sections space (space:expert-entry-name expert)))))))))

(defun show-helper-calls (session before)
  "The tool calls of helpers after the first BEFORE of the record."
  (let ((assistant (console:conversation-assistant (session-conversation session)))
        (hidden 0))
    (loop for call in (nthcdr before (space:space-tool-calls (session-space session)))
          for author = (space:tool-call-author call)
          do (cond ((equal author assistant))  ; shown while it was made
                   ((call-readable-p session call)
                    (show-call session (next-call-id session)
                               (format nil "~a used ~a" author (space:tool-call-tool call))
                               "other" (if (space:tool-call-error call) "failed" "completed")
                               :content (texts-content
                                         (list (format nil "With: ~s" (space:tool-call-arguments call))
                                               (format nil "~:[Result: ~s~;Failed: ~:*~a~*~]"
                                                       (space:tool-call-error call)
                                                       (space:tool-call-result call))))))
                   (t (incf hidden))))
    (when (plusp hidden)
      (say session "Helpers used a tool ~d time~:p; with what is not for you to read." hidden))))

(defun tell-needs (session)
  (let ((needs (console:conversation-needs (session-conversation session))))
    (unless (= needs (shiftf (session-needs session) needs))
      (when (plusp needs)
        (say session "~d thing~:p wait~[~;s~:;~] for you in the console." needs needs)))))
