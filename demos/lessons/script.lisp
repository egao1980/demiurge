;;;; The script of the demo: agents at the MCP tool `space`, each with a token of its own, and
;;;; the owner at the console. run.lisp prints it, record.lisp films it. The terminal is in
;;;; memory: nobody's screen, mouse or keyboard is used.

(defpackage #:demiurge/lessons/demo
  (:use #:cl)
  (:local-nicknames (#:console #:demiurge/console)
                    (#:serve #:demiurge/serve)
                    (#:space #:demiurge/space)
                    (#:mcp #:mcp-protocol)
                    (#:json #:json-protocol)
                    (#:bt2 #:bordeaux-threads-2)
                    (#:ui #:ui-protocol)
                    (#:uit #:ui-backend-tui)
                    (#:tui #:tui-protocol))
  (:export #:play))

(in-package #:demiurge/lessons/demo)

(defparameter *source* (merge-pathnames "builds/" (uiop:pathname-directory-pathname *load-truename*))
  "The space directory of the demo. It is copied, never opened.")

(defparameter *cols* 136)
(defparameter *rows* 25)

;;; The space ---------------------------------------------------------------------------

(defun copy-space-directory ()
  (let ((root (merge-pathnames (format nil "demiurge-lessons-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy" "rules/triage.dl") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun fill-board (s)
  "A build that triage has a rule for, which the owner found right, and then one it has none
for."
  (space:space-write s "owner" :incidents '((:build "ci-6" :kind "timeout")))
  (space:run-space s)
  (space:correct-entry s "owner" :verdicts "Right, and nothing else."
                       :expect '((:is ((:build "ci-6" :action "retry")))))
  (space:space-write s "owner" :incidents '((:build "ci-7" :kind "oom")))
  (space:run-space s))

;;; The agents --------------------------------------------------------------------------

(defvar *service* nil
  "The running server. Set and never bound: a call may be made in another thread.")

(defparameter *tokens* '(("demo-owner" . "owner") ("demo-claude" . "claude")
                         ("demo-scribe" . "scribe"))
  "Who a bearer token stands for. A real one is long and random.")

(defun call (member arguments)
  "MEMBER calls the tool space over HTTP. Returns the structured content."
  (let* ((token (car (rassoc member *tokens* :test #'string=)))
         (backend (event-backend-libuv:make-libuv-backend))
         (http-backend-async:*event-backend-maker* (lambda () backend))
         (event-protocol:*event-backend* backend)
         (loop (event-protocol:make-event-loop backend)))
    (unwind-protect
         (event-protocol:with-event-loop-var (loop)
           (let* ((http-protocol:*http-backend* (http-backend-async:make-async-backend))
                  (client (mcp:mcp-connect
                           :backend (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
                           :url (serve:space-service-url *service*)
                           :headers `(("Authorization" . ,(format nil "Bearer ~a" token)))
                           :probe t)))
             (gethash "structuredContent"
                      (mcp:call-tool client "space" (apply #'mcp:json-object arguments)))))
      (event-protocol:close-event-loop backend loop))))

(defun told (content path)
  "What PATH, keys and indices, leads to in CONTENT, as JSON; of a refusal the reason."
  (if (gethash "refused" content)
      (substitute #\Space #\Newline (gethash "reason" content))
      (let ((value content))
        (dolist (key path (json:encode value))
          (setf value (if (integerp key) (aref value key) (gethash key value)))))))

;;; The owner ---------------------------------------------------------------------------

(defun screen (run)
  (uit:ui-tui-screen run))

(defun settle (run text)
  "Step RUN until the terminal shows TEXT: the space works on other threads."
  (loop repeat 2000
        do (ui:ui-run-step run)
           (when (find-if (lambda (line) (search text line)) (screen run)) (return t))
           (sleep 0.01)
        finally (error "The console never showed ~s:~%~{~a~%~}" text (screen run))))

(defun start (s)
  (let ((run (ui:make-ui-run (console:make-console s "owner")
                             (uit:make-ui-tui-backend :cols *cols* :rows *rows* :clock :virtual))))
    (ui:ui-run-start run)
    (settle run "You are owner")
    run))

(defun finish (run)
  (let ((console (ui:ui-run-program run)))
    (ui:ui-stop run)
    (console:close-console console)))

(defun click (run text)
  "The owner clicks on TEXT, once it is there."
  (settle run text)
  (loop for line in (screen run)
        for row from 0
        for col = (search text line)
        when col
          do (dolist (action '(:press :release))
               (uit:ui-tui-input run (tui:make-mouse-message :action action :button :left
                                                             :x (+ 2 col) :y row)))
             (return (ui:ui-run-step run))))

(defun press (run key &key text modifiers)
  (uit:ui-tui-input run (tui:make-key-message :key key :text text :modifiers modifiers
                                              :action :press))
  (ui:ui-run-step run))

(defun type-text (run string)
  (loop for char across string
        do (press run (cond ((char= char #\Space) :space)
                            ((alpha-char-p char)
                             (intern (string (char-upcase char)) :keyword))
                            (t :unidentified))
                  :text (string char)
                  :modifiers (if (upper-case-p char) '(:shift) '()))))

;;; The script --------------------------------------------------------------------------

(defparameter *too-much*
  "(rule memory (:verdict ?build \"more-memory\") :- (:incident ?build ?kind))")

(defparameter *enough*
  "(rule memory (:verdict ?build \"more-memory\") :- (:incident ?build \"oom\"))")

(defun play-with (run stage)
  (labels ((owner (shows label)
             (settle run shows)
             (funcall stage run label nil nil))
           (agent (member label path shows &rest arguments)
             (let ((content (call member arguments)))
               (settle run shows)
               (funcall stage run label
                        (format nil "~a: space~{ ~a=~a~}" member
                                (loop for (key value) on arguments by #'cddr
                                      collect key
                                      collect (if (stringp value) value (json:encode value))))
                        (told content path)))))
    (owner "incidents" "Build ci-7 ran out of memory. The helper triage has no rule for that, so it has no verdict")
    (click run " verdicts")
    (settle run "[ This is wrong... ]")
    (click run "[ This is wrong... ]")
    (settle run "What is wrong with it")
    (type-text run "It ran out of memory.")
    (press run :tab)
    (press run :tab)
    (type-text run "ci-7")
    (press run :tab)
    (type-text run "more-memory")
    (owner "more-memory" "The owner says what is wrong and what should be there, in a form made from the fields")
    (click run "[ Say so ]")
    (owner "owner said verdicts is wrong." "That is a correction now. The helper keeps working the item out, so it is as it was")
    (agent "claude" "An agent on another machine reads the corrections over MCP"
           '("cases" 1) "verdicts" "op" "cases" "expert" "triage")
    (agent "claude" "It suggests a rule. Home says that it waits for the owner"
           '("state") "Needs you (1)"
           "op" "propose" "expert" "triage" "text" *too-much* "cases" (vector "correction/2"))
    (click run "[ Look at it ]")
    (owner "Suggestion 1" "The owner opens it. Nobody tried it, so nobody can put it in force")
    (agent "claude" "The agent tries it. It says too much, and breaks the correction that was right"
           '("trial" "failed" 0 "why") "regression" "op" "trial" "id" 1)
    (click run "[ Turn down... ]")
    (settle run "What is wrong with it")
    (type-text run "It breaks ci-6.")
    (press run :enter)
    (owner "turned down by owner" "The owner turns it down")
    (agent "claude" "So the agent suggests a narrower one"
           '("state") "Needs you (1)"
           "op" "propose" "expert" "triage" "text" *enough* "cases" (vector "correction/2")
           "reason" "Only when memory ran out.")
    (click run "[ Try it ]")
    (settle run "Suggestion 2 passed its trial.")
    (click run "[ Look at it ]")
    (owner "owner tried it" "This time the owner tries it, with a click on Home. It passes, and nothing changed yet")
    (agent "claude" "The agent may not put its own suggestion in force. The space says so, not the console"
           '("state") "Suggestion 2" "op" "accept" "id" 2)
    (click run "[ Put in force ]")
    (owner "in force by owner" "The owner puts it in force, and nothing waits")
    (click run " verdicts")
    (settle run "Action")
    (click run "[ How do we know? ]")
    (owner "by the rule memory" "Triage has its verdict on ci-7, by the rule it learned")
    (let* ((answer nil)
           (asking (bt2:make-thread
                    (lambda ()
                      (setf answer (call "scribe" '("op" "retire" "id" 2
                                                    "reason" "The machines have enough memory now."))))
                    :name "scribe")))
      (owner "scribe asks your permission" "Another agent wants to withdraw it. The policy asks a person, so its call waits")
      (click run "[ Refuse ]")
      (settle run "Nothing needs you.")
      (bt2:join-thread asking)
      (click run "Suggestions")
      (settle run "in force  ")
      (funcall stage run "The owner says no. The call ends with the reason, and the suggestion stays in force"
               "scribe: space op=retire id=2" (told answer '("state"))))
    (click run "in force  ")
    (settle run "Suggestion 2")
    (click run "[ Withdraw... ]")
    (settle run "Why it is withdrawn")
    (type-text run "The machines have enough memory now.")
    (press run :enter)
    (owner "withdrawn by owner" "Later the owner withdraws it, and says why. Triage is as it was")))

(defun play (stage)
  "Play the script. STAGE is called after each step with the run of the owner's terminal, what
was done, and for the call of an agent the call and what it was told."
  (log-protocol:set-level :error)
  (let ((root (copy-space-directory))
        (s nil) (run nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (fill-board s)
           (setf *service* (serve:serve-spaces s :port 0 :tokens *tokens*)
                 run (start s))
           (play-with run stage))
      (when run (finish run))
      (when *service* (serve:stop-serving-spaces *service*))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
