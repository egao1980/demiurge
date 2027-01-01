;;;; Learning through review (docs/SPACE-S11.md). No model is configured: the one of the
;;;; agent is scripted.
;;;;   cl-repo ros run --load demos/learning/run.lisp --quit

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/improve"))

(defpackage #:demiurge/space/learning-demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:improve #:demiurge/improve)
                    (#:agent #:ai-agent-protocol)
                    (#:llm #:llm-protocol)))

(in-package #:demiurge/space/learning-demo)

(defparameter *source* (merge-pathnames "builds/" (or *load-truename* *default-pathname-defaults*))
  "The space directory of the demo. It is copied, never opened.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun show-verdicts (s)
  (say "verdicts: ~:[none~;~:*~{~a~^, ~}~]"
       (loop for verdict in (space:space-read s "owner" :verdicts)
             collect (format nil "~a ~a" (getf verdict :build) (getf verdict :action)))))

(defun show-lesson (lesson)
  (say "lesson ~a, a ~(~a~) for ~a by ~a: ~(~a~)" (getf lesson :id) (getf lesson :kind)
       (getf lesson :expert) (getf lesson :by) (getf lesson :state))
  (loop for (case before after) in (getf (getf lesson :trial) :scores)
        do (say "   ~a: ~a without it, ~a with it" case before after))
  (dolist (failed (getf (getf lesson :trial) :failed))
    (say "   ~a failed (~{~(~a~)~^, ~}): expected ~s, got ~s" (getf failed :case)
         (getf failed :why) (getf failed :expect) (getf failed :got))))

(defun say-condition (condition)
  (let ((lines (remove "" (uiop:split-string (princ-to-string condition) :separator '(#\Newline))
                       :test #'string=)))
    (say "~(~a~): ~a" (type-of condition) (first lines))
    (dolist (line (rest lines))
      (say "   ~a" line))))

(defmacro saying-refusal (&body body)
  `(handler-case (progn ,@body)
     (space:space-error (refusal)
       (say-condition refusal))))

;;; The work

(defun incident (s build kind)
  (space:space-write s "owner" :incidents (list (list :build build :kind kind)))
  (space:run-space s)
  (say "~a: ~a" build kind)
  (show-verdicts s))

(defun propose (s text)
  (space:propose-rule s "claude-win" "triage" text :cases '("correction/2")))

(defun corrections (s)
  (heading 1 "The owner looks at what triage concludes")
  (incident s "ci-6" "timeout")
  (say "right: ~a" (space:correct-entry s "owner" :verdicts "Right, and nothing else."
                                        :expect '((:is ((:build "ci-6" :action "retry"))))))
  (incident s "ci-7" "oom")
  (say "wrong: ~a" (space:correct-entry s "owner" :verdicts "It ran out of memory: give it more."
                                        :expect '((:has (:build "ci-7" :action "more-memory")))))
  (dolist (case (space:learning-cases s :expert "triage"))
    (say "~a: given ~s, expect ~s" (getf case :case) (getf case :given) (getf case :expect))))

(defun too-wide (s)
  (heading 2 "The agent proposes a rule that says too much")
  (propose s "(rule memory (:verdict ?build \"more-memory\") :- (:incident ?build ?kind))")
  (saying-refusal (space:accept-lesson s "owner" 1))
  (show-lesson (improve:trial-lesson s "claude-win" 1))
  (saying-refusal (space:accept-lesson s "owner" 1))
  (say "The same again:")
  (saying-refusal
    (propose s "(rule memory (:verdict ?build \"more-memory\") :- (:incident ?build ?kind))")))

(defun right-rule (s)
  (heading 3 "The next one passes, and changes nothing yet")
  (propose s "(rule memory (:verdict ?build \"more-memory\") :- (:incident ?build \"oom\"))")
  (show-lesson (improve:trial-lesson s "claude-win" 2))
  (space:run-space s)
  (show-verdicts s)
  (say "waiting: ~{~a~^, ~}" (space:space-read s "owner" :space/lesson)))

(defun accepted (s)
  (heading 4 "Accepting passes the gate")
  (say "Its author may not:")
  (saying-refusal (space:accept-lesson s "claude-win" 2))
  (say "The agent scribe has to ask; the restart approve is the answer of a person:")
  (handler-bind ((space:space-approval-required
                   (lambda (condition)
                     (say-condition condition)
                     (invoke-restart (find-restart 'space:approve condition)))))
    (space:accept-lesson s "scribe" 2))
  (space:run-space s)
  (show-verdicts s)
  (say "because ~s" (first (getf (space:entry-justification s :verdicts) :because))))

(defun skill (s)
  (heading 5 "A skill for an agent")
  (flet ((ask (prompt)
           (space:space-write s "owner" :prompt prompt)
           (space:run-space s)
           (say "~a -> ~a" prompt (space:space-read s "owner" :result))))
    (ask "Write the note for 0.1.")
    (space:correct-entry s "owner" :result "Say what changed." :expect '((:has "Changed:")))
    (space:propose-skill s "claude-win" "writer" "Begin a note with what changed."
                         :cases '("correction/3"))
    (show-lesson (improve:trial-lesson s "claude-win" 3 :trials 2))
    (space:accept-lesson s "owner" 3)
    (ask "Write the note for 0.2.")))

(defun reopened (root s)
  (heading 6 "Closed and opened again, and a lesson is taken back")
  (space:close-space s)
  (let ((again (space:open-space (space:load-space root))))
    (incident again "ci-8" "oom")
    (space:retire-lesson again "owner" 2 "The machines have enough memory now.")
    (space:run-space again)
    (show-verdicts again)
    (dolist (lesson (space:space-lessons again))
      (say "~a ~(~a~)~@[ by ~a~]~@[: ~a~]" (getf lesson :entry) (getf lesson :state)
           (getf lesson :decided-by) (getf lesson :note)))
    again))

;;; The agent

(defun write-note (backend turns &key &allow-other-keys)
  "Stands in for a model: it does as it is told when it is told."
  (declare (ignore backend))
  (llm:make-llm-response
   :parts (list (llm:make-llm-text-part
                 :text (if (some (lambda (turn)
                                   (search "what changed" (or (llm:turn-text turn) "")))
                                 turns)
                           "Changed: the parser."
                           "A new version is out.")))))

(defun register-writer ()
  (demiurge:register-expert
   (demiurge:make-expert-domain
    :name "learning-demo-writer"
    :catalogue (demiurge:make-cl-dev-catalogue)
    :ks-set (list (demiurge:make-agent-ks
                   :name 'learning-demo-writer
                   :agent (agent:make-ai-agent
                           :name "writer"
                           :backend (llm:make-mock-llm-backend :handler #'write-note)))))))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-learning-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy" "rules/triage.dl") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (log-protocol:set-level :error)
  (register-writer)
  (let ((root (copy-space-directory))
        (s nil)
        (*print-pretty* nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (say "Space ~a: ~a" (space:space-name s) (space:space-description s))
           (corrections s)
           (too-wide s)
           (right-rule s)
           (accepted s)
           (skill s)
           (setf s (reopened root s)))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
