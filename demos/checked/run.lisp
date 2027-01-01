;;;; An agent proposes, checkers decide. No model is configured: this script
;;;; writes the agent's words.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/space"))

(defpackage #:demiurge/space/checked-demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:bb #:blackboard-protocol)))

(in-package #:demiurge/space/checked-demo)

(defparameter *source* (merge-pathnames "release/" (or *load-truename* *default-pathname-defaults*))
  "The space directory of the demo. It is copied, never opened.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun say-checks (checks)
  (dolist (check checks)
    (say "   ~(~a~) by ~a~@[: ~a~]" (getf check :verdict) (getf check :checker)
         (getf check :counterexample))
    (dolist (input (getf check :from))
      (say "      it read ~a~:[   <- changed since~;~]" (getf input :entry)
           (getf input :current)))))

(defun show-board (s)
  "What the board has for schedule: the entry, and the proposals beside it."
  (let ((why (space:entry-justification s :schedule)))
    (cond (why
           (say "schedule = ~s" (space:space-read s "owner" :schedule))
           (say "   ~(~a~) by ~a~:[~;, an assumption~]" (getf why :origin)
                (getf why :author) (getf why :assumption))
           (say-checks (getf why :checks)))
          (t (say "schedule is not on the board"))))
  (let ((proposals (space:space-proposals s)))
    (unless proposals (say "no proposals"))
    (dolist (proposal proposals)
      (say "~(~a~) proposal of ~a for ~a = ~s" (getf proposal :state)
           (getf proposal :author) (getf proposal :entry) (getf proposal :value))
      (say-checks (getf proposal :checks)))))

;;; The checkers: plain functions of the value, and of the sections they watch.
;;; A schedule is a list of strings such as "compile 40", a step and its minutes.

(defun step-name (step)
  (subseq step 0 (position #\Space step)))

(defun tests-before-deploy (schedule)
  (let* ((steps (mapcar #'step-name schedule))
         (deploy (position "deploy" steps :test #'string=))
         (tests (position "tests" steps :test #'string=)))
    (if (or (null deploy) (and tests (< tests deploy)))
        t
        (values nil "deploy has no tests before it"))))

(defun in-budget (schedule budget)
  (let ((minutes (loop for step in schedule
                       sum (parse-integer step :start (1+ (position #\Space step))))))
    (if (<= minutes budget)
        t
        (values nil (format nil "~d minutes, and the budget is ~d" minutes budget)))))

;;; The work

(defun propose (s &rest schedule)
  (say "claude-win proposes ~s" schedule)
  (space:space-write s "claude-win" :schedule schedule))

(defun accepted (s)
  (heading 1 "A proposal that every checker accepts is an entry")
  (space:space-write s "owner" :budget 60)
  (propose s "compile 20" "tests 30" "deploy 5")
  (show-board s))

(defun refused (s)
  (heading 2 "One that is refused stays beside the board, with the reason")
  (handler-case (propose s "compile 20" "tests 75" "deploy 5")
    (space:section-check-failed (c)
      (say "=> section-check-failed: ~a" c)))
  (show-board s))

(defun revised (s)
  (heading 3 "The author revises until it fits")
  (let ((next '(("compile 20" "deploy 5")
                ("compile 20" "tests 25" "deploy 5"))))
    (handler-bind ((space:section-check-failed
                     (lambda (c)
                       (say "~a says: ~a" (space:section-check-failed-checker c)
                            (space:section-check-failed-counterexample c))
                       (say "restart revise: ~s" (first next))
                       (invoke-restart 'space:revise (pop next)))))
      (propose s "compile 20" "tests 75" "deploy 5")))
  (show-board s))

(defun abandoned (s)
  (heading 4 "Or takes the proposal back")
  (handler-bind ((space:section-check-failed
                   (lambda (c)
                     (say "~a says: ~a" (space:section-check-failed-checker c)
                          (space:section-check-failed-counterexample c))
                     (say "restart abandon")
                     (invoke-restart 'space:abandon))))
    (propose s "deploy 5"))
  (show-board s))

(defun no-way-round (s)
  (heading 5 "A write straight on the board does not go round the checkers")
  (handler-case
      (space:with-space-member (s "claude-win")
        (bb:write-section (space:space-board s) :schedule '("deploy 5")))
    (space:section-check-required (c)
      (say "=> section-check-required: ~a" c))))

(defun the-budget-changes (s)
  (heading 6 "The budget changes: the entry stays, and says what its verdict was based on")
  (space:space-write s "owner" :budget 30)
  (show-board s)
  (say "rests on budget: ~{~a~^, ~}" (space:entry-dependents s :budget)))

(defun reopened (root s)
  (heading 7 "Closed and opened again: verdicts and proposals are in the journal")
  (handler-case (propose s "compile 20" "tests 20" "deploy 5")
    (space:section-check-failed (c)
      (say "=> section-check-failed: ~a" c)))
  (space:close-space s)
  (let ((again (space:open-space (space:load-space root))))
    (say "opened again")
    (show-board again)
    again))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-checked-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (space:register-section-schema "schedule" '(list string))
  (space:register-section-schema "minutes" 'integer)
  (space:register-section-checker "tests-before-deploy" 'tests-before-deploy)
  (space:register-section-checker "in-budget" 'in-budget)
  (let ((root (copy-space-directory))
        (s nil)
        (*print-pretty* nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (say "Space ~a: ~a" (space:space-name s) (space:space-description s))
           (accepted s)
           (refused s)
           (revised s)
           (abandoned s)
           (no-way-round s)
           (the-budget-changes s)
           (setf s (reopened root s)))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
