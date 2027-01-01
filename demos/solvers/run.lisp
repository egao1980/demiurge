;;;; A schedule from constraints, machines from an optimizer. No model is
;;;; configured: this script writes the agent's words.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/space")
  (asdf:load-system "optimize-backend-highs"))

(defpackage #:demiurge/space/solvers-demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)))

(in-package #:demiurge/space/solvers-demo)

(defparameter *source* (merge-pathnames "release/" *load-truename*)
  "The space directory of the demo. It is copied, never opened.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun show (s key)
  (let ((value (space:space-read s "owner" key)))
    (if value
        (say "~(~a~) =~{~%      ~s~}" key value)
        (say "~(~a~) = nothing" key))))

(defun show-answer (s key)
  "Where the entry KEY comes from: the program, what it read and what its solver said."
  (let ((why (space:entry-justification s key)))
    (say "~(~a~): ~(~a~) by ~a with ~a from ~{~a~^, ~}" key (getf why :origin) (getf why :author)
         (getf why :program)
         (mapcar (lambda (from) (getf from :entry)) (getf why :from)))
    (loop for (name value) on (getf why :answer) by #'cddr
          do (say "   ~(~a~) ~s" name value))
    why))

(defun show-reasons (reasons)
  (dolist (entry reasons)
    (destructuring-bind (&key reason constraint because limit got &allow-other-keys) entry
      (say "   ~a~@[: ~a~]" reason constraint)
      (when because
        (say "      ~{~s~^ ~}" because))
      (when limit
        (say "      it should be ~a ~a and is ~a" (first limit) (second limit) got)))))

(defun task (name who)
  (list :name name :who who))

(defun at (task slot)
  (list :task task :slot slot))

;;; The schedule

(defun scheduled (s)
  (heading 1 "Four tasks, three slots, two people")
  (space:space-write s "owner" :tasks (list (task "build" "ann") (task "test" "bob")
                                            (task "notes" "ann") (task "ship" "bob")))
  (space:space-write s "owner" :order '((:first "build" :then "test") (:first "test" :then "ship")))
  (space:space-write s "owner" :slots '(1 2 3))
  (space:run-space s)
  (show s :schedule)
  (let ((one (first (getf (show-answer s :schedule) :because))))
    (say "~s by the rule ~{~a~^, ~}" (getf one :fact) (getf one :rules))
    (say "   from ~{~s~^ ~}" (getf one :facts))))

(defun proposed (s)
  (heading 2 "An agent proposes another one")
  (handler-bind ((space:section-check-failed
                   (lambda (c)
                     (say "=> section-check-failed by the checker ~a"
                          (space:section-check-failed-checker c))
                     (show-reasons (space:section-check-failed-counterexample c))
                     (say "restart revise: ship in slot 3")
                     (invoke-restart 'space:revise
                                     (list (at "build" 1) (at "test" 2) (at "ship" 3)
                                           (at "notes" 2))))))
    (space:space-write s "claude-win" :proposal
                       (list (at "build" 1) (at "test" 2) (at "ship" 2) (at "notes" 3))))
  (show s :proposal))

(defun no-schedule (s)
  (heading 3 "Slot 3 is gone")
  (space:space-write s "owner" :slots '(1 2))
  (space:run-space s)
  (show s :schedule)
  (say "schedule/conflict, these cannot hold together:")
  (show-reasons (space:space-read s "owner" :schedule/conflict))
  (say "stale now: ~{~a~^, ~}" (space:stale-entries s))
  (space:space-write s "owner" :slots '(1 2 4))
  (space:run-space s)
  (say "slot 4 instead")
  (show s :schedule)
  (show s :schedule/conflict))

;;; The machines

(defun rented (s)
  (heading 4 "The cheapest machines that run 100 tests")
  (space:space-write s "owner" :machines '((:name "linux" :price 1 :speed 7 :hours 10)
                                           (:name "mac" :price 2 :speed 9 :hours 8)
                                           (:name "windows" :price 3 :speed 8 :hours 20)))
  (space:space-write s "owner" :tests 100)
  (space:space-write s "owner" :budget 20)
  (space:run-space s)
  (show s :rent)
  (show-answer s :rent))

(defun not-good-enough (s)
  (heading 5 "The budget is 15 now")
  (space:space-write s "owner" :budget 15)
  (space:run-space s)
  (show s :rent)
  (show-reasons (space:space-read s "owner" :expert.buyer/reason))
  (space:space-write s "owner" :budget 20)
  (space:run-space s)
  (say "and 20 again")
  (show s :rent))

(defun too-many-tests (s)
  (heading 6 "400 tests")
  (space:space-write s "owner" :tests 400)
  (space:run-space s)
  (show s :rent)
  (say "expert.buyer/reason, these cannot hold together:")
  (show-reasons (space:space-read s "owner" :expert.buyer/reason)))

(defun reopened (root s)
  (heading 7 "Closed and opened again")
  (let ((why (space:entry-justification s :schedule)))
    (space:close-space s)
    (let ((again (space:open-space (space:load-space root))))
      (show again :schedule)
      (say "the same justification: ~:[no~;yes~]"
           (equal why (space:entry-justification again :schedule)))
      (say "the reason for the machines names ~{~a~^, ~}"
           (mapcar (lambda (entry) (getf entry :constraint))
                   (space:space-read again "owner" :expert.buyer/reason)))
      again)))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-solvers-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy" "rules/schedule.dl" "rules/machines.dl"
                    "rules/good-enough.dl")
                  root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (space:register-optimize-backend
   "highs" (lambda () (make-instance 'optimize-backend-highs:highs-backend)))
  (let ((root (copy-space-directory))
        (s nil)
        (*print-pretty* nil)
        (*print-case* :downcase))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (say "Space ~a: ~a" (space:space-name s) (space:space-description s))
           (scheduled s)
           (proposed s)
           (no-schedule s)
           (rented s)
           (not-good-enough s)
           (too-many-tests s)
           (setf s (reopened root s)))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
