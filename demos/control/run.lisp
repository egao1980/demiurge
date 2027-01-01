;;;; What runs next, and why (docs/SPACE-S5D.md).
;;;;   cl-repo ros run --load demos/control/run.lisp --quit

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/space"))

(defpackage #:demiurge/space/control-demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)))

(in-package #:demiurge/space/control-demo)

(defparameter *source* (merge-pathnames "release/" (or *load-truename* *default-pathname-defaults*))
  "The space directory of the demo. It is copied, never opened.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun show-why (s &optional activation)
  (let ((why (space:why-ran s activation)))
    (if (null why)
        (say "~a: no choice, nothing else waited" activation)
        (destructuring-bind (&key chosen over by tied from because &allow-other-keys) why
          (say "~a~@[, before ~{~a~^ and ~}~]~@[, by ~{~a~^, ~}~]~@[, equal to ~{~a~^ and ~}~]"
               chosen over by tied)
          (when from
            (say "   from ~{~a~^, ~}" (mapcar (lambda (reason) (getf reason :entry)) from)))
          (dolist (reason because)
            (say "   ~s" (getf reason :fact))
            (say "      by the rules ~{~a~^, ~}" (getf reason :rules))
            (say "      from~{ ~s~}" (getf reason :facts)))))))

;;; The experts: what they compute does not matter here, only when

(defvar *ran* '())

(defun register-experts ()
  (dolist (name '("tests" "docs" "lint"))
    (let ((name name))
      (space:register-expert-function
       (format nil "control-demo-~a" name)
       (lambda (plan)
         (push name *ran*)
         (format nil "~a for ~a" name plan))))))

(defun run-plan (s plan)
  "Write PLAN, which wakes all three experts, and say in which order they ran."
  (setf *ran* '())
  (space:space-write s "owner" :plan plan)
  (space:run-space s)
  (say "plan ~s: ~{~a~^, then ~}" plan (reverse *ran*)))

;;; The work

(defun no-focus (s)
  (heading 1 "Three experts wait, and the board prefers none")
  (run-plan s "0.1")
  (show-why s "tests"))

(defun focus (s number name plan)
  (heading number (format nil "The owner writes the focus: ~a" name))
  (space:space-write s "owner" :space/control/focus (list name))
  (run-plan s plan)
  (show-why s name))

(defun handoff (s)
  (heading 4 "A handoff goes before the focus")
  (space:space-write s "owner" :space/control/handoff '(:to "lint" :why "the reader broke"))
  (run-plan s "0.4")
  (show-why s "lint"))

(defun own-rule (s)
  (heading 5 "A strategy and a rating rule of this space")
  (let ((rule "(rule cheap-first (:better \"cheap\" ?a ?b)
                 :- (:expert ?a \"lint\") (:expert ?b ?other) (/= ?other \"lint\"))"))
    (space:space-write s "owner" :space/control/rating rule)
    (space:space-write s "owner" :space/control/strategy
                       '((:rank 1 :by "cheap") (:rank 2 :by "focus")))
    (run-plan s "0.5")
    (show-why s "lint")
    (show-why s "docs")
    (getf (space:why-ran s "lint") :event)))

(defun refusals (s)
  (heading 6 "What is refused")
  (handler-case (space:space-write s "claude-win" :space/control/focus '("tests"))
    (space:space-forbidden (condition)
      (say "=> space-forbidden: ~a" condition)))
  (handler-case (space:space-write s "owner" :space/control/rating
                                   "(rule (:better \"old\" ?a ?b) :- (:older ?a ?b))")
    (space:section-schema-error (condition)
      (say "=> section-schema-error: ~a" (space:section-schema-error-reason condition))))
  (run-plan s "0.6")
  (say "the board steers as before"))

(defun opened-again (root s event)
  (heading 7 "Closed and opened again")
  (space:close-space s)
  (let ((again (space:open-space (space:load-space root))))
    ;; opening a space has every function compute once more (SPACE-S5A.md)
    (space:run-space again)
    (run-plan again "0.7")
    (say "and the choice of plan 0.5, from the journal:")
    (show-why again event)
    again))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-control-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (register-experts)
  (let ((root (copy-space-directory))
        (s nil)
        (*print-pretty* nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (say "Space ~a: ~a" (space:space-name s) (space:space-description s))
           (no-focus s)
           (focus s 2 "docs" "0.2")
           (focus s 3 "tests" "0.3")
           (handoff s)
           (space:space-write s "owner" :space/control/focus '("docs"))
           (let ((event (own-rule s)))
             (refusals s)
             (setf s (opened-again root s event))))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
