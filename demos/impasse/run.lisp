;;;; What the experts cannot settle (docs/SPACE-S5E.md). No model is configured.
;;;;   cl-repo ros run --load demos/impasse/run.lisp --quit

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/space"))

(defpackage #:demiurge/space/impasse-demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:bb #:blackboard-protocol)))

(in-package #:demiurge/space/impasse-demo)

(defparameter *source* (merge-pathnames "release/" (or *load-truename* *default-pathname-defaults*))
  "The space directory of the demo. It is copied, never opened.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun show-impasses (s)
  (dolist (impasse (space:space-impasses s))
    (say "~a  ~(~a~), ~(~a~)~@[, answered by ~a~]" (getf impasse :entry)
         (getf impasse :kind) (getf impasse :state) (getf impasse :by))
    (say "   ~a" (getf impasse :text))
    (when (getf impasse :workspace)
      (say "   workspace ~a" (getf impasse :workspace)))
    (dolist (failed (getf impasse :failed))
      (say "   failed: ~s by ~a. ~a" (getf failed :changes) (getf failed :by)
           (getf failed :reason)))))

(defun show-reason (s entry)
  (let ((why (space:entry-justification s entry)))
    (say "Why ~a is there:" entry)
    (say "   from ~:[nothing on the board~;~:*~{~a~^, ~}~]"
         (mapcar (lambda (from) (getf from :entry)) (getf why :from)))
    (dolist (because (getf why :because))
      (say "   ~s" because))))

(defmacro saying-refusal (&body body)
  `(handler-case (progn ,@body)
     (space:space-error (refusal)
       (say "~(~a~): ~a" (type-of refusal) refusal))))

;;; The experts and the checker

(defvar *ran* '() "The experts that ran, the latest first.")

(defun register-functions ()
  (dolist (name '("tests" "docs"))
    (let ((name name))
      (space:register-expert-function
       (format nil "impasse-demo-~a" name)
       (lambda (plan)
         (push name *ran*)
         (format nil "~a for ~a" name plan)))))
  (space:register-section-checker
   "in-the-log"
   (lambda (cause log)
     (if (search cause log)
         t
         (values nil (format nil "the log is ~s" log))))))

(defun run-plan (s plan)
  "Write PLAN, which wakes both experts, and say in which order they ran."
  (setf *ran* '())
  (space:space-write s "owner" :plan plan)
  (space:run-space s)
  (say "plan ~s: ~{~a~^, then ~}" plan (reverse *ran*)))

;;; The work

(defun tie (s)
  (heading 1 "Two experts wait, and nothing prefers one: an impasse")
  (run-plan s "0.1")
  (show-impasses s)
  (show-reason s "space/impasse/1"))

(defun same-tie (s)
  (heading 2 "The same tie again: still one impasse")
  (run-plan s "0.2")
  (say "~d impasse" (length (space:space-impasses s))))

(defun worked (s)
  (heading 3 "An agent works on it in the workspace")
  (space:with-space-member (s "claude-win")
    (bb:write-section (space:impasse-board s 1) :space/control/focus '("docs")))
  (say "focus in the workspace: ~s"
       (bb:read-section (space:impasse-board s 1) :space/control/focus))
  (say "focus on the board:     ~s" (space:space-read s "owner" :space/control/focus)))

(defun resolved (s)
  (heading 4 "The result merges back")
  (say "merged: ~{~a~}" (space:resolve-impasse s "claude-win" 1))
  (let ((why (space:entry-justification s :space/control/focus)))
    (say "focus on the board:     ~s, by ~a, for ~a"
         (space:space-read s "owner" :space/control/focus)
         (getf why :author) (getf why :impasse)))
  (run-plan s "0.3")
  (show-impasses s))

(defun goal (s)
  (heading 5 "A goal that no expert keeps")
  (space:space-write s "owner" :log "deploy: certificate expired")
  (space:space-write s "owner" :space/control/goal '("cause"))
  (space:run-space s)
  (say "open: ~s" (space:space-read s "owner" :space/impasse))
  (show-reason s "space/impasse/2"))

(defun guess (s)
  (space:with-space-member (s "claude-win")
    (bb:write-section (space:impasse-board s 2) :cause "the network"))
  (saying-refusal (space:resolve-impasse s "claude-win" 2)))

(defun failed (s)
  (heading 6 "The checker refuses the answer, and the same one is not tried again")
  (guess s)
  (guess s))

(defun unresolved (root s)
  (heading 7 "Closed and opened again: the second one is still open")
  (space:close-space s)
  (let ((again (space:open-space (space:load-space root))))
    (space:run-space again)
    (show-impasses again)
    again))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-impasse-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (register-functions)
  (let ((root (copy-space-directory))
        (s nil)
        (*print-pretty* nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (say "Space ~a: ~a" (space:space-name s) (space:space-description s))
           (tie s)
           (same-tie s)
           (worked s)
           (resolved s)
           (goal s)
           (failed s)
           (setf s (unresolved root s)))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
