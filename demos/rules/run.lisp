;;;; A warning that goes when its reason does (docs/SPACE-S5C.md).
;;;;   cl-repo ros run --load demos/rules/run.lisp --quit

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/space"))

(defpackage #:demiurge/space/rules-demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:bb #:blackboard-protocol)))

(in-package #:demiurge/space/rules-demo)

(defparameter *source* (merge-pathnames "releases/" (or *load-truename* *default-pathname-defaults*))
  "The space directory of the demo. It is copied, never opened.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun show (s key)
  (let ((value (space:space-read s "owner" key :default nil)))
    (say "~(~a~) =~:[ nothing~;~:*~{~%      ~(~s~)~}~]" key
         (if (listp value) value (list value)))))

(defun why (s key)
  (let ((why (space:entry-justification s key)))
    (say "~a: ~(~a~) by ~a from ~{~a~^, ~}" (getf why :entry) (getf why :origin)
         (getf why :author)
         (mapcar (lambda (reason) (getf reason :entry)) (getf why :from)))
    (dolist (reason (getf why :because))
      (say "   ~s" (getf reason :fact))
      (say "      by the rule ~{~a~^, ~}" (getf reason :rules))
      (say "      from~{ ~s~}" (getf reason :facts)))))

(defun show-stale (s)
  (say "claude-win has to look at: ~:[nothing~;~:*~{~a~^, ~}~]"
       (space:stale-entries s :author "claude-win")))

;;; The work

(defun reservation (lane version)
  (list :system "demiurge" :version version :lane lane))

(defun reserve (s &rest reservations)
  (space:space-write s "owner" :reservations reservations))

(defun two-lanes-clash (s)
  (heading 1 "Two lanes reserve one version")
  (reserve s (reservation "mac" "0.9.0") (reservation "win" "0.9.0")
           (reservation "linux" "1.0.0"))
  (space:run-space s)
  (show s :reservations)
  (show s :clashes))

(defun ask-why (s)
  (heading 2 "Why does it say that?")
  (why s :clashes))

(defun ask-by-pattern (s)
  (heading 3 "A query: who holds a version nobody else wants?")
  (let ((pattern '(and (:reservation ?system ?version ?lane)
                   (not (:clash ?system ?version "mac" "win")))))
    (say "~(~s~)" pattern)
    (dolist (solution (space:space-query s "claude-win" pattern))
      (say "=>~:{ ~(~a~) = ~s~}"
           (mapcar (lambda (binding) (list (car binding) (cdr binding))) solution))))
  (handler-case (space:space-query s "claude-win" '(:reserved ?system))
    (space:invalid-space-query (condition)
      (say "a relation that is not there: ~a" (space:invalid-space-query-reason condition)))))

(defun one-lane-releases (s)
  (heading 4 "The agent advises, and a lane releases")
  (space:space-write s "claude-win" :advice "win takes 0.9.1" :support '(:clashes))
  (show-stale s)
  (reserve s (reservation "mac" "0.9.0") (reservation "linux" "1.0.0"))
  (space:run-space s)
  (say "win released 0.9.0")
  (show s :clashes)
  (show s :advice)
  (show-stale s))

(defun the-agent-looks-again (s)
  (heading 5 "The support is gone")
  (handler-bind ((space:invalid-support
                   (lambda (condition)
                     (say "=> invalid-support: ~a" condition)
                     (say "restart continue: written without it")
                     (continue condition))))
    (space:space-write s "claude-win" :advice "no advice needed" :support '(:clashes)))
  (show s :advice)
  (show-stale s))

(defun an-entry-that-is-no-fact (s)
  (heading 6 "An entry that is no fact")
  (reserve s (reservation "mac" "0.9.0") (reservation "win" "0.9.0"))
  (space:run-space s)
  (show s :clashes)
  (reserve s (reservation '("mac" "win") "0.9.0"))
  (space:run-space s)
  (say "the lanes of one entry are a list now")
  (show s :clashes)
  (handler-case (space:space-query s "owner" '(:reservation ?system ?version ?lane))
    (space:section-projection-error (condition)
      (say "=> section-projection-error: ~a" condition)))
  (reserve s (reservation "mac" "0.9.0") (reservation "win" "0.9.0"))
  (space:run-space s)
  (say "two entries again")
  (show s :clashes))

(defun closed-in-between (root s)
  (heading 7 "0.9.0 is published, and the space closed before the expert ran")
  (space:space-write s "owner" :published '((:system "demiurge" :version "0.9.0")))
  (space:close-space s)
  (let ((again (space:open-space (space:load-space root))))
    (say "opened")
    (show again :clashes)
    (space:run-space again)
    (say "after the expert ran")
    (show again :clashes)
    (show again :late)
    (why again :late)
    again))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-rules-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy" "rules/clashes.dl") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (let ((root (copy-space-directory))
        (s nil)
        (*print-pretty* nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (say "Space ~a: ~a" (space:space-name s) (space:space-description s))
           (two-lanes-clash s)
           (ask-why s)
           (ask-by-pattern s)
           (one-lane-releases s)
           (the-agent-looks-again s)
           (an-entry-that-is-no-fact s)
           (setf s (closed-in-between root s)))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
