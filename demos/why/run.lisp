;;;; Why does the board say that? Each entry names its origin and what it rests
;;;; on. No model is configured: the agent's words are written by this script.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/space"))

(defpackage #:demiurge/space/why-demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)))

(in-package #:demiurge/space/why-demo)

(defparameter *source* (merge-pathnames "incident/" (or *load-truename* *default-pathname-defaults*))
  "The space directory of the demo. It is copied, never opened.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun origin-text (why)
  (format nil "~(~a~) by ~a~:[~;, an assumption~]"
          (getf why :origin) (getf why :author) (getf why :assumption)))

(defun show (s &rest keys)
  (dolist (key keys)
    (say "~(~a~) = ~s~%      ~a" key (space:space-read s "owner" key)
         (origin-text (space:entry-justification s key)))))

(defun why (s entry &optional (depth 0) (relation "") (current t))
  "Print ENTRY, what it rests on, and what that rests on."
  (let ((why (space:entry-justification s entry)))
    (say "~va~a~a: ~:[gone~*~;~:*~a~]~:[   <- changed since~;~]"
         (* 3 depth) "" relation entry (and why (origin-text why)) current)
    (loop for (relation reasons) in (list (list "computed from " (getf why :from))
                                          (list "supported by " (getf why :support)))
          do (dolist (reason reasons)
               (why s (getf reason :entry) (1+ depth) relation
                    (getf reason :current))))))

;;; The function. It sees the timings, not the board.

(defun slowest (timings)
  "TIMINGS are strings such as \"compile 40\", a step and its seconds."
  (flet ((seconds (timing)
           (parse-integer timing :start (1+ (position #\Space timing)))))
    (let ((timing (first (sort (copy-list timings) #'> :key #'seconds))))
      (subseq timing 0 (position #\Space timing)))))

;;; The work

(defun four-kinds-of-entry (s)
  (heading 1 "A person enters, a function computes, an agent asserts")
  (space:space-write s "owner" :report "The build takes two minutes.")
  (space:space-write s "owner" :timings '("compile 40" "link 5" "tests 75"))
  (space:run-space s)
  (space:space-write s "claude-win" :cause "The tests run one by one."
                     :support '(:slowest :report))
  (show s :report :timings :slowest :cause)
  (say "cause is a ~a" (getf (space:entry-justification s :cause) :level)))

(defun ask-why (s)
  (heading 2 "Why does it say that? And what would fall with it?")
  (why s "cause")
  (dolist (entry '("timings" "slowest"))
    (say "rests on ~a: ~{~a~^, ~}" entry (space:entry-dependents s entry))))

(defun new-reason-for-the-same-answer (s)
  (heading 3 "New timings, the same slowest step: the entry stays, its reason is the new one")
  (let ((before (space:entry-justification s :slowest)))
    (space:space-write s "owner" :timings '("compile 38" "link 5" "tests 71"))
    (say "before the expert ran")
    (why s "cause")
    (space:run-space s)
    (say "after")
    (why s "cause")
    (say "slowest was written again: ~:[yes~;no~]"
         (eql (getf before :event)
              (getf (space:entry-justification s :slowest) :event)))))

(defun the-evidence-moves (s)
  (heading 4 "The evidence changes: the assumption stands on something else now")
  (space:space-write s "owner" :timings '("compile 90" "link 5" "tests 20"))
  (space:run-space s)
  (show s :slowest :cause)
  (why s "cause"))

(defun support-that-is-not-there (s)
  (heading 5 "Support must be on the board")
  (flet ((write-cause ()
           (space:space-write s "claude-win" :cause "One file takes a minute to compile."
                              :support '(:slowest :profile))))
    (handler-case (write-cause)
      (space:invalid-support (c)
        (say "=> invalid-support: ~a" c)
        (say "cause = ~s" (space:space-read s "owner" :cause))))
    (handler-bind ((space:invalid-support #'continue))
      (write-cause))
    (say "restart continue: written with the support that is there")
    (why s "cause")))

(defun reopened (root s)
  (heading 6 "Closed and opened again: the reasons are in the journal")
  (space:close-space s)
  (let ((again (space:open-space (space:load-space root))))
    (why again "cause")
    again))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-why-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (space:register-section-schema "timings" '(list string))
  (space:register-expert-function "slowest" 'slowest)
  (let ((root (copy-space-directory))
        (s nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (say "Space ~a: ~a" (space:space-name s) (space:space-description s))
           (four-kinds-of-entry s)
           (ask-why s)
           (new-reason-for-the-same-answer s)
           (the-evidence-moves s)
           (support-that-is-not-there s)
           (setf s (reopened root s)))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
