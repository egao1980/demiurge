;;;; The console of a space: the script, printed screen by screen. See README.md.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/console/terminal")
  (load (merge-pathnames "script.lisp" *load-truename*)))

(in-package #:demiurge/console/demo)

(defun print-step (number run label told)
  (format t "~&~%~d. ~a~@[~%   => ~a~]~%~%" number label told)
  (dolist (line (uit:ui-tui-screen run))
    (format t "   |~a~%" (string-right-trim " " line))))

(defun nobody-s-console (s number)
  (format t "~&~%~d. Who is no member has no console~%~%" number)
  (handler-case (console:make-console s "nobody")
    (console:not-a-member (condition)
      (format t "   => not-a-member: ~a~%" condition)))
  (handler-bind ((console:not-a-member (lambda (condition) (use-value "owner" condition))))
    (format t "   restart use-value: the console of ~a~%"
            (console:console-member (console:make-console s "nobody")))))

(defun run ()
  (call-with-demo-space
   (lambda (s)
     (let ((run (start s))
           (number 0))
       (unwind-protect
            (play s run (lambda (label told)
                          (print-step (incf number) run label told)))
         (finish run))
       (nobody-s-console s (1+ number)))))
  (format t "~&~%Done.~%"))

(run)
