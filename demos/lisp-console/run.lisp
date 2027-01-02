;;;; The Lisp console: the script, printed screen by screen. See README.md.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/console/terminal")
  (load (merge-pathnames "script.lisp" *load-truename*)))

(in-package #:demiurge/lisp-console/demo)

(defun run ()
  (let ((number 0))
    (call-with-demo-space
     (lambda (s)
       (play s (lambda (run label)
                 (format t "~&~%~d. ~a~%~%" (incf number) label)
                 (dolist (line (uit:ui-tui-screen run))
                   (format t "   |~a~%" (string-right-trim " " line)))))
       (format t "~&~%What was evaluated in the instance, from the journal:~%")
       (dolist (change (space:space-changes s))
         (when (eq :space/evaluation (getf change :key))
           (format t "   ~a: ~a~%" (getf (getf change :value) :who)
                   (getf (getf change :value) :form)))))))
  (format t "~&~%Images left: ~d.~%Done.~%" (images-left)))

(run)
