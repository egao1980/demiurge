;;;; The owner of a space and the assistant at the foot of the console: the script, printed
;;;; screen by screen. Run it as README.md says.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (dolist (system '("demiurge/console/terminal" "event-backend-libuv" "http-backend-async"
                    "json-backend-jzon" "toml-backend-tomlet" "sql-backend-sqlite3"
                    "crypto-backend-ironclad"))
    (asdf:load-system system))
  (load (merge-pathnames "script.lisp" *load-truename*)))

(in-package #:demiurge/assistant/demo)

(defun run ()
  (let ((number 0))
    (play (lambda (run label other)
            (format t "~&~%~d. ~a~@[~%   (~a)~]~%~%" (incf number) label other)
            (dolist (line (screen run))
              (format t "   |~a~%" (string-right-trim " " line))))))
  (format t "~&~%Done.~%"))

(run)
