;;;; An agent teaches an expert over MCP, and the owner decides in the console: the script,
;;;; printed screen by screen. Run it as README.md says.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (dolist (system '("demiurge/console/terminal" "demiurge/serve" "event-backend-libuv"
                    "http-backend-async" "json-backend-jzon" "toml-backend-tomlet"
                    "sql-backend-sqlite3" "crypto-backend-ironclad"))
    (asdf:load-system system))
  (load (merge-pathnames "script.lisp" *load-truename*)))

(in-package #:demiurge/lessons/demo)

(defun run ()
  (let ((number 0))
    (play (lambda (run label call told)
            (format t "~&~%~d. ~a~@[~%   ~a~]~@[~%   => ~a~]~%~%" (incf number) label call told)
            (dolist (line (screen run))
              (format t "   |~a~%" (string-right-trim " " line))))))
  (format t "~&~%Done.~%"))

(run)
