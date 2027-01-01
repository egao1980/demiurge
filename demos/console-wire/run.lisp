;;;; Terminals on one served space: the script, printed screen by screen. See README.md.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (dolist (system '("demiurge/console/wire" "ui-backend-tui/wire" "tui-backend-terminal"
                    "terminal-backend-lisp" "event-backend-libuv" "crypto-backend-ironclad"
                    "json-backend-jzon" "toml-backend-tomlet"))
    (asdf:load-system system))
  (load (merge-pathnames "script.lisp" *load-truename*)))

(in-package #:demiurge/console-wire/demo)

(let ((number 0))
  (play (lambda (label seats lines)
          (format t "~&~%~d. ~a~%" (incf number) label)
          (dolist (seat seats)
            (format t "~%   ~a:~%" (seat-name seat))
            (dolist (line (terminal:tui-screen (seat-tui seat)))
              (format t "   |~a~%" (string-right-trim " " line))))
          (format t "~@[~%~{   ~a~%~}~]" lines)))
  (format t "~&~%Done.~%"))
