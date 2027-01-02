;;;; The console in browsers, beside a terminal: the script, printed screen by screen. See
;;;; README.md.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge-console-web-demo")
  (dolist (file '("../console-wire/script.lisp" "hand.lisp" "script.lisp"))
    (load (merge-pathnames file *load-truename*))))

(in-package #:demiurge/console-web/demo)

(defun screen (pane)
  (if (pane-seat pane)
      (tui-backend-terminal:tui-screen (wire-demo::seat-tui (pane-seat pane)))
      (uiop:split-string (hand:page-text (pane-chrome pane)) :separator '(#\Newline))))

(let ((number 0))
  (play (lambda (label panes lines)
          (format t "~&~%~d. ~a~%" (incf number) label)
          (dolist (pane panes)
            (format t "~%   ~a:~%" (pane-name pane))
            (dolist (line (screen pane))
              (format t "   |~a~%" (string-right-trim " " line))))
          (format t "~@[~%~{   ~a~%~}~]" lines)))
  (format t "~&~%Done.~%"))
