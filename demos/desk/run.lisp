;;;; The release desk at work, told as a story on standard output. Each step says which part
;;;; of Demiurge did it. README.md says how to run it.

(require :asdf)

;;; Compiler and load messages are not part of the transcript. The steps are the ones of the
;;; integration suite, so its system has all that they need.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge/integration/tests"))

(in-package #:demiurge/desk)

(defun run ()
  ;; the refusals of this job belong to it: they are in the story, not in the log
  (log-protocol:set-level :error)
  (let ((number 0))
    (call-with-desk #'work
                    :voice (lambda (desk who text lines)
                             (declare (ignore desk))
                             (format t "~&~%~d. ~a~%   [~a]~%~{     ~a~%~}" (incf number) text who
                                     lines)
                             (finish-output))))
  (format t "~&~%Done.~%"))

(run)
