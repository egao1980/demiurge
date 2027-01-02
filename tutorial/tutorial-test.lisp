;;;; The tutorial does what it says, with the screens it shows. A label, a command or a file that
;;;; changes makes this fail: correct docs/TUTORIAL.md then.

(defpackage #:demiurge-tutorial/tests
  (:use #:cl #:rove #:demiurge-tutorial/reader #:demiurge-tutorial/steps))

(in-package #:demiurge-tutorial/tests)

(defun temporary-house ()
  (merge-pathnames (format nil "demiurge-tutorial-~36r/my-house/"
                           (random (expt 36 10) (make-random-state t)))
                   (uiop:temporary-directory)))

(defun compare-with (shown)
  "A function for *LOOK*: each screen has the lines of the next one of SHOWN. Then a function
that returns how many were not looked at."
  (values (lambda (name)
            (let* ((lines (pop shown))
                   (missing (if lines
                                (missing-line lines (screen))
                                "(the tutorial shows no screen here)")))
              (ok (null missing)
                  (format nil "the screen ~(~a~)~@[ has no line ~s. It is:~%~{~a~%~}~]" name missing
                          (and missing (remove "" (screen) :test #'string=))))))
          (lambda () (length shown))))

(defun check-step (number directory)
  (testing (format nil "step ~d" number)
    (multiple-value-bind (*look* left) (compare-with (blocks-as-lines "screen" (section number)))
      (follow-step number directory)
      (ok (zerop (funcall left)) "every screen of the step was looked at"))))

(deftest the-files-it-quotes
  (let ((text (tutorial-text)))
    (dolist (file '("house/space.toml" "house/rules/calls.dl" "house/rules/space.policy"))
      (let ((quoted (blocks (format nil "text ~a" file) text)))
        (ok quoted (format nil "it quotes ~a" file))
        (dolist (part quoted)
          (ok (search part (house-file file)) (format nil "~a has the quoted lines" file)))))))

(deftest the-steps
  (let ((directory (temporary-house)))
    (unwind-protect
         (progn
           (make-my-house directory)
           ;; step 1 is at the directory house, which is the same but for the item of step 2
           (at-the-terminal directory
                            (lambda () (dolist (number '(1 2 3)) (check-step number directory))))
           ;; the space is as it was when it is opened again
           (at-the-terminal directory
                            (lambda () (dolist (number '(4 5 6 7 8)) (check-step number directory))))
           (ok (equal (blocks "text visitor" (section 8))
                      (list (string-right-trim '(#\Newline) *visitor-says*)))
               "the visitor says what the tutorial shows"))
      (uiop:delete-directory-tree (uiop:pathname-parent-directory-pathname directory)
                                  :validate t :if-does-not-exist :ignore))))
