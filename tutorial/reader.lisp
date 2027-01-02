;;;; A reader of docs/TUTORIAL.md who does what it says: the clicks and the typing go to the
;;;; console in a terminal in memory. What is clicked and typed has to stand in the section of
;;;; the tutorial that is being read, and its screens have to be on the screen.

(defpackage #:demiurge-tutorial/reader
  (:use #:cl)
  (:local-nicknames (#:console #:demiurge/console)
                    (#:ui #:ui-protocol)
                    (#:uit #:ui-backend-tui)
                    (#:tui #:tui-protocol))
  (:export #:*root* #:tutorial-text #:section #:*section* #:blocks #:blocks-as-lines #:stands-p
           #:*run* #:start-console #:end-console #:screen #:sees #:missing-from-screen
           #:click #:click-item #:type-text #:press #:scroll))

(in-package #:demiurge-tutorial/reader)

;;; The text ------------------------------------------------------------------------------

(defparameter *root* (uiop:pathname-directory-pathname #.(or *compile-file-truename* *load-truename*))
  "The directory tutorial.")

(defun tutorial-text ()
  (remove #\Return (uiop:read-file-string (merge-pathnames "../docs/TUTORIAL.md" *root*)
                                          :external-format :utf-8)))

(defun section (number)
  "The text of the step NUMBER: from its heading to the next."
  (let* ((text (tutorial-text))
         (start (or (search (format nil "~%## ~d. " number) text)
                    (error "The tutorial has no step ~d." number))))
    (subseq text start (search (format nil "~%## ") text :start2 (1+ start)))))

(defvar *section* nil "The text of the step that is being read.")

(defun stands-p (words)
  "Does WORDS stand in the step that is read?"
  (and (search words *section*) t))

(defun require-words (words)
  (unless (stands-p words)
    (error "The tutorial does not say ~s in this step:~%~a" words (subseq *section* 1 (position #\Newline *section* :start 1)))))

(defun blocks-as-lines (kind text)
  "The blocks of TEXT that are marked KIND, in their order, each a list of lines."
  (let ((blocks '()) (lines '()) (inside nil))
    (dolist (line (uiop:split-string text :separator '(#\Newline)) (nreverse blocks))
      (cond ((and (not inside) (string= line (format nil "```~a" kind))) (setf inside t lines '()))
            ((and inside (string= line "```"))
             (push (nreverse lines) blocks)
             (setf inside nil))
            (inside (push line lines))))))

(defun blocks (kind text)
  "The blocks of TEXT that are marked KIND, in their order, as texts."
  (mapcar (lambda (lines) (format nil "~{~a~^~%~}" lines)) (blocks-as-lines kind text)))

(defun squeezed (line)
  "LINE with one space for each run of them: how wide a column is does not count."
  (format nil "~{~a~^ ~}" (remove "" (uiop:split-string line :separator '(#\Space)) :test #'string=)))

(defun missing-line (lines screen)
  "The first of LINES that is not in SCREEN below the one before it, or NIL. A line may leave out
what stands left and right of it."
  (let ((rows (mapcar #'squeezed screen)))
    (dolist (line lines)
      (let* ((words (squeezed line))
             (found (member-if (lambda (row) (search words row)) rows)))
        (cond (found (setf rows (rest found)))
              ((string/= "" words) (return line)))))))

;;; The terminal --------------------------------------------------------------------------

(defparameter *cols* 120)
(defparameter *rows* 40)

(defvar *run* nil "The console that the reader looks at.")

(defun screen ()
  (mapcar (lambda (line) (string-right-trim " " line)) (uit:ui-tui-screen *run*)))

(defun sees (words)
  "Wait until the screen has WORDS: the space works on other threads."
  (loop repeat 3000
        do (ui:ui-run-step *run*)
           (when (find-if (lambda (line) (search words line)) (screen)) (return t))
           (sleep 0.01)
        finally (error "The console never showed ~s:~%~{~a~%~}" words (screen))))

(defun missing-from-screen (lines)
  "The first of LINES that does not come on the screen in ten seconds, or NIL. What happened can
be there a moment before the item it speaks of."
  (loop repeat 1000
        for missing = (missing-line lines (screen))
        while missing
        do (sleep 0.01)
           (ui:ui-run-step *run*)
        finally (return missing)))

(defun start-console (space)
  (setf *run* (ui:make-ui-run (console:make-console space "owner")
                              (uit:make-ui-tui-backend :cols *cols* :rows *rows* :clock :virtual)))
  (ui:ui-run-start *run*)
  (sees "You are owner"))

(defun end-console ()
  (when *run*
    (let ((console (ui:ui-run-program *run*)))
      (ui:ui-stop *run*)
      (console:close-console console))
    (setf *run* nil)))

(defun mouse (action button x y)
  (uit:ui-tui-input *run* (tui:make-mouse-message :action action :button button :x x :y y)))

(defun click-at (words)
  (sees words)
  (loop for line in (screen)
        for row from 0
        for col = (search words line)
        when col
          do (mouse :press :left (+ 2 col) row)
             (mouse :release :left (+ 2 col) row)
             (return (ui:ui-run-step *run*))))

(defun click (words)
  "Click on WORDS, which stand in the tutorial."
  (require-words words)
  (click-at words))

(defun click-item (name)
  "Click on the row of the item NAME on Home."
  (require-words name)
  (click-at (format nil " ~a  " name)))

(defun scroll (direction &optional (times 40))
  "Turn the wheel over the right side."
  (loop repeat times
        do (mouse :press direction (- *cols* 10) 14)
           (ui:ui-run-step *run*)))

(defun press (key &key text modifiers)
  (uit:ui-tui-input *run* (tui:make-key-message :key key :text text :modifiers modifiers
                                                :action :press))
  (ui:ui-run-step *run*))

(defun type-text (words)
  "Type WORDS, which stand in the tutorial."
  (require-words words)
  (loop for char across words
        do (press (if (char= char #\Space) :space (tui:char-key char))
                  :text (string char)
                  :modifiers (if (upper-case-p char) '(:shift) '()))))
