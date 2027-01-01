;;;; Films the script as lessons.mp4: the cells the terminal backend draws, with a caption for
;;;; each step. It needs Chrome or Chromium, and ffmpeg. Run it as README.md says.

(require :asdf)

;;; Compiler and load messages are not part of the output.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge-lessons-film")
  (load (merge-pathnames "../console/film.lisp" *load-truename*))
  (load (merge-pathnames "script.lisp" *load-truename*)))

(in-package #:demiurge/lessons/demo)

(defun screen-html (run)
  (let* ((backend (ui:ui-run-backend run))
         (canvas (tui:make-canvas (uit:ui-tui-backend-cols backend)
                                  (uit:ui-tui-backend-rows backend))))
    (uit:ui-tui-draw run canvas)
    (demiurge/console/film:cells-html
     (loop for y below (tui:canvas-rows canvas)
           collect (loop for x below (tui:canvas-cols canvas)
                         collect (tui:canvas-cell canvas x y))))))

(defun cut (text)
  (if (> (length text) 145) (concatenate 'string (subseq text 0 144) "…") text))

(defun page (label call told screen)
  "The caption, amber for a step of the owner and blue for the call of an agent, and the
screen."
  (format nil "<!doctype html><meta charset=\"utf-8\"><style>html,body{margin:0;height:100%;background:~a}p{margin:0;padding:10px 20px;height:72px;color:#111114;background:~a;font:17px/1.4 Helvetica,Arial,sans-serif}pre{margin:10px 24px;font:15px/19px Menlo,Consolas,monospace}span{display:inline-block;width:9px;height:19px;vertical-align:top}code{font:14px/1.5 Menlo,Consolas,monospace;white-space:nowrap}</style><p>~a~@[<br><code>~a</code>~]~@[<br><code>=&gt; ~a</code>~]</p><pre>~a</pre>"
          demiurge/console/film:*paper* (if call "#8ab8e8" "#e0b060")
          (html-protocol:escape-text label)
          (and call (html-protocol:escape-text (cut call)))
          (and told (html-protocol:escape-text (cut told)))
          screen))

(let ((pages '()))
  (play (lambda (run label call told)
          (push (cons (page label call told (screen-html run))
                      ;; time to read the line, and to look
                      (+ 1.8 (/ (length label) 35.0) (if call 1.5 0)))
                pages)))
  (demiurge/console/film:record-pages
   (nreverse pages)
   (merge-pathnames "lessons.mp4" (uiop:pathname-directory-pathname *load-truename*))
   1280 600))
