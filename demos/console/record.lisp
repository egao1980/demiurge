;;;; Films the script: the cells the terminal backend draws after each step, as console.mp4.
;;;; No window opens. Needs Chrome or Chromium, and ffmpeg. See README.md.

(require :asdf)
;;; Compiler and load messages are not part of the output.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge-console-film")
  (load (merge-pathnames "film.lisp" *load-truename*))
  (load (merge-pathnames "script.lisp" *load-truename*)))

(defpackage #:demiurge/console/demo-film
  (:use #:cl)
  (:local-nicknames (#:demo #:demiurge/console/demo)
                    (#:film #:demiurge/console/film)
                    (#:ui #:ui-protocol)
                    (#:uit #:ui-backend-tui)
                    (#:tui #:tui-protocol)))

(in-package #:demiurge/console/demo-film)

(defun screen-html (run)
  (let* ((backend (ui:ui-run-backend run))
         (canvas (tui:make-canvas (uit:ui-tui-backend-cols backend)
                                  (uit:ui-tui-backend-rows backend))))
    (uit:ui-tui-draw run canvas)
    (film:cells-html (loop for y below (tui:canvas-rows canvas)
                           collect (loop for x below (tui:canvas-cols canvas)
                                         collect (tui:canvas-cell canvas x y))))))

(defun page (label told screen)
  "The caption, amber for a step of the person and blue for one of the agent, and the screen."
  (format nil "<!doctype html><meta charset=\"utf-8\"><style>html,body{margin:0;height:100%;background:~a}p{margin:0;padding:10px 20px;height:50px;color:#111114;background:~a;font:17px/1.4 Helvetica,Arial,sans-serif}pre{margin:10px 24px;font:15px/19px Menlo,Consolas,monospace}span{display:inline-block;width:9px;height:19px;vertical-align:top}code{font:14px/1.4 Menlo,Consolas,monospace}</style><p>~a~@[<br><code>=&gt; ~a</code>~]</p><pre>~a</pre>"
          film:*paper* (if told "#8ab8e8" "#e0b060") (html-protocol:escape-text label)
          (and told (html-protocol:escape-text told)) screen))

(defun screens ()
  "((page . seconds) ...), one for each step."
  (let ((pages '()))
    (demo:call-with-demo-space
     (lambda (s)
       (let ((run (demo:start s)))
         (unwind-protect
              (demo:play s run (lambda (label told)
                                 (push (cons (page label told (screen-html run))
                                             ;; time to read the line, and to look
                                             (+ 1.2 (/ (length label) 40.0)))
                                       pages)))
           (demo:finish run)))))
    (nreverse pages)))

(film:record-pages (screens)
                   (merge-pathnames "console.mp4" (uiop:pathname-directory-pathname *load-truename*))
                   1280 660)
