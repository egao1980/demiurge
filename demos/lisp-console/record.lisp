;;;; Films the script as lisp-console.mp4: the cells the terminal backend draws, as pictures
;;;; of a browser without a window. See README.md.

(require :asdf)

;;; Compiler and load messages are not part of the output.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge-lisp-console-film")
  (load (merge-pathnames "../console/film.lisp" *load-truename*))
  (load (merge-pathnames "script.lisp" *load-truename*)))

(defpackage #:demiurge/lisp-console/demo-film
  (:use #:cl)
  (:local-nicknames (#:demo #:demiurge/lisp-console/demo)
                    (#:film #:demiurge/console/film)
                    (#:ui #:ui-protocol)
                    (#:uit #:ui-backend-tui)
                    (#:tui #:tui-protocol)))

(in-package #:demiurge/lisp-console/demo-film)

(defun screen-html (run)
  (let* ((backend (ui:ui-run-backend run))
         (canvas (tui:make-canvas (uit:ui-tui-backend-cols backend)
                                  (uit:ui-tui-backend-rows backend))))
    (uit:ui-tui-draw run canvas)
    (film:cells-html (loop for y below (tui:canvas-rows canvas)
                           collect (loop for x below (tui:canvas-cols canvas)
                                         collect (tui:canvas-cell canvas x y))))))

(defun page (label screen)
  "The caption and the screen."
  (format nil "<!doctype html><meta charset=\"utf-8\"><style>html,body{margin:0;height:100%;background:~a}p{margin:0;padding:10px 20px;height:26px;color:#111114;background:#e0b060;font:17px/1.4 Helvetica,Arial,sans-serif}pre{margin:10px 24px;font:15px/19px Menlo,Consolas,monospace}span{display:inline-block;width:9px;height:19px;vertical-align:top}</style><p>~a</p><pre>~a</pre>"
          film:*paper* (html-protocol:escape-text label) screen))

(defun screens ()
  "((page . seconds) ...), one for each step."
  (let ((pages '()))
    (demo:call-with-demo-space
     (lambda (s)
       (demo:play s (lambda (run label)
                      (push (cons (page label (screen-html run))
                                  ;; time to read the line, and to look
                                  (+ 1.6 (/ (length label) 36.0)))
                            pages)))))
    (nreverse pages)))

(film:record-pages (screens)
                   (merge-pathnames "lisp-console.mp4"
                                    (uiop:pathname-directory-pathname *load-truename*))
                   1240 800)
