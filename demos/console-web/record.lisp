;;;; Films the script as console-web.mp4: the browsers as they are, and the terminal beside
;;;; them. No window opens. Needs Chrome, Chromium or Edge, and ffmpeg. See README.md.

(require :asdf)
;;; Compiler and load messages are not part of the output.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge-console-web-demo/film")
  (dolist (file '("../console/film.lisp" "../console-wire/script.lisp" "hand.lisp" "script.lisp"))
    (load (merge-pathnames file *load-truename*))))

(in-package #:demiurge/console-web/demo)

(defun picture (pane)
  "PANE as HTML: a picture of the page, or the cells of the terminal."
  (if (pane-seat pane)
      (format nil "<pre>~a</pre>"
              (demiurge/console/film:cells-html
               (coerce (getf (terminal-protocol:terminal-snapshot
                              (tui-backend-terminal:headless-tui-terminal
                               (wire-demo::seat-tui (pane-seat pane)))
                              :cells t)
                             :cells)
                       'list)))
      (format nil "<img src=\"data:image/png;base64,~a\">"
              (encoding-protocol:encode (browser:screenshot (pane-chrome pane)) :encoding :base64))))

(defun page (label panes lines)
  "The caption, amber for a step with panes and blue for one with answers only, and what it shows."
  (format nil "<!doctype html><meta charset=\"utf-8\"><style>html,body{margin:0;height:100%;background:~a;color:~a}p{margin:0;padding:12px 24px;height:48px;color:#111114;background:~a;font:17px/1.4 Helvetica,Arial,sans-serif}main{display:flex;justify-content:center;gap:24px;padding:14px 24px}h2{margin:0 0 6px;font:bold 15px Helvetica,Arial,sans-serif;color:#9a9aa2}img{display:block;height:~dpx;border:1px solid #44444c}pre{margin:0;padding:6px;border:1px solid #44444c;font:12px/17px Menlo,Consolas,monospace}pre.text{border:0;font:16px/28px Menlo,Consolas,monospace;white-space:pre-wrap}span{display:inline-block;width:7px;height:17px;vertical-align:top}</style><p>~a</p><main>~:{<div><h2>~a</h2>~a</div>~}~@[<pre class=\"text\">~{~a~%~}</pre>~]</main>"
          demiurge/console/film:*paper* demiurge/console/film:*ink*
          (if panes "#e0b060" "#8ab8e8")
          (if (rest panes) 425 720)
          (html-protocol:escape-text label)
          (loop for pane in panes
                collect (list (html-protocol:escape-text (pane-name pane)) (picture pane)))
          (mapcar #'html-protocol:escape-text lines)))

(let ((pages '()))
  (play (lambda (label panes lines)
          (push (cons (page label panes lines)
                      ;; time to read the line, and to look
                      (+ 2.0 (/ (length label) 35.0) (* 0.8 (length lines))))
                pages)))
  (demiurge/console/film:record-pages
   (nreverse pages)
   (merge-pathnames "console-web.mp4" (uiop:pathname-directory-pathname *load-truename*))
   1640 860))
