;;;; Films the script as console-wire.mp4, two terminals side by side. No window opens. Needs
;;;; Chrome or Chromium, and ffmpeg. See README.md.

(require :asdf)
;;; Compiler and load messages are not part of the output.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge-console-wire-film")
  (load (merge-pathnames "../console/film.lisp" *load-truename*))
  (load (merge-pathnames "script.lisp" *load-truename*)))

(in-package #:demiurge/console-wire/demo)

(defun screen-cells (seat)
  (coerce (getf (terminal-protocol:terminal-snapshot
                 (terminal:headless-tui-terminal (seat-tui seat)) :cells t)
                :cells)
          'list))

(defun page (label seats lines)
  "The caption, amber for a step with terminals and blue for one with answers only, and what
it shows."
  (format nil "<!doctype html><meta charset=\"utf-8\"><style>html,body{margin:0;height:100%;background:~a;color:~a}p{margin:0;padding:12px 24px;height:48px;color:#111114;background:~a;font:17px/1.4 Helvetica,Arial,sans-serif}main{display:flex;gap:24px;padding:14px 24px}h2{margin:0 0 6px;font:bold 15px Helvetica,Arial,sans-serif;color:#9a9aa2}pre{margin:0;padding:6px;border:1px solid #44444c;font:12px/17px Menlo,Consolas,monospace}pre.text{border:0;font:16px/28px Menlo,Consolas,monospace;white-space:pre-wrap}span{display:inline-block;width:7px;height:17px;vertical-align:top}</style><p>~a</p><main>~:{<div><h2>~a</h2><pre>~a</pre></div>~}~@[<pre class=\"text\">~{~a~%~}</pre>~]</main>"
          demiurge/console/film:*paper* demiurge/console/film:*ink*
          (if seats "#e0b060" "#8ab8e8")
          (html-protocol:escape-text label)
          (loop for seat in seats
                collect (list (html-protocol:escape-text (seat-name seat))
                              (demiurge/console/film:cells-html (screen-cells seat))))
          (mapcar #'html-protocol:escape-text lines)))

(let ((pages '()))
  (play (lambda (label seats lines)
          (push (cons (page label seats lines)
                      ;; time to read the line, and to look
                      (+ 2.0 (/ (length label) 35.0) (* 0.8 (length lines))))
                pages)))
  (demiurge/console/film:record-pages
   (nreverse pages)
   (merge-pathnames "console-wire.mp4" (uiop:pathname-directory-pathname *load-truename*))
   1450 480))
