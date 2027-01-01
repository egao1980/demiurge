;;;; Films the release desk as desk.mp4: the console of the owner, and above it what is being
;;;; done and by which part. The screens are drawn by a browser without a window. README.md
;;;; says how to run it.

(require :asdf)

;;; Compiler and load messages are not part of the output.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge-desk-film")
  (load (merge-pathnames "../console/film.lisp" *load-truename*))
  (load (merge-pathnames "desk.lisp" *load-truename*))
  (load (merge-pathnames "job.lisp" *load-truename*)))

(in-package #:demiurge/desk)

(defun screen-cells (seat)
  (coerce (getf (terminal-protocol:terminal-snapshot
                 (terminal:headless-tui-terminal (seat-tui seat)) :cells t)
                :cells)
          'list))

(defun page (who text lines seat)
  "What is done, by which part, what came of it, and the console of the owner."
  (format nil "<!doctype html><meta charset=\"utf-8\"><style>html,body{margin:0;height:100%;background:~a;color:~a;font-family:Helvetica,Arial,sans-serif}header{padding:10px 24px;height:62px;color:#111114;background:#e0b060;font-size:17px;line-height:1.3}header b{display:block;font-size:13px;margin-bottom:3px}pre{margin:0;font:12px/17px Consolas,Menlo,monospace}pre.said{padding:10px 24px;height:119px;overflow:hidden;color:#8ab8e8;font-size:13px;white-space:pre-wrap}pre.screen{margin:0 24px;padding:6px;border:1px solid #44444c}span{display:inline-block;width:7px;height:17px;vertical-align:top}</style><header><b>~a</b>~a</header><pre class=\"said\">~{~a~%~}</pre><pre class=\"screen\">~a</pre>"
          demiurge/console/film:*paper* demiurge/console/film:*ink*
          (html-protocol:escape-text who)
          (html-protocol:escape-text text)
          (mapcar #'html-protocol:escape-text lines)
          (demiurge/console/film:cells-html (screen-cells seat))))

(log-protocol:set-level :error)

(let ((pages '()))
  (call-with-desk #'work
                  :voice (lambda (desk who text lines)
                           ;; the terminal is told over the wire, a moment after the board
                           (sleep 0.5)
                           (push (cons (page who text lines (desk-terminal desk))
                                       ;; time to read the lines, and to look
                                       (+ 1.0 (/ (length text) 50.0) (* 0.35 (length lines))))
                                 pages)))
  (demiurge/console/film:record-pages
   (nreverse pages)
   (merge-pathnames "desk.mp4" (uiop:pathname-directory-pathname *load-truename*))
   1116 1092))
