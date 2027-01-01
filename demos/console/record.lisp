;;;; Films the script: the cells the terminal backend draws after each step, painted by a
;;;; headless browser and joined by ffmpeg into console.mp4. No window opens. Needs Chrome
;;;; or Chromium, and ffmpeg. See README.md.

(require :asdf)

(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge-console-film")
  (load (merge-pathnames "script.lisp" *load-truename*)))

(defpackage #:demiurge/console/film
  (:use #:cl)
  (:local-nicknames (#:demo #:demiurge/console/demo)
                    (#:ui #:ui-protocol)
                    (#:uit #:ui-backend-tui)
                    (#:tui #:tui-protocol)
                    (#:tp #:terminal-protocol)
                    (#:browser #:stack-browser)
                    (#:film #:stack-browser/record)))

(in-package #:demiurge/console/film)

(defparameter *directory* (uiop:pathname-directory-pathname *load-truename*))
(defparameter *width* 1280)
(defparameter *height* 560)
(defparameter *ink* "#ededf0")
(defparameter *paper* "#111114")

(defun cell-css (style)
  (let ((ink *ink*) (paper *paper*))
    (when (tp:style-inverse style) (rotatef ink paper))
    (format nil "color:~a;background:~a~:[~;;font-weight:bold~]~:[~;;opacity:.45~]~:[~;;text-decoration:underline~]"
            ink paper (tp:style-bold style) (tp:style-faint style) (tp:style-underline style))))

(defun screen-html (run)
  (let* ((backend (ui:ui-run-backend run))
         (canvas (tui:make-canvas (uit:ui-tui-backend-cols backend)
                                  (uit:ui-tui-backend-rows backend))))
    (uit:ui-tui-draw run canvas)
    (with-output-to-string (out)
      (dotimes (y (tui:canvas-rows canvas))
        (dotimes (x (tui:canvas-cols canvas))
          (let* ((cell (tui:canvas-cell canvas x y))
                 (text (tp:cell-text cell)))
            (unless (eq :spacer (tp:cell-width cell))
              (format out "<span style=\"~a\">~a</span>" (cell-css (tp:cell-style cell))
                      (html-protocol:escape-text (if (plusp (length text)) text " "))))))
        (terpri out)))))

(defun page (label told screen)
  "The caption, amber for a step of the person and blue for one of the agent, and the screen."
  (format nil "<!doctype html><meta charset=\"utf-8\"><style>html,body{margin:0;height:100%;background:~a}p{margin:0;padding:10px 20px;height:50px;color:#111114;background:~a;font:17px/1.4 Helvetica,Arial,sans-serif}pre{margin:10px 24px;font:15px/19px Menlo,Consolas,monospace}span{display:inline-block;width:9px;height:19px;vertical-align:top}code{font:14px/1.4 Menlo,Consolas,monospace}</style><p>~a~@[<br><code>=&gt; ~a</code>~]</p><pre>~a</pre>"
          *paper* (if told "#8ab8e8" "#e0b060") (html-protocol:escape-text label)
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

(defun file-url (path)
  (format nil "file:///~a" (string-left-trim "/" (substitute #\/ #\\ (uiop:native-namestring path)))))

(defun write-frame (chrome directory index page)
  (let ((html (merge-pathnames "screen.html" directory))
        (frame (merge-pathnames (format nil "frame-~3,'0d.png" index) directory)))
    (with-open-file (out html :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string page out))
    (browser:navigate chrome (file-url html))
    (with-open-file (out frame :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
      (write-sequence (browser:screenshot chrome) out))
    frame))

(defun film (chrome directory screens target)
  (let ((list (merge-pathnames "frames.txt" directory))
        (frames (loop for (page) in screens
                      for index from 0
                      collect (write-frame chrome directory index page))))
    (with-open-file (out list :direction :output :if-exists :supersede)
      (loop for frame in frames
            for (nil . seconds) in screens
            do (format out "file '~a'~%duration ~,3f~%" (file-namestring frame) seconds))
      ;; ffmpeg's list wants the last picture twice
      (format out "file '~a'~%" (file-namestring (first (last frames)))))
    (film:run-ffmpeg
     (list "-y" "-loglevel" "error" "-f" "concat" "-i" (uiop:native-namestring list)
           "-vf" (format nil "crop=~d:~d:0:0,fps=15,format=yuv420p" *width* *height*)
           "-c:v" "libx264" "-movflags" "+faststart" (uiop:native-namestring target)))))

(defun record ()
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "demiurge-console-film-~36r"
                                             (random (expt 36 10) (make-random-state t)))
                                     (uiop:temporary-directory))))
        (target (merge-pathnames "console.mp4" *directory*))
        (chrome (browser:launch-browser
                 :args (list (format nil "--window-size=~d,~d" (+ *width* 40) (+ *height* 120))
                             "--hide-scrollbars"))))
    (ensure-directories-exist directory)
    (unwind-protect (film chrome directory (screens) target)
      (browser:close-browser chrome)
      (uiop:delete-directory-tree directory :validate t))
    (format t "~a~%" (file-namestring target))))

(record)
