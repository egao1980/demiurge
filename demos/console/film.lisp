;;;; Pictures of terminals as a film: the cells of a terminal, painted by a headless browser
;;;; and joined by ffmpeg. No window opens. Needs Chrome or Chromium, and ffmpeg. Shared by
;;;; the demos that film the console; the systems are those of demiurge-console-film.asd.

(defpackage #:demiurge/console/film
  (:use #:cl)
  (:local-nicknames (#:tp #:terminal-protocol)
                    (#:browser #:stack-browser)
                    (#:film #:stack-browser/record))
  (:export #:*ink* #:*paper* #:cells-html #:record-pages))

(in-package #:demiurge/console/film)

(defparameter *ink* "#ededf0")
(defparameter *paper* "#111114")

(defun cell-css (style)
  (let ((ink *ink*) (paper *paper*))
    (when (tp:style-inverse style) (rotatef ink paper))
    (format nil "color:~a;background:~a~:[~;;font-weight:bold~]~:[~;;opacity:.45~]~:[~;;text-decoration:underline~]"
            ink paper (tp:style-bold style) (tp:style-faint style) (tp:style-underline style))))

(defun cells-html (rows)
  "ROWS, a list of sequences of cells, as spans for a <pre>."
  (with-output-to-string (out)
    (dolist (row rows)
      (map nil (lambda (cell)
                 (let ((text (tp:cell-text cell)))
                   (unless (eq :spacer (tp:cell-width cell))
                     (format out "<span style=\"~a\">~a</span>" (cell-css (tp:cell-style cell))
                             (html-protocol:escape-text (if (plusp (length text)) text " "))))))
           row)
      (terpri out))))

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

(defun film (chrome directory pages target width height)
  (let ((list (merge-pathnames "frames.txt" directory))
        (frames (loop for (page) in pages
                      for index from 0
                      collect (write-frame chrome directory index page))))
    (with-open-file (out list :direction :output :if-exists :supersede)
      (loop for frame in frames
            for (nil . seconds) in pages
            do (format out "file '~a'~%duration ~,3f~%" (file-namestring frame) seconds))
      ;; ffmpeg's list wants the last picture twice
      (format out "file '~a'~%" (file-namestring (first (last frames)))))
    (film:run-ffmpeg
     (list "-y" "-loglevel" "error" "-f" "concat" "-i" (uiop:native-namestring list)
           "-vf" (format nil "crop=~d:~d:0:0,fps=15,format=yuv420p" width height)
           "-c:v" "libx264" "-movflags" "+faststart" (uiop:native-namestring target)))))

(defun record-pages (pages target width height)
  "PAGES, a list of (html . seconds), as the film TARGET of WIDTH by HEIGHT pixels."
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "demiurge-console-film-~36r"
                                             (random (expt 36 10) (make-random-state t)))
                                     (uiop:temporary-directory))))
        (chrome (browser:launch-browser
                 :args (list (format nil "--window-size=~d,~d" (+ width 40) (+ height 120))
                             "--hide-scrollbars"))))
    (ensure-directories-exist directory)
    (unwind-protect (film chrome directory pages target width height)
      (browser:close-browser chrome)
      (uiop:delete-directory-tree directory :validate t))
    (format t "~a~%" (file-namestring target))))
