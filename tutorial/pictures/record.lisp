;;;; Paints the pictures of docs/TUTORIAL.md, docs/tutorial/*.png: what the terminal shows at
;;;; some of its steps. It needs Chrome or Chromium, and ffmpeg. No window opens. In this
;;;; directory (on Windows with cl-repo.cmd):
;;;;
;;;;     cl-repo ros run --load record.lisp --quit

(require :asdf)

;;; Compiler and load messages are not part of the output.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge-tutorial-pictures")
  (dolist (file '("../../demos/console/film.lisp" "../models.lisp" "../house.lisp" "../visitor.lisp"
                  "../reader.lisp" "../steps.lisp"))
    (load (merge-pathnames file *load-truename*))))

(defpackage #:demiurge-tutorial/pictures
  (:use #:cl #:demiurge-tutorial/reader #:demiurge-tutorial/steps)
  (:local-nicknames (#:film #:demiurge/console/film)
                    (#:browser #:stack-browser)
                    (#:ffmpeg #:stack-browser/record)
                    (#:ui #:ui-protocol)
                    (#:uit #:ui-backend-tui)
                    (#:tui #:tui-protocol)))

(in-package #:demiurge-tutorial/pictures)

(defparameter *pictures*
  '((:how . "how-do-we-know") (:proposal . "do-it") (:follows . "draft"))
  "The screens that are painted, and the names of their files.")

(defparameter *width* 1130)
(defparameter *height* 600)

(defun page ()
  (let* ((backend (ui:ui-run-backend *run*))
         (canvas (tui:make-canvas (uit:ui-tui-backend-cols backend)
                                  (uit:ui-tui-backend-rows backend))))
    (uit:ui-tui-draw *run* canvas)
    (format nil "<!doctype html><meta charset=\"utf-8\"><style>html,body{margin:0;height:100%;background:~a}pre{margin:12px 24px;font:15px/19px Menlo,Consolas,monospace}span{display:inline-block;width:9px;height:19px;vertical-align:top}</style><pre>~a</pre>"
            film:*paper*
            (film:cells-html
             (loop for y below (tui:canvas-rows canvas)
                   collect (loop for x below (tui:canvas-cols canvas)
                                 collect (tui:canvas-cell canvas x y)))))))

(defun paint (chrome directory name)
  (let ((html (merge-pathnames "screen.html" directory))
        (whole (merge-pathnames "screen.png" directory))
        (target (merge-pathnames (format nil "../docs/tutorial/~a.png" name) *root*)))
    (ensure-directories-exist target)
    (with-open-file (out html :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (page) out))
    (browser:navigate chrome (format nil "file:///~a" (string-left-trim
                                                       "/" (substitute #\/ #\\ (uiop:native-namestring html)))))
    (with-open-file (out whole :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
      (write-sequence (browser:screenshot chrome) out))
    ;; few colours, so a palette is enough
    (ffmpeg:run-ffmpeg (list "-y" "-loglevel" "error" "-i" (uiop:native-namestring whole)
                             "-vf" (format nil "crop=~d:~d:0:0,split[a][b];[a]palettegen[p];[b][p]paletteuse"
                                           *width* *height*)
                             (uiop:native-namestring target)))
    (format t "~a~%" (file-namestring target))))

(let* ((directory (merge-pathnames (format nil "demiurge-tutorial-pictures-~36r/"
                                           (random (expt 36 10) (make-random-state t)))
                                   (uiop:temporary-directory)))
       (house (make-my-house (merge-pathnames "my-house/" directory)))
       (chrome (browser:launch-browser
                :args (list (format nil "--window-size=~d,~d" (+ *width* 40) (+ *height* 120))
                            "--hide-scrollbars"))))
  (unwind-protect
       (let ((*look* (lambda (name)
                       (let ((picture (cdr (assoc name *pictures*))))
                         (when picture (paint chrome directory picture))))))
         (at-the-terminal house (lambda ()
                                  (dolist (number '(1 2 3 4 5 6 7)) (follow-step number house)))))
    (browser:close-browser chrome)
    (uiop:delete-directory-tree directory :validate t)))
