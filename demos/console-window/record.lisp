;;;; The console in a window of its own, filmed as console-window.mp4, and demo-output.txt with
;;;; what it said. For a display that nobody sees: see README.md. Needs ffmpeg, and Chrome or
;;;; Chromium for the captions.

(require :asdf)

(unless (and (uiop:featurep :linux) (uiop:getenvp "DEMIURGE_WINDOW_TESTS") (uiop:getenvp "DISPLAY"))
  (error "This opens a window. Run it on Linux under Xvfb, with DEMIURGE_WINDOW_TESTS=1."))

(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-asd (merge-pathnames "../console-web/demiurge-console-web-demo.asd" *load-truename*))
  (asdf:load-system "demiurge-console-web-demo/film")
  (asdf:load-system "demiurge/console/window")
  (dolist (file '("../console/film.lisp" "../console-wire/script.lisp"))
    (load (merge-pathnames file *load-truename*))))

(defpackage #:demiurge/console-window/demo
  (:use #:cl)
  (:local-nicknames (#:window #:demiurge/console/window)
                    (#:wire-demo #:demiurge/console-wire/demo)
                    (#:webview #:ui-backend-webview)
                    (#:film #:demiurge/console/film)
                    (#:image #:image-protocol)
                    (#:bt2 #:bordeaux-threads-2)
                    (#:ui #:ui-protocol)))

(in-package #:demiurge/console-window/demo)

(defparameter *here* (uiop:pathname-directory-pathname *load-truename*))

(defun until (function what)
  (loop repeat 3000
        do (let ((value (funcall function))) (when value (return value)))
           (sleep 0.01)
        finally (error "It never came: ~a" what)))

(defun outline (run) (ui:ui-tree-text (ui:ui-tree :run run) :data t))

(defun shows (run text)
  (until (lambda () (search text (outline run))) text))

(defun person (run path event &rest payload)
  "What the person at the window does."
  (apply #'webview:webview-inject run path event payload))

(defun row (run name)
  "Where the table of items has NAME."
  (let* ((text (outline run))
         (key (search (format nil " key ~s" name) text)))
    (parse-integer text :start (1+ (position #\# text :end key :from-end t)) :end key)))

(defun play (run stage)
  (shows run "Initech")
  (funcall stage "The console in a window of its own. The one-time token went to it on its standard input"
           "Nothing needs you.")
  (person run '("main" "body" "tabs" "home" "entries") :activate (row run "timings"))
  (shows run "heading \"timings\"")
  (funcall stage "An item, as in the terminal and in a browser" "owner wrote it.")
  (person run '("main" "commands" "exact") :click)
  (shows run "Plain words")
  (funcall stage "Exact terms: the program's own words beside the plain ones" "Plain words")
  (person run '("main" "commands" "lisp") :click)
  (shows run "The Lisp console is not in the browser yet.")
  (funcall stage "It is a page, so the Lisp console is not in it"
           "The Lisp console is not in the browser yet. Use a terminal."))

(defun picture (run before)
  "The window of RUN once it is drawn: another picture than BEFORE, and twice the same."
  (flet ((look () (ui:ui-capture '("main") :run run))
         (same-p (one other)
           (and one (equalp (image:image-pixels one) (image:image-pixels other)))))
    (let ((last nil))
      (until (lambda ()
               (let ((now (look)))
                 (if (and (same-p last now) (not (same-p before now)))
                     now
                     (progn (setf last now) nil))))
             "a picture of the window"))))

(defun page (label picture)
  (format nil "<!doctype html><meta charset=\"utf-8\"><style>html,body{margin:0;height:100%;background:~a}p{margin:0;padding:12px 24px;height:48px;color:#111114;background:#e0b060;font:17px/1.4 Helvetica,Arial,sans-serif}img{display:block;margin:16px auto;max-width:1160px;max-height:740px;border:1px solid #44444c}</style><p>~a</p><img src=\"data:image/png;base64,~a\">"
          film:*paper* (html-protocol:escape-text label)
          (encoding-protocol:encode (image:encode-image picture :png) :encoding :base64)))

(defun make-film ()
  (let ((pages '()))
    (with-open-file (out (merge-pathnames "demo-output.txt" *here*)
                         :direction :output :if-exists :supersede :external-format :utf-8)
      (wire-demo::call-with-demo-space
       (lambda (space)
         (let* ((name "console-window-demo") (number 0) (before nil)
                (thread (bt2:make-thread
                         (lambda ()
                           (window:run-window-console space "owner" :name name :agent-access :read)))))
           (unwind-protect
                (let ((run (until (lambda () (ui:find-ui-run name)) "the run")))
                  (until (lambda () (eql 1 (webview:webview-backend-views (ui:ui-run-backend run))))
                         "the window")
                  (play run
                        (lambda (label said)
                          (shows run said)
                          ;; the window draws what the program has said
                          (format out "~d. ~a~%   ~a~%~%" (incf number) label said)
                          (setf before (picture run before)
                                pages (cons (cons (page label before) 4.0) pages)))))
             (let ((run (ui:find-ui-run name))) (when run (ui:ui-stop run)))
             (bt2:join-thread thread))
           (format out "Done. The window is closed.~%")))))
    (film:record-pages (nreverse pages) (merge-pathnames "console-window.mp4" *here*) 1280 600)))

(make-film)
