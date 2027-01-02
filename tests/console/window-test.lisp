(defpackage #:demiurge/console/window/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:console #:demiurge/console)
                    (#:window #:demiurge/console/window)
                    (#:space #:demiurge/space)
                    (#:webview #:ui-backend-webview)
                    (#:image #:image-protocol)
                    (#:bt2 #:bordeaux-threads-2)
                    (#:ui #:ui-protocol))
  (:documentation "The console in a window of its own, docs/CONSOLE-WEB.md. A window belongs on no
somebody's desktop: these run on Linux only, where the display can be one that nobody sees (Xvfb),
and only with DEMIURGE_WINDOW_TESTS=1."))

(in-package #:demiurge/console/window/tests)

(defun display-p () (and (uiop:getenvp "DISPLAY") t))

(defun why-not (&key display)
  "Why a test does not run here, or NIL. DISPLAY: whether it is for a machine with one."
  (cond ((not (uiop:getenvp "DEMIURGE_WINDOW_TESTS")) "DEMIURGE_WINDOW_TESTS is not set: it opens a window")
        ((not (uiop:featurep :linux)) "only on Linux can a window be opened where nobody sits")
        ((and display (not (display-p))) "there is no display")
        ((and (not display) (display-p)) "there is a display")))

(defun soon (function)
  (loop repeat 6000
        do (let ((value (funcall function))) (when value (return value)))
           (sleep 0.01)))

(defun call-with-demo-space (function)
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "console-window-~36r" (random (expt 36 8) (make-random-state t)))
                                     (uiop:temporary-directory))))
        (source (asdf:system-relative-pathname "demiurge" "demos/console-wire/incident/")))
    (dolist (file '("space.toml" "rules/space.policy"))
      (ensure-directories-exist (merge-pathnames file directory))
      (uiop:copy-file (merge-pathnames file source) (merge-pathnames file directory)))
    (unwind-protect
         (let ((space (space:open-space (space:load-space directory))))
           (unwind-protect
                (progn (space:space-write space "owner" :report "The build takes two minutes.")
                       (funcall function space))
             (space:close-space space)))
      (uiop:delete-directory-tree directory :validate t))))

(defun call-with-window (function space &rest options &key browser &allow-other-keys)
  "Call FUNCTION with the run of a console in a window, and close it. BROWSER: where there is no
window, take the restart that goes on in a browser. Returns the error that ended it, or NIL."
  (let* ((name (format nil "console-window-~36r" (random (expt 36 8) (make-random-state t))))
         (failure nil)
         (thread (bt2:make-thread
                  (lambda ()
                    (handler-case
                        (handler-bind ((webview:webview-mode-unavailable
                                         (lambda (condition)
                                           (when browser
                                             (invoke-restart
                                              (find-restart 'webview:use-browser condition))))))
                          (apply #'window:run-window-console space "owner" :name name
                                 (uiop:remove-plist-key :browser options)))
                      (error (condition) (setf failure condition))))
                  :name name)))
    (unwind-protect
         (let ((run (soon (lambda ()
                            (or failure
                                (let ((run (ui:find-ui-run name)))
                                  (and run (webview:webview-backend-url (ui:ui-run-backend run))
                                       run)))))))
           (unless failure (funcall function run)))
      (let ((run (ui:find-ui-run name))) (when run (ui:ui-stop run)))
      (bt2:join-thread thread))
    failure))

(defun says-p (run text)
  (and (search text (ui:ui-tree-text (ui:ui-tree :run run) :data t)) t))

(defun shades (image)
  "How many values the samples of IMAGE have: an empty window has a few."
  (let ((pixels (image:image-pixels image)) (seen '()))
    (loop for index from 0 below (array-total-size pixels) by 97
          do (pushnew (row-major-aref pixels index) seen))
    (length seen)))

(deftest the-console-in-a-window
  (let ((reason (why-not :display t)))
    (if reason
        (skip reason)
        (call-with-demo-space
         (lambda (space)
           (ok (null (call-with-window
                      (lambda (run)
                        (let ((backend (ui:ui-run-backend run)))
                          (ok (eq :helper (webview:webview-backend-mode backend)))
                          (ok (soon (lambda () (eql 1 (webview:webview-backend-views backend))))
                              "the window has the page, by the token that nobody else saw")
                          (ok (soon (lambda () (says-p run "The build takes two minutes."))))
                          (ok (console:console-in-page-p (ui:ui-run-program run)))
                          (ok (soon (lambda () (< 8 (shades (ui:ui-capture '("main") :run run)))))
                              "and shows something")))
                      space :agent-access :act)))
           (ok (notany (lambda (id) (typep id 'console:console))
                       (blackboard-protocol:list-section-write-interceptors
                        (space:space-board space)))
               "a window that was closed leaves nothing on the board"))))))

(deftest no-display-no-window
  (let ((reason (why-not)))
    (if reason
        (skip reason)
        (call-with-demo-space
         (lambda (space)
           (ok (typep (call-with-window #'identity space) 'webview:webview-mode-unavailable))
           (testing "the restart goes on in a browser"
             (let ((address nil))
               (ok (null (call-with-window
                          (lambda (run)
                            (ok (eq :browser (webview:webview-backend-mode (ui:ui-run-backend run))))
                            (ok (soon (lambda () (says-p run "The build takes two minutes."))))
                            (ok (eql 0 (search "http://127.0.0.1:" address))))
                          space :browser t :agent-access :read
                          :open (lambda (url) (setf address url))))))))))))
