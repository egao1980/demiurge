;;;; A person at a browser, for the scripts that were written for a person at a terminal:
;;;; ../console, ../console-drafts and ../assistant. The browser is headless: no window opens,
;;;; and nobody's mouse or keyboard is used. Needs Chrome, Chromium or Edge.
;;;;
;;;; A script says START, SETTLE, CLICK, PRESS, TYPE-TEXT, SCROLL and FINISH. WITH-BROWSER-HAND
;;;; puts these in the place of its own for the time of its body, so the script stays one. A
;;;; text like "[ Save ]" is the button Save, as the terminal shows it.

(defpackage #:demiurge/console-web/hand
  (:use #:cl)
  (:local-nicknames (#:console #:demiurge/console)
                    (#:web #:demiurge/console/web)
                    (#:webview #:ui-backend-webview)
                    (#:browser #:stack-browser)
                    (#:bt2 #:bordeaux-threads-2)
                    (#:ui #:ui-protocol))
  (:export #:with-browser-hand #:call-with-browser-hand #:open-browser #:chrome #:until
           #:page-text #:outline #:bare #:shows-p #:click-in #:press-in #:type-in
           #:*size* #:*patience*))

(in-package #:demiurge/console-web/hand)

(defparameter *size* '(1280 . 800) "Width and height of the page.")
(defparameter *patience* 30 "Seconds to wait for what should come.")

(defvar *chrome* nil "The browser of the script that plays.")
(defvar *thread* nil "The thread of its run.")

(defun chrome () *chrome*)

(defun until (function what)
  "The value of FUNCTION once it is true. WHAT says what was waited for, when it never came."
  (loop with end = (+ (get-internal-real-time)
                      (* *patience* internal-time-units-per-second))
        do (let ((value (handler-case (funcall function)
                          ;; the page changed under it
                          (browser:browser-error () nil))))
             (when value (return value)))
           (when (> (get-internal-real-time) end)
             (error "~a~%~a" (if (functionp what) (funcall what) what)
                    (and *chrome* (page-text *chrome*))))
           (sleep 0.01)))

(defun bare (text)
  "TEXT without spaces: a terminal pads and breaks lines, a browser does it in its own way."
  (remove-if (lambda (char) (member char '(#\Space #\Newline #\Return #\Tab #\No-break_space)))
             text))

;;; What the page shows, and where

(defparameter *script*
  (uiop:read-file-string (merge-pathnames "hand.js" *load-truename*) :external-format :utf-8)
  "What reads the page as a person does.")

(defun literal (string) (json-protocol:encode string))

(defun ask (chrome format &rest arguments)
  (browser:eval-js chrome (format nil "~a.~?" *script* format arguments)))

(defun page-text (chrome)
  "What CHROME shows, a line for each block, with buttons and boxes as a terminal has them."
  (ask chrome "text()"))

(defun outline (run)
  (ui:ui-tree-text (ui:ui-tree :run run) :data t))

;;; What the person does

(defun up-to-date-p (chrome run)
  (eql (ask chrome "commit()") (webview:webview-backend-commit (ui:ui-run-backend run))))

(defun rest-a-moment (chrome run)
  "Wait until what the person did has arrived and the page shows what came of it: what is under
the mouse may move with it."
  (until (lambda ()
           (and (ask chrome "told()")
                ;; twice: the commit comes after all that was queued before the first
                (loop repeat 2 always (ui:ui-call (constantly t) :run run :wait t))
                (up-to-date-p chrome run)))
         "The page is behind the program."))

(defun shows-p (chrome run text)
  "Does the page show TEXT? What a script takes from the outline of the program, such as a role
with a name, counts once the page is as far as the program."
  (or (search (bare text) (bare (page-text chrome)))
      (and run (search text (outline run)) (up-to-date-p chrome run))))

(defun click-in (chrome text &key right)
  "The mouse on TEXT, once it is there."
  (until (lambda ()
           (and (ask chrome "find(~a, ~:[false~;true~])" (literal (bare text)) right)
                (browser:click-element chrome "[data-hand]")
                (ask chrome "hit()")))
         (format nil "There is no ~s to click on." text)))

(defun key-of (key)
  "The name, the code, the number and the text of KEY for the browser."
  (ecase key
    (:enter (list "Enter" "Enter" 13 (string #\Return)))
    (:tab (list "Tab" "Tab" 9 nil))
    (:end (list "End" "End" 35 nil))
    (:escape (list "Escape" "Escape" 27 nil))
    (:g (list "g" "KeyG" 71 nil))
    (:k (list "k" "KeyK" 75 nil))))

(defun press-in (chrome key &key modifiers)
  (destructuring-bind (name code number text) (key-of key)
    (let ((held (if (member :ctrl modifiers) 2 0)))
      (flet ((send (type &rest more)
               (browser:cdp-call chrome "Input.dispatchKeyEvent"
                                 (list* :type type :key name :code code :modifiers held
                                        :|windowsVirtualKeyCode| number more))))
        (if (and text (zerop held))
            (send "keyDown" :text text)
            (send "rawKeyDown"))
        (send "keyUp")))))

(defun type-in (chrome text)
  "TEXT behind what the field with the keyboard has."
  (until (lambda () (ask chrome "typing()")) "No field has the keyboard.")
  (press-in chrome :end)
  (browser:type-text chrome text))

;;; A script

(defun open-browser ()
  (setf *chrome* (browser:launch-browser
                  :args (list (format nil "--window-size=~d,~d" (car *size*) (cdr *size*))
                              "--hide-scrollbars"))))

(defvar *count* 0)

(defun start (space)
  "The console of SPACE for its owner, in a browser. Returns the run."
  (let* ((address nil)
         (name (format nil "console-web-~d" (incf *count*)))
         (thread (bt2:make-thread
                  (lambda ()
                    (web:run-web-console space "owner" :name name :agent-access :act
                                                       :open (lambda (url) (setf address url))))
                  :name name)))
    (setf *thread* thread)
    (until (lambda () (and address (ui:find-ui-run name))) "The console did not start.")
    (open-browser)
    (browser:navigate *chrome* address)
    (ask *chrome* "watch()")
    (let ((run (ui:find-ui-run name)))
      (settle run "You are owner")
      run)))

(defun finish (run)
  (when *chrome* (browser:close-browser (shiftf *chrome* nil)))
  (ui:ui-stop run)
  (bt2:join-thread *thread*))

(defun settle (run text)
  (until (lambda () (shows-p *chrome* run text))
         (lambda () (format nil "The page never showed ~s:~%~a" text (outline run))))
  (ask *chrome* "show(~a)" (literal (bare text)))
  t)

(defun screen (run)
  (declare (ignore run))
  (uiop:split-string (page-text *chrome*) :separator '(#\Newline)))

(defun click (run text &key (from 0))
  (click-in *chrome* text :right (plusp from))
  (rest-a-moment *chrome* run))

(defun click-late (run text change)
  "The person clicks on TEXT while the page is behind: the program is held until the click is there,
and CHANGE is made meanwhile."
  (let ((there (bt2:make-semaphore)))
    (ui:ui-call (lambda () (bt2:wait-on-semaphore there :timeout *patience*)) :run run)
    (unwind-protect
         (progn (click-in *chrome* text)
           (until (lambda () (ask *chrome* "told()")) "The click did not arrive.")
           (funcall change))
      (bt2:signal-semaphore there))
    (rest-a-moment *chrome* run)))

(defun press (run key &key text modifiers)
  (declare (ignore text))
  (press-in *chrome* key :modifiers modifiers)
  (rest-a-moment *chrome* run))

(defun type-text (run string)
  (type-in *chrome* string)
  (rest-a-moment *chrome* run))

(defun scroll (run direction &optional times)
  (declare (ignore run times))
  (ask *chrome* "scroll(~:[false~;true~])" (eq :wheel-down direction)))

(defun call-with-browser-hand (package function)
  (let ((own (loop for mine in '(start finish settle screen click click-late press type-text scroll)
                   for symbol = (find-symbol (string mine) package)
                   when (and symbol (fboundp symbol))
                     collect (cons symbol (fdefinition symbol))
                     and do (setf (fdefinition symbol) (fdefinition mine)))))
    (unwind-protect (funcall function)
      (loop for (symbol . definition) in own do (setf (fdefinition symbol) definition)))))

(defmacro with-browser-hand ((package) &body body)
  "Play what the script in PACKAGE does in a browser, in BODY."
  `(call-with-browser-hand ,package (lambda () ,@body)))
