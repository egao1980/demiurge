;;;; The script of the demo: ada at the keyboard with a Lisp of her own, and then the owner.
;;;; run.lisp prints the screens, record.lisp films them.

(defpackage #:demiurge/lisp-console/demo
  (:use #:cl)
  (:local-nicknames (#:console #:demiurge/console)
                    (#:images #:demiurge/images)
                    (#:space #:demiurge/space)
                    (#:sup #:supervisor-protocol)
                    (#:pp #:process-protocol)
                    (#:ui #:ui-protocol)
                    (#:uit #:ui-backend-tui)
                    (#:tui #:tui-protocol))
  (:export #:call-with-demo-space #:play #:images-left))

(in-package #:demiurge/lisp-console/demo)

(defparameter *source* (merge-pathnames "builds/" (uiop:pathname-directory-pathname *load-truename*))
  "The space directory of the demo. It is copied, never opened.")

(defparameter *cols* 132)
(defparameter *rows* 38)

;;; The space

(defun copy-space-directory ()
  (let ((root (merge-pathnames (format nil "demiurge-lisp-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun call-with-demo-space (function)
  "Call FUNCTION with the open space, with what was known before the demo on its board."
  (let ((root (copy-space-directory))
        (s nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (space:space-write s "owner" :report "The build takes two minutes.")
           (space:space-write s "owner" :timings '((:step "compile" :seconds 40)
                                                   (:step "link" :seconds 5)
                                                   (:step "tests" :seconds 75)))
           (funcall function s))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun images-left ()
  "How many of the images that the demo started still run."
  (count-if #'pp:pid-alive-p
            (remove nil (mapcar #'sup:unit-pid
                                (sup:supervisor-units (images:image-supervisor))))))

;;; The terminal

(defun settle (run text)
  "Step RUN until the screen has TEXT: the space and the image work on other threads."
  (loop repeat 6000
        do (ui:ui-run-step run)
           (when (find-if (lambda (line) (search text line)) (uit:ui-tui-screen run))
             (return t))
           (sleep 0.01)
        finally (error "The screen never had ~s.~%~{~a~%~}" text (uit:ui-tui-screen run))))

(defun call-with-console (s member function)
  (let* ((console (console:make-console s member))
         (run (ui:make-ui-run console (uit:make-ui-tui-backend :cols *cols* :rows *rows*
                                                               :clock :virtual)
                              ;; no agent may look: else the pane stays closed
                              :agent-access :none)))
    (unwind-protect
         (progn (ui:ui-run-start run)
                (settle run (format nil "You are ~a" member))
                (funcall function run))
      (ui:ui-stop run)
      (console:close-console console))))

(defun click (run text &key (last nil))
  "The person clicks on TEXT once the screen has it: on the first, or on the LAST one."
  (settle run text)
  (let* ((lines (uit:ui-tui-screen run))
         (row (position-if (lambda (line) (search text line)) lines :from-end last))
         (col (search text (elt lines row))))
    (dolist (action '(:press :release))
      (uit:ui-tui-input run (tui:make-mouse-message :action action :button :left
                                                    :x (+ 2 col) :y row)))
    (ui:ui-run-step run)))

(defun press (run key &key text modifiers)
  (uit:ui-tui-input run (tui:make-key-message :key key :text text :modifiers modifiers
                                              :action :press))
  (ui:ui-run-step run))

(defun type-text (run string)
  (loop for char across string
        do (press run (if (char= char #\Space) :space :unidentified) :text (string char))))

;;; The script

(defun play (s stage)
  "Play the script on the space S. STAGE is called after each step with the run and a line that
says what was done."
  (call-with-console
   s "ada"
   (lambda (run)
     (flet ((stage (shows label)
              (settle run shows)
              (funcall stage run label))
            (evaluate (form)
              (progn
                ;; the keyboard may be somewhere else since the last click
                (click run "Lisp: ")
                (type-text run form))
              (press run :enter)))
       (stage "written by owner" "The console for people. Ada likes Lisp: it is one button away")
       (click run "[ Lisp ]")
       (stage "Your own Lisp, as ada."
              "A pane with a prompt. Nothing is started before the first form")
       (evaluate "(items)")
       (stage "[ timings ])"
              "Her form runs in an image of her own. What it prints of the space are the items themselves")
       (click run "[ timings ])")
       (stage "Put timings in the prompt" "A click on one in an answer opens it, like anywhere else")
       (evaluate "(reduce #'+ (read-item) :key (lambda (row) (getf row :seconds)))")
       (stage "=> 120" "(read-item) reads what is open. Values are Lisp data here")
       (evaluate "(defun slowest (rows) (getf (first (sort rows #'> :key #'fourth)) :step))")
       (stage "=> SLOWEST" "What she defines stays in her image, until she starts it again")
       (evaluate "(write-item (format nil \"Split the ~a.\" (slowest (read-item))) \"plan\")")
       (settle run "ada wrote")
       (stage "=> \"Split the tests.\""
              "She may change the plan. The write passed the gate as hers, and the page above follows")
       (evaluate "(write-item \"All is well.\" \"report\")")
       (stage "You may not write report."
              "She may not change the report. It stops in her image, and the restarts are buttons")
       (type-text run ":left-as-it-is")
       (click run "[ Go on with another value")
       (stage "=> :LEFT-AS-IT-IS" "She goes on with a value from the prompt. The report is as it was")
       (evaluate "(/ 120 (length '()))")
       (stage "DIVISION-BY-ZERO" "A mistake is hers alone: the space and the instance go on")
       (click run "[ Stop ]")
       (settle run "Stopped.")
       (click run "[ Use the instance... ]")
       (stage "ada may not use Lisp in the instance itself. owner may."
              "Lisp in the instance itself is refused: no rule of the policy names her")
       (press run :l :modifiers '(:ctrl))
       (stage "[ Lisp ]" "Ctrl+L hides the pane. The image is kept until the console closes"))))
  (call-with-console
   s "owner"
   (lambda (run)
     (flet ((stage (shows label)
              (settle run shows)
              (funcall stage run label)))
       (click run "[ Lisp ]")
       (click run "[ Use the instance... ]")
       (stage "THE INSTANCE ITSELF."
              "Another console: in this space a rule names the owner. The pane says so as long as it is on")
       (type-text run "(mapcar #'demiurge/space:space-name (demiurge/space:list-spaces))")
       (press run :enter)
       (settle run "=> (\"builds\")")
       (stage "owner, in the instance itself: (mapcar"
              "This ran in Demiurge. It was written to the journal first, and What happened tells it")
       (click run "[ Leave the instance ]")
       (settle run ";; left the instance")
       (stage "Your own Lisp, as owner." "Back in a Lisp of one's own")))))
