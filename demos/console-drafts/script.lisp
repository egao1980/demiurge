;;;; The script of the demo: two agents work in drafts of a space, and its owner looks at them in
;;;; the console. RUN.LISP prints the screens and RECORD.LISP films them.

(defpackage #:demiurge/console-drafts/demo
  (:use #:cl)
  (:local-nicknames (#:console #:demiurge/console)
                    (#:space #:demiurge/space)
                    (#:ui #:ui-protocol)
                    (#:uit #:ui-backend-tui)
                    (#:tui #:tui-protocol))
  (:export #:play))

(in-package #:demiurge/console-drafts/demo)

(defparameter *source* (merge-pathnames "week/" *load-truename*)
  "The space directory of the demo. It is copied, never opened.")

(defparameter *cols* 140)
(defparameter *rows* 34)

;;; The space

(defun hours (builds)
  "A release build keeps the machines busy for three hours."
  (* 3 (loop for (nil count) in builds sum count)))

(defun copy-space-directory ()
  (let ((root (merge-pathnames (format nil "demiurge-drafts-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

;;; The owner at the terminal

(defun screen (run)
  (uit:ui-tui-screen run))

(defun settle (run text)
  "Step RUN until the terminal shows TEXT: the space works on other threads."
  (loop repeat 2000
        do (ui:ui-run-step run)
           (when (find-if (lambda (line) (search text line)) (screen run)) (return t))
           (sleep 0.01)
        finally (error "The console never showed ~s:~%~{~a~%~}" text (screen run))))

(defun start (s)
  (let ((run (ui:make-ui-run (console:make-console s "owner")
                             (uit:make-ui-tui-backend :cols *cols* :rows *rows* :clock :virtual))))
    (ui:ui-run-start run)
    (settle run "You are owner")
    run))

(defun finish (run)
  (let ((console (ui:ui-run-program run)))
    (ui:ui-stop run)
    (console:close-console console)))

(defun mouse (run action button x y)
  (uit:ui-tui-input run (tui:make-mouse-message :action action :button button :x x :y y)))

(defun click (run text)
  "The owner clicks on TEXT, once it is there."
  (settle run text)
  (loop for line in (screen run)
        for row from 0
        for col = (search text line)
        when col
          do (mouse run :press :left (+ 2 col) row)
             (mouse run :release :left (+ 2 col) row)
             (return (ui:ui-run-step run))))

(defun scroll (run direction)
  "The owner turns the wheel over the right side, to the end."
  (loop repeat 30
        do (mouse run :press direction (- *cols* 20) 12)
           (ui:ui-run-step run)))

(defun press (run key &key text modifiers)
  (uit:ui-tui-input run (tui:make-key-message :key key :text text :modifiers modifiers
                                              :action :press))
  (ui:ui-run-step run))

(defun type-text (run string)
  (loop for char across string
        do (press run (if (char= char #\Space) :space (tui:char-key char))
                  :text (string char)
                  :modifiers (if (upper-case-p char) '(:shift) '()))))

;;; The script

(defun fill-board (s)
  (space:space-write s "owner" :builds '(("Monday" 1) ("Thursday" 1)))
  (space:space-write s "owner" :note "One release build on two days a week.")
  (space:run-space s))

(defun call-in-draft (draft member tool &rest arguments)
  "MEMBER calls TOOL in DRAFT. It would do something outside, so it is noted and does not run."
  (handler-case (progn (space:space-call-tool draft member tool arguments
                                              (lambda (&rest arguments)
                                                (declare (ignore arguments))
                                                (error "It ran.")))
                       "it ran")
    (space:space-forbidden ()
      "refused: this is a draft. The call is noted for whoever accepts it")))

(defun play-with (s run stage)
  (labels ((owner (shows label)
             (settle run shows)
             (funcall stage run label nil nil))
           (agent (shows label call told)
             (settle run shows)
             (funcall stage run label call told)))
    (owner "Nothing needs you." "The owner's console. Nothing waits")
    (let* ((one (space:open-draft s "claude" :title "Two more builds a week"))
           (draft (space:draft-space s one)))
      (space:space-write draft "claude" :builds '(("Monday" 2) ("Thursday" 1) ("Friday" 1)))
      (space:space-write draft "claude" :note "Two more builds: fixes reach people sooner.")
      (space:run-space draft)
      (let ((told (call-in-draft draft "claude" "github/create-issue" :title "Announce the new days")))
        (agent "claude opened [ draft 1 ]"
               "An agent works in a draft. Nothing changes here. A call that reaches outside does not run"
               "claude, in draft 1: github/create-issue" told))
      (space:ready-draft s "claude" one "Fixes reach people sooner.")
      (agent "claude has [ draft 1 ] ready" "The agent says it is ready. Now it waits for the owner"
             "claude: ready-draft 1" "ready")
      (click run "[ Look at it ]")
      (settle run "It would say:")
      (owner "What it would change" "What it would change: each item, what goes, what comes, and all of the new value")
      (scroll run :wheel-down)
      (owner "Accepting the draft runs none of these calls."
             "What would follow is another thing, and so is what was only intended: accepting runs none of it")
      (click run "[ Ask for changes... ]")
      (settle run "What should be different")
      (type-text run "Not on a Friday.")
      (owner "Not on a Friday." "The owner does not want a release on a Friday, and says so")
      (press run :enter)
      (settle run "owner asked for changes of draft 1.")
      (scroll run :wheel-up)
      (owner "owner asked for changes: Not on a Friday." "The draft goes back to the agent, with the sentence. It is open again")
      (let ((two (space:open-draft s "codex" :title "One long day")))
        (let ((other (space:draft-space s two)))
          (space:space-write other "codex" :builds '(("Wednesday" 4)))
          (space:run-space other)
          (space:ready-draft s "codex" two "All of it on one day."))
        (space:space-write draft "claude" :builds '(("Monday" 2) ("Thursday" 2)))
        (space:run-space draft)
        (space:ready-draft s "claude" one "No Friday: two on Monday and two on Thursday.")
        ;; the page, and not only what happened
        (settle run "claude says it is ready: No Friday")
        (agent "codex has [ draft 2 ] ready" "The agent did it. Meanwhile another agent has a draft of its own"
               "claude: ready-draft 1    codex: ready-draft 2" "ready, ready")
        (scroll run :wheel-down)
        (click run "[ Put beside draft 2 ]")
        (settle run "Draft 1 beside draft 2")
        (owner "Wednesday 4" "The two side by side, with what is here now")
        (click run "[ Look at draft 1 ]")
        (settle run "It would say:")
        (scroll run :wheel-down)
        (settle run "[ Accept ]")
        ;; the agent writes before the click arrives: the page is an old one then
        (space:space-write draft "claude" :note "Two builds on each of two days.")
        (click run "[ Accept ]")
        (settle run "Nothing was accepted. Here is how it is now.")
        (agent "Two builds on each of two days."
               "The owner accepts, and the agent wrote in it just before. Nothing is accepted: it is shown again"
               "claude, in draft 1: space-write note" "written, in the draft")
        (space:ready-draft s "claude" one "The note says it too.")
        (scroll run :wheel-up)
        (settle run "claude says it is ready: The note says it too.")
        (scroll run :wheel-down)
        (click run "[ Accept ]")
        (owner "It is in the space now."
               "Now the owner has seen that, and accepts. It is one change of the space")
        (click run "[ Let the helpers work ]")
        (settle run "The helpers worked.")
        (settle run "12  ")
        (click run " builds  Mon")
        (settle run "in a draft")
        (owner "accepted it." "The item says who wrote it and who accepted it. The helper has worked out the hours again")
        (click run "[ Look at it ]")
        (settle run "codex says it is ready")
        (settle run "It would say:")
        (scroll run :wheel-down)
        (owner "It cannot be accepted yet" "The other draft began from what is not true any more. There is no Accept")
        (click run "[ Bring up to date ]")
        (settle run "Which one holds?")
        (scroll run :wheel-down)
        (owner "[ Keep the draft's ]" "Both changed the same item. The console asks which one holds, and decides nothing")
        (scroll run :wheel-down)
        (click run "[ Turn down... ]")
        (settle run "What is wrong with it")
        (type-text run "One long day is too much.")
        (press run :enter)
        (owner "owner turned it down: One long day is too much."
               "The owner turns it down, and says why. Nothing waits")))))

(defun play (stage)
  "Play the script. STAGE is called after each step with the run of the owner's terminal, what
was done, and for the step of an agent what it did and what it was told."
  (space:register-expert-function "drafts-demo-hours" #'hours)
  (let ((root (copy-space-directory))
        (s nil) (run nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (fill-board s)
           (setf run (start s))
           (play-with s run stage))
      (when run (finish run))
      (when s (space:close-space s))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
