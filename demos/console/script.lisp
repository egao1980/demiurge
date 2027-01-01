;;;; The script of the demo: a person at the keyboard and the mouse of a terminal, and an
;;;; agent, on one console. run.lisp prints the screens, record.lisp films them. The
;;;; terminal is in memory: no window opens, and nobody's keyboard is used. No model is
;;;; configured: the agent's words are in the script.

(defpackage #:demiurge/console/demo
  (:use #:cl)
  (:local-nicknames (#:console #:demiurge/console)
                    (#:space #:demiurge/space)
                    (#:ui #:ui-protocol)
                    (#:cmd #:ui-protocol/commands)
                    (#:uit #:ui-backend-tui)
                    (#:tui #:tui-protocol))
  (:export #:call-with-demo-space #:start #:play #:run #:finish))

(in-package #:demiurge/console/demo)

(defparameter *source* (merge-pathnames "incident/" (or *load-truename* *default-pathname-defaults*))
  "The space directory of the demo. It is copied, never opened.")

(defparameter *cols* 132)
(defparameter *rows* 28)

;;; The space ---------------------------------------------------------------------------

(defun slowest (timings)
  (getf (first (sort (copy-list timings) #'> :key (lambda (timing) (getf timing :seconds))))
        :step))

(defun copy-space-directory ()
  (let ((root (merge-pathnames (format nil "demiurge-console-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy" "rules/budget.dl") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun call-with-demo-space (function)
  "Call FUNCTION with the open space, with what was known before the demo on its board."
  (space:register-expert-function "slowest" 'slowest)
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

;;; The terminal --------------------------------------------------------------------------

(defun outline (run)
  (ui:ui-tree-text (ui:ui-tree :run run) :data t))

(defun settle (run text)
  "Step RUN until it shows TEXT: the space works on other threads."
  (loop repeat 2000
        do (ui:ui-run-step run)
           (when (search text (outline run)) (return t))
           (sleep 0.01)
        finally (error "The console never showed ~s." text)))

(defun start (s)
  "The console of S for the owner, on a terminal in memory. Returns the run."
  (let ((run (ui:make-ui-run (console:make-console s "owner")
                             (uit:make-ui-tui-backend :cols *cols* :rows *rows* :clock :virtual)
                             :agent-access :act)))
    (ui:ui-run-start run)
    (settle run "You are owner")
    run))

(defun finish (run)
  (let ((console (ui:ui-run-program run)))
    (ui:ui-stop run)
    (console:close-console console)))

(defun click (run text &key (from 0))
  "The person clicks on TEXT, from the column FROM on, once the screen has it."
  (loop repeat 500
        do (loop for line in (uit:ui-tui-screen run)
                 for row from 0
                 for col = (and (< from (length line)) (search text line :start2 from))
                 when col
                   do (dolist (action '(:press :release))
                        (uit:ui-tui-input run (tui:make-mouse-message :action action :button :left
                                                                      :x (+ 2 col) :y row)))
                      (return-from click (ui:ui-run-step run)))
           (ui:ui-run-step run)
           (sleep 0.01)
        finally (error "There is no ~s to click on." text)))

(defun press (run key &key text modifiers)
  (uit:ui-tui-input run (tui:make-key-message :key key :text text :modifiers modifiers
                                              :action :press))
  (ui:ui-run-step run))

(defun type-text (run string)
  (loop for char across string
        do (press run (cond ((char= char #\Space) :space)
                            ((alpha-char-p char)
                             (intern (string (char-upcase char)) :keyword))
                            (t :unidentified))
                  :text (string char)
                  :modifiers (if (upper-case-p char) '(:shift) '()))))

(defun agent (run line)
  "The agent claude runs the command LINE. Returns what it is told."
  (let ((ui:*ui-agent* "claude"))
    (handler-case (format nil "~(~a~)" (getf (cmd:ui-run-command line :run run) :status))
      (cmd:ui-command-refused (condition)
        (format nil "refused: ~a" (cmd:ui-command-refused-text condition))))))

;;; The script ---------------------------------------------------------------------------------

(defun play (s run stage)
  "Play the script on RUN, the console of S. STAGE is called after each step with a line that
says what was done, and what the agent was told when the agent did it."
  (flet ((stage (shows label)
           (settle run shows)
           (funcall stage label nil))
         (agent (line shows label)
           (let ((told (agent run line)))
             (settle run shows)
             (funcall stage (format nil "The agent runs: ~a. ~a" line label) told))))
    (stage "written by owner"
           "Home: what needs you, what happened, what is here. So far a person wrote two things")
    (click run "[ Let the helpers work ]")
    (stage "from the rules of budget"
           "Let the helpers work: a function works out the slowest step, rules give what is over the budget")
    (agent "conclude-entry \"cause\" \"slowest report\" \"The tests run one by one.\""
           "concluded by claude, not checked"
           "Where an item comes from is said in words. Nobody checked what the agent says")
    (click run "[ cause ]")
    (stage "Nobody checked it." "A click on an item opens it: what it says, who made it and from what")
    (click run "[ How do we know? ]")
    (stage "owner wrote timings." "How do we know? Down to what somebody wrote")
    (click run "[ timings ]" :from 90)
    (stage "\"Seconds\"" "An item named in a sentence is the same object. Rows are a table, not printed Lisp")
    (click run "[ What is it for? ]")
    (stage "reads it" "What is it for? The helpers that read it, and everything that rests on it")
    (click run "[ Change... ]")
    (settle run "item-form")
    (type-text run "lint")
    (press run :tab)
    (type-text run "30")
    (stage "= \"30\"" "Change... opens a form made from the fields of the item: a row to add, rows to take out")
    (click run "[ Save ]")
    (stage "owner changed timings." "Saved. Nobody typed Lisp, and What happened says who did what")
    (agent "how-entry \"over-budget\"" "by the rule"
           "The agent names the same objects; what follows from rules has its rule and its facts")
    (click run " decision")
    (settle run "heading \"decision\"")
    (click run "[ Conclude... ]")
    (stage "The items it rests on" "Conclude: the person clicks what it rests on")
    (click run "[ cause ]")
    (stage "command-form" "Only what it should say is missing, so a form asks for it")
    (type-text run "Run them in parallel.")
    (press run :enter)
    (stage "owner wrote it from cause." "Written, with what it rests on")
    (agent "write-entry \"report\" \"All is well.\"" "claude may not change report."
           "The gate of the space says no, and the console says who may")
    (agent "write-entry \"release\" \"0.16.0\"" "Needs you (1)"
           "Here the policy asks a person: it is on top of Home, with what can be done about it")
    (agent "approve-request 1" "Needs you (1)" "An agent does not answer for a person")
    (click run "[ Allow ]")
    (settle run "claude changed release.")
    (stage "Nothing needs you." "The person allows it, and the change goes through, once")
    (space:space-write s "owner" :timings '((:step "compile" :seconds 90)
                                            (:step "link" :seconds 5)
                                            (:step "tests" :seconds 20)))
    (stage "compile 90" "New timings arrive from elsewhere. What rested on the old ones is out of date")
    (click run " cause")
    (settle run "heading \"cause\"")
    (click run "[ This is wrong... ]")
    (settle run "item-form")
    (type-text run "They already run in parallel.")
    (stage "item-form" "This is wrong... asks what is wrong, and what should be there instead")
    (press run :enter)
    (settle run "owner said cause is wrong.")
    (click run " corrections")
    (stage "It said: The tests run one by one."
           "It is off the board, and the correction is kept: what was said, by whom, and what is wrong")
    (click run "[ Exact terms ]")
    (stage "\"Origin\"" "The program's own terms and the values as data are one click away")
    (click run "[ Plain words ]")
    (click run " History ")
    (stage "history" "History has everything that happened, with the time")))
