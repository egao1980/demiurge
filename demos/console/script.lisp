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
(defparameter *rows* 24)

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
  "The person clicks on TEXT, from the column FROM on."
  (loop for line in (uit:ui-tui-screen run)
        for row from 0
        for col = (and (< from (length line)) (search text line :start2 from))
        when col
          do (dolist (action '(:press :release))
               (uit:ui-tui-input run (tui:make-mouse-message :action action :button :left
                                                             :x (+ 2 col) :y row)))
             (return (ui:ui-run-step run))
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
    (stage "● entered" "The board of a space. So far a person entered two things")
    (click run "[ Run experts ]")
    (stage "∴ derived" "Run experts: a function computes the slowest step, rules derive what is over the budget")
    (agent "conclude-entry \"cause\" \"slowest report\" \"The tests run one by one.\""
           "? asserted" "Four origins, four marks. What the agent says is an assumption")
    (click run "[ How? ]")
    (stage "Click an entry" "The person asks How? and nothing is chosen: the command waits for an entry")
    (click run "cause")
    (stage "supported by" "A click on the entry fills it in. How was it concluded? Down to what was entered")
    (click run "[ timings ]" :from 70)
    (stage "\"Seconds\"" "An entry named in the answer is the same object: a click shows it")
    (click run "[ Why? ]")
    (stage "watches it" "Why is it wanted? The experts that watch it, and everything that rests on it")
    (agent "how-entry \"over-budget\"" "by the rule"
           "It names the same objects; a derived entry has its rule and its facts")
    (click run "[ Conclude... ]")
    (click run "decision")
    (stage "The entries it rests on" "Conclude: the person clicks the entry to write, then what it rests on")
    (click run "cause")
    (stage "command-form" "Only the value is missing, so a form asks for it")
    (type-text run "Run them in parallel.")
    (press run :enter)
    (stage "Run them in parallel" "Written, with its support")
    (agent "write-entry \"report\" \"All is well.\"" "refused."
           "The gate of the space says no: the agent acts as its own member")
    (agent "write-entry \"release\" \"0.16.0\"" "Waiting for an answer"
           "Here the policy asks a person")
    (click run "Requests (1)")
    (stage "asks to write release" "The person looks at the request")
    (agent "approve-request 1" "asks to write release" "An agent does not answer for a person")
    (click run "[ Approve ]")
    (settle run "claude writes release")
    (stage "Nobody waits" "The person approves, and the write goes through, once")
    (click run "Board")
    (space:space-write s "owner" :timings '((:step "compile" :seconds 90)
                                            (:step "link" :seconds 5)
                                            (:step "tests" :seconds 20)))
    (stage "stale" "New timings arrive from elsewhere. What rested on the old ones is stale")
    (click run "cause")
    (settle run "heading \"cause\"")
    (click run "[ Reject... ]")
    (settle run "command-form")
    (type-text run "They already run in parallel.")
    (stage "command-form" "The person rejects the agent's conclusion and says why")
    (press run :enter)
    (settle run "rejected cause")
    (click run "rejections")
    (stage "\"Reason\"" "It is off the board, and the case is kept with what it rested on")))
