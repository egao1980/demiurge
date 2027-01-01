(in-package #:demiurge/console/tests)

;;; One space with each origin, a section the agent has to ask for, one it may not read,
;;; a checked section and the control board.

(defparameter *manifest*
  "[space]
name = \"~a\"
description = \"Why is the build slow?\"

[[member]]
name = \"owner\"
kind = \"person\"
roles = [\"owner\"]

[[member]]
name = \"ada\"
kind = \"person\"
roles = [\"agent\"]

[[member]]
name = \"claude\"
kind = \"agent\"
roles = [\"agent\"]

# The name a run has for its own display: never the name of a view on the wire.
[[member]]
name = \"user\"
kind = \"person\"
roles = [\"owner\"]

[[app]]
name = \"console\"
program = \"demiurge/console\"

[[section]]
key = \"report\"
schema = \"string\"
level = \"observation\"

[[section]]
key = \"timings\"

[[section]]
key = \"slowest\"

[[section]]
key = \"cause\"
schema = \"string\"
level = \"hypothesis\"

[[section]]
key = \"release\"
schema = \"string\"

[[section]]
key = \"plan\"
checkers = [\"short\"]

[[checker]]
name = \"short\"
function = \"console-test-short\"

[[section]]
key = \"salaries\"

[[section]]
key = \"raise\"

[[section]]
key = \"lanes\"
relation = \"lane\"
fields = [\"version\", \"lane\"]

[[section]]
key = \"clashes\"
relation = \"clash\"
fields = [\"version\"]
~a
[[section]]
key = \"space/control/goal\"

[[section]]
key = \"space/control/focus\"

[[section]]
key = \"space/impasse\"

[[expert]]
name = \"slowest-step\"
kind = \"function\"
roles = [\"expert\"]
function = \"console-test-slowest\"
watch = [\"timings\"]
section = \"slowest\"

[[expert]]
name = \"raiser\"
kind = \"function\"
roles = [\"expert\"]
function = \"console-test-slowest\"
watch = [\"salaries\"]
section = \"raise\"

[[expert]]
name = \"clash-finder\"
kind = \"rules\"
roles = [\"expert\"]
rules = \"rules/clashes.dl\"
watch = [\"lanes\"]
sections = [\"clashes\"]

[policy]
rules = \"rules/space.policy\"
")

(defparameter *rules*
  "(rule one-lane-per-version (:clash ?version)
      :- (:lane ?version ?a) (:lane ?version ?b) (< ?a ?b))
")

(defparameter *policy*
  "(defpolicy operator ()
  (permit :id owner :when (role owner))
  (permit :id manifest :action read :resource (:exact \"space/manifest\"))
  (permit :id agents-read :action read :when (role agent))
  (forbid :id salaries :action read :resource \"salaries\" :when (role agent))
  (forbid :id lessons :action read :resource \"space/lesson/*\"
          :when (and (role agent) (kind person)))
  (permit :id agents-conclude :action write :resource \"cause\" :when (role agent))
  (permit :id agents-plan :action write :resource \"plan\" :when (role agent))
  (permit :id agents-propose :action propose :resource \"space/learned/*\" :when (role agent))
  (permit :id agents-try :action trial :resource \"space/learned/*\" :when (role agent))
  (permit :id agents-accept :action accept :resource \"space/learned/*\" :when (role agent))
  (ask :id agents-release :action write :resource \"release\" :when (role agent))
  (permit :id experts-write :action write :when (role expert))
  (default (forbid :id no-operator-rule :feedback \"No operator rule permits this.\")))
")

(defun slowest (timings)
  (loop with slowest and most = -1
        for (step seconds) in timings
        when (> seconds most) do (setf slowest step most seconds)
        finally (return slowest)))

(defun write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :external-format :utf-8)
    (write-string text out)))

(defvar *count* 0)

(defun call-with-space (function &key (rejections t) lessons extra)
  "Call FUNCTION with a fresh open space, closed and deleted afterwards."
  (space:register-expert-function "console-test-slowest" #'slowest)
  (space:register-section-checker "console-test-short"
                                  (lambda (plan)
                                    (if (< (length plan) 3) t (values nil (length plan)))))
  (let* ((name (format nil "console-~36r-~d" (random (expt 36 6) (make-random-state t))
                       (incf *count*)))
         (directory (uiop:ensure-directory-pathname
                     (merge-pathnames name (uiop:temporary-directory)))))
    (write-text (merge-pathnames "space.toml" directory)
                (format nil *manifest* name
                        (format nil "~:[~;~%[[section]]~%key = \"rejections\"~%~]~:[~;~%[[section]]~%key = \"space/lesson\"~%~]~@[~%~?~]"
                                rejections lessons extra nil)))
    (write-text (merge-pathnames "rules/clashes.dl" directory) *rules*)
    (write-text (merge-pathnames "rules/space.policy" directory) *policy*)
    (unwind-protect
         (let ((space (space:open-space (space:load-space directory))))
           (unwind-protect (funcall function space)
             (when (space:space-open-p space) (space:close-space space))))
      (uiop:delete-directory-tree directory :validate (lambda (path)
                                                        (search name (namestring path)))))))

(defmacro with-space ((space &rest options) &body body)
  `(call-with-space (lambda (,space) ,@body) ,@options))

(defun fill-board (space)
  "An entry of each origin: entered, computed, derived and asserted."
  (space:space-write space "owner" :report "The build takes two minutes.")
  (space:space-write space "owner" :timings '(("compile" 40) ("tests" 75)))
  (space:space-write space "owner" :lanes '((:version "0.9" :lane "mac")
                                            (:version "0.9" :lane "win")))
  (space:run-space space)
  (space:space-write space "claude" :cause "The tests run one by one."
                                    :support '(:slowest :report)))

;;; Driving a run ------------------------------------------------------------------------

(defun call-with-console (function space &key (member "owner") (agent-access :act) backend)
  (let* ((console (console:make-console space member))
         (run (if backend
                  (let ((run (ui:make-ui-run console backend :agent-access agent-access)))
                    (ui:ui-run-start run)
                    run)
                  (headless:make-headless-ui console :agent-access agent-access))))
    (unwind-protect (progn (until run "You are") (funcall function run))
      (ui:ui-stop run)
      (console:close-console console))))

(defmacro with-console ((run space &rest options) &body body)
  `(call-with-console (lambda (,run) ,@body) ,space ,@options))

(defun outline (run)
  (ui:ui-tree-text (ui:ui-tree :run run) :data t))

(defun shows-p (run text)
  (and (search text (outline run)) t))

(defvar *patience* 20 "Seconds UNTIL waits.")

(defun until (run text &key (test #'identity))
  "Step RUN until its outline has TEXT (with :TEST #'NOT: has it no more). The space works on
other threads, so this waits in real time. Returns true, or NIL after *PATIENCE*."
  (loop with end = (+ (get-internal-real-time)
                      (* *patience* internal-time-units-per-second))
        do (ui:ui-run-step run)
           (when (funcall test (shows-p run text)) (return t))
           (when (> (get-internal-real-time) end)
             (format t "~&not seen: ~a~%~a~%" text (outline run))
             (return nil))
           (sleep 0.01)))

(defun path-of (run role name)
  (first (ui:ui-find :run run :role role :name name)))

(defun person (run path event &rest payload)
  "What the person at the display does."
  (apply #'headless:ui-fire run path event payload)
  (ui:ui-run-step run))

(defun press (run name)
  "Click the button NAME, once it is there."
  (until run (format nil "button ~s" name))
  (person run (path-of run :button name) :click))

(defun row-index (run name)
  "Where the table shown has the row NAME."
  (let* ((text (outline run))
         (key (search (format nil " key ~s" name) text)))
    (parse-integer text :start (1+ (position #\# text :end key :from-end t)) :end key)))

(defun click-row (run path name)
  "A display reports the index of the row."
  (person run path :activate (row-index run name)))

(defun click-entry (run name)
  (click-row run '("main" "body" "tabs" "home" "entries") name))

(defun run-line (run agent line)
  "AGENT runs the command LINE. Returns the status, or the reason of the refusal."
  (let ((ui:*ui-agent* agent))
    (handler-case (getf (cmd:ui-run-command line :run run) :status)
      (cmd:ui-command-refused (condition) (cmd:ui-command-refused-reason condition)))))
