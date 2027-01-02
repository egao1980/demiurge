(in-package #:demiurge/console/tests)

;;; The Lisp console (docs/IMAGES.md). Refusals first; most of them start no image.

(defparameter *lisp-rules*
  "(permit :id adas-lisp :action start-image :resource \"repl/here\" :when (member ada))")

(defun units ()
  (sup:supervisor-units images:*image-supervisor*))

(defun call-with-lisp-space (function rules)
  "Call FUNCTION with a space whose operator policy has RULES too. Its images have a supervisor
of their own, and that none is left at the end is checked."
  (let ((*policy* (format nil "~a ~a (default (forbid :id no-operator-rule :feedback \"No operator rule permits this.\")))"
                          (subseq *policy* 0 (search "(default" *policy*)) rules))
        (old images:*image-supervisor*)
        (pids '()))
    ;; not a binding: the console starts images on threads of its own
    (setf images:*image-supervisor* (sup:make-supervisor))
    (unwind-protect
         (progn (call-with-space function)
           (setf pids (mapcar #'sup:unit-pid (units))))
      (sup:shutdown-supervisor images:*image-supervisor*)
      (setf images:*image-supervisor* old))
    (ok (notany #'pp:pid-alive-p (remove nil pids)) "no image is left")))

(defmacro with-lisp-space ((space &key (rules '*lisp-rules*)) &body body)
  `(call-with-lisp-space (lambda (,space) ,@body) ,rules))

(defun screen-text (run)
  "What the display of RUN has, for a person: no agent may read these runs, so OUTLINE, which
reads as one, sees nothing."
  (with-output-to-string (out)
    (labels ((walk (node)
               (destructuring-bind (class key props children) node
                 (let ((across (and (eq 'ui:stack class)
                                    (eq :horizontal (cdr (assoc :direction props))))))
                   (loop for name in '(:title :string :label :value :rows :options)
                         for value = (cdr (assoc name props))
                         when value
                           do (format out "~:[~a~;[ ~a ]~]" (eq 'ui:button class) value))
                   (if across
                       (mapc #'walk children)
                       (dolist (child children) (walk child) (terpri out)))))))
      (mapc #'walk (headless:ui-snapshot run)))))

(defun see (run text &key (test #'identity))
  "Step RUN until its display has TEXT, as UNTIL does."
  (loop with end = (+ (get-internal-real-time) (* *patience* internal-time-units-per-second))
        do (ui:ui-run-step run)
           (when (funcall test (search text (screen-text run))) (return t))
           (when (> (get-internal-real-time) end)
             (format t "~&not seen: ~a~%~a~%" text (screen-text run))
             (return nil))
           (sleep 0.01)))

(defun button-path (run label &optional (below '()))
  "The key path of the first button with LABEL under a node with the keys BELOW."
  (labels ((walk (node path)
             (destructuring-bind (class key props children) node
               (let ((path (append path (list key))))
                 (if (and (eq 'ui:button class) (equal label (cdr (assoc :label props)))
                          (subsetp below path :test #'equal))
                     (return-from button-path path)
                     (dolist (child children) (walk child path)))))))
    (dolist (root (headless:ui-snapshot run)) (walk root '()))))

(defun push-button (run label &rest below)
  (see run (format nil "[ ~a ]" label))
  (person run (button-path run label below) :click))

(defun call-with-own-console (function space member)
  "Call FUNCTION with the run of a console of MEMBER that no agent may read."
  (let* ((console (console:make-console space member))
         (run (headless:make-headless-ui console :agent-access :none)))
    (unwind-protect (progn (see run "You are") (funcall function run))
      (ui:ui-stop run)
      (console:close-console console))))

(defmacro with-own-console ((run space member) &body body)
  `(call-with-own-console (lambda (,run) ,@body) ,space ,member))

(defun pane-p (run)
  (let ((text (screen-text run)))
    (and (or (search "Your own Lisp, as" text) (search "THE INSTANCE ITSELF. What" text)) t)))

(defun evaluate (run form)
  "The person types FORM in the prompt and sends it."
  (let ((path '("main" "work" "lisp" "form")))
    (person run path :change form)
    (person run path :submit form)))

(defun evaluations (space)
  "What the journal says was evaluated in the instance, oldest first."
  (loop for change in (space:space-changes space)
        when (string-equal "space/evaluation" (symbol-name (getf change :key)))
          collect (getf (getf change :value) :form)))

(deftest an-agent-gets-no-lisp
  (testing "where an agent can look, the pane of a person stays closed"
    (with-lisp-space (s)
      (dolist (access '(:read :act))
        (with-console (run s :member "ada" :agent-access access)
          (press run "Lisp")
          (ok (until run "Somebody else can look at this window."))
          (ng (pane-p run))))
      (with-console (run s :member "ada" :agent-access :act)
        (testing "and the agent runs none of its commands"
          (dolist (line '("lisp-console" "evaluate-form \"(+ 1 2)\"" "restart-lisp"
                          "use-instance" "leave-instance"))
            (ok (eq :unavailable (run-line run "claude" line)) line))
          (ng (pane-p run))))
      (ok (null (units)))))
  (testing "a console of an agent has none"
    (with-lisp-space (s :rules "(permit :id all :action start-image)")
      (with-own-console (run s "claude")
        (push-button run "Lisp")
        (ok (see run "Only a person has a Lisp console."))
        (ng (pane-p run))
        (ok (null (units)))))))

(deftest the-policy-says-where-images-run
  (with-lisp-space (s :rules "")
    (with-own-console (run s "ada")
      (push-button run "Lisp")
      (ok (see run "ada may not have a Lisp of their own here. owner and user may."))
      (ng (pane-p run)))
    (ok (null (units)))))

(deftest over-the-wire-a-rule-has-to-name-it
  (with-lisp-space (s)
    (with-served-apps (wire s)
      (let ((view (dial (app-wire:app-url wire s "owner") :token "owner-token")))
        (ok (sees view "You are owner."))
        (fire view '("main" "commands" "lisp") :click)
        (ok (sees view "owner may not have a Lisp of their own on the machine of this space. Nobody may."))
        (ng (search "Lisp console" (tree-text view)))
        (command-line view "use-instance")
        (ok (sees view "owner may not use Lisp in the instance itself. Nobody may."))
        (ok (null (units)))))))

(deftest the-pane-is-for-one-person
  (with-lisp-space (s)
    (with-own-console (run s "ada")
      (ng (pane-p run))
      (push-button run "Lisp")
      (ok (see run "Your own Lisp, as ada. Nothing typed here runs in the instance."))
      (ok (pane-p run))
      (ok (null (units)) "no image before the first form")
      (testing "it goes when another member comes"
        (let ((view (headless:make-headless-view run :principal "owner")))
          (ok (see run "so your Lisp is hidden."))
          (ng (pane-p run))
          (push-button run "Lisp")
          (ok (see run "Somebody else can look at this window."))
          (ng (pane-p run))
          (testing "who cannot open it, nor type in it"
            (headless:headless-view-fire view '("main" "commands" "lisp") :click)
            (ui:ui-run-step run)
            (ng (pane-p run)))))
      (ok (null (units))))))

(deftest nobody-uses-the-instance-by-default
  (with-lisp-space (s)
    (with-own-console (run s "owner")
      (push-button run "Lisp")
      (push-button run "Use the instance...")
      (ok (see run "owner may not use Lisp in the instance itself. Nobody may."))
      (ok (see run "Your own Lisp, as owner.") "it is still the own one")
      (ok (null (evaluations s)))
      (ok (null (units))))))

(defvar *touched* nil "What an evaluation in this image leaves.")

(deftest the-instance-is-recorded
  (setf *touched* nil)
  (with-lisp-space (s :rules "(permit :id attach :action attach-instance :resource \"instance\" :when (member ada))
                              (permit :id adas-lisp :action start-image :resource \"repl/here\" :when (member ada))")
    (with-own-console (run s "ada")
      (push-button run "Lisp")
      (push-button run "Use the instance...")
      (ok (see run "THE INSTANCE ITSELF. What you type runs in Demiurge, and is recorded as ada's."))
      (ng (search "Your own Lisp" (screen-text run)))
      (evaluate run "(setf demiurge/console/tests::*touched* (* 6 7))")
      (ok (see run "=> 42"))
      (ok (eql 42 *touched*) "it is this image")
      (ok (see run "instance> "))
      (testing "written down before it ran, and told"
        (ok (equal '(";; attached to the instance"
                     "(setf demiurge/console/tests::*touched* (* 6 7))")
                   (evaluations s)))
        (ok (see run "ada, in the instance itself: (setf demiurge/console/tests::*touched* (* 6 7))")))
      (testing "it says so on every tab"
        (person run '("main" "work" "body" "tabs") :select "history")
        (ok (see run "THE INSTANCE ITSELF.")))
      (testing "and while the pane is hidden"
        (push-button run "Hide Lisp")
        (ng (pane-p run))
        (ok (see run "THE INSTANCE ITSELF is still attached to this console."))
        (push-button run "Lisp")
        (ok (see run "THE INSTANCE ITSELF. What you type")))
      (push-button run "Leave the instance")
      (ok (see run "Your own Lisp, as ada."))
      (ok (see run "ada, in the instance itself: ;; left the instance"))
      (ok (null (units)) "no image was needed"))))

(deftest a-lisp-of-ones-own
  (with-lisp-space (s)
    (fill-board s)
    (let ((*patience* 60) (pid nil))
      (with-own-console (run s "ada")
        (push-button run "Lisp")
        (evaluate run "(defparameter cl-user::*mine* (* 6 7))")
        ;; what the image loads may have to be compiled first
        (let ((*patience* 300)) (ok (see run "=> COMMON-LISP-USER::*MINE*")))
        (setf pid (sup:unit-pid (first (units))))
        (ok (/= pid (sup:current-pid)))
        (ng (boundp (intern "*MINE*" :cl-user)) "it is another image")
        (testing "on the open space, as ada"
          (evaluate run "(list *me* (read-item \"report\"))")
          (ok (see run "=> (\"ada\" \"The build takes two minutes.\")")))
        (testing "what it prints of the space is the object"
          (evaluate run "(list (find-item \"timings\") (find-item \"no-such\"))")
          (ok (see run "#<item no-such>") "what is not there is text")
          (push-button run "timings" "lisp")
          (ok (see run "[ Put timings in the prompt ]") "a click opened it"))
        (testing "the open item, and the way back into the prompt"
          (evaluate run "(read-item)")
          (ok (see run "=> ((\"compile\" 40)"))
          (push-button run "Put timings in the prompt")
          (ok (see run "Lisp(find-item \"timings\")")))
        (testing "a write the gate refuses, and its restarts"
          (evaluate run "(write-item \"Mine.\" \"report\")")
          (ok (see run "You may not write report."))
          (ok (see run "[ Try again ]"))
          (push-button run "Go on with another value (the value in the prompt)")
          (ok (see run "Type the value in the prompt first"))
          (person run '("main" "work" "lisp" "form") :change ":given")
          (push-button run "Go on with another value (the value in the prompt)")
          (ok (see run "=> :GIVEN"))
          (ok (equal "The build takes two minutes." (space:space-read s "owner" "report"))))
        (testing "one the gate lets through, and the rest of the window follows"
          (evaluate run "(write-item \"The linker is slow.\" \"cause\")")
          (ok (see run "The linker is slow."))
          (ok (see run "=> \"The linker is slow.\""))
          (ok (equal "ada" (space:section-author s :cause))))
        (testing "an error stops there"
          (evaluate run "(error \"boom\")")
          (ok (see run "  boom"))
          (push-button run "Stop")
          (ok (see run "Stopped.")))
        (testing "a form that goes on for ever"
          (evaluate run "(loop (sleep 1))")
          (ok (see run "Working..."))
          (evaluate run "1")
          (ok (see run "Your Lisp is busy."))
          (sleep 1)
          (push-button run "Interrupt")
          (ok (see run "[ Stop ]")))
        (testing "a stop that is left behind"
          (evaluate run "(list :after :it)")
          (ok (see run "Left there."))
          (ok (see run "=> (:AFTER :IT)")))
        (testing "the inspector"
          (push-button run "Look inside")
          (ok (see run "Inside "))
          (push-button run ":AFTER")
          (ok (see run "Name: [ \"AFTER\" ]"))
          (push-button run "Back")
          (ok (see run "A proper list:"))
          (push-button run "Back")
          (ok (see run "Inside " :test #'not)))
        (testing "hidden, it is kept"
          (push-button run "Hide Lisp")
          (ng (pane-p run))
          (ok (pp:pid-alive-p pid))
          (push-button run "Lisp")
          (evaluate run "(1+ cl-user::*mine*)")
          (ok (see run "=> 43")))
        (testing "an image that ended"
          (evaluate run "(sb-ext:exit :abort t)")
          (ok (see run "That Lisp ended."))
          (ng (pp:pid-alive-p pid)))
        (testing "the next form starts a new one"
          (evaluate run "(boundp 'cl-user::*mine*)")
          (ok (see run "=> NIL"))
          (setf pid (sup:unit-pid (first (last (units)))))
          (ok (pp:pid-alive-p pid)))
        (testing "and so does Start it again"
          (push-button run "Start it again")
          (ok (see run "A new one starts with the next form."))
          (ng (pp:pid-alive-p pid))
          (evaluate run ":new")
          (ok (see run "=> :NEW"))
          (setf pid (sup:unit-pid (first (last (units)))))))
      (ng (pp:pid-alive-p pid) "it ends with the console")
      (ok (null (evaluations s)) "and none of it is in the journal"))))

(deftest lisp-in-a-terminal
  (with-lisp-space (s)
    (fill-board s)
    (let* ((*patience* 120)
           (console (console:make-console s "ada"))
           (run (ui:make-ui-run console (uit:make-ui-tui-backend :cols 150 :rows 44 :clock :virtual)
                                :agent-access :none)))
      (flet ((shows (text)
               (loop with end = (+ (get-internal-real-time)
                                   (* 300 internal-time-units-per-second))
                     do (ui:ui-run-step run)
                        (when (search text (screen run)) (return t))
                        (when (> (get-internal-real-time) end)
                          (format t "~&not seen: ~a~%~a~%" text (screen run))
                          (return nil))
                        (sleep 0.01))))
        (unwind-protect
             (progn
               (ui:ui-run-start run)
               (ok (shows "You are ada"))
               (ok (click-text run "[ Lisp ]"))
               (ok (shows "Your own Lisp, as ada. Nothing typed here runs in the instance."))
               (testing "the prompt has the keyboard"
                 (loop for char across "(items)"
                       do (uit:ui-tui-input run (tui:make-key-message :key :unidentified
                                                                      :text (string char)))
                          (ui:ui-run-step run))
                 (ok (shows "(items)"))
                 (uit:ui-tui-input run (tui:make-key-message :key :enter))
                 (ok (shows "=> ("))
                 (ok (search "[ timings ]" (screen run))))
               (testing "a key hides it"
                 (uit:ui-tui-input run (tui:make-key-message :key :l :modifiers '(:ctrl)))
                 (ui:ui-run-step run)
                 (ng (search "Your own Lisp" (screen run)))))
          (ui:ui-stop run)
          (console:close-console console))))))
