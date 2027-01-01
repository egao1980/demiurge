(in-package #:demiurge/console)

;;; The model. Values only: ui-update copies it.

(defstruct (model (:conc-name model-))
  (tab "board")
  ;; the last SNAPSHOT, or NIL before the first
  snapshot
  ;; what the right side is about: (KIND NAME), see PROJECT-SPACE, or NIL
  detail
  ;; an invocation that waits for the person to click its next argument, or NIL
  picking
  ;; a projection is under way; something changed since it began
  projecting dirty
  ;; the last thing that happened, for the person
  (notice "")
  ;; the principals of the views that are connected
  (here '())
  ;; of ui-protocol/commands
  commands)

(defclass console (cmd:command-program)
  ((space :initarg :space :reader console-space)
   (member :initarg :member :reader console-member
           :documentation "The name of the member the person at the console is.")
   (changed :initform nil :accessor console-changed-p
            :documentation "Was the run told of a change that no projection began after?")
   (run :initform nil :accessor console-run)
   (lock :initform (bt2:make-lock :name "space console") :reader console-lock))
  (:default-initargs :surfaces-at '("main"))
  (:documentation "A ui-protocol program over a space. See MAKE-CONSOLE."))

(defun manifest-member (space name)
  "The [[member]] NAME of the manifest of SPACE, or NIL: an expert is none."
  (find name (space:space-members space) :key #'space:member-name :test #'equal))

(defun make-console (space member)
  "The console of the open SPACE for MEMBER, the name of a [[member]] of its manifest: a
ui-protocol program. Another name signals NOT-A-MEMBER; USE-VALUE takes another one.

It shows what MEMBER may read, to everybody who looks at the run. What is done in it is
done by the member the event comes from: MEMBER for the display's own person, whom
ui-protocol calls (:person \"user\"), and the member of that name for another view or an
agent."
  (loop until (manifest-member space member)
        do (setf member (restart-case (error 'not-a-member :name member
                                                           :space (space:space-name space))
                          (use-value (name)
                            :report "Open the console of another member."
                            :interactive (lambda ()
                                           (format *query-io* "Member: ")
                                           (finish-output *query-io*)
                                           (list (read-line *query-io*)))
                            name))))
  (make-instance 'console :space space :member member))

(defmethod command:context-facts ((model model))
  (let ((snapshot (model-snapshot model)))
    `((experts ,(if (and snapshot (snapshot-scheduled snapshot)) "scheduled" "idle")))))

(defmethod command:context-groups ((model model)) '(space-console))

(defmethod cmd:model-command-state ((model model)) (model-commands model))

(defmethod cmd:model-with-command-state ((model model) state)
  (let ((new (copy-model model)))
    (setf (model-commands new) state)
    new))

;;; The sections, as a subscription ------------------------------------------------------

(defun tell-changed (console)
  "Send the run one :CHANGED for all the changes until the next projection begins. Called
inside a write, with the board's lock held, so it only sends."
  (let ((run (console-run console)))
    (when (and run (ui:ui-run-live-p run)
               (bt2:with-lock-held ((console-lock console))
                 (unless (console-changed-p console)
                   (setf (console-changed-p console) t))))
      (ui:ui-send '(:changed) run))))

(defun watch-sections (console run)
  "Have RUN told of every change on the board of the space and in its workspaces."
  (setf (console-run console) run)
  (bb:add-section-write-interceptor
   (space:space-board (console-space console)) console
   (lambda (board changes)
     (declare (ignore board changes))
     (tell-changed console))))

(defun close-console (console)
  "Stop following the space. The run, if it is still there, shows what it has."
  (setf (console-run console) nil)
  (let ((board (space:space-board (console-space console))))
    (when board
      (bb:remove-section-write-interceptor board console)))
  console)

(defun project (console detail)
  (bt2:with-lock-held ((console-lock console))
    (setf (console-changed-p console) nil))
  (project-space (console-space console) (console-member console) detail))

(defun refresh (console model)
  "MODEL, and the command that reads the space again, off the UI thread. One projection at
a time: a change during one is seen by the next."
  (cond ((model-projecting model)
         (setf (model-dirty model) t)
         model)
        (t
         (setf (model-projecting model) t
               (model-dirty model) nil)
         (let ((detail (model-detail model)))
           (values model (ui:task (lambda () (project console detail))
                                  :message '(:projected) :error-message '(:unreadable)))))))

(defmethod ui:ui-init ((console console))
  (multiple-value-bind (model command) (refresh console (make-model))
    (values model
            ;; first the watch: what is written before the projection is in it
            (ui:batch (ui:effect (lambda () (watch-sections console ui:*ui*) nil)) command))))

(defmethod ui:ui-subscriptions ((console console) model)
  (let ((snapshot (model-snapshot model)))
    (list* (ui:view-event '(:view))
           ;; an activation that ends writes nothing
           (when (and snapshot (plusp (snapshot-waiting snapshot)))
             (list (ui:every 2 '(:changed)))))))

;;; Who ----------------------------------------------------------------------------------

(defun person-p (member)
  (string-equal "person" (space:member-kind member)))

(defun principal-member (console principal)
  "The name of the member PRINCIPAL is, or NIL: a person is a member of kind person, and
an agent is one of another kind."
  (destructuring-bind (&optional kind name) principal
    (if (and (eq kind :person) (equal name "user"))
        (console-member console)
        (let ((member (manifest-member (console-space console) name)))
          (when (and member
                     (case kind
                       (:person (person-p member))
                       (:agent (not (person-p member)))))
            name)))))

(defun acting-member (console)
  (or (principal-member console ui:*ui-event-principal*)
      (ui:ui-refuse :not-a-member)))

(defmethod ui:ui-refusal-text ((reason (eql :not-a-member)) because run)
  (declare (ignore because run))
  "not-a-member: nobody of that name and kind is a member of the space")

(defun presence (run)
  "The message that says whose views are connected to RUN."
  (list :here (remove-duplicates
               (loop for view in (ui:ui-views run)
                     when (eq :connected (getf view :link))
                       collect (ui:ui-view-principal run (getf view :id)))
               :test #'equal)))

;;; Doing ----------------------------------------------------------------------------------

(defun act (console model what function)
  "Do WHAT, a string, by calling FUNCTION off the UI thread: it may wait for a person's
answer."
  (let ((space (console-space console)))
    (setf (model-notice model) (format nil "~a ..." what))
    (values model
            (ui:task (lambda ()
                       (let ((value (space:call-with-approvals space function)))
                         (if (stringp value) value what)))
                     :message '(:done) :error-message `(:failed ,what)))))

(defun explain-to (console model kind name)
  (setf (model-detail model) (list kind name))
  (refresh console model))

(defun do-command (console model name &key entry value support reason id note expert expect)
  (let ((space (console-space console)))
    (flet ((write-value (member support)
             (act console model (format nil "~a writes ~a" member entry)
                  (lambda ()
                    (space:space-write space member (section-name entry)
                                       (read-value space (section-name entry) value)
                                       :support support)
                    nil)))
           (answer (member answer)
             (act console model (format nil "~a ~(~a~) request ~d" member answer id)
                  (lambda () (space:answer-approval space member id answer :note note) nil)))
           (on-lesson (does function &rest arguments)
             (let ((member (acting-member console)))
               (act console model (format nil "~a ~a lesson ~d" member does id)
                    (lambda () (apply function space member id arguments))))))
      (ecase name
        (show-entry (explain-to console model :show (section-name entry)))
        (how-entry (explain-to console model :how (section-name entry)))
        (why-entry (explain-to console model :why (section-name entry)))
        (why-ran (explain-to console model :ran expert))
        (show-lesson (explain-to console model :lesson id))
        (write-entry (write-value (acting-member console) '()))
        (conclude-entry (write-value (acting-member console) (entry-names support)))
        (reject-entry
         (let ((member (acting-member console)))
           (act console model (format nil "~a rejects ~a" member entry)
                (lambda ()
                  (reject space member (section-name entry) reason
                          (read-expectations (section-name entry) expect))))))
        (approve-request (answer (acting-member console) :approve))
        (deny-request (answer (acting-member console) :deny))
        (try-lesson (on-lesson "tries" #'try-a-lesson))
        (accept-lesson (on-lesson "accepts" #'space:accept-lesson))
        (reject-lesson (on-lesson "rejects" #'space:reject-lesson reason))
        (retire-lesson (on-lesson "retires" #'space:retire-lesson reason))
        (run-experts
         (act console model "the experts ran" (lambda () (space:run-space space) nil)))))))

;;; Objects that fill arguments ------------------------------------------------------------

(defun next-presented (invocation)
  "The argument of INVOCATION that the next click fills, or NIL, and whether another click
is needed after it."
  (let ((open (remove-if-not #'presented-type (command:missing-arguments invocation))))
    (values (first open) (rest open))))

(defun click-message (model type default)
  "The message of an object of TYPE when it is clicked; the object's name is added at its
end. It fills the argument the person was asked for, when the types fit, and the whole
invocation goes through the gate of ui-protocol/commands like any other. Else it is the
message DEFAULT."
  (let ((picking (model-picking model)))
    (multiple-value-bind (argument more) (and picking (next-presented picking))
      (cond ((not (and argument (eq type (presented-type argument)))) default)
            (more `(:pick ,@picking ,(command:argument-name argument)))
            (t `(,@picking ,(command:argument-name argument)))))))

(defun pick (model invocation)
  "Wait for a click that fills the next argument of INVOCATION; NIL: for none."
  (setf (model-picking model)
        (and invocation (command:validate-invocation invocation :coerce t)))
  model)

;;; Update -----------------------------------------------------------------------------------

(defmethod ui:ui-update ((console console) model message)
  (let ((model (copy-model model)))
    (destructuring-bind (name &rest arguments) message
      (case name
        (:changed (refresh console model))
        (:projected
         (setf (model-snapshot model) (first arguments)
               (model-projecting model) nil)
         (if (model-dirty model) (refresh console model) model))
        (:unreadable
         (setf (model-projecting model) nil
               (model-notice model) (format nil "~a" (first arguments)))
         model)
        (:done
         (setf (model-notice model) (first arguments))
         (refresh console model))
        (:failed
         (setf (model-notice model) (format nil "~a: refused. ~a" (first arguments)
                                            (second arguments)))
         (refresh console model))
        (:tab (setf (model-tab model) (first arguments)) model)
        (:close (setf (model-detail model) nil) (refresh console model))
        (:pick (pick model arguments))
        (:view (values model (ui:effect (lambda () (presence ui:*ui*)))))
        (:here (setf (model-here model) (first arguments)) model)
        (t
         (setf (model-picking model) nil)
         (apply #'do-command console model name arguments))))))
