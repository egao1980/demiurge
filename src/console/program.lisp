(in-package #:demiurge/console)

;;; The model. Values only: ui-update copies it.

(defstruct (model (:conc-name model-))
  (tab "home")
  ;; the last SNAPSHOT, or NIL before the first
  snapshot
  ;; what the right side is about: (KIND NAME), see PROJECT-SPACE, or NIL
  detail
  ;; an invocation that waits for the person to click its next argument, or NIL
  picking
  ;; the form that is open: (COMMAND NAME . OPTIONS), see ITEM-FORM, or NIL
  form
  ;; an item that changed in a draft and in the space, and waits for somebody to say which
  ;; holds: a plist, see REFRESH-A-DRAFT, or NIL
  conflict
  ;; the number of the draft the person is asked about: throw it away?
  closing
  ;; a projection is under way; something changed since it began
  projecting dirty
  ;; the last thing that happened, for the person, and the same in the program's terms
  (notice "") (lisp-shown nil) (lisp-place :own) (lisp-typed "") (lisp-entries '()) (lisp-count 0) notice-exact
  ;; are the precise terms shown beside the plain words
  exact
  ;; the principals of the views that are connected
  (here '())
  ;; the assistant (turn.lisp): what is typed at the foot, the TURN that is shown or NIL, the
  ;; last exchanges, (QUESTION ANSWER), newest first, and the choice in the form of a
  ;; correction while it is open
  (ask-typed "")
  (turn nil)
  (turn-count 0)
  (earlier '())
  (correcting nil)
  ;; of ui-protocol/commands
  commands)

(defclass console (cmd:command-program)
  ((space :initarg :space :reader console-space)
   (member :initarg :member :reader console-member
           :documentation "The name of the member the person at the console is.")
   (changed :initform nil :accessor console-changed-p
            :documentation "Was the run told of a change that no projection began after?")
   (run :initform nil :accessor console-run)
   (feed :initform '() :accessor console-feed
         :documentation "What happened, HAPPENINGs, newest first. Only a projection touches it.")
   (last-event :initform 0 :accessor console-last-event
               :documentation "The journal event the feed was read up to.")
   (feed-lock :initform (bt2:make-lock :name "space console feed") :reader console-feed-lock)
   (draft-rows :initform '() :accessor console-draft-rows
               :documentation "DRAFT-ROWs, see there. Only a projection touches them, and the boards.")
   (draft-opening :initform '() :accessor console-draft-opening
                  :documentation "What OPENING-OFFER found out, and from what. Only a projection
touches it.")
   (draft-boards :initform '() :accessor console-draft-boards
                 :documentation "The boards of drafts that tell of their changes: (id . board).")
   (changed-drafts :initform '() :accessor console-changed-drafts
                   :documentation "The drafts somebody worked in since a projection began.")
   (remote-p :initform nil :accessor console-remote-p
             :documentation "Is its person on the other end of a wire? Another rule says then
whether an image may run for them here.")
   (in-page-p :initform nil :accessor console-in-page-p
              :documentation "Does a browser show it? Then it has no Lisp console: a page is easier
to get at than a terminal, and that pane runs code (docs/CONSOLE-WEB.md).")
   (person-image :initform nil :accessor console-person-image
                 :documentation "The DEMIURGE/IMAGES:PERSON-IMAGE of the Lisp console, or NIL.")
   (instance-link :initform nil :accessor console-instance-link
                  :documentation "The DEMIURGE/IMAGES:INSTANCE-LINK of the Lisp console, or NIL.")
   (lisp-lock :initform (bt2:make-lock :name "space console lisp") :reader console-lisp-lock)
   (lock :initform (bt2:make-lock :name "space console") :reader console-lock))
  (:default-initargs :surfaces-at '("main") :command-shortcuts t)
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

(defun tell-changed (console &optional draft)
  "Send the run one :CHANGED for all the changes until the next projection begins. Called
inside a write, with the board's lock held, so it only sends. DRAFT is the number of the draft
that was written in."
  (let ((run (console-run console)))
    (when (and run (ui:ui-run-live-p run)
               (bt2:with-lock-held ((console-lock console))
                 (when draft
                   (pushnew draft (console-changed-drafts console)))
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
  "Stop following the space, and end the Lisp image of the person. The run, if it is still
there, shows what it has."
  (setf (console-run console) nil)
  (let ((board (space:space-board (console-space console))))
    (when board
      (bb:remove-section-write-interceptor board console)))
  (forget-drafts console)
  (close-lisp console)
  console)

(defparameter *feed-length* 500 "A console remembers so many things that happened.")

(defun project (console detail)
  (let* ((changed-drafts (bt2:with-lock-held ((console-lock console))
                           (setf (console-changed-p console) nil)
                           (shiftf (console-changed-drafts console) '())))
         (space (console-space console))
         (member (console-member console))
         ;; the board first: reading it waits for an update that is under way, and the
         ;; journal has that update by then
         (snapshot (project-space space member detail console changed-drafts)))
    ;; one projection at a time reads on from where the last one stopped. Not under
    ;; CONSOLE-LOCK: a write waits for that one (TELL-CHANGED), and this waits for writes
    (bt2:with-lock-held ((console-feed-lock console))
      (multiple-value-bind (new last)
          (happenings space member :after (console-last-event console))
        (let ((feed (append (reverse new) (console-feed console))))
          (setf (console-feed console) (subseq feed 0 (min *feed-length* (length feed)))
                (console-last-event console) last)))
      (setf (snapshot-feed snapshot) (console-feed console)))
    snapshot))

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
           (ui:shortcut "Ctrl+g" '(:to-ask))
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
  "The member who acts: the assistant while a proposal of it runs, which its person said yes
to; else who the event comes from."
  (or (and *proposal* (turn-member *proposal*))
      (principal-member console ui:*ui-event-principal*)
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

(defun deed (action resource &optional arguments)
  "What ACTION on RESOURCE is called, after `to`."
  (let ((expert (and (uiop:string-prefix-p "space/learned/" resource)
                     (subseq resource (length "space/learned/"))))
        (draft (name-after resource "space/draft/")))
    (cond (expert (format nil "~:[decide about~;~:*~a~] suggestions for ~a"
                          (cdr (assoc action '(("propose" . "make") ("trial" . "try"))
                                      :test #'equal))
                          expert))
          ((and draft (equal action "accept"))
           (format nil (cond ((getf arguments :return) "ask for changes of draft ~d")
                             ((getf arguments :reject) "turn draft ~d down")
                             (t "accept draft ~d"))
                   draft))
          (draft (format nil "~a ~:[~;in ~]draft ~d" action (equal action "work") draft))
          ((and (equal action "open") (equal resource "space/draft")) "open a draft")
          ((equal action "write") (format nil "change ~a" resource))
          ((equal action "start-image")
           (if (equal resource "repl/remote")
               "have a Lisp of their own on the machine of this space"
               "have a Lisp of their own here"))
          ((equal action "attach-instance") "use Lisp in the instance itself")
          (t (format nil "~a ~a" action resource)))))

(defun refusal-text (space condition)
  "What the gate refused, in words, and who may do it."
  (let* ((member (space:space-forbidden-member condition))
         (name (if (stringp member) member (space:member-name member)))
         (action (string-downcase (space:space-forbidden-action condition)))
         (resource (section-name (space:space-forbidden-resource condition)))
         (arguments (space:space-forbidden-arguments condition))
         (deed (deed action resource (and (plist-p arguments) arguments)))
         (rule (let ((decision (space:space-forbidden-decision condition)))
                 (and decision (policy:decision-rule decision)))))
    (if (typep condition 'space:space-approval-denied)
        (format nil "~a asked to ~a, and was not allowed to." name deed)
        (format nil "~a may not ~a.~@[ ~a~] ~:[Nobody may.~;~:*~{~a~} may.~]"
                name deed
                (cdr (assoc (and rule (policy:policy-rule-id rule))
                            '(("another-accepts-a-draft" . "They opened it or wrote in it.")
                              ("accepts-what-it-reads" . "It changes something they may not read.")
                              ("enough-drafts" . "They have as many open as one may have."))
                            :test #'equal))
                (and-parts (others-who-may space action resource arguments))))))

(defun check-exactly (space viewer condition)
  "What the checker of CONDITION, a SECTION-CHECK-FAILED, said, for VIEWER; NIL when it can have
said what they may not read."
  (and (space:checker-readable-p space viewer (space:section-check-failed-checker condition))
       (princ-to-string condition)))

(defun act (console model doing function &key done failing)
  "Call FUNCTION off the UI thread: it may wait for a person's answer. DOING is said
meanwhile. Then DONE is said, or the string FUNCTION returns; what the gate refuses is said
as REFUSAL-TEXT does, and any other error after FAILING. For a proposal of the assistant what
it names has to be as it was shown, or FUNCTION is not called; and what came of it is kept."
  (let* ((space (console-space console))
         (person (console-member console))
         (turn *proposal*)
         (id (and turn (turn-id turn))))
    (flet ((note (state &optional said)
             (when turn
               (apply #'note-turn space person turn state (and said (list :outcome said))))))
      (setf (model-notice model) doing
            (model-notice-exact model) nil)
      (values model
              (ui:task (lambda ()
                         (handler-bind
                             ((error (lambda (condition) (note :failed (princ-to-string condition)))))
                           (let ((result
                                   (handler-case
                                       (let ((value (space:call-with-approvals
                                                     space
                                                     (lambda ()
                                                       (when turn (require-unchanged space turn))
                                                       (funcall function)))))
                                         (if (or (stringp value)
                                                 ;; it says itself what came of it
                                                 (and (consp value)
                                                      (member (first value)
                                                              '(:refused :conflict :moved :closing))))
                                             value
                                             done))
                                     (proposal-changed (condition)
                                       (list :changed (proposal-changed-names condition)))
                                     (space:section-stale (condition)
                                       (list :changed
                                             (list (section-name (space:section-stale-key condition)))))
                                     (space:space-forbidden (condition)
                                       (list :refused (refusal-text space condition)
                                             (princ-to-string condition)))
                                     (space:section-check-failed (condition)
                                       (list :refused
                                             (format nil "~a proposed a change to ~a. The check ~a refused it."
                                                     (space:section-check-failed-member condition)
                                                     (section-name (space:section-check-failed-key condition))
                                                     (space:section-check-failed-checker condition))
                                             (check-exactly space person condition)))
                                     (space:draft-error (condition)
                                       (list :refused (draft-trouble condition)
                                             (princ-to-string condition))))))
                             (cond ((atom result) (note :ran result))
                                   ((eq :moved (first result)) (note :ran (second result)))
                                   (t (note (first result) (princ-to-string (second result)))))
                             result)))
                       :message (if turn (list :assistant-done id) '(:done))
                       :error-message (if turn
                                          (list :assistant-broke id failing)
                                          (list :failed failing)))))))

(defun take-result (model result)
  "Say RESULT, what came of ACT: a text or NIL, or (:refused TEXT EXACT); (:conflict TEXT CONFLICT),
a question of a refresh; (:closing TEXT DRAFT), the draft is asked about again; (:moved TEXT FROM
TO), and where the detail FROM is on the screen there is TO. MODEL is a copy already."
  (destructuring-bind (kind &optional text about to) (if (consp result) result (list nil result))
    (setf (model-notice model) (or text "")
          (model-notice-exact model) (and (eq kind :refused) about))
    (case kind
      (:conflict (setf (model-conflict model) about))
      (:closing (setf (model-closing model) about))
      (:moved (when (equal about (model-detail model))
                (setf (model-detail model) to))))
    model))

(defun drop-lost-form (model)
  "A form of an item in a draft that is not there any more closes, and says so. MODEL is a copy
already."
  (destructuring-bind (&optional command item &key draft &allow-other-keys) (model-form model)
    (declare (ignore command))
    (let ((snapshot (model-snapshot model)))
      (when (and draft
                 (equal (list :drafted (list draft item)) (snapshot-detail snapshot))
                 (null (snapshot-drafted snapshot)))
        (setf (model-form model) nil
              (model-notice model)
              (format nil "~a in draft ~d is not there for you any more, so nothing was saved. The space is as it was."
                      item draft)
              (model-notice-exact model) nil))
      model)))

(defun explain-to (console model kind name)
  (setf (model-detail model) (list kind name))
  (refresh console model))

(defun do-command (console model name &key entry value support reason id note expert expect)
  (let* ((space (console-space console))
         (item (and entry (section-name entry))))
    (flet ((open-form ()
             (setf (model-form model) (list name item))
             model)
           (write-value (member support)
             (let ((seen (seen-option *proposal* item)))
               (act console model (format nil "One moment: ~a changes ~a." member item)
                    (lambda ()
                      (apply #'space:space-write space member item (read-value space item value)
                             :support support seen)
                      nil)
                    :done (format nil "~a changed ~a." member item)
                    :failing (format nil "~a could not change ~a" member item))))
           (answer (member answer doing done)
             (act console model (format nil "One moment: ~a ~a request ~d." member doing id)
                  (lambda () (space:answer-approval space member id answer :note note) nil)
                  :done (format nil "~a ~a request ~d." member done id)
                  :failing (format nil "~a could not answer request ~d" member id)))
           (on-lesson (doing done function &rest arguments)
             (let ((member (acting-member console)))
               (act console model (format nil "One moment: ~a ~a suggestion ~d." member doing id)
                    (lambda () (apply function space member id arguments))
                    :done (format nil done member id)
                    :failing (format nil "That did not work for suggestion ~d" id)))))
      (ecase name
        (show-entry (explain-to console model :show item))
        (how-entry (explain-to console model :how item))
        (why-entry (explain-to console model :why item))
        (why-ran (explain-to console model :ran expert))
        (show-lesson (explain-to console model :lesson id))
        (write-entry
         (if value
             (write-value (acting-member console) '())
             (open-form)))
        (conclude-entry (write-value (acting-member console) (entry-names support)))
        (reject-entry
         (let ((member (acting-member console)))
           (cond ((null reason) (open-form))
                 ((string= "" (string-trim " " reason))
                  (setf (model-notice model) "Say what is wrong with it first.")
                  (open-form))
                 (t
                  (act console model (format nil "One moment: ~a says ~a is wrong." member item)
                       (lambda () (reject space member item reason (read-expectations item expect)))
                       :failing (format nil "~a could not correct ~a" member item))))))
        (approve-request (answer (acting-member console) :approve "allows" "allowed"))
        (deny-request (answer (acting-member console) :deny "refuses" "refused"))
        (try-lesson (on-lesson "tries" "~a tried suggestion ~d." #'try-a-lesson))
        (accept-lesson (on-lesson "puts in force" "~a put suggestion ~d in force."
                                  #'space:accept-lesson))
        (reject-lesson (on-lesson "turns down" "~a turned suggestion ~d down."
                                  #'space:reject-lesson reason))
        (retire-lesson (on-lesson "withdraws" "~a withdrew suggestion ~d."
                                  #'space:retire-lesson reason))
        (run-experts
         (act console model "One moment: the helpers are working."
              (lambda () (space:run-space space) nil)
              :done (format nil "The helpers worked~@[, in the space and not in draft ~d~]."
                            (draft-on-screen model))
              :failing "The helpers could not finish"))))))

;;; Objects that fill arguments ------------------------------------------------------------

(defparameter *draft-commands*
  '(show-draft compare-drafts show-drafted write-drafted accept-draft reject-draft return-draft
    refresh-draft))

(defun run-command (console model invocation)
  "MODEL is a copy already."
  (let ((name (first invocation)))
    (apply (cond ((member name *draft-commands*) #'do-draft)
                 ((member name '(open-draft ready-draft close-draft)) #'do-draft-work)
                 (t #'do-command))
           console model invocation)))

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
         (drop-lost-form model)
         (if (model-dirty model) (refresh console model) model))
        (:unreadable
         (setf (model-projecting model) nil
               (model-notice model) (format nil "~a" (first arguments))
               (model-notice-exact model) nil)
         ;; what changed meanwhile is still to be read
         (if (model-dirty model) (refresh console model) model))
        (:done (refresh console (take-result model (first arguments))))
        (:failed
         (setf (model-notice model) (format nil "~a: ~a" (first arguments) (second arguments))
               (model-notice-exact model) nil)
         (refresh console model))
        (:tab (setf (model-tab model) (first arguments)) model)
        (:close
         (setf (model-detail model) nil
               (model-closing model) nil)
         (refresh console model))
        (:keep-draft (setf (model-closing model) nil) model)
        (:pick (pick model arguments))
        (:exact (setf (model-exact model) (not (model-exact model))) model)
        (:form (setf (model-form model) arguments) model)
        (:form-choice
         (when (model-form model)
           (setf (model-form model)
                 (list (first (model-form model)) (second (model-form model))
                       :choice (first arguments))))
         model)
        (:filled
         ;; a form that was filled in is the invocation of its command, and goes through the
         ;; gate of ui-protocol/commands as the one who submitted it
         (destructuring-bind (command item filled) arguments
           (let ((entry (and (model-snapshot model) (find-entry (model-snapshot model) item))))
             (cond ((null entry)
                    (setf (model-form model) nil
                          (model-notice model)
                          (format nil "~a is not there for you to read any more." item))
                    model)
                   (t
                    (ui:ui-update
                     console model
                     (ecase command
                       (write-entry
                        (list command :entry item :value (filled-value entry filled)))
                       (reject-entry
                        (let ((expect (filled-expectations entry filled)))
                          (list* command :entry item :reason (or (getf filled :reason) "")
                                 (and expect (list :expect expect))))))))))))
        (:filled-drafted
         (destructuring-bind (draft item filled) arguments
           (let* ((drafted (and (model-snapshot model) (snapshot-drafted (model-snapshot model))))
                  (entry (getf drafted :entry)))
             (cond ((and entry (eql draft (getf drafted :id)) (equal item (entry-name entry)))
                    (ui:ui-update console model
                                  (list 'write-drafted :draft draft :entry item
                                                       :value (filled-value entry filled))))
                   (t
                    (setf (model-form model) nil
                          (model-notice model)
                          (format nil "~a is not there for you to read any more." item))
                    model)))))
        (:view (values model (ui:effect (lambda () (presence ui:*ui*)))))
        (:here
         (setf (model-here model) (first arguments))
         (hide-when-watched console model))
        ((lisp-console evaluate-form restart-lisp use-instance leave-instance
                       :lisp-answer :lisp-failed :lisp-view :lisp-no-view :lisp-instance :lisp-left
                       :lisp-typed :lisp-paste :lisp-pick :lisp-interrupt :lisp-look :lisp-part :lisp-back)
         (do-lisp console model name arguments))
        ((ask-assistant do-proposal cancel-proposal correct-answer suggest-prompt
                        :ask-typed :to-ask :assistant-close :assistant-choice :assistant-form :assistant-filled
                        :assistant-answered :assistant-again :assistant-done :assistant-broke
                        :assistant-corrected :assistant-noted :assistant-failed)
         (do-assistant console model name arguments))
        (t
         (setf (model-picking model) nil
               (model-form model) nil
               (model-closing model) nil)
         (run-command console model message))))))
