(in-package #:demiurge/space)

;;; The control board (docs/SPACE-S5D.md): which pending activation runs next is
;;; decided by rules over the sections space/control/*, and the choice is written
;;; down with its reasons. The agenda is blackboard-protocol's; it asks here
;;; (BLACKBOARD-KSAR-CHOOSER).

(defparameter *control-sections*
  '(("space/control/strategy" :relation "strategy" :fields ("rank" "by"))
    ("space/control/focus" :relation "focus")
    ("space/control/handoff" :relation "handoff" :fields ("to"))
    ("space/control/rating"))
  "The sections under space/ that a manifest may declare, and how their entries are
facts. space/control/rating holds rules.")

(defparameter *instance-sections*
  (append *control-sections*
          '(("space/control/goal" :relation "goal")
            ("space/impasse")
            ("space/lesson")
            ("space/draft")
            ("space/assistant/prompt" :schema "string")))
  "All the sections under space/ that a manifest may declare. The last ones are for
impasses (impasses.lisp), lessons (learning.lisp), drafts (drafts.lisp) and the assistant
(assistant.lisp), and take no part in a choice.")

(defparameter *control-argument-types*
  '((:strategy real string) (:focus string) (:handoff string) (:goal string))
  "The types of the arguments of the control relations.")

(defparameter *handoff-key* :space/control/handoff)
(defparameter *rating-key* :space/control/rating)
(defparameter *choice-key* :space/control/choice
  "The instance's record of the last choice.")

(defparameter *default-strategy* '("control" "handoff" "focus" "priority"))

(defparameter *candidate-relations*
  '((:pending . 1) (:expert . 2) (:trigger . 2) (:about . 2) (:controls . 1)
    (:priority . 2) (:recency . 2) (:specificity . 2))
  "The facts about what waits, with their number of arguments.")

(defparameter *control-rules*
  (mapcar
   #'%parse-rule
   '(;; the criteria: (:better CRITERION a b)
     (rule control (:better "control" ?a ?b)
      :- (:controls ?a) (:pending ?b) (not (:controls ?b)))
     (rule handed-off (:handed-off ?a) :- (:expert ?a ?expert) (:handoff ?expert))
     (rule handoff (:better "handoff" ?a ?b)
      :- (:handed-off ?a) (:pending ?b) (not (:handed-off ?b)))
     (rule in-focus (:in-focus ?a) :- (:about ?a ?name) (:focus ?name))
     (rule focus (:better "focus" ?a ?b)
      :- (:in-focus ?a) (:pending ?b) (not (:in-focus ?b)))
     (rule priority (:better "priority" ?a ?b)
      :- (:priority ?a ?x) (:priority ?b ?y) (> ?x ?y))
     (rule recency (:better "recency" ?a ?b)
      :- (:recency ?a ?x) (:recency ?b ?y) (> ?x ?y))
     (rule specificity (:better "specificity" ?a ?b)
      :- (:specificity ?a ?x) (:specificity ?b ?y) (> ?x ?y))
     ;; the strategy: the first criterion that tells two apart decides
     (rule overruled (:overruled ?criterion ?a ?b)
      :- (:better ?criterion ?a ?b) (:strategy ?rank ?criterion)
         (:better ?other ?b ?a) (:strategy ?before ?other) (<= ?before ?rank))
     (rule first-difference (:beats ?a ?b ?criterion)
      :- (:better ?criterion ?a ?b) (:strategy ?rank ?criterion)
         (not (:overruled ?criterion ?a ?b)))
     (rule beaten (:beaten ?b) :- (:beats ?a ?b ?criterion))))
  "Conflict resolution. The rating rules of a space are added to these.")

;;; What a control section may hold

(defun %control-relation-arities ()
  (append *candidate-relations*
          (loop for (relation . types) in *control-argument-types*
                collect (cons relation (length types)))
          '((:better . 3))))

(defun %rating-rules (text)
  "The rules in TEXT, which may be added to *CONTROL-RULES*. Signals an error that
says why they may not."
  (unless (stringp text)
    (error "rating rules are a text"))
  (let* ((rules (%text-rules text))
         (arities (append (%control-relation-arities)
                          (%head-arities rules)))
         (given (remove :better
                        (mapcar #'car (append (%control-relation-arities)
                                              (%head-arities *control-rules*))))))
    (dolist (rule rules)
      (let ((problem (%rule-problem rule arities given)))
        (when problem
          (error "~a" problem))))
    ;; unsafe or unstratifiable together with the others?
    (logic-protocol:make-program :rules (append *control-rules* rules))
    rules))

(defun %control-mismatch (section value)
  "Why VALUE is nothing SECTION can hold when it is a control section, a text, or
NIL."
  (handler-case
      (cond
        ((eq *rating-key* (section-key section))
         (%rating-rules value)
         nil)
        ((assoc (%lower (section-key section)) *instance-sections* :test #'string=)
         (loop with types = (rest (assoc (section-relation section)
                                         *control-argument-types*))
               for (nil . arguments) in (%project-section section value)
               thereis (loop for argument in arguments
                             for type in types
                             for field in (or (section-fields section)
                                              (list (section-relation section)))
                             unless (typep argument type)
                               return (if (eq :none argument)
                                          (format nil "an entry has no ~s" (%lower field))
                                          (format nil "the ~s ~s is not a ~(~a~)"
                                                  (%lower field) argument
                                                  (if (eq 'real type) "number" type)))))))
    (error (condition)
      (%logic-text condition))))

;;; The manifest

(defun %control-entry (entry path)
  "ENTRY, a [[section]] of the manifest PATH, with the relation and the fields of a
control section when it declares one."
  (let* ((name (string-downcase (getf entry :key)))
         (control (assoc name *instance-sections* :test #'string=)))
    (cond ((not (equal "space" (%key-namespace name)))
           entry)
          ((null control)
           (%manifest-error path "section ~s: the space/ namespace is the instance's own" name))
          (t
           (dolist (key '(:schema :merge :relation :fields))
             (when (getf entry key)
               (%manifest-error path "section ~s is a control section and has no key ~s"
                                name (%lower key))))
           (append entry (rest control))))))

(defun %check-control-experts (experts sections path)
  (dolist (expert experts)
    (let ((name (expert-entry-name expert))
          (kind (expert-entry-kind expert)))
      (flet ((check-key (key given section)
               (when given
                 (when (%derived-keys expert)
                   (%manifest-error path "expert ~s: the key ~s is not for experts of kind ~s"
                                    name key (%lower kind)))
                 (unless (find section sections :key #'section-key)
                   (%manifest-error path "expert ~s has ~s and the section ~s has no [[section]] entry"
                                    name key (%lower section))))))
        (when (member *choice-key* (expert-entry-watch expert))
          (%manifest-error path "expert ~s watches ~s, which is written whenever an expert is chosen"
                           name (%lower *choice-key*)))
        (check-key "on-handoff" (expert-entry-on-handoff expert) *handoff-key*)
        (check-key "on-impasse" (expert-entry-on-impasse expert) :space/impasse)
        (when (and (expert-entry-on-handoff expert) (expert-entry-on-impasse expert))
          (%manifest-error path "expert ~s has both ~s and ~s" name "on-handoff" "on-impasse"))))))

;;; What waits, as facts

(defun %watcher-expert (space ksar)
  "The [[expert]] whose watcher activated KSAR, or NIL."
  (let ((name (cdr (assoc (blackboard-protocol:ksar-watcher-id ksar)
                          (%space-watcher-owners space) :test #'equal))))
    (and name (find name (space-experts space)
                    :key #'expert-entry-name :test #'string=))))

(defun %ksar-trigger (ksar)
  "The name of the section that activated KSAR, or NIL."
  (let ((key (blackboard-protocol:ksar-triggered-key ksar)))
    (and key (not (eq :initial key)) (%lower key))))

(defun %watched-count (space expert ksar)
  (length (or (and expert (expert-entry-watch expert))
              (let ((watcher (blackboard-protocol:get-watcher
                              (%space-board space)
                              (blackboard-protocol:ksar-watcher-id ksar))))
                (and watcher (blackboard-protocol:watcher-requires watcher))))))

(defun %about (space expert trigger)
  "The names under which an activation of EXPERT by the section TRIGGER can be in
focus."
  (let* ((sections (append (and trigger (list trigger))
                           (and expert (mapcar #'%lower (%derived-keys expert)))))
         (levels (loop for name in sections
                       for section = (find-section space name)
                       when (and section (section-level section))
                         collect (section-level section))))
    (remove-duplicates (append (and expert (list (expert-entry-name expert)))
                               sections levels)
                       :test #'string= :from-end t)))

(defun %candidate-facts (space id ksar)
  (let* ((expert (%watcher-expert space ksar))
         (trigger (%ksar-trigger ksar)))
    (append (list (list :pending id)
                  (list :priority id (rational (blackboard-protocol:ksar-priority ksar)))
                  (list :recency id (or (and trigger (%current-event space trigger)) 0))
                  (list :specificity id (%watched-count space expert ksar)))
            (and expert (list (list :expert id (expert-entry-name expert))))
            (and trigger (list (list :trigger id trigger)))
            (and expert
                 (intersection (%derived-keys expert)
                               (mapcar #'section-key (%control-board space)))
                 (list (list :controls id)))
            (loop for name in (%about space expert trigger)
                  collect (list :about id name)))))

(defun %candidates (space ksars)
  "What can be chosen among KSARS, in their order, as (ID . KSAR). Activations of
one watcher by one section with one priority are one candidate, the oldest: no
rule could tell them apart."
  (let ((seen '())
        (candidates '()))
    (dolist (ksar ksars (nreverse candidates))
      (let* ((expert (%watcher-expert space ksar))
             (trigger (%ksar-trigger ksar))
             (same (list (blackboard-protocol:ksar-watcher-id ksar) trigger
                         (blackboard-protocol:ksar-priority ksar)
                         (blackboard-protocol:ksar-workspace ksar))))
        (unless (member same seen :test #'equal)
          (push same seen)
          (let ((name (format nil "~a~@[ on ~a~]"
                              (if expert
                                  (expert-entry-name expert)
                                  (string-downcase
                                   (princ-to-string
                                    (blackboard-protocol:ksar-watcher-id ksar))))
                              trigger)))
            (push (cons (loop for id = name then (format nil "~a #~d" name count)
                              for count from 2
                              while (assoc id candidates :test #'string=)
                              finally (return id))
                        ksar)
                  candidates)))))))

;;; The choice

(defun %control-board (space)
  "The declared control sections of SPACE."
  (remove-if-not (lambda (section)
                   (assoc (%lower (section-key section)) *control-sections*
                          :test #'string=))
                 (space-sections space)))

(defun %control-program (space facts)
  "The program that rates FACTS by the control board of SPACE. Second value: the
entries of the control board that are there, as (NAME EVENT)."
  (let* ((board (%space-board space))
         (sections (%control-board space))
         (rating (and (find *rating-key* sections :key #'section-key)
                      (blackboard-protocol:read-section board *rating-key*))))
    (multiple-value-bind (control references)
        (%board-facts board (remove nil sections :key #'section-relation))
      (values (logic-protocol:make-program
               :rules (append *control-rules* (and rating (%rating-rules rating)))
               :facts (append facts control
                              (unless (assoc :strategy control)
                                (loop for criterion in *default-strategy*
                                      for rank from 1
                                      collect (list :strategy rank criterion)))))
              (append (mapcar #'rest references)
                      (and rating
                           (let ((name (%lower *rating-key*)))
                             (list (list name (%current-event space name))))))))))

(defun %record-choice (space id ksar program conclusions references &key over by tied)
  "Write down that the candidate ID runs next, because of CONCLUSIONS of PROGRAM."
  (let ((expert (%watcher-expert space ksar)))
    (setf (%space-chosen space) ksar)
    (%as-instance (space)
      (let ((*grounds* (list (%lower *choice-key*)
                             :from references
                             :because (getf (%conclusion-grounds program conclusions '())
                                            :because))))
        (blackboard-protocol:write-section
         (%space-board space) *choice-key*
         ;; the last two make each choice an event of its own
         (list :chosen id
               :expert (and expert (expert-entry-name expert))
               :section (%ksar-trigger ksar)
               :over over :by by :tied tied
               :activation (blackboard-protocol:ksar-id ksar)
               :time (get-universal-time)))))))

(defun %choose-candidate (space candidates)
  "The one of CANDIDATES that runs next, by the rules; it is recorded. When they
prefer none it is an impasse too."
  (multiple-value-bind (program references)
      (%control-program space (loop for (id . ksar) in candidates
                                    append (%candidate-facts space id ksar)))
    (let* ((beaten (mapcar #'second
                           (logic-protocol:program-facts program :relation :beaten)))
           (free (remove-if (lambda (candidate)
                              (member (car candidate) beaten :test #'string=))
                            candidates))
           (equals (or free candidates))    ; rating rules may go in a circle
           (chosen (first equals))
           (wins (and free
                      (remove (car chosen)
                              (logic-protocol:program-facts program :relation :beats)
                              :key #'second :test-not #'string=))))
      (flet ((values-of (argument)
               (remove-duplicates (mapcar argument wins) :test #'string= :from-end t)))
        (%record-choice space (car chosen) (cdr chosen) program wins references
                        :over (values-of #'third) :by (values-of #'fourth)
                        :tied (mapcar #'car (rest equals))))
      (when (rest equals)
        (%note-tie space program references))
      (cdr chosen))))

(defun %handed-to-p (space name)
  "Does a handoff on the board of SPACE name the expert NAME?"
  (member name (%board-facts (%space-board space)
                             (list (find-section space *handoff-key*)))
          :key #'second :test #'equal))

(defun %choose-activation (space ksars)
  "Which of KSARS runs next on the board of SPACE."
  (flet ((find-for (test)
           (find-if (lambda (ksar)
                      (let ((expert (%watcher-expert space ksar)))
                        (and expert (funcall test expert))))
                    ksars)))
    (or
     ;; it ends at once (%REQUIRE-HANDOFF) and is nothing to choose
     (find-for (lambda (expert)
                 (and (expert-entry-on-handoff expert)
                      (not (%handed-to-p space (expert-entry-name expert))))))
     ;; its answer may be what the others wait for
     (find-for #'expert-entry-on-impasse)
     ;; looking for impasses comes last
     (let ((candidates (%candidates space (remove-if #'%review-p ksars))))
       (cond ((rest candidates) (%choose-candidate space candidates))
             (candidates (cdr (first candidates)))
             (t (first ksars)))))))

(defun %install-control (space)
  "Have the control board of SPACE, when it has one, choose what runs next."
  (when (%control-board space)
    (setf (blackboard-protocol:blackboard-ksar-chooser (%space-board space))
          (lambda (board ksars)
            (declare (ignore board))
            (%choose-activation space ksars)))))

;;; Whose watcher it is, and experts that wait for a handoff

(defun %record-handoff (space ksar)
  "Write down that KSAR runs on a handoff, unless a choice says why it runs."
  (unless (eq ksar (%space-chosen space))
    (let ((id (car (first (%candidates space (list ksar))))))
      (multiple-value-bind (program references)
          (%control-program space (%candidate-facts space id ksar))
        (%record-choice space id ksar program (list (list :handed-off id)) references
                        :by '("handoff"))))))

(defun %require-handoff (space expert watcher)
  "Have WATCHER of EXPERT wait for a handoff too, and run only when it names EXPERT."
  (let ((board (%space-board space))
        (name (expert-entry-name expert))
        (id (blackboard-protocol:watcher-id watcher))
        (handler (blackboard-protocol:watcher-handler watcher)))
    (blackboard-protocol:unwatch board id)
    (blackboard-protocol:watch
     board :id id
           :requires (append (blackboard-protocol:watcher-requires watcher)
                             (list *handoff-key*))
           :priority (blackboard-protocol:watcher-priority watcher)
           :one-shot (blackboard-protocol:watcher-one-shot-p watcher)
           :handler (lambda (board ksar)
                      (when (%handed-to-p space name)
                        (%record-handoff space ksar)
                        (funcall handler board ksar))))))

(defun %start-expert (space expert)
  "START-EXPERT, and note which watchers it put on the board."
  (let* ((board (%space-board space))
         (before (blackboard-protocol:list-watchers board)))
    (start-expert space expert (expert-entry-kind expert))
    (dolist (watcher (remove-if (lambda (watcher) (member watcher before))
                                (blackboard-protocol:list-watchers board)))
      (push (cons (blackboard-protocol:watcher-id watcher) (expert-entry-name expert))
            (%space-watcher-owners space))
      (when (expert-entry-on-handoff expert)
        (%require-handoff space expert watcher))
      (when (expert-entry-on-impasse expert)
        (%require-impasse space expert watcher)))))

;;; Why

(defun %recorded-choices (space)
  "The choices in the journal of SPACE, newest first, as (EVENT VALUE METADATA)."
  ;; under the lock: CLOSE-SPACE must not take the journal file away during the reading
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (let* ((board (%require-open space))
           (journal (blackboard-journal:board-journal board))
           (choices '()))
      (when journal
        (dolist (event (task-protocol:journal-events
                        journal (blackboard-journal:board-journal-task board))
                       choices)
          (let* ((plist (task-protocol:event-plist event))
                 (result (getf plist :result)))
            (when (and (equal "write-section" (getf plist :name))
                       (eq *choice-key* (getf result :key))
                       (null (getf result :workspace)))
              (push (list (task-protocol:event-seq event)
                          (getf result :value) (getf result :metadata))
                    choices))))))))

(defun why-ran (space &optional activation)
  "Why an expert of SPACE ran when it did: the choice of the control board, a plist,
or NIL when there was none. ACTIVATION is the name of an expert, for the last time
it was chosen, or the number of the journal event of a choice; without it, the
last choice.

  :CHOSEN   the activation: the expert and the section that woke it
  :EXPERT, :SECTION  these two
  :OVER     the ones it was preferred to
  :BY       the criteria that decided
  :TIED     the ones no rule told from it: it waited longer
  :EVENT    the number of the journal event of the choice
  :FROM     the entries of the control board, as in ENTRY-JUSTIFICATION
  :BECAUSE  for each one of :OVER the rules and the facts

Like ENTRY-JUSTIFICATION it asks no gate: a wire that serves it does."
  (check-type activation (or null integer string))
  (let ((choice (find-if (lambda (choice)
                           (etypecase activation
                             (null t)
                             (integer (= activation (first choice)))
                             (string (equal activation
                                            (getf (second choice) :expert)))))
                         (%recorded-choices space))))
    (when choice
      (destructuring-bind (event value metadata) choice
        (append (loop for key in '(:chosen :expert :section :over :by :tied)
                      collect key
                      collect (getf value key))
                (list :event event
                      :from (%shown-references space (getf metadata :from))
                      :because (getf metadata :because)))))))
