(in-package #:demiurge/space)

;;; The turns of the models in a space: what each was asked and what it used. They are in the
;;; journal of the space, or of the draft they were made in, and on no board.

(defun %turns-task (space)
  (format nil "~a/harness-turns" (space-name space)))

(defun note-turn (space key details)
  "Keep DETAILS, a plist, in the journal of SPACE as a turn that is over, a failed one too.
KEY, a string, is another for each turn. An anonymous space keeps none."
  (unless (space-anonymous-p space)
    (task-protocol:append-event
     (blackboard-journal:board-journal (%require-open space))
     (task-protocol:make-effect-receipt
      :name "harness-turn" :task-id (%turns-task space) :idempotency-key key
      :payload details))))

(defun space-turns (space)
  "What NOTE-TURN kept in SPACE, oldest first. It asks no gate."
  (unless (space-anonymous-p space)
    (loop for event in (task-protocol:journal-events
                        (blackboard-journal:board-journal (%require-open space))
                        (%turns-task space))
          when (task-protocol:effect-receipt-p event)
            collect (task-protocol:effect-receipt-payload event))))

(defun %cost (space)
  "What the turns in SPACE used: how many there were, the tokens of their :INPUT and :OUTPUT,
and of how many turns that is :UNKNOWN. As second value the sections those turns were given and
answered in, each (NAME); :UNKNOWN when one of them does not say."
  (let* ((turns (space-turns space))
         (usages (mapcar (lambda (turn) (getf turn :usage)) turns)))
    (flet ((sum (field)
             (reduce #'+ usages :key (lambda (usage) (or (getf usage field) 0)))))
      (values (list :turns (length usages) :input (sum :input) :output (sum :output)
                    :unknown (count nil usages))
              (if (every (lambda (turn) (getf turn :sections)) turns)
                  (remove-duplicates (loop for turn in turns append (getf turn :sections))
                                     :test #'equal)
                  :unknown)))))

(defun %shown-cost (space member cost sections)
  "The COST and the SECTIONS of %COST, of a draft of SPACE, for MEMBER. The number of tokens says
how much there was to read and to write: who may not read all of SECTIONS gets the number of
the turns and :HIDDEN."
  (flet ((readable-p (entry)
           ;; the journal redacts: (:secret-ref <name>) is no name
           (and (stringp (first entry)) (section-readable-p space member (first entry)))))
    (if (and (listp sections) (every #'readable-p sections))
        cost
        (list :turns (getf cost :turns) :hidden t))))

;;; What an answer answers

(defun %inputs-value-hash (inputs)
  "A hash of INPUTS, lists of a section's name, what it holds, and more that does not count."
  (%value-hash (loop for (name value) in inputs collect (list name value))))

(defun %inputs-hash (board keys)
  (%inputs-value-hash (blackboard-protocol:update-sections
                       board
                       (lambda (sections)
                         (loop for key in (sort (mapcar #'%lower keys) #'string<)
                               collect (list key (blackboard-protocol:read-section
                                                  sections (%section-keyword key))))))))

(defun answer-grounds (space keys)
  "What to say with a value that a model is about to work out from the sections KEYS of
SPACE, as they are now: the GROUNDS of WRITE-CHECKED-SECTION. ANSWERED-P goes by it. In a
draft the value also rests on them, so that the draft is behind when one moves."
  (unless (space-anonymous-p space)
    (list* :answers (%inputs-hash (%require-open space) keys)
           (and (draft-parent space)
                (list :from (loop for key in keys
                                  for event = (%current-event space (%lower key))
                                  when event
                                    collect (list (%lower key) event)))))))

(defun answered-p (space expert keys result)
  "Does the section RESULT hold the answer to the sections KEYS as they are, so that the model
of the expert called EXPERT, which answers there, need not be asked? It does

  - when the answer came here by accepting a draft, or this draft was given it: somebody has
    paid for it. When nobody said what it answers, all of KEYS must have been accepted
    together with it;
  - when none of KEYS was written since: two writes of a question are one question.

A handoff to EXPERT that came later asks again."
  (unless (space-anonymous-p space)
    (let ((board (%require-open space))
          (name (%lower result)))
      (multiple-value-bind (metadata event) (%entry-metadata space name)
        (let ((answers (getf metadata :answers))
              (accepted-p (getf metadata :draft))
              (events (loop for key in keys
                            collect (or (%current-event space (%lower key)) 0))))
          (and event
               (blackboard-protocol:section-bound-p board (%section-keyword name))
               (not (let ((entry (%find-expert space expert)))
                      (and entry (expert-entry-on-handoff entry)
                           (< event (or (%current-event space (%lower *handoff-key*)) 0)))))
               (if answers
                   (and (or accepted-p
                            (and (draft-parent space) (null (getf metadata :author)))
                            (every (lambda (input) (< input event)) events))
                        (string= answers (%inputs-hash board keys)))
                   (and accepted-p
                        (every (lambda (input) (= input event)) events)))))))))
