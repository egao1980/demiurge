(in-package #:demiurge/space)

;;; Impasses (docs/SPACE-S5E.md): what the experts cannot settle is written down,
;;; worked in a workspace, and merged through the gate and the checkers.

(defparameter *impasse-key* :space/impasse
  "The instance's list of the open impasses. Declaring it turns them on.")
(defparameter *goal-key* :space/control/goal)

(defun %impasse-section-p (name)
  "Is NAME the list of the open impasses or the record of one?"
  (let ((list (%lower *impasse-key*)))
    (and (<= (length list) (length name))
         (string= list name :end2 (length list))
         (or (= (length list) (length name))
             (char= #\/ (char name (length list)))))))

;;; The rules

(defparameter *tie-rules*
  (mapcar
   #'%parse-rule
   '((rule free (:free ?a) :- (:pending ?a) (not (:beaten ?a)))
     (rule some-free (:some-free :yes) :- (:free ?a))
     (rule tie (:tie ?a) :- (:free ?a) (:free ?b) (/= ?a ?b))
     (rule circle (:tie ?a) :- (:pending ?a) (not (:some-free :yes)))
     ;; part of a tie that is known, by the same control board
     (rule changed (:changed ?id)
      :- (:seen ?id ?name ?then) (:now ?name ?event) (/= ?then ?event))
     (rule outside (:outside ?id) :- (:known-tie ?id) (:tie ?a) (not (:among ?id ?a)))
     (rule covered (:covered ?id)
      :- (:known-tie ?id) (not (:outside ?id)) (not (:changed ?id)))))
  "When a choice is a tie, and whether it is a new one.")

(defparameter *impasse-rules*
  (mapcar
   #'%parse-rule
   '((rule unmet (:unmet ?goal) :- (:goal ?goal) (not (:there ?goal)))
     (rule tried (:tried ?goal ?expert) :- (:unmet ?goal) (:keeps ?expert ?goal))
     (rule lacks (:lacks ?goal ?expert ?name)
      :- (:tried ?goal ?expert) (:needs ?expert ?name) (not (:there ?name)))
     (rule any-refused (:any-refused ?section) :- (:refused ?section ?author))
     ;; (:impasse KIND SECTION MEMBER)
     (rule goal (:impasse :goal ?goal :nobody)
      :- (:unmet ?goal) (not (:any-refused ?goal)))
     (rule refused (:impasse :refused ?section ?author) :- (:refused ?section ?author))
     ;; those that are known
     (rule changed (:changed ?id)
      :- (:seen ?id ?name ?then) (:now ?name ?event) (/= ?then ?event))
     (rule still (:still ?id) :- (:known ?id ?kind ?section ?author)
                                 (:impasse ?kind ?section ?author))
     (rule still-tied (:still ?id) :- (:known-tie ?id) (not (:changed ?id)))
     (rule over (:over ?id) :- (:live ?id) (not (:still ?id)))
     (rule covered (:covered ?kind ?section ?author) :- (:known ?id ?kind ?section ?author))
     (rule new (:new ?kind ?section ?author)
      :- (:impasse ?kind ?section ?author) (not (:covered ?kind ?section ?author)))))
  "Which impasses there are, and which of the known ones are over.")

;;; The records

(defun %record-name (record)
  (format nil "~a/~d" (%lower *impasse-key*) (getf record :id)))

(defun %revised (record &rest changes)
  (let ((new (copy-list record)))
    (loop for (key value) on changes by #'cddr
          do (setf (getf new key) value))
    new))

(defun %impasse-records (space)
  "The records on the board of SPACE, oldest first."
  (let ((board (%require-open space)))
    (sort (loop for key in (blackboard-protocol:list-sections board)
                when (and (not (eq *impasse-key* key)) (%impasse-section-p (%lower key)))
                  collect (blackboard-protocol:read-section board key))
          #'< :key (lambda (record) (getf record :id)))))

(defun %records-in (space &rest states)
  (remove-if-not (lambda (record) (member (getf record :state) states))
                 (%impasse-records space)))

(defun %list-open-impasses (space)
  "Bring the section space/impasse up to date."
  (let ((board (%space-board space))
        (names (mapcar #'%record-name (%records-in space :open))))
    (%as-instance (space)
      (cond (names (blackboard-protocol:write-section board *impasse-key* names))
            ((blackboard-protocol:section-bound-p board *impasse-key*)
             (blackboard-protocol:remove-section board *impasse-key*))))))

(defun %write-record (space record &optional grounds)
  "Write RECORD; without GROUNDS it rests on what it did before."
  (let* ((name (%record-name record))
         (*grounds* (cons name (or grounds
                                   (let ((metadata (%entry-metadata space name)))
                                     (list :from (getf metadata :from)
                                           :because (getf metadata :because)))))))
    (%as-instance (space)
      (blackboard-protocol:write-section (%space-board space) (%section-keyword name)
                                         record))
    (%list-open-impasses space)
    record))

(defun %workspace-name (record)
  (format nil "impasse/~d/~d" (getf record :id) (getf record :attempt)))

(defun %attempt-workspace (space record)
  "The workspace of the attempt under way, a new one when there is none."
  (let ((board (%space-board space))
        (name (%workspace-name record)))
    (or (blackboard-protocol:get-workspace board name)
        (blackboard-protocol:fork-workspace board name))))

(defun %discard-attempt (space record)
  (let ((workspace (blackboard-protocol:get-workspace (%space-board space)
                                                      (%workspace-name record))))
    (when workspace
      (blackboard-protocol:discard-workspace workspace))))

(defun %one-line (control &rest arguments)
  (let ((*print-pretty* nil))
    (apply #'format nil control arguments)))

(defun %open-impasse (space kind about member text tried grounds &key board)
  "BOARD: the entries of the control board that a tie depends on, as (NAME EVENT)."
  (let ((record (list :id (1+ (reduce #'max (%impasse-records space)
                                      :key (lambda (record) (getf record :id))
                                      :initial-value 0))
                      :kind kind :about about :member member :text text :tried tried
                      :state :open :attempt 1 :board board
                      :asked '() :failed '() :by nil :changes '())))
    (%attempt-workspace space record)
    (%write-record space record grounds)))

(defun %fail-attempt (space record by reason changes from)
  "The attempt under way at RECORD, or the answer that was merged, settled nothing.
FROM: references to what it failed on. The next attempt starts afresh."
  (%discard-attempt space record)
  (let ((next (%revised record
                        :state :open :attempt (1+ (getf record :attempt))
                        :by nil :changes '()
                        :failed (append (getf record :failed)
                                        (list (list :changes changes :by by
                                                    :reason reason :from from))))))
    (%attempt-workspace space next)
    (%write-record space next)))

(defun %rests-on-entries (space record)
  (getf (%entry-metadata space (%record-name record)) :from))

(defun space-impasses (space &key state)
  "The impasses of SPACE, oldest first, a list of plists; those in STATE when given.

  :ENTRY      the name of the section that records it; ENTRY-JUSTIFICATION of it has
              the rules and the facts
  :ID         its number
  :KIND       :TIE, :GOAL or :REFUSED
  :ABOUT      the activations that are equal, or the section
  :MEMBER     who proposed what was refused, or NIL
  :TEXT       what was wanted and why nothing applies
  :TRIED      the experts that keep the goal, or the verdicts of the checkers
  :STATE      :OPEN, :ANSWERED, :RESOLVED or :DISSOLVED
  :WORKSPACE  the name of the workspace of the attempt under way, or NIL
  :ASKED      the experts that were asked
  :FAILED     the attempts that failed: :CHANGES, :BY, :REASON, :FROM
  :BY, :RESULT  who answered it, and the names of the sections that were merged

Like ENTRY-JUSTIFICATION it asks no gate."
  (check-type state (member nil :open :answered :resolved :dissolved))
  (loop for record in (if state (%records-in space state) (%impasse-records space))
        collect (append
                 (list :entry (%record-name record))
                 (loop for key in '(:id :kind :about :member :text :tried :state)
                       collect key
                       collect (getf record key))
                 (list :workspace (and (eq :open (getf record :state))
                                       (%workspace-name record))
                       :asked (getf record :asked)
                       :failed (loop for failed in (getf record :failed)
                                     collect (%revised failed :from
                                                       (%shown-references
                                                        space (getf failed :from))))
                       :by (getf record :by)
                       :result (mapcar #'second (getf record :changes))))))

;;; A tie

(defun %control-versions (space)
  "The control sections a choice reads, as (NAME EVENT), with 0 for one never written."
  (loop for section in (%control-board space)
        for name = (%lower (section-key section))
        collect (list name (or (%current-event space name) 0))))

(defun %version-facts (space records)
  "What the ties RECORDS saw of the control board, and what is there."
  (append (loop for (name event) in (%control-versions space)
                collect (list :now name event))
          (loop for record in records
                for id = (getf record :id)
                when (eq :tie (getf record :kind))
                  collect (list :known-tie id)
                  and append (loop for (name event) in (getf record :board)
                                   collect (list :seen id name event)))))

(defun %note-tie (space program references)
  "The choice PROGRAM made prefers none of several: an impasse, unless it is one that
is known."
  (when (find-section space *impasse-key*)
    (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
      (let* ((ties (remove :tie (%records-in space :open :answered)
                           :key (lambda (record) (getf record :kind)) :test-not #'eq))
             (ties-program
               (logic-protocol:make-program
                :rules *tie-rules*
                :facts (append (logic-protocol:program-facts program :relation :pending)
                               (logic-protocol:program-facts program :relation :beaten)
                               (%version-facts space ties)
                               (loop for record in ties
                                     append (loop for activation in (getf record :about)
                                                  collect (list :among (getf record :id)
                                                                activation))))))
             (tied (logic-protocol:program-facts ties-program :relation :tie))
             (about (mapcar #'second tied)))
        (unless (logic-protocol:program-facts ties-program :relation :covered)
          (%open-impasse
           space :tie about nil
           (%one-line "No rule of the control board prefers one of ~{~s~^, ~}." about)
           '()
           (list :from references
                 :because (getf (%conclusion-grounds ties-program tied '()) :because))
           :board (%control-versions space)))))))

;;; A goal nothing gives, and a refusal nobody revises

(defun %refused-proposals (space)
  (remove :refused (space-proposals space)
          :key (lambda (proposal) (getf proposal :state)) :test-not #'eq))

(defun %impasse-program (space records proposals)
  "What is an impasse now, and which of RECORDS, the live ones, are over. Second
value: a reference to the goals."
  (let* ((board (%space-board space))
         (goal (find-section space *goal-key*)))
    (multiple-value-bind (goals references) (%board-facts board (and goal (list goal)))
      (values
       (logic-protocol:make-program
        :rules *impasse-rules*
        :facts (append
                goals
                (loop for key in (blackboard-protocol:list-sections board)
                      collect (list :there (%lower key)))
                (loop for expert in (%space-started space)
                      for name = (expert-entry-name expert)
                      append (loop for key in (%derived-keys expert)
                                   collect (list :keeps name (%lower key)))
                      ;; a rule can do without what it watches
                      when (eq :function (expert-entry-kind expert))
                        append (loop for key in (expert-entry-watch expert)
                                     collect (list :needs name (%lower key))))
                (loop for proposal in proposals
                      collect (list :refused (getf proposal :entry) (getf proposal :author)))
                (%version-facts space records)
                (loop for record in records
                      for id = (getf record :id)
                      collect (list :live id)
                      unless (eq :tie (getf record :kind))
                        collect (list :known id (getf record :kind)
                                      (first (getf record :about))
                                      (or (getf record :member) :nobody)))))
       references))))

(defun %open-goal-impasse (space program fact references)
  (let* ((goal (third fact))
         (tried (loop for (nil about expert)
                        in (logic-protocol:program-facts program :relation :tried)
                      when (string= goal about)
                        collect (list :expert expert
                                      :missing
                                      (loop for (nil its-goal its-expert name)
                                              in (logic-protocol:program-facts
                                                  program :relation :lacks)
                                            when (and (string= goal its-goal)
                                                      (string= expert its-expert))
                                              collect name)))))
    (%open-impasse
     space :goal (list goal) nil
     (%one-line "Nothing gives ~s. ~:[No expert keeps it.~;~:*~{~a~^ ~}~]" goal
                (loop for (nil expert nil missing) in tried
                      collect (%one-line "The expert ~s keeps it and ~:[ran without a result~;~:*lacks ~{~s~^, ~}~]."
                                         expert missing)))
     tried
     (%conclusion-grounds program (list fact) references))))

(defun %open-refusal-impasse (space program fact proposals)
  (destructuring-bind (entry author) (cddr fact)
    (let* ((proposal (find-if (lambda (proposal)
                                (and (string= entry (getf proposal :entry))
                                     (string= author (getf proposal :author))))
                              proposals))
           (checks (getf proposal :checks))
           (refusal (first (last checks))))
      (%open-impasse
       space :refused (list entry) author
       (%one-line "The checker ~s refused what ~s proposed for ~s: ~s. Nobody revised it."
                  (getf refusal :checker) author entry (getf refusal :counterexample))
       (loop for check in checks
             collect (let ((plain (copy-list check)))
                       (remf plain :from)
                       plain))
       (list :from (loop for from in (getf refusal :from)
                         collect (list (getf from :entry) (getf from :event)))
             :because (getf (%conclusion-grounds program (list fact) '()) :because))))))

(defun %review-impasses (space)
  "Nothing else waits on the board of SPACE: see which impasses are over and which
are new."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (let ((records (%records-in space :open :answered))
          (proposals (%refused-proposals space)))
      (multiple-value-bind (program references) (%impasse-program space records proposals)
        (let ((over (mapcar #'second
                            (logic-protocol:program-facts program :relation :over))))
          (dolist (record records)
            (let ((over-p (member (getf record :id) over))
                  (answered-p (eq :answered (getf record :state))))
              (cond (over-p
                     (%discard-attempt space record)
                     (%write-record space (%revised record :state (if answered-p
                                                                      :resolved
                                                                      :dissolved))))
                    (answered-p
                     (%fail-attempt space record (getf record :by)
                                    "It was merged, and the impasse is still there."
                                    (getf record :changes)
                                    (%rests-on-entries space record)))))))
        (loop for (nil . subject) in (logic-protocol:program-facts program :relation :new)
              for fact = (cons :impasse subject)
              do (ecase (first subject)
                   (:goal (%open-goal-impasse space program fact references))
                   (:refused (%open-refusal-impasse space program fact proposals))))))))

;;; When it is looked for

(defun %review-p (ksar)
  "Is KSAR the instance looking for impasses?"
  (eq *impasse-key* (blackboard-protocol:ksar-watcher-id ksar)))

(defun %look-for-impasses (space)
  "Have SPACE look for impasses when nothing else waits, if it has any."
  (let ((waker (%space-impasse-waker space)))
    (when waker
      (funcall waker))))

(defun %install-impasses (space)
  "Look for impasses after each change of the board and each refusal, once nothing
else waits."
  (setf (%space-impasse-waker space) nil)
  (when (find-section space *impasse-key*)
    (let ((board (%space-board space))
          (waiting nil))
      (flet ((wake ()
               (unless waiting
                 (setf waiting t)
                 (blackboard-protocol:enqueue-ksar
                  board
                  (blackboard-protocol:make-ksar
                   :watcher-id *impasse-key*
                   :blackboard board
                   :priority most-negative-fixnum
                   :handler (lambda (board ksar)
                              (declare (ignore board ksar))
                              ;; first: what is written from here on is looked at again
                              (setf waiting nil)
                              (%review-impasses space))))))
             (own-p (change)
               (let ((name (%change-name change)))
                 (or (string= (%lower *choice-key*) name)
                     (%impasse-section-p name)
                     (%draft-section-p name)))))
        (setf (%space-impasse-waker space) #'wake)
        ;; it runs before the change is there, with the board's lock held: the review
        ;; reads the board after it
        (blackboard-protocol:add-section-write-interceptor
         board 'space-impasses
         (lambda (written changes)
           (when (if (eq written board)
                     (notevery #'own-p changes)
                     (find *proposal-key* changes
                           :key #'blackboard-protocol:section-change-key))
             (wake))))
        (wake)))))

;;; Working on one

(defun %open-record (space id)
  "The record of the open impasse ID."
  (let ((record (find id (%impasse-records space)
                      :key (lambda (record) (getf record :id)))))
    (cond ((null record)
           (error 'impasse-not-open :space space :id id :reason "there is none"))
          ((not (eq :open (getf record :state)))
           (error 'impasse-not-open :space space :id id
                                    :reason (format nil "it is ~(~a~)" (getf record :state))))
          (t record))))

(defun %require-work (space member id)
  (require-space-permission space member "work" (%record-name (list :id id))))

(defun impasse-board (space id)
  "The board of the workspace in which the open impasse ID of SPACE is worked: the
board of SPACE under what is written here. A member writes in it with
WITH-SPACE-MEMBER and the gate decides on each write; no checker runs.
RESOLVE-IMPASSE merges it, FAIL-IMPASSE gives it up."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (blackboard-protocol:workspace-blackboard
     (%attempt-workspace space (%open-record space id)))))

(defun %attempt-changes (space record &optional ignored)
  "What was written in the workspace of RECORD, as (:WRITE NAME VALUE) and (:REMOVE
NAME), by name; the sections named in IGNORED left out."
  (sort (loop for (kind key . value) in (blackboard-protocol:workspace-changes
                                         (%attempt-workspace space record))
              for name = (%lower key)
              unless (member name ignored :test #'string=)
                collect (list* kind name value))
        #'string< :key #'second))

(defun fail-impasse (space member id reason)
  "Give up the attempt under way at the open impasse ID of SPACE, as MEMBER, for
REASON, a text. The impasse stays open and has a fresh workspace. A result with the
same changes is refused from now on, as long as the entries the impasse rests on are
the same. MEMBER needs the action work on space/impasse/ID."
  (check-type reason string)
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (%require-open space)
    (%require-work space member id)
    (let ((record (%open-record space id)))
      (%fail-attempt space record (%member-name member) reason
                     (%attempt-changes space record)
                     (%rests-on-entries space record))
      nil)))

(defun %refuse-repeated (space record changes)
  (let ((failed (find-if (lambda (failed)
                           (and (equal changes (getf failed :changes))
                                (loop for (name event) in (getf failed :from)
                                      always (eql event (%current-event space name)))))
                         (getf record :failed))))
    (when failed
      (error 'impasse-attempt-repeated
             :space space :id (getf record :id)
             :reason (format nil "this was tried and failed: ~a" (getf failed :reason))))))

;;; The result: as SPACE-WRITE and %CHECK-AND-COMMIT, for several sections at once

(defun %section-rule (section)
  "The merge rule of SECTION when it looks at what is there, or NIL."
  (and section
       (string/= "overwrite" (section-merge section))
       (find-merge-rule (section-merge section))))

(defun %result-checkers (space writers change)
  "The checkers that CHANGE, a change of a result, waits for. WRITERS is a function that says
who wrote it: it is checked when one of them may be a model."
  (let ((section (find-section space (second change))))
    (when (and (eq :write (first change))
               (some (lambda (writer) (%needs-check-p space writer section))
                     (funcall writers change)))
      (loop for name in (section-checkers section)
            collect (find name (space-checkers space)
                          :key #'checker-name :test #'string=)))))

(defun %merged-changes (space changes versions &optional (as-is-p (constantly nil)))
  "CHANGES with the merge rules applied to VERSIONS (%READ-VERSIONS), and the schemas
checked. A change that AS-IS-P, a function, says yes to keeps its value."
  (loop for change in changes
        collect (destructuring-bind (kind name &optional value) change
                  (let* ((section (find-section space name))
                         (rule (%section-rule section)))
                    (cond ((eq :remove kind) change)
                          (t
                           (when (and rule (not (funcall as-is-p change)))
                             (setf value (funcall rule
                                                  (second (assoc (section-key section) versions))
                                                  value)))
                           (when section
                             (%check-section-schema space section (section-key section) value))
                           (list :write name value)))))))

(defun %check-result (space writers changes versions &optional follows)
  "Run the checkers on CHANGES, which WRITERS wrote (%RESULT-CHECKERS); a checker sees the
other changes too, and FOLLOWS, changes of derived sections that will come of them.
Returns an alist from the name of a section to its verdicts. Second value: NIL, or (NAME
REFUSAL CAUSE) of the first refusal."
  (let ((seen (loop with all = (append changes follows)
                    for (key value event bound) in versions
                    for change = (find (%lower key) all :key #'second :test #'string=)
                    collect (if change
                                (list key (third change) event (eq :write (first change)))
                                (list key value event bound))))
        (verdicts '()))
    (dolist (change changes (nreverse verdicts))
      (let ((checkers (%result-checkers space writers change)))
        (when checkers
          (multiple-value-bind (checks refusal cause)
              (%run-checkers space (find-section space (second change)) checkers
                             (third change) seen)
            (when refusal
              (return (values verdicts (list (second change) refusal cause))))
            (push (cons (second change) checks) verdicts)))))))

(defun %signal-refused (space member merged refused)
  "SECTION-CHECK-FAILED for REFUSED, the refusal of a section of MERGED that MEMBER wrote."
  (destructuring-bind (name refusal cause) refused
    (error 'section-check-failed
           :space space :key (%section-keyword name)
           :value (third (find name merged :key #'second :test #'string=))
           :member member
           :checker (getf refusal :checker)
           :counterexample (getf refusal :counterexample)
           :cause cause)))

(defun %same-event-references (references merged)
  "REFERENCES for the metadata of MERGED, which is one event: see %OWN-METADATA."
  (loop for reference in references
        collect (if (find (first reference) merged :key #'second :test #'string=)
                    (list (first reference) :same)
                    reference)))

(defun %commit-changes (space board member merged versions grounds
                        &optional (more (constantly nil)))
  "The one step that brings the changes MERGED, which the gate let through and the checkers
accepted, to BOARD, the one of SPACE: one update, and one event of the journal with GROUNDS
in its metadata. MORE is called in it with the update, for what has to be written at the
same moment. Returns true when it is done, and NIL when a section of VERSIONS has changed:
then nothing is written. MEMBER is the author. The caller holds the lock of SPACE."
  (unless (eq board (%space-board space))
    (error 'space-not-open :space space))
  ;; a policy accepted while the checkers ran holds; an ask was answered
  (dolist (change merged)
    (when (eq :forbid (policy-protocol:decision-effect
                       (space-request space member :write (second change))))
      (require-space-permission space member :write (second change))))
  (let ((*grounds* (cons t grounds)))
    (%call-as space :decided member
              (lambda ()
                (blackboard-protocol:update-sections
                 board
                 (lambda (sections)
                   (when (%versions-hold-p board sections versions)
                     (loop for (kind name value) in merged
                           for key = (%section-keyword name)
                           do (if (eq :write kind)
                                  (blackboard-protocol:write-section sections key value)
                                  (blackboard-protocol:remove-section sections key)))
                     (funcall more sections)
                     t)))))))

(defun %commit-result (space board member record changes merged versions verdicts)
  "Merge MERGED, which the checkers accepted, as one update and note that RECORD is
answered, unless a section of VERSIONS changed since. Returns true when it is done."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (unless (eq board (%space-board space))
      (error 'space-not-open :space space))
    (let ((now (%open-record space (getf record :id)))
          (author (%member-name member)))
      (unless (eql (getf record :attempt) (getf now :attempt))
        (error 'impasse-not-open :space space :id (getf record :id)
                                 :reason "the attempt was given up"))
      (when (%commit-changes
             space board member merged versions
             (list* :impasse (%record-name record)
                    (and verdicts
                         (list :each
                               (loop for (name . checks) in verdicts
                                     collect (list :entry name
                                                   :checks
                                                   (loop for check in checks
                                                         collect (%revised
                                                                  check :from
                                                                  (%same-event-references
                                                                   (getf check :from) merged)))))))))
        (%discard-attempt space now)
        ;; what was refused has an answer now
        (when (and (eq :refused (getf now :kind))
                   (find (first (getf now :about)) merged :key #'second :test #'string=))
          (let ((proposal (blackboard-protocol:get-workspace
                           board (%proposal-name (getf now :member)
                                                 (first (getf now :about))))))
            (when proposal
              (blackboard-protocol:discard-workspace proposal))))
        (%write-record space (%revised now :state :answered :by author :changes changes))
        (%look-for-impasses space)
        t))))

;;; A section that changed on the board since the attempt first wrote it

(defun %attempt-base (space record changes)
  "What the sections of CHANGES had on the board of SPACE when the workspace of RECORD
first wrote them, as references (NAME EVENT). EVENT is NIL for one that was never there,
and for one nothing is noted of: that one counts as changed."
  (let ((written (blackboard-protocol:workspace-blackboard (%attempt-workspace space record))))
    (loop for (nil name) in changes
          collect (or (%noted-base written name) (list name nil)))))

(defun %behind-p (change version joins-p)
  "Would CHANGE undo a write or removal that came after it was begun? VERSION is what the
board has now (%READ-VERSIONS). JOINS-P: a merge rule puts it together with what is there.
A change to what is there already undoes nothing."
  (destructuring-bind (kind name &optional value) change
    (declare (ignore name))
    (destructuring-bind (key there event bound) version
      (declare (ignore key event))
      (if (eq :write kind)
          (not (or joins-p (and bound (%same-value-p there value))))
          bound))))

(defun %ask-behind (space change from version)
  "RESULT-BEHIND for CHANGE. Returns true when it is to be merged all the same."
  (destructuring-bind (key there event bound) version
    (declare (ignore there))
    (restart-case
        (error 'result-behind :space space :key key :seen (second from) :version event
                              :by (section-author space key) :removed-p (not bound))
      (use-result ()
        :report (lambda (stream)
                  (format stream "Merge what the attempt has for section ~s." (second change)))
        t)
      (use-space ()
        :report (lambda (stream)
                  (format stream "Keep section ~s as the board has it." (second change)))
        nil))))

(defun %result-versions (space board writers changes &optional more)
  "The versions (%READ-VERSIONS) of the sections of CHANGES, of what their checkers read, and
of the ones named in MORE."
  (%read-versions board
                  (remove-duplicates
                   (append (mapcar #'%section-keyword more)
                           (loop for change in changes
                                 collect (%section-keyword (second change))
                                 append (loop for checker in (%result-checkers space writers change)
                                              append (checker-watch checker)))))))

(defun %settle-behind (space board member changes base)
  "Have each of CHANGES that is behind its reference in BASE decided, with no lock held.
Returns the changes that are left, their base now, and the versions in which none of them
is behind."
  (loop
    (let ((versions (%result-versions space board (constantly (list member)) changes))
          (asked nil))
      (loop for change in changes
            for name = (second change)
            for from = (assoc name base :test #'string=)
            for version = (assoc (%section-keyword name) versions)
            for behind = (and (not (eql (third version) (second from)))
                              (%behind-p change version (%section-rule (find-section space name))))
            when behind
              do (setf asked t)
            when (or (not behind) (%ask-behind space change from version))
              collect change into kept
              and collect (if behind (list name (third version)) from) into next
            finally (setf changes kept
                          base next))
      (unless asked
        (return (values changes base versions))))))

(defun %resolve (space member id ignored)
  (let* ((board (%require-open space))
         (permission (%require-work space member id))
         (record (%open-record space id))
         (changes (%attempt-changes space record ignored))
         (base (%attempt-base space record changes)))
    (declare (ignore permission))
    (unless changes
      (error 'impasse-error :space space :id id
                            :reason "nothing was written in its workspace"))
    (%refuse-repeated space record changes)
    (loop for (kind name value) in changes
          do (require-space-permission space member :write name
                                                    :arguments (if (eq :write kind)
                                                                   (list :write value)
                                                                   (list :remove))))
    (loop repeat *check-rounds*
          do (multiple-value-bind (kept next-base versions)
                 (%settle-behind space board member changes base)
               (unless kept
                 (return '()))
               (unless (equal kept changes)
                 (%refuse-repeated space record kept))
               (setf changes kept
                     base next-base)
               (let ((merged (%merged-changes space changes versions)))
                 (multiple-value-bind (verdicts refused)
                     (%check-result space (constantly (list member)) merged versions)
                   (when refused
                     (%refuse-result space member record changes merged refused))
                   (when (%commit-result space board member record changes merged
                                         versions verdicts)
                     (return (mapcar #'second changes))))))
          finally (error 'section-check-stale
                         :space space :key (%section-keyword (second (first changes)))))))

(defun %refuse-result (space member record changes merged refused)
  "A checker refused a section of the result: the attempt failed."
  (destructuring-bind (name refusal cause) refused
    (declare (ignore cause))
    (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
      (%fail-attempt space (%open-record space (getf record :id)) (%member-name member)
                     (%one-line "The checker ~s refused ~s: ~s."
                                (getf refusal :checker) name (getf refusal :counterexample))
                     changes
                     ;; what it read of the result itself is in CHANGES
                     (remove-if (lambda (from)
                                  (find (first from) changes :key #'second :test #'string=))
                                (getf refusal :from))))
    (%signal-refused space (%member-name member) merged refused)))

(defun resolve-impasse (space member id)
  "Merge what was worked out in the workspace of the open impasse ID of SPACE, as
MEMBER, and return the names of the sections. It is one update: for each section the
gate, its merge rule and its schema, and its checkers when MEMBER may be a model. A
checker sees the whole result. MEMBER is the author of what is merged, and needs the
action work on space/impasse/ID.

A section that changed on the board since the attempt first wrote it, and that no merge
rule joins, is RESULT-BEHIND, one at a time and before anything is merged. Its restarts
are USE-RESULT, which merges what the attempt has, and USE-SPACE, which leaves the
section as the board has it. When nothing is left to merge, NIL is returned and the
impasse stays open.

A refusal by a checker is SECTION-CHECK-FAILED, and the attempt has failed. An attempt
like one that failed before signals IMPASSE-ATTEMPT-REPEATED, one with no changes
IMPASSE-ERROR. The next RUN-SPACE says whether the impasse is over."
  (%resolve space member id '()))

;;; Experts that are asked at an impasse

(defun %ask-expert (space name record prompts handler ksar)
  "Have the expert NAME, whose activation runs HANDLER, work on the impasse RECORD."
  (let* ((id (getf record :id))
         (board (progn (%require-work space name id)
                  (impasse-board space id))))
    (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
      (let ((now (%open-record space id)))
        (%write-record space (%revised now :asked (append (getf now :asked) (list name))))))
    (%as-instance (space)
      (dolist (key prompts)
        (blackboard-protocol:write-section board key (getf record :text))))
    (handler-case
        (progn
          (funcall handler board ksar)
          (%resolve space name id (mapcar #'%lower prompts)))
      (section-check-failed (refusal)   ; the attempt has failed already
        (error refusal))
      (error (condition)
        (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
          (let ((now (find record (%records-in space :open)
                           :test (lambda (one other)
                                   (and (eql (getf one :id) (getf other :id))
                                        (eql (getf one :attempt) (getf other :attempt)))))))
            (when now
              (%fail-attempt space now name (princ-to-string condition)
                             (%attempt-changes space now (mapcar #'%lower prompts))
                             (if (typep condition 'result-behind)
                                 ;; what it began with is gone: the same changes on
                                 ;; the board of now are another attempt
                                 (list (list (%lower (section-stale-key condition))
                                             (section-stale-seen condition)))
                                 (%rests-on-entries space now))))))
        (error condition)))))

(defun %require-impasse (space expert watcher)
  "Have WATCHER of EXPERT run at an impasse only, on the board of that. What it waited
for gets the text of the impasse there."
  (let ((board (%space-board space))
        (name (expert-entry-name expert))
        (id (blackboard-protocol:watcher-id watcher))
        (prompts (remove *impasse-key* (blackboard-protocol:watcher-requires watcher)))
        (handler (blackboard-protocol:watcher-handler watcher)))
    (blackboard-protocol:unwatch board id)
    (blackboard-protocol:watch
     board :id id
           :requires (list *impasse-key*)
           :priority (blackboard-protocol:watcher-priority watcher)
           :handler (lambda (board ksar)
                      (declare (ignore board))
                      (let ((failure nil))
                        (dolist (record (%records-in space :open))
                          (unless (member name (getf record :asked) :test #'string=)
                            (handler-case
                                (%ask-expert space name record prompts handler ksar)
                              (error (condition) (setf failure condition)))))
                        ;; the board keeps it with the errors of its experts
                        (when failure
                          (error failure)))))))
