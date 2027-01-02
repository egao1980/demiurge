(in-package #:demiurge/space)

;;; Learning through review (docs/SPACE-S11.md): corrections and resolved impasses
;;; are cases; a rule or a skill made from them, a lesson, is tried on the cases and
;;; then accepted through the gate. demiurge/improve runs the trials.

(defparameter *lesson-key* :space/lesson
  "The instance's list of the lessons that wait. Declaring it turns lessons on.")

(defparameter *corrections-key* :rejections
  "The section the corrections go to, a list of plists, newest last.")

(defun %lesson-error (space id control &rest arguments)
  (error 'lesson-error :space space :id id
                       :reason (apply #'%one-line control arguments)))

(defun %find-expert (space name)
  (find (%lower name) (space-experts space)
        :key (lambda (expert) (%lower (expert-entry-name expert))) :test #'string=))

(defun %learning-expert (space name)
  (or (%find-expert space name)
      (%lesson-error space nil "the space has no expert ~s" name)))

;;; Cases: corrections

(defgeneric expert-case-sections (space expert kind)
  (:documentation "The keys of the sections that EXPERT, an entry of KIND in SPACE,
works from, and as second value those of the sections it answers in. Supply a method
for a kind whose manifest entry does not say so.")
  (:method (space expert kind)
    (declare (ignore space kind))
    (values (expert-entry-watch expert) (%derived-keys expert))))

(defun %case-inputs (space member name why)
  "What the expert that made the entry NAME, or keeps it, worked from: a list of
(NAME VALUE) for the sections that are there. Second value: false when that is not
known, since an input changed after the entry was made or MEMBER may not read one. WHY
is the justification of the entry, or NIL."
  (let* ((by (section-derived-by space name))
         (expert (%find-expert space (or by (getf why :author) "")))
         (inputs (and expert
                      (mapcar #'%lower (expert-case-sections space expert
                                                             (expert-entry-kind expert))))))
    (if (and expert
             (every (lambda (input) (section-readable-p space member input)) inputs)
             (if by
                 (every (lambda (from) (getf from :current)) (getf why :from))
                 (every (lambda (input)
                          (let ((event (%current-event space input)))
                            (and event (getf why :event) (< event (getf why :event)))))
                        inputs)))
        (values (loop with board = (%space-board space)
                      for input in inputs
                      for key = (%section-keyword input)
                      when (blackboard-protocol:section-bound-p board key)
                        collect (list input (blackboard-protocol:read-section board key)))
                t)
        (values '() nil))))

(defun %corrections (space)
  "What the section of the corrections holds that is a case."
  (let ((value (blackboard-protocol:read-section (%require-open space) *corrections-key*)))
    (when (listp value)
      (remove-if-not (lambda (entry) (and (%record-p entry) (listp entry)
                                          (integerp (getf entry :id))))
                     value))))

(defun %next-correction (space)
  "The number of the next correction."
  (1+ (reduce #'max (%corrections space)
              :key (lambda (entry) (getf entry :id)) :initial-value 0)))

(defun %check-expectations (space expect)
  (unless (and (consp expect)
               (every (lambda (expectation)
                        (typep expectation
                               '(cons (member :is :not :has :lacks) (cons t null))))
                      expect))
    (%lesson-error space nil "~s is not a list of (:is value), (:not value), (:has entry) or (:lacks entry)"
                   expect)))

(defun correct-entry (space member key reason &key (expect '() expect-p))
  "The entry KEY of SPACE is wrong, says MEMBER, for REASON, a text. EXPECT says what
it should be, a list of (:IS value), (:NOT value), (:HAS entry) and (:LACKS entry);
without it the value is not what it should be. KEY may be a section that is not there,
and then EXPECT is needed.

An entry that somebody wrote leaves the board. One that an expert derives stays. The
case goes to the section rejections, in the same update, with what the entry was made
from; without that section an entry is only taken off, and LESSON-ERROR is signalled
when there is nothing to take off. Returns the name of the case, or NIL. All of it is
decided by the gate for MEMBER."
  (check-type reason string)
  (when expect-p
    (%check-expectations space expect))
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (let* ((board (%require-open space))
           (name (%lower key))
           (value (space-read space member name))
           (why (entry-justification space name))
           (by (section-derived-by space name))
           (keep (find-section space *corrections-key*))
           (id (%next-correction space))
           (case-name (%one-line "correction/~a" id)))
      (unless (or why expect)
        (%lesson-error space nil "there is no entry ~s; say with :expect what it should be" name))
      (unless (or keep (and why (not by)))
        (%lesson-error space nil "the space declares no section ~(~a~) to keep the case in"
                       *corrections-key*))
      (flet ((references (key)
               (loop for reference in (getf why key)
                     when (section-readable-p space member (getf reference :entry))
                       collect (list :entry (getf reference :entry)
                                     :event (getf reference :event)))))
        (multiple-value-bind (given known-p) (%case-inputs space member name why)
          (let ((entry (append
                        (list :entry name :event (getf why :event)
                              :value value
                              :author (getf why :author) :origin (getf why :origin)
                              :from (references :from) :support (references :support)
                              :reason reason :by (%member-name member)
                              :id id :case case-name
                              :expect (or expect (list (list :not value))))
                        (and known-p (list :given given))
                        (let ((impasse (find (list name) (%records-in space :open)
                                             :key (lambda (record) (getf record :about))
                                             :test #'equal)))
                          (and impasse (list :impasse (%record-name impasse)))))))
            (with-space-member (space member)
              (blackboard-protocol:update-sections
               board
               (lambda (sections)
                 (when keep
                   (blackboard-protocol:write-section
                    sections *corrections-key*
                    (append (blackboard-protocol:read-section sections *corrections-key*)
                            (list entry))))
                 (when (and why (not by))
                   (blackboard-protocol:remove-section sections (%section-keyword name)))))))))
      (and keep case-name))))

;;; Cases: all of them

(defun %impasse-cases (space)
  "A case for each section an impasse was resolved with. At a tie it is the control
board that changed, which no expert answers in."
  (loop for record in (%records-in space :resolved)
        unless (eq :tie (getf record :kind))
          append (loop for (kind name value) in (getf record :changes)
                       when (eq :write kind)
                         collect (list :case (%one-line "impasse/~a/~a" (getf record :id) name)
                                       :section name
                                       :text (getf record :text)
                                       :expect (list (list :is value))
                                       :by (getf record :by)
                                       :impasse (%record-name record)))))

(defun %draft-cases (space)
  "A case for each section of a draft that was turned down where it is known what an expert
had to work from (%CASE-GIVEN). Its name tells no section: a lesson is read by others than the
section is."
  (loop for record in (%draft-records space)
        for id = (getf record :id)
        when (eq :rejected (getf record :state))
          append (loop for part in (getf (blackboard-protocol:read-section
                                          (%require-open space)
                                          (%section-keyword (%drafted-key id)))
                                         :each)
                       for number from 1
                       when (getf part :given)
                         collect (list :case (%one-line "draft/~d/~d" id number)
                                       :section (getf part :entry)
                                       :given (getf part :given)
                                       :expect (list (list :not (getf part :value)))
                                       :reason (getf record :reason)
                                       :by (getf record :decided-by)
                                       :draft (%draft-name id)))))

(defun %lesson-kind (expert)
  "What EXPERT can learn, or NIL."
  (case (expert-entry-kind expert)
    (:rules :rule)
    (:agent :skill)
    (:assistant :prompt)))

(defun %case-for-p (space expert case)
  "Can EXPERT be tried on CASE: does it answer in its section, and is there something
to ask?"
  (and (member (getf case :section)
               (nth-value 1 (expert-case-sections space expert (expert-entry-kind expert)))
               :key #'%lower :test #'string=)
       (ecase (%lesson-kind expert)
         (:rule (listp (getf case :given :unknown)))
         (:skill (or (getf case :given) (getf case :text)))
         (:prompt (getf case :given))
         ((nil) nil))
       t))

(defun learning-cases (space &key expert)
  "The cases of SPACE, a list of plists: the corrections (CORRECT-ENTRY), then the
resolved impasses, then the drafts that were turned down (REJECT-DRAFT), each oldest first.
With EXPERT, a name, those it can be tried on.

  :CASE     its name
  :SECTION  the section it is about
  :GIVEN    what the expert worked from, a list of (name value); not there when unknown
  :TEXT     of an impasse, what was asked
  :EXPECT   what the section must hold (CORRECT-ENTRY)
  :REASON, :BY  why, and who said so
  :IMPASSE  the record of the impasse it settles
  :DRAFT    the record of the draft it was in

Like SPACE-IMPASSES it asks no gate: who shows a case to a member asks CASE-READABLE-P."
  (let ((cases (append
                (loop for entry in (%corrections space)
                      collect (list* :case (getf entry :case)
                                     :section (getf entry :entry)
                                     (loop for key in '(:given :expect :reason :by :impasse)
                                           for value = (getf entry key entry)
                                           unless (eq value entry)
                                             append (list key value))))
                (%impasse-cases space)
                (%draft-cases space))))
    (if expert
        (let ((expert (%learning-expert space expert)))
          (remove-if-not (lambda (case) (%case-for-p space expert case)) cases))
        cases)))

(defun case-readable-p (space member case)
  "May MEMBER see CASE, one of LEARNING-CASES? A correction is an entry of the section
rejections, with what its expert was given. The case of an impasse is in the record of that,
and has what the section was to be. One of a draft is for who may see the draft, and each
section in the case."
  (flet ((readable-p (name)
           (section-readable-p space member name)))
    (cond ((getf case :draft)
           (let ((record (find (getf case :draft) (%draft-records space)
                               :key (lambda (record) (%draft-name (getf record :id)))
                               :test #'string=)))
             (and record
                  (draft-readable-p space member (getf record :id))
                  (readable-p (getf case :section))
                  (every #'readable-p (mapcar #'first (getf case :given))))))
          ((%prefix-p "correction/" (getf case :case))
           (readable-p "rejections"))
          (t (and (readable-p (getf case :impasse)) (readable-p (getf case :section)))))))

(defun %has-entry-p (value wanted)
  "Is WANTED an entry of VALUE: a part of a text, a record with the fields of WANTED,
or an equal element?"
  (cond ((and (stringp value) (stringp wanted))
         (and (search wanted value) t))
        ((%record-p wanted)
         (flet ((match-p (record)
                  (and (%record-p record)
                       (if (hash-table-p wanted)
                           (loop for field being the hash-keys of wanted using (hash-value part)
                                 always (equal part (%record-field record field)))
                           (loop for (field part) on wanted by #'cddr
                                 always (equal part (%record-field record field)))))))
           (if (or (%record-p value) (not (typep value 'sequence)))
               (match-p value)
               (and (some #'match-p value) t))))
        ((and (typep value 'sequence) (not (stringp value)))
         (and (find wanted value :test #'equal) t))
        (t (equal value wanted))))

(defun unmet-expectation (case value)
  "The first of the expectations of CASE (LEARNING-CASES) that VALUE, the content of its
section or NIL, does not meet, or NIL when it meets all."
  (find-if-not (lambda (expectation)
                 (destructuring-bind (kind wanted) expectation
                   (ecase kind
                     (:is (equal wanted value))
                     (:not (not (equal wanted value)))
                     (:has (%has-entry-p value wanted))
                     (:lacks (not (%has-entry-p value wanted))))))
               (getf case :expect)))

;;; The records

(defun %lesson-name (id)
  (%one-line "space/lesson/~a" id))

(defun %learned-name (expert)
  "The name of the section with what is in force for the expert called EXPERT, and the
resource of every request about its lessons."
  (%one-line "space/learned/~a" (%lower expert)))

(defun %lessons (space)
  "The records on the board of SPACE, oldest first."
  (let ((board (%require-open space))
        (prefix (%lesson-name "")))
    (sort (loop for key in (blackboard-protocol:list-sections board)
                when (uiop:string-prefix-p prefix (%lower key))
                  collect (blackboard-protocol:read-section board key))
          #'< :key (lambda (record) (getf record :id)))))

(defun %shown-lesson (record)
  (list* :entry (%lesson-name (getf record :id)) record))

(defun space-lessons (space &key state expert)
  "The lessons of SPACE, oldest first, a list of plists; those in STATE, and those for
the expert named EXPERT, when given.

  :ENTRY     the name of the section that records it
  :ID        its number
  :KIND      :RULE or :SKILL
  :EXPERT    whom it is for
  :TEXT, :REPLACES  the rule, and the name of the one it takes the place of; or the skill
  :CASES     the cases it was made from
  :REASON, :BY  why, and who proposed it
  :STATE     :PROPOSED, :PASSED, :FAILED, :ACCEPTED, :REJECTED or :RETIRED
  :TRIAL     the last trial: :BY, :CASES, :SCORES, a list of (case before after), :IMPROVES,
             and :FAILED, a list of (:CASE name :WHY reasons :EXPECT expectation :GOT value)
  :DECIDED-BY, :NOTE  who accepted, rejected or retired it, and why

Like SPACE-IMPASSES it asks no gate."
  (check-type state (member nil :proposed :passed :failed :accepted :rejected :retired))
  (loop for record in (%lessons space)
        when (and (or (null state) (eq state (getf record :state)))
                  (or (null expert) (string= (%lower expert) (%lower (getf record :expert)))))
          collect (%shown-lesson record)))

(defun %in-force (space expert)
  "The lessons in force for the expert called EXPERT, oldest first, as (:ID :KIND :TEXT
:REPLACES)."
  (blackboard-protocol:read-section (%require-open space)
                                    (%section-keyword (%learned-name expert))))

(defun %in-force-ids (space expert)
  "What the expert called EXPERT works with now, for a trial to say what it was made with: the
numbers of its lessons, and for the assistant the version of its prompt too."
  (let ((ids (loop for lesson in (%in-force space expert)
                   collect (getf lesson :id)))
        (assistant (find-assistant space)))
    (if (and assistant (string= expert (expert-entry-name assistant)))
        (append ids (list (section-version space *assistant-prompt-key*)))
        ids)))

(defun %as-in-force (record)
  (list :id (getf record :id) :kind (getf record :kind)
        :text (getf record :text) :replaces (getf record :replaces)))

(defun learned-skills (space expert)
  "The texts of the skills in force for the expert of SPACE called EXPERT."
  (loop for lesson in (%in-force space expert)
        when (eq :skill (getf lesson :kind))
          collect (getf lesson :text)))

(defun %conclude-again (board name)
  "Other lessons are in force for the expert called NAME: when it is one of kind rules, its
conclusions follow."
  (let ((ks (blackboard-protocol:get-ks board name)))
    (when (typep ks '%rules-ks)
      (%enqueue-derivation ks board))))

(defun %write-lesson (space member record &optional (learned '() learned-p) prompt)
  "Write RECORD as MEMBER and, when given, LEARNED as what is in force for its expert, and
PROMPT as what the assistant is told, as one update."
  (let* ((board (%space-board space))
         (name (%lesson-name (getf record :id)))
         (learned-name (%learned-name (getf record :expert)))
         (learned-key (%section-keyword learned-name)))
    (%call-as space :decided member
              (lambda ()
                (blackboard-protocol:update-sections
                 board
                 (lambda (sections)
                   (blackboard-protocol:write-section sections (%section-keyword name) record)
                   (when prompt
                     (blackboard-protocol:write-section
                      sections (%section-keyword *assistant-prompt-key*) prompt))
                   (cond (learned
                          (blackboard-protocol:write-section sections learned-key learned))
                         (learned-p
                          (blackboard-protocol:remove-section sections learned-key)))))))
    (when learned
      (%justify space learned-name (%member-name member)
                (list :from (list (list name (%current-event space name))))))
    (let ((waiting (loop for lesson in (%lessons space)
                         when (member (getf lesson :state) '(:proposed :passed))
                           collect (%lesson-name (getf lesson :id)))))
      (%as-instance (space)
        (cond (waiting
               (blackboard-protocol:write-section board *lesson-key* waiting))
              ((blackboard-protocol:section-bound-p board *lesson-key*)
               (blackboard-protocol:remove-section board *lesson-key*)))))
    ;; its conclusions follow
    (when learned-p
      (%conclude-again board (getf record :expert)))
    (%shown-lesson record)))

(defun %lesson-record (space id &rest states)
  "The record of the lesson ID, which must be in one of STATES, when given."
  (let ((record (find id (%lessons space) :key (lambda (record) (getf record :id)))))
    (cond ((null record)
           (%lesson-error space id "there is no such lesson"))
          ((and states (not (member (getf record :state) states)))
           (%lesson-error space id "it is ~(~a~)" (getf record :state)))
          (t record))))

(defun %lesson-facts (space member arguments)
  "For the gate: whose lesson a request with ARGUMENTS is about."
  (let ((record (and (consp arguments) (integerp (getf arguments :lesson))
                     (find (getf arguments :lesson) (%lessons space)
                           :key (lambda (record) (getf record :id))))))
    (and record
         (string= (%member-name member) (getf record :by))
         (list (list "own-lesson")))))

(defun %require-lesson-permission (space member action record)
  (require-space-permission space member action (%learned-name (getf record :expert))
                            :arguments (list :lesson (getf record :id)
                                             :kind (getf record :kind)
                                             :text (getf record :text)
                                             :replaces (getf record :replaces))))

;;; Rules in force

(defun %learned-program (space expert lessons)
  "The program of the rules expert EXPERT, with no facts, when LESSONS are in force.
LESSON-ERROR when they do not fit."
  (let ((rules (logic-protocol:program-rules (%expert-program expert)))
        (watched (%find-sections space (expert-entry-watch expert)))
        (derived (%find-sections space (expert-entry-sections expert))))
    (dolist (lesson lessons)
      (when (eq :rule (getf lesson :kind))
        (setf rules (append (remove (getf lesson :replaces) rules
                                    :key #'logic-protocol:rule-name :test #'equal)
                            (%text-rules (getf lesson :text))))))
    (let ((arities (append (%arities watched) (%arities derived) (%head-arities rules))))
      (dolist (rule rules)
        (let ((problem (%rule-problem rule arities (mapcar #'section-relation watched))))
          (when problem
            (%lesson-error space nil "~a" problem)))))
    (handler-case (logic-protocol:make-program :rules rules)
      (logic-protocol:logic-error (condition)
        (%lesson-error space nil "~a" (%logic-text condition))))))

(defun expert-conclusions (space expert given &key lesson)
  "What the expert of SPACE called EXPERT, of kind rules, concludes when the sections it
watches are GIVEN, a list of (name value), and no other is there: a list of (name value)
for each section it keeps, with NIL for none. With LESSON, the number of a proposed rule,
as if that were in force too. The board is not read, and nothing is written."
  (let ((expert (%learning-expert space expert)))
    (unless (eq :rules (expert-entry-kind expert))
      (%lesson-error space lesson "the expert ~s has no rules" (expert-entry-name expert)))
    (let* ((lessons (append (%in-force space (expert-entry-name expert))
                            (and lesson (list (%as-in-force (%lesson-record space lesson))))))
           (facts (loop for section in (%find-sections space (expert-entry-watch expert))
                        for entry = (assoc (%lower (section-key section)) given :test #'string=)
                        when entry
                          append (%project-section section (second entry))))
           (program (logic-protocol:copy-program (%learned-program space expert lessons)
                                                 :facts facts)))
      (loop for section in (%find-sections space (expert-entry-sections expert))
            collect (list (%lower (section-key section))
                          (%unproject section (logic-protocol:program-facts
                                               program :relation (section-relation section))))))))

;;; Proposing

(defun %canonical-text (kind text)
  "TEXT without what makes no difference."
  (if (eq :rule kind)
      (%text-forms text)
      (string-trim '(#\Space #\Tab #\Newline #\Return) text)))

(defun %refuse-same-lesson (space expert kind text replaces)
  (let ((same (find-if (lambda (record)
                         (and (string= (getf record :expert) expert)
                              (eq kind (getf record :kind))
                              (equal replaces (getf record :replaces))
                              (not (eq :retired (getf record :state)))
                              (equal (%canonical-text kind text)
                                     (%canonical-text kind (getf record :text)))))
                       (%lessons space))))
    (when same
      (error 'lesson-repeated
             :space space :id (getf same :id)
             :reason (%one-line "the same was proposed before; it is ~(~a~)~@[: ~a~]"
                                (getf same :state) (getf same :note))))))

(defun %check-new-rule (space expert text replaces)
  "LESSON-ERROR unless TEXT is one rule that may join those of EXPERT."
  (let* ((name (expert-entry-name expert))
         (rules (handler-case (%text-rules text)
                  (error (condition)
                    (%lesson-error space nil "the rule does not read: ~a"
                                   (%logic-text condition)))))
         (names (mapcar #'logic-protocol:rule-name
                        (logic-protocol:program-rules
                         (%learned-program space expert (%in-force space name))))))
    (unless (= 1 (length rules))
      (%lesson-error space nil "a lesson is one rule, and the text has ~a" (length rules)))
    (let ((new (logic-protocol:rule-name (first rules))))
      (when (and replaces (not (member replaces names :test #'string=)))
        (%lesson-error space nil "the expert ~s has no rule ~s to replace" name replaces))
      (when (member new (remove replaces names :test #'equal) :test #'string=)
        (%lesson-error space nil "the expert ~s has a rule ~s" name new)))
    (%learned-program space expert
                      (append (%in-force space name)
                              (list (list :kind :rule :text text :replaces replaces))))))

(defun %propose-lesson (space member expert kind text cases replaces reason)
  (check-type text string)
  (check-type reason (or null string))
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (%require-open space)
    (unless (find-section space *lesson-key*)
      (%lesson-error space nil "the space declares no section ~(~a~)" *lesson-key*))
    (let* ((expert (%learning-expert space expert))
           (name (expert-entry-name expert))
           (replaces (and replaces (%lower replaces)))
           (record (list :id (1+ (reduce #'max (%lessons space)
                                         :key (lambda (record) (getf record :id))
                                         :initial-value 0))
                         :kind kind :expert name :text text :replaces replaces
                         :cases (copy-list cases) :reason reason :by (%member-name member)
                         :state :proposed :trial '() :decided-by nil :note nil)))
      (%require-lesson-permission space member "propose" record)
      (unless (eq kind (%lesson-kind expert))
        (%lesson-error space nil "an expert of kind ~(~a~) takes no ~(~a~)"
                       (expert-entry-kind expert) kind))
      (unless cases
        (%lesson-error space nil "a lesson names the cases it was made from"))
      (let ((known (mapcar (lambda (case) (getf case :case))
                           (learning-cases space :expert name))))
        (dolist (case cases)
          (unless (member case known :test #'equal)
            (%lesson-error space nil "the expert ~s cannot be tried on a case ~s" name case))))
      (if (eq :rule kind)
          (handler-case (%text-forms text)
            (error (condition)
              (%lesson-error space nil "the rule does not read: ~a" (%logic-text condition))))
          (when (string= "" (%canonical-text kind text))
            (%lesson-error space nil "the ~(~a~) has no text" kind)))
      (%refuse-same-lesson space name kind text replaces)
      (case kind
        (:rule (%check-new-rule space expert text replaces))
        (:prompt (%check-new-prompt space text)))
      (%write-lesson space member record)
      (getf record :id))))

(defun propose-rule (space member expert text &key cases replaces reason)
  "Propose TEXT, one (RULE NAME HEAD :- LITERAL...), for the expert of kind rules called
EXPERT, as MEMBER. CASES are the names of the cases it was made from (LEARNING-CASES),
REPLACES the name of a rule it takes the place of, and REASON a text. Returns its
number. Nothing follows from it until it was tried and accepted (ACCEPT-LESSON). MEMBER
needs the action propose on space/learned/EXPERT. LESSON-ERROR when it cannot be used,
and LESSON-REPEATED when it was proposed before."
  (%propose-lesson space member expert :rule text cases replaces reason))

(defun propose-skill (space member expert text &key cases reason)
  "Propose TEXT, which is to be put before what the expert of kind agent called EXPERT is
asked, as MEMBER. The rest is as for PROPOSE-RULE."
  (%propose-lesson space member expert :skill text cases nil reason))

;;; The trial

(defparameter *trial-rules*
  (mapcar
   #'%parse-rule
   '((rule refuted (:fails ?case :refuted)
      :- (:cited ?case) (:after ?case ?after) (< ?after 1))
     (rule regression (:fails ?case :regression)
      :- (:before ?case ?before) (:after ?case ?after) (< ?after ?before)
      (not (:cited ?case)))
     (rule improves (:improves ?case)
      :- (:cited ?case) (:before ?case ?before) (:after ?case ?after) (< ?before ?after))
     (rule any-failure (:any-failure :yes) :- (:fails ?case ?why))
     (rule passed (:passed :yes) :- (:improves ?case) (not (:any-failure :yes)))))
  "When a lesson passes its trial. A score is 1 for what was expected, every time.")

(defun %trial-program (record scores)
  (logic-protocol:make-program
   :rules *trial-rules*
   :facts (append (loop for case in (getf record :cases)
                        collect (list :cited case))
                  (loop for score in scores
                        for case = (getf score :case)
                        collect (list :before case (rational (getf score :before)))
                        collect (list :after case (rational (getf score :after)))))))

(defun %trial-of (record member cases in-force scores)
  "The trial of RECORD on CASES with SCORES, and as second value the state it is in."
  (let ((program (%trial-program record scores)))
    (flet ((facts (relation)
             (mapcar #'rest (logic-protocol:program-facts program :relation relation)))
           (score (case)
             (find case scores :key (lambda (score) (getf score :case)) :test #'equal)))
      (values
       (list :by (%member-name member)
             :cases (mapcar (lambda (case) (getf case :case)) cases)
             :in-force in-force
             :scores (loop for score in scores
                           collect (list (getf score :case) (getf score :before)
                                         (getf score :after)))
             :improves (mapcar #'first (facts :improves))
             :failed (loop for case in cases
                           for name = (getf case :case)
                           for why = (loop for (failing reason) in (facts :fails)
                                           when (equal name failing)
                                             collect reason)
                           for got = (getf (score name) :got)
                           when why
                             collect (list* :case name :why why
                                            ;; who reads the lesson may not read the draft
                                            (unless (getf case :draft)
                                              (list :expect (unmet-expectation case got)
                                                    :got got)))))
       (if (facts :passed) :passed :failed)))))

(defun try-lesson (space member id function)
  "Try the lesson ID of SPACE as MEMBER, who needs the action trial on
space/learned/<expert>. FUNCTION gets the lesson (SPACE-LESSONS) and the cases its expert
can be tried on (LEARNING-CASES). It returns for each case

  (:CASE name :BEFORE score :AFTER score :GOT value)

with the scores, from 0 to 1, of the expert as it is and with the lesson, and what the
section of the case held with the lesson. Rules over them decide whether it passed. That
is recorded; nothing else changes. Returns the lesson. See DEMIURGE/IMPROVE:TRIAL-LESSON."
  (let* ((record (%lesson-record space id))
         (expert (getf record :expert)))
    (%require-lesson-permission space member "trial" record)
    (%lesson-record space id :proposed :passed :failed)
    (let* ((cases (learning-cases space :expert expert))
           (names (mapcar (lambda (case) (getf case :case)) cases))
           (in-force (%in-force-ids space expert)))
      (dolist (case (getf record :cases))
        (unless (member case names :test #'equal)
          (%lesson-error space id "the case ~s is not there any more" case)))
      ;; no lock is held: it may ask a model
      (let ((scores (funcall function (%shown-lesson record) cases)))
        (unless (and (null (set-exclusive-or names
                                             (mapcar (lambda (score) (getf score :case)) scores)
                                             :test #'equal))
                     (every (lambda (score)
                              (and (typep (getf score :before) '(real 0 1))
                                   (typep (getf score :after) '(real 0 1))))
                            scores))
          (%lesson-error space id "the trial has not two scores for each case"))
        (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
          (let ((record (%lesson-record space id :proposed :passed :failed)))
            (multiple-value-bind (trial state)
                (%trial-of record member cases in-force scores)
              (%write-lesson space member (%revised record :state state :trial trial)))))))))

;;; Deciding

(defun %require-trial (space record)
  "LESSON-NOT-TRIALLED unless RECORD passed a trial that still counts."
  (let* ((expert (getf record :expert))
         (trial (getf record :trial))
         (new (find-if-not (lambda (case)
                             (member (getf case :case) (getf trial :cases) :test #'equal))
                           (learning-cases space :expert expert))))
    (flet ((refuse (control &rest arguments)
             (error 'lesson-not-trialled :space space :id (getf record :id)
                                         :reason (apply #'%one-line control arguments))))
      (cond ((null trial) (refuse "it was not tried"))
            ((eq :failed (getf record :state))
             (refuse "it failed its trial~@[ at ~{~a~^, ~}~]"
                     (loop for failed in (getf trial :failed) collect (getf failed :case))))
            (new (refuse "the case ~a came after its trial" (getf new :case)))
            ((not (equal (getf trial :in-force) (%in-force-ids space expert)))
             (refuse "what its expert learned changed after its trial"))))))

(defun accept-lesson (space member id)
  "Put the lesson ID of SPACE in force, as MEMBER, who needs the action accept on
space/learned/<expert>; only a person may accept a lesson of their own, or a prompt. It must
have passed a trial on all the cases there are now: else LESSON-NOT-TRIALLED. A prompt takes
the place of the text in space/assistant/prompt. Returns the lesson."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (let* ((record (%lesson-record space id))
           (expert (%learning-expert space (getf record :expert)))
           (prompt-p (eq :prompt (getf record :kind))))
      (%require-lesson-permission space member "accept" record)
      (%lesson-record space id :proposed :passed :failed)
      (%require-trial space record)
      (when prompt-p
        (%check-new-prompt space (getf record :text)))
      (let ((learned (append (%in-force space (getf record :expert))
                             (list (append (%as-in-force record)
                                           (and prompt-p
                                                (list :before (assistant-prompt space))))))))
        (when (eq :rule (getf record :kind))
          (%learned-program space expert learned))
        (%write-lesson space member
                       (%revised record :state :accepted :decided-by (%member-name member))
                       learned
                       (and prompt-p (getf record :text)))))))

(defun reject-lesson (space member id reason)
  "Close the lesson ID of SPACE, which is not in force, as MEMBER, for REASON, a text. It
stays on the board and cannot be proposed again. MEMBER needs the action accept on
space/learned/<expert>, or propose for a lesson of their own. Returns the lesson."
  (check-type reason string)
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (let ((record (%lesson-record space id)))
      (%require-lesson-permission space member
                                  (if (string= (%member-name member) (getf record :by))
                                      "propose"
                                      "accept")
                                  record)
      (%write-lesson space member
                     (%revised (%lesson-record space id :proposed :passed :failed)
                               :state :rejected :decided-by (%member-name member)
                               :note reason)))))

(defun retire-lesson (space member id reason)
  "Take back the lesson ID of SPACE, which is in force, as MEMBER, for REASON, a text. A
rule it replaced is back, and so is the prompt before it. MEMBER needs the action accept on
space/learned/<expert>. Returns the lesson. LESSON-ERROR when a later rule or prompt builds on
it: retire that first. The same when the prompt was changed by hand since."
  (check-type reason string)
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (let* ((record (%lesson-record space id))
           (name (getf record :expert))
           (expert (%find-expert space name)))
      (%require-lesson-permission space member "accept" record)
      (%lesson-record space id :accepted)
      (let* ((in-force (%in-force space name))
             (left (remove id in-force :key (lambda (lesson) (getf lesson :id)))))
        (flet ((problem (lessons)
                 (handler-case (progn (%learned-program space expert lessons) nil)
                   (lesson-error (condition) (lesson-error-reason condition)))))
          ;; when they do not fit as it is, this may be the way out
          (when (and expert (eq :rule (getf record :kind))
                     (problem left) (not (problem in-force)))
            (%lesson-error space id "without it the others do not fit: ~a" (problem left))))
        (let ((prompt (and (eq :prompt (getf record :kind)) (find-assistant space)
                           (%prompt-before space record))))
          (%write-lesson space member
                         (%revised record :state :retired :decided-by (%member-name member)
                                          :note reason)
                         left prompt))))))
