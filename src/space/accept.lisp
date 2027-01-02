(in-package #:demiurge/space)

;;; A draft is decided: accepted as one update of its space, or turned down; and brought up to
;;; date when the space moved (docs/DRAFTS.md, sections 4, 6 and 7). Accepting is the only way
;;; from a draft to its space.

(defun %current-draft (space id)
  "The record of the open draft ID of SPACE and its view. DRAFT-NOT-OPEN for one that is
decided, closed or expired."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (%require-open space)
    (let ((record (%live-record space id)))
      (when (%expired-p space record)
        (error 'draft-not-open :space space :id id :reason "it is expired"))
      (values record (call-with-held-draft space id #'%view-draft)))))

(defun %require-seen (space id seen now)
  (unless (eql seen now)
    (error 'draft-changed :space space :id id :seen seen :now now
                          :reason (format nil "what was seen is its state ~a, and it is at ~a"
                                          seen now))))

(defun %require-space-seen (space board member id view seen)
  "DRAFT-CHANGED when SEEN, the :SPACE-SEEN of the DRAFT-CHANGES of MEMBER or NIL for nobody
asks, is not how SPACE is now, as far as VIEW is about it and MEMBER may read it."
  (when seen
    (let ((now (%space-seen space member view (%draft-versions space board view))))
      (unless (eql seen now)
        (error 'draft-changed :space space :id id :seen seen :now now
                              :reason "the space changed since it was looked at")))))

(defun %require-whole (space member id view)
  "DRAFT-ERROR when the journal lost a part of a change of VIEW: what is there in its place
is nothing anybody wrote."
  (let ((lost (remove-if-not #'drafted-lost-p (view-changes view))))
    (when lost
      (let ((names (remove-if-not (lambda (name) (section-readable-p space member name))
                                  (mapcar #'drafted-name lost))))
        (%draft-error space id "the journal keeps no secrets, and the draft was closed since ~
                                they were written: write ~:[~d of its sections~;~:*~{~a~^, ~}~*~] again"
                      names (length lost))))))

(defun %require-accepting (space member id view arguments)
  "The action accept on the draft ID, for MEMBER. Who may not read all of VIEW is told how
many sections that is, and no name."
  (let* ((name (%draft-name id))
         (hidden (count-if-not (lambda (change)
                                 (section-readable-p space member (drafted-name change)))
                               (view-changes view)))
         (decision (space-request space member :accept name :arguments arguments))
         (rule (policy-protocol:decision-rule decision)))
    (when (and (plusp hidden)
               (eq :forbid (policy-protocol:decision-effect decision))
               rule
               (string= "accepts-what-it-reads" (policy-protocol:policy-rule-id rule)))
      (error 'space-forbidden
             :space space :member (%member-name member) :action "accept" :resource name
             :arguments arguments :decision decision
             :explanation (format nil "~d of the sections it changes may not be read by ~a.~%~a"
                                  hidden (%member-name member)
                                  (policy-protocol:policy-explain decision))))
    (require-space-permission space member :accept name :arguments arguments)))

(defun %decided-record (space record state member view &rest more)
  "RECORD of a draft of SPACE that MEMBER decided: STATE is :ACCEPTED or :REJECTED. How many
turns it took is kept here, and what they used in %DRAFTED-RECORD: its journal goes."
  (append (list :id (getf record :id) :title (getf record :title) :by (getf record :by)
                :state state :opened (getf record :opened))
          (loop for field in '(:note :asked-for :experts :lessons)
                when (getf record field)
                  append (list field (getf record field)))
          (list :decided-by (%member-name member) :decided (get-universal-time)
                :changed (length (view-changes view))
                :cost (list :turns (getf (call-with-held-draft space (getf record :id) #'%cost)
                                         :turns)))
          more))

(defun %drafted-record (space id view &optional (more (constantly '())))
  "What the draft ID of SPACE changed, for space/drafted/<n>: the names, who wrote each and from
what; MORE gives what is to be kept besides of a DRAFTED. And what it cost, with the sections
that tells something of."
  (multiple-value-bind (cost sections) (call-with-held-draft space id #'%cost)
    (list :id id
          :each (loop for change in (view-changes view)
                      collect (append (list :entry (drafted-name change)
                                            :kind (drafted-kind change)
                                            :written-by (drafted-writers change)
                                            :from (remove-duplicates
                                                   (append (getf (drafted-grounds change) :from)
                                                           (getf (drafted-grounds change) :support))
                                                   :key #'first :test #'string= :from-end t))
                                      (funcall more change)))
          :intended (%calls-not-made space (view-calls view))
          :cost cost
          :cost-sections sections)))

(defun %end-draft (space id)
  "The draft ID of SPACE is decided and written down: it goes. What cannot be removed now is
removed when the space opens."
  (handler-case (%drop-draft space id)
    (error (condition)
      (warn "Draft ~a of ~a is decided, and its directory stays for now: ~a"
            id (space-name space) condition))))

;;; Accept

(defun %signal-behind (space member id names)
  "DRAFT-BEHIND for the sections NAMES. Returns what ACCEPT-DRAFT does: nothing is accepted."
  (let* ((shown (remove-if-not (lambda (name) (section-readable-p space member name)) names))
         (hidden (- (length names) (length shown))))
    (restart-case
        (error 'draft-behind
               :space space :id id :sections shown :hidden hidden
               :reason (format nil "the space moved since: ~{~a~^, ~}~@[~*, ~]~@[~d that ~a may not read~]"
                               shown (and shown (plusp hidden))
                               (and (plusp hidden) hidden) (%member-name member)))
      (refresh-draft ()
        :report "Bring the draft up to date, for somebody to look at again."
        (refresh-draft space member id)
        nil)
      (abandon ()
        :report "Leave the draft as it is."
        nil))))

(defun %lesson-sections (space lessons)
  "The names of the derived sections of SPACE that come out otherwise, or may, with LESSONS (as
%DRAFT-LESSONS) in force: those of their experts, and what is derived from them."
  (flet ((kept (expert)
           (mapcar #'%lower (remove nil (%derived-keys expert)))))
    (let ((names (loop for (place) in lessons
                       append (loop for expert in (space-experts space)
                                    when (string= place (%learned-name (expert-entry-name expert)))
                                      append (kept expert)))))
      (loop for more = (loop for expert in (space-experts space)
                             when (intersection (mapcar #'%lower (expert-entry-watch expert)) names
                                                :test #'string=)
                               append (set-difference (kept expert) names :test #'string=))
            while more
            do (setf names (union more names :test #'string=)))
      names)))

(defun %require-checks-without-lessons (space id view verdicts)
  "DRAFT-ERROR when one of VERDICTS rests on what an expert derived with a lesson that is in
force in the draft ID only: in SPACE the checker would have seen something else."
  (let ((names (%lesson-sections space (view-lessons view))))
    (when (loop for (nil . checks) in verdicts
                  thereis (loop for check in checks
                                  thereis (intersection (mapcar #'first (getf check :from)) names
                                                        :test #'string=)))
      (%draft-error space id "a checker looked at what an expert works out there with a lesson ~
                              that is not in force in the space: accept the lesson and bring the ~
                              draft up to date, or do it in a draft without the lesson"))))

(defun %acceptance-grounds (id view merged verdicts)
  "The metadata of the one event that accepts VIEW: the draft, and for each section who wrote
it there, what it rests on, what it answers when a model wrote it, and the VERDICTS of its
checkers."
  (flet ((in-space (references)
           ;; a checker read a derived section as the draft shows it
           (%same-event-references
            (loop for reference in references
                  for terms = (assoc (first reference) (view-terms view) :test #'string=)
                  append (if terms (rest terms) (list reference)))
            merged)))
    (list :draft (%draft-name id)
          :each (loop for change in (view-changes view)
                      for name = (drafted-name change)
                      for answers = (getf (drafted-metadata change) :answers)
                      for checks = (rest (assoc name verdicts :test #'string=))
                      collect (append
                               (list :entry name :written-by (drafted-writers change))
                               (drafted-grounds change)
                               (and answers (list :answers answers))
                               (and checks
                                    (list :checks
                                          (loop for check in checks
                                                collect (%revised check :from
                                                                  (in-space
                                                                   (getf check :from)))))))))))

(defun %commit-draft (space board member id view arguments merged versions verdicts space-seen)
  "Write MERGED, which the checkers accepted, and that the draft ID is accepted, as one
event. Returns true when it is done, NIL when a section of VERSIONS changed since."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (unless (eq board (%space-board space))
      (error 'space-not-open :space space))
    ;; somebody may have decided it, or worked in it, while the checkers ran
    (let ((record (%live-record space id)))
      (%require-seen space id (view-seen view) (call-with-held-draft space id #'%last-work))
      (%require-space-seen space board member id view space-seen)
      (when (eq :forbid (policy-protocol:decision-effect
                         (space-request space member :accept (%draft-name id)
                                                             :arguments arguments)))
        (require-space-permission space member :accept (%draft-name id) :arguments arguments))
      (when (%commit-changes space board member merged versions
                             (%acceptance-grounds id view merged verdicts)
                             (%draft-record-writer
                              space id (%decided-record space record :accepted member view)
                              (%drafted-record space id view)))
        (%end-draft space id)
        t))))

(defun accept-draft (space member id &key seen space-seen)
  "Bring what the draft ID of SPACE changes to SPACE, as MEMBER, and return the names of the
sections. SEEN is the :SEEN of the DRAFT-CHANGES that MEMBER looked at: any other state is
DRAFT-CHANGED, and so is none. SPACE-SEEN is the :SPACE-SEEN of it, as MEMBER got it: when
SPACE changed since in what the draft is about and MEMBER may read, that is DRAFT-CHANGED
too; NIL does not ask.

MEMBER needs the action accept on space/draft/<n>, and write on each section it changes: a
draft gives no right. What the policy asks about is asked now. Nobody but a person accepts a
draft they opened or wrote in, and nobody one that changes sections they may not read:
SPACE-FORBIDDEN, with the number of those and no name.

It is one update and one event: all of it and the record, or nothing. A section that changed
in SPACE since, and that no merge rule joins, or one that a change rests on, is
DRAFT-BEHIND, with the restarts REFRESH-DRAFT and ABANDON; both return NIL. The checkers of
a section look at what somebody wrote who may be a model, whoever accepts it:
SECTION-CHECK-FAILED. One that is decided, closed or expired is DRAFT-NOT-OPEN.

A lesson that is in force in the draft only is not accepted with it. When a checker looked
at what such a lesson may have given, its yes does not count: DRAFT-ERROR. No model is asked
in SPACE for an answer that is accepted here (ANSWERED-P).

MEMBER is the author; ENTRY-JUSTIFICATION has the :DRAFT and who wrote it there,
:WRITTEN-BY. The calls that did not run in the draft do not run now. The draft is gone
afterwards, DRAFT-RECORD says what it was."
  (%stay-in-draft space :accept (%draft-name id))
  (let ((board (%require-open space))
        (arguments (list :draft id :seen seen)))
    (multiple-value-bind (record view) (%current-draft space id)
      (declare (ignore record))
      (%require-accepting space member id view arguments)
      (%require-seen space id seen (view-seen view))
      (%require-space-seen space board member id view space-seen)
      (unless (view-changes view)
        (%draft-error space id "it changes nothing"))
      (%require-whole space member id view)
      (let ((changes (mapcar #'%plain-change (view-changes view)))
            (follows (mapcar #'%plain-change (view-follows view)))
            (writers (%view-writers view)))
        (loop for (kind name value) in changes
              do (require-space-permission space member :write name
                                                        :arguments (if (eq :write kind)
                                                                       (list :write value)
                                                                       (list :remove))))
        (loop repeat *check-rounds*
              do (let* ((versions (%draft-versions space board view))
                        (behind (%behind-names space view versions)))
                   (when behind
                     (return (%signal-behind space member id behind)))
                   (let ((merged (%merged-changes
                                  space changes versions
                                  ;; the rule was applied in the draft, over what is there
                                  (lambda (change)
                                    (let ((version (%version-of (second change) versions)))
                                      (or (not (%moved-p view version))
                                          (%same-value-p (second version) (third change))))))))
                     (multiple-value-bind (verdicts refused)
                         (%check-result space writers merged versions follows)
                       (when refused
                         (%signal-refused space
                                          (first (last (funcall writers (list :write (first refused)))))
                                          merged refused))
                       (%require-checks-without-lessons space id view verdicts)
                       (when (%commit-draft space board member id view arguments
                                            merged versions verdicts space-seen)
                         (return (mapcar #'second changes))))))
              finally (error 'section-check-stale
                             :space space :key (%section-keyword (second (first changes)))))))))

;;; Turn down

(defun return-draft (space member id text)
  "Ask for changes of the draft ID of SPACE, as MEMBER: TEXT says what is to be different.
MEMBER needs the action accept on space/draft/<n>, as to turn it down, and need not be able
to read all of it. Nothing else changes: the draft is as it was, and :OPEN until somebody
says again that it is ready. Its record keeps each text, :ASKED-FOR, for who may read the
draft. Returns its plist, as SPACE-DRAFTS does."
  (%stay-in-draft space :accept (%draft-name id))
  (let ((arguments (list :return id :reason text)))
    (%current-draft space id)
    (require-space-permission space member :accept (%draft-name id) :arguments arguments)
    (unless (%text-p text)
      (%draft-error space id "it needs a sentence on what should be different"))
    (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
      (let ((returned (copy-list (%current-draft space id))))
        (setf (getf returned :state) :open
              (getf returned :asked-for)
              (append (getf returned :asked-for)
                      (list (list :by (%member-name member) :at (get-universal-time)
                                  :text text))))
        (%call-as space :decided member
                  (lambda () (%write-draft-record space id returned)))
        (%shown-draft space returned)))))

(defun %case-given (space draft change)
  "What the expert of SPACE that could have written CHANGE, in its section of DRAFT, had to
work from there, a list of (NAME VALUE). NIL when there is no such expert, when a part of it
was written after CHANGE, and when the journal hides one: a case keeps no secret."
  (let* ((name (drafted-name change))
         (experts (remove-if-not
                   (lambda (expert)
                     (and (eq :skill (%lesson-kind expert))
                          (member name (nth-value 1 (expert-case-sections
                                                     space expert (expert-entry-kind expert)))
                                  :key #'%lower :test #'string=)))
                   (space-experts space)))
         (expert (or (find (getf (drafted-metadata change) :author) experts
                           :key #'expert-entry-name :test #'equal)
                     (first experts)))
         (board (%require-open draft))
         (written (nth-value 1 (%last-metadata draft name))))
    (when expert
      (loop for input in (mapcar #'%lower (expert-case-sections space expert
                                                                (expert-entry-kind expert)))
            for key = (%section-keyword input)
            when (blackboard-protocol:section-bound-p board key)
              collect (let ((value (blackboard-protocol:read-section board key)))
                        (multiple-value-bind (metadata event) (%last-metadata draft input)
                          (when (or (null event) (< written event)
                                    (%lost-p draft input value event metadata)
                                    (%hidden-by-journal-p draft key value))
                            (return '()))
                          (list input value)))))))

(defun reject-draft (space member id reason)
  "Turn the draft ID of SPACE down as MEMBER, for REASON, a text. MEMBER needs the action
accept on space/draft/<n>; who opened a draft closes it instead. Nothing of it reaches
SPACE. What it would have changed stays in its record, without secrets; where an expert can
learn from it, it is one of LEARNING-CASES. Returns the record, as DRAFT-RECORD does."
  (%stay-in-draft space :accept (%draft-name id))
  (let ((name (%draft-name id))
        (arguments (list :reject id :reason reason)))
    (%current-draft space id)
    (require-space-permission space member :accept name :arguments arguments)
    (unless (%text-p reason)
      (%draft-error space id "it needs a reason, a text"))
    (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
      (multiple-value-bind (record view) (%current-draft space id)
        (let ((drafted (call-with-held-draft
                        space id
                        (lambda (draft)
                          (%drafted-record
                           space id view
                           (lambda (change)
                             (let ((value (drafted-value change)))
                               (cond ((eq :remove (drafted-kind change)) '())
                                     ((or (drafted-lost-p change)
                                          (%hidden-by-journal-p
                                           draft (%section-keyword (drafted-name change)) value))
                                      (list :withheld t))
                                     (t
                                      (let ((given (%case-given space draft change)))
                                        (append (list :value value)
                                                (and given (list :given given)))))))))))))
          (%call-as space :decided member
                    (lambda ()
                      (%write-draft-record
                       space id
                       (%decided-record space record :rejected member view :reason reason)
                       drafted)))
          (%end-draft space id)
          (%shown-record space member id))))))

(defun %shown-record (space member id)
  (let* ((record (or (find id (%draft-records space) :key (lambda (record) (getf record :id)))
                     (%draft-error space id "there is none")))
         (drafted (blackboard-protocol:read-section
                   (%require-open space) (%section-keyword (%drafted-key id))))
         (each (getf drafted :each)))
    (flet ((readable-p (name)
             (section-readable-p space member name)))
      (if drafted
          (append (if (getf drafted :cost)
                      (%revised record :cost (%shown-cost space member (getf drafted :cost)
                                                          (getf drafted :cost-sections)))
                      ;; decided before 0.46.0: all of it is in the record
                      record)
                  (list :changes
                        (loop for (nil name . more) in each
                              when (readable-p name)
                                collect (append
                                         (list :key name :kind (getf more :kind)
                                               :by (getf more :written-by)
                                               :from (remove-if-not #'readable-p (getf more :from)
                                                                    :key #'first))
                                         (loop for (field value) on more by #'cddr
                                               when (member field '(:value :withheld))
                                                 append (list field value))))
                        :hidden (count-if-not #'readable-p each
                                              :key (lambda (part) (getf part :entry)))
                        :intended (%shown-intended space member (getf drafted :intended))))
          (%shown-draft space record)))))

(defun draft-record (space member id)
  "The record of the draft ID of SPACE as MEMBER may see it, who has opened it or needs the
action read on space/draft/<n>: what SPACE-DRAFTS has of it and, when it is decided,

  :DECIDED-BY, :DECIDED  who, and when
  :REASON    why it was turned down
  :CHANGED   how many sections it changed
  :CHANGES   those MEMBER may read: :KEY, :KIND, :BY (the names of those who wrote it there)
             and :FROM, (NAME EVENT) of what it was worked out from, :SAME for another
             section of the draft. Of one turned down :VALUE, or :WITHHELD for a secret
  :HIDDEN    how many more there are
  :INTENDED  the calls that did not run, as DRAFT-CHANGES has them"
  (%require-open space)
  (let ((record (find id (%draft-records space) :key (lambda (record) (getf record :id)))))
    (when record
      (%require-draft space member record :read))
    (%shown-record space member id)))

;;; Bring up to date

(defun %ask-conflict (space id entry version)
  "DRAFT-CONFLICT for the DRAFTED ENTRY, which changed in SPACE too. Returns :DRAFT, :SPACE or
(:VALUE value)."
  (destructuring-bind (key there event bound) version
    (declare (ignore event))
    (let ((name (drafted-name entry)))
      (restart-case
          (error 'draft-conflict
                 :space space :id id :key name
                 :kind (drafted-kind entry) :value (drafted-value entry)
                 :space-value there :removed-p (not bound) :by (section-author space key)
                 :reason (format nil "~a was changed in the draft, and ~:[removed~;written~] in the ~
                                      space~@[ by ~a~] since"
                                 name bound (section-author space key)))
        (use-draft ()
          :report (lambda (stream) (format stream "Keep what the draft has for ~a." name))
          :draft)
        (use-space ()
          :report (lambda (stream) (format stream "Take what the space has for ~a." name))
          :space)
        (use-value (value)
          :report (lambda (stream) (format stream "Write another value for ~a in the draft." name))
          :interactive (lambda ()
                         (format *query-io* "~&The value, a form that is not evaluated: ")
                         (force-output *query-io*)
                         (list (let ((*read-eval* nil)) (read *query-io*))))
          (list :value value))))))

(defun %refresh-lessons (draft sections fresh waiting)
  "Put in SECTIONS, an update of DRAFT, the lessons of FRESH, which are in force in the
space, and after them those in force in DRAFT only that are in WAITING, the numbers of the
lessons nobody has decided. Returns the names of the sections that changed."
  (loop with tried = (%draft-lessons draft sections)
        for name in (remove-duplicates
                     (remove-if-not (lambda (name) (%prefix-p "space/learned/" name))
                                    (append (mapcar #'first fresh)
                                            (%copied-names draft sections)))
                     :test #'string=)
        for key = (%section-keyword name)
        for now = (append (second (assoc name fresh :test #'string=))
                          (remove-if-not (lambda (lesson) (member (getf lesson :id) waiting))
                                         (rest (assoc name tried :test #'string=))))
        unless (equal now (blackboard-protocol:read-section sections key))
          do (if now
                 (blackboard-protocol:write-section sections key now)
                 (blackboard-protocol:remove-section sections key))
          and collect name))

(defun %rebase-draft (space board id view fresh dropped joined)
  "Make FRESH, (NAME VALUE EVENT ANSWERS) of the sections of SPACE, what the draft ID started
from, as one update in the draft. Its changes stay, but for the ones named in DROPPED;
JOINED are (DRAFTED . VALUE) of those a merge rule put together with what is there. A lesson
that is in force in the draft only stays too, until somebody decides it in SPACE. Returns
true when it is done, NIL when the space or the draft is not as it was looked at."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (unless (eq board (%space-board space))
      (error 'space-not-open :space space))
    (%live-record space id)
    (flet ((references (entries)
             (loop for (name nil event) in entries
                   collect (list name event)))
           (learned-p (name)
             (%prefix-p "space/learned/" name)))
      (call-with-held-draft
       space id
       (lambda (draft)
         (when (and (eql (view-seen view) (%last-work draft))
                    (equal (references fresh) (references (%sections-to-copy space))))
           (let* ((base (%draft-base draft))
                  (kept (set-difference (mapcar #'drafted-name (view-changes view)) dropped
                                        :test #'string=))
                  (waiting (loop for lesson in (%lessons space)
                                 when (member (getf lesson :state) '(:proposed :passed :failed))
                                   collect (getf lesson :id)))
                  (learned '())
                  (done nil)
                  (*grounds*
                    (list t :each
                          (append
                           (loop for (entry) in joined
                                 for metadata = (copy-list (drafted-metadata entry))
                                 do (remf metadata :redacted)
                                    (remf metadata :answers)
                                 collect (list* :entry (drafted-name entry) metadata))
                           (%given-answers fresh)))))
             (unwind-protect
                  (progn
                    (%as-instance (draft)
                      (blackboard-protocol:update-sections
                       (%space-board draft)
                       (lambda (sections)
                         (dolist (name (union (mapcar #'first base) (mapcar #'first fresh)
                                              :test #'string=))
                           (let ((key (%section-keyword name))
                                 (was (assoc name base :test #'string=))
                                 (now (assoc name fresh :test #'string=)))
                             (unless (or (member name kept :test #'string=)
                                         (learned-p name)
                                         ;; its experts derive it, from what the draft has
                                         (section-derived-by space name)
                                         (and was now (eql (third was) (third now))
                                              (not (member name dropped :test #'string=))))
                               (if now
                                   (blackboard-protocol:write-section sections key (second now))
                                   (blackboard-protocol:remove-section sections key)))))
                         (setf learned (%refresh-lessons draft sections fresh waiting))
                         (loop for (entry . value) in joined
                               do (blackboard-protocol:write-section
                                   sections (%section-keyword (drafted-name entry)) value))
                         (blackboard-protocol:write-section
                          sections *base-key*
                          (%base-section
                           (references fresh)
                           (loop for (name value) in fresh
                                 when (and (or (member name kept :test #'string=)
                                               (learned-p name)
                                               (section-derived-by space name))
                                           (not (%same-value-p
                                                 value
                                                 (blackboard-protocol:read-section
                                                  sections (%section-keyword name)))))
                                   collect (list name value))))
                         ;; with the update: an expert that sees the one sees the other
                         (setf (%draft-base draft) fresh))))
                    (setf done t))
                  (unless done
                    (setf (%draft-base draft) base)))
             (dolist (expert (space-experts space))
               (when (member (%learned-name (expert-entry-name expert)) learned
                             :test #'string=)
                 (%conclude-again (%space-board draft) (expert-entry-name expert))))
             t)))))))

(defun %refused-in-draft (draft view)
  "The refusals of the checkers of DRAFT for the changes of VIEW, as (:KEY :CHECKER
:COUNTEREXAMPLE) each. A person looks at them; nothing is taken back."
  (loop with writers = (%view-writers view)
        for entry in (view-changes view)
        for change = (%plain-change entry)
        for refused = (nth-value 1 (%check-result
                                    draft writers (list change)
                                    (%result-versions draft (%require-open draft) writers
                                                      (list change))))
        when refused
          collect (destructuring-bind (name refusal cause) refused
                    (append (list :key name :checker (getf refusal :checker)
                                  :counterexample (getf refusal :counterexample))
                            (and cause (list :failed t))))))

(defun refresh-draft (space member id)
  "Bring the draft ID of SPACE up to date, as MEMBER, who has opened it or needs the actions
read and work on space/draft/<n>. It starts from SPACE as that is now, with its changes on
top; its experts and its checkers run again. Nothing is accepted and nothing is written in
SPACE: the draft is another one than was seen, and somebody has to look at it again.

It may cost: an expert that asks a model and was named when the draft was opened is asked
too, when what it answers changed and SPACE has no answer to it, or when it was still to be
asked. What it has answered is not asked again. The lessons in force in the draft only stay,
after those of SPACE, but for the ones somebody has decided there.

A section that changed in both, and that no merge rule joins, is DRAFT-CONFLICT, one at a
time and before anything is done. Its restarts are USE-DRAFT, USE-SPACE, and USE-VALUE with
another value, which MEMBER writes in the draft once every conflict is decided. When MEMBER
may not read one of them, DRAFT-ERROR says how many.

Returns what DRAFT-CHANGES does, and :REFUSED, the changes a checker does not accept as
things are now: a list of plists with :KEY, :CHECKER and :COUNTEREXAMPLE, and :FAILED when
the checker itself failed."
  (%stay-in-draft space :work (%draft-name id))
  (let ((board (%require-open space))
        (decided '()))                  ; (NAME EVENT CHOICE), a choice for that event
    (flet ((readable-p (name)
             (section-readable-p space member name)))
      (loop
        (multiple-value-bind (record view) (%current-draft space id)
          (%require-draft space member record :read)
          (%require-draft space member record :work)
          (%require-whole space member id view)
          (let* ((fresh (%sections-to-copy space))
                 (versions (%draft-versions space board view))
                 (conflicts (remove-if-not (lambda (entry) (%overtaken-p space view entry versions))
                                           (view-changes view)))
                 (hidden (count-if-not #'readable-p conflicts :key #'drafted-name))
                 (open (find-if-not (lambda (entry)
                                      (let ((choice (assoc (drafted-name entry) decided
                                                           :test #'string=)))
                                        (and choice
                                             (eql (second choice)
                                                  (third (%version-of (drafted-name entry)
                                                                      versions))))))
                                    conflicts)))
            (when (plusp hidden)
              (%draft-error space id "~d of its sections changed in the space too, and ~a may not ~
                                      read them: somebody who may has to bring it up to date"
                            hidden (%member-name member)))
            (if open
                (let ((version (%version-of (drafted-name open) versions)))
                  (push (list (drafted-name open) (third version)
                              (%ask-conflict space id open version))
                        decided))
                (let ((values (loop for entry in conflicts
                                    for decision = (assoc (drafted-name entry) decided :test #'string=)
                                    when (consp (third decision))
                                      collect decision))
                      (dropped (loop for entry in conflicts
                                     for name = (drafted-name entry)
                                     when (eq :space (third (assoc name decided :test #'string=)))
                                       collect name)))
                  (flet ((joined ()
                           (loop for entry in (view-changes view)
                                 for name = (drafted-name entry)
                                 for version = (%version-of name versions)
                                 for rule = (%section-rule (find-section space name))
                                 when (and rule (%moved-p view version)
                                           (not (member entry conflicts))
                                           (not (%same-value-p (second version)
                                                               (drafted-value entry))))
                                   collect (cons entry (funcall rule (second version)
                                                                (drafted-value entry))))))
                    (cond (values
                           ;; all is decided: now they are written, and the draft is looked at again
                           (loop for decision in values
                                 for (name nil (nil value)) = decision
                                 do (space-write (draft-space space id) member name value)
                                    (setf (third decision) :draft)))
                          ((%rebase-draft space board id view fresh dropped (joined))
                           (return)))))))))
      (let* ((draft (draft-space space id))
             (running (%require-open draft)))
        (unless (blackboard-protocol:scheduler-running-p running)
          (run-space draft))
        (let ((refused (%refused-in-draft draft (nth-value 1 (%current-draft space id)))))
          (append (draft-changes space member id)
                  (list :refused (remove-if-not #'readable-p refused
                                                :key (lambda (refusal) (getf refusal :key))))))))))
