(in-package #:demiurge/space)

;;; What a draft is at one moment: what it would change in its space, who wrote that and what
;;; it was worked out from, and whether the space moved under it (docs/DRAFTS.md, sections 6
;;; and 7).

(defstruct drafted
  "A section of a draft that is not what it was when the draft began."
  name
  (kind :write)
  value
  was new-p                 ; what it started from, or that it was not there
  metadata                  ; of its last event in the draft
  writers                   ; who wrote what is in it
  lost-p                    ; the journal hid a part of the value, and nobody knows it any more
  grounds                   ; its :FROM and :SUPPORT, as references in the space
  rests)                    ; the names of all it was worked out from

(defstruct (draft-view (:conc-name view-))
  "What a draft is at one moment."
  seen                      ; the number of the last work in it
  base                      ; (NAME VALUE EVENT)
  changes                   ; DRAFTED, what it would bring to the space
  follows                   ; DRAFTED, derived sections
  terms                     ; (NAME . REFERENCES): what each of FOLLOWS was made from
  calls
  lessons)                  ; (NAME . LESSONS), those in force in the draft only

;;; What the journal hides. A secret in a value is not in the journal, so after a reopen the
;;; draft has a reference in its place, and that may never be taken for what was written.

(defun %as-journaled (draft key value)
  "VALUE of the section KEY as the journal of DRAFT keeps it when it is written with others."
  (let* ((journal (or (blackboard-journal:board-journal (%require-open draft))
                      ;; a write may still be under way while it closes
                      (error 'space-not-open :space draft)))
         (step "update-sections")
         (event (make-instance
                 'task-protocol:step-completed
                 :name step
                 :result (%code-step journal step
                                     (list :changes (list (list :write key value))) :in))))
    (task-protocol:redact-event (task-protocol:journal-redaction-policy journal) event)
    (third (first (getf (%code-step journal step
                                    (task-protocol:step-result event) :out)
                        :changes)))))

(defun %hidden-by-journal-p (draft key value)
  (not (%same-value-p value (%as-journaled draft key value))))

(defun %redacted-names (draft changes)
  "The names of the sections in CHANGES, an update of the board of DRAFT, of which its journal
may hide something."
  (loop for change in changes
        for key = (blackboard-protocol:section-change-key change)
        for name = (%change-name change)
        when (and (eq :write (blackboard-protocol:section-change-kind change))
                  (%copied-p draft name)
                  (%hidden-by-journal-p draft key
                                        (blackboard-protocol:section-change-value change)))
          collect name))

(defun %lost-p (draft name value event metadata)
  "Is VALUE of the section NAME, of the number EVENT with METADATA, what the journal left of
what was written? It is when it was read from the journal, something was hidden, and nothing
in it would be hidden now. Of a draft of a version before 0.38.0 nobody knows: then yes."
  (and event
       (<= event (%draft-replayed draft))
       (or (not (%draft-noted-p draft))
           (member name (getf metadata :redacted) :test #'equal))
       (not (%hidden-by-journal-p draft (%section-keyword name) value))))

;;; The difference

(defun %last-metadata (draft name)
  "The metadata of the last event of the section NAME of DRAFT, and the number of it. Inside
of an update too, where %ENTRY-METADATA could not read the board."
  (multiple-value-bind (event metadata)
      (blackboard-journal:section-last-event (%space-board draft) (%section-keyword name))
    (values (%own-metadata name metadata event) event)))

(defun %writers (space name kind author work)
  "Who wrote what the section NAME of a draft holds: AUTHOR, the last one; with a merge rule
that looks at what is there, each one in WORK that did. One nobody knows is \"\"."
  (let ((key (%section-keyword name)))
    (or (and (eq :write kind)
             (%section-rule (find-section space name))
             (remove-duplicates (loop for change in work
                                      for writer = (getf (getf change :metadata) :author)
                                      when (and writer (eq key (getf change :key)))
                                        collect writer)
                                :test #'string= :from-end t))
        (list (or author "")))))

(defun %draft-difference (draft sections work)
  "Where the board of DRAFT, of which SECTIONS is an update, differs from what it started
from, by name. One that is as it was, but only because the journal lost what somebody
wrote, is among them, and so is a model's answer to something that differs: it is the same
as before, and the space does not know that. WORK is %WORK-IN."
  (let* ((space (draft-parent draft))
         (base (%draft-base draft))
         (now (%copied-names draft sections)))
    (flet ((entry (name kind value was &optional (same-p (constantly nil)))
             (multiple-value-bind (metadata event) (%last-metadata draft name)
               (let* ((author (getf metadata :author))
                      (lost (and author (eq :write kind)
                                 (%lost-p draft name value event metadata))))
                 (when (or (eq :remove kind) lost (null was)
                           (not (%same-value-p value (second was)))
                           (and author (funcall same-p metadata)))
                   (list (make-drafted :name name :kind kind :value value
                                       :was (second was) :new-p (null was)
                                       :metadata metadata :lost-p lost
                                       :writers (%writers space name kind author work))))))))
      (labels ((written (names &optional (same-p (constantly nil)))
                 (loop for name in names
                       append (entry name :write
                                     (blackboard-protocol:read-section
                                      sections (%section-keyword name))
                                     (assoc name base :test #'string=)
                                     same-p))))
        (let* ((differing (append (written now)
                                  (loop for was in base
                                        unless (member (first was) now :test #'string=)
                                          append (entry (first was) :remove nil was))))
               (names (mapcar #'drafted-name differing)))
          (sort (append differing
                        (written (set-difference now names :test #'string=)
                                 (lambda (metadata)
                                   (and (getf metadata :answers)
                                        (intersection (mapcar #'first (getf metadata :from))
                                                      names :test #'string=)))))
                #'string< :key #'drafted-name))))))

(defun %in-terms-of-space (draft references changes follows)
  "REFERENCES of an entry of DRAFT as they are true in the space once CHANGES are accepted:
to one of CHANGES (NAME :SAME), see %OWN-METADATA; to another one its event there; and in
place of a derived section that changed, one of FOLLOWS, what that was made from: the space
derives it again."
  (labels ((expand (references visited)
             (loop for (name) in references
                   unless (member name visited :test #'string=)
                     append (cond ((find name changes :key #'drafted-name :test #'string=)
                                   (list (list name :same)))
                                  ((find name follows :key #'drafted-name :test #'string=)
                                   (expand (%rests-on (%last-metadata draft name))
                                           (cons name visited)))
                                  (t
                                   (list (list name (third (assoc name (%draft-base draft)
                                                                  :test #'string=)))))))))
    (remove-duplicates (expand references '()) :key #'first :test #'string= :from-end t)))

(defun %rests-in-draft (draft references)
  "The names in REFERENCES, and of what the derived ones among them were made from."
  (let ((names '()))
    (labels ((walk (references)
               (loop for (name) in references
                     unless (member name names :test #'string=)
                       do (push name names)
                          (when (section-derived-by draft name)
                            (walk (%rests-on (%last-metadata draft name)))))))
      (walk references))
    names))

(defun %view-draft (draft)
  "What the open DRAFT is now, all of it at one moment. The caller holds it
(CALL-WITH-HELD-DRAFT)."
  (let ((space (draft-parent draft)))
    (blackboard-protocol:update-sections
     (%space-board draft)
     (lambda (sections)
       (let* ((work (%work-in draft))
              (difference (%draft-difference draft sections work))
              (changes (remove-if-not (lambda (entry) (%candidate-p space (drafted-name entry)))
                                      difference))
              (follows (remove-if-not (lambda (entry)
                                        (section-derived-by space (drafted-name entry)))
                                      difference)))
         (dolist (change changes)
           (let ((metadata (drafted-metadata change)))
             (setf (drafted-rests change) (%rests-in-draft draft (%rests-on metadata))
                   (drafted-grounds change)
                   (loop for field in '(:from :support)
                         for references = (%in-terms-of-space draft (getf metadata field)
                                                              changes follows)
                         when references
                           append (list field references)))))
         (make-draft-view
          :seen (reduce #'max work :key (lambda (change) (getf change :event)) :initial-value 0)
          :base (%draft-base draft)
          :changes changes
          :follows follows
          :terms (loop for entry in follows
                       for name = (drafted-name entry)
                       collect (cons name (%in-terms-of-space draft (list (list name nil))
                                                              changes follows)))
          :calls (blackboard-protocol:read-section sections *intended-key*)
          :lessons (%draft-lessons draft sections)))))))

(defun %plain-change (entry)
  "The DRAFTED ENTRY as (:WRITE NAME VALUE) or (:REMOVE NAME)."
  (if (eq :write (drafted-kind entry))
      (list :write (drafted-name entry) (drafted-value entry))
      (list :remove (drafted-name entry))))

(defun %view-writers (view)
  "A function from a change to who wrote it in the draft."
  (lambda (change)
    (drafted-writers (find (second change) (view-changes view)
                           :key #'drafted-name :test #'string=))))

;;; Has the space moved under it?

(defun %version-of (name versions)
  (assoc (%section-keyword name) versions))

(defun %moved-p (view version)
  "Was the section of VERSION (%READ-VERSIONS) of the space written or removed since the base
of VIEW? One that was not there then and is not there now has not moved."
  (destructuring-bind (key value event bound) version
    (declare (ignore value))
    (let ((from (assoc (%lower key) (view-base view) :test #'string=)))
      (not (or (eql event (third from))
               (and (null from) (not bound)))))))

(defun %draft-joins-p (space entry)
  "Does the merge rule of its section put the DRAFTED ENTRY together with what is there now?
Only when all it does in the draft is to add: a rule that joins would bring back what was
taken out, and one for which the same twice is not the same would add it again."
  (let ((rule (%section-rule (find-section space (drafted-name entry)))))
    (and rule
         (eq :write (drafted-kind entry))
         (%same-value-p (funcall rule (drafted-was entry) (drafted-value entry))
                        (drafted-value entry)))))

(defun %overtaken-p (space view entry versions)
  "Would the DRAFTED ENTRY undo what happened in SPACE since the base of VIEW?"
  (let ((version (%version-of (drafted-name entry) versions)))
    (and (%moved-p view version)
         (%behind-p (%plain-change entry) version (%draft-joins-p space entry)))))

(defun %with-origins (space names)
  "NAMES, and of each derived section among them what it was made from in SPACE, all the way."
  (let ((found '()))
    (labels ((walk (name)
               (unless (member name found :test #'string=)
                 (push name found)
                 (when (section-derived-by space name)
                   (loop for (on) in (%rests-on (%entry-metadata space name))
                         do (walk on))))))
      (mapc #'walk names)
      found)))

(defun %all-rests (space view)
  "The names of what the changes of VIEW rest on. A derived section may not have been derived
again in SPACE yet: what that was made from there is among them."
  (%with-origins space (loop for entry in (view-changes view)
                             append (drafted-rests entry))))

(defun %draft-versions (space board view)
  "The versions (%READ-VERSIONS) in SPACE of all that accepting VIEW looks at."
  (%result-versions space board (%view-writers view) (mapcar #'%plain-change (view-changes view))
                    (%all-rests space view)))

(defun %behind-names (space view versions)
  "The names of the sections of SPACE because of which VIEW cannot be accepted: those it
would undo a change of, and those it rests on that changed."
  (let ((changes (view-changes view)))
    (sort (append
           (loop for entry in changes
                 when (%overtaken-p space view entry versions)
                   collect (drafted-name entry))
           (loop for name in (%all-rests space view)
                 for version = (%version-of name versions)
                 ;; one it changes itself goes by the rule above
                 when (and version
                           (not (find name changes :key #'drafted-name :test #'string=))
                           (%moved-p view version))
                   collect name))
          #'string<)))

(defun %space-seen (space member view versions)
  "A number for the state of SPACE as far as VIEW is about it and MEMBER may read it: the
versions of the sections it changes, of those that these rest on or are checked against
(VERSIONS), of what follows and of what that is made from. A write to one of them gives
another number. One to a section MEMBER may not read does not, unless a section they may read
comes out otherwise; and it is a hash, because the number of an event would tell how many
others there were."
  (let ((names (remove-duplicates
                (append (mapcar (lambda (version) (%lower (first version))) versions)
                        (%with-origins space (mapcar #'drafted-name (view-follows view))))
                :test #'string=)))
    (parse-integer (%value-hash (loop for name in (sort names #'string<)
                                      when (section-readable-p space member name)
                                        collect (list name (section-version space name))))
                   :end 12 :radix 16)))

;;; For the gate

(defun %one-with (space name)
  "The person the member NAME of SPACE is the assistant of, or NAME: the two are one where it
matters whose a draft is."
  (let ((member (find-member space name)))
    (or (and member (assistant-for member)) name)))

(defun %accepting-facts (space member resource arguments)
  "For the gate, when RESOURCE is the record of an open draft: is it expired; has MEMBER, or
who is one with MEMBER, opened it or written in it; and does it change sections MEMBER may
not read? The last is no reason not to turn it down or to send it back, which ARGUMENTS say
with :REJECT and :RETURN. Nothing for a thread that works in a draft: no lock of its space
may be taken there, and the layer of the draft refuses."
  (let ((record (and (%prefix-p "space/draft/" resource)
                     (space-open-p space)
                     (not (%acting-draft))
                     (find resource (remove-if-not #'%live-record-p (%draft-records space))
                           :key (lambda (record) (%draft-name (getf record :id)))
                           :test #'string=))))
    (when record
      (let ((expired-p (eq :expired (%draft-state space record)))
            (one (%one-with space (%member-name member))))
        (multiple-value-bind (writers changes)
            (call-with-held-draft
             space (getf record :id)
             (lambda (draft)
               (values (loop for change in (%work-in draft)
                             for author = (getf (getf change :metadata) :author)
                             when author
                               collect author)
                       (view-changes (%view-draft draft)))))
          (append (and expired-p '(("draft-expired")))
                  (and (member one (cons (getf record :by) writers)
                               :key (lambda (name) (%one-with space name)) :test #'string=)
                       '(("own-draft")))
                  (and (not (or (getf arguments :reject) (getf arguments :return)))
                       (notevery (lambda (change)
                                   (section-readable-p space member (drafted-name change)))
                                 changes)
                       '(("unreadable-changes")))))))))

;;; Which of its calls come from the draft? An expert looks at what the draft started from
;;; too, and makes the calls that it makes in the space.

(defun %expert-inputs (draft name)
  "What makes the expert NAME of DRAFT run, and what it has learned: a list of (SECTION .
INPUTS), INPUTS the same of the expert that derives SECTION. NIL when NAME is no expert, or
when it is not known. Not to be called in an update of the board."
  (let ((expert (find name (space-experts draft) :key #'expert-entry-name :test #'string=))
        (watched (loop for (id . owner) in (%space-watcher-owners draft)
                       when (string= owner name)
                         collect (let ((watcher (blackboard-protocol:get-watcher
                                                 (%space-board draft) id)))
                                   (and watcher
                                        (blackboard-protocol:watcher-requires watcher))))))
    ;; at an impasse it is given the impasse too
    (when (and expert watched (notany #'null watched) (not (expert-entry-on-impasse expert)))
      (cons (list (%learned-name name))
            (loop for section in (remove-duplicates (mapcar #'%lower (reduce #'append watched))
                                                    :test #'string=)
                  for by = (section-derived-by draft section)
                  collect (cons section (and by (%expert-inputs draft by))))))))

(defun %as-in-base-p (draft sections inputs)
  "Did nothing that was changed in DRAFT lead to INPUTS (%EXPERT-INPUTS)? Each of them is as
in what the draft started from, or is derived from such. SECTIONS is an update of its board."
  (let ((changed (mapcar #'drafted-name (%draft-difference draft sections (%work-in draft)))))
    (labels ((as-in-base-p (inputs)
               (loop for (name . origins) in inputs
                     always (and (%copied-p draft name)
                                 (or (not (member name changed :test #'string=))
                                     ;; the space may not have derived it yet
                                     (and origins (as-in-base-p origins)))))))
      (as-in-base-p inputs))))

(defun %calls-not-made (space calls)
  "The intended CALLS of a draft of SPACE without those that are no news: the expert was given
what it was given in SPACE, and the record of SPACE has the same call of the same expert,
which did not fail. Any other one stays: it may come from the draft."
  (let ((made (and (some (lambda (call) (stringp (getf call :as-in-space))) calls)
                   (remove-if #'tool-call-error (space-tool-calls space)))))
    (remove-if (lambda (call)
                 (find-if (lambda (one)
                            (and (equal (getf call :as-in-space) (%tool-call-arguments-hash one))
                                 (string= (getf call :tool) (tool-call-tool one))
                                 (string= (getf call :by) (tool-call-author one))))
                          made))
               calls)))

;;; What a member is shown

(defun %shown-change (entry)
  (let ((metadata (drafted-metadata entry))
        (name (drafted-name entry)))
    (append (list :key name :kind (drafted-kind entry))
            (and (eq :write (drafted-kind entry)) (list :value (drafted-value entry)))
            (if (drafted-new-p entry) (list :new t) (list :was (drafted-was entry)))
            (list :by (getf metadata :author))
            (and (member name (getf metadata :asked) :test #'equal) (list :asked t))
            (and (drafted-lost-p entry) (list :lost t)))))

(defun %shown-intended (space member calls)
  "The intended CALLS for MEMBER: of somebody else's the arguments only when MEMBER may read
space/intended in SPACE."
  (let ((all-p (section-readable-p space member (%lower *intended-key*))))
    (loop for call in calls
          for (arguments . shown) = (let ((shown (copy-list call)))
                                      (remf shown :arguments)
                                      (remf shown :run)
                                      ;; it has a hash of the arguments
                                      (when (remf shown :as-in-space)
                                        (setf shown (append shown (list :as-in-space t))))
                                      (cons (getf call :arguments) shown))
          collect (if (or all-p (string= (%member-name member) (getf call :by)))
                      (append shown (list :arguments (%arrays-from-journal arguments)))
                      shown))))

(defun draft-changes (space member id)
  "What the draft ID of SPACE would change there, as MEMBER may see it, a plist. MEMBER has
opened it or needs the action read on space/draft/<n>.

  :ID, :TITLE, :BY, :STATE, :NOTE, :ASKED-FOR, :EXPERTS  as SPACE-DRAFTS has them
  :SEEN      the number of the last event in the draft: the state that is shown here, for
             ACCEPT-DRAFT
  :SPACE-SEEN  another number when a section of SPACE changed that the draft changes, that
             its changes rest on, that follows or that what follows is made from, and that
             MEMBER may read: for ACCEPT-DRAFT by MEMBER too. It is a number for MEMBER only,
             and not that of an event
  :CHANGES   the sections that are not what they were when the draft was opened, a list of
             plists: :KEY, :KIND (:WRITE or :REMOVE), :VALUE, :WAS or :NEW, :BY (who wrote
             it in the draft), :ASKED when the policy asks about that write: nobody was
             asked in the draft, who accepts it will be; and :LOST when the journal hid a
             secret in it and the draft was closed since: it has to be written again. A
             model's answer to something else than before is one too when it is the same
  :FOLLOWS   the same for derived sections: what the experts make of it. They are not
             brought back, the space derives its own
  :HIDDEN    how many changed sections MEMBER may not read
  :MOVED     the names of the sections that changed in SPACE since the draft was opened or
             brought up to date
  :BEHIND    those because of which it cannot be accepted before REFRESH-DRAFT
  :HIDDEN-BEHIND  how many more there are that MEMBER may not read
  :INTENDED  the calls that did not run: :ID, :TOOL, :BY, :AT, and :ARGUMENTS when MEMBER
             made the call or may read space/intended. :AS-IN-SPACE is true when nothing
             that the draft changed led an expert to it. One of those that SPACE has made
             is left out
  :LESSONS   the numbers of the lessons that are in force in the draft and not in SPACE: what
             :FOLLOWS shows may come out otherwise there
  :COST      what the models used in it: :TURNS, the tokens of their :INPUT and :OUTPUT, and
             of how many turns that is :UNKNOWN. When MEMBER may not read all that the turns
             were given and answered in, :TURNS and :HIDDEN"
  (let* ((board (%require-open space))
         (record (%live-record space id)))
    (%require-draft space member record :read)
    (let ((state (%draft-state space record)))
      (multiple-value-bind (view moved draft cost)
          (call-with-held-draft
           space id
           (lambda (draft)
             (values (%view-draft draft) (%moved-sections space draft) draft
                     (multiple-value-list (%cost draft)))))
        ;; with no lock held: it calls merge rules
        (let* ((versions (%draft-versions space board view))
               (behind (%behind-names space view versions)))
          (labels ((readable-p (name)
                     (section-readable-p space member name))
                   (shown (entries)
                     (loop for entry in entries
                           when (readable-p (drafted-name entry))
                             collect (%shown-change entry))))
            (list :id id
                  :title (getf record :title)
                  :by (getf record :by)
                  :state state
                  :note (getf record :note)
                  :asked-for (getf record :asked-for)
                  :seen (view-seen view)
                  :space-seen (%space-seen space member view versions)
                  :changes (shown (view-changes view))
                  :follows (shown (view-follows view))
                  :hidden (count-if-not #'readable-p (view-changes view) :key #'drafted-name)
                  :moved (remove-if-not #'readable-p moved)
                  :behind (remove-if-not #'readable-p behind)
                  :hidden-behind (count-if-not #'readable-p behind)
                  :intended (%shown-intended draft member
                                             (%calls-not-made space (view-calls view)))
                  :experts (getf record :experts)
                  :lessons (sort (loop for (nil . lessons) in (view-lessons view)
                                       append (mapcar (lambda (lesson) (getf lesson :id))
                                                      lessons))
                                 #'<)
                  :cost (%shown-cost space member (first cost) (second cost)))))))))
