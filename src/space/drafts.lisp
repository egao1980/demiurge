(in-package #:demiurge/space)

;;; Drafts (docs/DRAFTS.md, sections 3 to 5): a draft is a space of its own, made from
;;; the manifest entries of its parent, with a board and a journal in
;;; <space>/drafts/<n>/. The parent has the record space/draft/<n> and nothing else of it.
;;;
;;; Locks: the parent before the draft, never the other way round. What the gate of a
;;; draft asks of the parent needs the lock of its policy only.

(defparameter *draft-key* :space/draft
  "The instance's list of the drafts that are open. Declaring it turns them on.")

(defparameter *base-key* :space/base
  "In a draft: which event of the parent wrote each section it started from.")

(defparameter *intended-key* :space/intended
  "In a draft: the calls that did not run, because they have an effect.")

(defun %draft-name (id)
  (format nil "space/draft/~a" id))

(defun %draft-section-p (name)
  "Is NAME the list of the drafts or the record of one?"
  (or (string= name (%lower *draft-key*))
      (%prefix-p "space/draft/" name)))

(defun %draft-error (space id control &rest arguments)
  (error 'draft-error :space space :id id :reason (apply #'format nil control arguments)))

;;; What the gate asks

(defparameter *draft-actions* '("read" "write" "call" "work")
  "The actions there are in a draft. Any other one is refused: it may have an effect.")

(defun %acting-draft ()
  "The draft this thread works in, for a member or as an expert, or NIL."
  (loop for (space) in *writers*
        when (draft-parent space)
          return space))

(defun %draft-at-work (space)
  "The draft whose limits hold for a request on SPACE: the one this thread works in,
whatever it reaches for; else SPACE when it is a draft; else NIL."
  (or (%acting-draft)
      (and (draft-parent space) space)))

(defun %admitted-p (space id opener member action)
  "May MEMBER do ACTION, read or work, in the draft ID of SPACE, without asking anybody?
Its opener may, the person whose assistant opened it, and the experts, which are at home in
it."
  (let* ((name (%member-name member))
         (object (find-member space name))
         (author (find-member space opener)))
    (or (string= name opener)
        (equal name (and author (assistant-for author)))
        (and object (eq :expert (member-kind object)))
        (eq :permit (policy-protocol:decision-effect
                     (%plain-request space name action (%draft-name id)))))))

(defun %draft-facts (space draft member action effects)
  "The facts for the layer of a draft, about a request on SPACE while DRAFT is at work."
  (append (and (%without-effects-p effects) '(("without-effects")))
          (and (member action *draft-actions* :test #'string=) '(("draft-action")))
          (and (if (eq space draft)
                   (%admitted-p (draft-parent draft) (draft-id draft) (%draft-opener draft)
                                member (if (string= action "read") "read" "work"))
                   ;; out of the draft there is only something to see
                   (string= action "read"))
               '(("in-reach")))))

(defun %without-effects-p (effects)
  (let ((effects (if (listp effects) effects (list effects))))
    (and effects (subsetp effects '(:pure :reads)))))

(defun %stay-in-draft (space action &optional (resource (space-name space)))
  "Refuse ACTION on SPACE when this thread works in a draft of it or of another space.
Called before a lock of SPACE is taken: closing SPACE holds that and waits for who works
in its drafts."
  (let ((draft (%acting-draft)))
    (when (and draft (not (eq draft space)))
      (require-space-permission space (or (space-acting-member draft) *nobody*)
                                action resource))))

(defun %asked-writes (space member changes)
  "The names of CHANGES that the policy asks about, when SPACE is a draft: nobody is
asked in it, and who accepts it is."
  (and (draft-parent space)
       (loop for change in changes
             for name = (%change-name change)
             when (eq :ask (policy-protocol:decision-effect
                            (space-request space member :write name)))
               collect name)))

(defun %note-intended (space member tool arguments)
  "The call of TOOL of SPACE was refused because this is a draft: keep it for who accepts.
One that the space forbids outside of a draft too was never going to run."
  (let* ((draft (%draft-at-work space))
         (board (%space-board draft)))
    (when (and board
               (not (eq :forbid (policy-protocol:decision-effect
                                 (%plain-request (or (draft-parent space) space)
                                                 member "call" tool)))))
      (let ((arguments (handler-case
                           (%arrays-for-journal (task-protocol:canonicalize-value arguments))
                         (task-protocol:task-serialization-error ()
                           (%arguments-text arguments)))))
        (%as-instance (draft)
          (blackboard-protocol:update-sections
           board
           (lambda (sections)
             (let ((calls (blackboard-protocol:read-section sections *intended-key*)))
               (blackboard-protocol:write-section
                sections *intended-key*
                (append calls
                        (list (list :id (1+ (length calls))
                                    :tool tool
                                    :by (%member-name member)
                                    :arguments arguments
                                    :at (get-universal-time)))))))))))))

;;; The records

(defun %draft-records (space)
  "The records of drafts on the board of SPACE, oldest first."
  (let ((board (%space-board space)))
    (sort (loop for key in (blackboard-protocol:list-sections board)
                when (%prefix-p "space/draft/" (string key))
                  collect (blackboard-protocol:read-section board key))
          #'< :key (lambda (record) (getf record :id)))))

(defun %live-record-p (record)
  (member (getf record :state) '(:open :ready)))

(defun %live-record (space id)
  "The record of the draft ID of SPACE, which somebody can work in."
  (or (find-if (lambda (record) (and (eql id (getf record :id)) (%live-record-p record)))
               (%draft-records space))
      (error 'draft-not-open :space space :id id :reason "it is not open")))

(defun %write-draft-record (space id record)
  "Write RECORD for the draft ID, or take its record away when RECORD is NIL, with the list
of the open ones, as one update."
  (let* ((others (remove id (%draft-records space) :key (lambda (other) (getf other :id))))
         (names (loop for other in (if record
                                       (sort (cons record others) #'<
                                             :key (lambda (other) (getf other :id)))
                                       others)
                      when (%live-record-p other)
                        collect (%draft-name (getf other :id))))
         (key (%section-keyword (%draft-name id))))
    (blackboard-protocol:update-sections
     (%space-board space)
     (lambda (sections)
       (if record
           (blackboard-protocol:write-section sections key record)
           (blackboard-protocol:remove-section sections key))
       (if names
           (blackboard-protocol:write-section sections *draft-key* names)
           (blackboard-protocol:remove-section sections *draft-key*))))
    record))

(defun %limit (space name)
  (getf (%space-draft-limits space) name))

(defun %opening-facts (space member)
  "For the gate: has MEMBER as many drafts of SPACE as one may have?"
  (and (space-open-p space)
       (<= (%limit space :open)
           (count-if (lambda (record)
                       (and (%live-record-p record)
                            (string= (%member-name member) (getf record :by))))
                     (%draft-records space)))
       '(("drafts-full"))))

(defun %accepting-facts (space resource)
  "For the gate: has the draft whose record RESOURCE is expired?"
  (let ((record (and (%prefix-p "space/draft/" resource)
                     (space-open-p space)
                     (find resource (remove-if-not #'%live-record-p (%draft-records space))
                           :key (lambda (record) (%draft-name (getf record :id)))
                           :test #'string=))))
    (and record (eq :expired (%draft-state space record)) '(("draft-expired")))))

;;; What it starts from

(defun %copied-p (space name)
  "Does a draft of SPACE get the section NAME: what members write, the control board, the
prompt of the assistant, and what is in force of what was learned. The rest is the
instance's."
  (cond ((%prefix-p "approval/" name) nil)
        ((%prefix-p "space/" name)
         (or (%prefix-p "space/learned/" name)
             (and (find-section space name)
                  (not (member name '("space/impasse" "space/lesson" "space/draft")
                               :test #'string=)))))
        (t (not (%chronicle-owner name)))))

(defun %candidate-p (space name)
  "Is the section NAME one that a draft can bring back: no derived one, and none of the
instance's?"
  (and (%copied-p space name)
       (not (%prefix-p "space/learned/" name))
       (not (section-derived-by space name))))

(defun %copied-names (space sections)
  (loop for key in (blackboard-protocol:list-sections sections)
        for name = (string-downcase (string key))
        when (%copied-p space name)
          collect name))

(defun %sections-to-copy (space)
  "What a draft of SPACE starts from, all read at one moment: a list of (NAME VALUE EVENT)."
  (let ((board (%space-board space)))
    (blackboard-protocol:update-sections
     board
     (lambda (sections)
       (loop for name in (%copied-names space sections)
             for key = (%section-keyword name)
             collect (list name
                           (blackboard-protocol:read-section sections key)
                           (values (blackboard-journal:section-last-event board key))))))))

(defun %begin-draft (draft board)
  "Give the new DRAFT what it starts from, as the first update of its journal; of one
that was there, read it from that."
  (let ((seed (shiftf (%draft-seed draft) nil)))
    (cond
      (seed
       (setf (%draft-base draft) (rest seed))
       (%as-instance (draft)
         (blackboard-protocol:update-sections
          board
          (lambda (sections)
            (loop for (name value) in (rest seed)
                  do (blackboard-protocol:write-section sections (%section-keyword name) value))
            (blackboard-protocol:write-section
             sections *base-key*
             (list :from (loop for (name nil event) in (rest seed)
                               collect (list name event))))))))
      (t
       (let* ((changes (blackboard-journal:section-changes board))
              (first (loop for change in changes
                           while (eql (getf change :event) (getf (first changes) :event))
                           collect change))
              (base (find *base-key* first :key (lambda (change) (getf change :key)))))
         (unless base
           (%draft-error (draft-parent draft) (draft-id draft)
                         "its journal does not say what it started from"))
         (setf (%draft-base draft)
               (loop for (name event) in (getf (getf base :value) :from)
                     collect (list name
                                   (getf (find (%section-keyword name) first
                                               :key (lambda (change) (getf change :key)))
                                         :value)
                                   event))))))))

(defparameter *draft-expert-kinds* '(:function :rules :constraints :optimize)
  "The kinds of experts that run in a draft. The others ask a model: they cost.")

(defun %starts-p (space expert)
  (or (null (draft-parent space))
      (and (member (expert-entry-kind expert) *draft-expert-kinds*) t)))

;;; Directories. What is removed is a journal under <space>/drafts/<n>/ and then that
;;; directory, when it is empty: never a tree, and nothing behind a link.

(defun %draft-path (id)
  (check-type id (integer 1))
  (format nil "drafts/~d/" id))

(defun %draft-directory (space id)
  (merge-pathnames (%draft-path id) (space-directory space)))

(defun %own-directory-p (space path)
  "Is PATH, which is relative to the directory of SPACE, a directory there, with no link on
the way to it?"
  (let ((home (uiop:truename* (space-directory space)))
        (there (uiop:truename* (merge-pathnames path (space-directory space)))))
    (and home there
         (equal (uiop:native-namestring there)
                (uiop:native-namestring (merge-pathnames path home))))))

(defun %own-draft-directory-p (space id)
  (and (%own-directory-p space "drafts/")
       (%own-directory-p space (%draft-path id))))

(defun %draft-journal-p (space id)
  (and (%own-draft-directory-p space id)
       (uiop:file-exists-p (merge-pathnames *journal-file-name* (%draft-directory space id)))
       t))

(defun %delete-draft-directory (space id)
  "Remove the directory of the draft ID of SPACE. One with a file that is no draft's stays."
  (when (%own-draft-directory-p space id)
    (let ((directory (%draft-directory space id)))
      (flet ((attempt (function path)
               (handler-case (funcall function path)
                 (error () nil))))
        (dolist (suffix '("" "-wal" "-shm" "-journal"))
          (attempt #'delete-file
                   (merge-pathnames (concatenate 'string *journal-file-name* suffix)
                                    directory)))
        (attempt #'uiop:delete-empty-directory directory)))))

(defun %draft-directories (space)
  "The numbers that are directories under <space>/drafts/."
  (and (%own-directory-p space "drafts/")
       (loop for directory in (uiop:subdirectories
                               (merge-pathnames "drafts/" (space-directory space)))
             for name = (first (last (pathname-directory directory)))
             when (and (stringp name) (plusp (length name))
                       (every (lambda (character) (char<= #\0 character #\9)) name)
                       (char/= #\0 (char name 0)))
               collect (parse-integer name))))

(defun %make-drafts-directory (space id)
  "The directory of the new draft ID of SPACE."
  (flet ((make (path)
           (ensure-directories-exist (merge-pathnames path (space-directory space)))
           (unless (%own-directory-p space path)
             (%draft-error space id "~a in the directory of the space is a link" path))))
    (make "drafts/")
    (make (%draft-path id))))

;;; A draft as a space

(defun %make-draft (space id opener)
  (make-instance 'space
                 :name (format nil "~a/drafts/~d" (space-name space) id)
                 :description (space-description space)
                 :directory (%draft-directory space id)
                 :members (space-members space)
                 :sections (space-sections space)
                 :checkers (space-checkers space)
                 :experts (space-experts space)
                 :expert-members (%space-expert-members space)
                 :assistants
                 (%space-assistants space)
                 :harnesses (space-harnesses space)
                 :tools (space-tools space)
                 :apps (space-apps space)
                 :policy-rules (space-policy-rules space)
                 :operator-policy (%space-operator-policy space)
                 :parent space
                 :draft-id id
                 :draft-opener opener))

(defun %draft-object (space id)
  (cdr (assoc id (%space-draft-objects space))))

(defun %open-draft-space (draft)
  "OPEN-SPACE for a draft: only while its space is open and has it. It closes with that."
  (let ((space (draft-parent draft))
        (id (draft-id draft)))
    (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
      (%require-open space)
      (bordeaux-threads-2:with-recursive-lock-held ((%space-lock draft))
        (unless (space-open-p draft)
          (unless (%draft-seed draft)
            (%live-record space id)
            (unless (and (eq draft (%draft-object space id)) (%draft-journal-p space id))
              (error 'draft-not-open :space space :id id :reason "its journal is not there")))
          (%open draft)
          (call-at-close space (list :draft id) (lambda () (close-space draft)))))))
  draft)

(defun draft-space (space id)
  "The draft ID of SPACE, open: a space, in which members work and experts run as in any
other (SPACE-READ, SPACE-WRITE, RUN-SPACE). It is in no registry, and closes when SPACE
does; CLOSE-SPACE closes it earlier and keeps it. A draft that was closed, is decided or
never was signals DRAFT-NOT-OPEN. No gate is asked here: each request in the draft is."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (%require-open space)
    (let ((record (%live-record space id)))
      (unless (%draft-object space id)
        (push (cons id (%make-draft space id (getf record :by)))
              (%space-draft-objects space)))
      (open-space (%draft-object space id)))))

(defun call-with-held-draft (space id function)
  "Call FUNCTION with the draft ID of SPACE while nobody closes it."
  (let ((draft (draft-space space id)))
    (bordeaux-threads-2:with-recursive-lock-held ((%space-lock draft))
      (%require-open draft)
      (funcall function draft))))

;;; What happened in it

(defun %work-in (draft)
  "The changes of the open DRAFT that members and experts made, and its intended calls,
oldest first."
  (remove-if-not (lambda (change)
                   (or (getf (getf change :metadata) :author)
                       (eq *intended-key* (getf change :key))))
                 (space-changes draft)))

(defun %last-work (draft)
  "The number of the last event of DRAFT that is somebody's work, or 0. What the instance
writes when it opens the draft is none."
  (reduce #'max (%work-in draft) :key (lambda (change) (getf change :event)) :initial-value 0))

(defun %expired-p (space record)
  "Has nobody worked in the draft of RECORD for as long as the limit says?"
  (flet ((old-p (time)
           (< (* 86400 (%limit space :days)) (- (get-universal-time) time))))
    (and (old-p (getf record :opened))
         (call-with-held-draft
          space (getf record :id)
          (lambda (draft)
            (old-p (reduce #'max (%work-in draft)
                           :key (lambda (change) (or (getf change :time) 0))
                           :initial-value (getf record :opened))))))))

(defun %draft-state (space record)
  "The state of RECORD now. A draft that is ready is open again when somebody worked in it
since: that is seen here and not written, a write in a draft writes nothing in its space."
  (handler-case
      (cond ((not (%live-record-p record)) (getf record :state))
            ((%expired-p space record) :expired)
            ((and (eq :ready (getf record :state))
                  (call-with-held-draft
                   space (getf record :id)
                   (lambda (draft) (/= (getf record :seen) (%last-work draft)))))
             :open)
            (t (getf record :state)))
    (draft-error () (getf record :state))))

(defun %shown-draft (space record)
  (let ((record (copy-list record)))
    (setf (getf record :state) (%draft-state space record))
    record))

(defun space-drafts (space &key state)
  "The drafts of SPACE, oldest first, a list of plists; those in STATE, when given:

  :ID      its number
  :TITLE   what it is for
  :BY      the member who opened it
  :STATE   :OPEN; :READY, its author says it can be looked at; :EXPIRED, nobody worked in
           it for too long, and it is thrown away when a draft or the space is opened
  :OPENED  when, a universal time
  :NOTE    of one that is ready: what it does, and why
  :SEEN    of one that was said to be ready: the number of its last event then

It asks no gate: who shows this to a member does."
  (%require-open space)
  (loop for record in (%draft-records space)
        for shown = (%shown-draft space record)
        when (or (null state) (eq state (getf shown :state)))
          collect shown))

;;; Open, say it is ready, close

(defun %drop-draft (space id)
  "The draft ID of SPACE is over: its space closes, its directory goes. Its record is the
caller's."
  (let ((draft (%draft-object space id)))
    (when draft
      (close-space draft)))
  (call-at-close space (list :draft id) nil)
  (setf (%space-draft-objects space)
        (remove id (%space-draft-objects space) :key #'car))
  (%delete-draft-directory space id))

(defun %tidy-drafts (space)
  "Throw away the drafts of SPACE that are expired, the records whose journal is gone, and
the directories with no record: opening one was broken off."
  (when (and (space-directory space) (null (draft-parent space)) (find-section space *draft-key*))
    (flet ((throw-away (id)
             ;; the record first: a directory without one is removed the next time
             (%as-instance (space)
               (%write-draft-record space id nil))
             (%drop-draft space id)))
      (dolist (record (remove-if-not #'%live-record-p (%draft-records space)))
        (handler-case
            (when (or (not (%draft-journal-p space (getf record :id)))
                      (%expired-p space record))
              (throw-away (getf record :id)))
          (error (condition)
            (warn "Draft ~a of ~a was not looked at: ~a"
                  (getf record :id) (space-name space) condition))))
      (dolist (id (set-difference (%draft-directories space)
                                  (loop for record in (%draft-records space)
                                        when (%live-record-p record)
                                          collect (getf record :id))))
        (%delete-draft-directory space id)))))

(defun %next-draft-id (space)
  "A number no draft of SPACE ever had."
  (loop for id from (1+ (reduce #'max (%draft-records space)
                                :key (lambda (record) (getf record :id)) :initial-value 0))
        unless (or (%current-event space (%draft-name id))
                   (probe-file (%draft-directory space id)))
          return id))

(defun %text-p (value)
  (and (stringp value) (string/= "" (string-trim '(#\Space #\Tab #\Newline #\Return) value))))

(defun open-draft (space member &key title)
  "Open a draft of SPACE as MEMBER, who needs the action open on space/draft. TITLE, a text,
says what it is for. Returns its number, for DRAFT-SPACE.

The draft starts with the sections of SPACE as they are at this moment. Nothing that
happens in it changes SPACE, where only the record space/draft/<n> is written. In it no
tool runs that declares an effect, or declares nothing, and no expert that asks a model.

A member with as many open drafts as the limit says is refused. SPACE has to declare the
section space/draft; an anonymous space and a draft have no drafts: DRAFT-ERROR."
  (cond ((space-anonymous-p space) (%draft-error space nil "an anonymous space has none"))
        ((draft-parent space) (%draft-error space nil "there is no draft of a draft"))
        ((not (find-section space *draft-key*))
         (%draft-error space nil "the space does not declare the section ~a" (%lower *draft-key*)))
        ((not (%text-p title)) (%draft-error space nil "its title is no text")))
  (%stay-in-draft space :open)
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (%require-open space)
    (%tidy-drafts space)
    (require-space-permission space member :open (%lower *draft-key*)
                                                 :arguments (list :title title))
    (let* ((id (%next-draft-id space))
           (name (%member-name member))
           (draft (%make-draft space id name))
           (opened nil))
      (%make-drafts-directory space id)
      (unwind-protect
           (progn
             (setf (%draft-seed draft) (cons :seed (%sections-to-copy space)))
             (push (cons id draft) (%space-draft-objects space))
             (open-space draft)
             (%call-as space :decided member
                       (lambda ()
                         (%write-draft-record space id
                                              (list :id id :title title :by name :state :open
                                                    :opened (get-universal-time)))))
             (setf opened t))
        (unless opened
          (%drop-draft space id)))
      id)))

(defun %require-draft (space member record action)
  "MEMBER may do ACTION, read or work, in the draft of RECORD."
  (let ((id (getf record :id)))
    (unless (%admitted-p space id (getf record :by) member (%lower action))
      (require-space-permission space member action (%draft-name id)))))

(defun ready-draft (space member id note)
  "Say as MEMBER that the draft ID of SPACE can be looked at. NOTE, a text, says what it
does, and why. MEMBER has opened it or needs the action work on space/draft/<n>. The next
work in it makes it :OPEN again. Returns its plist, as SPACE-DRAFTS does."
  (%stay-in-draft space :work (%draft-name id))
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (%require-open space)
    (let ((record (%live-record space id)))
      (%require-draft space member record :work)
      (unless (%text-p note)
        (%draft-error space id "it needs a sentence on what it does, and why"))
      (let ((ready (list :id id :title (getf record :title) :by (getf record :by)
                         :state :ready :opened (getf record :opened) :note note
                         :seen (call-with-held-draft space id #'%last-work))))
        (%call-as space :decided member
                  (lambda () (%write-draft-record space id ready)))
        (%shown-draft space ready)))))

(defun close-draft (space member id)
  "Throw the draft ID of SPACE away as MEMBER, who has opened it or needs the action work on
space/draft/<n>. Its record and its directory go, the history of SPACE has the line.
Returns ID."
  (%stay-in-draft space :work (%draft-name id))
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (%require-open space)
    (%require-draft space member (%live-record space id) :work)
    (%call-as space :decided member
              (lambda () (%write-draft-record space id nil)))
    (%drop-draft space id)
    id))

;;; The difference

(defun %same-value-p (one other)
  "Are ONE and OTHER the same value? What was read from a journal is a copy."
  (or (equal one other)
      (and (not (stringp one)) (not (numberp one))
           (string= (%value-hash one) (%value-hash other)))))

(defun %draft-difference (draft)
  "Where the board of DRAFT differs from what it started from: entries (NAME KIND VALUE WAS
NEW-P), by name."
  (let* ((board (%space-board draft))
         (base (%draft-base draft))
         (now (blackboard-protocol:update-sections
               board
               (lambda (sections)
                 (loop for name in (%copied-names draft sections)
                       collect (list name (blackboard-protocol:read-section
                                           sections (%section-keyword name))))))))
    (sort (append
           (loop for (name value) in now
                 for was = (assoc name base :test #'string=)
                 unless (and was (%same-value-p value (second was)))
                   collect (list name :write value (second was) (null was)))
           (loop for (name was) in base
                 unless (assoc name now :test #'string=)
                   collect (list name :remove nil was nil)))
          #'string< :key #'first)))

(defun %moved-sections (space draft)
  "The names of the sections of SPACE that were written or removed since DRAFT began."
  (let* ((board (%require-open space))
         (base (%draft-base draft))
         (names (union (mapcar #'first base) (%copied-names space board) :test #'string=)))
    (sort (loop for name in names
                unless (eql (%current-event space name)
                            (third (assoc name base :test #'string=)))
                  collect name)
          #'string<)))

(defun %shown-change (draft entry)
  (destructuring-bind (name kind value was new-p) entry
    (let ((metadata (%entry-metadata draft name)))
      (append (list :key name :kind kind)
              (and (eq :write kind) (list :value value))
              (if new-p (list :new t) (list :was was))
              (list :by (getf metadata :author))
              (and (member name (getf metadata :asked) :test #'equal) (list :asked t))))))

(defun %shown-intended (draft member)
  "The intended calls of DRAFT for MEMBER: of somebody else's the arguments only when MEMBER
may read the section they are in."
  (let ((all-p (section-readable-p draft member (%lower *intended-key*))))
    (loop for call in (blackboard-protocol:read-section (%space-board draft) *intended-key*)
          for (arguments . shown) = (let ((shown (copy-list call)))
                                      (remf shown :arguments)
                                      (cons (getf call :arguments) shown))
          collect (if (or all-p (string= (%member-name member) (getf call :by)))
                      (append shown (list :arguments (%arrays-from-journal arguments)))
                      shown))))

(defun draft-changes (space member id)
  "What the draft ID of SPACE would change there, as MEMBER may see it, a plist. MEMBER has
opened it or needs the action read on space/draft/<n>.

  :ID, :TITLE, :BY, :STATE, :NOTE  as SPACE-DRAFTS has them
  :SEEN      the number of the last event in the draft: the state that is shown here
  :CHANGES   the sections that are not what they were when the draft was opened, a list of
             plists: :KEY, :KIND (:WRITE or :REMOVE), :VALUE, :WAS or :NEW, :BY (who wrote
             it in the draft), and :ASKED when the policy asks about that write: nobody was
             asked in the draft, who accepts it will be
  :FOLLOWS   the same for derived sections: what the experts make of it. They are not
             brought back, the space derives its own
  :HIDDEN    how many changed sections MEMBER may not read
  :MOVED     the names of the sections that changed in SPACE since the draft was opened
  :INTENDED  the calls that did not run: :ID, :TOOL, :BY, :AT, and :ARGUMENTS when MEMBER
             made the call or may read space/intended"
  (%require-open space)
  (let ((record (%live-record space id)))
    (%require-draft space member record :read)
    (flet ((readable-p (name)
             (section-readable-p space member name)))
      (let ((state (%draft-state space record)))
        (call-with-held-draft
         space id
         (lambda (draft)
           (let* ((difference (%draft-difference draft))
                  (changes (remove-if-not (lambda (entry) (%candidate-p space (first entry)))
                                          difference))
                  (follows (remove-if-not (lambda (entry)
                                            (section-derived-by space (first entry)))
                                          difference)))
             (flet ((shown (entries)
                      (loop for entry in entries
                            when (readable-p (first entry))
                              collect (%shown-change draft entry))))
               (list :id id
                     :title (getf record :title)
                     :by (getf record :by)
                     :state state
                     :note (getf record :note)
                     :seen (%last-work draft)
                     :changes (shown changes)
                     :follows (shown follows)
                     :hidden (count-if-not #'readable-p changes :key #'first)
                     :moved (remove-if-not #'readable-p (%moved-sections space draft))
                     :intended (%shown-intended draft member))))))))))
