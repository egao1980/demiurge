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

(defun %drafted-key (id)
  "The section with what the decided draft ID changed."
  (format nil "space/drafted/~a" id))

(defun %draft-section-p (name)
  "Is NAME the list of the drafts or the record of one?"
  (or (string= name (%lower *draft-key*))
      (%prefix-p "space/draft/" name)))

(defun %draft-error (space id control &rest arguments)
  (error 'draft-error :space space :id id :reason (apply #'format nil control arguments)))

;;; What the gate asks

(defparameter *draft-actions* '("read" "write" "call" "work")
  "The actions there are in a draft, besides to ask an expert that was named for it. Any other
one is refused: it may have an effect.")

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

(defun %draft-facts (space draft member action resource effects)
  "The facts for the layer of a draft, about a request on SPACE while DRAFT is at work."
  (append (and (%without-effects-p effects) '(("without-effects")))
          (and (or (member action *draft-actions* :test #'string=)
                   ;; a write of its question and a read of its answer; the cost was decided
                   ;; when the draft was opened for it
                   (and (string= action "ask")
                        (member resource (%draft-experts draft) :test #'string-equal)))
               '(("draft-action")))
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

(defun %noted-before (draft calls call)
  "The one of CALLS that is CALL, a row for them of this thread's run of an expert, from an
earlier run for the same inputs, or NIL. A row of an older version does not say of which run
it is: it is the same when the inputs were there before DRAFT was opened, unless the expert
has run for others since."
  (destructuring-bind (&key by tool arguments run &allow-other-keys) call
    (loop for row in (reverse calls)
          for (its-run nth) = (getf row :run)
          when (string= by (getf row :by))
            do (cond ((and its-run (not (equal its-run (first run))))
                      (return nil))
                     ((and (string= tool (getf row :tool))
                           (%same-value-p arguments (getf row :arguments))
                           (if its-run
                               (eql nth (second run))
                               (<= (reduce #'max (%run-inputs *expert-run*))
                                   (%draft-replayed draft))))
                      (return row))))))

(defun %note-intended (space member tool arguments)
  "The call of TOOL of SPACE was refused because this is a draft: keep it for who accepts.
One that the space forbids outside of a draft too was never going to run. One an expert
makes for what the draft did not change has :AS-IN-SPACE, the hash of its arguments, or T
when they have none (%CALLS-NOT-MADE). One of an expert's function has :RUN, for which
inputs it is and the how manieth such call, and is kept once when that runs again."
  (let* ((draft (%draft-at-work space))
         (board (%space-board draft))
         (name (%member-name member)))
    (when (and board
               (not (eq :forbid (policy-protocol:decision-effect
                                 (%plain-request (or (draft-parent space) space)
                                                 member "call" tool)))))
      (multiple-value-bind (arguments hash)
          (handler-case
              (let ((canonical (task-protocol:canonicalize-value arguments)))
                (values (%arrays-for-journal canonical) (%value-hash canonical)))
            (task-protocol:task-serialization-error ()
              (values (%arguments-text arguments) t)))
        (let ((inputs (and (or (eq space draft) (eq space (draft-parent draft)))
                           (%expert-inputs draft name)))
              (run (and *expert-run* (eq draft (%run-space *expert-run*))
                        (list (%value-hash (list (%run-expert *expert-run*)
                                                 (%run-inputs *expert-run*)))
                              (%count-call (list :intended name tool
                                                 (if (stringp hash) hash arguments)))))))
          (%as-instance (draft)
            (blackboard-protocol:update-sections
             board
             (lambda (sections)
               (let* ((calls (blackboard-protocol:read-section sections *intended-key*))
                      (call (append (list :id (1+ (length calls))
                                          :tool tool
                                          :by name
                                          :arguments arguments
                                          :at (get-universal-time))
                                    (and run (list :run run))))
                      (before (and run (%noted-before draft calls call))))
                 (cond
                   ((null before)
                    (blackboard-protocol:write-section
                     sections *intended-key*
                     (append calls
                             (list (append call
                                           (and inputs
                                                (%as-in-base-p draft sections inputs)
                                                (list :as-in-space hash)))))))
                   ((null (getf before :run))
                    ;; now it is known of which run it is
                    (blackboard-protocol:write-section
                     sections *intended-key*
                     (substitute (append before (list :run run)) before calls
                                 :test #'eq)))))))))))))

;;; The records

(defun %draft-records (space)
  "The records of drafts on the board of SPACE, oldest first."
  (let ((board (%require-open space)))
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

(defun %draft-record-writer (space id record &optional drafted)
  "A function that writes, in an update of the board of SPACE, RECORD for the draft ID, or
takes its record away when RECORD is NIL, with the list of the open ones; and DRAFTED, what
a decided draft changed, which only DRAFT-RECORD shows."
  (let* ((others (remove id (%draft-records space) :key (lambda (other) (getf other :id))))
         (names (loop for other in (if record
                                       (sort (cons record others) #'<
                                             :key (lambda (other) (getf other :id)))
                                       others)
                      when (%live-record-p other)
                        collect (%draft-name (getf other :id))))
         (key (%section-keyword (%draft-name id))))
    (lambda (sections)
      (if record
          (blackboard-protocol:write-section sections key record)
          (blackboard-protocol:remove-section sections key))
      (when drafted
        (blackboard-protocol:write-section
         sections (%section-keyword (%drafted-key id)) drafted))
      (if names
          (blackboard-protocol:write-section sections *draft-key* names)
          (blackboard-protocol:remove-section sections *draft-key*)))))

(defun %write-draft-record (space id record &optional drafted)
  "What %DRAFT-RECORD-WRITER writes, as one update."
  (blackboard-protocol:update-sections
   (%space-board space) (%draft-record-writer space id record drafted))
  record)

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
  "What a draft of SPACE starts from, all read at one moment: a list of (NAME VALUE EVENT
ANSWERS), ANSWERS what an answer of a model is the answer to (ANSWER-GROUNDS), or NIL."
  (let ((board (%require-open space)))
    (blackboard-protocol:update-sections
     board
     (lambda (sections)
       (loop for name in (%copied-names space sections)
             for key = (%section-keyword name)
             for (event metadata) = (multiple-value-list
                                     (blackboard-journal:section-last-event board key))
             collect (list name
                           (blackboard-protocol:read-section sections key)
                           event
                           (getf (%own-metadata name metadata event) :answers)))))))

(defun %given-answers (entries)
  "For the metadata of an update that gives a draft ENTRIES of %SECTIONS-TO-COPY: which of
them are answers, and to what."
  (loop for (name nil nil answers) in entries
        when answers
          collect (list :entry name :answers answers)))

(defun %base-section (references values)
  "What space/base holds: REFERENCES, which event of the parent wrote each section, and
VALUES, (NAME VALUE) of those the board of the draft did not have like that at the time.
:NOTED says that the journal has of each write what it hid (%WRITE-METADATA)."
  (list :from references :values values :noted t))

(defun %begin-draft (draft board)
  "Give the new DRAFT what it starts from, as the first update of its journal; of one
that was there, read it from that, or from the last time it was brought up to date."
  (let ((seed (shiftf (%draft-seed draft) nil)))
    (cond
      (seed
       (setf (%draft-base draft) (rest seed)
             (%draft-noted-p draft) t
             (%draft-replayed draft) 0)
       (let* ((answers (%given-answers (rest seed)))
              (*grounds* (and answers (list t :each answers))))
         (%as-instance (draft)
           (blackboard-protocol:update-sections
            board
            (lambda (sections)
              (loop for (name value) in (rest seed)
                    do (blackboard-protocol:write-section sections (%section-keyword name) value))
              (loop for (name . lessons) in (first seed)
                    for key = (%section-keyword name)
                    do (blackboard-protocol:write-section
                        sections key
                        (append (blackboard-protocol:read-section sections key) lessons)))
              (blackboard-protocol:write-section
               sections *base-key*
               (%base-section (loop for (name nil event) in (rest seed)
                                    collect (list name event))
                              (loop for (name value) in (rest seed)
                                    when (assoc name (first seed) :test #'string=)
                                      collect (list name value)))))))))
      (t
       (let* ((changes (blackboard-journal:section-changes board))
              (base (find *base-key* changes :key (lambda (change) (getf change :key))
                                             :from-end t))
              (written (make-hash-table)))
         (unless base
           (%draft-error (draft-parent draft) (draft-id draft)
                         "its journal does not say what it started from"))
         (loop for change in changes
               while (<= (getf change :event) (getf base :event))
               do (setf (gethash (getf change :key) written) (getf change :value)))
         (destructuring-bind (&key from values noted) (getf base :value)
           (setf (%draft-noted-p draft) noted
                 (%draft-replayed draft) (reduce #'max changes
                                                 :key (lambda (change) (getf change :event)))
                 (%draft-base draft)
                 (loop for (name event) in from
                       for other = (assoc name values :test #'string=)
                       collect (list name
                                     (if other
                                         (second other)
                                         (gethash (%section-keyword name) written))
                                     event)))))))))

(defparameter *draft-expert-kinds* '(:function :rules :constraints :optimize)
  "The kinds of experts that run in a draft. The others ask a model: they cost.")

(defun %asks-a-model-p (expert)
  (not (member (expert-entry-kind expert) *draft-expert-kinds*)))

(defun %starts-p (space expert)
  (or (null (draft-parent space))
      (not (%asks-a-model-p expert))
      (and (member (expert-entry-name expert) (%draft-experts space) :test #'string=) t)))

(defgeneric expert-draft-problem (space expert kind)
  (:documentation "Why the expert EXPERT of SPACE, of KIND, which asks a model, cannot run in
a draft, a text that goes on after its name; or NIL. OPEN-DRAFT asks when it is named.")
  (:method (space expert kind)
    (declare (ignore kind))
    (let ((harness (find (expert-entry-harness expert) (space-harnesses space)
                         :key #'harness-entry-name :test #'equal)))
      (and harness (eq :acp (harness-entry-kind harness))
           "is a program that is driven over ACP, with tools of its own that a draft cannot hold back")))
  (:method (space expert (kind (eql :assistant)))
    "answers when a person asks it, in the space"))

(defun %named-experts (space member names title)
  "Those of the experts NAMES that ask a model, each once: MEMBER may have them asked in a
draft with TITLE, and they can run there. The others run there anyhow."
  (unless (and (listp names) (every #'stringp names))
    (%draft-error space nil "its experts are no list of names"))
  (let ((experts (loop for name in names
                       for expert = (or (%find-expert space name)
                                        (%draft-error space nil "the space has no expert ~s" name))
                       when (%asks-a-model-p expert)
                         collect expert)))
    (loop for expert in (remove-duplicates experts :from-end t)
          for name = (expert-entry-name expert)
          for problem = (expert-draft-problem space expert (expert-entry-kind expert))
          do (when problem
               (%draft-error space nil "the expert ~s ~a" name problem))
             (require-space-permission space member "ask-model" (format nil "expert/~a" name)
                                       :arguments (list :title title))
          collect name)))

(defun %tried-lessons (space member ids experts)
  "The lessons IDS of SPACE for a draft in which EXPERTS may ask their models, a list of (NAME
. LESSONS), NAME the section they go to. MEMBER may try each. In force in the draft only, they
have :DRAFT and come after those of the space."
  (unless (and (listp ids) (every #'integerp ids))
    (%draft-error space nil "its lessons are no list of numbers"))
  (let ((tried '()))
    (dolist (id (remove-duplicates ids :from-end t) (nreverse tried))
      (let* ((record (%lesson-record space id))
             (expert (%learning-expert space (getf record :expert)))
             (name (%learned-name (getf record :expert))))
        (%require-lesson-permission space member "trial" record)
        (%lesson-record space id :proposed :passed :failed)
        (when (and (%asks-a-model-p expert)
                   (not (member (expert-entry-name expert) experts :test #'string=)))
          (%draft-error space nil "the lesson ~d is for the expert ~s, which does not run in it ~
                                   unless it is named"
                        id (getf record :expert)))
        (let ((place (or (assoc name tried :test #'string=)
                         (first (push (list name) tried)))))
          (setf (rest place)
                (append (rest place) (list (append (%as-in-force record) (list :draft t)))))
          (when (eq :rule (getf record :kind))
            (%learned-program space expert
                              (append (%in-force space (getf record :expert)) (rest place)))))))))

(defun %draft-lessons (draft sections)
  "The lessons in force in DRAFT only, as %TRIED-LESSONS. SECTIONS is its board, or an update."
  (loop for name in (%copied-names draft sections)
        for lessons = (and (%prefix-p "space/learned/" name)
                           (remove-if-not (lambda (lesson) (getf lesson :draft))
                                          (blackboard-protocol:read-section
                                           sections (%section-keyword name))))
        when lessons
          collect (cons name lessons)))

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

(defun %make-draft (space id opener experts)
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
                 :draft-opener opener
                 :draft-experts experts))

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
        (push (cons id (%make-draft space id (getf record :by) (getf record :experts)))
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
  "The changes of the open DRAFT that members and experts made, its intended calls, and each
time it was brought up to date, oldest first."
  (let* ((changes (space-changes draft))
         (began (find *base-key* changes :key (lambda (change) (getf change :key)))))
    (remove-if-not (lambda (change)
                     (or (getf (getf change :metadata) :author)
                         (eq *intended-key* (getf change :key))
                         (and (eq *base-key* (getf change :key)) (not (eq change began)))))
                   changes)))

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

(defun draft-readable-p (space member id)
  "May MEMBER see the draft ID of SPACE, open or decided, without asking anybody? Who opened
it, or needs the action read on space/draft/<n>. NIL also for a number that is no draft's:
the gate is asked for it too, so that what is done does not tell one from the other."
  (%require-open space)
  (let* ((record (find id (%draft-records space) :key (lambda (record) (getf record :id))))
         (admitted-p (%admitted-p space id (getf record :by) member "read")))
    (and record admitted-p t)))

(defun space-drafts (space &key state member)
  "The drafts of SPACE, oldest first, a list of plists; those in STATE, when given:

  :ID      its number
  :TITLE   what it is for
  :BY      the member who opened it
  :STATE   :OPEN; :READY, its author says it can be looked at; :EXPIRED, nobody worked in
           it for too long, and it is thrown away when a draft or the space is opened
  :OPENED  when, a universal time
  :NOTE    of one that was said to be ready: what it does, and why
  :SEEN    of one that was said to be ready: the number of its last event then
  :ASKED-FOR  what was asked for by RETURN-DRAFT, oldest first: :BY, :AT, :TEXT of each

MEMBER: only those this one may see (DRAFT-READABLE-P). Without it no gate is asked: who
shows this to a member does."
  (%require-open space)
  (loop for record in (%draft-records space)
        for shown = (and (or (null member) (draft-readable-p space member (getf record :id)))
                         (%shown-draft space record))
        when (and shown (or (null state) (eq state (getf shown :state))))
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

(defun open-draft (space member &key title experts lessons)
  "Open a draft of SPACE as MEMBER, who needs the action open on space/draft. TITLE, a text,
says what it is for. Returns its number, for DRAFT-SPACE.

The draft starts with the sections of SPACE as they are at this moment. Nothing that
happens in it changes SPACE, where only the record space/draft/<n> is written. In it no
tool runs that declares an effect, or declares nothing.

An expert that asks a model costs, and runs in the draft only when it is one of EXPERTS, a
list of names. MEMBER needs the action ask-model on expert/<name> for each. Whoever works in
the draft has it asked then. One over ACP, and an assistant, cannot be named: DRAFT-ERROR.
It is not asked for what SPACE, or an accepted draft, has its answer to.

LESSONS, a list of numbers, are in force in the draft only. MEMBER needs the action trial
for each, and it must not be decided yet. Accepting the draft accepts none of them: for
that a lesson needs its own trial and ACCEPT-LESSON.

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
    (let* ((asked (%named-experts space member experts title))
           (tried (%tried-lessons space member lessons asked))
           (id (%next-draft-id space))
           (name (%member-name member))
           (draft (%make-draft space id name asked))
           (opened nil))
      (%make-drafts-directory space id)
      (unwind-protect
           (progn
             (setf (%draft-seed draft) (cons tried (%sections-to-copy space)))
             (push (cons id draft) (%space-draft-objects space))
             (open-space draft)
             (%call-as space :decided member
                       (lambda ()
                         (%write-draft-record
                          space id
                          (append (list :id id :title title :by name :state :open
                                        :opened (get-universal-time))
                                  (and asked (list :experts asked))
                                  (and lessons
                                       (list :lessons (remove-duplicates lessons :from-end t)))))))
             (setf opened t))
        (unless opened
          (%drop-draft space id)))
      id)))

(defun %require-draft (space member record action)
  "MEMBER may do ACTION, read or work, in the draft of RECORD."
  (let ((id (getf record :id)))
    (unless (%admitted-p space id (getf record :by) member (%lower action))
      (require-space-permission space member action (%draft-name id)))))

(defun draft-workable-p (space member id)
  "May MEMBER work in the draft ID of SPACE without asking anybody? Who opened it, the person
whose assistant did, or who the policy permits the action work on space/draft/<n>. NIL when there
is no such draft. DRAFT-READABLE-P is the same for seeing it."
  (let ((record (find id (%draft-records space) :key (lambda (record) (getf record :id)))))
    (and record (%admitted-p space id (getf record :by) member "work") t)))

(defun ready-draft (space member id note &key seen)
  "Say as MEMBER that the draft ID of SPACE can be looked at. NOTE, a text, says what it
does, and why. MEMBER has opened it or needs the action work on space/draft/<n>. With SEEN,
the :SEEN of DRAFT-CHANGES, only while it is at that state: else DRAFT-CHANGED, and nothing is
said. The next work in it makes it :OPEN again. Returns its plist, as SPACE-DRAFTS does."
  (%stay-in-draft space :work (%draft-name id))
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (%require-open space)
    (let ((record (%live-record space id)))
      (%require-draft space member record :work)
      (unless (%text-p note)
        (%draft-error space id "it needs a sentence on what it does, and why"))
      (let ((now (call-with-held-draft space id #'%last-work)))
        (when seen (%require-seen space id seen now))
        (let ((ready (%revised record :state :ready :note note :seen now)))
          (%call-as space :decided member
                    (lambda () (%write-draft-record space id ready)))
          (%shown-draft space ready))))))

(defun close-draft (space member id &key seen)
  "Throw the draft ID of SPACE away as MEMBER, who has opened it or needs the action work on
space/draft/<n>. With SEEN, the :SEEN of DRAFT-CHANGES, only while it is at that state: else
DRAFT-CHANGED, and it stays. Its record and its directory go, the history of SPACE has the
line. Returns ID."
  (%stay-in-draft space :work (%draft-name id))
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (%require-open space)
    (%require-draft space member (%live-record space id) :work)
    (when seen
      (%require-seen space id seen (call-with-held-draft space id #'%last-work)))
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
