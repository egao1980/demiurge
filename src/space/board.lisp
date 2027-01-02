(in-package #:demiurge/space)

;;; The board of a space: one blackboard, journaled with blackboard-journal on
;;; a SQLite task journal in the space directory, written through the gate.

(defvar *board-spaces-lock* (bordeaux-threads-2:make-lock :name "demiurge/space boards"))

(defvar *board-spaces* (trivial-garbage:make-weak-hash-table :weakness :key :test 'eq)
  "Root board -> the space that owns it. Read on KSAR worker threads: never
rebound.")

(defun board-space (board)
  "The space that owns BOARD, or NIL."
  (let ((root (blackboard-protocol:find-root-bb board)))
    (bordeaux-threads-2:with-lock-held (*board-spaces-lock*)
      (values (gethash root *board-spaces*)))))

(defun %note-board-space (board space)
  (let ((root (blackboard-protocol:find-root-bb board)))
    (bordeaux-threads-2:with-lock-held (*board-spaces-lock*)
      (setf (gethash root *board-spaces*) space))))

(defun %forget-board-space (board)
  (let ((root (blackboard-protocol:find-root-bb board)))
    (bordeaux-threads-2:with-lock-held (*board-spaces-lock*)
      (remhash root *board-spaces*))))

(defun %require-open (space)
  "The board of SPACE; SPACE-NOT-OPEN when it is closed."
  (or (%space-board space)
      (error 'space-not-open :space space)))

;;; Who is writing. Every section write and removal on the board of a named
;;; space is decided for the member the writing thread acts as.

(defvar *writers* '()
  "Who this thread writes as, newest first: entries (SPACE KIND . MEMBER).
KIND is :INSTANCE (the instance's own writes; not asked at the gate), :DECIDED
(a write of MEMBER the gate has let through already) or :MEMBER (asked at the
gate; an expert too). A thread with no entry for a space writes as nobody.
Bound per thread: a KSAR worker does not see the binding of the thread that
runs the scheduler.")

(defun %writer (space)
  (cdr (assoc space *writers* :test #'eq)))

(defmacro %as-instance ((space) &body body)
  "Run BODY with this thread writing to the board of SPACE as the instance."
  `(let ((*writers* (acons ,space '(:instance) *writers*)))
     ,@body))

(defmacro %in-draft ((space) &body body)
  "Run BODY, which calls functions others registered, with this thread known to work in
SPACE when that is a draft: they reach nothing outside it."
  `(let ((*writers* (if (and (draft-parent ,space) (null (%writer ,space)))
                        (acons ,space '(:visitor) *writers*)
                        *writers*)))
     ,@body))

(defun space-acting-member (space)
  "The name of the member this thread acts as in SPACE (WITH-SPACE-MEMBER,
CALL-WITH-SPACE-EXPERT), or NIL."
  (let ((writer (%writer space)))
    (and (member (car writer) '(:member :expert))
         (%member-name (cdr writer)))))

(defun %call-as (space kind member function)
  (let ((*writers* (acons space (cons kind member) *writers*)))
    (funcall function)))

(defun call-with-space-member (space member function)
  "Call FUNCTION with this thread acting as MEMBER (a member or a name) in
SPACE: a section write or removal made straight on the board of SPACE is
decided by the gate for MEMBER, checked against the schema of a declared
section, and MEMBER is recorded as its author. Returns FUNCTION's values.
The binding is this thread's: bind again inside a knowledge source, which
runs on a worker thread."
  (%call-as space :member member function))

(defmacro with-space-member ((space member) &body body)
  "Run BODY acting as MEMBER in SPACE. See CALL-WITH-SPACE-MEMBER."
  `(call-with-space-member ,space ,member (lambda () ,@body)))

(defun call-with-space-expert (space expert function)
  "Call FUNCTION with this thread acting as the expert EXPERT (its name) of
SPACE. For the worker site of a START-EXPERT method. An expert is a member:
what its knowledge source writes to the board is decided by the gate like any
member's write (CALL-WITH-SPACE-MEMBER)."
  (call-with-space-member space expert function))

;;; Journal

(defparameter *journal-file-name* "journal.sqlite")

(defun %journal-task-id (space)
  (format nil "space/~a" (space-name space)))

;;; The journal redacts what it stores: in a list of names it takes the one after
;;; "secrets/k" for a secret. Names in a vector stay (task-protocol 0.10.2), so the
;;; journal of a space writes the names in the records of the instance as vectors
;;; and gives them back as the lists they were. Everything else, what members
;;; write above all, goes to the journal as it is (docs/SPACE-S2.md, section 9).

(defparameter *name-fields*
  '(:members :experts :sections :fields :by :from :over :tied :about :asked :tried
    :cases :rules :constraints :accepted-by :support :board)
  "The fields of a record of the instance, or of the metadata of a write, that hold
a list of names, or of references (NAME EVENT ...).")

(defparameter *part-fields*
  '(:relations :checkers :derived :trial :because :answer :checks :failed)
  "The fields that hold a record, records, or lines of text.")

(defun %proper-list-p (value)
  (and (listp value) (null (cdr (last value)))))

(defun %as-vector (value)
  (if (and (consp value) (%proper-list-p value)) (coerce value 'simple-vector) value))

(defun %as-list (value)
  (if (simple-vector-p value) (coerce value 'list) value))

(defun %code-names (value way)
  "The names, or references, VALUE for the journal (WAY :IN) or from it (:OUT)."
  (flet ((reference-p (item)
           (and (consp item) (%proper-list-p item)
                (stringp (first item)) (notany #'stringp (rest item)))))
    (cond ((eq way :out)
           (if (consp value) (mapcar #'%as-list value) (%as-list value)))
          ((not (and (consp value) (%proper-list-p value))) value)
          ((every #'stringp value) (%as-vector value))
          ((every #'reference-p value) (mapcar #'%as-vector value))
          (t value))))

(defun %keyword-plist-p (value)
  (and (consp value) (%proper-list-p value) (evenp (length value))
       (loop for (field) on value by #'cddr always (keywordp field))))

(defun %code-record (value way &optional facts-p)
  "The record VALUE, a list of records, or a list of names or lines, with its names
coded. FACTS-P: the facts in it are made of names alone."
  (cond ((%keyword-plist-p value)
         (loop for (field part) on value by #'cddr
               collect field
               collect (cond ((member field *name-fields*) (%code-names part way))
                             ((member field *part-fields*)
                              (%code-record part way facts-p))
                             ((and (eq field :fact) (or facts-p (eq way :out)))
                              (if (eq way :in) (%as-vector part) (%as-list part)))
                             ((and (eq field :facts) (or facts-p (eq way :out)))
                              (mapcar (if (eq way :in) #'%as-vector #'%as-list) part))
                             (t part))))
        ((and (consp value) (%proper-list-p value) (notevery #'stringp value))
         (loop for part in value
               collect (if (%keyword-plist-p part) (%code-record part way facts-p) part)))
        ((consp value) (%code-names value way))
        ((eq way :out) (%as-list value))
        (t value)))

(defun %code-row (row way)
  "A kept row (KIND KEY VALUE), KEY a name or a list of them: see KEEP-RECORD-NAMES."
  (destructuring-bind (kind key value) row
    (list kind
          (if (eq way :in)
              (vector (if (listp key) (coerce key 'simple-vector) key))
              (%as-list (svref key 0)))
          (cond ((not (and (consp value) (%proper-list-p value))) value)
                ((eq way :out)
                 (if (every #'simple-vector-p value) (mapcar #'%as-list value) value))
                ((every (lambda (item) (and (consp item) (stringp (first item)))) value)
                 (mapcar #'%as-vector value))
                (t value)))))

(defclass space-journal (task-backend-sql:sql-task-journal)
  ((row-prefixes :initform '() :accessor %journal-row-prefixes
                 :documentation "Of the section names whose values are kept rows.")
   (use-lock :initform (bordeaux-threads-2:make-recursive-lock :name "demiurge/space journal")
             :reader %journal-use-lock
             :documentation "Held by whoever uses the database, and by who closes it. Under it
nothing else is locked but what is the database's.")
   (released-p :initform nil :accessor %journal-released-p))
  (:documentation "The journal of a space, which loses no names to the redaction."))

(defun make-space-journal (connection)
  "The journal in the SQL database of CONNECTION as a space reads and writes it. Read
the journal file of a space with this: a plain SQL journal shows some names of
sections, and lists of names, as vectors."
  (change-class (task-backend-sql:make-sql-task-journal :connection connection
                                                        :ensure-schema t)
                'space-journal))

(defun %call-with-journal (journal function)
  "Call FUNCTION while nobody closes the database of JOURNAL. SPACE-NOT-OPEN when it is closed:
a thread can still hold the journal of a space that was closed, and SQLite does not survive
being closed under a statement (#179)."
  (bordeaux-threads-2:with-recursive-lock-held ((%journal-use-lock journal))
    (when (%journal-released-p journal)
      (error 'space-not-open))
    (funcall function)))

(defun %release-journal (journal connection)
  "Close CONNECTION, the database of JOURNAL, once nobody uses it. JOURNAL may be NIL."
  (if (typep journal 'space-journal)
      (bordeaux-threads-2:with-recursive-lock-held ((%journal-use-lock journal))
        (setf (%journal-released-p journal) t)
        (sql-protocol:disconnect connection))
      (sql-protocol:disconnect connection)))

(defun %prefix-p (prefix name)
  (and (>= (length name) (length prefix))
       (string-equal prefix name :end2 (length prefix))))

(defun %own-section-p (name)
  "Is NAME a section that the instance writes, and what it writes a record?"
  (or (%prefix-p "space/" name)
      (and (%prefix-p "expert." name)
           (let ((end (search "/reason" name :from-end t :test #'char-equal)))
             (and end (= end (- (length name) (length "/reason"))))))))

(defun %code-section (journal key value way)
  "KEY and VALUE of a section for the journal, or from it. A KEY in a vector says that
the names in VALUE are coded; it also keeps a VALUE whose KEY has a sensitive name."
  (if (eq way :out)
      (if (simple-vector-p key)
          (let ((name (%plain-key key)))
            (values name (if (%own-section-p (string name))
                             (%code-record value way)
                             (%code-row value way))))
          (values key value))
      (let ((name (string key)))
        (cond ((%own-section-p name)
               (values (vector key) (%code-record value way)))
              ((and (%proper-list-p value) (= 3 (length value))
                    (some (lambda (prefix) (%prefix-p prefix name))
                          (%journal-row-prefixes journal)))
               (values (vector key) (%code-row value way)))
              (t (values key value))))))

(defun %plain-key (key)
  (if (simple-vector-p key) (svref key 0) key))

(defun %code-metadata (metadata keys way)
  "The METADATA of a write of the sections KEYS. What the control board and the
impasses reason about is names alone; the facts of a rules expert hold values."
  (%code-record metadata way
                (loop for key in keys
                      for name = (string (%plain-key key))
                      always (or (%prefix-p "space/control/" name)
                                 (%prefix-p "space/impasse" name)))))

(defun %code-step (journal name result way)
  "RESULT of the board step NAME of blackboard-journal, with its names coded."
  (labels ((change (change)
             (destructuring-bind (kind key &optional (value nil value-p)) change
               (if value-p
                   (list* kind (multiple-value-list (%code-section journal key value way)))
                   change)))
           (with-fields (coder)
             (loop for (field part) on result by #'cddr
                   collect field collect (funcall coder field part))))
    (cond
      ((equal name "write-section")
       (multiple-value-bind (key value)
           (%code-section journal (getf result :key) (getf result :value) way)
         (with-fields (lambda (field part)
                        (case field
                          (:key key)
                          (:value value)
                          (:metadata (%code-metadata part (list (getf result :key)) way))
                          (t part))))))
      ((equal name "annotate-section")
       (with-fields (lambda (field part)
                      (if (eq field :metadata)
                          (%code-metadata part (list (getf result :key)) way)
                          part))))
      ((equal name "update-sections")
       (with-fields (lambda (field part)
                      (case field
                        (:changes (mapcar #'change part))
                        (:metadata (%code-metadata
                                    part (mapcar #'second (getf result :changes)) way))
                        (t part)))))
      ((equal name "snapshot-blackboard")
       (with-fields
           (lambda (field part)
             (case field
               (:sections (loop for (key value) in part
                                collect (multiple-value-list
                                         (%code-section journal key value way))))
               (:events (loop for (key number kind metadata . more) in part
                              collect (list* key number kind
                                             (%code-metadata metadata (list key) way)
                                             more)))
               (:steps (loop for (step step-result . more) in part
                             collect (list* step (%code-step journal step step-result way)
                                            more)))
               (t part)))))
      (t result))))

(defun %code-event (journal event way)
  "Code the names in the result of EVENT, in place."
  (when (and (typep event 'task-protocol:step-completed)
             (%keyword-plist-p (task-protocol:step-result event)))
    (setf (task-protocol:step-result event)
          (%code-step journal (task-protocol:step-name event)
                      (task-protocol:step-result event) way)))
  event)

(defmethod task-protocol:append-event :around ((journal space-journal) event)
  (%call-with-journal journal
                      (lambda ()
                        (%code-event journal event :in)
                        (%code-event journal (call-next-method) :out))))

(defmethod task-protocol:journal-events :around ((journal space-journal) task)
  (declare (ignorable task))
  (loop for event in (%call-with-journal journal (lambda () (call-next-method)))
        collect (%code-event journal event :out)))

(defmethod task-protocol:delete-task-events-before :around ((journal space-journal) task seq)
  (declare (ignorable task seq))
  (%call-with-journal journal (lambda () (call-next-method))))

(defun keep-record-names (space prefix)
  "Say that the values of the sections of SPACE whose names start with PREFIX are
rows (KIND KEY VALUE) of a store, KEY a name or a list of names. The redaction of
the journal then leaves the names in KEY alone, and VALUE with its key."
  (let ((journal (blackboard-journal:board-journal (%require-open space))))
    (when (typep journal 'space-journal)
      (pushnew prefix (%journal-row-prefixes journal) :test #'string-equal))
    prefix))

(defun %attach-journal (space board)
  "Open the journal file of SPACE, replay its sections and workspaces into
BOARD, and journal BOARD from now on. The agenda is not replayed: what an
expert already did is not done again."
  (let* ((file (merge-pathnames *journal-file-name* (space-directory space)))
         (connection (sql-protocol:connect :driver :sqlite3
                                           :database-name (uiop:native-namestring file)))
         (task-id (%journal-task-id space)))
    (setf (%space-connection space) connection)
    (let ((journal (make-space-journal connection)))
      (%as-instance (space)
        (blackboard-journal:replay-blackboard journal :blackboard board
                                                      :task-id task-id
                                                      :agenda nil))
      (blackboard-journal:enable-blackboard-journal
       board journal
       :task-id task-id
       :metadata (lambda (written changes)
                   (declare (ignore written))
                   (%write-metadata space changes))))))

(defun %limits-entry (limits)
  "The end of a manifest: LIMITS, when there are any."
  (and limits (list :limits limits)))

(defun %manifest-section (space)
  (list* :name (space-name space)
         :description (space-description space)
         :members (mapcar #'member-name (space-members space))
         :experts (mapcar #'expert-entry-name (space-experts space))
         :sections (mapcar (lambda (section) (%lower (section-key section)))
                           (space-sections space))
         :levels (loop for section in (space-sections space)
                       when (section-level section)
                         collect (list :section (%lower (section-key section))
                                       :level (section-level section)))
         :relations (loop for section in (space-sections space)
                          when (section-relation section)
                            collect (list :section (%lower (section-key section))
                                          :relation (%lower (section-relation section))
                                          :fields (mapcar #'%lower (section-fields section))))
         :checkers (loop for section in (space-sections space)
                         when (section-checkers section)
                           collect (list :section (%lower (section-key section))
                                         :by (section-checkers section)))
         :derived (loop for expert in (space-experts space)
                        append (loop for key in (%derived-keys expert)
                                     collect (list :section (%lower key)
                                                   :by (expert-entry-name expert)
                                                   :from (mapcar #'%lower
                                                                 (expert-entry-watch expert)))))
         (%limits-entry (loop for section in (space-sections space)
                              when (section-limit section)
                                collect (list :section (%lower (section-key section))
                                              :limit (section-limit section))))))

;;; Open and close

(defun call-at-close (space key function)
  "Have FUNCTION, of no arguments, called once when SPACE closes, before its journal is
released: what was started for the space ends with it. KEY names it (EQUAL): another FUNCTION
under the same KEY takes its place, and NIL takes it back. An error in it is a warning.
Returns KEY. A closed space signals SPACE-NOT-OPEN."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (%require-open space)
    (setf (%space-closers space) (remove key (%space-closers space) :key #'car :test #'equal))
    (when function
      (push (cons key function) (%space-closers space))))
  key)

(defun %run-closers (space)
  (loop while (%space-closers space)
        do (destructuring-bind (key . function) (pop (%space-closers space))
             (handler-case (funcall function)
               (error (condition)
                 (warn "Closing ~a: ~s failed: ~a" (space-name space) key condition))))))

(defun %teardown (space)
  "Stop what was started, release the journal file, leave SPACE closed."
  (let ((board (%space-board space)))
    (unwind-protect (%run-closers space)
      (unwind-protect
           (loop while (%space-started space)
                 do (let ((expert (pop (%space-started space))))
                      (stop-expert space expert (expert-entry-kind expert))))
        (unwind-protect
             (when (and board (blackboard-protocol:scheduler-running-p board))
               (blackboard-protocol:stop-scheduler board))
          (let ((connection (%space-connection space))
                (journal (and board (blackboard-journal:board-journal board))))
            (setf (%space-started space) '()
                  (%space-connection space) nil
                  (%space-board space) nil)
            (%withdraw-approvals space)
            (when board
              (%forget-board-space board)
              (blackboard-journal:disable-blackboard-journal board))
            (when connection
              (%release-journal journal connection))))))))

(defun %open (space)
  ;; Experts start before the sections are replayed: a knowledge source
  ;; registered on a board that already holds its sections is activated at
  ;; once, and opening must not run an expert again for a section that was
  ;; already there.
  (let ((board (blackboard-protocol:make-blackboard))
        (opened nil))
    (setf (%space-board space) board
          (%space-watcher-owners space) '()
          (%space-chosen space) nil)
    (%note-board-space board space)
    (blackboard-protocol:add-section-write-interceptor
     board 'space-gate
     (lambda (written changes)
       ;; A thread may still hold the board of a space that was closed.
       ;; Nothing journals that board any more: refuse, do not lose it.
       (unless (eq board (%space-board space))
         (error 'space-not-open :space space))
       (%gate-changes space changes)
       (when (eq written board)
         (%require-no-check space changes))))
    (unwind-protect
         (progn
           (dolist (expert (remove-if-not (lambda (expert) (%starts-p space expert))
                                          (space-experts space)))
             (restart-case
                 (progn
                   (%start-expert space expert)
                   (push expert (%space-started space)))
               (skip-expert ()
                 :report (lambda (stream)
                           (format stream "Open the space without the expert ~s."
                                   (expert-entry-name expert)))
                 nil)))
           (when (space-directory space)
             (%attach-journal space board)
             (when (draft-parent space)
               (%begin-draft space board))
             (%as-instance (space)
               (blackboard-protocol:write-section board :space/manifest
                                                  (%manifest-section space)))
             (%withdraw-left-approvals space board)
             (%seed-assistant-prompt space board))
           (%recompute-derived space)
           (%install-control space)
           (%install-impasses space)
           (setf opened t))
      (unless opened
        (%teardown space)))))

(defun open-space (space-or-name)
  "Open the space: replay the sections of its journal into a new board, write
:SPACE/MANIFEST, start its experts in manifest order. Opening an open space
does nothing. A name that is not loaded signals UNKNOWN-SPACE. When an expert
fails to start the space is left closed and the condition goes on.

Drafts of the space that are expired are thrown away. A draft (DRAFT-SPACE) opens only
while the space it is one of is open and has it."
  (let ((space (if (typep space-or-name 'space)
                   space-or-name
                   (or (find-space space-or-name)
                       (error 'unknown-space :name space-or-name)))))
    (if (draft-parent space)
        (%open-draft-space space)
        (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
          (unless (space-open-p space)
            (%open space)
            (%tidy-drafts space))))
    space))

(defun close-space (space)
  "Close SPACE: stop each running expert once and release the journal file.
Closing a closed space does nothing."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (when (space-open-p space)
      (%teardown space)))
  space)

(defun run-space (space &key timeout)
  "Run the agenda of the board of SPACE until nothing is left. Returns SPACE."
  (%stay-in-draft space :run)
  (let* ((board (%require-open space))
         (journal (blackboard-journal:board-journal board))
         (task (and journal (blackboard-journal:board-journal-task board))))
    (flet ((run ()
             (apply #'blackboard-protocol:run-scheduler board :until-empty t
                    (and timeout (list :timeout timeout)))))
      (if (and journal task)
          (let ((task-protocol:*task* task)
                (task-protocol:*journal* journal))
            (run))
          (run)))
    space))

(defun space-changes (space &key (after 0))
  "What changed on the board of SPACE after the journal event AFTER, oldest first, as
BLACKBOARD-JOURNAL:SECTION-CHANGES gives it. NIL when SPACE is closed or keeps no journal.
No gate decides here: who shows this to a member leaves out what it may not read."
  ;; under the lock: CLOSE-SPACE must not take the journal file away during the reading
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (let ((board (and (space-open-p space) (%space-board space))))
      (and board
           (blackboard-journal:board-journal board)
           (blackboard-journal:section-changes board :after after)))))

(defun make-anonymous-space (&key board)
  "An open space with no directory, no journal of its own and no registry
entry, on BOARD or a new board. Its one member is owner, with the role owner;
every section counts as declared and every tool as granted."
  (let ((space (make-instance 'space
                              :name "anonymous"
                              :anonymous-p t
                              :members (list (make-instance 'space-member
                                                            :name "owner"
                                                            :kind :person
                                                            :roles (list "owner")))
                              :operator-policy *default-operator-policy*))
        (board (or board (blackboard-protocol:make-blackboard))))
    (setf (%space-board space) board)
    (%note-board-space board space)
    space))

;;; Reading and writing through the gate

;;; The gate on raw writes: the section-write interceptor of the board.

(defvar *nobody* (make-instance 'space-member :name "(no member)" :kind :unknown)
  "Who writes when the thread acts as no member: a member with no role.")

(defun %change-name (change)
  "The lowercase name the policy sees for the section of CHANGE."
  (let ((key (blackboard-protocol:section-change-key change)))
    (string-downcase (if (typep key '(or string symbol character))
                         (string key)
                         (princ-to-string key)))))

(defun %check-section-schema (space section key value)
  "SECTION-SCHEMA-ERROR unless VALUE fits the schema and the limit of the declared
SECTION, or is what a control section holds."
  (flet ((refuse (schema reason)
           (error 'section-schema-error :space space :key key :value value
                                        :schema schema :reason reason)))
    (unless (schema-protocol:value-valid-p
             (find-section-schema (section-schema section)) value)
      (refuse (section-schema section) nil))
    (let ((limit (section-limit section)))
      (cond ((null limit))
            ((not (stringp value))
             (refuse (section-schema section) "a section with a limit holds a text"))
            ((< limit (length value))
             (refuse (section-schema section)
                     (format nil "it has ~d characters, and the limit is ~d"
                             (length value) limit)))))
    (let ((reason (%control-mismatch section value)))
      (when reason
        (refuse (%lower (section-key section)) reason)))))

(defun %check-value (space name key value)
  "SECTION-SCHEMA-ERROR unless VALUE may be in the section NAME of SPACE."
  (let ((section (find-section space name)))
    (when section
      (%check-section-schema space section key value))
    (when (and (%chronicle-owner name)
               (find-section space *chronicle-key*)
               (not (%record-value-p value)))
      (error 'section-schema-error :space space :key key :value value
                                   :schema "memory-record"))))

(defun %change-arguments (change)
  "What an approval of CHANGE is given for."
  (if (eq :write (blackboard-protocol:section-change-kind change))
      (list :write (blackboard-protocol:section-change-value change))
      (list :remove)))

(defun %gate-changes (space changes)
  "Decide one update of the board of SPACE for who this thread writes as.
Runs inside the write, with the board's lock held: it reads and writes no
section. The instance's own writes pass, and one that is decided. A member's
are asked at the gate (action write, the section's name), a removal too; an
expert is a member, and no member is a member with no role. A value for a
declared section is checked against its schema. A refusal leaves by a non-local
exit and nothing of the update is written. The journal comes after the gate and
records the author with the write (%WRITE-METADATA)."
  (let* ((writer (%writer space))
         (member (cdr writer)))
    (unless (member (car writer) '(:instance :decided))
      (dolist (change changes)
        (let ((name (%change-name change)))
          (require-space-permission space (or member *nobody*) :write name
                                                               :arguments (%change-arguments change))
          (when (eq :write (blackboard-protocol:section-change-kind change))
            (%check-value space name
                          (blackboard-protocol:section-change-key change)
                          (blackboard-protocol:section-change-value change))))))))

(defun manifest-for-member (space member manifest
                            &key (readable-p
                                  (lambda (name) (section-readable-p space member name))))
  "MANIFEST, a value of :SPACE/MANIFEST, as MEMBER may see it: without the
sections MEMBER may not read, what is said about them, and the experts that only
derive such sections. Whoever may read every section gets all of it. READABLE-P
decides for a section name; the default asks the gate."
  (destructuring-bind (&key name description members experts sections levels limits relations checkers derived
                       &allow-other-keys)
      manifest
    (labels ((visible-p (name)
               ;; the journal redacts: (:secret-ref <name>) is no name, and has one
               (and (stringp name) (funcall readable-p name)))
             (about-visible-p (entry) (visible-p (getf entry :section))))
      (let* ((shown (remove-if-not #'about-visible-p derived))
             (makers (flet ((maker (entry) (getf entry :by)))
                       (set-difference (mapcar #'maker derived) (mapcar #'maker shown)
                                       :test #'equal))))
        (list* :name name
               :description description
               :members members
               :experts (remove-if-not (lambda (expert)
                                         (and (stringp expert)
                                              (not (member expert makers :test #'equal))))
                                       experts)
               :sections (remove-if-not #'visible-p sections)
               :levels (remove-if-not #'about-visible-p levels)
               :relations (remove-if-not #'about-visible-p relations)
               :checkers (remove-if-not #'about-visible-p checkers)
               :derived (loop for entry in shown
                              collect (list :section (getf entry :section)
                                            :by (getf entry :by)
                                            :from (remove-if-not #'visible-p
                                                                 (getf entry :from))))
               (%limits-entry (remove-if-not #'about-visible-p limits)))))))

(defun space-read (space member key &key default)
  "The value of the section KEY of SPACE, read as MEMBER; DEFAULT when the
section is not bound. Goes through the gate. The manifest comes as
MANIFEST-FOR-MEMBER gives it."
  (let* ((board (%require-open space))
         (name (%lower key))
         (key (%section-keyword name)))
    (require-space-permission space member :read name)
    (if (and (eq key :space/manifest) (blackboard-protocol:section-bound-p board key))
        (manifest-for-member space member (blackboard-protocol:read-section board key))
        (blackboard-protocol:read-section board key :default default))))

(defun section-version (space key)
  "The version of the section KEY of SPACE: the number of the event that wrote or removed it
last, or NIL for one that never was there. For SPACE-WRITE :SEEN. It asks no gate."
  (%require-open space)
  (%current-event space (%lower key)))

(defun space-write (space member key value &key support (seen nil seen-p))
  "Write VALUE to the section KEY of SPACE as MEMBER: the gate, the merge rule
of the section, the schema check on the merged value, the write and its author
in one event. Returns the stored value. A value that fails the schema signals
SECTION-SCHEMA-ERROR and nothing is written.

A section with checkers takes the value of a member that may be a model (neither
a person nor an expert of kind function or rules) when each of them accepts it.
Else SECTION-CHECK-FAILED, with the counterexample; its restarts are REVISE,
which proposes another value, and ABANDON, which takes the proposal back and
returns NIL. An unanswered refusal leaves the proposal where SPACE-PROPOSALS
shows it.

SUPPORT is a list of section keys: the entries MEMBER names as what supports
this one (ENTRY-JUSTIFICATION). MEMBER must be allowed to read them. One that is
not on the board signals INVALID-SUPPORT; CONTINUE writes without it.

SEEN, when given, is the version of the section MEMBER saw (SECTION-VERSION). When
the section has another one at the write, SECTION-STALE, and nothing is written."
  (let ((name (%lower key)))
    (%stay-in-draft space :write name)
    (flet ((check-seen ()
             (when seen-p
               (let ((version (section-version space name)))
                 (unless (eql seen version)
                   (error 'section-stale :space space :key key :seen seen :version version))))
             t))
      (when (%needs-check-p space member (find-section space name))
        (check-seen)
        ;; its checkers run with no lock held
        (return-from space-write
          (%propose space member key value
                    :support support
                    :holds (lambda (sections)
                             (declare (ignore sections))
                             (check-seen)))))
      (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
        (let ((board (%require-open space)))
          (require-space-permission space member :write name :arguments (list :write value))
          (let* ((keyword (%section-keyword name))
                 (section (find-section space name))
                 (stored (if section
                             (%in-draft (space)
                               (funcall (find-merge-rule (section-merge section))
                                        (blackboard-protocol:read-section board keyword)
                                        value))
                             value)))
            (%check-value space name keyword stored)
            (let* ((references (%check-support space member name support))
                   (grounds (and references (list :support references))))
              ;; decided and checked above: the gate on raw writes does not ask
              ;; again
              (let ((*grounds* (cons name grounds)))
                (%call-as space :decided member
                          (lambda ()
                            (if seen-p
                                ;; no other write comes between the look and this one
                                (blackboard-protocol:update-sections
                                 board
                                 (lambda (sections)
                                   (check-seen)
                                   (blackboard-protocol:write-section sections keyword stored)))
                                (blackboard-protocol:write-section board keyword stored)))))
              (when (space-anonymous-p space)
                (%note-metadata-aside space name
                                      (%metadata space (%member-name member) grounds))))
            stored))))))
