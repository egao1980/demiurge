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

(defun %attach-journal (space board)
  "Open the journal file of SPACE, replay its sections and workspaces into
BOARD, and journal BOARD from now on. The agenda is not replayed: what an
expert already did is not done again."
  (let* ((file (merge-pathnames *journal-file-name* (space-directory space)))
         (connection (sql-protocol:connect :driver :sqlite3
                                           :database-name (uiop:native-namestring file)))
         (task-id (%journal-task-id space)))
    (setf (%space-connection space) connection)
    (let ((journal (task-backend-sql:make-sql-task-journal :connection connection
                                                           :ensure-schema t)))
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

(defun %teardown (space)
  "Stop what was started, release the journal file, leave SPACE closed."
  (let ((board (%space-board space)))
    (unwind-protect
         (loop while (%space-started space)
               do (let ((expert (pop (%space-started space))))
                    (stop-expert space expert (expert-entry-kind expert))))
      (unwind-protect
           (when (and board (blackboard-protocol:scheduler-running-p board))
             (blackboard-protocol:stop-scheduler board))
        (let ((connection (%space-connection space)))
          (setf (%space-started space) '()
                (%space-connection space) nil
                (%space-board space) nil)
          (%withdraw-approvals space)
          (when board
            (%forget-board-space board)
            (blackboard-journal:disable-blackboard-journal board))
          (when connection
            (sql-protocol:disconnect connection)))))))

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
           (dolist (expert (space-experts space))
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
             (%as-instance (space)
               (blackboard-protocol:write-section board :space/manifest
                                                  (%manifest-section space)))
             (%withdraw-left-approvals space board))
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
fails to start the space is left closed and the condition goes on."
  (let ((space (if (typep space-or-name 'space)
                   space-or-name
                   (or (find-space space-or-name)
                       (error 'unknown-space :name space-or-name)))))
    (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
      (unless (space-open-p space)
        (%open space)))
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

(defun space-write (space member key value &key support)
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
not on the board signals INVALID-SUPPORT; CONTINUE writes without it."
  (let ((name (%lower key)))
    (when (%needs-check-p space member (find-section space name))
      ;; its checkers run with no lock held
      (return-from space-write (%propose space member key value :support support)))
    (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
      (let ((board (%require-open space)))
        (require-space-permission space member :write name :arguments (list :write value))
        (let* ((keyword (%section-keyword name))
               (section (find-section space name))
               (stored (if section
                           (funcall (find-merge-rule (section-merge section))
                                    (blackboard-protocol:read-section board keyword)
                                    value)
                           value)))
          (%check-value space name keyword stored)
          (let* ((references (%check-support space member name support))
                 (grounds (and references (list :support references))))
            ;; decided and checked above: the gate on raw writes does not ask
            ;; again
            (let ((*grounds* (cons name grounds)))
              (%call-as space :decided member
                        (lambda ()
                          (blackboard-protocol:write-section board keyword stored))))
            (when (space-anonymous-p space)
              (%note-metadata-aside space name
                                    (%metadata space (%member-name member) grounds))))
          stored)))))
