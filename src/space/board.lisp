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

;;; Journal

(defparameter *journal-file-name* "journal.sqlite")

(defparameter *section-step-names* '("write-section" "remove-section")
  "The blackboard-journal steps that are sections. Opening replays these and
not the agenda. The one place that reads the journal's event format, until
blackboard-journal has a sections-only replay.")

(defun %journal-task-id (space)
  (format nil "space/~a" (space-name space)))

(defun %replay-sections (board journal task-id)
  (let ((blackboard-journal:*replaying-blackboard* t))
    (dolist (event (task-protocol:journal-events journal task-id))
      (when (member (getf (task-protocol:event-plist event) :name) *section-step-names*
                    :test #'equal)
        (blackboard-journal:apply-board-event board event)))))

(defun %attach-journal (space board)
  "Open the journal file of SPACE, replay its sections into BOARD, and journal
BOARD from now on."
  (let* ((file (merge-pathnames *journal-file-name* (space-directory space)))
         (connection (sql-protocol:connect :driver :sqlite3
                                           :database-name (uiop:native-namestring file)))
         (task-id (%journal-task-id space)))
    (setf (%space-connection space) connection)
    (let ((journal (task-backend-sql:make-sql-task-journal :connection connection
                                                           :ensure-schema t)))
      (%replay-sections board journal task-id)
      (blackboard-journal:enable-blackboard-journal board journal :task-id task-id))))

(defun %manifest-section (space)
  (list :name (space-name space)
        :description (space-description space)
        :members (mapcar #'member-name (space-members space))
        :experts (mapcar #'expert-entry-name (space-experts space))
        :sections (mapcar (lambda (section) (%lower (section-key section)))
                          (space-sections space))))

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
          (when board
            (%forget-board-space board))
          (when connection
            (sql-protocol:disconnect connection)))))))

(defun %open (space)
  ;; Experts start before the sections are replayed: a knowledge source
  ;; registered on a board that already holds its sections is activated at
  ;; once, and opening must not run an expert again for a section that was
  ;; already there.
  (let ((board (blackboard-protocol:make-blackboard))
        (opened nil))
    (setf (%space-board space) board)
    (%note-board-space board space)
    (unwind-protect
         (progn
           (dolist (expert (space-experts space))
             (restart-case
                 (progn
                   (start-expert space expert (expert-entry-kind expert))
                   (push expert (%space-started space)))
               (skip-expert ()
                 :report (lambda (stream)
                           (format stream "Open the space without the expert ~s."
                                   (expert-entry-name expert)))
                 nil)))
           (when (space-directory space)
             (%attach-journal space board)
             (blackboard-protocol:write-section board :space/manifest
                                                (%manifest-section space)))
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

(defparameter *authors-key* :space/authors
  "The instance's section that holds who wrote each section last: an alist
from the section name to the member name.")

(defun section-author (space key)
  "The name of the member who wrote the section KEY last, or NIL."
  (cdr (assoc (%lower key)
              (blackboard-protocol:read-section (%require-open space) *authors-key*)
              :test #'string=)))

(defun %record-author (board name member)
  (blackboard-protocol:write-section
   board *authors-key*
   (acons name (%member-name member)
          (remove name (blackboard-protocol:read-section board *authors-key*)
                  :key #'car :test #'string=))))

(defun space-read (space member key &key default)
  "The value of the section KEY of SPACE, read as MEMBER; DEFAULT when the
section is not bound. Goes through the gate."
  (let ((board (%require-open space))
        (name (%lower key)))
    (require-space-permission space member :read name)
    (blackboard-protocol:read-section board (%section-keyword name) :default default)))

(defun space-write (space member key value)
  "Write VALUE to the section KEY of SPACE as MEMBER: the gate, the merge rule
of the section, the schema check on the merged value, the write, the author.
Returns the stored value. A value that fails the schema signals
SECTION-SCHEMA-ERROR and nothing is written."
  (let ((name (%lower key)))
    (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
      (let ((board (%require-open space)))
        (require-space-permission space member :write name)
        (let* ((keyword (%section-keyword name))
               (section (find-section space name))
               (stored (if section
                           (funcall (find-merge-rule (section-merge section))
                                    (blackboard-protocol:read-section board keyword)
                                    value)
                           value)))
          (when (and section
                     (not (schema-protocol:value-valid-p
                           (find-section-schema (section-schema section)) stored)))
            (error 'section-schema-error :space space :key keyword :value stored
                                         :schema (section-schema section)))
          (blackboard-protocol:write-section board keyword stored)
          (%record-author board name member)
          stored)))))
