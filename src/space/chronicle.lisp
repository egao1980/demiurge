(in-package #:demiurge/space)

;;; The chronicle on the board (docs/SPACE-S9.md): a MEMORY-PROTOCOL store whose
;;; records are sections memory/chronicle/<member>/<n>. What is on the board is all
;;; there is; recall is that of memory-protocol, over a store filled from it.

;;; A record as the value of a section

(defun %record-value-p (value)
  (and (consp value)
       (ignore-errors (evenp (length value)))
       (loop for (key) on value by #'cddr always (keywordp key))
       (stringp (getf value :text))))

(defun %record-value (record priority)
  ;; the text is last: what stands after a string like "secret" in a list does not
  ;; come back from the journal (egao1980/task-protocol#40)
  (let* ((ts (memory-protocol:memory-record-ts record))
         (nanos (datetime-protocol:instant-nanos ts)))
    (append (list :ts (datetime-protocol:instant-seconds ts))
            (and (plusp nanos) (list :nanos nanos))
            (list :role (memory-protocol:memory-record-role record)
                  :kind (memory-protocol:memory-record-kind record))
            (and priority (list :priority priority))
            (and (memory-protocol:memory-record-forgotten-p record) (list :forgotten t))
            (and (not (memory-protocol:memory-record-live-p record)) (list :dead t))
            (let ((model (memory-protocol:memory-record-model record)))
              (and model (list :model model)))
            (list :actor (memory-protocol:memory-record-actor record)
                  :session (memory-protocol:memory-record-session record)
                  :identity (memory-protocol:memory-record-identity record)
                  :tenant (memory-protocol:memory-record-tenant record)
                  :text (memory-protocol:memory-record-text record)))))

(defun %value-record (id value)
  (destructuring-bind (&key (ts 0) (nanos 0) role kind forgotten dead model actor session
                         identity tenant text &allow-other-keys)
      value
    (memory-protocol:make-memory-record
     :id id :ts (datetime-protocol:make-instant ts nanos) :role role :kind kind
     :forgotten-p forgotten :live-p (not dead) :model model :actor actor
     :session session :identity identity :tenant tenant :text text)))

(defun %told-record-p (value)
  "Is the record VALUE one to tell of: a turn that is not forgotten, of a branch that is
not dead?"
  (and (%record-value-p value)
       (not (getf value :forgotten))
       (not (getf value :dead))
       (not (eq :tombstone (getf value :kind)))))

;;; The store

(defclass space-memory-store (memory-protocol:memory-store)
  ((space :initarg :space :reader %store-space)
   (member :initarg :member :reader %store-member))
  (:documentation "The chronicle of a member on the board of a space.
MAKE-SPACE-MEMORY-STORE."))

(defun make-space-memory-store (space member)
  "The chronicle of MEMBER (a member or a name) on the board of SPACE, as a
MEMORY-PROTOCOL:MEMORY-STORE. The manifest declares the section memory/chronicle; each
record is a section memory/chronicle/<member>/<n>, and its name is the id of the
record. The store keeps nothing itself, so two of them are the same chronicle.

All of it passes the gate as MEMBER: a write for the section of the record, and a
reading once, for memory/chronicle/<member>."
  (make-instance 'space-memory-store :space space :member (%member-name member)))

(defun %record-sections (sections member)
  "The records of MEMBER in SECTIONS, a board or an update of it, oldest first, as
(NUMBER KEY VALUE)."
  (let* ((owner (string-downcase member))
         (start (1+ (length (%chronicle-place owner)))))
    (sort (loop for key in (blackboard-protocol:list-sections sections)
                for name = (%lower key)
                for number = (and (equal owner (%chronicle-owner name))
                                  (ignore-errors (parse-integer name :start start)))
                when number
                  collect (list number key (blackboard-protocol:read-section sections key)))
          #'< :key #'first)))

(defun %recall (store)
  "What STORE has, as an in-memory store. Second value: its records, as (KEY VALUE
RECORD)."
  (let* ((space (%store-space store))
         (member (%store-member store))
         (board (%require-open space))
         (memory (memory-protocol:make-in-memory-store)))
    (require-space-permission space member :read (%chronicle-place member))
    (values memory
            (loop for (nil key value)
                    in (blackboard-protocol:update-sections
                        board (lambda (sections) (%record-sections sections member)))
                  when (%record-value-p value)
                    collect (let ((record (%value-record (%lower key) value)))
                              (memory-protocol:append-record memory record)
                              (when (getf value :priority)
                                (memory-protocol:mark-priority
                                 memory (%lower key) (getf value :priority)))
                              (list key value record))))))

(defun %write-records (store rows new)
  "Write, as one update, the ROWS (KEY VALUE) that differ from what is there, and the
records NEW after the last one. Returns NEW as they are kept, each with its id."
  (let ((space (%store-space store))
        (member (%store-member store)))
    (with-space-member (space member)
      (blackboard-protocol:update-sections
       (%require-open space)
       (lambda (sections)
         (loop for (key value) in rows
               unless (equal value (blackboard-protocol:read-section sections key))
                 do (blackboard-protocol:write-section sections key value))
         (loop with last = (first (first (last (%record-sections sections member))))
               for record in new
               for number from (1+ (or last 0))
               for id = (format nil "~a/~d" (%chronicle-place member) number)
               for value = (%record-value record nil)
               do (blackboard-protocol:write-section sections (%section-keyword id) value)
               collect (%value-record id value)))))))

(defmethod memory-protocol:append-record ((store space-memory-store) record)
  (first (%write-records store '()
                         (list (memory-protocol:coerce-memory-record record)))))

(defmethod memory-protocol:query-memory ((store space-memory-store) query)
  (memory-protocol:query-memory (%recall store) query))

(defmethod memory-protocol:current-state ((store space-memory-store)
                                          &key identity tenant window)
  (memory-protocol:current-state (%recall store) :identity identity :tenant tenant
                                                 :window window))

(defun %change-records (store function)
  "Call FUNCTION on the records of STORE as an in-memory store, and keep what it changed
in them. Returns its value."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock (%store-space store)))
    (multiple-value-bind (memory rows) (%recall store)
      (let ((value (funcall function memory)))
        (%write-records store
                        (loop for (key old record) in rows
                              collect (list key (%record-value record (getf old :priority))))
                        '())
        value))))

(defmethod memory-protocol:forget-records ((store space-memory-store) query)
  (%write-records store '()
                  (%change-records store (lambda (memory)
                                           (memory-protocol:forget-records memory query)))))

(defmethod memory-protocol:mark-branch-dead ((store space-memory-store) session
                                             &key identity tenant)
  (%change-records store (lambda (memory)
                           (memory-protocol:mark-branch-dead
                            memory session :identity identity :tenant tenant))))

(defun %set-priority (store record-id priority)
  (multiple-value-bind (memory rows) (%recall store)
    ;; signals for an id it does not have
    (memory-protocol:mark-priority memory record-id priority)
    (destructuring-bind (key value record)
        (find record-id rows :key (lambda (row) (%lower (first row))) :test #'string=)
      (declare (ignore value))
      (%write-records store
                      (list (list key (%record-value
                                       record (and priority (%keyword (string priority))))))
                      '()))
    priority))

(defmethod memory-protocol:mark-priority ((store space-memory-store) record-id priority)
  (%set-priority store record-id priority))

(defmethod memory-protocol:clear-priority ((store space-memory-store) record-id)
  (%set-priority store record-id nil))
