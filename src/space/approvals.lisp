(in-package #:demiurge/space)

;;; Approvals (docs/SPACE-S2.md, section 3). A request the policy answers with
;;; ask waits here until a person answers it. The answer is kept in the
;;; APPROVAL object: the section :APPROVAL/<n> shows it on the board and in
;;; the journal, and nobody is let through by what a section says.

(defparameter *approval-timeout* 300
  "Seconds a request waits for an answer. No answer by then is a denial.")

(defclass approval ()
  ((id :initarg :id :reader %approval-id)
   (ask :initarg :ask :reader %approval-ask)
   (asked-at :initform (get-universal-time) :reader %approval-asked-at)
   (timeout :initarg :timeout :reader %approval-timeout)
   (started :initform (get-internal-real-time) :reader %approval-started)
   ;; :OPEN, then once one of :APPROVED :DENIED :EXPIRED :WITHDRAWN
   (state :initform :open :accessor %approval-state)
   (answered-by :initform nil :accessor %approval-answered-by)
   (note :initform nil :accessor %approval-note))
  (:documentation "One ask and its answer. ASK is the SPACE-APPROVAL-REQUIRED."))

(defun %approval-section-name (id)
  (format nil "approval/~d" id))

(defun %plain (value)
  "VALUE with its hash tables as sorted alists, so that printing it shows what
is in it."
  (typecase value
    (hash-table
     (sort (loop for key being the hash-keys of value using (hash-value item)
                 collect (cons key (%plain item)))
           #'string< :key (lambda (pair) (princ-to-string (car pair)))))
    (cons (loop for tail = value then (cdr tail)
                while (consp tail)
                collect (%plain (car tail)) into items
                finally (return (if tail (append items (%plain tail)) items))))
    (t value)))

(defun %arguments-text (arguments)
  "What a person is shown of the arguments of a request, and what two requests
are compared by."
  (with-standard-io-syntax
    (let ((*print-readably* nil))
      (prin1-to-string (%plain arguments)))))

(defun %same-request-p (one other)
  "Do two SPACE-APPROVAL-REQUIRED ask for the same? The member, the action, the
resource and the arguments all count."
  (and (string= (space-forbidden-member one) (space-forbidden-member other))
       (string= (space-forbidden-action one) (space-forbidden-action other))
       (string= (space-forbidden-resource one) (space-forbidden-resource other))
       (string= (%arguments-text (space-forbidden-arguments one))
                (%arguments-text (space-forbidden-arguments other)))))

(defun %approval-plist (approval)
  "APPROVAL as the value of its section."
  (let ((ask (%approval-ask approval)))
    (list :id (%approval-id approval)
          :state (%approval-state approval)
          :member (space-forbidden-member ask)
          :action (space-forbidden-action ask)
          :resource (space-forbidden-resource ask)
          :arguments (%arguments-text (space-forbidden-arguments ask))
          :why (space-forbidden-explanation ask)
          :asked-at (%approval-asked-at approval)
          :deadline (+ (%approval-asked-at approval)
                       (ceiling (%approval-timeout approval)))
          :answered-by (%approval-answered-by approval)
          :note (%approval-note approval))))

(defun %show-approval (space board approval)
  (%as-instance (space)
    (blackboard-protocol:write-section
     board (%section-keyword (%approval-section-name (%approval-id approval)))
     (%approval-plist approval))))

(defun %next-approval-id (board)
  "One more than the largest n of the sections approval/<n> on BOARD."
  (flet ((number-of (key)
           (let ((name (%lower key)))
             (or (and (equal "approval" (%key-namespace name))
                      (parse-integer name :start (length "approval/") :junk-allowed t))
                 0))))
    (1+ (reduce #'max (mapcar #'number-of (blackboard-protocol:list-sections board))
                :initial-value 0))))

(defun %seconds-left (approval)
  (- (%approval-timeout approval)
     (/ (- (get-internal-real-time) (%approval-started approval))
        internal-time-units-per-second)))

(defun %open-approval (space board ask timeout)
  (bordeaux-threads-2:with-lock-held ((%space-approvals-lock space))
    (let ((approval (make-instance 'approval :id (%next-approval-id board)
                                             :ask ask :timeout timeout)))
      (%show-approval space board approval)
      (push approval (%space-open-approvals space))
      approval)))

(defun %settle-approval (space board approval state)
  "Give the open APPROVAL its last STATE. Call with the approvals lock held."
  (setf (%approval-state approval) state
        (%space-open-approvals space) (remove approval (%space-open-approvals space)))
  (when (eq board (%space-board space))
    (%show-approval space board approval)))

(defun %withdraw-approvals (space)
  "SPACE is closed: no open approval of it can be answered any more, also not
after it is opened again. Who waits is woken."
  (bordeaux-threads-2:with-lock-held ((%space-approvals-lock space))
    (dolist (approval (%space-open-approvals space))
      (setf (%approval-state approval) :withdrawn))
    (setf (%space-open-approvals space) '())
    (bordeaux-threads-2:condition-broadcast (%space-approvals-changed space))))

(defun %withdraw-left-approvals (space board)
  "Opening: an approval the journal shows as open has nobody waiting for it. Its
section says so; nothing but the section is left of it."
  (dolist (key (blackboard-protocol:list-sections board))
    (when (equal "approval" (%key-namespace (%lower key)))
      (let ((section (blackboard-protocol:read-section board key)))
        (when (and (listp section) (eq :open (getf section :state)))
          (%as-instance (space)
            (blackboard-protocol:write-section
             board key (list* :state :withdrawn
                              (loop for (name value) on section by #'cddr
                                    unless (eq name :state)
                                      append (list name value))))))))))

(defun %await-approval (space ask timeout cancelled-p)
  "Put ASK to the persons of SPACE and wait. Returns when one approves it, and
signals SPACE-APPROVAL-DENIED otherwise."
  (let* ((board (%require-open space))
         (approval (%open-approval space board ask timeout)))
    (bordeaux-threads-2:with-lock-held ((%space-approvals-lock space))
      (unwind-protect
           (loop while (eq :open (%approval-state approval))
                 for left = (%seconds-left approval)
                 do (cond ((not (plusp left))
                           (%settle-approval space board approval :expired))
                          ((or (not (eq board (%space-board space)))
                               (and cancelled-p (funcall cancelled-p)))
                           (%settle-approval space board approval :withdrawn))
                          (t
                           (bordeaux-threads-2:condition-wait
                            (%space-approvals-changed space) (%space-approvals-lock space)
                            :timeout (min left 1/2)))))
        (when (eq :open (%approval-state approval))
          (%settle-approval space board approval :withdrawn))))
    (unless (eq :approved (%approval-state approval))
      (error 'space-approval-denied
             :space space
             :id (%approval-id approval)
             :state (%approval-state approval)
             :note (%approval-note approval)
             :member (space-forbidden-member ask)
             :action (space-forbidden-action ask)
             :resource (space-forbidden-resource ask)
             :arguments (space-forbidden-arguments ask)
             :decision (space-forbidden-decision ask)
             :explanation (space-forbidden-explanation ask)))))

(defun call-with-approvals (space function &key (timeout *approval-timeout*) cancelled-p)
  "Call FUNCTION; when the policy of SPACE asks about one of its requests, put
the question to the persons of SPACE and wait for the answer, then call
FUNCTION again with exactly that request approved. Returns FUNCTION's values.

A denial, no answer in TIMEOUT seconds, a closed space, or CANCELLED-P (a
function of no arguments, looked at while waiting) returning true signals
SPACE-APPROVAL-DENIED. The approval holds for this call only, and only for the
same member, action, resource and arguments.

FUNCTION starts over after each approval: nothing it does may take effect
before its last request. Call this outside of a write to the board."
  (let ((approved '()))
    (loop
      (let ((ask (block attempt
                   (return-from call-with-approvals
                     (handler-bind
                         ((space-approval-required
                            (lambda (condition)
                              (when (eq space (space-error-space condition))
                                (if (member condition approved :test #'%same-request-p)
                                    (invoke-restart (find-restart 'approve condition))
                                    (return-from attempt condition))))))
                       (funcall function))))))
        (%await-approval space ask timeout cancelled-p)
        (push ask approved)))))

(defun space-approvals (space member)
  "The open approvals of SPACE that MEMBER may read, oldest first, as the plists
of their sections."
  (%require-open space)
  (let ((open (bordeaux-threads-2:with-lock-held ((%space-approvals-lock space))
                (mapcar #'%approval-plist (reverse (%space-open-approvals space))))))
    (remove-if-not (lambda (plist)
                     (eq :permit
                         (policy-protocol:decision-effect
                          (space-request space member :read
                                         (%approval-section-name (getf plist :id))))))
                   open)))

(defun answer-approval (space member id answer &key note)
  "Answer the open approval ID of SPACE as MEMBER: ANSWER is :APPROVE or :DENY.
Returns the plist of its section. The gate decides (action answer, resource
approval/<id>), and only a person passes it; a thread that acts as a member
(WITH-SPACE-MEMBER) needs the same for that member. An approval that is not
open, or whose deadline has passed, signals APPROVAL-NOT-OPEN."
  (check-type id integer)
  (check-type answer (member :approve :deny))
  (check-type note (or null string))
  (let ((board (%require-open space))
        (resource (%approval-section-name id))
        (acting (space-acting-member space)))
    (require-space-permission space member :answer resource)
    (when acting
      (require-space-permission space acting :answer resource))
    (bordeaux-threads-2:with-lock-held ((%space-approvals-lock space))
      (let ((approval (find id (%space-open-approvals space) :key #'%approval-id)))
        (unless (and approval (plusp (%seconds-left approval)))
          (error 'approval-not-open :space space :id id))
        (setf (%approval-answered-by approval) (%member-name member)
              (%approval-note approval) note)
        (%settle-approval space board approval
                          (ecase answer (:approve :approved) (:deny :denied)))
        (bordeaux-threads-2:condition-broadcast (%space-approvals-changed space))
        (%approval-plist approval)))))
