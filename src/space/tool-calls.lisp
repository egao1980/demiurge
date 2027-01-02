(in-package #:demiurge/space)

;;; Recorded tool calls and their replay (docs/SPACE-S5G.md). Each call of a
;;; tool is one effect receipt of task-protocol in the journal of the space,
;;; under a task of its own beside the board's: the request id is the
;;; idempotency key, the rest is the payload. What is in memory (a %TOOL-LOG) is
;;; read from the journal once per opening and holds what the journal holds.

(defparameter *tool-effects* '(:pure :reads :writes :network :runs)
  "What a tool can declare. :PURE: its result follows from its arguments alone
and it changes nothing; it goes with no other.")

(defun %tool-effects-p (effects)
  (and (listp effects)
       (subsetp effects *tool-effects*)
       (or (not (member :pure effects))
           (null (remove :pure effects)))))

(deftype tool-effects ()
  "A list of :PURE, or of any of :READS :WRITES :NETWORK :RUNS; empty when the
tool declares none."
  '(satisfies %tool-effects-p))

;;; A recorded call

(defclass tool-call ()
  ((seq :initarg :seq :reader %tool-call-seq)
   (time :initarg :time :reader tool-call-time
         :documentation "When it was recorded, a universal time.")
   (request-id :initarg :request-id :reader tool-call-request-id)
   (author :initarg :author :reader tool-call-author
           :documentation "The name of the member who made the call.")
   (tool :initarg :tool :reader tool-call-tool)
   (arguments :initarg :arguments :reader tool-call-arguments)
   (arguments-hash :initarg :arguments-hash :reader %tool-call-arguments-hash)
   (effects :initarg :effects :reader tool-call-effects
            :documentation "The effects declared; NIL when none were.")
   (result :initarg :result :reader tool-call-result)
   (result-hash :initarg :result-hash :reader tool-call-result-hash
                :documentation "SHA-256 of the result the tool gave, in hex; NIL
when it failed or gave something that cannot be written down.")
   (error :initarg :error :reader tool-call-error
          :documentation "The text of the error the tool failed with, or NIL.")
   (result-kept-p :initarg :result-kept-p :reader tool-call-result-kept-p
                  :documentation "Is the recorded result the one the tool gave?
Not when it held a secret, which the journal redacts, or cannot be written down."))
  (:documentation "One recorded call of a tool. Arguments and result are as the
journal keeps them."))

(defmethod print-object ((call tool-call) stream)
  (print-unreadable-object (call stream :type t)
    (format stream "~a ~a by ~a" (tool-call-request-id call) (tool-call-tool call)
            (tool-call-author call))))

(defun %hash-form (value)
  "VALUE with each hash table as the sorted list of its entries, so that equal
values print the same."
  (typecase value
    (string value)
    (hash-table
     (let ((entries (loop for key being the hash-keys of value using (hash-value entry)
                          collect (list (%hash-form key) (%hash-form entry)))))
       (cons :table (sort entries #'string< :key #'prin1-to-string))))
    (cons (cons (%hash-form (car value)) (%hash-form (cdr value))))
    (vector (map 'simple-vector #'%hash-form value))
    (t value)))

(defun section-value-text (value)
  "Render a section value for reproducible context. Keep strings verbatim."
  (if (stringp value) value
      (with-standard-io-syntax
          (let ((*print-readably* nil) (*print-circle* t))
            (prin1-to-string (%hash-form value))))))

(defun %value-hash (value)
  (let ((text (with-standard-io-syntax
                (let ((*print-readably* nil))
                  (prin1-to-string (%hash-form value))))))
    (encoding-protocol:encode-base16
     (crypto-protocol:digest (encoding-protocol:encode-utf-8 text))
     :case :lower)))

;;; JSON arrays are vectors, and the redaction of the journal keeps what is in a
;;; vector: it is for names. The arguments of a tool can be a command line, so
;;; the record has their arrays as (:JSON-ARRAY LIST).

(defun %arrays-for-journal (value)
  (cond ((consp value)
         (loop with items = '()
               for tail = value then (cdr tail)
               while (consp tail)
               do (push (%arrays-for-journal (car tail)) items)
               finally (return (nreconc items (%arrays-for-journal tail)))))
        ((hash-table-p value)
         (let ((copy (make-hash-table :test (hash-table-test value))))
           (maphash (lambda (key item) (setf (gethash key copy) (%arrays-for-journal item)))
                    value)
           copy))
        ((and (vectorp value) (not (stringp value)) (< 1 (length value)))
         (list :json-array (map 'list #'%arrays-for-journal value)))
        (t value)))

(defun %arrays-from-journal (value)
  (cond ((and (consp value) (eq :json-array (first value))
              (consp (rest value)) (null (cddr value)) (listp (second value)))
         (map 'vector #'%arrays-from-journal (second value)))
        ((consp value)
         (loop with items = '()
               for tail = value then (cdr tail)
               while (consp tail)
               do (push (%arrays-from-journal (car tail)) items)
               finally (return (nreconc items (%arrays-from-journal tail)))))
        ((hash-table-p value)
         (maphash (lambda (key item) (setf (gethash key value) (%arrays-from-journal item)))
                  value)
         value)
        (t value)))

(defun %receipt-tool-call (receipt)
  "The call that the effect receipt RECEIPT of the journal records."
  (destructuring-bind (&key author tool arguments arguments-hash effects result
                         result-hash error)
      (%arrays-from-journal (task-protocol:effect-receipt-payload receipt))
    (make-instance 'tool-call
                   :seq (task-protocol:event-seq receipt)
                   :time (task-protocol:event-timestamp receipt)
                   :request-id (task-protocol:effect-receipt-idempotency-key receipt)
                   :author author :tool tool
                   :arguments arguments :arguments-hash arguments-hash
                   :effects effects
                   :result result :result-hash result-hash :error error
                   :result-kept-p (and result-hash
                                       (string= result-hash (%value-hash result))))))

;;; The calls of an open space

(defclass %tool-log ()
  ((board :initarg :board :reader %log-board)
   (journal :initarg :journal :reader %log-journal)
   (task-id :initarg :task-id :reader %log-task-id)
   (lock :initform (bordeaux-threads-2:make-lock :name "demiurge/space tool calls")
         :reader %log-lock)
   (calls :initform '() :accessor %log-calls :documentation "Newest first.")
   (by-request :initform (make-hash-table :test 'equal) :reader %log-by-request
               :documentation "Request id -> the newest call with it.")
   (by-arguments :initform (make-hash-table :test 'equal) :reader %log-by-arguments
                 :documentation "(tool . hash of the arguments) -> calls, newest first.")
   (running :initform '() :accessor %log-running
            :documentation "The request ids of the calls under way.")))

(defun %index-call (log call)
  (push call (%log-calls log))
  (setf (gethash (tool-call-request-id call) (%log-by-request log)) call)
  (push call (gethash (cons (tool-call-tool call) (%tool-call-arguments-hash call))
                      (%log-by-arguments log)))
  call)

(defun %read-tool-log (space board)
  (let* ((journal (or (and (not (space-anonymous-p space))
                           (blackboard-journal:board-journal board))
                      (task-protocol:make-in-memory-journal)))
         (log (make-instance '%tool-log
                             :board board :journal journal
                             :task-id (format nil "~a/tool-calls" (%journal-task-id space)))))
    (dolist (event (task-protocol:journal-events journal (%log-task-id log)) log)
      (when (task-protocol:effect-receipt-p event)
        (%index-call log (%receipt-tool-call event))))))

(defun %tool-log (space)
  "The calls of SPACE, which must be open. Read when first asked for."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (let ((board (%require-open space))
          (log (%space-tool-log space)))
      (if (and log (eq board (%log-board log)))
          log
          (setf (%space-tool-log space) (%read-tool-log space board))))))

(defun %append-call (log request-id payload)
  "Journal one call. Returns it as the journal keeps it."
  (bordeaux-threads-2:with-lock-held ((%log-lock log))
    (%index-call
     log
     (%receipt-tool-call
      (task-protocol:append-event
       (%log-journal log)
       (task-protocol:make-effect-receipt :name "tool-call"
                                          :task-id (%log-task-id log)
                                          :idempotency-key request-id
                                          :payload (%arrays-for-journal payload)))))))

(defun %since-p (call since)
  "Is CALL at or after the universal time SINCE, or later than the call SINCE?"
  (etypecase since
    (null t)
    (integer (>= (tool-call-time call) since))
    (tool-call (> (%tool-call-seq call) (%tool-call-seq since)))))

(defun space-tool-calls (space &key author tool since)
  "The recorded tool calls of SPACE, oldest first. AUTHOR (a member or a name)
and TOOL (a name) select; SINCE is a universal time (from then on) or a call
(what came after it)."
  (let* ((log (%tool-log space))
         (author (and author (%member-name author)))
         (tool (and tool (%lower tool)))
         (calls (bordeaux-threads-2:with-lock-held ((%log-lock log))
                  (%log-calls log))))
    (reverse
     (remove-if-not (lambda (call)
                      (and (or (null author) (string= author (tool-call-author call)))
                           (or (null tool) (string= tool (tool-call-tool call)))
                           (%since-p call since)))
                    calls))))

;;; Replay

(defclass %tool-replay ()
  ((since :initarg :since :reader %replay-since)
   (used :initform '() :accessor %replay-used
         :documentation "The calls this replay has given; the log's lock guards it."))
  (:documentation "One replay of a space."))

(defun call-with-tool-replay (space function &key since)
  "Call FUNCTION with the tools of SPACE replayed. See WITH-TOOL-REPLAY."
  (let ((outer (%space-tool-replay space)))
    (setf (%space-tool-replay space) (make-instance '%tool-replay :since since))
    (unwind-protect (funcall function)
      (setf (%space-tool-replay space) outer))))

(defmacro with-tool-replay ((space &key since) &body body)
  "Run BODY with the tool calls of SPACE answered from the record, on whatever
thread they are made.

A tool that is :PURE is answered with the recorded result for the same arguments,
whoever asked; one that was never recorded runs, and is recorded. Any other tool
does not run: a member's calls of it with the same arguments get what was
recorded for that member, in order, each once, and past the last one signal
TOOL-CALL-NOT-RECORDED. SINCE (a universal time or a call) is where those start."
  `(call-with-tool-replay ,space (lambda () ,@body) :since ,since))

(defun %next-recorded (replay author calls)
  "The oldest of CALLS (newest first) by AUTHOR that REPLAY has not given yet."
  (find-if (lambda (call)
             (and (string= author (tool-call-author call))
                  (%since-p call (%replay-since replay))
                  (not (member call (%replay-used replay)))))
           calls :from-end t))

(defun %recorded-call (log replay request-id author tool arguments-hash pure-p)
  "The recorded call that answers this one, NIL when none does, or :CONFLICT when
REQUEST-ID belongs to another call. Called with the lock of LOG held."
  (let* ((by-id (gethash request-id (%log-by-request log)))
         (same (gethash (cons tool arguments-hash) (%log-by-arguments log)))
         (conflict-p (and by-id
                          (not (and (member by-id same)
                                    (string= author (tool-call-author by-id))))))
         (call (cond
                 (conflict-p :conflict)
                 (pure-p (if (and by-id (tool-call-result-kept-p by-id))
                             by-id
                             (and replay (find-if #'tool-call-result-kept-p same))))
                 (by-id by-id)
                 (replay (%next-recorded replay author same)))))
    (when (and replay (typep call 'tool-call))
      (push call (%replay-used replay)))
    call))

;;; The call

(defun %fresh-request-id ()
  (format nil "call/~36,12,'0r" (random (expt 36 12) (make-random-state t))))

(defun %repeatable-p (effects)
  "Does a tool that declares EFFECTS only look? Then it is called again by an expert that runs
again: what it would say may be another thing now."
  (and (intersection '(:pure :reads) effects)
       (null (intersection '(:writes :runs) effects))))

(defun %id-in-run (log call)
  "The request id of CALL in this thread's run of an expert (%RUN-CALL-ID); a new one after
each time it failed."
  (let ((id (%run-call-id call)))
    (bordeaux-threads-2:with-lock-held ((%log-lock log))
      (loop for attempt from 1
            for request = id then (format nil "~a/~d" id attempt)
            for seen = (gethash request (%log-by-request log))
            while (and seen (tool-call-error seen))
            finally (return request)))))

(defun %run-tool (log request-id facts function)
  "Run the tool and record what came of it, a failure too. FACTS is the payload so
far. Returns the result and the recorded call."
  (let ((returned-p nil)
        (failure nil))
    (flet ((outcome (&rest outcome)
             (%append-call log request-id (append facts outcome))))
      (unwind-protect
           (let ((result (handler-bind ((error (lambda (condition)
                                                 (setf failure condition))))
                           (funcall function request-id))))
             (setf returned-p t)
             (values result
                     (handler-case (task-protocol:canonicalize-value result)
                       (task-protocol:task-serialization-error () (outcome))
                       (:no-error (kept &rest more)
                         (declare (ignore more))
                         (outcome :result kept :result-hash (%value-hash kept))))))
        (unless returned-p
          (outcome :error (if failure
                              (princ-to-string failure)
                              "The call did not return.")))))))

(defun %answer (space call tool run)
  "Answer a call from the record: CALL, or NIL when a replay has none. The function
RUN runs the tool after all."
  (if (and call (tool-call-result-kept-p call))
      (values (tool-call-result call) call t)
      (restart-case
          (if (and call (tool-call-error call))
              (error 'recorded-tool-error :space space :call call)
              (error 'tool-call-not-recorded :space space :tool tool :call call))
        (run-tool ()
          :report "Run the tool now and record it."
          (funcall run))
        (use-value (value)
          :report "Use a supplied result."
          (values value call t)))))

(defun %claim-request (log replay request-id author tool arguments-hash pure-p)
  "Mark the call REQUEST-ID as under way. Returns the recorded call that answers
it, or NIL; :CONFLICT, and nothing is marked, when the id is not free for it."
  (bordeaux-threads-2:with-lock-held ((%log-lock log))
    (let ((call (if (member request-id (%log-running log) :test #'equal)
                    :conflict
                    (%recorded-call log replay request-id author tool
                                    arguments-hash pure-p))))
      (unless (eq call :conflict)
        (push request-id (%log-running log)))
      call)))

(defun %release-request (log request-id)
  (bordeaux-threads-2:with-lock-held ((%log-lock log))
    (setf (%log-running log) (remove request-id (%log-running log) :test #'equal))))

(defun space-call-tool (space member tool arguments function &key effects request-id wait-for-approval)
  "Call the tool TOOL of SPACE as MEMBER and record the call in the journal.

The gate is asked first (action call), replay or not. An ask is refused; with
WAIT-FOR-APPROVAL it waits for a person, who approves exactly this call
(CALL-WITH-APPROVALS). FUNCTION runs the tool: it is called with the request id,
which a tool with an effect can pass on as its idempotency key. ARGUMENTS is
what the record shows and what makes two calls the same; it must be something
the journal can keep. EFFECTS is what the tool declares: one of :PURE :READS
:WRITES :NETWORK :RUNS or a list (TOOL-EFFECTS), NIL for nothing declared.

A REQUEST-ID runs once: a second call with it is answered from the record. For
another call, or while the first still runs, it signals TOOL-REQUEST-CONFLICT.
Without one the call gets a new id. In the function of an expert, on its thread, a
call that may have an effect gets the id it had when the expert ran for the same
inputs before, unless it failed then: an expert that has to run again does not
repeat what is in the record.

Returns the result, the recorded TOOL-CALL, and true when the answer came from
the record (see WITH-TOOL-REPLAY). An error of the tool is recorded and goes on;
from the record it is RECORDED-TOOL-ERROR, and the tool does not run again (one
that is :PURE does). The restarts are RUN-TOOL and USE-VALUE."
  (let ((effects (if (listp effects) effects (list effects))))
    (check-type effects tool-effects)
    (let* ((log (%tool-log space))
           (replay (%space-tool-replay space))
           (tool (%lower tool))
           (author (%member-name member))
           (arguments (task-protocol:canonicalize-value arguments))
           (arguments-hash (%value-hash arguments))
           (pure-p (equal effects '(:pure)))
           (counted (and (null request-id) *expert-run* (eq space (%run-space *expert-run*))
                         (not (%repeatable-p effects))
                         (list author tool arguments-hash)))
           (request-id (cond (request-id)
                             (counted (%id-in-run log counted))
                             (t (%fresh-request-id))))
           (facts (list :author author :tool tool :arguments arguments
                        :arguments-hash arguments-hash :effects effects)))
      (flet ((gate ()
               (require-space-permission space member :call tool
                                                      :arguments arguments :effects effects)))
        (if wait-for-approval
            (call-with-approvals space #'gate)
            (gate)))
      (let ((call (%claim-request log replay request-id author tool arguments-hash
                                  pure-p)))
        (when (eq call :conflict)
          (error 'tool-request-conflict :space space :tool tool :request-id request-id))
        (flet ((run ()
                 (multiple-value-bind (result call)
                     (%run-tool log request-id facts function)
                   (values result call nil))))
          (unwind-protect
               (multiple-value-prog1
                   (if (or call (and replay (not pure-p)))
                       (%answer space call tool #'run)
                       (run))
                 (when counted
                   (%count-call counted)))
            (%release-request log request-id)))))))
