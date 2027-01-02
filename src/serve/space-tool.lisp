(in-package #:demiurge/serve)

;;; The MCP tool `space` (docs/SPACE-S2.md): one tool, argument op, for all
;;; spaces an instance serves. Who asks is a matter of the wire (SERVER-MEMBER)
;;; and never of the arguments. Each op is put to the gate of its space.

(defclass space-server (mcp:mcp-server)
  ((spaces :initarg :spaces :reader space-server-spaces)
   ;; the member a wire without authentication stands for; NIL: the wire
   ;; authenticates, and the member is the principal of each request
   (member :initarg :member :initform nil :reader %fixed-member)
   (approval-timeout :initarg :approval-timeout :reader %server-approval-timeout)
   ;; workspace name -> FORK
   (forks :initform (make-hash-table :test 'equal) :reader %server-forks)
   (lock :initform (bt2:make-lock :name "demiurge space server") :reader %server-lock)
   ;; what changed on the boards: a count, and for the notifier the keys
   (changed :initform (bt2:make-condition-variable :name "demiurge space server")
            :reader %server-changed)
   (change-count :initform 0 :accessor %server-change-count)
   (changes :initform '() :accessor %server-changes)
   (ask-lock :initform (bt2:make-lock :name "demiurge space ask") :reader %server-ask-lock)
   (notifier-thread :initform nil :accessor %server-notifier-thread)
   (stopped-p :initform nil :accessor %server-stopped-p))
  (:documentation "An MCP server for the members of SPACES: the tool `space` and
the sections as resources (MAKE-SPACE-SERVER)."))

(defstruct (%fork (:constructor %make-fork (space member workspace)))
  space member workspace)

(defun server-member (server)
  "The name of the member who makes the request this thread answers: the
principal the wire authenticated, or the one member SERVER is for. NIL when the
wire should have authenticated and did not."
  (or (%fixed-member server)
      (let ((principal rpc-protocol:*rpc-principal*))
        (and (stringp principal) principal))))

(defun server-authenticates-p (server)
  "Do members of SERVER come from a wire that authenticates them?"
  (null (%fixed-member server)))

;;; Results

(defun %json-list (items)
  (coerce items 'vector))

(defun %data-result (data &key is-error)
  "DATA (a JSON object) as structured content, and as text for a client that
shows only that."
  (let ((result (mcp:tool-result (list (mcp:make-text-content (json:encode data)))
                                 :is-error is-error)))
    (setf (gethash "structuredContent" result) data)
    result))

(define-condition %bad-request (error)
  ((message :initarg :message :reader %bad-request-message))
  (:report (lambda (c s) (write-string (%bad-request-message c) s)))
  (:documentation "A request that cannot be answered. Its text goes to the client:
it says nothing the client did not send."))

(defun %bad-request (control &rest arguments)
  (error '%bad-request :message (apply #'format nil control arguments)))

(defun %error-result (text)
  (%data-result (mcp:json-object "error" text) :is-error t))

(defun %refused-result (requests reason)
  "REQUESTS: (op key) as the client sent them. In the shape of blackboard-wire,
so a remote board reads it, with the policy's explanation."
  (%data-result
   (mcp:json-object
    "refused" (%json-list (loop for (op key) in requests
                                collect (mcp:json-object "op" op "key" (or key :omit))))
    "reason" reason)
   :is-error t))

(defun %value-text (value)
  "VALUE as blackboard-wire spells it, or NIL for one that does not cross."
  (handler-case (wire.mcp:section-value-text value)
    (wire:wire-error () nil)))

;;; Arguments

(defun %argument (arguments name)
  (let ((value (and (hash-table-p arguments) (gethash name arguments))))
    (if (eq value :null) nil value)))

(defun %string-argument (arguments name &key required)
  (let ((value (%argument arguments name)))
    (cond ((and (stringp value) (plusp (length value))) value)
          ((or value required) (%bad-request "\"~a\" is a string with something in it" name)))))

(defun %integer-argument (arguments name minimum maximum default)
  (let ((value (%argument arguments name)))
    (cond ((null value) default)
          ((and (integerp value) (<= minimum value maximum)) value)
          (t (%bad-request "\"~a\" is a whole number from ~d to ~d" name minimum maximum)))))

;;; Which space

(defun admitted-p (space member)
  "Does a wire admit MEMBER (a name) to SPACE? Only a [[member]] of its
manifest: an [[expert]] works inside the instance."
  (and (stringp member)
       (find member (space:space-members space) :key #'space:member-name :test #'string=)
       t))

(defun %admitted-spaces (server member)
  (remove-if-not (lambda (space)
                   (and (space:space-open-p space) (admitted-p space member)))
                 (space-server-spaces server)))

(defun %requested-space (server member arguments)
  "The space ARGUMENTS name, or the only one MEMBER is admitted to. The refusal
is the same for a space that is not there and for one MEMBER is no member of."
  (let* ((name (%string-argument arguments "space"))
         (admitted (%admitted-spaces server member)))
    (cond (name
           (or (find name admitted :key #'space:space-name :test #'string=)
               (%bad-request "no space ~s for you" name)))
          ((= 1 (length admitted)) (first admitted))
          ((null admitted) (%bad-request "no space for you"))
          (t (%bad-request "\"space\" is missing; op list names yours")))))

;;; The gate

(defun %effect (space member action resource)
  (policy-protocol:decision-effect (space:space-request space member action resource)))

(defun call-with-server-approvals (server space function)
  "SPACE:CALL-WITH-APPROVALS for a request that SERVER answers: with its
timeout, and withdrawn when the client cancels."
  (space:call-with-approvals space function
                             :timeout (%server-approval-timeout server)
                             :cancelled-p #'mcp:mcp-request-cancelled-p))

(defun %require (server space member action resource &optional arguments)
  (call-with-server-approvals server space
                   (lambda ()
                     (space:require-space-permission space member action resource
                                                     :arguments arguments))))

;;; Sections: list, read, write, remove, update are blackboard-wire's, on the
;;; board or on a fork.

(defun %key-text (key)
  "The name of KEY, which blackboard-wire may hand over uninterned."
  (string-downcase (symbol-name key)))

(defun %live-fork-p (fork)
  "Is FORK a workspace of the present board of its space? Not after the space was
closed."
  (let ((board (space:space-board (%fork-space fork))))
    (and board
         (eq board (bb:find-root-bb
                    (bb:workspace-blackboard (%fork-workspace fork)))))))

(defun %discard-forks (server)
  "Nobody can name them once SERVER is gone, and the journal would bring them
back at each opening."
  (let ((forks (bt2:with-lock-held ((%server-lock server))
                 (prog1 (loop for fork being the hash-values of (%server-forks server)
                              collect fork)
                   (clrhash (%server-forks server))))))
    (dolist (fork forks)
      (when (%live-fork-p fork)
        (bb:discard-workspace (%fork-workspace fork))))))

(defun %find-fork (server space member name)
  "The fork NAME when MEMBER made it on the present board of SPACE. The refusal
does not say whether another member has one of that name."
  (let ((fork (bt2:with-lock-held ((%server-lock server))
                (gethash name (%server-forks server)))))
    (if (and fork
             (eq space (%fork-space fork))
             (string= member (%fork-member fork))
             (%live-fork-p fork))
        fork
        (%bad-request "no workspace ~s of yours" name))))

(defun %host (server space member arguments)
  "What a section op works on: the board of SPACE, or the fork of MEMBER that
ARGUMENTS name. Second value: is it a fork?"
  (let ((name (%string-argument arguments "workspace")))
    (if name
        (values (bb:workspace-blackboard
                 (%fork-workspace (%find-fork server space member name)))
                t)
        (values (or (space:space-board space)
                    (error 'space:space-not-open :space space))
                nil))))

(defun %refuse-changes (changes refusal)
  "Signal the refusal of CHANGES, for blackboard-wire: the one REFUSAL is about,
or all of them."
  (flet ((change (change)
           (destructuring-bind (kind key &optional value) change
             (bb:make-section-change kind key :value value))))
    (let ((mine (remove (space:space-forbidden-resource refusal) changes
                        :key (lambda (change) (%key-text (second change)))
                        :test-not #'string=)))
      (error 'bb:section-write-refused
             :message "refused by the gate of the space"
             :changes (mapcar #'change (or mine changes))))))

(defun %manifest-read-p (content)
  "Is CONTENT, the structured content of an answer, the manifest?"
  (and (hash-table-p content)
       (equal "space/manifest" (gethash "key" content))
       (nth-value 1 (gethash "value" content))))
(defun %checked-key (condition)
  (etypecase condition
    (space:section-check-failed (space:section-check-failed-key condition))
    (space:section-check-stale (space:section-check-stale-key condition))
    (space:section-check-required (space:section-check-required-key condition))))

(defun %check-error-result (space member condition key)
  "The answer to MEMBER, whose write the checkers of the section KEY (a name, or NIL when
MEMBER may not know it) did not let through (docs/SPACE-S5F.md)."
  (%error-result
   (etypecase condition
     (space:section-check-failed
      (let ((checker (space:section-check-failed-checker condition)))
        (format nil "the checker ~s did not accept the value~@[ for ~s~]~@[: ~a~]"
                checker key
                (%counterexample-text space member checker
                                      (space:section-check-failed-counterexample condition)
                                      (space:section-check-failed-cause condition)))))
     (space:section-check-stale
      (format nil "what the checkers~@[ of ~s~] read kept changing; try again" key))
     (space:section-check-required
      (format nil "a value~@[ for ~s~] is checked before it is stored: use write, without workspace"
              key)))))

(defun %section-op (server space member arguments)
  (multiple-value-bind (host fork-p) (%host server space member arguments)
    (let ((op (%argument arguments "op"))
          (reason nil))
      (flet ((note (refusal)
               (setf reason (princ-to-string refusal)))
             (explain (action key)
               (setf reason (policy-protocol:policy-explain
                             (space:space-request space member action key)))))
        (flet ((decide (operation key)
                 (let ((name (and key (%key-text key))))
                   (ecase operation
                     (:list :permit)
                     (:read
                      (if (string= op "list")
                          (%effect space member :read name)
                          (handler-case (progn (%require server space member :read name)
                                               :permit)
                            (space:space-forbidden (refusal) (note refusal) :forbid))))
                     ((:write :remove)
                      ;; an ask is put to a person in UPDATE, with the value
                      (if (eq :forbid (%effect space member :write name))
                          (progn (explain :write name) :forbid)
                          :permit)))))
               (update (board changes)
                 (handler-case
                     (call-with-server-approvals
                      server space
                      (lambda ()
                        (if (and (string= op "write") (not fork-p))
                            ;; one value for the board: with the merge rule
                            (destructuring-bind ((kind key value)) changes
                              (declare (ignore kind))
                              (space:space-write space member key value))
                            (space:with-space-member (space member)
                              (bb:update-sections board changes)))))
                   (space:space-forbidden (refusal)
                     (note refusal)
                     (%refuse-changes changes refusal))
                   ((or space:section-check-failed space:section-check-stale
                        space:section-check-required)
                       (condition)
                     (return-from %section-op
                       (%check-error-result space member condition (%key-text (%checked-key condition)))))
                   (space:section-schema-error (condition)
                     (return-from %section-op
                       (%error-result
                        (format nil "the value for ~s does not fit its schema ~s"
                                (%key-text (space:section-schema-error-key condition))
                                (space:section-schema-error-schema condition))))))))
          (let* ((result (wire.mcp:call-section-tool host arguments
                                                     :decide #'decide :update #'update))
                 (content (gethash "structuredContent" result)))
            (when reason
              (setf (gethash "reason" content) reason))
            (if (%manifest-read-p content)
                ;; the gate let it through; the board has the whole one, a fork too
                (%data-result
                 (mcp:json-object
                  "key" "space/manifest"
                  "value" (%value-text
                           (space:manifest-for-member space member
                                                      (bb:read-section host :space/manifest)))))
                result)))))))

(defun %list-op (server space member arguments)
  "Without the argument space: the spaces of MEMBER. With it: the sections MEMBER
may read."
  (if (or (%argument arguments "space") (%argument arguments "draft"))
      (%section-op server space member arguments)
      (%data-result
       (mcp:json-object
        "spaces" (%json-list
                  (loop for space in (%admitted-spaces server member)
                        collect (mcp:json-object
                                 "name" (space:space-name space)
                                 "description" (or (space:space-description space) :omit))))))))

(defun %manifest-op (server space member arguments)
  (declare (ignore server arguments))
  (%data-result
   (mcp:json-object "space" (space:space-name space)
                    "member" member
                    "value" (%value-text (space:space-read space member :space/manifest)))))

;;; History and watch read the journal: it has every change of the board in the
;;; order it was made, and its numbers outlive the process.

(defconstant +most-events+ 500
  "The most events one answer holds.")

(defun %event-changes (event)
  "The section changes of the board that the journal event EVENT (a plist)
records, as (kind key value). Changes of workspaces are not among them."
  (let ((result (getf event :result)))
    (when (and (listp result) (null (getf result :workspace)))
      (flet ((named (name) (equal name (getf event :name))))
        (cond ((named "write-section")
               (list (list :write (getf result :key) (getf result :value))))
              ((named "remove-section")
               (list (list :remove (getf result :key) nil)))
              ((named "update-sections")
               (loop for (kind key value) in (getf result :changes)
                     collect (list kind key value))))))))

(defun %board-events (space after)
  "The section changes of the board of SPACE after the event AFTER, oldest
first, as (number time kind key-name value author)."
  (let* ((board (space:space-board space))
         (journal (and board (bbj:board-journal board))))
    (when journal
      (loop for event in (task:journal-events journal (bbj:board-journal-task board))
            when (> (task:event-seq event) after)
              nconc (let* ((plist (task:event-plist event))
                           (changes (%event-changes plist))
                           (author (and changes
                                        (getf (getf (getf plist :result) :metadata) :author))))
                      (loop for (kind key value) in changes
                            for name = (wire.mcp:section-key-name key)
                            when name
                              collect (list (task:event-seq event)
                                            (getf plist :timestamp)
                                            kind name value author)))))))

(defun %section-events (space member &key (after 0) keys)
  "Those of %BOARD-EVENTS that MEMBER may see. KEYS: only these names. A manifest
among them, an old one too, is without the sections MEMBER may not read now."
  (let ((verdicts (make-hash-table :test 'equal)))
    (labels ((readable-p (name)
               (multiple-value-bind (verdict known) (gethash name verdicts)
                 (if known
                     verdict
                     (setf (gethash name verdicts)
                           (space:section-readable-p space member name)))))
             (visible-p (name)
               (and (or (null keys) (member name keys :test #'string=))
                    (readable-p name)))
             (shown (event)
               (destructuring-bind (number time kind name value author) event
                 (if (and (eq kind :write) (string= name "space/manifest"))
                     (list number time kind name
                           (space:manifest-for-member space member value
                                                      :readable-p #'readable-p)
                           author)
                     event))))
      (mapcar #'shown (remove-if-not #'visible-p (%board-events space after) :key #'fourth)))))

(defconstant +unix-epoch+ 2208988800
  "1970-01-01 as a universal time.")

(defun %event-json (event)
  (destructuring-bind (number time kind name value author) event
    (mcp:json-object
     "event" number
     "time" (if (integerp time) (- time +unix-epoch+) :omit)
     "op" (string-downcase kind)
     "key" name
     "value" (if (eq kind :write) (or (%value-text value) :omit) :omit)
     "author" (or author :omit))))

(defun %string-list-argument (arguments name)
  (let ((value (%argument arguments name)))
    (if (and (typep value '(or list vector)) (not (stringp value)) (every #'stringp value))
        (coerce value 'list)
        (%bad-request "\"~a\" is an array of strings" name))))

(defun %key-names (arguments)
  "The argument keys, or key, as a list of names."
  (let ((key (%string-argument arguments "key")))
    (if key
        (list key)
        (%string-list-argument arguments "keys"))))

(defun %history-op (server space member arguments)
  (declare (ignore server))
  (let ((limit (%integer-argument arguments "limit" 1 +most-events+ 50)))
    (%data-result
     (mcp:json-object
      "events"
      (%json-list
       (mapcar #'%event-json
               (last (%section-events space member :keys (%key-names arguments))
                     limit)))))))

(defun %first-events (events count)
  "COUNT of EVENTS, and the rest of the last update among them: a cursor must
not fall inside one."
  (loop for (event . more) on events
        for n from 1
        collect event
        until (and (>= n count) more (/= (first event) (first (first more))))))

(defun %watch-op (server space member arguments)
  "Wait until something MEMBER may see changes. An answer with no events says
only that the time is up."
  (%hook-board server space)
  (let* ((keys (%key-names arguments))
         (timeout (%integer-argument arguments "timeout" 0 300 30))
         (after (or (%integer-argument arguments "after" 0 most-positive-fixnum nil)
                    (let ((newest (last (%section-events space member))))
                      (if newest (first (first newest)) 0))))
         (deadline (+ (get-internal-real-time)
                      (* timeout internal-time-units-per-second))))
    (loop
      (let* ((count (bt2:with-lock-held ((%server-lock server))
                      (%server-change-count server)))
             (events (%first-events (%section-events space member :after after :keys keys)
                                    100)))
        (mcp:check-mcp-cancelled)
        (when (or events
                  (>= (get-internal-real-time) deadline)
                  (%server-stopped-p server)
                  (not (space:space-open-p space)))
          (return (%data-result
                   (mcp:json-object
                    "events" (%json-list (mapcar #'%event-json events))
                    "cursor" (if events (first (first (last events))) after)))))
        (%wait-for-change server count deadline)))))

(defun %wait-for-change (server count deadline)
  "Return when the change count of SERVER is no longer COUNT, at DEADLINE, or
when the request is cancelled."
  (bt2:with-lock-held ((%server-lock server))
    (loop
      (let ((left (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)))
        (when (or (/= count (%server-change-count server))
                  (not (plusp left))
                  (%server-stopped-p server)
                  (mcp:mcp-request-cancelled-p))
          (return))
        (bt2:condition-wait (%server-changed server) (%server-lock server)
                            :timeout (min left 1))))))

(defun %hook-board (server space)
  "Have SERVER told of every change on the board of SPACE. The hook runs inside
the write, after the journal has it; a reader then waits for the board's lock."
  (let ((board (space:space-board space)))
    (when (and board (not (member server (bb:list-section-write-interceptors board))))
      (bb:add-section-write-interceptor
       board server
       (lambda (written changes)
         (when (eq written board)
           (bt2:with-lock-held ((%server-lock server))
             (incf (%server-change-count server))
             (when (%server-notifier-thread server)
               (dolist (change changes)
                 (push (cons space (bb:section-change-key change))
                       (%server-changes server))))
             (bt2:condition-broadcast (%server-changed server)))))))))

;;; Forks

(defvar *fork-random-state* (make-random-state t))

(defun %new-fork-name (server member)
  (loop for name = (format nil "~a.~(~36r~)" member
                           (bt2:with-lock-held ((%server-lock server))
                             (random (expt 36 10) *fork-random-state*)))
        unless (bt2:with-lock-held ((%server-lock server))
                 (gethash name (%server-forks server)))
          return name))

(defun %fork-op (server space member arguments)
  (declare (ignore arguments))
  (%require server space member :fork "workspace")
  (let* ((name (%new-fork-name server member))
         ;; not under the server's lock: a write holds the board's lock and
         ;; then takes the server's
         (workspace (bb:fork-workspace (space:space-board space) name)))
    (bt2:with-lock-held ((%server-lock server))
      (setf (gethash name (%server-forks server)) (%make-fork space member workspace)))
    (%data-result (mcp:json-object "workspace" name))))

(defun %drop-fork (server name workspace)
  (bb:discard-workspace workspace)
  (bt2:with-lock-held ((%server-lock server))
    (remhash name (%server-forks server))))

(defun %strategy (arguments)
  (let ((name (or (%string-argument arguments "strategy") "overwrite")))
    (or (cdr (assoc name '(("overwrite" . :overwrite) ("union" . :union)
                           ("fail-on-conflict" . :fail-on-conflict))
                    :test #'string=))
        (%bad-request "\"strategy\" is overwrite, union or fail-on-conflict"))))

(defun %name-if-readable (space member key-name)
  "KEY-NAME when MEMBER may read it. An expert may have written in the fork what
MEMBER does not know of."
  (and (space:section-readable-p space member key-name) key-name))

(defun %merge-op (server space member arguments)
  (let* ((name (%string-argument arguments "workspace" :required t))
         (strategy (%strategy arguments))
         (workspace (%fork-workspace (%find-fork server space member name))))
    (handler-case
        (progn
          (call-with-server-approvals
           server space
           (lambda ()
             (space:require-space-permission space member :merge "workspace")
             (space:with-space-member (space member)
               (bb:merge-workspace workspace :strategy strategy))))
          (%drop-fork server name workspace)
          (%data-result (mcp:json-object "ok" t)))
      (bb:workspace-merge-conflict (condition)
        (let ((key (%name-if-readable
                    space member (%key-text (bb:workspace-merge-conflict-key condition)))))
          (%error-result (format nil "the board has another value~@[ for ~s~]; nothing was merged"
                                 key))))
      (space:section-check-required (condition)
        (%check-error-result space member condition
                             (%name-if-readable space member
                                                (%key-text (%checked-key condition)))))
      (space:section-schema-error (condition)
        (let ((key (%name-if-readable
                    space member (%key-text (space:section-schema-error-key condition)))))
          (%error-result (format nil "a value~@[ for ~s~] does not fit its schema; nothing was merged"
                                 key))))
      (space:space-forbidden (refusal)
        (let* ((write-p (string= "write" (space:space-forbidden-action refusal)))
               (resource (space:space-forbidden-resource refusal))
               (key (and write-p (%name-if-readable space member resource))))
          (%refused-result (list (list "merge" key))
                           (if (or key (not write-p))
                               (princ-to-string refusal)
                               "a section of the workspace may not be written")))))))

(defun %discard-op (server space member arguments)
  (let* ((name (%string-argument arguments "workspace" :required t))
         (workspace (%fork-workspace (%find-fork server space member name))))
    (%require server space member :discard "workspace")
    (%drop-fork server name workspace)
    (%data-result (mcp:json-object "ok" t))))

;;; Approvals

(defun %approval-json (plist)
  (destructuring-bind (&key id state member action resource arguments why asked-at deadline
                         answered-by note)
      plist
    (mcp:json-object "id" id
                     "state" (string-downcase state)
                     "member" member
                     "action" action
                     "resource" resource
                     "arguments" arguments
                     "why" why
                     "askedAt" (- asked-at +unix-epoch+)
                     "deadline" (- deadline +unix-epoch+)
                     "answeredBy" (or answered-by :omit)
                     "note" (or note :omit))))

(defun %approvals-op (server space member arguments)
  (declare (ignore server arguments))
  (%data-result
   (mcp:json-object
    "approvals" (%json-list (mapcar #'%approval-json
                                    (space:space-approvals space member))))))

(defun %answer-op (server space member arguments)
  "Only for a member the wire authenticated: whoever reaches a wire without
authentication is the same member, the agents included."
  (unless (server-authenticates-p server)
    (%bad-request "an approval is answered by a person the wire has authenticated; this one authenticates nobody"))
  (let ((id (or (%integer-argument arguments "id" 1 most-positive-fixnum nil)
                (%bad-request "\"id\" is the number of an approval")))
        (answer (%string-argument arguments "answer" :required t)))
    (handler-case
        (%data-result
         (%approval-json
          (space:answer-approval space member id
                                 (cond ((string= answer "approve") :approve)
                                       ((string= answer "deny") :deny)
                                       (t (%bad-request "\"answer\" is approve or deny")))
                                 :note (%string-argument arguments "note"))))
      (space:approval-not-open ()
        (%bad-request "no open approval ~d" id)))))

;;; Ask an expert

(defun %run-experts (space timeout)
  "Let the experts of SPACE work until nothing is left to do."
  (let ((board (space:space-board space)))
    (if (bb:scheduler-running-p board)
        (bb:wait-until-idle board :timeout timeout)
        (space:run-space space :timeout timeout))))

(defun %write-prompt (server space member key prompt)
  "Write PROMPT to KEY as MEMBER. The same question is asked again by removing it
first: a write of the value that is there is no change, and wakes no expert."
  (let ((board (space:space-board space)))
    (when (and (bb:section-bound-p board key)
               (equal prompt (bb:read-section board key)))
      (call-with-server-approvals server space
                       (lambda ()
                         (space:with-space-member (space member)
                           (bb:remove-section board key)))))
    (call-with-server-approvals server space
                     (lambda () (space:space-write space member key prompt)))))

(defun %answered-p (space name)
  "Has SPACE the answer of the expert NAME to what it is asked now, so that it was not asked
again? One that came with a draft, or that a draft was given."
  (let ((ks (space-expert-ks space name)))
    (space:answered-p space name (adjoin (agent-ks-prompt-key ks) (agent-ks-watch ks))
                      (agent-ks-result-key ks))))

(defun %ask-op (server space member arguments)
  (let* ((name (%string-argument arguments "expert" :required t))
         (prompt (%string-argument arguments "prompt" :required t))
         (timeout (%integer-argument arguments "timeout" 1 3600 300)))
    (%require server space member :ask name (list :prompt prompt))
    (multiple-value-bind (prompt-key result-key) (space-expert-sections space name)
      (unless prompt-key
        (%bad-request "~s is not an expert that takes a prompt" name))
      ;; one question at a time: the board has one section for the prompt and
      ;; one for the answer
      (bt2:with-lock-held ((%server-ask-lock server))
        (let* ((result-name (%key-text result-key))
               (before (reduce #'max (%board-events space 0) :key #'first :initial-value 0)))
          (%write-prompt server space member prompt-key prompt)
          (handler-case (%run-experts space timeout)
            (bb:scheduler-timeout ()
              (%bad-request "~s has not answered in ~d seconds" name timeout)))
          (unless (or (find-if (lambda (event)
                                 (and (eq :write (third event))
                                      (string= result-name (fourth event))))
                               (%board-events space before))
                      (%answered-p space name))
            (%bad-request "~s gave no answer" name))
          (%require server space member :read result-name)
          (%data-result
           (mcp:json-object
            "expert" name
            "key" result-name
            "value" (or (%value-text (space:space-read space member result-key))
                        :omit))))))))

;;; The tool

(defparameter *space-ops*
  '(("list" %list-op "your spaces; with space: the sections you may read")
    ("manifest" %manifest-op "what the space is, and who you are in it")
    ("read" %section-op "key")
    ("write" %section-op "key, value: merged by the rule of the section")
    ("remove" %section-op "key")
    ("update" %section-op "changes: all or none, stored as given")
    ("history" %history-op "key or keys, limit: the last changes")
    ("watch" %watch-op "after (a cursor), key or keys, timeout: wait for changes")
    ("fork" %fork-op "a workspace of your own; pass it as workspace to list, read, write, remove, update. On its way out, with merge and discard: use a draft")
    ("merge" %merge-op "workspace, strategy: overwrite, union or fail-on-conflict")
    ("discard" %discard-op "workspace")
    ("draft" %draft-op "do, draft (its number): a copy of the space to work in, accepted as one update by somebody else who looked at it. Pass draft to list, read, write, remove, update, history, and to ask for an expert that was named for the draft. do: open (title; experts: the names of those that may ask their model in it, which costs; lessons: the numbers of those to have in force in it only); list (state); show: what it would change, what it cost, and seen; ready (note); refresh (choices): take what changed in the space since, which may ask the experts named for the draft again, and cost; accept (seen); reject (reason); return (reason): ask for changes; close. No tool with an effect runs in it. What changes member.<name>/ nobody but that member can accept")
    ("approvals" %approvals-op "the open approvals you may answer")
    ("answer" %answer-op "id, answer (approve or deny), note: persons only")
    ("ask" %ask-op "expert, prompt, timeout: the expert's answer")
    ("correct" %correct-op "key, reason, expect: a value is wrong, and what it should be; kept as a case")
    ("cases" %cases-op "expert: the corrections and resolved impasses a lesson can be made from")
    ("lessons" %lessons-op "state, expert: the lessons, with their trials")
    ("propose" %propose-op "expert, text, cases, replaces, reason: a lesson, one rule or a skill")
    ("trial" %trial-op "id, trials, timeout: try a lesson on the cases; changes nothing else")
    ("accept" %accept-op "id: put a lesson that passed in force; one of your own only as a person")
    ("reject" %reject-op "id, reason: close a lesson that is not in force")
    ("retire" %retire-op "id, reason: take back a lesson that is in force"))
  "The ops of the tool: name, function of (server space member arguments), what
the description says.")

(defun %call-space-op (server arguments)
  (let* ((op (%argument arguments "op"))
         (entry (or (assoc op *space-ops* :test #'equal)
                    (%bad-request "\"op\" is one of ~{~a~^, ~}" (mapcar #'first *space-ops*))))
         (function (second entry))
         (member (or (server-member server)
                     (%bad-request "the wire says nobody asks")))
         (draft (%argument arguments "draft"))
         (space (if (and (string= op "list") (null draft) (null (%argument arguments "space")))
                    nil
                    (%requested-space server member arguments))))
    (if (and draft (string/= op "draft"))
        (%call-in-draft server space member arguments function)
        (funcall function server space member arguments))))

(defun call-space-tool (server arguments)
  "One call of the tool `space`: ARGUMENTS (a JSON object) to a tool result. What
is refused, asked and not approved, or wrong is a result with isError. An error
of this program is logged by its type, and the client is told only that."
  (handler-case (%call-space-op server arguments)
    (mcp:mcp-error (condition) (error condition))
    (space:space-forbidden (refusal)
      (%refused-result (list (list (%argument arguments "op") nil))
                       (princ-to-string refusal)))
    (space:space-not-open (condition)
      (let ((space (space:space-error-space condition)))
        (%error-result (if (and space (space:draft-parent space))
                           (format nil "draft ~d is not open any more" (space:draft-id space))
                           "the space is closed"))))
    (space:lesson-error (condition) (%error-result (princ-to-string condition)))
    (space:draft-error (condition) (%error-result (princ-to-string condition)))
    (space:section-schema-error () (%error-result "the value does not fit the schema of its section"))
    (%bad-request (condition) (%error-result (princ-to-string condition)))
    (wire:wire-error (condition) (%error-result (princ-to-string condition)))
    (error (condition)
      (stack-log:log-error "space tool failed" :op (%argument arguments "op")
                                               :condition (type-of condition))
      (%error-result "the request failed"))))

(defun %space-tool-schema ()
  (flet ((object (&rest plist) (apply #'mcp:json-object plist))
         (text (description) (mcp:json-object "type" "string" "description" description)))
    (let ((key (text "Section key in lower case, e.g. plan or collab/tasks"))
          (value (text "The value as the text of one S-expression: 42, \"some text\" with its quotes, (:done t)")))
      (object
       "type" "object"
       "required" (vector "op")
       "properties"
       (object
        "op" (object "type" "string" "enum" (map 'vector #'first *space-ops*))
        "space" (text "Name of the space; not needed when you have one")
        "workspace" (text "A workspace from op fork")
        "draft"
        (object "type" "integer" "minimum" 1
                "description" "Number of a draft: do it there and not in the space")
        "do"
        (object "type" "string" "enum" (map 'vector #'first *draft-acts*)
                "description" "What op draft does")
        "title"
        (text "What the new draft is for")
        "experts"
        (object "type" "array" "items" (object "type" "string")
                "description" "For a new draft: the experts that may ask their model there. It costs, and is for who the policy lets have them asked")
        "lessons"
        (object "type" "array" "items" (object "type" "integer")
                "description" "For a new draft: the lessons in force there and not in the space, of those you may try")
        "seen"
        (object "type" (vector "string" "integer")
                "description" "To accept a draft: the seen of the do show you looked at, as it is, such as \"41-2071\". It is for the draft and for the space; a number alone is refused")
        "choices"
        (object "type" "object"
                "description" "To refresh a draft: for a section that changed in both, by its key, which holds: \"draft\", \"space\" or {\"value\": \"<another>\"}")
        "key" key
        "keys" (object "type" "array" "items" (object "type" "string"))
        "value" value
        "changes" (object "type" "array"
                          "items" (object "type" "object"
                                          "properties" (object "op" (object "type" "string"
                                                                            "enum" (vector "write" "remove"))
                                                               "key" key
                                                               "value" value)
                                          "required" (vector "op" "key")))
        "after" (object "type" "integer" "description" "The cursor of the last answer; without it: from now")
        "limit" (object "type" "integer")
        "timeout" (object "type" "integer" "description" "Seconds")
        "strategy" (object "type" "string"
                           "enum" (vector "overwrite" "union" "fail-on-conflict"))
        "id" (object "type" "integer" "description" "Number of an approval, or of a lesson")
        "answer" (object "type" "string" "enum" (vector "approve" "deny"))
        "note" (text "What the asker is told with the answer; of a draft that is ready, what it does and why")
        "expert" (text "Name of an expert of the space")
        "prompt" (text "What the expert is asked")
        "reason" (text "Why: what is wrong with the value, the lesson or the draft, or what the lesson is for")
        "expect" (text "What the value should be, a list of (:is value), (:not value), (:has entry), (:lacks entry), e.g. ((:has (:build \"ci-7\" :action \"retry\")))")
        "text" (text "For an expert of kind rules one rule, (rule name head :- literal...); for one of kind agent a text put before what it is asked")
        "cases" (object "type" "array" "items" (object "type" "string")
                        "description" "Names of the cases the lesson is made from, at least one")
        "replaces" (text "Name of the rule the lesson takes the place of")
        "state" (object "type" "string"
                        "enum" (vector "proposed" "passed" "failed" "accepted" "rejected" "retired"
                                       "open" "ready" "expired"))
        "trials" (object "type" "integer"
                         "description" "How often a skill is tried, 1 to 20"))))))

(defun make-space-tool (server)
  "The MCP tool `space` for the members of SERVER."
  (mcp:make-mcp-tool
   "space"
   :description (format nil "Shared spaces: boards of sections that people and agents work on. What is not permitted is refused with the reason. A request that needs a person's approval waits for it. ~:{~%~a: ~a~}"
                        (mapcar (lambda (entry) (list (first entry) (third entry)))
                                *space-ops*))
   :input-schema (%space-tool-schema)
   :handler (lambda (arguments) (call-space-tool server arguments))))
