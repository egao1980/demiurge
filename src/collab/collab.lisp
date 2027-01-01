(in-package #:demiurge/collab)

;;; docs/SPACE-S3.md. The records stay in the COLLAB-STORE. The board shows them,
;;; and only the member that mirrors them writes there.

(defclass collab-mount ()
  ((space :initarg :space :reader collab-mount-space)
   (store :initarg :store :reader collab-mount-store)
   (writer :initarg :writer :reader %mount-writer)
   ;; from reading the store to writing the board, so that an older reading does
   ;; not replace a newer one
   (lock :initform (bt2:make-lock :name "demiurge/collab sections") :reader %mount-lock))
  (:documentation "The records of STORE, a COLLAB-PROTOCOL store, for SPACE."))

;;; The sections

(defparameter *newest-records* 50
  "How many messages, and how many closed tasks, the sections show. The journal
keeps every version of a section.")

(defun %plist (&rest plist)
  "PLIST without the keys whose value is NIL."
  (loop for (key value) on plist by #'cddr
        when value collect key and collect value))

(defun %host-plist (host)
  (%plist :id (collab:host-id host)
          :os (collab:host-os host)
          :arch (collab:host-arch host)
          :offers (collab:host-offers host)
          :last-seen (collab:host-last-seen host)))

(defun %lane-plist (announcement)
  (%plist :lane (collab:announcement-lane announcement)
          :host (collab:announcement-host announcement)
          :repo (collab:announcement-repo announcement)
          :item (collab:announcement-item announcement)
          :branch (collab:announcement-branch announcement)
          :state (collab:announcement-state announcement)
          :expires-at (collab:announcement-expires-at announcement)))

(defun %reservation-plist (reservation)
  (%plist :repo (collab:reservation-repo reservation)
          :version (collab:reservation-version reservation)
          :lane (collab:reservation-lane reservation)
          :expires-at (collab:reservation-expires-at reservation)))

(defun %message-plist (message)
  (%plist :cursor (collab:message-cursor message)
          :time (collab:message-time message)
          :topic (collab:message-topic message)
          :kind (collab:message-kind message)
          :author (collab:message-author message)
          :host (collab:message-host message)
          :text (collab:message-text message)
          :reply-to (collab:message-reply-to message)
          :answered-by (collab:message-answered-by message)))

(defun %task-plist (task)
  (let ((call (collab:task-call task)))
    (%plist :id (collab:task-id task)
            :what (collab:task-what task)
            :asker (collab:task-asker task)
            :item (collab:task-item task)
            :needs (collab:task-needs task)
            :state (collab:task-state task)
            :taker (collab:task-taker task)
            :outcome (collab:task-outcome task)
            ;; a task that asks for bids
            :by (getf call :by)
            :until (getf call :until)
            :bids (mapcar #'collab:bid-data (collab:task-bids task)))))

(defun %newest-messages (store)
  (let ((after (max 0 (- (collab:board-cursor store) *newest-records*))))
    (collab:read-messages store :after after :limit *newest-records*)))

(defun %shown-tasks (store)
  "The tasks that are not done, and the newest of the others."
  (flet ((done-p (task) (eq :done (collab:task-state task))))
    (let* ((tasks (collab:list-tasks store))
           (hidden (butlast (remove-if-not #'done-p tasks) *newest-records*)))
      (remove-if (lambda (task) (member task hidden)) tasks))))

(defparameter *collab-sections*
  (flet ((listing (plist records)
           (lambda (store) (mapcar plist (funcall records store)))))
    (list (cons :collab/hosts (listing #'%host-plist #'collab:list-hosts))
          (cons :collab/lanes (listing #'%lane-plist #'collab:list-announcements))
          (cons :collab/reservations (listing #'%reservation-plist #'collab:list-reservations))
          (cons :collab/board (listing #'%message-plist #'%newest-messages))
          (cons :collab/tasks (listing #'%task-plist #'%shown-tasks))))
  "Alist from a section key to a function from the store to its value.")

(defun refresh-collab-sections (mount)
  "Write what changed in the store of MOUNT to its sections, as one update. Also
for a record that expired, or that something else wrote to the store."
  (let* ((space (collab-mount-space mount))
         (board (or (space:space-board space)
                    (error 'space:space-not-open :space space))))
    (bt2:with-lock-held ((%mount-lock mount))
      (let ((changes (loop for (key . read) in *collab-sections*
                           for value = (funcall read (collab-mount-store mount))
                           unless (equal value (bb:read-section board key))
                             collect (list :write key value))))
        (when changes
          (space:with-space-member (space (%mount-writer mount))
            (bb:update-sections board changes))))))
  mount)

;;; Mounting

(defparameter *read-only-policy* "collab-records")

(defun %read-only-policy (writer)
  "Nobody but WRITER writes the sections, whatever the operator rules permit."
  (policy:parse-policy
   `(defpolicy ,*read-only-policy* ()
      ,@(loop for (key) in *collab-sections*
              for name = (string-downcase key)
              collect `(forbid :id ,(format nil "~a-is-read-only" name)
                               :action "write" :resource (:exact ,name)
                               :when (not (member ,writer))
                               :feedback "The collab tool writes this section. Call the tool."))
      (default (permit :id "everything-else")))))

(defun mount-collab (space store &key (writer "collab") bids)
  "Show the records of STORE, a COLLAB-PROTOCOL store, on the board of SPACE,
which must be open. Returns a COLLAB-MOUNT for COLLAB-TOOL. Mount again after the
space was closed.

The manifest declares the sections *COLLAB-SECTIONS*, the member WRITER (of kind
service) and the tool catalogue collab; the operator rules let WRITER write
collab/*. What is missing signals SPACE-FORBIDDEN with the rule that refused.

BIDS: the keys of sections in which experts bid for tasks, each derived by one
expert, else a COLLAB-BIDS-ERROR. An entry is (:task id) with any of :host :offers
:fit :cost :within, the arguments of COLLAB-PROTOCOL:PLACE-BID. The lane of the bid
is the expert, who must be allowed to call collab/task-bid. Without an entry for a
task the expert has no bid for it."
  (unless (find *read-only-policy* (space:space-accepted-policies space)
                :key #'policy:policy-name :test #'equal)
    (space:accept-policy space (%read-only-policy writer)))
  (let ((mount (refresh-collab-sections
                (make-instance 'collab-mount :space space :store store :writer writer))))
    (dolist (section bids mount)
      (%watch-bids mount section))))

;;; The tool

(defparameter *reading-ops*
  '("ops" "list" "who" "read" "wait" "inbox" "message" "unread" "task-list" "task-why")
  "The ops that change no record a section shows.")

(defun %refusal (op kind message)
  "A tool error in the shape of the ones of the collab tool."
  (let* ((data (mcp:json-object "error" kind "message" message "op" op))
         (result (mcp:tool-result (list (mcp:make-text-content (json:encode data)))
                                  :is-error t)))
    (setf (gethash "structuredContent" result) data)
    result))

(defun %gate (mount server op arguments)
  "NIL when the member of this request may do OP, else the refusal. An error in
the gate refuses."
  (let ((space (collab-mount-space mount)))
    (handler-case
        (progn
          (unless (space:space-open-p space)
            (error 'space:space-not-open :space space))
          (serve:call-with-server-approvals
           server space
           (lambda ()
             (space:require-space-permission space (serve:server-member server)
                                             :call (format nil "collab/~a" op)
                                             :arguments arguments)))
          nil)
      (space:space-error (condition)
        (%refusal op "forbidden" (princ-to-string condition)))
      (error (condition)
        (stack-log:log-error "collab gate failed" :op op :condition (type-of condition))
        (%refusal op "failed" "the request failed")))))

(defun %call (mount server handler arguments)
  (let* ((given (and (hash-table-p arguments) (gethash "op" arguments)))
         (op (if (stringp given) given "")))
    (or (%gate mount server op arguments)
        (prog1 (funcall handler arguments)
          (unless (member op *reading-ops* :test #'string=)
            ;; the store has the record: a board that cannot show it now is no
            ;; reason to tell the client that the call failed
            (handler-case (refresh-collab-sections mount)
              (error (condition)
                (stack-log:log-error "collab sections not refreshed"
                                     :op op :condition (type-of condition)))))))))

(defun collab-tool (mount)
  "For :TOOLS of SERVE-SPACES: a function from the server to the tool collab over
the store of MOUNT. It is the tool of collab-mcp with the same arguments, results
and texts. The gate is asked first for each call: action call, resource
collab/<op>, for the member that the wire authenticated. The names of lanes, hosts
and authors in the arguments are what the caller says."
  (lambda (server)
    (let* ((tool (collab-mcp/tool:make-collab-tool (collab-mount-store mount)))
           (handler (mcp:mcp-tool-handler tool)))
      (mcp:make-mcp-tool (mcp:mcp-tool-name tool)
                         :description (mcp:mcp-tool-description tool)
                         :input-schema (mcp:mcp-tool-input-schema tool)
                         :handler (lambda (arguments)
                                    (%call mount server handler arguments))))))
