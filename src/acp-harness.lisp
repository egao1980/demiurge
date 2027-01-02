(in-package #:demiurge)

(defclass acp-harness ()
  ((command :initarg :command :initform nil :reader %acp-command)
   (agent :initarg :agent :initform nil :reader %acp-agent)
   (active :initform (make-hash-table :test #'equal) :reader %active-turns)
   (lock :initform (bt2:make-lock) :reader %turn-lock)))

(defmethod harness-capabilities ((harness acp-harness))
  '(:interrupt :approvals))

(defclass turn-client (acp:acp-client)
  ((session :initform nil :accessor %client-session)
   (space :initarg :space :reader %client-space)
   (members :initarg :members :reader %client-members)
   ;; Stdio invokes client handlers on its reader thread.
   (filter :initform *turn-tool-filter* :reader %client-filter)
   (policy :initform agent:*permission-policy* :reader %client-policy)
   (tools :initarg :tools :reader %client-tools)
   (sink :initarg :sink :reader %client-sink)
   (text :initform (make-string-output-stream) :reader %client-text)
   (calls :initform nil :accessor %client-calls)
   (usage :initform nil :accessor %client-usage)))

(defun %client-tool (client name)
  "Only a synchronous function with this exact granted name can serve an RPC."
  (find-if (lambda (tool)
             (and (agent:function-tool-p tool)
                  (not (agent:function-tool-async-p tool))
                  (equal name (llm:llm-tool-name tool))))
           (%client-tools client)))

(defun %check-session (client request)
  (unless (and (%client-session client)
               (equal (%client-session client) (acp:session-id request)))
    (error 'acp:acp-invalid-params :message "No active turn for this session")))

(defmethod acp:acp-session-update ((client turn-client) notification)
  (%check-session client notification)
  (let ((update (acp:update notification)))
    (typecase update
      (acp:update-agent-message-chunk
       (let ((content (acp:content update)))
         (when (typep content 'acp:text-content)
           (write-string (acp:text content) (%client-text client)))))
      (acp:update-usage-update (setf (%client-usage client) update))
      (acp:update-tool-call (push update (%client-calls client))))
    (funcall (%client-sink client) update)))

(defun %grant-operation-p (client call)
  ;; A title alone may name the operation. Any supplied machine name must agree.
  (let* ((fields (acp:acp-object-table call))
         (name (gethash "name" fields (gethash "title" fields)))
         (input (gethash "rawInput" fields))
         (space (%client-space client)))
    (and (stringp name)
         (equal name (gethash "title" fields name))
         (or (not (hash-table-p input))
             (every (lambda (key) (equal name (gethash key input name)))
                    '("method" "tool" "toolName" "operation")))
         (%client-tool client name)
         (handler-case
             (progn (%require-call space (%client-members client) name input) t)
           (ds:space-forbidden () nil)))))

(defmethod acp:acp-request-permission ((client turn-client) request)
  (%check-session client request)
  (let* ((options (acp:options request))
         (allow (find "allow_once" options :key #'acp:kind :test #'equal))
         (option (if (and allow (%grant-operation-p client (acp:tool-call request)))
                     allow (find "reject_once" options :key #'acp:kind :test #'equal))))
    (acp:make-acp
     'acp:request-permission-response
     :outcome (if (and option (= 1 (count (acp:option-id option) options
                                          :key #'acp:option-id :test #'equal)))
                  (acp:make-acp 'acp:selected-permission-outcome :option-id (acp:option-id option))
                  (acp:make-acp 'acp:cancelled-permission-outcome)))))

(defun %client-call (client request name response &optional field)
  (%check-session client request)
  (let ((tool (%client-tool client name)))
    (unless tool
      (error 'acp:acp-method-not-found :message "Operation not granted" :method name))
    (let* ((*turn-members* (%client-members client))
           (*turn-tool-filter* (%client-filter client))
           (agent:*permission-policy* (%client-policy client))
           (arguments (acp:acp-object-table request))
           (value (ds:call-with-space-member
                   (%client-space client) (first *turn-members*)
                   (lambda () (funcall (agent:function-tool-handler tool) arguments)))))
      (cond ((typep value response) value)
            ((hash-table-p value) (acp:parse-acp-object response value))
            (field (acp:make-acp response field value))
            (t (acp:make-acp response))))))

(defmethod acp:acp-read-text-file ((client turn-client) request)
  (%client-call client request "fs/read_text_file" 'acp:read-text-file-response :content))

(defmethod acp:acp-write-text-file ((client turn-client) request)
  (%client-call client request "fs/write_text_file" 'acp:write-text-file-response))

(defmethod acp:acp-create-terminal ((client turn-client) request)
  (%client-call client request "terminal/create" 'acp:create-terminal-response :terminal-id))

(defmethod acp:acp-terminal-output ((client turn-client) request)
  (%client-call client request "terminal/output" 'acp:terminal-output-response))

(defmethod acp:acp-wait-for-terminal-exit ((client turn-client) request)
  (%client-call client request "terminal/wait_for_exit" 'acp:wait-for-terminal-exit-response))

(defmethod acp:acp-release-terminal ((client turn-client) request)
  (%client-call client request "terminal/release" 'acp:release-terminal-response))

(defmethod acp:acp-kill-terminal ((client turn-client) request)
  (%client-call client request "terminal/kill" 'acp:kill-terminal-response))

(defun connect-acp-stdio (client &key command)
  "Return the remote agent and the owned stdio connection."
  (multiple-value-bind (connection remote)
      (acp-backend-stdio:spawn-acp-agent command :client client :dispatch :reader)
    (values remote connection)))

(defun %client-capabilities (client)
  (acp:make-acp 'acp:client-capabilities
                :fs (acp:make-acp 'acp:file-system-capabilities
                                   :read-text-file (and (%client-tool client "fs/read_text_file") t)
                                   :write-text-file (and (%client-tool client "fs/write_text_file") t))
                :terminal (and (%client-tool client "terminal/create") t)))

(defmethod interrupt-harness-turn ((harness acp-harness) turn)
  (let ((cancel (bt2:with-lock-held ((%turn-lock harness))
                  (gethash turn (%active-turns harness)))))
    (when cancel (funcall cancel))))

(defun %prompt-child (harness remote client turn text)
  (acp:acp-initialize remote (acp:make-acp 'acp:initialize-request
                                           :protocol-version acp:+acp-protocol-version+
                                           :client-capabilities (%client-capabilities client)))
  (let* ((session (acp:session-id
                   (acp:acp-new-session
                    remote (acp:make-acp 'acp:new-session-request
                                         :cwd (namestring (or (ds:space-directory (%client-space client))
                                                              (uiop:getcwd)))
                                         :mcp-servers #()))))
         (lock (bt2:make-lock)))
    (setf (%client-session client) session)
    ;; Serialize cancellation with shutdown without holding the harness lock over I/O.
    (flet ((cancel ()
             (bt2:with-lock-held (lock)
               (when (%client-session client)
                 (acp:acp-cancel remote (acp:make-acp 'acp:cancel-notification
                                                      :session-id session))
                 t))))
      (unwind-protect
           (progn
             (bt2:with-lock-held ((%turn-lock harness))
               (setf (gethash turn (%active-turns harness)) #'cancel))
             (funcall (%client-sink client) :started)
             (acp:acp-prompt remote
                             (acp:make-acp 'acp:prompt-request :session-id session
                                                               :prompt (vector (acp:make-acp 'acp:text-content
                                                                                             :text text))))
             (list :text (get-output-stream-string (%client-text client))
                   :tool-calls (nreverse (%client-calls client))
                   :usage (%client-usage client)))
        (bt2:with-lock-held ((%turn-lock harness))
          (remhash turn (%active-turns harness)))
        (bt2:with-lock-held (lock) (setf (%client-session client) nil))))))

(defmethod run-harness-turn ((harness acp-harness) space expert request &key on-event)
  (declare (ignore expert))
  ;; docs/DRAFTS.md, section 5: the child asks us about its own tools when it likes
  (when (and space (ds:draft-parent space))
    (error 'ds:draft-error
           :space (ds:draft-parent space) :id (ds:draft-id space)
           :reason "a program that is driven over ACP has tools of its own, which the draft cannot hold back"))
  (let* ((turn (getf request :turn))
         (client (make-instance 'turn-client :space space :members *turn-members*
                                :tools (getf request :tools)
                                :sink (lambda (update)
                                        (when on-event
                                          (funcall on-event (list :turn turn :update update)))))))
    (multiple-value-bind (remote connection)
        (if (%acp-agent harness)
            (values (acp:make-acp-loopback (%acp-agent harness) client))
            (connect-acp-stdio client :command (%acp-command harness)))
      (unwind-protect
           (%prompt-child harness remote client turn (%model-prompt request))
        (when connection (acp-backend-stdio:close-acp-connection connection))))))
