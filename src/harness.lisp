(in-package #:demiurge)

(defun %resolve-harness (space member default)
  "Resolve a manifest override on each execution. Domains may serve several spaces."
  (let* ((expert (and space (find member (ds:space-experts space)
                                  :test #'equal :key #'ds:expert-entry-name)))
         (name (and expert (ds:expert-entry-harness expert)))
         (entry (and name (find name (ds:space-harnesses space)
                                :test #'equal :key #'ds:harness-entry-name))))
    (if entry
        (ecase (ds:harness-entry-kind entry)
          (:native (make-instance 'native-harness))
          (:acp (make-instance 'acp-harness :command (ds:harness-entry-command entry))))
        default)))

(defun %turn-context (space members projection)
  (unless (and space projection) (return-from %turn-context ""))
  (destructuring-bind (&key sections query budget) projection
    (check-type budget (or null (integer 0 *)))
    (let ((missing (gensym)))
      (labels ((visible (key)
                 (every (lambda (member) (ds:section-readable-p space member key)) members))
               (read-visible (key)
                 (let ((value (ds:space-read space (first members) key :default missing)))
                   (unless (eq value missing)
                     (ds:section-value-text (if (eq key :space/manifest)
                                                (ds:manifest-for-member space (first members) value
                                                                        :readable-p #'visible)
                                                value))))))
        (let* ((pieces (loop for key in sections
                             for text = (and (visible key) (read-visible key))
                             when (and text (or (null query) (search query text)))
                               collect text))
               (context (format nil "~{~A~^~%~}" pieces)))
          (if budget (subseq context 0 (min budget (length context))) context))))))

(defun %skills-text (skills)
  (format nil "~{~A~^~%~}" skills))

(defun %turn-id ()
  (format nil "turn/~36,16,'0r" (random (expt 36 16) (make-random-state t))))

(defun %turn-journal (space)
  (when (and space (not (ds:space-anonymous-p space)))
    (values (bbj:board-journal (ds:space-board space))
            (format nil "~A/harness-turns" (ds:space-name space)))))

(defun harness-turns (space)
  "Return completed turn receipts in journal order. No board section exposes them."
  (multiple-value-bind (journal task) (%turn-journal space)
    (when journal
      (loop for event in (task-protocol:journal-events journal task)
            when (task-protocol:effect-receipt-p event)
              collect (task-protocol:effect-receipt-payload event)))))

(defvar *turn-members* nil)

(defmethod run-harness-turn :around (harness space expert request &key on-event)
  (telemetry-protocol:with-span ("demiurge.harness.turn")
    (let* ((prepared (copy-list request))
           (prompt (copy-seq (getf request :prompt)))
           (context "")
           (turn (%turn-id))
           (outcome :failure)
           (acting (and space (ds:space-acting-member space)))
           (*turn-members* (remove-duplicates
                            (list* expert (if acting (cons acting *turn-members*) *turn-members*))
                            :test #'equal :from-end t)))
      (multiple-value-bind (journal task) (%turn-journal space)
        (unwind-protect
             (progn
               (setf context (%skills-text
                              (append (getf request :skills)
                                      (let ((projected (%turn-context space *turn-members* (getf request :projection))))
                                        (when (plusp (length projected))
                                          (list projected)))))
                     (getf prepared :context) (copy-seq context)
                     (getf prepared :turn) turn
                     (getf prepared :tools)
                     (%offered-tools (getf request :ks) space *turn-members* (getf request :tools)
                                     :acp (typep harness 'acp-harness)))
               (flet ((dispatch ()
                        (call-next-method harness space expert prepared :on-event on-event)))
                 (multiple-value-prog1
                     (call-with-gated-agent space *turn-members* prepared
                                            #'dispatch)
                   (setf outcome :success))))
          (when journal
            (task-protocol:append-event
             journal
             (task-protocol:make-effect-receipt
              :name "harness-turn" :task-id task :idempotency-key turn
              :payload (list :expert expert :prompt prompt :context context
                             :outcome outcome)))))))))

(defun %model-prompt (request)
  (let ((context (getf request :context)) (prompt (getf request :prompt)))
    (if (plusp (length context)) (format nil "~A~%~A" context prompt) prompt)))

(defmethod run-harness-turn ((harness native-harness) space expert request &key on-event)
  (declare (ignore space expert))
  (let* ((ks (getf request :ks))
         (session (getf request :session))
         (text (%model-prompt request))
         (prompt (if ks (%prepare-prompt-with-memory ks (getf request :board) text session)
                     text)))
    (flet ((emit (kind payload)
             (funcall on-event (list :turn (getf request :turn) :kind kind :payload payload))))
      (flet ((run ()
               (%run-ai-agent (getf request :agent) prompt :tools (getf request :tools)
                              :session session :durability (getf request :durability)
                              :on-event (and on-event #'emit))))
        (let* ((run (if event:*event-loop* (run) (call-with-event-loop #'run)))
               (response (agent:agent-run-last-response run)))
          (list :text (agent:agent-run-text run) :run run
                :tool-calls (agent:agent-run-invocations run)
                :usage (and response (llm:llm-response-usage response))))))))

(defun try-agent-ks (ks prompt &key skills catalogue)
  "The text that the agent of KS answers PROMPT with when SKILLS, a list of texts, come
before it. For a trial: it is asked in this process, on no board, with a memory of its
own that is thrown away, and with no tools but those of CATALOGUE, if any, and of its
steering. Its own tools, its handoffs and an MCP peer are left out, since nothing says
which of them change something."
  (let* ((agent (agent-ks-agent ks))
         (trial (agent:make-ai-agent
                 :name (agent:ai-agent-name agent)
                 :backend (agent:ai-agent-backend agent)
                 :instructions (agent:ai-agent-instructions agent)
                 :settings (agent:ai-agent-settings agent)))
         (steering (%ensure-agent-steering ks trial))
         (tools (append (and catalogue (catalogue-function-tools catalogue))
                        (%skill-tool-sources steering)))
         (text (%model-prompt (list :context (%skills-text skills) :prompt prompt))))
    (flet ((run ()
             (agent:agent-run-text
              (%run-ai-agent trial text
                             :tools (%offered-tools ks nil (list (%ks-name-string ks)) tools)))))
      (if event:*event-loop* (run) (call-with-event-loop #'run)))))
