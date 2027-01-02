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

(defun harness-turns (space)
  "The receipts of the turns in SPACE that are over, oldest first, plists: :EXPERT, :PROMPT,
:CONTEXT, :OUTCOME, and :USAGE, the tokens of the :INPUT and :OUTPUT of all the times the
model was asked in the turn, or NIL when that is not known. No board section exposes them."
  (ds:space-turns space))

(defvar *turn-members* nil)

(defvar *note-usage* nil
  "Called with each LLM:LLM-USAGE of the turn under way, when a harness learns of one.")

(defun %usage-sum (usages)
  "What the receipt of a turn says of USAGES; NIL when nothing is known. The names have no
`token` in them: the journal would take the numbers for secrets."
  (when usages
    (list :input (reduce #'+ usages :key (lambda (usage) (or (llm:llm-usage-input-tokens usage) 0)))
          :output (reduce #'+ usages
                          :key (lambda (usage) (or (llm:llm-usage-output-tokens usage) 0))))))

(defun %turn-sections (expert request)
  "The sections EXPERT is given for REQUEST and answers in, each (NAME), or NIL when REQUEST
does not say. What its tools read is not among them."
  (when (getf request :sections)
    (remove-duplicates
     (append (mapcar (lambda (key) (list (string-downcase key)))
                     (append (getf request :sections)
                             (getf (getf request :projection) :sections)))
             (and (getf request :skills)
                  (list (list (format nil "space/learned/~a" expert)))))
     :test #'equal)))

(defmethod run-harness-turn :around (harness space expert request &key on-event)
  (telemetry-protocol:with-span ("demiurge.harness.turn")
    (let* ((prepared (copy-list request))
           (prompt (copy-seq (getf request :prompt)))
           (context "")
           (turn (%turn-id))
           (outcome :failure)
           (usages '())
           (acting (and space (ds:space-acting-member space)))
           (*turn-members* (remove-duplicates
                            (list* expert (if acting (cons acting *turn-members*) *turn-members*))
                            :test #'equal :from-end t))
           (*note-usage* (lambda (usage) (push usage usages))))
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
               (let ((result (call-with-gated-agent space *turn-members* prepared
                                                    #'dispatch)))
                 (setf outcome :success)
                 ;; a harness that does not say it at each answer
                 (when (and (null usages) (llm:llm-usage-p (getf result :usage)))
                   (push (getf result :usage) usages))
                 result)))
        (when space
          (ds:note-turn space turn
                        (list :expert expert :prompt prompt :context context
                              :outcome outcome :usage (%usage-sum usages)
                              ;; what the number of tokens tells something of
                              :sections (%turn-sections expert request))))))))

(defun %model-prompt (request)
  (let ((context (getf request :context)) (prompt (getf request :prompt)))
    (if (plusp (length context)) (format nil "~A~%~A" context prompt) prompt)))

(defun %passing-agent (agent)
  "AGENT for one turn that leaves nothing behind in it: a memory of its own, and nowhere to
keep an approval."
  (agent:make-ai-agent
   :name (agent:ai-agent-name agent)
   :backend (agent:ai-agent-backend agent)
   :model (agent:ai-agent-model agent)
   :instructions (agent:ai-agent-instructions agent)
   :tools (agent:ai-agent-tools agent)
   :handoffs (agent:ai-agent-handoffs agent)
   :settings (agent:ai-agent-settings agent)
   :steering (agent:ai-agent-steering agent)
   :permissions (agent:ai-agent-permissions agent)
   :memory (conv:make-window-memory :window-size (%session-window-turns))))

(defmethod run-harness-turn ((harness native-harness) space expert request &key on-event)
  (declare (ignore expert))
  (let* ((ks (getf request :ks))
         ;; what is said in a draft stays in it: no memory, and no journal of the agent's
         (draft-p (and space (ds:draft-parent space)))
         (agent (if draft-p
                    (%passing-agent (getf request :agent))
                    (getf request :agent)))
         (session (getf request :session))
         (text (%model-prompt request))
         (prompt (if ks (%prepare-prompt-with-memory ks (getf request :board) text session)
                     text))
         (note-usage *note-usage*))
    (flet ((watch (kind payload)
             (when (and note-usage (eq :response kind) (llm:llm-response-usage payload))
               (funcall note-usage (llm:llm-response-usage payload)))
             (when on-event
               (funcall on-event (list :turn (getf request :turn) :kind kind :payload payload)))))
      (flet ((run ()
               (%run-ai-agent agent prompt :tools (getf request :tools)
                                           :session session
                                           :durability (and (not draft-p) (getf request :durability))
                                           :on-event #'watch)))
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
