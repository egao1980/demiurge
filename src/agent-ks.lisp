(in-package #:demiurge)

(defclass native-harness () ())

(defgeneric run-harness-turn (harness space expert request &key on-event)
  (:documentation "Run one expert turn and deliver turn-tagged updates to ON-EVENT."))

(defgeneric harness-capabilities (harness)
  (:documentation "The optional features HARNESS supports.")
  (:method (harness) nil))

(defgeneric interrupt-harness-turn (harness turn)
  (:documentation "Request cancellation of TURN, returning true if requested.")
  (:method (harness turn) nil))

(defclass agent-ks (bb:knowledge-source)
  ((harness :initarg :harness :reader agent-ks-harness
            :initform (make-instance 'native-harness))
   (projection :initarg :projection :reader agent-ks-projection :initform nil)
   (agent :initarg :agent :accessor agent-ks-agent)
   (watch :initarg :watch :accessor agent-ks-watch :initform '(:prompt))
   (prompt-key :initarg :prompt-key :accessor agent-ks-prompt-key
               :initform :prompt)
   (result-key :initarg :result-key :accessor agent-ks-result-key
               :initform :result)
   (memory :initarg :memory :accessor agent-ks-memory :initform nil)
   (steering :initarg :steering :accessor agent-ks-steering :initform nil)
   (catalogue :initarg :catalogue :accessor agent-ks-catalogue :initform nil)
   ;; :UNRESTRICTED, or the names the KS is granted: it is offered only the
   ;; tools one of them names (TOOL-GRANT-MATCHES-P)
   (tool-grants :initarg :tool-grants :accessor agent-ks-tool-grants
                :initform :unrestricted)
   (mcp-peer :initarg :mcp-peer :accessor agent-ks-mcp-peer :initform nil)
   (durability :initarg :durability :accessor agent-ks-durability :initform nil)
   (chronicle :initarg :chronicle :accessor agent-ks-chronicle :initform nil)))

(defun agent-ks-p (x)
  (typep x 'agent-ks))

(defun make-agent-ks (&key name agent (watch '(:prompt))
                        (prompt-key :prompt) (result-key :result)
                        memory steering catalogue mcp-peer durability
                        chronicle (harness (make-instance 'native-harness))
                        projection (tool-grants :unrestricted)
                        (priority 0) (version "0.1.0"))
  (check-type agent agent:ai-agent)
  (check-type tool-grants (or (eql :unrestricted) list))
  (make-instance 'agent-ks
                 :name name
                 :harness harness :projection projection
                 :agent agent
                 :watch (copy-list watch)
                 :prompt-key prompt-key
                 :result-key result-key
                 :memory memory
                 :steering (and steering (steer:coerce-steering steering))
                 :catalogue catalogue
                 :tool-grants tool-grants
                 :mcp-peer mcp-peer
                 :durability durability
                 :chronicle chronicle
                 :priority priority
                 :version version))

(defgeneric ks-watch-keys (ks)
  (:documentation "Section keys the KS watcher requires. Default none.")
  (:method (ks)
    (declare (ignore ks))
    nil)
  (:method ((ks agent-ks))
    (copy-list (agent-ks-watch ks)))
  (:method ((ks demiurge/space:function-ks))
    (copy-list (demiurge/space:function-ks-watch ks))))

(defvar *trial-restricted-catalogue* nil
  "Restricted catalogue bound for an improvement trial. Preferred over the
   expert/principal catalogue when constructing candidate tools.")

(defun collect-agent-ks-tools (ks &key catalogue steering mcp-peer)
  "Capability ops + skill-tool sources + optional MCP source.
   A bound *TRIAL-RESTRICTED-CATALOGUE* wins so sandboxed trials do not
   inherit side-effecting ops from the expert catalogue."
  (append (catalogue-function-tools
           (or catalogue
               *trial-restricted-catalogue*
               (agent-ks-catalogue ks)))
          (%skill-tool-sources
           (or steering (agent-ks-steering ks)))
          (let ((src (%maybe-mcp-source (or mcp-peer (agent-ks-mcp-peer ks)))))
            (and src (list src)))))

(defun %ks-inputs (ks)
  "The sections that KS answers: its prompt and what it watches."
  (adjoin (agent-ks-prompt-key ks) (agent-ks-watch ks)))

(defun %answered-p (ks blackboard)
  "Has the space of BLACKBOARD the answer of KS from a draft, or the draft from its space? In
the workspace of an impasse nothing is answered yet."
  (let ((space (ds:board-space blackboard)))
    (and space
         (eq blackboard (ds:space-board space))
         (ds:answered-p space (%space-member-for space blackboard ks)
                               (%ks-inputs ks) (agent-ks-result-key ks)))))

(defmethod bb:ks-precondition ((ks agent-ks) blackboard)
  (and (every (lambda (key) (bb:section-bound-p blackboard key))
              (agent-ks-watch ks))
       (not (%answered-p ks blackboard))))

(defvar *event-backend-maker* :auto
  "Event-backend constructor. :AUTO is libuv's; NIL forces missing.")

(defun %event-backend-maker ()
  (cond
    ((eq *event-backend-maker* :auto) #'event-backend-libuv:make-libuv-backend)
    ((eq *event-backend-maker* nil) nil)
    ((functionp *event-backend-maker*) *event-backend-maker*)
    (t (lambda () *event-backend-maker*))))

(defun call-with-event-loop (thunk)
  "Bind a fresh event loop on THIS thread. KSAR workers do not inherit specials."
  (let ((maker (%event-backend-maker)))
    (unless maker
      (setf maker
            (restart-case
                (error 'missing-event-backend :message "bind an event backend")
              (use-value (fn)
                :report "Use a supplied event-backend constructor"
                (cond
                  ((functionp fn) fn)
                  (t (lambda () fn)))))))
    (let* ((eb (funcall maker))
           (el (event:make-event-loop eb)))
      (unwind-protect
           (event:with-event-backend (eb)
             (event:with-event-loop-var (el)
               (funcall thunk)))
        ;; it has threads and descriptors of its own
        (event:close-event-loop eb el)))))

(defun %chronicle-member (ks blackboard)
  "The member whose chronicle on the board KS keeps, or NIL: the space of BLACKBOARD has
the section memory/chronicle, and KS was not given a store. Second value: the space."
  (let ((space (ds:board-space blackboard)))
    (and space
         (null (agent-ks-chronicle ks))
         (ds:find-section space :memory/chronicle)
         (values (%space-member-for space blackboard ks) space))))

(defun %chronicle-store (ks blackboard)
  "Where KS keeps its turns: the store it was given; the sections memory/chronicle/* of a
space that has them; the store of the image; or NIL. In a draft only the sections, which are
the draft's."
  (flet ((on-the-board ()
           (multiple-value-bind (member space) (%chronicle-member ks blackboard)
             (and member (ds:make-space-memory-store space member)))))
    (let ((space (ds:board-space blackboard)))
      (if (and space (ds:draft-parent space))
          (on-the-board)
          (or (agent-ks-chronicle ks)
              (on-the-board)
              *chronicle-store*
              mem:*memory-store*)))))

(defun %ks-name-string (ks)
  "Symbols downcase (memory-protocol identity match is STRING=)."
  (let ((name (bb:ks-name ks)))
    (etypecase name
      (string name)
      (symbol (string-downcase (symbol-name name))))))

(defun %chronicle-identity (ks blackboard)
  (or (values (%chronicle-member ks blackboard))
      (let ((domain (%domain-for-board blackboard)))
        (or (and domain (expert-name domain))
            (%ks-name-string ks)
            "default"))))

(defun %chronicle-session (ks session)
  "Chronicle session: the request session (H6 isolation) when bound,
   otherwise the KS name so a bare board still gets a stable key."
  (cond
    ((and session (plusp (length (string session)))) (string session))
    (ks (%ks-name-string ks))
    (t "default")))

(defun %prepare-prompt-with-memory (ks blackboard prompt session)
  (let ((store (%chronicle-store ks blackboard)))
    (if (null store)
        prompt
        (let ((identity (%chronicle-identity ks blackboard))
              (tenant (%chronicle-tenant)))
          (chronicle-turns store prompt
                           :identity identity
                           :tenant tenant
                           :session (%chronicle-session ks session))
          (inject-memory-state store prompt
                               :identity identity
                               :tenant tenant)))))

(defun %chronicle-run (ks blackboard run session)
  (let ((store (%chronicle-store ks blackboard)))
    (when (and store run (agent:agent-run-p run))
      (let* ((identity (%chronicle-identity ks blackboard))
             (tenant (%chronicle-tenant))
             (text (agent:agent-run-text run)))
        (when (and text (plusp (length text)))
          (chronicle-turns store (list (llm:assistant-turn text))
                           :identity identity
                           :tenant tenant
                           :session (%chronicle-session ks session)
                           :actor identity))))))

(defun %session-window-turns ()
  (demiurge-config-session-window-turns (current-demiurge-config)))

(defun %ensure-agent-memory (ks agent)
  "Attach a memory object if the agent has none. Session identity is
   passed per run — never key shared domain memory by KS name."
  (unless (agent:ai-agent-memory agent)
    (setf (agent:ai-agent-memory agent)
          (or (agent-ks-memory ks)
              (conv:make-window-memory
               :window-size (%session-window-turns)))))
  (agent:ai-agent-memory agent))

(defun %ensure-agent-steering (ks agent)
  (let ((steering (or (agent:ai-agent-steering agent)
                      (agent-ks-steering ks))))
    (when steering
      (setf (agent:ai-agent-steering agent)
            (steer:coerce-steering steering)))
    (agent:ai-agent-steering agent)))

(defun %run-ai-agent (agent prompt &key tools session durability on-event)
  (let ((keys (append (when on-event (list :on-event on-event))
                      (when tools (list :tools tools))
                      (when session (list :session session))
                      (when durability (list :durability durability)))))
    (call-with-agent-observe agent
                             (lambda ()
                               (apply #'agent:run-ai-agent agent prompt keys)))))

(defun %turn-mentions-p (turns needle)
  (let ((needle (and needle (princ-to-string needle))))
    (and needle
         (plusp (length needle))
         (some (lambda (tr)
                 (let ((text (or (ignore-errors (llm:turn-text tr))
                                 (ignore-errors (princ-to-string tr)))))
                   (and text (search needle text))))
               (if (listp turns) turns (and turns (list turns)))))))

(defun %record-session-exchange (ks prompt run session)
  "Persist prompt+result on SESSION when the agent loop remembered nothing
   usable. run-ai-agent :replace t with empty AGENT-RUN-TURNS would otherwise
   leave an isolated-but-empty store (H6 CI)."
  (when (and session (plusp (length (string session))))
    (let* ((agent (agent-ks-agent ks))
           (mem (%ensure-agent-memory ks agent))
           (store (and mem (conv:memory-store mem)))
           (existing (and store (ignore-errors (conv:load-session store session))))
           (needle (let ((s (princ-to-string (or prompt ""))))
                     (subseq s 0 (min (length s) 32))))
           (text (cond
                   ((and run (agent:agent-run-p run))
                    (or (agent:agent-run-text run) ""))
                   ((stringp run) run)
                   (t ""))))
      (when (and mem store (plusp (length needle))
                 (not (%turn-mentions-p existing needle)))
        (conv:remember mem
                       (list (llm:user-turn (princ-to-string prompt))
                             (llm:assistant-turn (princ-to-string text)))
                       :session session)))))

(defun %execute-agent-ks (ks blackboard)
  (let* ((agent (agent-ks-agent ks))
         (space (ds:board-space blackboard))
         ;; as they are before the model is asked
         (grounds (and space (eq blackboard (ds:space-board space))
                       (ds:answer-grounds space (%ks-inputs ks))))
         (prompt (bb:read-section blackboard (agent-ks-prompt-key ks)))
         (steering (%ensure-agent-steering ks agent))
         ;; the domain of the space expert that owns KS, else the board's
         (domain (or (nth-value 1 (%ks-owner blackboard ks))
                     (%domain-for-board blackboard)))
         (catalogue (or *trial-restricted-catalogue*
                        (catalogue-for-request domain)
                        (agent-ks-catalogue ks)))
         (tools (collect-agent-ks-tools ks :catalogue catalogue
                                           :steering steering :mcp-peer (agent-ks-mcp-peer ks)))
         (member (if space (%space-member-for space blackboard ks) (%ks-name-string ks)))
         (harness (%resolve-harness space member (agent-ks-harness ks)))
         (session (current-request-session-key)))
    (%ensure-agent-memory ks agent)
    (let* ((result (run-harness-turn
                    harness space member
                    (list :prompt prompt :session session :agent agent
                          :projection (agent-ks-projection ks) :tools tools
                          :durability (agent-ks-durability ks)
                          :skills (and space (ds:learned-skills space member))
                          :sections (cons (agent-ks-result-key ks) (%ks-inputs ks))
                          :ks ks :board blackboard)))
           (run (getf result :run)))
      (when run
        (%chronicle-run ks blackboard run session)
        (unless (and space (ds:draft-parent space))
          (%record-session-exchange ks prompt run session)))
      (ds:write-checked-section blackboard (agent-ks-result-key ks)
                                (or (getf result :text) run)
                                :grounds grounds)
      (or run result))))

(defmethod bb:ks-execute ((ks agent-ks) blackboard)
  (call-with-ksar-observe ks
    (lambda ()
      (call-with-durable-ksar blackboard ks
                              (lambda ()
                                (%execute-agent-ks ks blackboard))))))

(defmethod bb:ks-postcondition ((ks agent-ks) blackboard result)
  (declare (ignore result))
  (bb:section-bound-p blackboard (agent-ks-result-key ks)))
