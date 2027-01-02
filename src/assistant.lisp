(in-package #:demiurge)

;;; The assistant of a space asks its model (docs/ASSISTANT.md, section 3). What it is asked and
;;; what becomes of the answer is for the app: demiurge/console.

(defmethod ds:start-expert (space expert (kind (eql :assistant)))
  "Nothing runs on the board: the assistant answers when a person asks. Its model has to be there."
  (let ((domain (%require-entry-domain expert)))
    (when domain
      (unless (find-if #'agent-ks-p (expert-ks-set domain))
        (error 'invalid-expert
               :message (format nil "expert ~s: its bundle has no agent"
                                (ds:expert-entry-name expert))))
      expert)))

(defmethod ds:stop-expert (space expert (kind (eql :assistant)))
  nil)

(defun %assistant-ks (space)
  "The agent knowledge source that gives the assistant of SPACE its model, or NIL."
  (let ((entry (ds:find-assistant space)))
    (and entry (space-expert-ks space (ds:expert-entry-name entry)))))

(defun assistant-ready-p (space)
  "Has the open SPACE an assistant with a model?"
  (and (%assistant-ks space) t))

(defun %bare-agent (ks)
  "The model of KS and its settings, and nothing else: no instructions, tools, handoffs or
memory. What the assistant is told is in the space, and what it can do is the app's."
  (let ((agent (agent-ks-agent ks)))
    (agent:make-ai-agent :name (agent:ai-agent-name agent)
                         :backend (agent:ai-agent-backend agent)
                         :settings (agent:ai-agent-settings agent))))

(defun %require-assistant-ks (space)
  (or (%assistant-ks space)
      (error 'invalid-expert
             :message (format nil "the space ~a has no assistant with a model"
                              (ds:space-name space)))))

(defun run-assistant-turn (space person question context &key tools)
  "What the assistant of SPACE answers PERSON, a name, who asks QUESTION: a text. It gets the
prompt of the space, then CONTEXT, a text, then the question, in one turn of its harness. The
turn is made as the member `assistant for PERSON` and has its receipt (HARNESS-TURNS).

TOOLS, agent tools, are none in the console. Of those that an app gives it the turn is offered
what the manifest grants and the gate does not forbid that member, and each call is asked at
the gate and recorded."
  (let* ((ks (%require-assistant-ks space))
         (member (or (ds:assistant-member space person)
                     (error 'invalid-expert
                            :message (format nil "the assistant works for persons, and ~a is none"
                                             person))))
         (harness (%resolve-harness space (ds:expert-entry-name (ds:find-assistant space))
                                    (agent-ks-harness ks))))
    ;; the manifest refuses one at load; a bundle can bring its own
    (when (typep harness 'acp-harness)
      (error 'invalid-expert
             :message "nothing restricts the tools of an ACP agent, so it is no assistant"))
    (getf (run-harness-turn harness space (ds:member-name member)
                            (list :prompt question
                                  :skills (list (ds:assistant-prompt space) context)
                                  :session (format nil "~a/assistant/~a" (ds:space-name space)
                                                   (%turn-id))
                                  :tools tools
                                  :agent (%bare-agent ks)))
          :text)))

(defun try-assistant (space prompt question context)
  "What the assistant of SPACE would answer QUESTION, asked with CONTEXT, when PROMPT is its
prompt. For a trial: it is asked in this process, and no receipt is kept."
  (let ((agent (%bare-agent (%require-assistant-ks space)))
        (text (%model-prompt (list :context (%skills-text (list prompt context))
                                   :prompt question))))
    (flet ((run () (agent:agent-run-text (%run-ai-agent agent text))))
      (if event:*event-loop* (run) (call-with-event-loop #'run)))))

;;; What was asked, proposed and done

(defun %assistant-journal (space)
  (when (and space (not (ds:space-anonymous-p space)))
    (values (bbj:board-journal (ds:space-board space))
            (format nil "~a/assistant-turns" (ds:space-name space)))))

(defun note-assistant-turn (space person state &rest details)
  "Keep in the journal of SPACE that a turn of the assistant of PERSON, a name, came to STATE, a
keyword. DETAILS is a plist: what belongs to it, as text, and :TURN, which says what belongs
together."
  (multiple-value-bind (journal task) (%assistant-journal space)
    (when journal
      (task-protocol:append-event
       journal
       (task-protocol:make-effect-receipt
        :name "assistant-turn" :task-id task :idempotency-key (%turn-id)
        :payload (list* :person person :state state :time (get-universal-time) details)))
      state)))

(defun assistant-turns (space)
  "What NOTE-ASSISTANT-TURN kept in SPACE, oldest first, plists. Like HARNESS-TURNS it asks no
gate: it has what persons asked, so no wire serves it."
  (multiple-value-bind (journal task) (%assistant-journal space)
    (when journal
      (loop for event in (task-protocol:journal-events journal task)
            when (task-protocol:effect-receipt-p event)
              collect (task-protocol:effect-receipt-payload event)))))
