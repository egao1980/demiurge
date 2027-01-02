(in-package #:demiurge/space)

;;; The assistant of a space (docs/ASSISTANT.md): an expert of kind assistant, a member of
;;; kind agent for each person it works for, and its prompt, which is a section. Who asks the
;;; model is the system demiurge (src/assistant.lisp); the commands are the console's.

(defparameter *assistant-prompt-key* "space/assistant/prompt")

(defparameter *assistant-answer-key* "space/assistant/answer"
  "What a correction of an answer is about. There is no such section: an answer is not on the
board.")

(defparameter *assistant-budget* 12000
  "The characters of context of a turn when the entry has no budget.")

(defun %assistant-entry (experts)
  (find :assistant experts :key #'expert-entry-kind))

(defun find-assistant (space)
  "The [[expert]] entry of kind assistant of SPACE, or NIL."
  (%assistant-entry (space-experts space)))

(defun assistant-budget (space)
  "The most characters of context the assistant of SPACE gets in a turn."
  (or (expert-entry-budget (find-assistant space)) *assistant-budget*))

(defun assistant-member (space person)
  "The member the assistant of SPACE is when it works for PERSON, a name: of kind agent, called
`assistant for PERSON`. NIL when the space has no assistant or PERSON is no [[member]] of
kind person. It is found by name (FIND-MEMBER), and not among SPACE-MEMBERS: nobody comes in
as it."
  (find (string person) (%space-assistants space) :key #'assistant-for :test #'string=))

(defun assistant-prompt (space)
  "What the assistant of SPACE is told before anything else, a text; NIL without one. No gate
is asked: it is for the model."
  (when (find-assistant space)
    (or (blackboard-protocol:read-section (%require-open space)
                                          (%section-keyword *assistant-prompt-key*))
        *default-assistant-prompt*)))

(defun %seed-assistant-prompt (space board)
  "Opening: the default, in a space that has no prompt yet."
  (let ((key (%section-keyword *assistant-prompt-key*)))
    (when (and (find-assistant space)
               (not (blackboard-protocol:section-bound-p board key)))
      (%as-instance (space)
        (blackboard-protocol:write-section board key *default-assistant-prompt*)))))

;;; The manifest

(defun %make-assistants (experts members)
  "The members the assistant among EXPERTS is, one for each person of MEMBERS."
  (let ((entry (%assistant-entry experts)))
    (when entry
      (loop for member in members
            when (eq :person (member-kind member))
              collect (make-instance 'space-assistant
                                     :name (format nil "assistant for ~a" (member-name member))
                                     :kind :agent
                                     :roles (expert-entry-roles entry)
                                     :for (member-name member))))))

(defun %with-assistant-section (sections experts)
  "SECTIONS, and the one of the prompt when there is an assistant and no entry for it."
  (let ((key (%section-keyword *assistant-prompt-key*)))
    (if (and (%assistant-entry experts) (not (find key sections :key #'section-key)))
        (append sections (list (make-instance 'space-section :key key :schema "string")))
        sections)))

(defun %check-assistant (experts harnesses path)
  (when (< 1 (count :assistant experts :key #'expert-entry-kind))
    (%manifest-error path "a space has one assistant, and the experts ~{~s~^, ~} are"
                     (loop for expert in experts
                           when (eq :assistant (expert-entry-kind expert))
                             collect (expert-entry-name expert))))
  (let ((expert (%assistant-entry experts)))
    (when expert
      (let ((name (expert-entry-name expert))
            (harness (find (expert-entry-harness expert) harnesses
                           :key #'harness-entry-name :test #'equal)))
        (unless (expert-entry-bundle expert)
          (%manifest-error path "expert ~s of kind ~s needs the key ~s" name "assistant" "bundle"))
        (when (and (expert-entry-budget expert) (not (plusp (expert-entry-budget expert))))
          (%manifest-error path "expert ~s: ~s is not positive" name "budget"))
        (loop for (key value) in (list (list "watch" (expert-entry-watch expert))
                                       (list "sections" (expert-entry-sections expert))
                                       (list "rules" (expert-entry-rules expert))
                                       (list "on-handoff" (expert-entry-on-handoff expert))
                                       (list "on-impasse" (expert-entry-on-impasse expert)))
              when value
                do (%manifest-error path "expert ~s: the key ~s is not for experts of kind ~s"
                                    name key "assistant"))
        (when (and harness (eq :acp (harness-entry-kind harness)))
          (%manifest-error path "expert ~s: an assistant has no harness of kind ~s, since nothing restricts the tools of that agent"
                           name "acp"))))))

;;; For the gate

(defun %person-facts (space member action resource arguments)
  "What the person the assistant MEMBER works for gets for the same request. Nothing for
anybody else."
  (let* ((object (%member-object space member))
         (person (and object (assistant-for object))))
    (when person
      (ecase (policy-protocol:decision-effect
              ;; in a draft its space decides, and the layer of the draft asks about the
              ;; assistant itself
              (%plain-request (or (draft-parent space) space) person action resource
                              :arguments arguments))
        (:permit '())
        (:ask '(("person-asked")))
        (:forbid '(("person-forbidden")))))))

(defun %assistant-lesson-facts (space resource)
  "Is RESOURCE, space/learned/<expert>, about the assistant of SPACE?"
  (let ((assistant (find-assistant space)))
    (and assistant
         (string= resource (%lower (%learned-name (expert-entry-name assistant))))
         '(("assistant-lesson")))))

;;; Learning

(defmethod expert-case-sections (space expert (kind (eql :assistant)))
  (values '() (list *assistant-answer-key*)))

(defun correct-answer (space member &key question context answer reason (expect '() expect-p))
  "An answer of the assistant of SPACE was not right, says MEMBER, for REASON, a text. The
assistant was asked QUESTION, with CONTEXT, and said ANSWER. EXPECT says what the answer should
be, as for CORRECT-ENTRY; without it, not this one. Returns the name of the case, in the section
rejections, which MEMBER must be allowed to write."
  (check-type question string)
  (check-type context string)
  (check-type answer string)
  (check-type reason string)
  (when expect-p
    (%check-expectations space expect))
  (unless (find-assistant space)
    (%lesson-error space nil "the space has no assistant"))
  (unless (find-section space *corrections-key*)
    (%lesson-error space nil "the space declares no section ~(~a~) to keep the case in"
                   *corrections-key*))
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (let* ((board (%require-open space))
           (id (%next-correction space))
           (name (%one-line "correction/~a" id)))
      (with-space-member (space member)
        (blackboard-protocol:update-sections
         board
         (lambda (sections)
           (blackboard-protocol:write-section
            sections *corrections-key*
            (append (blackboard-protocol:read-section sections *corrections-key*)
                    (list (list :entry *assistant-answer-key*
                                :value answer
                                :author (expert-entry-name (find-assistant space))
                                :origin :asserted
                                :reason reason :by (%member-name member)
                                :id id :case name
                                :expect (or expect (list (list :not answer)))
                                :given (list (list "question" question)
                                             (list "context" context)))))))))
      name)))

(defun propose-prompt (space member text &key cases reason)
  "Propose TEXT as the whole prompt of the assistant of SPACE, as MEMBER, who needs the action
propose on space/learned/<assistant>. The rest is as for PROPOSE-RULE. Only a person puts it in
force."
  (let ((assistant (or (find-assistant space)
                       (%lesson-error space nil "the space has no assistant"))))
    (%propose-lesson space member (expert-entry-name assistant) :prompt text cases nil reason)))

(defun %check-new-prompt (space text)
  (when (string= (%canonical-text :prompt text)
                 (%canonical-text :prompt (assistant-prompt space)))
    (%lesson-error space nil "the prompt says that already"))
  (handler-case (%check-value space *assistant-prompt-key*
                              (%section-keyword *assistant-prompt-key*) text)
    (section-schema-error (condition)
      (%lesson-error space nil "~a" condition))))

(defun %prompt-before (space record)
  "The prompt that the lesson RECORD took the place of. LESSON-ERROR when something came after
it that would be lost."
  (let* ((id (getf record :id))
         (newest (first (last (%in-force space (getf record :expert))))))
    (unless (eql id (getf newest :id))
      (%lesson-error space id "suggestion ~a came after it: withdraw that one first"
                     (getf newest :id)))
    (unless (equal (getf record :text) (assistant-prompt space))
      (%lesson-error space id "the prompt was changed since, and would be lost. Change it there instead"))
    (getf newest :before)))
