(in-package #:demiurge/console)

;;; A person's conversation with the space in a program that has no window of ours, such as an
;;; editor (docs/ACP-AGENT.md). The questions, answers, proposals and rules are the ones at the
;;; foot of the console (assistant.lisp), on the thread of the caller.

(define-condition not-a-person (not-a-member)
  ()
  (:report (lambda (condition stream)
             (format stream "~a is no person in the space ~a, and only a person has a conversation with it."
                     (not-a-member-name condition) (not-a-member-space condition)))))

(define-condition not-waiting (console-error)
  ()
  (:report "That does not wait for you any more."))

(defclass conversation ()
  ((console :initarg :console :reader conversation-console)
   (id :initarg :id :reader conversation-id
       :documentation "A text. The record of the space has it with each turn.")
   (model :initform (make-model) :reader conversation-model
          :documentation "What the assistant needs of a console: what was said earlier.")
   (waiting :initform nil :accessor conversation-waiting
            :documentation "The TURN with the proposal that waits for a yes, or NIL."))
  (:documentation "See MAKE-CONVERSATION."))

(defun conversation-space (conversation)
  (console-space (conversation-console conversation)))

(defun conversation-person (conversation)
  (console-member (conversation-console conversation)))

(defun make-conversation (space member id)
  "The conversation ID, a text, of MEMBER, the name of a person, with the open SPACE. What the
record of the space has of it is what was said earlier. NOT-A-PERSON for another kind of member."
  (let ((entry (manifest-member space member)))
    (unless (and entry (person-p entry))
      (error 'not-a-person :name member :space (space:space-name space))))
  (let* ((conversation (make-instance 'conversation :console (make-console space member) :id id))
         (model (conversation-model conversation))
         (record (conversation-record conversation)))
    (setf (model-turn-count model) (length record)
          (model-earlier model)
          (loop for exchange in (reverse record)
                repeat *earlier*
                unless (getf exchange :withheld)
                  collect (list (getf exchange :question) (getf exchange :answer))))
    conversation))

(defun conversation-record (conversation)
  "What the space has on record of CONVERSATION, oldest first: plists of :QUESTION, :ANSWER and
:OUTCOMES, texts. An answer about an item that its person may not read any more is not in it, and
the plist has :WITHHELD. Nothing for the conversation of somebody else."
  (let ((space (conversation-space conversation))
        (person (conversation-person conversation))
        (exchanges '()))
    (loop for kept in (demiurge:assistant-turns space)
          when (and (equal person (getf kept :person))
                    (equal (conversation-id conversation) (getf kept :session)))
            do (case (getf kept :state)
                 ((:answered :proposed :refused)
                  (let ((withheld (notevery (lambda (name) (readable-p space person name))
                                            (coerce (getf kept :about) 'list))))
                    (push (list :question (getf kept :question)
                                :answer (if withheld
                                            "(This answer is about something you may not read any more.)"
                                            (or (getf kept :answer) ""))
                                :withheld withheld :outcomes '())
                          exchanges)))
                 (:cancelled
                  ;; the answer was not waited for, or the proposal was not taken
                  (if (and exchanges (getf kept :command))
                      (push "Cancelled. Nothing was done." (getf (first exchanges) :outcomes))
                      (push (list :question (getf kept :question) :answer "(Cancelled.)"
                                  :withheld nil :outcomes '())
                            exchanges)))
                 (t (when (and exchanges (getf kept :outcome)
                               (not (getf (first exchanges) :withheld)))
                      (push (getf kept :outcome) (getf (first exchanges) :outcomes))))))
    (nreverse exchanges)))

(defun fresh-model (conversation)
  "The model of CONVERSATION with the space as its person may see it now."
  (let ((model (conversation-model conversation)))
    (setf (model-snapshot model)
          (project-space (conversation-space conversation) (conversation-person conversation) nil))
    model))

(defun conversation-assistant (conversation)
  "The name of the member who acts after a yes: the assistant, or the person in a space that has
no assistant."
  (let ((member (space:assistant-member (conversation-space conversation)
                                        (conversation-person conversation))))
    (if member (space:member-name member) (conversation-person conversation))))

(defun conversation-commands (conversation)
  "What can be named in CONVERSATION now: (NAME WHAT-IT-DOES ARGUMENTS), texts; none of those that
are for a person at the console."
  (let* ((console (conversation-console conversation))
         (space (conversation-space conversation))
         (member (conversation-assistant conversation))
         (seen (project-space space member nil)))
    (loop for command in (offered-commands console (fresh-model conversation))
          when (command-targets space seen member command)
            collect (list (command:command-external-name command)
                          (command:command-documentation command)
                          (format nil "~{~a~^ ~}"
                                  (mapcar (lambda (argument)
                                            (format nil "~:[~a~;[~a]~]"
                                                    (command:argument-optional-p argument)
                                                    (string-downcase (command:argument-name argument))))
                                          (command:command-arguments command)))))))

(defun conversation-needs (conversation)
  "How many things wait for the person in the console."
  (length (snapshot-needs (model-snapshot (fresh-model conversation)))))

;;; Asking

(defun take-turn (conversation turn)
  "TURN is over, or waits for a yes. Returns it."
  (let ((model (conversation-model conversation)))
    (push (list (turn-question turn) (turn-reply turn)) (model-earlier model))
    (setf (model-earlier model)
          (subseq (model-earlier model) 0 (min *earlier* (length (model-earlier model))))
          (conversation-waiting conversation) (and (eq :waiting (turn-state turn)) turn))
    turn))

(defun converse (conversation question &key command attached tools (cancelled-p (constantly nil)))
  "One turn of CONVERSATION: what the assistant answers QUESTION, a text. Returns the TURN.
Its state is :ANSWERED, or :WAITING when it has a proposal: see CONFIRM-PROPOSAL and
DROP-PROPOSAL. A proposal that waited is off.

COMMAND: a line that names a command, taken as if the assistant had named it, and no model is
asked. ATTACHED: texts that came with the question, which are data. TOOLS: as for
DEMIURGE:RUN-ASSISTANT-TURN. CANCELLED-P: a function of no arguments; when it is true the answer
is not taken, and NIL is returned."
  (let* ((console (conversation-console conversation))
         (space (conversation-space conversation))
         (person (conversation-person conversation))
         (model (fresh-model conversation))
         (member (conversation-assistant conversation))
         (turn (make-turn :id (next-turn-id model) :state :thinking :question question
                          :session (conversation-id conversation) :member member)))
    (setf (conversation-waiting conversation) nil)
    (cond (command
           (take-turn conversation
                      (take-reply console model turn (seen-by-assistant space member) nil
                                  (format nil "> ~a" (one-line command)))))
          ((not (assistant-p console))
           (setf (turn-state turn) :answered
                 (turn-lines turn)
                 (list (make-line 0 "This space has no assistant, so only its commands work here. They start with a /.")))
           turn)
          (t
           (let* ((seen (seen-by-assistant space member))
                  (context (assistant-context console model space seen (model-snapshot model)
                                              member question (mapcar #'quoted-whole attached)))
                  (reply (or (demiurge:run-assistant-turn space person question context :tools tools)
                             "")))
             (unless (funcall cancelled-p)
               (take-turn conversation (take-reply console model turn seen context reply))))))))

(defun quoted-whole (text)
  "All of TEXT as data: in quotes and on one line."
  (quoted text most-positive-fixnum))

(defun give-up (conversation question)
  "Keep that the person did not wait for the answer to QUESTION."
  (note-turn (conversation-space conversation) (conversation-person conversation)
             (make-turn :id (next-turn-id (conversation-model conversation)) :question question
                        :session (conversation-id conversation))
             :cancelled))

;;; The answer, in words

(defun turn-texts (turn)
  "The answer of TURN as texts, one for each line: what was said, why a command it names is not
taken, and what is behind it."
  (append
   (mapcar #'line-text (turn-lines turn))
   (and (turn-refusal turn) (list (turn-refusal turn)))
   ;; of a command that is not taken there is nothing to back, and what was typed is no answer
   (and (turn-context turn) (or (turn-lines turn) (null (turn-refusal turn)))
        (list (if (turn-evidence turn)
                  (line-text (apply #'make-line 0 "On record: "
                                    (append (and-parts (turn-evidence turn)) (list "."))))
                  "Nothing on record is behind this answer.")))))

(defun entry-texts (entry)
  (cond ((null entry) (list "It is not there for you to read."))
        ((entry-present entry)
         (list (format nil "~a says:" (entry-name entry))
               (value-text (entry-value entry) :right-margin nil)))
        (t (list (format nil "~a says nothing yet." (entry-name entry))))))

(defun draft-page (snapshot view)
  "All that the draft of VIEW, see DRAFT-VIEW, would do, as texts."
  (if (null view)
      (list "There is no such draft for you to read.")
      (append
       (list (format nil "~a, by ~a.~@[ ~a~]" (getf view :title) (getf view :by) (getf view :note)))
       (loop for change in (getf view :changes)
             for name = (getf change :key)
             append (if (eq :remove (getf change :kind))
                        (list (format nil "~a would be taken off. It said: ~a" name
                                      (value-text (getf change :was) :right-margin nil)))
                        (list* (format nil "~a would ~:[change~;be new~], by ~a. It would say: ~a"
                                       name (getf change :new) (getf change :by)
                                       (value-text (getf change :value) :right-margin nil))
                               (and (not (getf change :new))
                                    (list (format nil "It said: ~a"
                                                  (value-text (getf change :was)
                                                              :right-margin nil)))))))
       (loop for change in (getf view :follows)
             collect (line-text (follow-line snapshot change)))
       (loop for why in (getf view :stops)
             collect (line-text (stop-line view why))))))

(defun look-texts (conversation turn)
  "What the command of TURN, which only looks at something, shows its person, as texts."
  (let* ((console (conversation-console conversation))
         (space (conversation-space conversation))
         (person (conversation-person conversation))
         (model (copy-model (fresh-model conversation))))
    (let ((*proposal* turn) (*at-once* #'funcall))
      (run-command console model (turn-command turn)))
    (let* ((detail (model-detail model))
           (snapshot (project-space space person detail)))
      (ecase (first detail)
        (:show (entry-texts (find-entry snapshot (second detail))))
        ((:how :why :ran)
         (loop for line in (snapshot-lines snapshot)
               collect (format nil "~a~a" (make-string (* 2 (line-depth line))
                                                       :initial-element #\Space)
                               (line-text line))))
        (:lesson
         (let ((lesson (lesson-of snapshot (second detail))))
           (if lesson
               (list (format nil "~a suggests this ~a for ~a. ~a" (getf lesson :by)
                             (lesson-kind-word lesson) (getf lesson :expert)
                             (lesson-state-words lesson))
                     (getf lesson :text))
               (list "There is no such suggestion for you to read."))))
        ((:draft :drafts)
         (loop for (nil . view) in (snapshot-draft-views snapshot)
               append (draft-page snapshot view)))
        (:drafted (entry-texts (getf (snapshot-drafted snapshot) :entry)))))))

(defun turn-looks-p (turn)
  "Did TURN name a command that only looks at something? See LOOK-TEXTS."
  (and (eq :answered (turn-state turn)) (turn-command turn) t))

(defun proposal-words (turn)
  "What the proposal of TURN would do: a sentence, with its objects."
  (line-text (turn-words turn)))

(defun proposal-change (turn)
  "Of a proposal to write an item: its name, the whole new value and what it says now, texts; or
NIL."
  (and (turn-value turn) (turn-now turn)
       (values (first (command-names (turn-command turn))) (turn-value turn) (turn-now turn))))

(defun proposal-texts (conversation turn)
  "What the person has to read before a yes, besides PROPOSAL-WORDS: what changed since it was
shown before, what the item says now and would say, and all that a draft would do."
  (let ((draft (getf (rest (turn-command turn)) :draft)))
    (append
     (and (turn-note turn) (list (turn-note turn)))
     (and (turn-now turn) (list (format nil "It says now: ~a" (turn-now turn))))
     (and (turn-value turn) (list (format nil "It would say: ~a" (turn-value turn))))
     (and draft
          (let* ((space (conversation-space conversation))
                 (person (conversation-person conversation)))
            (draft-page (project-space space person nil) (draft-view space person draft)))))))

;;; The yes and the no

(defun require-waiting (conversation turn)
  (unless (and turn (eq turn (conversation-waiting conversation)))
    (error 'not-waiting))
  (setf (conversation-waiting conversation) nil))

(defun ended (turn state outcome)
  (let ((turn (copy-turn turn)))
    (setf (turn-state turn) state
          (turn-outcome turn) outcome)
    turn))

(defun drop-proposal (conversation turn)
  "The person said no to the proposal of TURN."
  (require-waiting conversation turn)
  (note-turn (conversation-space conversation) (conversation-person conversation) turn :cancelled)
  (ended turn :cancelled "Cancelled. Nothing was done."))

(defun confirm-proposal (conversation turn &key (cancelled-p (constantly nil)))
  "The person said yes to the proposal of TURN as it was shown. Returns a TURN with the
TURN-OUTCOME, a text, and the state :DONE or :FAILED; or :WAITING again, when what the command
names changed meanwhile. Then nothing was done, and the new turn shows what is there now.

Where the rules ask a person the request is among the approvals of the space, and this waits for
the answer; CANCELLED-P, a function of no arguments, is looked at meanwhile."
  (require-waiting conversation turn)
  (let* ((console (conversation-console conversation))
         (space (conversation-space conversation))
         (model (copy-model (fresh-model conversation)))
         (turn (ended turn :running nil))
         (ran nil) (result nil))
    (if (eq :forbid (command-effect-for console model (turn-command turn) "agent"))
        (ended turn :failed "That cannot be done now.")
        (progn
          (handler-case
              (let ((*proposal* turn)
                    (*cancelled-p* cancelled-p)
                    (*at-once* (lambda (run) (setf ran t result (funcall run)))))
                (run-command console model (turn-command turn)))
            (error (condition)
              (setf ran t result (list :failed (format nil "That did not work: ~a" condition)))))
          (destructuring-bind (kind &optional said &rest rest) (if (consp result) result (list nil result))
            (declare (ignore rest))
            (case kind
              (:changed
               (let ((again (copy-turn turn)))
                 (setf (turn-id again) (next-turn-id (conversation-model conversation))
                       (turn-note again)
                       (format nil "~{~a~^, ~} changed since you saw this. Nothing was done. Look again."
                               (mapcar #'shown-name said)))
                 (setf (conversation-waiting conversation)
                       (shown-proposal space (turn-member again) again))))
              ((nil :moved) (if ran
                                (ended turn :done (or said "Done."))
                                (ended turn :failed (model-notice model))))
              ((:conflict :closing)
               (ended turn :failed (format nil "~a Go on with it in the console." said)))
              (t (ended turn :failed said))))))))
