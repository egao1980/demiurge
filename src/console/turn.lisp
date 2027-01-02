(in-package #:demiurge/console)

;;; A turn of the assistant, and how a command runs as it (docs/ASSISTANT.md, section 3).
;;; The rest is in assistant.lisp; PROGRAM needs these to run a command.

(defstruct turn
  "A question and what came of it. ID: another one for each proposal too, so an old button is
never for a new proposal. STATE: :THINKING; :ANSWERED; :WAITING, for the person to say yes;
:RUNNING; :DONE; :CANCELLED; :FAILED."
  id state question
  ;; the conversation it belongs to when that has no window (conversation.lisp), a text
  session
  ;; the member the assistant is here
  member
  ;; what the model was given besides the question, and what it said
  context reply
  ;; the answer as LINEs, and the objects in it that were in the context, as parts of one
  lines evidence
  ;; the command it named, an invocation, and why it is not taken, in words
  command refusal
  ;; what it would do, a LINE; of a write also the whole value, and what is there now
  words value now
  ;; the version of each section the command names, (NAME VERSION), as it was shown
  basis
  ;; what is said besides: that something changed
  note
  ;; without a window: what came of it, in words
  outcome
  ;; the case the person made of it
  correction)

(defvar *proposal* nil
  "The turn whose command runs now: as the assistant, after its person said yes.")

(defvar *at-once* nil
  "NIL, or a function that is called with what ACT would do off the UI thread, a function that
returns what came of it. A conversation without a window (conversation.lisp) is on a thread of
its own already.")

(defvar *cancelled-p* (constantly nil)
  "A function of no arguments: has the person who waits for what runs now given up?")

(define-condition proposal-changed (console-error)
  ((names :initarg :names :reader proposal-changed-names))
  (:report (lambda (condition stream)
             (format stream "~{~a~^, ~} changed since it was shown."
                     (proposal-changed-names condition)))))

(defun version-now (space name)
  "The version of the section NAME of SPACE, or of (DRAFT NAME), one in a draft of it."
  (if (consp name)
      (handler-case (space:section-version (space:draft-space space (first name)) (second name))
        (space:draft-error () nil))
      (space:section-version space name)))

(defun require-unchanged (space turn)
  "PROPOSAL-CHANGED unless what the command of TURN names is as the person saw it."
  (let ((changed (loop for (name version) in (turn-basis turn)
                       unless (eql version (version-now space name))
                         collect name)))
    (when changed
      (error 'proposal-changed :names changed))))

(defun seen-option (turn name)
  "For SPACE-WRITE: the version of the item NAME the person saw, when TURN is a proposal."
  (let ((seen (and turn (assoc name (turn-basis turn) :test #'equal))))
    (and seen (list :seen (second seen)))))

(defun note-turn (space person turn state &rest details)
  "Keep what became of TURN, off the UI thread. A space that closed meanwhile keeps nothing."
  (handler-case
      (apply #'demiurge:note-assistant-turn space person state
             :turn (turn-id turn) :question (turn-question turn)
             (append (and (turn-reply turn) (list :answer (turn-reply turn)))
                     (and (turn-command turn)
                          (list :command (command:unparse-invocation (turn-command turn))))
                     (and (turn-session turn)
                          (list :session (turn-session turn)
                                ;; who loads the conversation has to be able to read them still
                                :about (loop for (kind name) in (turn-evidence turn)
                                             when (eq :item kind) collect (princ-to-string name))))
                     details))
    (space:space-not-open () nil)))
