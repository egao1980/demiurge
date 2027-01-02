(in-package #:demiurge/console)

;;; What a person and an agent can do here, declared once (command-protocol): the buttons,
;;; the palette, the forms and the agent's list come from these.
;;;
;;; An argument that takes an object of the screen says which with :ANNOTATIONS
;;; (:CONSOLE (:PRESENTS type)). TYPE is :ENTRY, :EXPERT or :APPROVAL. A click on such an
;;; object fills it (program.lisp).

(define-condition console-error (error) ()
  (:documentation "The console cannot do what it was asked to."))

(define-condition not-a-member (console-error)
  ((name :initarg :name :reader not-a-member-name)
   (space :initarg :space :reader not-a-member-space))
  (:report (lambda (condition stream)
             (format stream "~s is no member of the space ~a: its manifest has no such [[member]]."
                     (not-a-member-name condition) (not-a-member-space condition)))))

(define-condition cannot-reject (console-error)
  ((entry :initarg :entry :reader cannot-reject-entry)
   (reason :initarg :reason :reader cannot-reject-reason))
  (:report (lambda (condition stream)
             (format stream "~a cannot be corrected: ~a" (cannot-reject-entry condition)
                     (cannot-reject-reason condition)))))

(define-condition unreadable-value (console-error)
  ((text :initarg :text :reader unreadable-value-text)
   (entry :initarg :entry :reader unreadable-value-entry))
  (:report (lambda (condition stream)
             (format stream "~a takes Lisp data: one form, with texts in quotes. This is not one: ~a"
                     (unreadable-value-entry condition) (unreadable-value-text condition)))))

;;; Who may. What a member may do to the space is for the gate of the space; these say only
;;; what is for a person, whatever the gate says.

(policy:defpolicy for-people ()
  (permit :id "person" :when (caller "person"))
  (default (forbid :id "else" :feedback "Only a person does this.")))

(policy:defpolicy for-idle-experts ()
  (forbid :id "scheduled" :when (experts "scheduled")
          :feedback "The helpers of this space work by themselves.")
  (permit :id "person" :when (caller "person"))
  (default (forbid :id "else" :feedback "Only a person does this.")))

(command:define-command-group space-console () (:label "Space"))

(command:define-command show-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The item to show"))
  (:documentation "Show an item: what it says and where it comes from") (:label "Look at it")
  (:groups space-console) (:effect :read))

(command:define-command how-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The item to explain"))
  (:documentation "How do we know it: who made it, from what, down to what somebody wrote")
  (:label "How do we know?")
  (:groups space-console) (:effect :read))

(command:define-command why-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The item to explain"))
  (:documentation "What is it for: who reads it and what rests on it")
  (:label "What is it for?")
  (:groups space-console) (:effect :read))

(command:define-command why-ran
    ((expert string :min-length 1 :annotations (:console (:presents :expert))
                    :description "The helper"))
  (:documentation "Why a helper ran when it did") (:label "Why did it run?")
  (:groups space-console) (:effect :read))

(command:define-command write-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The item to change")
     (value string :optional t
                   :description "What it should say: a text, or Lisp data for an item that is not a text. Without it, a form for the item opens"))
  (:documentation "Change what an item says") (:label "Change...")
  (:groups space-console))

(command:define-command conclude-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The item to write")
     (support string :min-length 1 :annotations (:console (:presents :entry))
                     :description "The items it rests on, with spaces between them")
     (value string :description "What it should say"))
  (:documentation "Write an item and say which items it rests on") (:label "Conclude...")
  (:groups space-console))

(command:define-command reject-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The item that is wrong")
     (reason string :optional t
                    :description "What is wrong with it. Without it, a form for the item opens")
     (expect string :optional t
                    :description "What it should be, as Lisp data: (:is value), (:has row), (:lacks row), or a list of them"))
  (:documentation "Say that an item is wrong, and what should be there. The correction is kept")
  (:label "This is wrong...") (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command approve-request
    ((id integer :annotations (:console (:presents :approval)) :description "The request"))
  (:documentation "Allow what was asked, once") (:label "Allow")
  (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command deny-request
    ((id integer :annotations (:console (:presents :approval)) :description "The request")
     (note string :optional t :description "Why not"))
  (:documentation "Refuse what was asked") (:label "Refuse")
  (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command run-experts ()
  (:documentation "Let the helpers work until nothing is left to do")
  (:label "Let the helpers work")
  (:groups space-console) (:enabled-when (policy for-idle-experts)))

(command:define-command show-lesson
    ((id integer :description "The number of the suggestion"))
  (:documentation "Show a suggestion and how its trial went") (:label "Look at it")
  (:groups space-console) (:effect :read))

(command:define-command try-lesson
    ((id integer :description "The number of the suggestion"))
  (:documentation "Try a suggestion on the corrections; nothing else changes")
  (:label "Try it") (:groups space-console))

(command:define-command accept-lesson
    ((id integer :description "The number of the suggestion"))
  (:documentation "Put a suggestion that passed its trial in force") (:label "Put in force")
  (:groups space-console))

(command:define-command reject-lesson
    ((id integer :description "The number of the suggestion")
     (reason string :min-length 1 :description "What is wrong with it"))
  (:documentation "Turn down a suggestion that is not in force") (:label "Turn down...")
  (:groups space-console))

(command:define-command retire-lesson
    ((id integer :description "The number of the suggestion")
     (reason string :min-length 1 :description "Why it is withdrawn"))
  (:documentation "Withdraw a suggestion that is in force") (:label "Withdraw...")
  (:groups space-console))

;;; Drafts (drafts.lisp)

(command:define-command show-draft
    ((draft integer :description "The number of the draft"))
  (:documentation "Show what a draft would change, what would follow and what was only intended")
  (:label "Look at it")
  (:groups space-console) (:effect :read))

(command:define-command compare-drafts
    ((draft integer :description "The number of a draft")
     (other integer :description "The number of the one beside it"))
  (:documentation "Show two drafts side by side") (:label "Put side by side...")
  (:groups space-console) (:effect :read))

(command:define-command show-drafted
    ((draft integer :description "The number of the draft")
     (entry string :min-length 1 :description "The item to show"))
  (:documentation "Show an item as it is in a draft") (:label "Look at it in the draft...")
  (:groups space-console) (:effect :read))

(command:define-command write-drafted
    ((draft integer :description "The number of the draft")
     (entry string :min-length 1 :description "The item to change")
     (value string :optional t
                   :description "What it should say, as for write-entry. Without it, a form for the item opens"))
  (:documentation "Change what an item says in a draft, and not in the space")
  (:label "Change it in the draft...")
  (:groups space-console))

(command:define-command accept-draft
    ((draft integer :description "The number of the draft")
     (seen string :optional t
                  :description "The state of it that was read, such as 41-77. Without it the draft is shown, and not accepted"))
  (:documentation "Bring what a draft changes into the space. Runs none of the calls that were only intended in it")
  (:label "Accept")
  (:groups space-console))

(command:define-command reject-draft
    ((draft integer :description "The number of the draft")
     (reason string :min-length 1 :description "What is wrong with it"))
  (:documentation "Turn a draft down: it is over, and nothing of it reaches the space")
  (:label "Turn down...")
  (:groups space-console))

(command:define-command return-draft
    ((draft integer :description "The number of the draft")
     (text string :min-length 1 :description "What should be different"))
  (:documentation "Send a draft back to who works in it, with a sentence on what should be different")
  (:label "Ask for changes...")
  (:groups space-console))

(command:define-command refresh-draft
    ((draft integer :description "The number of the draft")
     (keep string :optional t
                  :description "Items that changed in both, whose value in the draft holds")
     (take string :optional t
                  :description "Items that changed in both, whose value in the space holds"))
  (:documentation "Start a draft from the space as it is now, with its changes on top. Accepts nothing")
  (:label "Bring up to date")
  (:groups space-console))

(command:define-command open-draft
    ((title string :min-length 1 :description "What it is for, in a few words"))
  (:documentation "Begin a draft: a copy of the space to work in, accepted as one change or not at all")
  (:label "Open a draft...")
  (:groups space-console))

(command:define-command ready-draft
    ((draft integer :description "The number of the draft")
     (note string :min-length 1 :description "What it does, and why")
     (seen string :optional t
                  :description "The state of it that was read, such as 41-77. Without it the draft is shown, and nothing is said"))
  (:documentation "Say that a draft can be looked at by who may accept it")
  (:label "Say it is ready...")
  (:groups space-console))

(command:define-command close-draft
    ((draft integer :description "The number of the draft")
     (seen string :optional t
                  :description "The state of it that was read, such as 41-77. Without it the draft is shown, with what would be lost, and stays"))
  (:documentation "Throw a draft away, with all that is in it. The space stays as it is")
  (:label "Throw away...")
  (:groups space-console))

(command:define-command lisp-console ()
  (:documentation "Show or hide a Lisp of your own, on this space") (:label "Lisp")
  (:groups space-console) (:shortcut "Ctrl+L") (:enabled-when (policy for-people)))

(command:define-command evaluate-form
    ((form string :min-length 1 :description "A form"))
  (:documentation "Evaluate a form in your own Lisp") (:label "Evaluate...")
  (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command restart-lisp ()
  (:documentation "End your Lisp, with all that was defined in it, and start a new one")
  (:label "Start it again")
  (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command use-instance ()
  (:documentation "Use Lisp in the instance itself, in place of your own. It is recorded")
  (:label "Use the instance...")
  (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command leave-instance ()
  (:documentation "Go back from the instance to your own Lisp") (:label "Leave the instance")
  (:groups space-console) (:enabled-when (policy for-people)))

;;; The assistant (assistant.lisp). All of it is for the person: it never acts for itself.

(command:define-command ask-assistant
    ((text string :min-length 1 :description "What you want, in your own words"))
  (:documentation "Ask the assistant, or say what you want done") (:label "Ask...")
  (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command do-proposal
    ((number integer :description "The number of the proposal"))
  (:documentation "Say yes to what the assistant would do") (:label "Do it")
  (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command cancel-proposal
    ((number integer :description "The number of the proposal"))
  (:documentation "Say no to what the assistant would do") (:label "Cancel")
  (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command correct-answer
    ((number integer :description "The number of the answer")
     (reason string :optional t
                    :description "What was wrong with it. Without it, a form opens")
     (expect string :optional t
                    :description "What should have come, as Lisp data: (:has text) or (:lacks text)"))
  (:documentation "Say that an answer of the assistant is not right, and what should have come. It is kept")
  (:label "That is not right...") (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command suggest-prompt
    ((number integer :description "The number of the answer that was corrected"))
  (:documentation "Have the assistant suggest a better prompt for itself, from your correction")
  (:label "Suggest a better way") (:groups space-console) (:enabled-when (policy for-people)))

(defun presented-type (argument)
  "The type of the objects on the screen that fit ARGUMENT, or NIL."
  (getf (getf (getf (rest (command:argument-schema argument)) :annotations) :console) :presents))

;;; Values -----------------------------------------------------------------------------

(defun read-sexp (name text)
  "TEXT, said of the section NAME, as one S-expression, like the values of the tool `space`."
  (handler-case
      (sexp:safe-read-sexp text :unknown-symbol (lambda (name keywordp)
                                                  (if keywordp
                                                      (intern name '#:keyword)
                                                      (string-downcase name))))
    ((or sexp:sexp-unsafe-syntax sexp:sexp-limit-error
         serdes-protocol:serdes-decode-error) ()
      (error 'unreadable-value :text text :entry name))))

(defun read-value (space name text)
  "TEXT as a value of the section NAME: as it is for a section of text, and for any other
one S-expression."
  (let* ((section (space:find-section space name))
         (schema (and section (space:section-schema section))))
    (if (member schema '("string" "markdown") :test #'equalp)
        text
        (read-sexp name text))))

(defun read-expectations (name text)
  "TEXT as the expectations of DEMIURGE/SPACE:CORRECT-ENTRY: one of them, or a list; NIL for
no text."
  (unless (or (null text) (string= "" (string-trim " " text)))
    (let ((value (read-sexp name text)))
      (if (and (consp value) (keywordp (first value)))
          (list value)
          value))))

(defun entry-names (text)
  (remove "" (uiop:split-string text :separator '(#\Space #\,)) :test #'string=))

;;; A rejection ------------------------------------------------------------------------

(defparameter *rejections* :rejections
  "The section the cases go to, when the manifest declares it: a list of plists, newest
last. S11 makes eval cases and proposed rules from it.")

(defun reject (space member name reason expect)
  "Say as MEMBER that the item NAME is wrong, and keep the correction, as one update
(DEMIURGE/SPACE:CORRECT-ENTRY). EXPECT, when given, is what it should be; then the item may
be one that is missing. What somebody wrote leaves the board. What a helper works out
stays: it follows from what it was made from, so only the correction is kept. Returns what
was done, a sentence."
  (let ((by (space:section-derived-by space name)))
    (unless (and (readable-p space member name)
                 (or expect (space:entry-justification space name)))
      (error 'cannot-reject
             :entry name
             :reason "there is nothing there for you to read. Of something that is missing, say what should be there."))
    (when (and by (not (space:find-section space *rejections*)))
      (error 'cannot-reject
             :entry name
             :reason (format nil "the helper ~a makes it again from what it reads. Change ~
                                  that, or declare the section ~(~a~) to keep corrections."
                             by *rejections*)))
    (if expect
        (space:correct-entry space member name reason :expect expect)
        (space:correct-entry space member name reason))
    (format nil "~a said ~a is wrong.~:[~; ~a keeps working it out; the correction is kept for it to learn from.~]"
            member name by by)))
