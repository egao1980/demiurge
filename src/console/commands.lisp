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
             (format stream "~a cannot be rejected: ~a" (cannot-reject-entry condition)
                     (cannot-reject-reason condition)))))

(define-condition unreadable-value (console-error)
  ((text :initarg :text :reader unreadable-value-text)
   (entry :initarg :entry :reader unreadable-value-entry))
  (:report (lambda (condition stream)
             (format stream "The value of ~a is one S-expression, a string in quotes. Not one: ~a"
                     (unreadable-value-entry condition) (unreadable-value-text condition)))))

;;; Who may. What a member may do to the space is for the gate of the space; these say only
;;; what is for a person, whatever the gate says.

(policy:defpolicy for-people ()
  (permit :id "person" :when (caller "person"))
  (default (forbid :id "else" :feedback "Only a person does this.")))

(policy:defpolicy for-idle-experts ()
  (forbid :id "scheduled" :when (experts "scheduled")
          :feedback "The experts of this space run by themselves.")
  (permit :id "person" :when (caller "person"))
  (default (forbid :id "else" :feedback "Only a person does this.")))

(command:define-command-group space-console () (:label "Space"))

(command:define-command show-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The entry to show"))
  (:documentation "Show an entry") (:label "Show")
  (:groups space-console) (:effect :read))

(command:define-command how-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The entry to explain"))
  (:documentation "How was it concluded: what it was made from and who says so") (:label "How?")
  (:groups space-console) (:effect :read))

(command:define-command why-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The entry to explain"))
  (:documentation "Why is it wanted: what rests on it and who waits for it") (:label "Why?")
  (:groups space-console) (:effect :read))

(command:define-command why-ran
    ((expert string :min-length 1 :annotations (:console (:presents :expert))
                    :description "The expert"))
  (:documentation "Why an expert ran when it did") (:label "Why did it run?")
  (:groups space-console) (:effect :read))

(command:define-command write-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The entry to write")
     (value string :description "Its value"))
  (:documentation "Write an entry") (:label "Write...")
  (:groups space-console))

(command:define-command conclude-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The entry to write")
     (support string :min-length 1 :annotations (:console (:presents :entry))
                     :description "The entries it rests on, with spaces between them")
     (value string :description "Its value"))
  (:documentation "Write an entry and say what it rests on") (:label "Conclude...")
  (:groups space-console))

(command:define-command reject-entry
    ((entry string :min-length 1 :annotations (:console (:presents :entry))
                   :description "The entry that is wrong")
     (reason string :min-length 1 :description "What is wrong with it")
     (expect string :optional t
                    :description "What it should be: (:is value), (:has entry), (:lacks entry), or a list of them"))
  (:documentation "Reject a conclusion: take it off the board and keep the case")
  (:label "Reject...") (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command approve-request
    ((id integer :annotations (:console (:presents :approval)) :description "The request"))
  (:documentation "Let a request through, once") (:label "Approve")
  (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command deny-request
    ((id integer :annotations (:console (:presents :approval)) :description "The request")
     (note string :optional t :description "Why not"))
  (:documentation "Refuse a request") (:label "Deny")
  (:groups space-console) (:enabled-when (policy for-people)))

(command:define-command run-experts ()
  (:documentation "Let the experts work until nothing is left to do") (:label "Run experts")
  (:groups space-console) (:enabled-when (policy for-idle-experts)))

(command:define-command show-lesson
    ((id integer :description "The number of the lesson"))
  (:documentation "Show a lesson and its trial") (:label "Show lesson")
  (:groups space-console) (:effect :read))

(command:define-command try-lesson
    ((id integer :description "The number of the lesson"))
  (:documentation "Try a lesson on the cases of its expert; nothing else changes")
  (:label "Try") (:groups space-console))

(command:define-command accept-lesson
    ((id integer :description "The number of the lesson"))
  (:documentation "Put a lesson that passed its trial in force") (:label "Accept")
  (:groups space-console))

(command:define-command reject-lesson
    ((id integer :description "The number of the lesson")
     (reason string :min-length 1 :description "What is wrong with it"))
  (:documentation "Close a lesson that is not in force") (:label "Reject lesson...")
  (:groups space-console))

(command:define-command retire-lesson
    ((id integer :description "The number of the lesson")
     (reason string :min-length 1 :description "Why it is taken back"))
  (:documentation "Take back a lesson that is in force") (:label "Retire...")
  (:groups space-console))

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
  "Take the entry NAME off the board as MEMBER and keep the case, as one update
(DEMIURGE/SPACE:CORRECT-ENTRY). EXPECT, when given, is what it should be; then the entry may
be one that is missing. An entry an expert derives or computes stays: it follows from what
it was made from, so only the case is kept. Returns what was done, a string."
  (let ((by (space:section-derived-by space name)))
    (unless (and (readable-p space member name)
                 (or expect (space:entry-justification space name)))
      (error 'cannot-reject
             :entry name
             :reason "there is no such entry for you to read. Of one that is missing, say what it should be."))
    (when (and by (not (space:find-section space *rejections*)))
      (error 'cannot-reject
             :entry name
             :reason (format nil "the expert ~a makes it again from what it watches. Change ~
                                  that, or declare the section ~(~a~) to keep the case."
                             by *rejections*)))
    (if expect
        (space:correct-entry space member name reason :expect expect)
        (space:correct-entry space member name reason))
    (format nil "rejected ~a~:[~; (~a keeps it; the case is in ~(~a~))~]"
            name by by *rejections*)))
