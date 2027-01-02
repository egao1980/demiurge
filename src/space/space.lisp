(in-package #:demiurge/space)

;;; The space object, its manifest entries, and the registry of loaded spaces.

(defclass space-member ()
  ((name :initarg :name :reader member-name)
   (kind :initarg :kind :reader member-kind)
   (roles :initarg :roles :initform '() :reader member-roles)
   (harness :initarg :harness :initform nil :reader member-harness))
  (:documentation "A [[member]] of a space; an [[expert]] is one too, of kind :EXPERT."))

(defgeneric assistant-for (member)
  (:documentation "The name of the person the member MEMBER is the assistant of, or NIL.")
  (:method (member)
    (declare (ignore member))
    nil))

(defclass space-assistant (space-member)
  ((for :initarg :for :reader assistant-for))
  (:documentation "The assistant of a space at work for one person (assistant.lisp)."))

(defclass space-section ()
  ((key :initarg :key :reader section-key)
   (schema :initarg :schema :initform "any" :reader section-schema)
   (limit :initarg :limit :initform nil :reader section-limit)
   (merge :initarg :merge :initform "overwrite" :reader section-merge)
   (level :initarg :level :initform nil :reader section-level)
   (relation :initarg :relation :initform nil :reader section-relation)
   (fields :initarg :fields :initform '() :reader section-fields)
   (checkers :initarg :checkers :initform '() :reader section-checkers)
   (presentation :initarg :presentation :initform nil :reader section-presentation))
  (:documentation "A declared [[section]]: keyword key, schema name, merge rule
name, and its level of abstraction (a name such as \"hypothesis\") or NIL. With a
LIMIT it holds a text of at most so many characters. Its
entries are facts of RELATION, a keyword, when it has one: a record of FIELDS
(keywords) each, or a constant when there are none. CHECKERS are the names of
its checkers, in the order they run. PRESENTATION is a name, or NIL: how an app
shows its value to a person. The space does not look at it."))

(defclass space-checker ()
  ((name :initarg :name :reader checker-name)
   ;; one of the three
   (function :initarg :function :initform nil :reader checker-function)
   (constraints :initarg :constraints :initform nil :reader checker-constraints)
   (problem :initarg :problem :initform nil :reader checker-problem)
   (accept :initarg :accept :initform nil :reader checker-accept)
   (solver :initform nil :accessor %checker-solver)
   (watch :initarg :watch :initform '() :reader checker-watch))
  (:documentation "A [[checker]] entry: the name its function is registered under
(REGISTER-SECTION-CHECKER), or the file of its constraint program or of its
optimization problem, this one with its acceptance rules; and the keys of the
sections it reads."))

(defclass space-expert ()
  ((name :initarg :name :reader expert-entry-name)
   (kind :initarg :kind :reader expert-entry-kind)
   (roles :initarg :roles :initform '() :reader expert-entry-roles)
   (watch :initarg :watch :initform '() :reader expert-entry-watch)
   (function :initarg :function :initform nil :reader expert-entry-function)
   ;; kind function: the section it keeps, given or :EXPERT.<NAME>/RESULT
   (section :initarg :section :initform nil :reader expert-entry-section)
   ;; kind rules: the sections it keeps, its rules file, and the program in it
   (sections :initarg :sections :initform '() :reader expert-entry-sections)
   (rules :initarg :rules :initform nil :reader expert-entry-rules)
   (program :initform nil :accessor %expert-program)
   ;; kinds constraints and optimize: where it says why there is no answer, its
   ;; acceptance rules, the registered backend, and the steps of one search
   (reason :initarg :reason :initform nil :reader expert-entry-reason)
   (accept :initarg :accept :initform nil :reader expert-entry-accept)
   (backend :initarg :backend :initform nil :reader expert-entry-backend)
   (budget :initarg :budget :initform nil :reader expert-entry-budget)
   (every :initarg :every :initform nil :reader expert-entry-every)
   ;; it runs only when the control board hands over to it
   (on-handoff :initarg :on-handoff :initform nil :reader expert-entry-on-handoff)
   ;; it runs only at an impasse, in the workspace of that
   (on-impasse :initarg :on-impasse :initform nil :reader expert-entry-on-impasse)
   (bundle :initarg :bundle :initform nil :reader expert-entry-bundle)
   (harness :initarg :harness :initform nil :reader expert-entry-harness))
  (:documentation "An [[expert]] entry. KIND picks the START-EXPERT method."))

(defclass space-harness ()
  ((name :initarg :name :reader harness-entry-name)
   (kind :initarg :kind :reader harness-entry-kind)
   (command :initarg :command :initform nil :reader harness-entry-command))
  (:documentation "A [[harness]] entry. Kept for S4; nothing is started."))

(defclass space-tool ()
  ((catalogue :initarg :catalogue :reader tool-entry-catalogue)
   (grants :initarg :grants :initform :all :reader tool-entry-grants))
  (:documentation "A [[tool]] entry: a catalogue and the operations granted, or :ALL."))

(defclass space-app ()
  ((name :initarg :name :reader app-entry-name)
   (program :initarg :program :reader app-entry-program))
  (:documentation "An [[app]] entry. Kept for S6; nothing is run."))

(defclass space ()
  ((name :initarg :name :reader space-name)
   (description :initarg :description :initform nil :reader space-description)
   (directory :initarg :directory :initform nil :reader space-directory)
   (members :initarg :members :initform '() :reader space-members)
   (sections :initarg :sections :initform '() :reader space-sections)
   (checkers :initarg :checkers :initform '() :reader space-checkers)
   (experts :initarg :experts :initform '() :reader space-experts)
   (expert-members :initarg :expert-members :initform '() :reader %space-expert-members)
   (assistants :initarg :assistants :initform '() :reader %space-assistants)
   (harnesses :initarg :harnesses :initform '() :reader space-harnesses)
   (tools :initarg :tools :initform '() :reader space-tools)
   (apps :initarg :apps :initform '() :reader space-apps)
   (policy-rules :initarg :policy-rules :initform nil :reader space-policy-rules)
   (operator-policy :initarg :operator-policy :reader %space-operator-policy)
   (accepted-policies :initform '() :accessor %space-accepted-policies)
   (policy :initform nil :accessor %space-policy)
   (policy-lock :initform (bordeaux-threads-2:make-lock :name "demiurge/space policy")
                :reader %space-policy-lock)
   (anonymous-p :initarg :anonymous-p :initform nil :reader space-anonymous-p)
   (board :initform nil :accessor %space-board)
   (connection :initform nil :accessor %space-connection)
   (started :initform '() :accessor %space-started)
   (closers :initform '() :accessor %space-closers
            :documentation "What to call when the space closes, newest first: (KEY . FUNCTION).")
   ;; the control board (control.lisp): alist from the id of a watcher to the
   ;; name of its expert, and the KSAR it chose last
   (watcher-owners :initform '() :accessor %space-watcher-owners)
   (chosen :initform nil :accessor %space-chosen)
   ;; has the instance look for impasses (impasses.lisp), or NIL
   (impasse-waker :initform nil :accessor %space-impasse-waker)
   ;; asks waiting for a person's answer (approvals.lisp), newest first
   (open-approvals :initform '() :accessor %space-open-approvals)
   (approvals-lock :initform (bordeaux-threads-2:make-lock :name "demiurge/space approvals")
                   :reader %space-approvals-lock)
   (approvals-changed :initform (bordeaux-threads-2:make-condition-variable
                                 :name "demiurge/space approvals")
                      :reader %space-approvals-changed)
   (tool-log :initform nil :accessor %space-tool-log
             :documentation "The recorded tool calls of the board it was read for.")
   (tool-replay :initform nil :accessor %space-tool-replay
                :documentation "The replay under way, or NIL.")
   ;; drafts (drafts.lisp)
   (draft-limits :initarg :draft-limits :initform '(:open 5 :days 7) :reader %space-draft-limits
                 :documentation "How many a member may have open, and how long one lasts.")
   (draft-objects :initform '() :accessor %space-draft-objects
                  :documentation "Alist from a number to the space that is the draft.")
   ;; of a draft only
   (parent :initarg :parent :initform nil :reader draft-parent
           :documentation "The space a draft is one of; NIL for a space that is no draft.")
   (draft-id :initarg :draft-id :initform nil :reader draft-id
             :documentation "The number of a draft, or NIL.")
   (draft-opener :initarg :draft-opener :initform nil :reader %draft-opener)
   (draft-experts :initarg :draft-experts :initform '() :reader %draft-experts
                  :documentation "The names of the experts that ask a model and may run in it.")
   (draft-seed :initform nil :accessor %draft-seed
               :documentation "(:SEED . ENTRIES) before its first opening: what it starts from.")
   (draft-base :initform '() :accessor %draft-base
               :documentation "What it started from, a list of (NAME VALUE EVENT).")
   (draft-replayed :initform 0 :accessor %draft-replayed
                   :documentation "The number of the last event its journal had when it was opened: what was
written up to there is as the journal keeps it.")
   (draft-noted-p :initform t :accessor %draft-noted-p
                  :documentation "Does its journal say of each write whether it hid something (:REDACTED)?")
   (guarded-policy :initform nil :accessor %space-guarded-policy
                   :documentation "The policy with the layer of a draft: (LAYERS . POLICY).")
   (lock :initform (bordeaux-threads-2:make-recursive-lock :name "demiurge/space")
         :reader %space-lock))
  (:documentation "A named place where members and experts work on one board."))

(defmethod print-object ((space space) stream)
  (print-unreadable-object (space stream :type t :identity t)
    (format stream "~:[~s~;anonymous~*~] ~:[closed~;open~]"
            (space-anonymous-p space) (space-name space) (%space-board space))))

(defun space-board (space)
  "The board of SPACE, NIL when it is closed."
  (%space-board space))

(defun space-open-p (space)
  (and (%space-board space) t))

(defun space-accepted-policies (space)
  "The policies accepted with ACCEPT-POLICY, oldest first."
  (copy-list (%space-accepted-policies space)))

(defun space-running-experts (space)
  "Names of the experts START-EXPERT started, in the order they started."
  (mapcar #'expert-entry-name (reverse (%space-started space))))

(defun %lower (designator)
  "The lowercase string the policy sees for an action, a section key or a name."
  (string-downcase (string designator)))

(defun %section-keyword (name)
  "The keyword under which the section NAME (a lowercase string) is on the board."
  (intern (string-upcase name) :keyword))

(defun find-member (space name)
  "The member of SPACE called NAME, an expert and the assistant of a person included, or NIL."
  (let ((name (string name)))
    (or (find name (space-members space) :key #'member-name :test #'string=)
        (find name (%space-expert-members space) :key #'member-name :test #'string=)
        (find name (%space-assistants space) :key #'member-name :test #'string=))))

(defun find-section (space key)
  "The declared section of SPACE under KEY (a keyword or a string), or NIL."
  (let ((name (%lower key)))
    (find name (space-sections space)
          :key (lambda (section) (%lower (section-key section)))
          :test #'string=)))

(defparameter *chronicle-key* :memory/chronicle
  "The section that puts the chronicle of the agent experts on the board. Each
record is a section below it, memory/chronicle/<member>/<n>.")

(defun %chronicle-place (member-name)
  (format nil "~a/~a" (%lower *chronicle-key*) (string-downcase member-name)))

(defun %chronicle-owner (name)
  "The member in whose chronicle the section NAME is a record, or NIL."
  (let* ((place (%chronicle-place ""))
         (start (length place))
         (end (position #\/ name :from-end t)))
    (and end (< start end)
         (string= place name :end2 start)
         (subseq name start end))))

(defun %derived-keys (expert)
  "The keys of the sections EXPERT keeps; none when its kind derives nothing."
  (case (expert-entry-kind expert)
    ((:function :reflection) (list (expert-entry-section expert)))
    (:rules (expert-entry-sections expert))
    ((:constraints :optimize)
     (append (expert-entry-sections expert) (list (expert-entry-reason expert))))))

(defun section-derived-by (space key)
  "The name of the expert that keeps the section KEY (a keyword or a string) of
SPACE, one of kind function, rules, constraints or optimize, or NIL: a section
with such an expert is a derived section, made from others, and no other member
may write it."
  (let* ((name (%lower key))
         (expert (find-if (lambda (expert)
                            (member name (%derived-keys expert)
                                    :key #'%lower :test #'string=))
                          (space-experts space))))
    (and expert (expert-entry-name expert))))

;;; Loaded spaces, by name.

(defvar *spaces-lock* (bordeaux-threads-2:make-lock :name "demiurge/space registry"))

(defvar *spaces* (make-hash-table :test 'equal)
  "Space name -> space. Anonymous spaces are never here.")

(defun find-space (name)
  "The loaded space called NAME, or NIL."
  (and (stringp name)
       (bordeaux-threads-2:with-lock-held (*spaces-lock*)
         (values (gethash name *spaces*)))))

(defun list-spaces ()
  "The loaded spaces."
  (bordeaux-threads-2:with-lock-held (*spaces-lock*)
    (loop for space being the hash-values of *spaces* collect space)))

(defun %register-space (space)
  "Put SPACE under its name; the space that had the name is closed first."
  (let ((old (find-space (space-name space))))
    (when (and old (not (eq old space)))
      (close-space old)))
  (bordeaux-threads-2:with-lock-held (*spaces-lock*)
    (setf (gethash (space-name space) *spaces*) space))
  space)
