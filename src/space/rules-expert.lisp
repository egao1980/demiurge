(in-package #:demiurge/space)

;;; Experts of kind rules (docs/SPACE-S5C.md): a Datalog program over the facts of
;;; the watched sections. What it concludes is in its derived sections as long as
;;; the facts give it.

;;; The rules file, read and checked at load

(defun %plain-symbol (literals)
  "A symbol in LITERALS that is no constant a section would hold, or NIL: most
likely a string without its quotes."
  (loop for literal in literals
          thereis (find-if (lambda (term)
                             (and term
                                  (symbolp term)
                                  (not (eq term t))
                                  (not (keywordp term))
                                  (not (logic-protocol:logic-variable-p term))))
                           (rest literal))))

(defun %logic-text (condition)
  "The report of CONDITION on one line, with the symbols of a rules file as the
file has them."
  (let ((*package* (find-package '#:demiurge/space/rules))
        (*print-pretty* nil))
    (princ-to-string condition)))

(defun %parse-rule (form &optional (kinds '(:normal)))
  "(RULE [NAME] HEAD :- LITERAL...) as a rule of logic-protocol, one of KINDS.
Without NAME it has that of the relation it derives or chooses; a constraint has
none, and needs a name."
  (let* ((name (and (consp form) (consp (rest form))
                    (typep (second form) '(and (or string symbol) (not null) (not keyword)))
                    (second form)))
         (form (if name (list* (first form) (cddr form)) form))
         (rule (logic-protocol:parse-rule form))
         (kind (logic-protocol:rule-kind rule)))
    (flet ((refuse (reason)
             (error 'logic-protocol:logic-syntax-error :form form :reason reason)))
      (unless (member kind kinds)
        (refuse (if (equal kinds '(:normal))
                    "not a rule that derives a fact"
                    (format nil "a ~(~a~) rule is not for this kind of program" kind))))
      (unless (or name (logic-protocol:rule-head-atoms rule))
        (refuse "a constraint needs a name: (rule NAME :- LITERAL...)"))
      (logic-protocol:parse-rule
       form :name (%lower (or name (logic-protocol:atom-relation
                                    (first (logic-protocol:rule-head-atoms rule)))))))))

(defun %read-forms (file manifest)
  "The forms in the rules file FILE. No code in it runs."
  (unless (uiop:file-exists-p file)
    (%manifest-error manifest "the rules file ~a does not exist" file))
  (handler-case
      (uiop:with-safe-io-syntax (:package '#:demiurge/space/rules)
        (uiop:read-file-forms file))
    (error (condition)
      (error 'space-manifest-error
             :path manifest
             :message (format nil "the rules file ~a does not load" file)
             :cause condition))))

(defun %read-rules (file manifest &optional (kinds '(:normal)))
  "The rules in FILE, of KINDS."
  (let ((forms (%read-forms file manifest)))
    (handler-case (mapcar (lambda (form) (%parse-rule form kinds)) forms)
      (logic-protocol:logic-error (condition)
        (%manifest-error manifest "the rules file ~a does not load: ~a"
                         file (%logic-text condition))))))

(defun %text-forms (text)
  "The forms in TEXT. No code in it runs."
  (uiop:with-safe-io-syntax (:package '#:demiurge/space/rules)
    (with-input-from-string (stream text)
      (uiop:slurp-stream-forms stream))))

(defun %text-rules (text)
  "The rules in TEXT."
  (mapcar #'%parse-rule (%text-forms text)))

(defun %head-arities (rules)
  "An alist from the relations RULES derive to their number of arguments."
  (loop for rule in rules
        for (relation . arguments) = (logic-protocol:rule-head rule)
        collect (cons relation (length arguments))))

(defun %rule-forms (rule)
  "All literals of RULE: its heads, the conditions in a choice, and its body."
  (append (logic-protocol:rule-head-atoms rule)
          (loop for element in (logic-protocol:rule-choice-elements rule)
                append (rest element))
          (logic-protocol:rule-body rule)))

(defun %rule-problem (rule arities given)
  "Why RULE cannot be used, a text, or NIL. ARITIES has the relations there are, and
GIVEN those a rule may not derive."
  (let* ((name (logic-protocol:rule-name rule))
         (relation (find-if (lambda (relation) (member relation given))
                            (logic-protocol:rule-head-atoms rule)
                            :key #'logic-protocol:atom-relation))
         (forms (%rule-forms rule))
         (symbol (%plain-symbol (%literals forms)))
         (mismatch (%relation-mismatch (%atoms forms) arities)))
    (cond (symbol
           (format nil "the rule ~s has the symbol ~(~a~); a constant is a string, a number or a keyword"
                   name symbol))
          (relation
           (format nil "the rule ~s derives ~s, a relation it is given"
                   name (%lower (logic-protocol:atom-relation relation))))
          (mismatch
           (format nil "in the rule ~s ~a" name mismatch)))))

(defun %file-refusal (manifest file control &rest arguments)
  (%manifest-error manifest "the rules file ~a: ~?" file control arguments))

(defun %check-rule-set (rules file manifest arities given kept)
  "Refuse the RULES of FILE when one cannot be used (%RULE-PROBLEM), or when none
derives the relation of a section in KEPT."
  (dolist (rule rules)
    (let ((problem (%rule-problem rule arities given)))
      (when problem
        (%file-refusal manifest file "~a" problem))))
  (let ((heads (loop for rule in rules
                     append (mapcar #'logic-protocol:atom-relation
                                    (logic-protocol:rule-head-atoms rule)))))
    (dolist (section kept)
      (unless (member (section-relation section) heads)
        (%file-refusal manifest file "no rule derives ~s, the relation of the section ~s"
                       (%lower (section-relation section))
                       (%lower (section-key section)))))))

(defun %definite-program (rules file manifest)
  "The program of the normal RULES of FILE, with no facts yet."
  (handler-case (logic-protocol:make-program :rules rules)
    (logic-protocol:logic-error (condition)
      (%file-refusal manifest file "~a" (%logic-text condition)))))

(defun %rules-program (rules file manifest watched derived)
  "The program of RULES, which were read from FILE, with no facts yet. WATCHED and
DERIVED are the sections it reads and keeps."
  (%check-rule-set rules file manifest
                   (append (%arities watched) (%arities derived) (%head-arities rules))
                   (mapcar #'section-relation watched)
                   derived)
  (%definite-program rules file manifest))

(defun %need-key (path expert value key)
  (unless value
    (%manifest-error path "expert ~s of kind ~s needs the key ~s"
                     (expert-entry-name expert) (%lower (expert-entry-kind expert)) key)))

(defun %fact-sections (path what name keys sections)
  "The entries of KEYS in SECTIONS, each with a relation. WHAT, \"expert\" or \"checker\",
called NAME needs them."
  (loop for key in keys
        for section = (find key sections :key #'section-key)
        do (cond ((null section)
                  (%manifest-error path "~a ~s: the section ~s has no [[section]] entry"
                                   what name (%lower key)))
                 ((null (section-relation section))
                  (%manifest-error path "~a ~s: the section ~s needs a ~s to be read or written as facts"
                                   what name (%lower key) "relation")))
        collect section))

(defun %require-overwrite (path expert derived)
  (dolist (section derived)
    (unless (string= "overwrite" (section-merge section))
      (%manifest-error path "section ~s is derived by the expert ~s and cannot have the merge rule ~s"
                       (%lower (section-key section)) (expert-entry-name expert)
                       (section-merge section)))))

(defun %check-rules-experts (experts sections directory path)
  "Check the experts of kind rules and give each its program."
  (dolist (expert experts)
    (let ((name (expert-entry-name expert)))
      (case (expert-entry-kind expert)
        (:rules
         (%need-key path expert (expert-entry-rules expert) "rules")
         (%need-key path expert (expert-entry-watch expert) "watch")
         (%need-key path expert (expert-entry-sections expert) "sections")
         (let ((watched (%fact-sections path "expert" name (expert-entry-watch expert)
                                        sections))
               (derived (%fact-sections path "expert" name (expert-entry-sections expert)
                                        sections))
               (file (merge-pathnames (expert-entry-rules expert) directory)))
           (%require-overwrite path expert derived)
           (setf (%expert-program expert)
                 (%rules-program (%read-rules file path) file path watched derived))))
        ((:constraints :optimize))      ; %CHECK-SOLVER-EXPERTS
        (t (when (expert-entry-sections expert)
             (%manifest-error path "expert ~s: the key ~s is for experts of kind ~s"
                              name "sections" "rules")))))))

;;; The knowledge source

(defclass %rules-ks (blackboard-protocol:knowledge-source)
  ((space :initarg :space :reader %rules-ks-space)
   (rules :initarg :rules :accessor %rules-ks-rules
          :documentation "The program of the expert, with no facts.")
   (lessons :initform '() :accessor %rules-ks-lessons
            :documentation "The lessons (learning.lisp) that are in RULES.")
   (watched :initarg :watched :reader %rules-ks-watched)
   (derived :initarg :derived :reader %rules-ks-derived)
   (program :initform nil :accessor %rules-ks-program
            :documentation "The program with the facts of the last run, or NIL."))
  (:documentation "The knowledge source of an [[expert]] of kind rules. Like those
of a %DERIVED-KS its activations run one at a time."))

(defun %facts-not-in (facts others)
  (let ((table (make-hash-table :test #'equal)))
    (dolist (fact others)
      (setf (gethash fact table) t))
    (remove-if (lambda (fact) (gethash fact table)) facts)))

(defun %take-lessons (ks)
  "Have the program of KS hold the lessons that are in force now."
  (let* ((space (%rules-ks-space ks))
         (name (blackboard-protocol:ks-name ks))
         (lessons (%in-force space name)))
    (unless (equal lessons (%rules-ks-lessons ks))
      (setf (%rules-ks-rules ks) (%learned-program space (%find-expert space name) lessons)
            (%rules-ks-program ks) nil
            (%rules-ks-lessons ks) lessons))))

(defun %program-over (ks facts)
  "The program of KS with the base facts FACTS: that of the last run, told what
changed."
  (let ((program (%rules-ks-program ks)))
    (if program
        (let ((before (logic-protocol:program-base-facts program)))
          (logic-protocol:update program :retract (%facts-not-in before facts)
                                         :assert (%facts-not-in facts before)))
        (setf program (logic-protocol:copy-program (%rules-ks-rules ks) :facts facts)
              (%rules-ks-program ks) program))
    program))

(defun %relations-below (relations rules)
  "RELATIONS and all that RULES could derive them from."
  (let ((read '()))
    (labels ((below (relation)
               (unless (member relation read)
                 (push relation read)
                 (dolist (rule rules)
                   (when (eq relation (logic-protocol:atom-relation
                                       (logic-protocol:rule-head rule)))
                     (dolist (atom (%atoms (logic-protocol:rule-body rule)))
                       (below (logic-protocol:atom-relation atom))))))))
      (mapc #'below relations))
    read))

(defun %relations-read (used rules)
  "The relations a proof with the rules USED rests on: those in their bodies, and
for one inside a NOT or an aggregate, which has no proof, whatever RULES could
derive it from."
  (let* ((bodies (loop for rule in used append (logic-protocol:rule-body rule)))
         (unproved (%atoms (remove-if #'logic-protocol:logic-atom-p bodies))))
    (union (%relations-below (mapcar #'logic-protocol:atom-relation unproved) rules)
           (mapcar #'logic-protocol:atom-relation
                   (remove-if-not #'logic-protocol:logic-atom-p bodies)))))

(defun %fact-text (fact)
  (cons (%lower (logic-protocol:atom-relation fact)) (logic-protocol:atom-args fact)))

(defun %conclusion-grounds (program facts references)
  "What the conclusions FACTS of PROGRAM rest on: one proof of each, and the
sections read on the way, of REFERENCES (%BOARD-FACTS)."
  (let* ((proofs (mapcar (lambda (fact) (logic-protocol:explain program fact)) facts))
         (used (remove-duplicates (loop for proof in proofs
                                        append (logic-protocol:proof-rules proof))))
         (relations (%relations-read used (logic-protocol:program-rules program))))
    (list :from (loop for (section entry event) in references
                      when (member (section-relation section) relations)
                        collect (list entry event))
          :because (loop for fact in facts
                         for proof in proofs
                         collect (list :fact (%fact-text fact)
                                       :rules (mapcar #'logic-protocol:rule-name
                                                      (logic-protocol:proof-rules proof))
                                       :facts (mapcar #'%fact-text
                                                      (logic-protocol:proof-base-facts
                                                       proof)))))))

(defun %withdraw (board section)
  (let ((key (section-key section)))
    (when (blackboard-protocol:section-bound-p board key)
      (blackboard-protocol:remove-section board key))))

(defun %keep-conclusions (ks board section program references)
  "Bring SECTION up to date with PROGRAM. With no conclusion it is removed; an
EQUAL value is not written again and gets its new reasons."
  (let* ((key (section-key section))
         (name (%lower key))
         (facts (logic-protocol:program-facts program
                                              :relation (section-relation section)))
         (value (%unproject section facts)))
    (if (null facts)
        (%withdraw board section)
        (let ((grounds (%conclusion-grounds program facts references)))
          (if (and (blackboard-protocol:section-bound-p board key)
                   (equal value (blackboard-protocol:read-section board key)))
              (%justify (%rules-ks-space ks) name (blackboard-protocol:ks-name ks) grounds)
              (let ((*grounds* (cons name grounds)))
                (blackboard-protocol:write-section board key value)))))))

(defun %conclude (ks board)
  "Bring the derived sections of KS up to date. When that fails all of them are
removed: none holds a conclusion its facts do not give."
  (let ((done nil))
    (unwind-protect
         (progn
           (%take-lessons ks)
           (multiple-value-bind (facts references) (%board-facts board (%rules-ks-watched ks))
             (let ((program (%program-over ks facts)))
               (dolist (section (%rules-ks-derived ks))
                 (%keep-conclusions ks board section program references))))
           (setf done t))
      (unless done
        ;; an update that was cut short leaves the program half way
        (setf (%rules-ks-program ks) nil)
        (dolist (section (%rules-ks-derived ks))
          ;; an expert the policy does not let write may not remove either
          (handler-case (%withdraw board section)
            (space-forbidden () nil)))))))

(defmethod blackboard-protocol:ks-execute ((ks %rules-ks) board)
  (call-with-space-expert (%rules-ks-space ks) (blackboard-protocol:ks-name ks)
                          (lambda () (%conclude ks board))))

(defun %watcher-id (name key)
  (format nil "~a ~a" name (%lower key)))

(defun %start-deriver (space expert ks)
  "Run KS whenever a section EXPERT watches is written or removed."
  (let* ((board (space-board space))
         (name (expert-entry-name expert))
         (watch (expert-entry-watch expert)))
    ;; a watcher waits for all its sections, and a rule may do with some: one
    ;; watcher for each section
    (blackboard-protocol:register-ks board ks :requires (list (first watch)))
    (dolist (key (rest watch))
      (blackboard-protocol:watch board :id (%watcher-id name key)
                                       :requires (list key)
                                       :priority (blackboard-protocol:ks-priority ks)
                                       :handler (lambda (board ksar)
                                                  (declare (ignore ksar))
                                                  (blackboard-protocol:ks-execute ks board))))
    (%note-removals ks board watch)
    expert))

(defun %stop-deriver (space expert)
  (let* ((board (space-board space))
         (name (expert-entry-name expert))
         (ks (blackboard-protocol:get-ks board name)))
    (when ks
      (blackboard-protocol:unregister-ks board name)
      (dolist (key (rest (expert-entry-watch expert)))
        (blackboard-protocol:unwatch board (%watcher-id name key)))
      (blackboard-protocol:remove-section-write-interceptor board ks))
    expert))

(defun %find-sections (space keys)
  (mapcar (lambda (key) (find-section space key)) keys))

(defmethod start-expert (space expert (kind (eql :rules)))
  (%start-deriver space expert
                  (make-instance '%rules-ks
                                 :space space
                                 :name (expert-entry-name expert)
                                 :rules (%expert-program expert)
                                 :watched (%find-sections space (expert-entry-watch expert))
                                 :derived (%find-sections space (expert-entry-sections expert)))))

(defmethod stop-expert (space expert (kind (eql :rules)))
  (%stop-deriver space expert))
