(in-package #:demiurge/space)

;;; What experts of the kinds constraints and optimize have in common
;;; (docs/SPACE-S12.md). Each has a solver: the checked rules file, which turns facts into
;;; an answer or the reasons there is none. The answer is facts again, so the rules of
;;; the file go on from there, and what the expert keeps are conclusions as in S5c.

(defclass %solver ()
  ((file :initarg :file :reader %solver-file
         :documentation "The name of the rules file, as the manifest has it.")
   (program :initarg :program :reader %solver-program
            :documentation "Its rules that derive facts, a program with no facts. Never
written.")
   (reads :initarg :reads :reader %solver-reads
          :documentation "The relations an answer depends on.")
   (budget :initarg :budget :initform nil :reader %solver-budget)))

(defgeneric %solve (solver facts)
  (:documentation "Solve for FACTS, those of the sections an expert watches. Returns
a program with the facts, the answer and what follows from it; a function of a fact
of the answer (%ANSWER-BECAUSE); and what is said of the answer, a plist. Or NIL and
the reasons there is no answer, a list of plists with :REASON."))

(defgeneric %objections (solver relation proposed facts)
  (:documentation "Why PROPOSED, facts of RELATION, are no answer for FACTS: reasons
as of %SOLVE, or NIL when they are one."))

(defun %make-solver (class file directory path &rest arguments)
  "The solver of CLASS for the rules file FILE, which is checked."
  (apply #'%load-solver (make-instance class :file file)
         (merge-pathnames file directory) path arguments))

(defun %fact-texts (facts)
  (mapcar #'%fact-text facts))

(defun %reason (reason &rest more)
  (list* :reason reason more))

(defun %rules-relations (rules)
  "The relations RULES read."
  (remove-duplicates
   (loop for rule in rules
         append (mapcar #'logic-protocol:atom-relation
                        (%atoms (append (logic-protocol:rule-body rule)
                                        (loop for element in (logic-protocol:rule-choice-elements
                                                              rule)
                                              append (rest element))))))))

;;; The knowledge source

(defclass %solver-ks (blackboard-protocol:knowledge-source)
  ((space :initarg :space :reader %solver-ks-space)
   (solver :initarg :solver :reader %solver-ks-solver)
   (watched :initarg :watched :reader %solver-ks-watched)
   (derived :initarg :derived :reader %solver-ks-derived)
   (reason :initarg :reason :reader %solver-ks-reason
           :documentation "The key of the section that says why there is no answer.")
   (solved :initform nil :accessor %solver-ks-solved
           :documentation "(REFERENCES) of the last solve that was written, or NIL."))
  (:documentation "The knowledge source of an [[expert]] of kind constraints or
optimize. Like those of a %DERIVED-KS its activations run one at a time."))

(defun %answer-because (program fact support)
  "Why FACT, which PROGRAM derives from the facts of an answer. SUPPORT gives for a fact
of the answer the name of the rule that allowed it, the facts it did so for, and
whether the fact itself says something."
  (let ((proof (logic-protocol:explain program fact))
        (rules '())
        (facts '()))
    (dolist (base (logic-protocol:proof-base-facts proof))
      (multiple-value-bind (rule atoms keep) (funcall support base)
        (when rule
          (push rule rules))
        (when (or keep (null rule))
          (push base facts))
        (setf facts (revappend atoms facts))))
    (flet ((distinct (list)
             (remove-duplicates list :test #'equal :from-end t)))
      (list :fact (%fact-text fact)
            :rules (distinct (append (mapcar #'logic-protocol:rule-name
                                             (logic-protocol:proof-rules proof))
                                     (reverse rules)))
            :facts (%fact-texts (distinct (reverse facts)))))))

(defun %inputs-hold-p (board sections watched references)
  "Are the sections WATCHED still what REFERENCES (%BOARD-FACTS) say? SECTIONS is the
update under way."
  (loop for section in watched
        for key = (section-key section)
        for reference = (find section references :key #'first)
        always (if (blackboard-protocol:section-bound-p sections key)
                   (and reference
                        (eql (third reference)
                             (values (blackboard-journal:section-last-event board key))))
                   (null reference))))

(defun %commit-answer (ks board references contents grounds)
  "Write CONTENTS, a list of (KEY VALUE), as one update that rests on GROUNDS; a section
with the value NIL is removed. Nothing is written when an input has changed since the
REFERENCES were read: the change has activated KS again. Returns true when it was
written."
  (let* ((unchanged '())
         (current (let ((*grounds* (cons t grounds)))
                    (blackboard-protocol:update-sections
                     board
                     (lambda (sections)
                       (when (%inputs-hold-p board sections (%solver-ks-watched ks) references)
                         (loop for (key value) in contents
                               for bound = (blackboard-protocol:section-bound-p sections key)
                               do (cond ((null value)
                                         (when bound
                                           (blackboard-protocol:remove-section sections key)))
                                        ((and bound
                                              (equal value (blackboard-protocol:read-section
                                                            sections key)))
                                         (push key unchanged))
                                        (t (blackboard-protocol:write-section
                                            sections key value))))
                         t))))))
    (when current
      (dolist (key unchanged t)
        (%justify (%solver-ks-space ks) (%lower key) (blackboard-protocol:ks-name ks)
                  grounds)))))

(defun %keep-answer (ks board)
  "Solve for what is on BOARD now and write the answer, or the reasons there is none. The
solver runs with no lock held. When it fails all sections of KS are removed. One that may
call something does not solve for what it has an answer to."
  (let* ((solver (%solver-ks-solver ks))
         (space (%solver-ks-space ks))
         (derived (%solver-ks-derived ks))
         (keys (cons (%solver-ks-reason ks) (mapcar #'section-key derived)))
         (by (%made-by ks))
         (done nil))
    (unwind-protect
         (multiple-value-bind (facts references) (%board-facts board (%solver-ks-watched ks))
           ;; read after the facts: when an input changed in between, the answer is not
           ;; written and KS runs again
           (let* ((mark (and by (blackboard-protocol:update-sections
                                 board
                                 (lambda (sections)
                                   (%computed-mark by board sections
                                                   (mapcar #'section-key
                                                           (%solver-ks-watched ks)))))))
                  (computed (and mark (%computed-from space keys mark))))
             (cond
               ((equal (list references) (%solver-ks-solved ks)))
               (computed
                (when (eq :values computed)
                  (%note-computed space keys mark)))
               (t
                (multiple-value-bind (program detail answer)
                    (%call-in-run space (blackboard-protocol:ks-name ks) mark
                                  (lambda () (%solve solver facts)))
                  ;; DETAIL: the support of the answer, or the reasons there is none
                  (let* ((conclusions (loop for section in derived
                                            collect (and program
                                                         (logic-protocol:program-facts
                                                          program
                                                          :relation (section-relation section)))))
                         (contents (cons (list (%solver-ks-reason ks) (if program '() detail))
                                         (loop for section in derived
                                               for facts in conclusions
                                               collect (list (section-key section)
                                                             (%unproject section facts)))))
                         (grounds (list* :from (loop for (section entry event) in references
                                                     when (member (section-relation section)
                                                                  (%solver-reads solver))
                                                       collect (list entry event))
                                         :because (and program
                                                       (loop for facts in conclusions
                                                             append (mapcar (lambda (fact)
                                                                              (%answer-because
                                                                               program fact detail))
                                                                            facts)))
                                         :program (%solver-file solver)
                                         :answer answer
                                         (and mark (list :computed mark)))))
                    (setf (%solver-ks-solved ks)
                          (and (%commit-answer ks board references contents grounds)
                               (list references))))))))
           (setf done t))
      (unless done
        (setf (%solver-ks-solved ks) nil)
        (dolist (key keys)
          ;; an expert the policy does not let write may not remove either
          (handler-case (when (blackboard-protocol:section-bound-p board key)
                          (blackboard-protocol:remove-section board key))
            (space-forbidden () nil)))))))

(defmethod blackboard-protocol:ks-execute ((ks %solver-ks) board)
  (call-with-space-expert (%solver-ks-space ks) (blackboard-protocol:ks-name ks)
                          (lambda () (%keep-answer ks board))))

(defun %start-solver (space expert)
  (%start-deriver space expert
                  (make-instance '%solver-ks
                                 :space space
                                 :name (expert-entry-name expert)
                                 :solver (%expert-program expert)
                                 :watched (%find-sections space (expert-entry-watch expert))
                                 :derived (%find-sections space (expert-entry-sections expert))
                                 :reason (expert-entry-reason expert))))

(defmethod start-expert (space expert (kind (eql :constraints)))
  (%start-solver space expert))

(defmethod start-expert (space expert (kind (eql :optimize)))
  (%start-solver space expert))

(defmethod stop-expert (space expert (kind (eql :constraints)))
  (%stop-deriver space expert))

(defmethod stop-expert (space expert (kind (eql :optimize)))
  (%stop-deriver space expert))

;;; The manifest

(defgeneric %load-solver (solver file path &key watched kept checked accept backend budget)
  (:documentation "Read and check FILE, the rules of SOLVER, for the manifest PATH, and
return SOLVER. WATCHED, KEPT and CHECKED are the sections it reads, those an expert
keeps and those a checker checks. ACCEPT is the file of the acceptance rules."))

(defun %check-reason (path expert sections)
  "The section that says why there is no answer is declared, or the expert's own."
  (let* ((name (expert-entry-name expert))
         (key (expert-entry-reason expert))
         (section (find key sections :key #'section-key)))
    (cond ((member key (expert-entry-sections expert))
           (%manifest-error path "expert ~s: ~s is its ~s and one of its ~s"
                            name (%lower key) "reason" "sections"))
          (section
           (%require-overwrite path expert (list section)))
          ((not (eq key (%reason-key name)))
           (%manifest-error path "expert ~s: its ~s, the section ~s, has no [[section]] entry"
                            name "reason" (%lower key))))))

(defun %check-solver-expert (expert sections directory path)
  (let* ((name (expert-entry-name expert))
         (kind (expert-entry-kind expert))
         (budget (expert-entry-budget expert)))
    (%need-key path expert (expert-entry-rules expert) "rules")
    (%need-key path expert (expert-entry-watch expert) "watch")
    (%need-key path expert (expert-entry-sections expert) "sections")
    (when (and budget (minusp budget))
      (%manifest-error path "expert ~s: the ~s is negative" name "budget"))
    (when (eq :constraints kind)
      (loop for (key value) in (list (list "accept" (expert-entry-accept expert))
                                     (list "backend" (expert-entry-backend expert)))
            when value
              do (%manifest-error path "expert ~s: the key ~s is for experts of kind ~s"
                                  name key "optimize")))
    (when (and (expert-entry-backend expert)
               (null (find-optimize-backend (expert-entry-backend expert))))
      (%manifest-error path "expert ~s: no optimize backend is registered as ~s"
                       name (expert-entry-backend expert)))
    (%check-reason path expert sections)
    (let ((watched (%fact-sections path "expert" name (expert-entry-watch expert) sections))
          (kept (%fact-sections path "expert" name (expert-entry-sections expert) sections))
          (accept (expert-entry-accept expert)))
      (%require-overwrite path expert kept)
      (setf (%expert-program expert)
            (%make-solver (ecase kind
                            (:constraints '%constraint-program)
                            (:optimize '%problem))
                          (expert-entry-rules expert) directory path
                          :watched watched :kept kept :budget budget
                          :backend (expert-entry-backend expert)
                          :accept (and accept (merge-pathnames accept directory)))))))

(defun %check-solver-experts (experts sections directory path)
  "Check the experts of the kinds constraints and optimize, and give each its solver."
  (dolist (expert experts)
    (if (member (expert-entry-kind expert) '(:constraints :optimize))
        (%check-solver-expert expert sections directory path)
        (loop for (key value) in (list (list "reason" (expert-entry-reason expert))
                                       (list "accept" (expert-entry-accept expert))
                                       (list "backend" (expert-entry-backend expert))
                                       (list "budget"
                                             (and (not (eq :reflection (expert-entry-kind expert)))
                                                  (expert-entry-budget expert))))
              when value
                do (%manifest-error path "expert ~s: the key ~s is for experts of kind ~s and ~s"
                                    (expert-entry-name expert) key "constraints" "optimize")))))

(defun %check-program-checker (checker sections directory path)
  "Check CHECKER, which names a constraint program or a problem, and give it its
solver."
  (let* ((name (checker-name checker))
         (file (or (checker-constraints checker) (checker-problem checker)))
         (accept (checker-accept checker))
         (watched (%fact-sections path "checker" name (checker-watch checker) sections))
         (checked (%fact-sections path "checker" name
                                  (loop for section in sections
                                        when (member name (section-checkers section)
                                                     :test #'string=)
                                          collect (section-key section))
                                  sections)))
    (when (and accept (checker-constraints checker))
      (%manifest-error path "checker ~s: the key ~s goes with ~s" name "accept" "problem"))
    (setf (%checker-solver checker)
          (%make-solver (if (checker-problem checker) '%problem '%constraint-program)
                        file directory path
                        :watched watched :checked checked
                        :accept (and accept (merge-pathnames accept directory))))))

(defun %check-proposal (space section checker value inputs)
  "Does the program of CHECKER accept VALUE for SECTION? INPUTS are the values of what it
watches. Second value: the reasons it does not."
  (let ((reasons (%objections (%checker-solver checker)
                              (section-relation section)
                              (%project-section section value)
                              (loop for key in (checker-watch checker)
                                    for input in inputs
                                    append (%project-section (find-section space key)
                                                             input)))))
    (values (null reasons) reasons)))
