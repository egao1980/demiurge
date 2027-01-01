(in-package #:demiurge/space)

;;; Constraint programs (docs/SPACE-S12.md): choices and constraints over the facts of
;;; sections, solved by logic-protocol/choices on a SAT solver.

(defclass %constraint-program (%solver)
  ((rules :accessor %choice-rules :documentation "Its choices and constraints.")))

(defun %rule-kind-p (kind)
  (lambda (rule)
    (eq kind (logic-protocol:rule-kind rule))))

(defmethod %load-solver ((solver %constraint-program) file path
                         &key watched kept checked budget &allow-other-keys)
  (let* ((rules (%read-rules file path '(:normal :choice :constraint)))
         (normal (remove-if-not (%rule-kind-p :normal) rules))
         (solved (remove-if (%rule-kind-p :normal) rules))
         (chosen (loop for rule in solved
                       append (loop for (relation . arguments)
                                      in (logic-protocol:rule-head-atoms rule)
                                    collect (cons relation (length arguments)))))
         (program (%definite-program normal file path)))
    (%check-rule-set rules file path
                     (append (%arities watched) (%arities kept) (%arities checked)
                             (%head-arities normal) chosen)
                     (append (mapcar #'section-relation watched)
                             (loop for section in checked
                                   unless (assoc (section-relation section) chosen)
                                     collect (section-relation section)))
                     kept)
    (when (and kept (null chosen))
      (%file-refusal path file "there is no choice in it"))
    (handler-case (logic-protocol/choices:check-choices program solved)
      (logic-protocol:logic-error (condition)
        (%file-refusal path file "~a" (%logic-text condition))))
    (setf (slot-value solver 'program) program
          (slot-value solver 'reads) (%rules-relations rules)
          (slot-value solver 'budget) budget
          (%choice-rules solver) solved)
    solver))

(defun %choose (solver program &optional fixed)
  (logic-protocol/choices:solve-choices program (%choice-rules solver)
                                        :fixed fixed
                                        :backend (make-instance 'sat-backend-cdcl:cdcl-backend)
                                        :budget (%solver-budget solver)))

(defun %literal-texts (literals)
  "The facts among LITERALS, ground ones, as texts; (not FACT) too, without the
comparisons."
  (loop for literal in literals
        when (logic-protocol:logic-atom-p literal)
          collect (%fact-text literal)
        when (and (consp literal) (symbolp (first literal)) (string= "NOT" (first literal))
                  (logic-protocol:logic-atom-p (second literal)))
          collect (cons "not" (%fact-text (second literal)))))

(defun %no-choice-reasons (word answer budget)
  "Why ANSWER has no solution; WORD says what its core is."
  (let ((unsupported (logic-protocol/choices:answer-unsupported answer)))
    (cond ((eq :budget (logic-protocol/choices:answer-status answer))
           (list (%reason "out-of-budget" :budget budget)))
          (unsupported
           (list (%reason "not-allowed" :because (%fact-texts unsupported))))
          (t
           (or (loop for instance in (logic-protocol/choices:answer-core answer)
                     for rule = (logic-protocol/choices:instance-rule instance)
                     collect (%reason word
                                      :constraint (logic-protocol:rule-name rule)
                                      :because (%literal-texts
                                                (logic-protocol/choices:instance-body
                                                 instance))))
               ;; the budget was too small to say which
               (list (%reason word)))))))

(defmethod %solve ((solver %constraint-program) facts)
  (let ((answer (%choose solver (logic-protocol:copy-program (%solver-program solver)
                                                             :facts facts))))
    (if (eq :solution (logic-protocol/choices:answer-status answer))
        (values (logic-protocol:copy-program
                 (%solver-program solver)
                 :facts (append facts (logic-protocol/choices:answer-facts answer)))
                (lambda (fact)
                  (multiple-value-bind (rule atoms)
                      (logic-protocol/choices:answer-support answer fact)
                    (values (and rule (logic-protocol:rule-name rule)) atoms nil)))
                (list :status :solution
                      :constraints (mapcar #'logic-protocol:rule-name
                                           (remove-if-not (%rule-kind-p :constraint)
                                                          (%choice-rules solver)))))
        (values nil (%no-choice-reasons "conflict" answer (%solver-budget solver))))))

(defmethod %objections ((solver %constraint-program) relation proposed facts)
  (let* ((chosen (find relation (%choice-rules solver)
                       :test (lambda (relation rule)
                               (find relation (logic-protocol:rule-head-atoms rule)
                                     :key #'logic-protocol:atom-relation))))
         (answer (%choose solver
                          (logic-protocol:copy-program
                           (%solver-program solver)
                           :facts (if chosen facts (append facts proposed)))
                          (and chosen (list (cons relation proposed))))))
    (unless (eq :solution (logic-protocol/choices:answer-status answer))
      (%no-choice-reasons "violated" answer (%solver-budget solver)))))
