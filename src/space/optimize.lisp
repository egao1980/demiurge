(in-package #:demiurge/space)

;;; Optimization problems (docs/SPACE-S12.md): the rules of a file derive a problem in the
;;; vocabulary of optimize-protocol/logic, and its objective. Whether an answer is
;;; good enough is decided by rules, optimize-protocol/acceptance, for an exact backend
;;; and an inexact one alike, and never by a tolerance here.

(defparameter *problem-arities*
  '((:variable 2 3) (:row 4 5 6) (:term 5) (:minimize 3) (:maximize 3))
  "The relations that are the problem. (:MINIMIZE N K C): the variable N K has the
coefficient C in the objective; coefficients add.")

(defparameter *answer-arities*
  '((:value 3) (:total 1))
  "The relations that are the answer: the value of each variable, and the objective.")

(defparameter *acceptance-relations*
  '(:status :exact :accuracy :measured :expected :coarseness :no-estimate :at-least :at-most
    :soft :strict :accuracy-limit :coarseness-limit :variable-name :row-name
    :answered :outside :crossing :contradicted :unsure :coarse :wide :bounded)
  "The vocabulary of optimize-protocol/acceptance and of the names of a fact session.")

(defclass %problem (%solver)
  ((criteria :accessor %problem-criteria)
   (purpose :accessor %problem-purpose
            :documentation "The relations of watched sections that the criteria read.")
   (texts :accessor %problem-texts
          :documentation "What its files say: the rules, and the acceptance rules or NIL.")
   (backend :accessor %problem-backend)))

;;; The files

(defun %goal-atoms (goal)
  (cond ((atom goal) '())
        ((and (symbolp (first goal))
              (member (first goal) '("AND" "OR" "NOT") :test #'string=))
         (loop for part in (rest goal) append (%goal-atoms part)))
        (t (list goal))))

(defun %read-criteria (file path)
  "The criteria of FILE, added to the default ones: rules, a rule with no body being a
fact, and at most one (GOAL ...). Second value: the relations they read."
  (let ((rules '()) (facts '()) (goals '()))
    (flet ((refuse (reason)
             (%file-refusal path file "~a" reason)))
      (handler-case
          (progn
            (dolist (form (%read-forms file path))
              (if (and (consp form) (symbolp (first form)) (string= "GOAL" (first form))
                       (consp (rest form)) (null (cddr form)))
                  (push (second form) goals)
                  (let ((rule (%parse-rule form)))
                    (if (logic-protocol:rule-body rule)
                        (push rule rules)
                        (push (logic-protocol:rule-head rule) facts)))))
            (when (rest goals)
              (refuse "there can be only one goal"))
            (setf rules (nreverse rules) facts (nreverse facts))
            (let ((criteria (apply #'optimize-protocol/acceptance:extend-criteria
                                   optimize-protocol/acceptance:*default-criteria*
                                   :rules rules :facts facts
                                   (and goals (list :goal (first goals))))))
              ;; what JUDGE would refuse whatever the answer
              (logic-protocol:make-program
               :rules (optimize-protocol/acceptance:criteria-rules criteria))
              (optimize-protocol/acceptance:acceptance-test :criteria criteria)
              (values criteria
                      (union (%rules-relations rules)
                             (mapcar #'first (%goal-atoms (first goals)))))))
        (logic-protocol:logic-error (condition)
          (refuse (%logic-text condition)))
        (optimize-protocol:optimize-error (condition)
          (refuse (%logic-text condition)))))))

(defun %check-problem (rules file path watched checked)
  "Refuse what the vocabulary of a problem does not allow."
  (let ((heads (mapcar #'car (%head-arities rules)))
        (problem (mapcar #'first *problem-arities*))
        (answer (mapcar #'first *answer-arities*)))
    (flet ((refuse (control &rest relations)
             (apply #'%file-refusal path file control (mapcar #'%lower relations))))
      (dolist (section (append watched checked))
        (when (member (section-relation section) (append problem answer))
          (refuse "the section ~s has the relation ~s, which is part of a problem"
                  (section-key section) (section-relation section))))
      (unless (member :variable heads)
        (refuse "no rule derives ~s" :variable))
      (when (and (member :minimize heads) (member :maximize heads))
        (refuse "it has ~s and ~s" :minimize :maximize))
      (if checked
          (unless (member :value heads)
            (refuse "no rule derives ~s, what is proposed" :value))
          (when (member :value heads)
            (refuse "a rule derives ~s, which the solver gives" :value)))
      (when (member :total heads)
        (refuse "a rule derives ~s, which the solver gives" :total))
      (when (intersection answer (%relations-below problem rules))
        (refuse "the problem depends on the answer")))))

(defmethod %load-solver ((solver %problem) file path
                         &key watched kept checked accept backend budget)
  (let ((rules (%read-rules file path)))
    (%check-problem rules file path watched checked)
    (%check-rule-set rules file path
                     (append *problem-arities* *answer-arities*
                             (%arities watched) (%arities kept) (%arities checked)
                             (%head-arities rules))
                     (mapcar #'section-relation (append watched checked))
                     kept)
    (multiple-value-bind (criteria read)
        (if accept
            (%read-criteria accept path)
            optimize-protocol/acceptance:*default-criteria*)
      (let ((purpose (intersection (mapcar #'section-relation watched) read)))
        (dolist (relation purpose)
          (when (member relation *acceptance-relations*)
            (%file-refusal path accept "the relation ~s of a section is one of an answer"
                           (%lower relation))))
        (setf (slot-value solver 'program) (%definite-program rules file path)
              (slot-value solver 'reads) (union purpose (%rules-relations rules))
              (slot-value solver 'budget) budget
              (%problem-criteria solver) criteria
              (%problem-purpose solver) purpose
              (%problem-texts solver) (list (uiop:read-file-string file)
                                            (and accept (uiop:read-file-string accept)))
              (%problem-backend solver) backend)))
    solver))

;;; A problem

(defun %objective (program)
  (loop for sense in '(:minimize :maximize)
        for facts = (logic-protocol:program-facts program :relation sense)
        when facts
          return (list sense
                       (cons '+ (loop for (nil name of coefficient) in facts
                                      collect (list '* coefficient (list name of)))))))

(defun %problem-session (program backend)
  "The problem PROGRAM derives, for the backend registered as BACKEND or the exact one."
  (optimize-protocol/logic:make-fact-session
   program
   :objective (%objective program)
   :backend (if backend
                (funcall (find-optimize-backend backend))
                (make-instance 'optimize-backend-simplex:simplex-backend))))

;; The constraint solver and the exact backend call nothing. What a registered backend does is
;; not known.
(defmethod %made-by ((ks %solver-ks))
  (let ((solver (%solver-ks-solver ks)))
    (when (and (typep solver '%problem) (%problem-backend solver))
      (%value-hash (list :optimize (%problem-backend solver)
                         (nth-value 1 (find-optimize-backend (%problem-backend solver)))
                         (%problem-texts solver) (%solver-budget solver)
                         (mapcar (lambda (section)
                                   (list (%lower (section-key section))
                                         (section-relation section) (section-fields section)))
                                 (append (%solver-ks-watched ks) (%solver-ks-derived ks))))))))

(defun %pair-text (name of)
  (flet ((text (constant)
           (if (symbolp constant) (%lower constant) (princ-to-string constant))))
    (format nil "~a ~a" (text name) (text of))))

(defun %grounds-of (program fact)
  "The facts FACT of PROGRAM was derived from."
  (%fact-texts (logic-protocol:proof-base-facts (logic-protocol:explain program fact))))

(defun %find-row (program name of)
  (find-if (lambda (fact)
             (and (equal name (second fact)) (equal of (third fact))))
           (logic-protocol:program-facts program :relation :row)))

(defun %infeasible-reasons (session budget)
  (let* ((program (optimize-protocol/logic:fact-session-program session))
         (core (optimize-protocol/logic:explain-core session :budget budget)))
    (if core
        (loop for fact in (optimize-protocol/logic:core-explanation-core core)
              collect (%reason "conflict"
                               :constraint (%pair-text (second fact) (third fact))
                               :because (%grounds-of program fact)))
        ;; the budget was too small to say which
        (list (%reason "conflict")))))

;;; Good enough

(defun %judge (solver session solution facts)
  "The judgement of SOLUTION, an answer to the problem of SESSION. The criteria see the
names of variables and rows, and the facts of the sections they read."
  (optimize-protocol/acceptance:judge
   solution
   :criteria (%problem-criteria solver)
   :facts (append (optimize-protocol/logic:name-facts session)
                  (remove-if-not (lambda (fact)
                                   (member (logic-protocol:atom-relation fact)
                                           (%problem-purpose solver)))
                                 facts))))

(defun %goal-text (goal)
  (cond ((null goal) "()")
        ((consp goal) (format nil "(~{~a~^ ~})" (mapcar #'%goal-text goal)))
        ((keywordp goal) (format nil ":~a" (%lower goal)))
        ((symbolp goal) (%lower goal))
        (t (prin1-to-string goal))))

(defun %outside-reasons (session judgement)
  "One reason for each quantity of the answer that is outside a limit."
  (let ((program (optimize-protocol/logic:fact-session-program session)))
    (flet ((ask (pattern)
             (mapcar (lambda (answer) (mapcar #'cdr answer))
                     (optimize-protocol/acceptance:judgement-query judgement pattern))))
      (loop for (kind subject) in (ask '(:outside ?kind ?subject))
            for (low high) = (first (ask `(:measured ,kind ,subject ?low ?high)))
            for (least) = (find-if (lambda (limit) (< high (first limit)))
                                   (ask `(:at-least ,kind ,subject ?limit)))
            for (most) = (find-if (lambda (limit) (> low (first limit)))
                                  (ask `(:at-most ,kind ,subject ?limit)))
            for pair = (if (eq :row kind)
                           (optimize-protocol/logic:row-key session subject)
                           (optimize-protocol/logic:variable-key session subject))
            for row = (and (eq :row kind) pair
                           (%find-row program (first pair) (second pair)))
            collect (%reason "not-accepted"
                             :constraint (if pair
                                             (%pair-text (first pair) (second pair))
                                             (%lower kind))
                             :because (and row (%grounds-of program row))
                             :limit (if least (list ">=" least) (list "<=" most))
                             :got (/ (+ low high) 2))))))

(defun %not-accepted-reasons (session judgement)
  (or (%outside-reasons session judgement)
      (list (%reason "not-accepted"
                     :constraint (%goal-text
                                  (car (find nil (optimize-protocol/acceptance:judgement-results
                                                  judgement)
                                             :key #'cdr)))
                     :because (uiop:split-string
                               (string-right-trim
                                '(#\Newline)
                                (optimize-protocol/acceptance:judgement-explanation judgement))
                               :separator '(#\Newline))))))

;;; Solving

(defun %variable-support (program)
  "What allows the value of a variable: the rule that made the variable."
  (lambda (fact)
    (when (eq :value (logic-protocol:atom-relation fact))
      (let* ((variable (find-if (lambda (variable)
                                  (and (equal (second fact) (second variable))
                                       (equal (third fact) (third variable))))
                                (logic-protocol:program-facts program :relation :variable)))
             (proof (logic-protocol:explain program variable)))
        (values (logic-protocol:rule-name (first (logic-protocol:proof-rules proof)))
                (logic-protocol:proof-base-facts proof)
                t)))))

(defun %accepted-answer (solver session solution judgement facts)
  "The values of %SOLVE for SOLUTION, which JUDGEMENT accepts."
  (let* ((program (optimize-protocol/logic:fact-session-program session))
         (objective (optimize-protocol:solution-objective solution)))
    (values (logic-protocol:copy-program
             (%solver-program solver)
             :facts (append facts
                            (optimize-protocol/logic:value-facts session)
                            (and (realp objective) (list (list :total objective)))))
            (%variable-support program)
            (list :status (optimize-protocol:solution-status solution)
                  :objective objective
                  :accuracy (or (optimize-protocol:solution-accuracy solution)
                                optimize-protocol/acceptance:+default-accuracy+)
                  :backend (or (%problem-backend solver) "exact")
                  :accepted-by (loop for (goal . held)
                                       in (optimize-protocol/acceptance:judgement-results
                                           judgement)
                                     when held
                                       collect (%goal-text goal))))))

(defmethod %solve ((solver %problem) facts)
  (let ((program (logic-protocol:copy-program (%solver-program solver) :facts facts))
        (budget (%solver-budget solver)))
    (if (null (optimize-protocol/logic:problem-facts program))
        ;; no variable and no row: there is nothing to decide
        (values program (constantly nil) nil)
        (let ((session (%problem-session program (%problem-backend solver))))
          (case (nth-value 1 (optimize-protocol:update
                              (optimize-protocol/logic:fact-session-session session)
                              :budget budget))
            (:infeasible (values nil (%infeasible-reasons session budget)))
            (:unbounded (values nil (list (%reason "unbounded"))))
            (:budget (values nil (list (%reason "out-of-budget" :budget budget))))
            (t (let* ((solution (optimize-protocol:session-solution
                                 (optimize-protocol/logic:fact-session-session session)))
                      (judgement (%judge solver session solution facts)))
                 (if (optimize-protocol/acceptance:judgement-accepted-p judgement)
                     (%accepted-answer solver session solution judgement facts)
                     (values nil (%not-accepted-reasons session judgement))))))))))

(defmethod %objections ((solver %problem) relation proposed facts)
  (declare (ignore relation))
  (let* ((program (logic-protocol:copy-program (%solver-program solver)
                                               :facts (append facts proposed)))
         (session (%problem-session program nil))
         (values (loop for fact in (logic-protocol:program-facts program :relation :value)
                       for (nil name of value) = fact
                       collect (list (optimize-protocol/logic:variable-symbol session name of)
                                     value fact)))
         (misplaced (loop for (symbol nil fact) in values
                          when (or (null symbol)
                                   (< 1 (count symbol values :key #'first)))
                            collect fact))
         (missing (loop for fact in (logic-protocol:program-facts program :relation :variable)
                        unless (find (optimize-protocol/logic:variable-symbol
                                      session (second fact) (third fact))
                                     values :key #'first)
                          collect fact)))
    (cond (misplaced (list (%reason "not-allowed" :because (%fact-texts misplaced))))
          (missing (list (%reason "incomplete" :because (%fact-texts missing))))
          (t (let ((judgement (%judge solver session
                                      (optimize-protocol:make-solution
                                       (optimize-protocol/logic:fact-session-problem session)
                                       :feasible
                                       :values (loop for (symbol value) in values
                                                     collect (cons symbol value))
                                       :exact-p nil)
                                      facts)))
               (unless (optimize-protocol/acceptance:judgement-accepted-p judgement)
                 (%not-accepted-reasons session judgement)))))))
