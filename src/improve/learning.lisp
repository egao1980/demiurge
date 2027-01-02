(in-package #:demiurge/improve)

;;; The trial of a lesson of a space (docs/SPACE-S11.md): its expert as it is against
;;; the same expert with the lesson, on the cases of the space.

(defclass expectation-scorer (eval:eval-scorer) ()
  (:documentation "1 when the answer meets the expectations of the case, else 0."))

(defmethod eval:score-case ((scorer expectation-scorer) case actual)
  (let ((unmet (demiurge/space:unmet-expectation (eval:eval-case-input case) actual)))
    (eval:make-eval-score :value (if unmet 0 1)
                          :verdict (if unmet :fail :pass)
                          :rationale (if unmet (format nil "expected ~s" unmet) ""))))

(defgeneric %answer (kind space lesson case with-lesson-p)
  (:documentation "What the section of CASE holds when the expert of LESSON, of KIND,
answers it.")
  (:method ((kind (eql :rule)) space lesson case with-lesson-p)
    (second (assoc (getf case :section)
                   (demiurge/space:expert-conclusions
                    space (getf lesson :expert) (getf case :given)
                    :lesson (and with-lesson-p (getf lesson :id)))
                   :test #'string-equal)))
  (:method ((kind (eql :skill)) space lesson case with-lesson-p)
    (let ((expert (getf lesson :expert)))
      (multiple-value-bind (ks domain) (space-expert-ks space expert)
        (let ((catalogue (or (agent-ks-catalogue ks) (expert-catalogue domain)))
              (prompt (find (agent-ks-prompt-key ks) (getf case :given)
                            :key #'first :test #'string-equal)))
          (try-agent-ks ks (if prompt (second prompt) (getf case :text))
                        :skills (append (demiurge/space:learned-skills space expert)
                                        (and with-lesson-p (list (getf lesson :text))))
                        :catalogue (and catalogue (make-restricted-catalogue catalogue)))))))
  (:method ((kind (eql :prompt)) space lesson case with-lesson-p)
    (flet ((given (name)
             (or (second (assoc name (getf case :given) :test #'string-equal)) "")))
      (try-assistant space (if with-lesson-p
                               (getf lesson :text)
                               (demiurge/space:assistant-prompt space))
                     (given "question") (given "context")))))

(defun %case-scores (case baseline-runs candidate-runs)
  "What DEMIURGE/SPACE:TRY-LESSON wants to know about CASE."
  (labels ((results (runs)
             (loop for run in runs
                   collect (find case (eval:eval-run-results run)
                                 :key (lambda (result)
                                        (eval:eval-case-input (eval:eval-case-result-case result))))))
           (score (result)
             (eval:eval-score-value (eval:eval-case-result-score result)))
           (mean (results)
             (/ (reduce #'+ results :key #'score) (length results))))
    (let ((after (results candidate-runs)))
      (list :case (getf case :case)
            :before (mean (results baseline-runs))
            :after (mean after)
            ;; an answer that failed, when there is one
            :got (eval:eval-case-result-actual
                  (or (find 1 after :key #'score :test #'/=) (first after)))))))

(defun trial-lesson (space member id &key (trials 1) wall-clock)
  "Try the lesson ID of SPACE, a proposed rule or skill, as MEMBER, who needs the action
trial on space/learned/<expert>: its expert answers every case it can be tried on
(DEMIURGE/SPACE:LEARNING-CASES) as it is, and with the lesson. Whether it passed is
recorded; nothing else changes. Returns the lesson, a plist with its :STATE and :TRIAL
(DEMIURGE/SPACE:SPACE-LESSONS).

A skill is tried TRIALS times, since a model may answer differently, in at most
WALL-CLOCK seconds, when given, or TRIAL-TIMEOUT is signalled. The tools of the
catalogue that have side effects are left out (TRY-AGENT-KS, MAKE-RESTRICTED-CATALOGUE)."
  (check-type trials (integer 1))
  (demiurge/space:try-lesson
   space member id
   (lambda (lesson cases)
     (let ((kind (getf lesson :kind))
           (dataset (eval:make-eval-dataset
                     :name (getf lesson :entry)
                     :cases (loop for case in cases
                                  collect (eval:make-eval-case :input case :expected (getf case :expect))))))
       (flet ((answer (with-lesson-p)
                (lambda (case)
                  (%answer kind space lesson case with-lesson-p))))
         (let ((paired (call-with-wall-clock
                        wall-clock
                        (lambda ()
                          (eval:run-paired-trials
                           dataset (answer nil) (answer t)
                           :n (if (eq :rule kind) 1 trials)
                           :scorers (list (make-instance 'expectation-scorer)))))))
           (loop for case in cases
                 collect (%case-scores case
                                       (eval:paired-trial-result-baseline-runs paired)
                                       (eval:paired-trial-result-candidate-runs paired)))))))))
