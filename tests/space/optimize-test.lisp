(in-package #:demiurge/space/tests)

;;; Slice S12 (docs/SPACE-S12.md): experts of kind optimize, answers accepted by
;;; rules, and checkers that name a problem.

(defparameter *diet-problem*
  "(rule amount (:variable \"amount\" ?f) :- (:food ?f ?c ?p))
(rule not-negative (:row \"not-negative\" ?f :>= 0) :- (:food ?f ?c ?p))
(rule (:term \"not-negative\" ?f \"amount\" ?f 1) :- (:food ?f ?c ?p))
(rule stock (:row \"stock\" ?f :<= ?s) :- (:stock ?f ?s))
(rule (:term \"stock\" ?f \"amount\" ?f 1) :- (:stock ?f ?s))
(rule enough (:row \"enough\" \"protein\" :>= ?n) :- (:need ?n))
(rule (:term \"enough\" \"protein\" \"amount\" ?f ?p) :- (:food ?f ?c ?p))
")

(defparameter *diet-rules*
  (concatenate 'string *diet-problem*
               "(rule price (:minimize \"amount\" ?f ?c) :- (:food ?f ?c ?p))
(rule buy (:buy ?f ?a) :- (:value \"amount\" ?f ?a) (> ?a 0))
(rule costs (:costs ?t) :- (:total ?t))
"))

(defparameter *diet-proposal*
  (concatenate 'string *diet-problem* "(rule (:value \"amount\" ?f ?a) :- (:proposed ?f ?a))
"))

(defparameter *diet-watch* '("foods" "stock" "need"))

(defun diet-inputs ()
  (concatenate 'string
               (section-entry "foods" "relation = \"food\""
                              "fields = [\"name\", \"cost\", \"protein\"]")
               (section-entry "stock" "relation = \"stock\"" "fields = [\"name\", \"amount\"]")
               (section-entry "need" "relation = \"need\"")
               (section-entry "limit" "relation = \"limit\"")
               (section-entry "shopping" "relation = \"buy\"" "fields = [\"name\", \"amount\"]")
               (section-entry "cost" "relation = \"costs\"")))

(defun diet-space (root &key (watch *diet-watch*) files lines)
  "LINES: more of the [[expert]]."
  (solver-space root (list* "rules/diet.dl" *diet-rules* files)
                (diet-inputs)
                (apply #'program-expert "optimize" "buyer" watch '("shopping" "cost")
                       "rules = \"rules/diet.dl\"" lines)))

(defun fill-diet (space &key (need 100))
  (space:space-write space "owner" :foods '((:name "oats" :cost 2 :protein 10)
                                            (:name "beans" :cost 3 :protein 20)))
  (space:space-write space "owner" :stock '((:name "oats" :amount 3) (:name "beans" :amount 4)))
  (space:space-write space "owner" :need need))

(defparameter *best-diet* '((:name "beans" :amount 4) (:name "oats" :amount 2)))

;;; An inexact backend: the exact answer, moved a little.

(defclass moved-backend (optimize-backend-simplex:simplex-backend)
  ((by :initarg :by :reader moved-by)
   (accuracy :initarg :accuracy :reader moved-accuracy)
   (hook :initarg :hook :initform nil :reader moved-hook)))

(defmethod optimize-protocol:backend-solve ((backend moved-backend) problem &key budget)
  (declare (ignore budget))
  (when (moved-hook backend)
    (funcall (moved-hook backend)))
  (let ((solution (call-next-method)))
    (if (eq :optimal (optimize-protocol:solution-status solution))
        (optimize-protocol:make-solution
         problem :optimal
         :values (loop for (name . value) in (optimize-protocol:solution-values solution)
                       collect (cons name (+ value (moved-by backend))))
         :exact-p nil :accuracy (moved-accuracy backend))
        solution)))

(defvar *during-solve* nil)

(defun ensure-backends ()
  (space:register-optimize-backend
   "s12-close" (lambda () (make-instance 'moved-backend :by -1/100000 :accuracy 1/10000)))
  (space:register-optimize-backend
   "s12-wrong" (lambda () (make-instance 'moved-backend :by -1 :accuracy 1/10000)))
  (space:register-optimize-backend
   "s12-slow" (lambda ()
                (make-instance 'moved-backend :by 0 :accuracy 0
                                              :hook (lambda ()
                                                      (when *during-solve*
                                                        (funcall *during-solve*)))))))

;;; The expert

(deftest an-optimize-expert-keeps-the-best-answer
  (with-space-root (root)
    (with-open-space (s (diet-space root))
      (fill-diet s)
      (settle s)
      (ok (null (bb:blackboard-errors (space:space-board s))))
      (ok (equal *best-diet* (board-value s :shopping)))
      (ok (equal '(16) (board-value s :cost)))
      (ok (eq :gone (board-value s :expert.buyer/reason)))
      (let* ((why (space:entry-justification s :shopping))
             (answer (getf why :answer)))
        (ok (eq :derived (getf why :origin)))
        (ok (equal "rules/diet.dl" (getf why :program)))
        (ok (eq :optimal (getf answer :status)))
        (ok (eql 0 (getf answer :accuracy)))
        (ok (equal '("(:answered)" "(not (:contradicted))" "(not (:unsure))" "(not (:coarse))")
                   (getf answer :accepted-by)))
        (ok (equal '("foods" "need" "stock")
                   (sort (mapcar (lambda (from) (getf from :entry)) (getf why :from)) #'string<)))
        (ok (equal '(:fact ("buy" "beans" 4) :rules ("buy" "amount")
                     :facts (("value" "amount" "beans" 4) ("food" "beans" 3 20)))
                   (find '("buy" "beans" 4) (getf why :because)
                         :key (lambda (one) (getf one :fact)) :test #'equal)))))))

(deftest an-impossible-problem-names-its-rows
  (with-space-root (root)
    (with-open-space (s (diet-space root))
      (fill-diet s)
      (settle s)
      (space:space-write s "owner" :need 200)
      (settle s)
      (ok (eq :gone (board-value s :shopping)))
      (ok (eq :gone (board-value s :cost)))
      (ok (equal '("enough protein" "stock beans" "stock oats")
                 (sort (copy-list (reason-names s :expert.buyer/reason)) #'string<)))
      (let ((enough (find "enough protein" (board-value s :expert.buyer/reason)
                          :key (lambda (entry) (getf entry :constraint)) :test #'equal)))
        (ok (equal "conflict" (getf enough :reason)))
        (ok (member '("need" 200) (getf enough :because) :test #'equal)))
      (space:space-write s "owner" :need 100)
      (settle s)
      (ok (equal *best-diet* (board-value s :shopping)))
      (ok (eq :gone (board-value s :expert.buyer/reason))))))

(deftest an-answer-without-end-and-a-budget-are-reasons
  (with-space-root (root)
    (with-open-space (s (solver-space
                         root (list "rules/diet.dl"
                                    (concatenate 'string *diet-problem*
                                                 "(rule (:maximize \"amount\" ?f ?c) :- (:food ?f ?c ?p))
(rule (:buy ?f ?a) :- (:value \"amount\" ?f ?a))"))
                         (diet-inputs)
                         (program-expert "optimize" "buyer" *diet-watch* '("shopping")
                                       "rules = \"rules/diet.dl\"")))
      (fill-diet s)
      (space:with-space-member (s "owner")
        (bb:remove-section (space:space-board s) :stock))
      (settle s)
      (ok (equal '((:reason "unbounded")) (board-value s :expert.buyer/reason)))))
  (with-space-root (root)
    (with-open-space (s (diet-space root :lines '("budget = 0")))
      (fill-diet s)
      (settle s)
      (ok (eq :gone (board-value s :shopping)))
      (ok (equal '((:reason "out-of-budget" :budget 0)) (board-value s :expert.buyer/reason))))))

(deftest a-selection-is-a-problem-of-booleans
  (with-space-root (root)
    (with-open-space (s (solver-space
                         root (list "rules/pick.dl"
                                    "(rule pick (:variable \"pick\" ?f :boolean) :- (:food ?f ?c ?p))
(rule afford (:row \"afford\" \"all\" :<= ?l) :- (:limit ?l))
(rule (:term \"afford\" \"all\" \"pick\" ?f ?c) :- (:food ?f ?c ?p))
(rule (:maximize \"pick\" ?f ?p) :- (:food ?f ?c ?p))
(rule (:buy ?f 1) :- (:value \"pick\" ?f 1))")
                         (diet-inputs)
                         (program-expert "optimize" "picker" '("foods" "limit") '("shopping")
                                         "rules = \"rules/pick.dl\"")))
      (space:space-write s "owner" :foods '((:name "a" :cost 2 :protein 5)
                                            (:name "b" :cost 3 :protein 4)
                                            (:name "c" :cost 1 :protein 3)))
      (space:space-write s "owner" :limit 4)
      (settle s)
      (ok (equal '((:name "a" :amount 1) (:name "c" :amount 1)) (board-value s :shopping)))
      (ok (eql 8 (getf (getf (space:entry-justification s :shopping) :answer) :objective))))))

(deftest an-answer-and-its-reason-survive-a-reopen
  (with-space-root (root)
    (multiple-value-bind (s dir) (diet-space root)
      (space:open-space s)
      (fill-diet s)
      (settle s)
      (let ((why (space:entry-justification s :shopping)))
        (space:close-space s)
        (with-open-space (again (space:load-space dir))
          (ok (equal *best-diet* (board-value again :shopping)))
          (let ((steps (journal-length again)))
            (settle again)
            (ok (= steps (journal-length again))))
          (ok (equal why (space:entry-justification again :shopping)))
          (space:space-write again "owner" :need 200))
        (with-open-space (again (space:load-space dir))
          (settle again)
          (ok (eq :gone (board-value again :shopping)))
          (ok (= 3 (length (board-value again :expert.buyer/reason)))))))))

;;; Good enough

(deftest an-inexact-answer-is-accepted-by-rules
  (ensure-backends)
  (with-space-root (root)
    (with-open-space (s (diet-space root :lines '("backend = \"s12-close\"")))
      (fill-diet s)
      (settle s)
      (ok (equal (list (list :name "beans" :amount (- 4 1/100000))
                       (list :name "oats" :amount (- 2 1/100000)))
                 (board-value s :shopping))
          "short of the need by less than the answer is accurate to")
      (let ((answer (getf (space:entry-justification s :shopping) :answer)))
        (ok (eql 1/10000 (getf answer :accuracy)))
        (ok (getf answer :accepted-by))))))

(deftest an-answer-that-breaks-a-row-is-not-accepted
  (ensure-backends)
  (with-space-root (root)
    (with-open-space (s (diet-space root :lines '("backend = \"s12-wrong\"")))
      (fill-diet s)
      (settle s)
      (ok (eq :gone (board-value s :shopping)) "called optimal, and nothing of it is written")
      (ok (equal '((:reason "not-accepted" :constraint "enough protein" :because (("need" 100))
                    :limit (">=" 100) :got 70))
                 (board-value s :expert.buyer/reason))))))

(deftest the-purpose-is-stated-as-rules
  (ensure-backends)
  (flet ((answer (accept &rest lines)
           "The shopping, and the constraints of the reason."
           (with-space-root (root)
             (with-open-space (s (diet-space root :watch (append *diet-watch* '("limit"))
                                                  :files (list "rules/good.dl" accept)
                                                  :lines (cons "accept = \"rules/good.dl\"" lines)))
               (space:space-write s "owner" :limit 15)
               (fill-diet s)
               (settle s)
               (list (board-value s :shopping) (board-value s :expert.buyer/reason))))))
    (testing "a limit that is a fact of the board"
      (destructuring-bind (shopping reason)
          (answer "(rule (:at-most :objective 0 ?l) :- (:limit ?l))")
        (ok (eq :gone shopping) "16 is the best there is, and it is not good enough")
        (ok (equal "not-accepted" (getf (first reason) :reason)))
        (ok (equal "objective" (getf (first reason) :constraint)))
        (ok (equal '("<=" 15) (getf (first reason) :limit)))
        (ok (eql 16 (getf (first reason) :got)))))
    (testing "a switch"
      (destructuring-bind (shopping reason)
          (answer "(rule (:strict :row))" "backend = \"s12-close\"")
        (ok (eq :gone shopping))
        (ok (equal "(not (:unsure))" (getf (first reason) :constraint)))
        (ok (every #'stringp (getf (first reason) :because)))))
    (testing "a goal of one's own"
      (destructuring-bind (shopping reason)
          (answer "(rule (:cheap) :- (:measured :objective 0 ?lo ?hi) (:limit ?l) (<= ?lo ?l))
(goal (or (:cheap) (:status :optimal)))")
        (ok (equal *best-diet* shopping))
        (ok (eq :gone reason))))))

;;; While it solves

(deftest a-solve-holds-no-lock-and-a-stale-answer-is-not-written
  (ensure-backends)
  (with-space-root (root)
    (with-open-space (s (diet-space root :lines '("backend = \"s12-slow\"")))
      (let ((free nil) (times 0) (seen '()))
        (fill-diet s)
        (setf *during-solve*
              (lambda ()
                (when (= 1 (incf times))
                  (setf free (on-another-thread
                              (lambda () (space:space-write s "owner" :need 80)))))
                (push (board-value s :shopping) seen)))
        (unwind-protect (settle s)
          (setf *during-solve* nil))
        (ok free "another thread writes while the solver runs")
        (ok (equal '((:name "beans" :amount 4)) (board-value s :shopping)) "for the need of 80")
        (ok (every (lambda (value) (eq :gone value)) seen)
            "the answer for the need of 100 was never on the board")))))

;;; The manifest

(deftest-parametrize a-problem-is-checked-at-load
    ((part rules)
     :ids ("no variable" "shape" "both senses" "reads the answer" "derives the answer"
           "derives the total" "no rule for the section" "a choice" "unknown relation")
     ("variable" "(rule (:buy ?f 1) :- (:food ?f ?c ?p))")
     ("argument" "(rule (:variable ?f) :- (:food ?f ?c ?p))
(rule (:buy ?f ?a) :- (:value \"a\" ?f ?a))")
     ("maximize" "(rule (:variable \"a\" ?f) :- (:food ?f ?c ?p))
(rule (:minimize \"a\" ?f 1) :- (:food ?f ?c ?p))
(rule (:maximize \"a\" ?f 1) :- (:food ?f ?c ?p))
(rule (:buy ?f ?a) :- (:value \"a\" ?f ?a))")
     ("the answer" "(rule (:variable \"a\" ?f) :- (:food ?f ?c ?p))
(rule (:much ?f) :- (:value \"a\" ?f ?a) (> ?a 5))
(rule (:row \"r\" ?f :<= 1) :- (:much ?f))
(rule (:buy ?f ?a) :- (:value \"a\" ?f ?a))")
     ("\"value\"" "(rule (:variable \"a\" ?f) :- (:food ?f ?c ?p))
(rule (:value \"a\" ?f 1) :- (:food ?f ?c ?p))
(rule (:buy ?f ?a) :- (:value \"a\" ?f ?a))")
     ("\"total\"" "(rule (:variable \"a\" ?f) :- (:food ?f ?c ?p))
(rule (:total 1) :- (:food ?f ?c ?p))
(rule (:buy ?f ?a) :- (:value \"a\" ?f ?a))")
     ("\"buy\"" "(rule (:variable \"a\" ?f) :- (:food ?f ?c ?p))")
     ("does not load" "(rule (choice 1 1 (:variable \"a\" ?f)) :- (:food ?f ?c ?p))")
     ("nosuch" "(rule (:variable \"a\" ?f) :- (:nosuch ?f))"))
  (let ((report (solver-refusal (list "rules/test.dl" rules)
                                (diet-inputs)
                                (program-expert "optimize" "buyer" *diet-watch* '("shopping")
                                              "rules = \"rules/test.dl\""))))
    (ok (and report (search part report)) (princ-to-string report))))

(deftest-parametrize acceptance-rules-are-checked-at-load
    ((part accept)
     :ids ("does not read" "two goals" "a bad goal" "unsafe" "unknown form" "an estimate")
     ("good.dl" "(rule (:a)")
     ("one goal" "(goal (:answered)) (goal (:exact))")
     ("good.dl" "(goal 3)")
     ("good.dl" "(rule (:at-most :row ?x 1) :- (:answered))")
     ("good.dl" "(accept)")
     ("good.dl" "(rule (:expected :objective 0 -1))"))
  (let ((report (solver-refusal (list "rules/diet.dl" *diet-rules* "rules/good.dl" accept)
                                (diet-inputs)
                                (program-expert "optimize" "buyer" *diet-watch* '("shopping")
                                              "rules = \"rules/diet.dl\""
                                              "accept = \"rules/good.dl\""))))
    (ok (and report (search part report)) (princ-to-string report))))

(deftest an-optimize-entry-is-checked-at-load
  (let ((files (list "rules/diet.dl" *diet-rules*)))
    (flet ((refused (part &rest entries)
             (let ((report (apply #'solver-refusal files (diet-inputs) entries)))
               (ok (and report (search part report)) (princ-to-string report))))
           (expert (&rest lines)
             (apply #'program-expert "optimize" "buyer" *diet-watch* '("shopping") lines)))
      (refused "rules" (expert))
      (refused "s12-nowhere" (expert "rules = \"rules/diet.dl\"" "backend = \"s12-nowhere\""))
      (refused "nofile" (expert "rules = \"rules/diet.dl\"" "accept = \"rules/nofile.dl\""))
      (refused "backend" (lines "[[expert]]" "name = \"a\"" "kind = \"agent\"" "backend = \"x\""))
      (refused "relation" (section-entry "vs" "relation = \"variable\"" "fields = [\"a\", \"b\"]")
               (program-expert "optimize" "buyer" (cons "vs" *diet-watch*) '("shopping")
                             "rules = \"rules/diet.dl\"")))))

;;; The checker

(defun proposed-diet-space (root &optional accept)
  (solver-space root (list "rules/proposal.dl" *diet-proposal* "rules/good.dl" (or accept ""))
                (diet-inputs)
                (section-entry "s5f/diet" "relation = \"proposed\"" "fields = [\"name\", \"amount\"]"
                               "checkers = [\"feasible\"]")
                (program-checker "feasible" "problem" "rules/proposal.dl" "foods" "stock" "need")
                (if accept (lines "accept = \"rules/good.dl\"") "")))

(defun diet (oats beans)
  (list (list :name "oats" :amount oats) (list :name "beans" :amount beans)))

(deftest a-proposal-is-checked-against-a-problem
  (with-space-root (root)
    (with-open-space (s (proposed-diet-space root))
      (fill-diet s)
      (ok (null (propose s :s5f/diet (diet 3 4))) "not the best, and good enough")
      (ok (null (propose s :s5f/diet (diet 2.0000000001d0 4))) "floats too")
      (flet ((refusal (value)
               (space:section-check-failed-counterexample (propose s :s5f/diet value))))
        (ok (equal '((:reason "not-accepted" :constraint "enough protein" :because (("need" 100))
                      :limit (">=" 100) :got 90))
                   (refusal (diet 1 4))))
        (ok (equal '("stock oats")
                   (mapcar (lambda (entry) (getf entry :constraint)) (refusal (diet 9 4)))))
        (ok (equal '((:reason "incomplete" :because (("variable" "amount" "beans"))))
                   (refusal '((:name "oats" :amount 1)))))
        (ok (equal '((:reason "not-allowed" :because (("value" "amount" "rice" 1))))
                   (refusal (append (diet 3 4) '((:name "rice" :amount 1))))))
        (ok (equal "not-allowed" (getf (first (refusal (append (diet 3 4) (diet 2 4)))) :reason))
            "two amounts of one food")))))

(deftest an-acceptance-rule-of-a-checker
  (with-space-root (root)
    (with-open-space (s (proposed-diet-space root "(rule (:at-most :value ?x 3) :- (:variable-name ?x \"amount\" \"beans\"))"))
      (fill-diet s :need 80)
      (ok (null (propose s :s5f/diet (diet 2 3))))
      (let ((refused (propose s :s5f/diet (diet 0 4))))
        (ok refused)
        (ok (equal '(:reason "not-accepted" :constraint "amount beans" :because () :limit ("<=" 3) :got 4)
                   (first (space:section-check-failed-counterexample refused))))))))
