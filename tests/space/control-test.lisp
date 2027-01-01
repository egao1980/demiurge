(in-package #:demiurge/space/tests)

;;; Slice S5d (docs/SPACE-S5D.md): which activation runs next is decided by
;;; rules over the sections space/control/*, and the board says why.

(defvar *ran* (list '())
  "A box: the experts of these tests that ran, newest first.")

(defun ensure-control-functions ()
  (dolist (name '("a" "b" "c"))
    (let ((name name))
      (space:register-expert-function
       (format nil "s5d-~a" name)
       (lambda (&rest inputs)
         (push name (car *ran*))
         (format nil "~a of ~s" name inputs))))))

(defun ran ()
  "Who ran since the last call, in order."
  (prog1 (reverse (car *ran*))
    (setf (car *ran*) '())))

(defun abc-entry (name &rest watch)
  "An expert NAME that computes out/NAME from the sections WATCH."
  (concatenate 'string
               (section-entry (format nil "out/~a" name))
               (function-entry name (format nil "s5d-~a" name) watch
                               (format nil "out/~a" name))))

(defun control-entries (&rest names)
  (apply #'concatenate 'string
         (loop for name in names
               collect (section-entry (format nil "space/control/~a" name)))))

(defun control-space (root &rest entries)
  "The fixture space with the sections in and more, and ENTRIES."
  (ensure-control-functions)
  (ran)
  (apply #'function-space root (section-entry "in") (section-entry "more") entries))

(defun abc-space (root &rest control)
  "a, b and c each watch the section in; CONTROL are the control sections."
  (control-space root (apply #'control-entries control)
                 (abc-entry "a" "in") (abc-entry "b" "in") (abc-entry "c" "in")))

(defun strategy (&rest criteria)
  (loop for criterion in criteria
        for rank from 1
        collect (list :rank rank :by criterion)))

(defun order-after (space value)
  "Who runs, in order, when the owner writes VALUE to the section in."
  (ran)
  (space:space-write space "owner" :in value)
  (settle space)
  (ran))

(deftest without-a-control-board-nothing-changes
  (with-space-root (root)
    (with-open-space (s (abc-space root))
      (ok (equal '("a" "b" "c") (order-after s 1)) "the agenda order")
      (ok (null (space:why-ran s)))
      (ok (not (bb:section-bound-p (space:space-board s) :space/control/choice))
          "and no record"))))

(deftest the-focus-decides-who-runs-first
  (with-space-root (root)
    (with-open-space (s (abc-space root "focus"))
      (ok (equal '("a" "b" "c") (order-after s 1)) "no focus yet")
      (space:space-write s "owner" :space/control/focus '("c"))
      (ok (equal '("c" "a" "b") (order-after s 2)))
      (space:space-write s "owner" :space/control/focus '("out/b"))
      (ok (equal '("b" "a" "c") (order-after s 3)) "by the section it keeps")
      (space:space-write s "owner" :space/control/focus '("in"))
      (ok (equal '("a" "b" "c") (order-after s 4))
          "by the section that woke it: all of them, so the agenda order"))))

(deftest the-board-says-why-an-expert-ran
  (with-space-root (root)
    (with-open-space (s (abc-space root "focus"))
      (space:space-write s "owner" :space/control/focus '("c"))
      (order-after s 1)
      (let* ((why (space:why-ran s "c"))
             (focus (find "space/control/focus" (getf why :from)
                          :key (lambda (from) (getf from :entry)) :test #'equal))
             (reason (first (getf why :because))))
        (ok (equal "c on in" (getf why :chosen)))
        (ok (equal "c" (getf why :expert)))
        (ok (equal "in" (getf why :section)))
        (ok (equal '("a on in" "b on in") (getf why :over)))
        (ok (equal '("focus") (getf why :by)))
        (ok (null (getf why :tied)))
        (ok (eql (getf (space:entry-justification s :space/control/focus) :event)
                 (getf focus :event)))
        (ok (getf focus :current))
        (ok (equal '("beats" "c on in" "a on in" "focus") (getf reason :fact)))
        (ok (member "focus" (getf reason :rules) :test #'equal))
        (ok (member '("focus" "c") (getf reason :facts) :test #'equal))
        (testing "the one after it was a tie"
          (let ((why (space:why-ran s)))
            (ok (equal "a on in" (getf why :chosen)))
            (ok (equal '("b on in") (getf why :tied)))
            (ok (null (getf why :by)))))
        (testing "b was the only one left: no choice"
          (ok (null (space:why-ran s "b"))))
        (testing "an earlier one by its event, and as a justification"
          (ok (equal why (space:why-ran s (getf why :event))))
          (ok (equal (getf (space:why-ran s) :event)
                     (getf (space:entry-justification s :space/control/choice) :event))))
        (testing "a choice is a record and never stale"
          (space:space-write s "owner" :space/control/focus '("a"))
          (ok (null (space:stale-entries s))))))))

(deftest-parametrize the-strategy-orders-the-criteria
    ((criteria expected)
     :ids ("recency" "specificity" "focus-recency" "recency-focus" "none")
     ('("recency") '("b" "c" "a"))
     ('("specificity") '("c" "a" "b"))
     ('("focus" "recency") '("a" "b" "c"))
     ('("recency" "focus") '("b" "c" "a"))
     ('("nobody-derives-this") '("a" "b" "c")))
  ;; in is written first, then more: it wakes a, then b and c
  (with-space-root (root)
    (with-open-space (s (control-space root (control-entries "strategy" "focus")
                                       (abc-entry "a" "in") (abc-entry "b" "more")
                                       (abc-entry "c" "in" "more")))
      (space:space-write s "owner" :space/control/strategy (apply #'strategy criteria))
      (space:space-write s "owner" :space/control/focus '("a"))
      (space:space-write s "owner" :in 1)
      (space:space-write s "owner" :more 1)
      (settle s)
      (ok (equal expected (ran))))))

(deftest a-control-expert-keeps-the-focus-and-runs-first
  (with-space-root (root)
    (ensure-control-functions)
    (let ((s (rules-space
              root
              "(rule urgent-first (:focus ?expert) :- (:topic ?expert))"
              (section-entry "in") (section-entry "topic" "relation = \"topic\"")
              (control-entries "focus")
              (abc-entry "a" "in") (abc-entry "b" "in")
              (rules-entry "steering" '("topic") '("space/control/focus")))))
      (with-open-space (s s)
        (settle s)
        (ran)
        (space:with-space-member (s "owner")
          (bb:update-sections (space:space-board s) '((:write :in 1) (:write :topic ("b")))))
        (settle s)
        (ok (equal '("b") (space:space-read s "owner" :space/control/focus)))
        (ok (equal '("b" "a") (ran)) "the focus was there before they ran")
        (ok (equal '("control") (getf (space:why-ran s "steering") :by)))
        (ok (refusal (lambda ()
                       (space:space-write s "owner" :space/control/focus '("a"))))
            "a derived section is its expert's")))))

(defparameter *by-name* "(rule later-name (:better \"name\" ?a ?b)
  :- (:expert ?a ?x) (:expert ?b ?y) (> ?x ?y))")

(deftest a-space-has-rating-rules-of-its-own
  (with-space-root (root)
    (with-open-space (s (abc-space root "strategy" "rating"))
      (space:space-write s "owner" :space/control/rating *by-name*)
      (ok (equal '("a" "b" "c") (order-after s 1)) "the strategy does not name it")
      (space:space-write s "owner" :space/control/strategy (strategy "name"))
      (ok (equal '("c" "b" "a") (order-after s 2)))
      (let ((why (space:why-ran s "c")))
        (ok (equal '("name") (getf why :by)))
        (ok (member "later-name" (getf (first (getf why :because)) :rules) :test #'equal))
        (ok (member "space/control/rating" (getf why :from)
                    :key (lambda (from) (getf from :entry)) :test #'equal))))))

(deftest rating-rules-that-go-in-a-circle-leave-the-agenda-order
  (with-space-root (root)
    (with-open-space (s (abc-space root "strategy" "rating"))
      (space:space-write s "owner" :space/control/rating
                         "(rule (:better \"odd\" ?a ?b) :- (:expert ?a \"a\") (:expert ?b \"b\"))
                          (rule (:better \"odd\" ?a ?b) :- (:expert ?a \"b\") (:expert ?b \"c\"))
                          (rule (:better \"odd\" ?a ?b) :- (:expert ?a \"c\") (:expert ?b \"a\"))")
      (space:space-write s "owner" :space/control/strategy (strategy "odd"))
      (ok (equal '("a" "b" "c") (order-after s 1)))
      (ok (null (bb:blackboard-errors (space:space-board s)))))))

(deftest-parametrize a-control-section-takes-only-what-it-means
    ((key value reason)
     (:space/control/rating "(rule (:better \"x\" ?a ?b) :- (:expert ?a ?b)" "")
     (:space/control/rating 17 "text")
     (:space/control/rating "(rule (:better \"x\" ?a ?b) :- (:nothing ?a ?b))" "nothing")
     (:space/control/rating "(rule (:better \"x\" ?a) :- (:pending ?a))" "better")
     (:space/control/rating "(rule (:beats ?a ?b \"x\") :- (:expert ?a ?b))" "beats")
     (:space/control/rating "(rule (:focus ?a) :- (:pending ?a))" "focus")
     (:space/control/rating "(rule (:better x ?a ?b) :- (:expert ?a ?b))" "symbol")
     (:space/control/rating
      "(rule (:better \"x\" ?a ?b) :- (:pending ?a) (:pending ?b) (not (:beaten ?a)))" "")
     (:space/control/strategy '("focus") "strategy")
     (:space/control/strategy '((:rank "first" :by "focus")) "rank")
     (:space/control/strategy '((:rank 1)) "by")
     (:space/control/focus '(("c")) "focus")
     (:space/control/handoff "worker" "handoff")
     (:space/control/handoff '(:why "because") "to"))
  (with-space-root (root)
    (with-open-space (s (abc-space root "strategy" "focus" "handoff" "rating"))
      (let ((condition (handler-case (progn (space:space-write s "owner" key value) nil)
                         (space:section-schema-error (c) c))))
        (ok condition)
        (ok (and condition
                 (stringp (space:section-schema-error-reason condition))
                 (search reason (space:section-schema-error-reason condition))
                 (search (space:section-schema-error-reason condition)
                         (princ-to-string condition)))
            "the report says what is wrong")
        (ok (not (bb:section-bound-p (space:space-board s) key)))))))

(deftest the-control-board-passes-the-gate
  (with-space-root (root)
    (with-open-space (s (abc-space root "focus"))
      (ok (refusal (lambda ()
                     (space:space-write s "claude-win" :space/control/focus '("a"))))
          "no operator rule lets an agent steer")
      (ok (space:space-write s "owner" :space/control/focus '("a")))
      (ok (equal "owner" (space:section-author s :space/control/focus)))
      (ok (eq :entered (space:entry-origin s :space/control/focus)))
      (dolist (key '(:space/control/strategy :space/control/choice :space/manifest))
        (ok (refusal (lambda () (space:space-write s "owner" key '("a"))))
            "the rest of space/ is the instance's")))))

(deftest a-proposed-focus-does-not-steer
  (with-space-root (root)
    (ensure-fixture-names)
    (ensure-control-functions)
    (space:register-section-checker
     "s5d-not-c" (lambda (focus)
                   (if (member "c" focus :test #'equal) (values nil "c waits") t)))
    (let* ((name (unique "steered"))
           (head (1+ (position #\Newline *deriver-policy*)))
           (dir (make-space-dir
                 root name
                 (concatenate 'string (fixture-manifest name) (section-entry "in")
                              (section-entry "space/control/focus" "checkers = [\"not-c\"]")
                              (lines "[[checker]]" "name = \"not-c\""
                                     "function = \"s5d-not-c\"")
                              (abc-entry "a" "in") (abc-entry "b" "in") (abc-entry "c" "in"))
                 "rules/space.policy"
                 (concatenate
                  'string (subseq *deriver-policy* 0 head)
                  (lines "  (permit :id agents-steer :action write :resource \"space/control/focus\" :when (role agent))")
                  (subseq *deriver-policy* head)))))
      (with-open-space (s (space:load-space dir))
        (ok (handler-case (progn (space:space-write s "claude-win" :space/control/focus '("c"))
                            nil)
              (space:section-check-failed () t)))
        (ok (= 1 (length (space:space-proposals s))) "it stays a proposal")
        (ok (equal '("a" "b" "c") (order-after s 1)) "and decides nothing")
        (ok (handler-case (progn (space:space-write s "claude-win" :space/control/focus '(17))
                            nil)
              (space:section-schema-error () t))
            "what is no focus is not even proposed")
        (space:space-write s "claude-win" :space/control/focus '("b"))
        (ok (equal '("b" "a" "c") (order-after s 2)) "an accepted one does")))))

(deftest the-control-board-survives-a-reopen
  (with-space-root (root)
    (let ((s (abc-space root "strategy" "focus"))
          (why nil))
      (with-open-space (s s)
        (space:space-write s "owner" :space/control/strategy (strategy "focus"))
        (space:space-write s "owner" :space/control/focus '("b"))
        (order-after s 1)
        (setf why (space:why-ran s "b"))
        (ok why))
      (with-open-space (s s)
        (settle s)
        (ok (equal why (space:why-ran s (getf why :event))) "the record of then")
        (ok (equal '("b" "a" "c") (order-after s 2)) "and the focus still counts")))))

;;; Handoff

(deftest a-handoff-goes-first
  (with-space-root (root)
    (with-open-space (s (abc-space root "handoff" "focus"))
      (space:space-write s "owner" :space/control/focus '("b"))
      (space:space-write s "owner" :space/control/handoff '(:to "c" :why "c knows"))
      (ok (equal '("c" "b" "a") (order-after s 1)))
      (ok (equal '("handoff" ) (getf (space:why-ran s "c") :by))))))

(defun handoff-space (root domain-name)
  "The fixture space plus the agent expert worker, which runs on a handoff only."
  (ensure-fixture-names)
  (let ((name (unique "handoff")))
    (space:load-space
     (make-space-dir root name
                     (concatenate 'string (fixture-manifest name) (control-entries "handoff")
                                  (expert-entry "worker" "agent"
                                                (format nil "bundle = \"~a\"" domain-name)
                                                "roles = [\"agent\"]"
                                                "on-handoff = true"))
                     "rules/space.policy" *operator-policy*))))

(deftest an-agent-runs-only-when-the-board-hands-over-to-it
  (with-space-root (root)
    (let* ((record (list nil))
           (domain-name (unique "domain")))
      (with-registered-domain ((make-recording-domain domain-name record))
        (let ((s (handoff-space root domain-name)))
          (flet ((runs ()
                   (space:run-space s :timeout 30)
                   (length (car record))))
            (with-open-space (s s)
              (space:space-write s "owner" :prompt "hi")
              (ok (= 0 (runs)) "no handoff")
              (space:space-write s "owner" :space/control/handoff '(:to "somebody"))
              (ok (= 0 (runs)) "a handoff to another")
              (ok (null (space:why-ran s)))
              (space:space-write s "owner" :space/control/handoff
                                 '(:to "worker" :why "the plan is approved"))
              (ok (= 1 (runs)) "the handoff came last")
              (ok (equal "done" (space:space-read s "owner" :result)))
              (let ((why (space:why-ran s "worker")))
                (ok (equal '("handoff") (getf why :by)))
                (ok (equal '("space/control/handoff")
                           (mapcar (lambda (from) (getf from :entry)) (getf why :from))))
                (ok (equal '(("handoff" "worker"))
                           (remove "handoff" (getf (first (getf why :because)) :facts)
                                   :key #'first :test-not #'equal))))
              (space:space-write s "owner" :prompt "again")
              (ok (= 2 (runs)) "the handoff stands")
              (space:with-space-member (s "owner")
                (bb:remove-section (space:space-board s) :space/control/handoff))
              (space:space-write s "owner" :prompt "and again")
              (ok (= 2 (runs)) "and is taken back"))
            (with-open-space (s s)
              (ok (= 2 (runs)) "opening runs nothing again"))))))))

;;; The manifest

(deftest-parametrize a-control-entry-is-checked-at-load
    ((text entries)
     :ids ("unknown" "choice" "merge" "relation" "schema" "watched" "no-handoff-section"
           "derived-on-handoff" "other-fields")
     ("space/control/mood" (list (section-entry "space/control/mood")))
     ("space/control/choice" (list (section-entry "space/control/choice")))
     ("merge" (list (section-entry "space/control/focus" "merge = \"union\"")))
     ("relation" (list (section-entry "space/control/focus" "relation = \"f\"")))
     ("schema" (list (section-entry "space/control/focus" "schema = \"string\"")))
     ("space/control/choice" (list (abc-entry "a" "space/control/choice")))
     ("space/control/handoff" (list (expert-entry "w" "s1-probe" "on-handoff = true")))
     ("is not for experts of kind" (list (control-entries "handoff") (abc-entry "a" "prompt")
                                         (lines "on-handoff = true")))
     ("have the relation" (list (control-entries "focus")
                                (section-entry "x" "relation = \"focus\""
                                               "fields = [\"p\", \"q\"]"))))
  (ensure-control-functions)
  (let ((report (apply #'load-refusal entries)))
    (ok report)
    (ok (and report (search text report)))))

(deftest a-control-section-is-declared-like-any-other
  (with-space-root (root)
    (with-open-space (s (abc-space root "focus" "handoff"))
      (ok (equal '(:focus ()) (let ((section (space:find-section s :space/control/focus)))
                                (list (space:section-relation section)
                                      (space:section-fields section)))))
      (space:space-write s "owner" :space/control/handoff '(:to "a"))
      (ok (equal '(((?expert . "a")))
                 (space:space-query s "owner" '(:handoff ?expert))))
      (ok (find "space/control/focus"
                (getf (space:space-read s "owner" :space/manifest) :sections)
                :test #'equal)))))
