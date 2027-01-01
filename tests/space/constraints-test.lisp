(in-package #:demiurge/space/tests)

;;; Slice S12 (docs/SPACE-S12.md): experts of kind constraints, and checkers that
;;; name a constraint program.

(defparameter *schedule-rules*
  "(rule one-slot (choice 1 1 (each (:at ?t ?s) (:slot ?s))) :- (:task ?t ?w))
(rule one-at-a-time :- (:at ?a ?s) (:at ?b ?s) (:task ?a ?w) (:task ?b ?w) (< ?a ?b))
(rule in-order :- (:before ?a ?b) (:at ?a ?s) (:at ?b ?r) (>= ?s ?r))
(rule busy (:busy ?w ?s) :- (:at ?t ?s) (:task ?t ?w))")

(defun program-expert (kind name watch sections &rest key-lines)
  "An [[expert]] of KIND, constraints or optimize."
  (lines "[[expert]]"
         (format nil "name = ~s" name)
         (format nil "kind = ~s" kind)
         "roles = [\"deriver\"]"
         (format nil "watch = [~{~s~^, ~}]" watch)
         (format nil "sections = [~{~s~^, ~}]" sections)
         (format nil "~{~a~^~%~}" key-lines)))

(defun solver-space (root files &rest entries)
  "The fixture space plus ENTRIES under *CHECKER-POLICY*, with FILES, a plist of names
and texts, loaded. Second value: its directory."
  (ensure-fixture-names)
  (ensure-functions)
  (ensure-checkers)
  (let* ((name (unique "s12"))
         (dir (apply #'make-space-dir root name
                     (apply #'concatenate 'string (fixture-manifest name) entries)
                     "rules/space.policy" *checker-policy*
                     files)))
    (values (space:load-space dir) dir)))

(defun solver-refusal (files &rest entries)
  (with-space-root (root)
    (handler-case (progn (apply #'solver-space root files entries) nil)
      (space:space-manifest-error (c) (princ-to-string c)))))

(defun schedule-inputs ()
  (concatenate 'string
               (section-entry "tasks" "relation = \"task\"" "fields = [\"name\", \"who\"]")
               (section-entry "slots" "relation = \"slot\"")
               (section-entry "order" "relation = \"before\"" "fields = [\"first\", \"then\"]")))

(defun schedule-entry (&optional (key "schedule") &rest more-lines)
  (apply #'section-entry key "relation = \"at\"" "fields = [\"task\", \"slot\"]" more-lines))

(defparameter *schedule-watch* '("tasks" "slots" "order"))

(defun schedule-space (root &rest key-lines)
  (solver-space root (list "rules/schedule.dl" *schedule-rules*)
                (schedule-inputs)
                (schedule-entry)
                (section-entry "busy" "relation = \"busy\"" "fields = [\"who\", \"slot\"]")
                (apply #'program-expert "constraints" "planner" *schedule-watch* '("schedule" "busy")
                       "rules = \"rules/schedule.dl\"" key-lines)))

(defparameter *tasks* '((:name "lint" :who "ann") (:name "test" :who "ann") (:name "ship" :who "bob")))

(defun fill-schedule (space &key (slots '(1 2 3)) (tasks *tasks*))
  (space:space-write space "owner" :tasks tasks)
  (space:space-write space "owner" :slots slots)
  (space:space-write space "owner" :order '((:first "test" :then "ship"))))

(defun slot-of (schedule task)
  (getf (find task schedule :key (lambda (entry) (getf entry :task)) :test #'equal) :slot))

(defun schedule-good-p (schedule)
  (and (equal '("lint" "ship" "test") (mapcar (lambda (entry) (getf entry :task)) schedule))
       (/= (slot-of schedule "lint") (slot-of schedule "test"))
       (< (slot-of schedule "test") (slot-of schedule "ship"))))

(defun reason-names (space key)
  "The constraints named by the reason in the section KEY, or :GONE."
  (let ((value (board-value space key)))
    (if (listp value)
        (mapcar (lambda (entry) (getf entry :constraint)) value)
        value)))

;;; The expert

(deftest a-constraints-expert-keeps-a-solution
  (with-space-root (root)
    (with-open-space (s (schedule-space root))
      (fill-schedule s)
      (settle s)
      (let ((schedule (board-value s :schedule))
            (why (space:entry-justification s :schedule)))
        (ok (schedule-good-p schedule) (princ-to-string schedule))
        (ok (= 3 (length (board-value s :busy))) "and what follows from it")
        (ok (eq :gone (board-value s :expert.planner/reason)))
        (ok (equal "planner" (space:section-derived-by s :schedule)))
        (ok (equal "planner" (space:section-derived-by s :expert.planner/reason)))
        (ok (eq :derived (getf why :origin)))
        (ok (equal "rules/schedule.dl" (getf why :program)))
        (ok (equal '("one-at-a-time" "in-order") (getf (getf why :answer) :constraints)))
        (ok (equal '("order" "slots" "tasks")
                   (sort (mapcar (lambda (from) (getf from :entry)) (getf why :from)) #'string<)))
        (ok (every (lambda (from) (getf from :current)) (getf why :from)))
        (let ((slot (slot-of schedule "lint")))
          (ok (equal (list :fact (list "at" "lint" slot)
                           :rules '("one-slot")
                           :facts (list '("task" "lint" "ann") (list "slot" slot)))
                     (find (list "at" "lint" slot) (getf why :because)
                           :key (lambda (one) (getf one :fact)) :test #'equal)))
          (ok (equal '("busy" "one-slot")
                     (getf (find-if (lambda (one) (equal "busy" (first (getf one :fact))))
                                    (getf why :because))
                           :rules))))
        (ok (eql (getf why :event) (getf (space:entry-justification s :busy) :event))
            "a solution is one update")))))

(deftest with-no-solution-there-is-the-reason
  (with-space-root (root)
    (with-open-space (s (schedule-space root))
      (fill-schedule s)
      (settle s)
      (space:space-write s "owner" :slots '(1))
      (settle s)
      (ok (eq :gone (board-value s :schedule)) "the old solution is withdrawn")
      (ok (eq :gone (board-value s :busy)))
      (let ((reason (board-value s :expert.planner/reason))
            (why (space:entry-justification s :expert.planner/reason)))
        (ok (every (lambda (entry) (equal "conflict" (getf entry :reason))) reason))
        (ok (= 3 (length reason)))
        (ok (equal '(:reason "conflict" :constraint "one-slot" :because (("task" "test" "ann")))
                   (find '(("task" "test" "ann")) reason
                         :key (lambda (entry) (getf entry :because)) :test #'equal)))
        (ok (intersection '("one-at-a-time" "in-order") (reason-names s :expert.planner/reason)
                          :test #'equal))
        (ok (equal "rules/schedule.dl" (getf why :program)))
        (ok (getf why :from)))
      (space:space-write s "owner" :slots '(1 2))
      (settle s)
      (ok (schedule-good-p (board-value s :schedule)))
      (ok (eq :gone (board-value s :expert.planner/reason)) "and the reason goes"))))

(deftest a-solution-goes-with-its-facts
  (with-space-root (root)
    (with-open-space (s (schedule-space root))
      (fill-schedule s)
      (settle s)
      (ok (schedule-good-p (board-value s :schedule)))
      (space:with-space-member (s "owner")
        (bb:remove-section (space:space-board s) :tasks))
      (ok (equal '("busy" "schedule") (sort (space:stale-entries s) #'string<))
          "until its expert ran")
      (settle s)
      (ok (eq :gone (board-value s :schedule)) "nothing to schedule")
      (ok (eq :gone (board-value s :expert.planner/reason)) "which is no conflict"))))

(deftest a-solution-survives-a-reopen
  (with-space-root (root)
    (multiple-value-bind (s dir) (schedule-space root)
      (space:open-space s)
      (fill-schedule s)
      (settle s)
      (let ((schedule (board-value s :schedule))
            (why (space:entry-justification s :schedule)))
        (space:close-space s)
        (with-open-space (again (space:load-space dir))
          (ok (equal schedule (board-value again :schedule)))
          (let ((steps (journal-length again)))
            (settle again)
            (ok (= steps (journal-length again)) "nothing is written again")
            (ok (equal why (space:entry-justification again :schedule))))
          ;; closed before the expert ran
          (space:space-write again "owner" :slots '(1)))
        (with-open-space (again (space:load-space dir))
          (settle again)
          (ok (eq :gone (board-value again :schedule)))
          (ok (= 3 (length (board-value again :expert.planner/reason)))))
        (with-open-space (again (space:load-space dir))
          (ok (eq :gone (board-value again :schedule)))
          (ok (= 3 (length (board-value again :expert.planner/reason))) "the reason too"))))))

(deftest the-same-facts-give-the-same-solution
  (with-space-root (root)
    (let ((values (loop for (tasks slots) in (list (list *tasks* '(1 2 3))
                                                   (list (reverse *tasks*) '(3 1 2)))
                        collect (with-open-space (s (schedule-space root))
                                  ;; the second one has a history
                                  (fill-schedule s :slots '(7 8))
                                  (settle s)
                                  (fill-schedule s :tasks tasks :slots slots)
                                  (settle s)
                                  (board-value s :schedule)))))
      (ok (schedule-good-p (first values)))
      (ok (equal (first values) (second values))))))

(deftest a-constraints-expert-writes-through-the-gate
  (with-space-root (root)
    (with-open-space (s (solver-space root (list "rules/schedule.dl" *schedule-rules*)
                                      (schedule-inputs) (schedule-entry)
                                      (lines "[[expert]]" "name = \"planner\""
                                             "kind = \"constraints\""
                                             "rules = \"rules/schedule.dl\""
                                             "watch = [\"tasks\", \"slots\", \"order\"]"
                                             "sections = [\"schedule\"]")))
      (fill-schedule s)
      (settle s)
      (ok (eq :gone (board-value s :schedule)) "no role, no solution")
      (ok (bb:blackboard-errors (space:space-board s)))
      (ok (signals (space:space-write s "owner" :schedule '()) 'space:space-forbidden)
          "only its expert writes it"))))

(deftest a-budget-ends-in-a-reason
  (with-space-root (root)
    (with-open-space (s (solver-space
                         root (list "rules/seats.dl"
                                    "(rule one-seat (choice 1 1 (each (:sits ?p ?s) (:seat ?s))) :- (:person ?p))
(rule alone :- (:sits ?a ?s) (:sits ?b ?s) (< ?a ?b))")
                         (section-entry "people" "relation = \"person\"")
                         (section-entry "seats" "relation = \"seat\"")
                         (section-entry "seating" "relation = \"sits\"" "fields = [\"person\", \"seat\"]")
                         (section-entry "trouble" "relation = \"trouble\""
                                        "fields = [\"reason\", \"constraint\"]")
                         (program-expert "constraints" "usher" '("people" "seats") '("seating")
                                       "rules = \"rules/seats.dl\"" "budget = 1"
                                       "reason = \"trouble\"")))
      (space:space-write s "owner" :people '(1 2 3 4 5 6))
      (space:space-write s "owner" :seats '(1 2 3 4 5))
      (settle s)
      (ok (eq :gone (board-value s :seating)))
      (ok (equal '((:reason "out-of-budget" :budget 1)) (board-value s :trouble)))
      (ok (equal '(((demiurge/space/tests::?why . "out-of-budget")))
                 (space:space-query s "owner" '(:trouble ?why :none)))
          "the reason is facts, for other experts"))))

(deftest the-control-board-orders-a-constraints-expert
  (with-space-root (root)
    (with-open-space (s (solver-space root (list "rules/schedule.dl" *schedule-rules*)
                                      (schedule-inputs) (schedule-entry)
                                      (section-entry "count")
                                      (section-entry "space/control/strategy")
                                      (section-entry "space/control/focus")
                                      (function-entry "counter" "s5a-count" '("collab/tasks") "count")
                                      (program-expert "constraints" "planner" *schedule-watch*
                                                    '("schedule") "rules = \"rules/schedule.dl\"")))
      (space:space-write s "owner" :space/control/focus '("schedule"))
      (space:space-write s "owner" :collab/tasks '("a"))
      (fill-schedule s)
      (settle s)
      (ok (schedule-good-p (board-value s :schedule)))
      (let ((choice (space:why-ran s "planner")))
        (ok (equal "planner" (getf choice :expert)))
        (ok (member "focus" (getf choice :by) :test #'equal))))))

(deftest-parametrize a-constraint-program-is-checked-at-load
    ((part rules)
     :ids ("no choice" "no name" "weak" "unknown relation" "unknown in an element" "arguments"
           "chooses its input" "a plain symbol" "after the choice" "does not read" "not chosen")
     ("no choice" "(rule (:at ?t 1) :- (:task ?t ?w))
(rule r :- (:at ?t ?s) (:at ?t ?r) (< ?s ?r))")
     ("needs a name" "(rule c (choice 1 1 (each (:at ?t ?s) (:slot ?s))) :- (:task ?t ?w))
(rule :- (:at ?t 1))")
     ("weak" "(rule c (choice 1 1 (each (:at ?t ?s) (:slot ?s))) :- (:task ?t ?w))
(rule w (weak 1 ?t) :- (:at ?t 1))")
     ("nosuch" "(rule c (choice 1 1 (each (:at ?t ?s) (:slot ?s))) :- (:nosuch ?t))")
     ("nosuch" "(rule c (choice 1 1 (each (:at ?t ?s) (:nosuch ?s))) :- (:task ?t ?w))")
     ("argument" "(rule c (choice 1 1 (each (:at ?t ?s) (:slot ?s))) :- (:task ?t))")
     ("is given" "(rule c (choice 1 1 (:slot 1)))")
     ("symbol" "(rule c (choice 1 1 (each (:at ?t ?s) (:slot ?s))) :- (:task ?t ann))")
     ("derives from a choice"
      "(rule c (choice 1 1 (each (:at ?t ?s) (:slot ?s))) :- (:task ?t ?w))
(rule (:busy ?s) :- (:at ?t ?s))
(rule r :- (:busy 1))")
     ("does not load" "(rule c (choice 1 1")
     ("\"at\"" "(rule c (choice 1 1 (each (:on ?t ?s) (:slot ?s))) :- (:task ?t ?w))"))
  (let ((report (solver-refusal (list "rules/test.dl" rules)
                                (schedule-inputs) (schedule-entry)
                                (program-expert "constraints" "planner" *schedule-watch* '("schedule")
                                              "rules = \"rules/test.dl\""))))
    (ok (and report (search part report)) (princ-to-string report))))

(deftest a-constraints-entry-is-checked-at-load
  (let ((files (list "rules/schedule.dl" *schedule-rules*)))
    (flet ((refused (part &rest entries)
             (let ((report (apply #'solver-refusal files (schedule-inputs) (schedule-entry) entries)))
               (ok (and report (search part report)) (princ-to-string report))))
           (expert (&rest key-lines)
             (apply #'program-expert "constraints" "planner" *schedule-watch* '("schedule")
                    key-lines)))
      (refused "rules" (expert))
      (refused "nofile" (expert "rules = \"rules/nofile.dl\""))
      (refused "budget" (expert "rules = \"rules/schedule.dl\"" "budget = -1"))
      (refused "reason" (expert "rules = \"rules/schedule.dl\"" "reason = \"nowhere\""))
      (refused "accept" (expert "rules = \"rules/schedule.dl\"" "accept = \"rules/schedule.dl\""))
      (refused "on-handoff" (section-entry "space/control/handoff")
               (expert "rules = \"rules/schedule.dl\"" "on-handoff = true"))
      (refused "reason" (lines "[[expert]]" "name = \"a\"" "kind = \"agent\"" "reason = \"plan\""))
      (refused "cycle" (program-expert "constraints" "planner" '("tasks" "slots" "order")
                                     '("schedule") "rules = \"rules/schedule.dl\"")
               (function-entry "f" "s5a-count" '("schedule") "slots")))))

;;; The checker

(defun program-checker (name key file &rest watch)
  "A [[checker]] whose KEY, constraints or problem, is FILE."
  (lines "[[checker]]"
         (format nil "name = ~s" name)
         (format nil "~a = ~s" key file)
         (format nil "watch = [~{~s~^, ~}]" watch)))

(defun proposed-schedule-space (root)
  (solver-space root (list "rules/schedule.dl" *schedule-rules*)
                (schedule-inputs)
                (schedule-entry "s5f/schedule" "checkers = [\"fits\"]")
                (program-checker "fits" "constraints" "rules/schedule.dl" "tasks" "slots" "order")))

(defun propose (space key value)
  "The SECTION-CHECK-FAILED when claude-win writes VALUE, or NIL."
  (check-failure (lambda () (space:space-write space "claude-win" key value))))

(defun at (task slot)
  (list :task task :slot slot))

(deftest a-proposal-is-checked-by-a-constraint-program
  (with-space-root (root)
    (with-open-space (s (proposed-schedule-space root))
      (fill-schedule s)
      (let ((good (list (at "lint" 1) (at "test" 2) (at "ship" 3))))
        (ok (null (propose s :s5f/schedule good)))
        (ok (equal good (board-value s :s5f/schedule)) "as the agent wrote it")
        (let ((check (first (checks s :s5f/schedule))))
          (ok (equal "fits" (getf check :checker)))
          (ok (eq :accepted (getf check :verdict)))
          (ok (= 3 (length (getf check :from)))))
        (let ((refused (propose s :s5f/schedule (list (at "lint" 1) (at "test" 3) (at "ship" 2)))))
          (ok refused)
          (ok (equal "fits" (space:section-check-failed-checker refused)))
          (ok (equal '((:reason "violated" :constraint "in-order"
                        :because (("before" "test" "ship") ("at" "test" 3) ("at" "ship" 2))))
                     (space:section-check-failed-counterexample refused))))
        (ok (equal good (board-value s :s5f/schedule)) "the board keeps the accepted one")))))

(deftest-parametrize what-a-constraint-program-refuses
    ((proposal counterexample)
     :ids ("one twice" "none" "not a slot")
     ('((:task "lint" :slot 1) (:task "lint" :slot 3) (:task "test" :slot 2) (:task "ship" :slot 3))
      '((:reason "violated" :constraint "one-slot" :because (("task" "lint" "ann")))))
     ('((:task "lint" :slot 1) (:task "test" :slot 2))
      '((:reason "violated" :constraint "one-slot" :because (("task" "ship" "bob")))))
     ('((:task "lint" :slot 1) (:task "test" :slot 2) (:task "ship" :slot 9))
      '((:reason "not-allowed" :because (("at" "ship" 9))))))
  (with-space-root (root)
    (with-open-space (s (proposed-schedule-space root))
      (fill-schedule s)
      (let ((refused (propose s :s5f/schedule proposal)))
        (ok refused)
        (ok (equal counterexample (space:section-check-failed-counterexample refused)))))))

(deftest a-constraint-program-may-have-no-choice
  (with-space-root (root)
    (with-open-space (s (solver-space
                         root (list "rules/clash.dl"
                                    "(rule one-lane :- (:holds ?l ?v) (:holds ?m ?v) (< ?l ?m))
(rule not-taken :- (:holds ?l ?v) (:taken ?v))")
                         (section-entry "taken" "relation = \"taken\"")
                         (section-entry "s5f/holds" "relation = \"holds\""
                                        "fields = [\"lane\", \"version\"]" "checkers = [\"free\"]")
                         (program-checker "free" "constraints" "rules/clash.dl" "taken")))
      (ok (propose s :s5f/holds '((:lane "mac" :version "1.0")))
          "what it reads is not on the board")
      (space:space-write s "owner" :taken '("0.9"))
      (ok (null (propose s :s5f/holds '((:lane "mac" :version "1.0") (:lane "win" :version "1.1")))))
      (ok (equal '("not-taken")
                 (mapcar (lambda (entry) (getf entry :constraint))
                         (space:section-check-failed-counterexample
                          (propose s :s5f/holds '((:lane "mac" :version "0.9")))))))
      (ok (space:section-check-failed-cause (propose s :s5f/holds '((:lane (1 2)))))
          "what is no fact cannot be checked"))))

(deftest a-program-checker-is-checked-at-load
  (let ((files (list "rules/schedule.dl" *schedule-rules*)))
    (flet ((refused (part &rest entries)
             (let ((report (apply #'solver-refusal files (schedule-inputs) entries)))
               (ok (and report (search part report)) (princ-to-string report)))))
      (refused "function" (lines "[[checker]]" "name = \"c\""))
      (refused "only one" (lines "[[checker]]" "name = \"c\"" "function = \"s5f-polite\""
                                 "constraints = \"rules/schedule.dl\""))
      (refused "nofile" (program-checker "c" "constraints" "rules/nofile.dl" "tasks"))
      (refused "accept" (lines "[[checker]]" "name = \"c\"" "constraints = \"rules/schedule.dl\""
                               "accept = \"rules/schedule.dl\""))
      (refused "relation" (section-entry "s5f/x" "checkers = [\"c\"]")
               (program-checker "c" "constraints" "rules/schedule.dl" "tasks" "slots" "order"))
      (refused "nothing has the relation"
               (schedule-entry "s5f/x" "checkers = [\"c\"]")
               (program-checker "c" "constraints" "rules/schedule.dl" "tasks" "slots")))))
