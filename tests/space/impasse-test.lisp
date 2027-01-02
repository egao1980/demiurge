(in-package #:demiurge/space/tests)

;;; Slice S5e (docs/SPACE-S5E.md): what the experts cannot settle is an impasse,
;;; worked in a workspace of its own.

(defparameter *impasse-policy*
  (let ((head (1+ (position #\Newline *deriver-policy*))))
    (concatenate 'string
                 (subseq *deriver-policy* 0 head)
                 (lines "  (permit :id agents-work :action \"work\" :resource \"space/impasse/*\" :when (role agent))"
                        "  (permit :id agents-answer :action write :resource \"s5e/*\" :when (role agent))"
                        "  (permit :id agents-propose :action write :resource \"s5f/*\" :when (role agent))")
                 (subseq *deriver-policy* head)))
  "The operator rules of the fixture space; agents may work on impasses and write s5e/*
and s5f/*.")

(defun impasse-space (root &rest entries)
  "The fixture space with the sections in, space/impasse and ENTRIES."
  (ensure-fixture-names)
  (ensure-control-functions)
  (ensure-checkers)
  (space:register-expert-function "s5e-nothing" (lambda (input) (error "no ~a" input)))
  (ran)
  (let ((name (unique "impasse")))
    (space:load-space
     (make-space-dir root name
                     (apply #'concatenate 'string (fixture-manifest name)
                            (section-entry "in") (section-entry "space/impasse") entries)
                     "rules/space.policy" *impasse-policy*))))

(defun impasse (space id)
  (find id (space:space-impasses space) :key (lambda (impasse) (getf impasse :id))))

(defun states (space)
  "The kind and the state of each impasse of SPACE."
  (loop for impasse in (space:space-impasses space)
        collect (list (getf impasse :kind) (getf impasse :state))))

(defun try (space member id key value)
  "Write VALUE to KEY in the workspace of the impasse ID."
  (space:with-space-member (space member)
    (bb:write-section (space:impasse-board space id) key value)))

(defun signalled (type thunk)
  "The condition of TYPE that THUNK signals, or NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (condition (condition)
      (if (typep condition type) condition (error condition)))))

(defun tie-space (root)
  "a and b each watch the section in, and the focus tells them apart."
  (impasse-space root (control-entries "focus") (abc-entry "a" "in") (abc-entry "b" "in")))

(defun goal-space (root &rest entries)
  (apply #'impasse-space root (control-entries "goal") (section-entry "s5e/cause") entries))

(defun refusal-space (root)
  "s5f/note may be no longer than s5f/limit says."
  (impasse-space root (control-entries "goal")
                 (section-entry "s5f/limit")
                 (checked-entry "s5f/note" '("short") "schema = \"string\"")
                 (checker-entry "short" "s5f-short" "s5f/limit")))

;;; A tie

(deftest a-tie-is-one-impasse
  (with-space-root (root)
    (with-open-space (s (tie-space root))
      (ok (equal '("a" "b") (order-after s 1)) "the agenda order decides")
      (ok (equal '((:tie :open)) (states s)))
      (let ((impasse (impasse s 1))
            (why (space:entry-justification s "space/impasse/1")))
        (ok (equal '("a on in" "b on in") (getf impasse :about)))
        (ok (search "\"a on in\"" (getf impasse :text)))
        (ok (equal '("tie" "free") (getf (first (getf why :because)) :rules))
            "the rules say why")
        (ok (bb:get-workspace (space:space-board s) (getf impasse :workspace))
            "it has a workspace"))
      (ok (equal '("space/impasse/1") (space:space-read s "owner" :space/impasse)))
      (order-after s 2)
      (order-after s 3)
      (ok (equal '((:tie :open)) (states s)) "the same tie is the same impasse"))))

(deftest a-tie-is-resolved-in-its-workspace
  (with-space-root (root)
    (with-open-space (s (tie-space root))
      (order-after s 1)
      (try s "owner" 1 :space/control/focus '("b"))
      (ok (equal '("a" "b") (order-after s 2)) "an attempt does not steer")
      (ok (equal '("space/control/focus") (space:resolve-impasse s "owner" 1)))
      (ok (equal '((:tie :answered)) (states s)))
      (ok (null (space:space-read s "owner" :space/impasse)) "none is open")
      (ok (equal '("b" "a") (order-after s 3)) "the result does")
      (ok (equal '((:tie :resolved)) (states s)))
      (ok (equal "owner" (getf (impasse s 1) :by)))
      (ok (equal '("space/control/focus") (getf (impasse s 1) :result)))
      (let ((why (space:entry-justification s :space/control/focus)))
        (ok (equal "owner" (getf why :author)))
        (ok (equal "space/impasse/1" (getf why :impasse))))
      (ok (null (bb:list-workspaces (space:space-board s))) "and the workspace is gone")
      (ok (null (space:stale-entries s))))))

(deftest a-tie-goes-away-when-the-control-board-changes
  (with-space-root (root)
    (with-open-space (s (tie-space root))
      (order-after s 1)
      (space:space-write s "owner" :space/control/focus '("b"))
      (order-after s 2)
      (ok (equal '((:tie :dissolved)) (states s)))
      (space:space-write s "owner" :space/control/focus '("nobody"))
      (order-after s 3)
      (ok (equal '((:tie :dissolved) (:tie :open)) (states s)) "another board, another tie"))))

;;; A goal

(deftest a-goal-nothing-gives-is-an-impasse
  (with-space-root (root)
    (with-open-space (s (goal-space root))
      (space:run-space s)
      (ok (null (states s)) "no goal")
      (space:space-write s "owner" :space/control/goal '("s5e/cause"))
      (space:run-space s)
      (let ((impasse (impasse s 1))
            (why (space:entry-justification s "space/impasse/1")))
        (ok (eq :goal (getf impasse :kind)))
        (ok (equal '("s5e/cause") (getf impasse :about)))
        (ok (search "No expert keeps it" (getf impasse :text)))
        (ok (equal '("space/control/goal")
                   (mapcar (lambda (from) (getf from :entry)) (getf why :from))))
        (ok (equal '(("goal" "s5e/cause")) (getf (first (getf why :because)) :facts))))
      (space:space-write s "owner" :in 1)
      (space:run-space s)
      (ok (= 1 (length (states s))) "still one")
      (space:space-write s "owner" :s5e/cause "found")
      (space:run-space s)
      (ok (equal '((:goal :dissolved)) (states s)) "reached without the workspace"))))

(deftest an-impasse-says-what-was-tried
  (with-space-root (root)
    (with-open-space (s (goal-space root (section-entry "x") (section-entry "y")
                                    (function-entry "waits" "s5d-a" '("in") "x")
                                    (function-entry "fails" "s5e-nothing" '("prompt") "y")))
      (space:space-write s "owner" :prompt "input")
      (space:space-write s "owner" :space/control/goal '("x" "y"))
      (space:run-space s)
      (flet ((about (name)
               (find (list name) (space:space-impasses s)
                     :key (lambda (impasse) (getf impasse :about)) :test #'equal)))
        (ok (equal '((:expert "waits" :missing ("in"))) (getf (about "x") :tried)))
        (ok (equal '((:expert "fails" :missing ())) (getf (about "y") :tried))))
      (space:space-write s "owner" :in 1)
      (space:run-space s)
      (ok (equal '((:goal :dissolved) (:goal :open)) (states s))))))

(deftest the-result-passes-the-gate-and-the-merge-rule
  (with-space-root (root)
    (with-open-space (s (goal-space root (section-entry "s5e/log" "merge = \"union\"")))
      (space:space-write s "owner" :s5e/log '("one"))
      (space:space-write s "owner" :space/control/goal '("s5e/cause"))
      (space:run-space s)
      (ok (signalled 'space:space-forbidden (lambda () (try s "guest" 1 :s5e/cause "x")))
          "a write in the workspace is asked")
      (try s "claude-win" 1 :s5e/cause "slow tests")
      (try s "claude-win" 1 :s5e/log '("two"))
      (ok (null (space:space-read s "owner" :s5e/cause)) "nothing is on the board yet")
      (ok (signalled 'space:space-forbidden (lambda () (space:resolve-impasse s "guest" 1))))
      (space:space-write s "owner" :s5e/log '("three"))
      (ok (equal '("s5e/cause" "s5e/log") (space:resolve-impasse s "claude-win" 1)))
      (ok (equal '("one" "three" "two") (space:space-read s "owner" :s5e/log)))
      (ok (equal "claude-win" (space:section-author s :s5e/cause)))
      (ok (eq :asserted (space:entry-origin s :s5e/cause)))
      (ok (eql (getf (space:entry-justification s :s5e/cause) :event)
               (getf (space:entry-justification s :s5e/log) :event))
          "one update")
      (space:run-space s)
      (ok (equal '((:goal :resolved)) (states s))))))

(deftest a-result-with-a-forbidden-section-is-refused-as-a-whole
  (with-space-root (root)
    (with-open-space (s (goal-space root))
      (space:space-write s "owner" :space/control/goal '("s5e/cause"))
      (space:run-space s)
      (try s "claude-win" 1 :s5e/cause "x")
      (try s "owner" 1 :in "only the owner")
      (ok (signalled 'space:space-forbidden
                     (lambda () (space:resolve-impasse s "claude-win" 1))))
      (ok (null (space:space-read s "owner" :s5e/cause)))
      (ok (equal '((:goal :open)) (states s)))
      (ok (equal '("in" "s5e/cause") (space:resolve-impasse s "owner" 1))))))

(deftest only-the-instance-writes-impasses
  (with-space-root (root)
    (with-open-space (s (goal-space root))
      (dolist (key '(:space/impasse :space/impasse/1))
        (ok (signalled 'space:space-forbidden
                       (lambda () (space:space-write s "owner" key '("x"))))))
      (ok (signalled 'space:impasse-not-open (lambda () (space:impasse-board s 1)))
          "and there is none"))))

;;; A failed attempt

(deftest a-failed-attempt-is-not-tried-again
  (with-space-root (root)
    (with-open-space (s (goal-space root))
      (space:space-write s "owner" :space/control/goal '("s5e/cause"))
      (space:run-space s)
      (ok (signalled 'space:impasse-error (lambda () (space:resolve-impasse s "claude-win" 1)))
          "nothing was written")
      (try s "claude-win" 1 :s5e/cause "the disk")
      (ok (signalled 'space:space-forbidden
                     (lambda () (space:fail-impasse s "guest" 1 "no"))))
      (space:fail-impasse s "claude-win" 1 "The disk is idle.")
      (let ((impasse (impasse s 1)))
        (ok (eq :open (getf impasse :state)) "it stays open")
        (ok (equal "impasse/1/2" (getf impasse :workspace)))
        (ok (equal '(:changes ((:write "s5e/cause" "the disk")) :by "claude-win"
                     :reason "The disk is idle.")
                   (subseq (first (getf impasse :failed)) 0 6))))
      (ok (null (bb:read-section (space:impasse-board s 1) :s5e/cause)) "a fresh workspace")
      (try s "claude-win" 1 :s5e/cause "the disk")
      (let ((again (signalled 'space:impasse-attempt-repeated
                              (lambda () (space:resolve-impasse s "claude-win" 1)))))
        (ok again)
        (ok (search "The disk is idle." (princ-to-string again))))
      (space:run-space s)
      (ok (= 1 (length (states s))) "and the instance opens no other")
      (try s "claude-win" 1 :s5e/cause "the network")
      (ok (space:resolve-impasse s "claude-win" 1) "another one is"))))

(deftest an-answer-that-settles-nothing-opens-the-impasse-again
  (with-space-root (root)
    (with-open-space (s (goal-space root (section-entry "s5e/other")))
      (space:space-write s "owner" :space/control/goal '("s5e/cause"))
      (space:run-space s)
      (try s "claude-win" 1 :s5e/other "beside the point")
      (space:resolve-impasse s "claude-win" 1)
      (ok (signalled 'space:impasse-not-open
                     (lambda () (space:resolve-impasse s "claude-win" 1))))
      (space:run-space s)
      (space:run-space s)
      (ok (equal '((:goal :open)) (states s)))
      (ok (= 1 (length (getf (impasse s 1) :failed))))
      (ok (equal '("space/impasse/1") (space:space-read s "owner" :space/impasse))))))

;;; A refused proposal, and checkers on a result

(defun refused-note (space text)
  (signalled 'space:section-check-failed
             (lambda () (space:space-write space "claude-win" :s5f/note text))))

(deftest a-refusal-nobody-revises-is-an-impasse
  (with-space-root (root)
    (with-open-space (s (refusal-space root))
      (space:space-write s "owner" :s5f/limit 5)
      (space:space-write s "owner" :space/control/goal '("s5f/note"))
      (handler-bind ((space:section-check-failed
                       (lambda (c) (declare (ignore c)) (invoke-restart 'space:abandon))))
        (space:space-write s "claude-win" :s5f/note "too long"))
      (refused-note s "too long")
      (space:run-space s)
      (ok (equal '((:refused :open)) (states s)) "the goal is not a second one")
      (let ((impasse (impasse s 1)))
        (ok (equal "claude-win" (getf impasse :member)))
        (ok (equal '("s5f/note") (getf impasse :about)))
        (ok (search ":LIMIT 5" (getf impasse :text)) "with the counterexample")
        (ok (eq :refused (getf (first (getf impasse :tried)) :verdict))))
      (ok (equal '((:entry "s5f/limit" :current t))
                 (loop for from in (getf (space:entry-justification s "space/impasse/1") :from)
                       collect (list :entry (getf from :entry) :current (getf from :current)))))
      (try s "claude-win" 1 :s5f/note "short")
      (space:resolve-impasse s "claude-win" 1)
      (ok (equal '(("short" :accepted))
                 (loop for check in (getf (space:entry-justification s :s5f/note) :checks)
                       collect (list (getf check :checker) (getf check :verdict)))))
      (space:run-space s)
      (ok (equal '((:refused :resolved)) (states s)))
      (ok (null (space:space-proposals s)) "the refused proposal is gone"))))

(deftest a-revised-or-abandoned-proposal-is-no-impasse
  (with-space-root (root)
    (with-open-space (s (refusal-space root))
      (space:space-write s "owner" :s5f/limit 5)
      (refused-note s "too long")
      (space:run-space s)
      (space:space-write s "claude-win" :s5f/note "brief")
      (space:run-space s)
      (ok (equal '((:refused :dissolved)) (states s)))
      (refused-note s "too long")
      (space:run-space s)
      (handler-bind ((space:section-check-failed
                       (lambda (c) (declare (ignore c)) (invoke-restart 'space:abandon))))
        (space:space-write s "claude-win" :s5f/note "also too long"))
      (space:run-space s)
      (ok (equal '((:refused :dissolved) (:refused :dissolved)) (states s))))))

(deftest the-checkers-decide-on-a-result
  (with-space-root (root)
    (with-open-space (s (refusal-space root))
      (space:space-write s "owner" :s5f/limit 5)
      (space:space-write s "owner" :space/control/goal '("s5f/note"))
      (space:run-space s)
      (flet ((answer ()
               (try s "claude-win" 1 :s5f/note "too long")
               (space:resolve-impasse s "claude-win" 1)))
        (ok (signalled 'space:section-check-failed #'answer))
        (ok (null (space:space-read s "owner" :s5f/note)))
        (let ((failed (first (getf (impasse s 1) :failed))))
          (ok (search "short" (getf failed :reason)))
          (ok (equal "s5f/limit" (getf (first (getf failed :from)) :entry))))
        (ok (signalled 'space:impasse-attempt-repeated #'answer) "the checker is not asked again")
        (space:space-write s "owner" :s5f/limit 20)
        (ok (answer) "until what it read changed"))
      (ok (equal "too long" (space:space-read s "owner" :s5f/note))))))

(deftest a-checker-sees-the-whole-result
  (with-space-root (root)
    (with-open-space (s (refusal-space root))
      (space:space-write s "owner" :s5f/limit 5)
      (space:space-write s "owner" :space/control/goal '("s5f/note"))
      (space:run-space s)
      (try s "claude-win" 1 :s5f/note "too long")
      (try s "claude-win" 1 :s5f/limit 20)
      (ok (equal '("s5f/limit" "s5f/note") (space:resolve-impasse s "claude-win" 1)))
      (let ((check (first (getf (space:entry-justification s :s5f/note) :checks))))
        (ok (eq :accepted (getf check :verdict)))
        (ok (getf (first (getf check :from)) :current) "it read the limit that is there now"))
      (ok (null (getf (space:entry-justification s :s5f/limit) :checks)))
      (ok (null (space:stale-entries s))))))

;;; A section that changed on the board meanwhile (#160)

(defun call-with-attempt (root function)
  "Call FUNCTION with a space whose impasse 1 wants s5e/cause; s5e/plan is on the board."
  (with-open-space (s (goal-space root (section-entry "s5e/plan") (section-entry "s5e/token")
                                  (section-entry "s5e/log" "merge = \"union\"")))
    (space:space-write s "owner" :s5e/plan "first")
    (space:space-write s "owner" :space/control/goal '("s5e/cause"))
    (space:run-space s)
    (funcall function s)))

(defmacro with-attempt ((space) &body body)
  `(with-space-root (root)
     (call-with-attempt root (lambda (,space) ,@body))))

(defun resolve-with (space choose)
  "Resolve impasse 1 as claude-win; CHOOSE maps the key of a section to a restart. Returns
what RESOLVE-IMPASSE returned and the keys that were asked about."
  (let ((asked '()))
    (values (handler-bind ((space:result-behind
                             (lambda (condition)
                               (let ((key (space:section-stale-key condition)))
                                 (push key asked)
                                 (invoke-restart (funcall choose key))))))
              (space:resolve-impasse space "claude-win" 1))
            (reverse asked))))

(defun refused-behind (space)
  "The RESULT-BEHIND of resolving impasse 1 with nobody to handle it, or NIL."
  (signalled 'space:result-behind (lambda () (space:resolve-impasse space "claude-win" 1))))

(deftest a-result-does-not-overwrite-what-changed-meanwhile
  (with-attempt (s)
    (try s "claude-win" 1 :s5e/plan "of the attempt")
    (let ((seen (space:section-version s :s5e/plan)))
      (space:space-write s "owner" :s5e/plan "of the owner")
      (let ((refusal (refused-behind s)))
        (ok (typep refusal 'space:section-stale))
        (ok (eq :s5e/plan (space:section-stale-key refusal)))
        (ok (eql seen (space:section-stale-seen refusal)))
        (ok (eql (space:section-version s :s5e/plan) (space:section-stale-version refusal)))
        (ok (equal "owner" (space:result-behind-by refusal)))
        (ok (search "s5e/plan" (princ-to-string refusal)))
        (ok (search "owner" (princ-to-string refusal)))))
    (ok (equal "of the owner" (board-value s :s5e/plan)))
    (ok (equal '((:goal :open)) (states s)))
    (ok (equal "of the attempt" (bb:read-section (space:impasse-board s 1) :s5e/plan))
        "the workspace is as it was")))

(deftest the-value-of-the-attempt-can-be-kept
  (with-attempt (s)
    (try s "claude-win" 1 :s5e/plan "of the attempt")
    (space:space-write s "owner" :s5e/plan "of the owner")
    (ok (equal '("s5e/plan") (resolve-with s (constantly 'space:use-result))))
    (ok (equal "of the attempt" (board-value s :s5e/plan)))
    (ok (equal '((:goal :answered)) (states s)))))

(deftest the-value-of-the-board-can-be-kept
  (with-attempt (s)
    (try s "claude-win" 1 :s5e/plan "of the attempt")
    (try s "claude-win" 1 :s5e/cause "the disk")
    (space:space-write s "owner" :s5e/plan "of the owner")
    (ok (equal '("s5e/cause") (resolve-with s (constantly 'space:use-space))))
    (ok (equal "of the owner" (board-value s :s5e/plan)))
    (ok (equal "owner" (space:section-author s :s5e/plan)))
    (ok (equal "the disk" (board-value s :s5e/cause)))
    (space:run-space s)
    (ok (equal '((:goal :resolved)) (states s)))
    (ok (equal '("s5e/cause") (getf (impasse s 1) :result)))))

(deftest keeping-only-what-the-board-has-merges-nothing
  (with-attempt (s)
    (try s "claude-win" 1 :s5e/plan "of the attempt")
    (space:space-write s "owner" :s5e/plan "of the owner")
    (let ((version (space:section-version s :s5e/plan)))
      (ok (null (resolve-with s (constantly 'space:use-space))))
      (ok (eql version (space:section-version s :s5e/plan))))
    (ok (equal '((:goal :open)) (states s)) "nobody has answered it")
    (ok (equal "of the attempt" (bb:read-section (space:impasse-board s 1) :s5e/plan)))))

(deftest nothing-is-merged-until-each-section-is-decided
  (with-attempt (s)
    (try s "claude-win" 1 :s5e/cause "the disk")
    (try s "claude-win" 1 :s5e/plan "of the attempt")
    (try s "claude-win" 1 :s5e/token "of the attempt")
    (space:space-write s "owner" :s5e/plan "of the owner")
    (ok (refused-behind s))
    (ok (eq :gone (board-value s :s5e/cause)) "no half merge")
    (space:space-write s "owner" :s5e/token "of the owner")
    (let ((during '()))
      (multiple-value-bind (names asked)
          (resolve-with s (lambda (key)
                            (push (board-value s :s5e/cause) during)
                            (if (eq key :s5e/plan) 'space:use-space 'space:use-result)))
        (ok (equal '("s5e/cause" "s5e/token") names))
        (ok (equal '(:s5e/plan :s5e/token) asked) "only the two that moved"))
      (ok (equal '(:gone :gone) during)))
    (ok (equal '("the disk" "of the owner" "of the attempt")
               (mapcar (lambda (key) (board-value s key)) '(:s5e/cause :s5e/plan :s5e/token))))
    (ok (eql (space:section-version s :s5e/cause) (space:section-version s :s5e/token))
        "one update")))

(deftest a-section-that-moves-while-it-is-decided-is-asked-again
  (with-attempt (s)
    (try s "claude-win" 1 :s5e/plan "of the attempt")
    (space:space-write s "owner" :s5e/plan "second")
    (let ((more (list "third")))
      (multiple-value-bind (names asked)
          (resolve-with s (lambda (key)
                            (when more
                              (space:space-write s "owner" key (pop more)))
                            'space:use-result))
        (ok (equal '("s5e/plan") names))
        (ok (equal '(:s5e/plan :s5e/plan) asked))))))

(deftest a-section-taken-off-the-board-meanwhile-moved-too
  (with-attempt (s)
    (try s "claude-win" 1 :s5e/plan "of the attempt")
    (take-off s :s5e/plan)
    (let ((refusal (refused-behind s)))
      (ok (space:result-behind-removed-p refusal))
      (ok (search "removed" (princ-to-string refusal))))
    (ok (eq :gone (board-value s :s5e/plan)))
    (ok (null (resolve-with s (constantly 'space:use-space))))
    (ok (eq :gone (board-value s :s5e/plan)))
    (resolve-with s (constantly 'space:use-result))
    (ok (equal "of the attempt" (board-value s :s5e/plan)))))

(deftest a-removal-in-the-attempt-does-not-take-off-what-changed-meanwhile
  (with-attempt (s)
    (space:space-write s "owner" :s5e/log '("one"))
    (space:with-space-member (s "claude-win")
      (bb:remove-section (space:impasse-board s 1) :s5e/plan)
      (bb:remove-section (space:impasse-board s 1) :s5e/log))
    (space:space-write s "owner" :s5e/plan "of the owner")
    (space:space-write s "owner" :s5e/log '("two"))
    (multiple-value-bind (names asked)
        (resolve-with s (lambda (key) (if (eq key :s5e/log) 'space:use-space 'space:use-result)))
      (ok (equal '("s5e/plan") names))
      (ok (equal '(:s5e/log :s5e/plan) asked) "a removal joins nothing"))
    (ok (eq :gone (board-value s :s5e/plan)))
    (ok (equal '("one" "two") (board-value s :s5e/log)))))

(deftest the-first-write-of-an-attempt-says-what-it-began-with
  (with-attempt (s)
    (try s "claude-win" 1 :s5e/plan "one")
    (space:space-write s "owner" :s5e/plan "of the owner")
    (space:with-space-member (s "claude-win")
      (bb:remove-section (space:impasse-board s 1) :s5e/plan))
    (try s "claude-win" 1 :s5e/plan "two")
    (ok (refused-behind s))))

(deftest a-write-of-the-value-that-was-there-is-compared-too
  (with-attempt (s)
    (try s "claude-win" 1 :s5e/plan "first")
    (try s "claude-win" 1 :s5e/cause "the disk")
    (space:space-write s "owner" :s5e/plan "of the owner")
    (ok (find :s5e/plan (nth-value 1 (resolve-with s (constantly 'space:use-space)))))
    (ok (equal "of the owner" (board-value s :s5e/plan)))))

(deftest what-does-not-overwrite-is-not-asked
  (with-attempt (s)
    (testing "a section the attempt only read"
      (bb:read-section (space:impasse-board s 1) :s5e/token)
      (space:space-write s "owner" :s5e/token "of the owner"))
    (testing "one that has the same value now"
      (try s "claude-win" 1 :s5e/plan "the same")
      (space:space-write s "owner" :s5e/plan "the same"))
    (testing "one whose merge rule joins"
      (try s "claude-win" 1 :s5e/log '("two"))
      (space:space-write s "owner" :s5e/log '("one")))
    (ok (equal '("s5e/log" "s5e/plan") (space:resolve-impasse s "claude-win" 1)))
    (ok (equal "of the owner" (board-value s :s5e/token)))
    (ok (equal '("one" "two") (board-value s :s5e/log)))))

(deftest what-an-attempt-began-with-survives-a-reopen
  (with-space-root (root)
    (let ((s (goal-space root (section-entry "s5e/plan") (section-entry "s5e/token")))
          (seen nil))
      (with-open-space (s s)
        (space:space-write s "owner" :s5e/plan "first")
        (space:space-write s "owner" :s5e/token "first")
        (space:space-write s "owner" :space/control/goal '("s5e/cause"))
        (space:run-space s)
        (setf seen (space:section-version s :s5e/plan))
        (try s "claude-win" 1 :s5e/plan "of the attempt")
        (try s "claude-win" 1 :s5e/token "of the attempt")
        (try s "claude-win" 1 :s5e/cause "the disk")
        (space:space-write s "owner" :s5e/plan "of the owner"))
      (with-open-space (s s)
        (ok (eql seen (space:section-stale-seen (refused-behind s))))
        (multiple-value-bind (names asked) (resolve-with s (constantly 'space:use-space))
          (ok (equal '("s5e/cause" "s5e/token") names))
          (ok (equal '(:s5e/plan) asked) "what did not move is not asked"))
        (ok (equal "of the attempt" (board-value s :s5e/token)))))))

;;; Close and open

(deftest an-impasse-survives-a-reopen
  (with-space-root (root)
    (let ((s (goal-space root)))
      (with-open-space (s s)
        (space:space-write s "owner" :space/control/goal '("s5e/cause"))
        (space:run-space s)
        (try s "claude-win" 1 :s5e/cause "the disk")
        (space:fail-impasse s "claude-win" 1 "The disk is idle.")
        (try s "claude-win" 1 :s5e/cause "the network"))
      (with-open-space (s s)
        (space:run-space s)
        (ok (equal '((:goal :open)) (states s)) "not a second one")
        (ok (equal "The disk is idle." (getf (first (getf (impasse s 1) :failed)) :reason)))
        (ok (equal "the network" (bb:read-section (space:impasse-board s 1) :s5e/cause)))
        (try s "claude-win" 1 :s5e/cause "the disk")
        (ok (signalled 'space:impasse-attempt-repeated
                       (lambda () (space:resolve-impasse s "claude-win" 1))))
        (try s "claude-win" 1 :s5e/cause "the network")
        (space:resolve-impasse s "claude-win" 1)))))

;;; An expert that is asked at an impasse

(deftest an-agent-is-asked-at-an-impasse-and-only-there
  (with-space-root (root)
    (let* ((record (list nil))
           (domain-name (unique "domain")))
      (with-registered-domain ((make-recording-domain domain-name record))
        (let ((s (goal-space root
                             (expert-entry "solver" "agent"
                                           (format nil "bundle = \"~a\"" domain-name)
                                           "roles = [\"agent\"]"
                                           "on-impasse = true"))))
          (ok (space:expert-entry-on-impasse (first (space:space-experts s))))
          (flet ((runs ()
                   (space:run-space s :timeout 30)
                   (length (car record))))
            (with-open-space (s s)
              (space:space-write s "owner" :prompt "hi")
              (ok (= 0 (runs)) "what it watches does not wake it")
              (space:space-write s "owner" :space/control/goal '("result"))
              (ok (= 1 (runs)))
              (ok (equal "done" (space:space-read s "owner" :result)))
              (ok (equal "solver" (space:section-author s :result)))
              (ok (equal "hi" (space:space-read s "owner" :prompt))
                  "the text of the impasse stayed in the workspace")
              (ok (equal '((:goal :resolved)) (states s)))
              (ok (equal '("solver") (getf (impasse s 1) :asked)))
              (space:space-write s "owner" :space/control/goal '("result" "s5e/cause"))
              (ok (= 2 (runs)) "another impasse")
              (ok (= 2 (runs)))
              (ok (equal '((:goal :resolved) (:goal :open)) (states s))
                  "what it cannot settle stays open, and it is asked once"))))))))

(defvar *solve* nil
  "What the expert of kind s5e-solver does: a function of the board it runs on.")

(defmethod space:start-expert (space expert (kind (eql :s5e-solver)))
  (bb:watch (space:space-board space)
            :id 'solver :requires '(:prompt)
            :handler (lambda (board ksar)
                       (declare (ignore ksar))
                       (space:call-with-space-expert
                        space (space:expert-entry-name expert)
                        (lambda () (funcall *solve* board))))))

(defmethod space:stop-expert (space expert (kind (eql :s5e-solver)))
  (bb:unwatch (space:space-board space) 'solver))

(defun solver-entry (&rest roles)
  (expert-entry "solver" "s5e-solver" (format nil "roles = [~{\"~a\"~^, ~}]" roles)
                "on-impasse = true"))

(defmacro solving-with ((board) form &body body)
  "Run BODY while the solver does FORM. It runs on another thread."
  `(unwind-protect
        (progn (setf *solve* (lambda (,board) ,form))
          ,@body)
     (setf *solve* nil)))

(deftest an-expert-that-answers-a-tie-steers-the-rest
  (with-space-root (root)
    (with-open-space (s (impasse-space root (control-entries "focus")
                                       (abc-entry "a" "in") (abc-entry "b" "in")
                                       (abc-entry "c" "in") (solver-entry "deriver" "agent")))
      (let ((prompt nil))
        (solving-with (board) (progn (setf prompt (bb:read-section board :prompt))
                                (bb:write-section board :space/control/focus '("c")))
                      (ok (equal '("a" "c" "b") (order-after s 1))))
        (ok (equal (getf (impasse s 1) :text) prompt) "it is told what the impasse is")
        (ok (equal '((:tie :resolved)) (states s)))))))

(deftest an-expert-that-fails-leaves-the-impasse-open
  (with-space-root (root)
    (with-open-space (s (goal-space root (solver-entry "agent")))
      (space:space-write s "owner" :space/control/goal '("s5e/cause"))
      (solving-with (board) (progn (bb:write-section board :s5e/cause "half")
                              (error "no answer"))
                    (space:run-space s :timeout 30)
                    (space:run-space s :timeout 30))
      (let ((failed (getf (impasse s 1) :failed)))
        (ok (equal '((:goal :open)) (states s)))
        (ok (= 1 (length failed)) "it is asked once")
        (ok (equal "no answer" (getf (first failed) :reason)))
        (ok (equal '((:write "s5e/cause" "half")) (getf (first failed) :changes))))
      (ok (bb:blackboard-errors (space:space-board s)))
      (ok (null (space:space-read s "owner" :s5e/cause))))))

(deftest an-expert-that-decides-nothing-overwrites-nothing
  (with-space-root (root)
    (with-open-space (s (goal-space root (section-entry "s5e/plan") (solver-entry "agent")))
      (space:space-write s "owner" :s5e/plan "first")
      (space:space-write s "owner" :space/control/goal '("s5e/cause"))
      (solving-with (board) (progn (bb:write-section board :s5e/plan "of the expert")
                              (space:space-write s "owner" :s5e/plan "of the owner"))
        (space:run-space s :timeout 30))
      (ok (equal "of the owner" (board-value s :s5e/plan)))
      (let ((failed (getf (impasse s 1) :failed)))
        (ok (equal '((:goal :open)) (states s)))
        (ok (= 1 (length failed)))
        (ok (search "s5e/plan" (getf (first failed) :reason))))
      (try s "claude-win" 1 :s5e/plan "of the expert")
      (ok (equal '("s5e/plan") (space:resolve-impasse s "claude-win" 1))
          "on what the board has now the same changes are another attempt"))))

(deftest an-expert-needs-leave-to-work-on-an-impasse
  (with-space-root (root)
    (with-open-space (s (goal-space root (solver-entry "deriver")))
      (space:space-write s "owner" :space/control/goal '("s5e/cause"))
      (solving-with (board) (bb:write-section board :s5e/cause "x")
                    (space:run-space s :timeout 30))
      (ok (null (getf (impasse s 1) :asked)))
      (ok (null (space:space-read s "owner" :s5e/cause))))))

(deftest a-running-scheduler-finds-impasses-too
  (with-space-root (root)
    (with-open-space (s (goal-space root))
      (bb:start-scheduler (space:space-board s))
      (space:space-write s "owner" :space/control/goal '("s5e/cause"))
      (flet ((within (test)
               (loop repeat 500 thereis (funcall test) do (sleep 0.02))))
        (ok (within (lambda () (equal '((:goal :open)) (states s)))))
        (try s "claude-win" 1 :s5e/cause "found")
        (space:resolve-impasse s "claude-win" 1)
        (ok (within (lambda () (equal '((:goal :resolved)) (states s)))))))))

;;; The manifest

(deftest-parametrize an-impasse-entry-is-checked-at-load
    ((text entries)
     :ids ("merge" "on-impasse-alone" "derived" "handoff-too")
     ("merge" (list (section-entry "space/impasse" "merge = \"union\"")))
     ("space/impasse" (list (expert-entry "w" "s1-probe" "on-impasse = true")))
     ("is not for experts of kind" (list (section-entry "space/impasse") (abc-entry "a" "prompt")
                                         (lines "on-impasse = true")))
     ("has both" (list (section-entry "space/impasse") (control-entries "handoff")
                       (expert-entry "w" "s1-probe" "on-impasse = true"
                                     "on-handoff = true"))))
  (ensure-control-functions)
  (let ((report (apply #'load-refusal entries)))
    (ok report)
    (ok (and report (search text report)))))

(deftest without-the-section-there-are-no-impasses
  (with-space-root (root)
    (with-open-space (s (control-space root (control-entries "focus" "goal")
                                       (abc-entry "a" "in") (abc-entry "b" "in")))
      (space:space-write s "owner" :space/control/goal '("more"))
      (order-after s 1)
      (ok (null (space:space-impasses s)))
      (ok (null (bb:list-workspaces (space:space-board s)))))))
