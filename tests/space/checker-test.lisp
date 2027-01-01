(in-package #:demiurge/space/tests)

;;; Slice S5f (docs/SPACE-S5F.md): a model's write to a checked section is a
;;; proposal until its checkers pass.

(defvar *during-check* nil
  "Called with no arguments by the checker s5f-short while it runs, or NIL.")

(defun ensure-checkers ()
  ;; at most LIMIT characters; the counterexample says how many there are
  (space:register-section-checker
   "s5f-short" (lambda (value limit)
                 (when *during-check* (funcall *during-check*))
                 (if (<= (length value) limit)
                     t
                     (values nil (list :length (length value) :limit limit)))))
  (space:register-section-checker
   "s5f-polite" (lambda (value)
                  (let ((at (search "damn" value)))
                    (values (null at) at))))
  (space:register-section-checker
   "s5f-broken" (lambda (value)
                  (error "no compiler for ~a" value)))
  (space:register-section-checker
   "s5f-few" (lambda (value)
               (values (<= (length value) 2) value)))
  (space:register-section-checker "s5f-odd" (constantly nil)))

(defun checker-entry (name function &rest watch)
  (lines "[[checker]]"
         (format nil "name = ~s" name)
         (format nil "function = ~s" function)
         (format nil "watch = [~{~s~^, ~}]" watch)))

(defun checked-entry (key checkers &rest more-lines)
  (apply #'section-entry key (format nil "checkers = [~{~s~^, ~}]" checkers) more-lines))

(defparameter *checker-policy*
  (let ((head (1+ (position #\Newline *deriver-policy*))))
    (concatenate 'string
                 (subseq *deriver-policy* 0 head)
                 (lines "  (permit :id agents-propose :action write :resource \"s5f/*\" :when (role agent))"
                        "  (permit :id agents-fork :action \"fork\" :when (role agent))"
                        "  (permit :id agents-merge :action \"merge\" :when (role agent))")
                 (subseq *deriver-policy* head)))
  "The operator rules of the fixture space, and agents may write s5f/* and have
workspaces.")

(defun space-with-checkers (root &rest entries)
  "The fixture space plus ENTRIES, loaded, under *CHECKER-POLICY*. Second value:
its directory."
  (ensure-fixture-names)
  (ensure-functions)
  (ensure-checkers)
  (let* ((name (unique "checked"))
         (dir (make-space-dir root name
                              (apply #'concatenate 'string
                                     (fixture-manifest name) entries)
                              "rules/space.policy" *checker-policy*)))
    (values (space:load-space dir) dir)))

(defun checked-space (root)
  "s5f/note must be polite and no longer than s5f/limit says."
  (space-with-checkers root
                       (section-entry "s5f/limit")
                       (checked-entry "s5f/note" '("polite" "short") "schema = \"string\"")
                       (checker-entry "polite" "s5f-polite")
                       (checker-entry "short" "s5f-short" "s5f/limit")))

(defun check-failure (thunk)
  "The SECTION-CHECK-FAILED that THUNK signals, or NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (space:section-check-failed (c) c)))

(defun checks (space key)
  (getf (space:entry-justification space key) :checks))

(defun proposal (space key)
  (find key (space:space-proposals space)
        :key (lambda (p) (getf p :entry)) :test #'string=))

(defun on-another-thread (function)
  "Call FUNCTION on a thread of its own. True when it came back in 5 seconds."
  (let ((done (bt2:make-semaphore)))
    (bt2:make-thread (lambda ()
                       (funcall function)
                       (bt2:signal-semaphore done)))
    (and (bt2:wait-on-semaphore done :timeout 5) t)))

;;; The manifest

(deftest checkers-are-read-from-the-manifest
  (with-space-root (root)
    (let* ((s (checked-space root))
           (short (find "short" (space:space-checkers s)
                        :key #'space:checker-name :test #'string=)))
      (ok (equal '("polite" "short")
                 (mapcar #'space:checker-name (space:space-checkers s))))
      (ok (equal "s5f-short" (space:checker-function short)))
      (ok (equal '(:s5f/limit) (space:checker-watch short)))
      (ok (equal '("polite" "short")
                 (space:section-checkers (space:find-section s :s5f/note))))
      (ok (null (space:section-checkers (space:find-section s :plan))))
      (testing "and shown on the board"
        (with-open-space (s s)
          (ok (equal '((:section "s5f/note" :by ("polite" "short")))
                     (getf (space:space-read s "owner" :space/manifest) :checkers)))
          (ok (null (getf (space:space-read s "guest" :space/manifest) :checkers))
              "not to who may not read the section"))))))

(defun checker-refusal (&rest entries)
  "The report of the SPACE-MANIFEST-ERROR loading the fixture plus ENTRIES
signals, or NIL."
  (with-space-root (root)
    (handler-case (progn (apply #'space-with-checkers root entries) nil)
      (space:space-manifest-error (c) (princ-to-string c)))))

(deftest a-checker-is-checked-at-load
  (flet ((refused (expected &rest entries)
           (let ((report (apply #'checker-refusal entries)))
             (and report (search expected report)))))
    (ok (refused "s5f-nowhere" (checker-entry "c" "s5f-nowhere"))
        "a function nobody registered")
    (ok (refused "nobody" (checked-entry "s5f/note" '("nobody")))
        "a checker with no entry")
    (ok (refused "the checker name" (checker-entry "c" "s5f-polite")
                 (checker-entry "c" "s5f-polite"))
        "two of one name")
    (ok (refused "is derived" (checked-entry "count" '("c"))
                 (checker-entry "c" "s5f-polite")
                 (function-entry "counter" "s5a-count" '("collab/tasks") "count"))
        "on a derived section")
    (ok (refused "cannot watch" (checked-entry "s5f/note" '("c"))
                 (checker-entry "c" "s5f-short" "s5f/note"))
        "watching the section it checks")))

(deftest what-rules-derive-has-no-checkers
  (ensure-checkers)
  (ok (search "is derived and cannot have checkers"
              (rules-refusal "(rule (:b ?x) :- (:a ?x))"
                             (section-entry "as" "relation = \"a\"")
                             (checked-entry "bs" '("c") "relation = \"b\"")
                             (checker-entry "c" "s5f-polite")
                             (rules-entry "e" '("as") '("bs"))))))

;;; Accepted and refused

(deftest an-accepted-proposal-says-what-checked-it
  (with-space-root (root)
    (multiple-value-bind (s dir) (checked-space root)
      (space:open-space s)
      (space:space-write s "owner" :s5f/limit 10)
      (space:space-write s "owner" :prompt "why?")
      (ok (equal "short" (space:space-write s "claude-win" :s5f/note "short"
                                            :support '(:prompt))))
      (call-reopening
       s dir
       (lambda (s)
         (ok (equal "short" (space:space-read s "owner" :s5f/note)))
         (let ((why (space:entry-justification s :s5f/note))
               (limit (event-of s :s5f/limit)))
           (ok (equal `((:checker "polite" :verdict :accepted :from ())
                        (:checker "short" :verdict :accepted
                         :from ((:entry "s5f/limit" :event ,limit :current t))))
                      (getf why :checks)))
           (ok (eq :asserted (getf why :origin)))
           (ok (equal "claude-win" (getf why :author)))
           (ok (null (getf why :assumption)) "checked, so no assumption")
           (ok (equal '(("prompt" t)) (reasons s :s5f/note :support))))
         (ok (null (space:space-proposals s)))
         (ok (equal '("s5f/note") (space:entry-dependents s :s5f/limit)))))
      (with-open-space (again (space:load-space dir))
        (testing "a verdict given for an input that changed since shows it"
          (space:space-write again "owner" :s5f/limit 3)
          (ok (equal '("s5f/note") (space:stale-entries again :author "claude-win"))
              "and the author has to look at it again")
          (let ((from (getf (second (checks again :s5f/note)) :from)))
            (ok from)
            (ok (null (getf (first from) :current)))))))))

(deftest a-refused-proposal-goes-back-with-the-counterexample
  (with-space-root (root)
    (multiple-value-bind (s dir) (checked-space root)
      (space:open-space s)
      (space:space-write s "owner" :s5f/limit 10)
      (space:space-write s "claude-win" :s5f/note "short")
      (let ((c (check-failure (lambda ()
                                (space:space-write s "claude-win" :s5f/note
                                                   "far too long")))))
        (ok c)
        (when c
          (ok (eq :s5f/note (space:section-check-failed-key c)))
          (ok (equal "far too long" (space:section-check-failed-value c)))
          (ok (equal "claude-win" (space:section-check-failed-member c)))
          (ok (equal "short" (space:section-check-failed-checker c)))
          (ok (equal '(:length 12 :limit 10) (space:section-check-failed-counterexample c)))
          (ok (null (space:section-check-failed-cause c)))
          (ok (search "12" (princ-to-string c)) "the report has the counterexample")))
      (call-reopening
       s dir
       (lambda (s)
         (ok (equal "short" (space:space-read s "owner" :s5f/note)) "the board kept its entry")
         (let ((p (proposal s "s5f/note")))
           (ok (equal "far too long" (getf p :value)))
           (ok (equal "claude-win" (getf p :author)))
           (ok (eq :refused (getf p :state)))
           (ok (equal '(("polite" :accepted nil) ("short" :refused (:length 12 :limit 10)))
                      (loop for check in (getf p :checks)
                            collect (list (getf check :checker) (getf check :verdict)
                                          (getf check :counterexample))))))))
      (with-open-space (again (space:load-space dir))
        (testing "the next proposal takes its place"
          (space:space-write again "claude-win" :s5f/note "brief")
          (ok (equal "brief" (space:space-read again "owner" :s5f/note)))
          (ok (null (space:space-proposals again))))))))

(deftest the-author-revises-or-abandons
  (with-space-root (root)
    (with-open-space (s (checked-space root))
      (space:space-write s "owner" :s5f/limit 10)
      (testing "revise proposes another value, which is checked too"
        (let ((answers (list "damn short" "short"))
              (refused-by '()))
          (ok (equal "short"
                     (handler-bind ((space:section-check-failed
                                      (lambda (c)
                                        (push (space:section-check-failed-checker c) refused-by)
                                        (invoke-restart 'space:revise (pop answers)))))
                       (space:space-write s "claude-win" :s5f/note "far too long"))))
          (ok (equal '("polite" "short") refused-by))
          (ok (equal "short" (space:space-read s "owner" :s5f/note)))
          (ok (null (space:space-proposals s)))))
      (testing "abandon takes the proposal off the board"
        (ok (null (handler-bind ((space:section-check-failed
                                   (lambda (c) (declare (ignore c))
                                     (invoke-restart 'space:abandon))))
                    (space:space-write s "claude-win" :s5f/note "far too long"))))
        (ok (equal "short" (space:space-read s "owner" :s5f/note)))
        (ok (null (space:space-proposals s)))))))

(deftest a-checker-that-cannot-answer-refuses
  (with-space-root (root)
    (with-open-space (s (space-with-checkers
                         root
                         (checked-entry "s5f/note" '("short"))
                         (checked-entry "s5f/code" '("broken"))
                         (checker-entry "short" "s5f-short" "s5f/limit")
                         (checker-entry "broken" "s5f-broken")))
      (testing "an input that is not on the board"
        (let ((c (check-failure (lambda () (space:space-write s "claude-win" :s5f/note "a")))))
          (ok (and c (search "s5f/limit" (princ-to-string c)))))
        (ok (null (space:space-read s "owner" :s5f/note))))
      (testing "an error in the checker"
        (let ((c (check-failure (lambda () (space:space-write s "claude-win" :s5f/code "x")))))
          (ok (and c (search "no compiler for x" (princ-to-string c))))
          (ok (and c (typep (space:section-check-failed-cause c) 'error))))
        (ok (null (space:space-read s "owner" :s5f/code)))))))

(deftest a-counterexample-the-journal-cannot-keep-is-kept-as-text
  (with-space-root (root)
    (multiple-value-bind (s dir)
        (space-with-checkers root
                             (checked-entry "s5f/note" '("odd"))
                             (checker-entry "odd" "s5f-odd"))
      (space:open-space s)
      (space:register-section-checker "s5f-odd" (lambda (value)
                                                  (declare (ignore value))
                                                  (values nil (lambda () 1))))
      (let ((c (check-failure (lambda () (space:space-write s "claude-win" :s5f/note "a")))))
        (ok (and c (functionp (space:section-check-failed-counterexample c)))))
      (call-reopening
       s dir
       (lambda (s)
         (let ((p (proposal s "s5f/note")))
           (ok (eq :refused (getf p :state)))
           (ok (stringp (getf (first (getf p :checks)) :counterexample)))))))))

;;; Whose writes

(deftest a-person-is-not-checked
  (with-space-root (root)
    (with-open-space (s (checked-space root))
      (space:space-write s "owner" :s5f/limit 3)
      (ok (equal "far too long" (space:space-write s "owner" :s5f/note "far too long")))
      (ok (null (checks s :s5f/note))))))

(deftest a-raw-write-cannot-go-round-the-checkers
  (with-space-root (root)
    (with-open-space (s (checked-space root))
      (let ((board (space:space-board s)))
        (space:space-write s "owner" :s5f/limit 10)
        (space:with-space-member (s "claude-win")
          (ok (signals (bb:write-section board :s5f/note "ok") 'space:section-check-required))
          (testing "nor through a workspace, where it may write what it likes"
            (let ((ws (bb:fork-workspace board "mine")))
              (bb:write-section (bb:workspace-blackboard ws) :s5f/note "far too long")
              (ok (signals (bb:merge-workspace ws) 'space:section-check-required))))
          (ok (not (bb:section-bound-p board :s5f/note)))
          (testing "write-checked-section checks"
            (ok (check-failure (lambda ()
                                 (space:write-checked-section board :s5f/note "far too long"))))
            (ok (equal "ok" (space:write-checked-section board :s5f/note "ok")))
            (ok (equal "ok" (bb:read-section board :s5f/note)))
            (ok (= 2 (length (checks s :s5f/note)))))
          (testing "and writes any other section as write-section does"
            (space:write-checked-section board :collab/tasks '("x"))
            (ok (equal '("x") (bb:read-section board :collab/tasks)))))))))

(deftest an-agent-expert-proposes-its-result
  (with-space-root (root)
    (ensure-fixture-names)
    (ensure-checkers)
    (let ((domain-name (unique "domain"))
          (name (unique "agent-space")))
      (with-registered-domain ((make-recording-domain domain-name (list nil)))
        (with-open-space (s (space:load-space
                             (make-space-dir
                              root name
                              (concatenate
                               'string (header name) (members)
                               (section-entry "prompt")
                               (section-entry "s5f/limit")
                               (checked-entry "result" '("short"))
                               (checker-entry "short" "s5f-short" "s5f/limit")
                               (expert-entry "worker" "agent"
                                             (format nil "bundle = \"~a@1\"" domain-name)
                                             "roles = [\"agent\"]")
                               (policy-key))
                              "rules/space.policy" *checker-policy*)))
          (space:space-write s "owner" :s5f/limit 3)
          (space:space-write s "owner" :prompt "go")
          (space:run-space s :timeout 30)
          (testing "refused: done has four letters"
            (ok (null (space:space-read s "owner" :result)))
            (ok (equal "done" (getf (proposal s "result") :value)))
            (ok (bb:blackboard-errors (space:space-board s))))
          (space:space-write s "owner" :s5f/limit 4)
          (space:space-write s "owner" :prompt "again")
          (space:run-space s :timeout 30)
          (testing "accepted"
            (ok (equal "done" (space:space-read s "owner" :result)))
            (ok (equal "worker" (space:section-author s :result)))
            (ok (= 1 (length (checks s :result))))))))))

;;; While the checkers run

(deftest checkers-run-outside-the-locks
  (with-space-root (root)
    (with-open-space (s (checked-space root))
      (space:space-write s "owner" :s5f/limit 10)
      (let* ((came-back nil)
             (seen nil)
             (*during-check*
               (lambda ()
                 (setf seen (proposal s "s5f/note")
                       came-back (on-another-thread
                                  (lambda ()
                                    (space:space-write s "owner" :prompt "meanwhile")))))))
        (space:space-write s "claude-win" :s5f/note "short")
        (ok came-back "another member wrote while the checker ran")
        (ok (eq :pending (getf seen :state)))
        (ok (equal "short" (getf seen :value)))
        (ok (null (getf seen :checks)))))))

(deftest an-input-that-changes-during-the-check-is-checked-again
  (with-space-root (root)
    (with-open-space (s (checked-space root))
      (space:space-write s "owner" :s5f/limit 10)
      (let* ((runs 0)
             (*during-check*
               (lambda ()
                 (when (= 1 (incf runs))
                   (space:space-write s "owner" :s5f/limit 3)))))
        (let ((c (check-failure (lambda ()
                                  (space:space-write s "claude-win" :s5f/note "short")))))
          (ok (and c (equal '(:length 5 :limit 3)
                            (space:section-check-failed-counterexample c)))))
        (ok (= 2 runs))
        (ok (null (space:space-read s "owner" :s5f/note))))
      (testing "inputs that never settle"
        (space:space-write s "owner" :s5f/limit 100)
        (let* ((limit 100)
               (*during-check* (lambda ()
                                 (space:space-write s "owner" :s5f/limit (incf limit)))))
          (ok (signals (space:space-write s "claude-win" :s5f/note "short")
                       'space:section-check-stale)))
        (ok (null (space:space-read s "owner" :s5f/note)))))))

(deftest the-merged-value-is-what-is-checked
  (with-space-root (root)
    (with-open-space (s (space-with-checkers
                         root
                         (checked-entry "s5f/list" '("few") "schema = \"s1-string-list\""
                                        "merge = \"union\"")
                         (checker-entry "few" "s5f-few")))
      (let ((meanwhile (lambda () (space:space-write s "owner" :s5f/list '("b")))))
        (space:register-section-checker
         "s5f-few" (lambda (value)
                     (when meanwhile (funcall (shiftf meanwhile nil)))
                     (values (<= (length value) 2) value))))
      (ok (equal '("b" "a") (space:space-write s "claude-win" :s5f/list '("a")))
          "what was added during the check is there")
      (let ((c (check-failure (lambda ()
                                (space:space-write s "claude-win" :s5f/list '("c"))))))
        (ok (and c (equal '("b" "a" "c") (space:section-check-failed-counterexample c)))))
      (ok (equal '("b" "a") (space:space-read s "owner" :s5f/list))))))

(deftest a-policy-accepted-during-the-check-holds
  (with-space-root (root)
    (with-open-space (s (checked-space root))
      (space:space-write s "owner" :s5f/limit 10)
      (let ((*during-check*
              (lambda ()
                (space:accept-policy
                 s (policy:parse-policy
                    '(defpolicy "freeze" ()
                      (forbid :id "frozen" :action "write" :resource "s5f/note")))))))
        (ok (refusal (lambda () (space:space-write s "claude-win" :s5f/note "short")))))
      (ok (null (space:space-read s "owner" :s5f/note))))))

(deftest proposing-the-same-value-again-checks-it-again
  (with-space-root (root)
    (multiple-value-bind (s dir) (checked-space root)
      (space:open-space s)
      (space:space-write s "owner" :s5f/limit 10)
      (space:space-write s "claude-win" :s5f/note "short")
      (space:space-write s "owner" :s5f/limit 9)
      (space:space-write s "claude-win" :s5f/note "short")
      (call-reopening
       s dir
       (lambda (s)
         (ok (getf (first (getf (second (checks s :s5f/note)) :from)) :current)
             "checked against the limit of today"))))))

;;; An inexact answer: accepted by criteria over intervals, not by a tolerance

(defun split-problem (need)
  (optimize-protocol:make-problem
   :variables '((fast :lower 0 :upper 3) (slow :lower 0))
   :constraints `((:constraint need (>= (+ fast slow) ,need)))
   :objective '(:minimize (+ (* 5 fast) (* 2 slow)))))

(defun good-enough (values need)
  "VALUES is (FAST SLOW), the floats of an approximate solver."
  (let ((judgement (optimize-protocol/acceptance:judge
                    (optimize-protocol:make-solution
                     (split-problem need) :optimal
                     :values (list (cons 'fast (rational (first values)))
                                   (cons 'slow (rational (second values))))
                     :exact-p nil :accuracy 1/1000))))
    (values (optimize-protocol/acceptance:judgement-accepted-p judgement)
            (optimize-protocol/acceptance:judgement-explanation judgement))))

(deftest an-inexact-answer-is-accepted-by-a-logical-checker
  (space:register-section-checker "s5f-good-enough" 'good-enough)
  (with-space-root (root)
    (with-open-space (s (space-with-checkers
                         root
                         (section-entry "s5f/need")
                         (checked-entry "s5f/split" '("good-enough"))
                         (checker-entry "good-enough" "s5f-good-enough" "s5f/need")))
      (space:space-write s "owner" :s5f/need 4)
      (ok (space:space-write s "claude-win" :s5f/split '(0.9999d0 2.9999d0))
          "a little under, within the accuracy stated")
      (let ((c (check-failure (lambda ()
                                (space:space-write s "claude-win" :s5f/split '(1d0 2.5d0))))))
        (ok (and c (search "not accepted" (space:section-check-failed-counterexample c))))))))
