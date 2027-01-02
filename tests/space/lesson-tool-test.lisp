(in-package #:demiurge/space/tests)

;;; Lessons over the MCP tool space (docs/SPACE-S2.md, section 2, and docs/SPACE-S11.md).

(defmacro with-lesson-server ((space server &rest options) &body body)
  "The space of learning-test.lisp, served; SERVER authenticates its members."
  (let ((root (gensym "ROOT")))
    `(with-space-root (,root)
       (with-open-space (,space (learning-space ,root))
         (let ((,server (serve:make-space-server (list ,space) ,@options)))
           (unwind-protect (progn ,@body)
             (serve:stop-space-server ,server)))))))

(defun correct-over-the-tool (server)
  (call-as "owner" server "op" "correct" "key" "verdicts" "reason" "It ran out of memory."
           "expect" "((:has (:build \"ci-7\" :action \"more-memory\")))"))

(defun propose-over-the-tool (server &optional (text *memory-rule*))
  (call-as "claude-win" server "op" "propose" "expert" "triage" "text" text
           "cases" '("correction/1") "reason" "The owner said so."))

(defun reason-or-text (member server &rest plist)
  "What a client is shown when the call of MEMBER is not done; NIL when it was done."
  (let* ((rpc-protocol:*rpc-principal* member)
         (result (serve:call-space-tool server (json-arguments plist))))
    (and (eq t (gethash "isError" result))
         (get-in result "content" 0 "text"))))

(deftest an-agent-teaches-over-the-tool
  (with-lesson-server (s server)
    (incident s "ci-7" "oom")
    (ok (equal "correction/1" (gethash "case" (correct-over-the-tool server))))
    (testing "the cases say what was given and what is expected"
      (let ((case (get-in (call-as "claude-win" server "op" "cases" "expert" "triage")
                          "cases" 0)))
        (ok (equal "correction/1" (gethash "case" case)))
        (ok (equal "verdicts" (gethash "section" case)))
        (ok (equal "owner" (gethash "by" case)))
        (ok (equal '((:has (:build "ci-7" :action "more-memory")))
                   (read-from-string (gethash "expect" case))))
        (ok (equal "incidents" (get-in case "given" 0 "key")))
        (ok (search "oom" (get-in case "given" 0 "value")))))
    (let ((proposed (propose-over-the-tool server)))
      (ok (eql 1 (gethash "id" proposed)))
      (ok (equal "proposed" (gethash "state" proposed)))
      (ok (equal "rule" (gethash "kind" proposed)))
      (ok (equal "claude-win" (gethash "by" proposed))))
    (ok (search "not tried" (reason-or-text "owner" server "op" "accept" "id" 1)))
    (testing "the trial says how each case came out"
      (let ((tried (call-as "claude-win" server "op" "trial" "id" 1)))
        (ok (equal "passed" (gethash "state" tried)))
        (ok (equalp #("correction/1") (get-in tried "trial" "improves")))
        (ok (eql 0 (get-in tried "trial" "scores" 0 "before")))
        (ok (eql 1 (get-in tried "trial" "scores" 0 "after"))))
      (ok (null (verdicts s)) "and changes nothing"))
    (testing "its author may not accept it: the rule of the instance says so"
      (ok (search "another-accepts-a-lesson"
                  (reason-or-text "claude-win" server "op" "accept" "id" 1)))
      (ok (eq :passed (getf (lesson s 1) :state))))
    (let ((accepted (call-as "owner" server "op" "accept" "id" 1)))
      (ok (equal "accepted" (gethash "state" accepted)))
      (ok (equal "owner" (gethash "decidedBy" accepted))))
    (space:run-space s :timeout 30)
    (ok (equal '(("ci-7" "more-memory")) (verdicts s)))
    (let ((retired (call-as "owner" server "op" "retire" "id" 1 "reason" "Enough memory now.")))
      (ok (equal "retired" (gethash "state" retired)))
      (ok (equal "Enough memory now." (gethash "note" retired))))))

(deftest a-failed-trial-says-why-over-the-tool
  (with-lesson-server (s server)
    (incident s "ci-7" "oom")
    (correct-over-the-tool server)
    (propose-over-the-tool
     server "(rule memory (:verdict ?build \"retry\") :- (:incident ?build \"oom\"))")
    (let ((failed (get-in (call-as "claude-win" server "op" "trial" "id" 1) "trial" "failed" 0)))
      (ok (equal "correction/1" (gethash "case" failed)))
      (ok (equalp #("refuted") (gethash "why" failed)))
      (ok (search "more-memory" (gethash "expect" failed)))
      (ok (search "retry" (gethash "got" failed))))
    (testing "the list is narrowed by state and expert"
      (flet ((ids (&rest arguments)
               (map 'list (lambda (lesson) (gethash "id" lesson))
                    (gethash "lessons" (apply #'call-as "claude-win" server
                                              "op" "lessons" arguments)))))
        (ok (equal '(1) (ids)))
        (ok (equal '(1) (ids "state" "failed" "expert" "triage")))
        (ok (null (ids "state" "passed")))))
    (testing "the same again is refused with what became of it"
      (ok (search "proposed before"
                  (reason-or-text "claude-win" server "op" "propose" "expert" "triage" "text"
                                  "(rule memory (:verdict ?build \"retry\") :- (:incident ?build \"oom\"))"
                                  "cases" '("correction/1")))))
    (ok (equal "rejected" (gethash "state" (call-as "claude-win" server "op" "reject" "id" 1
                                                    "reason" "I was wrong.")))
        "its author takes it back")))

(deftest what-is-wrong-with-a-request-about-a-lesson
  (with-lesson-server (s server)
    (incident s "ci-7" "oom")
    (ok (search "expect" (reason-or-text "owner" server "op" "correct" "key" "verdicts" "reason" "No."))
        "nothing is there, so it must say what should be")
    (ok (search ":has" (reason-or-text "owner" server "op" "correct" "key" "verdicts" "reason" "No."
                                       "expect" "(:wrong 1)")))
    (ok (failed-p "owner" server "op" "correct" "key" "verdicts" "reason" "No." "expect" "((:is"))
    (ok (search "no expert" (reason-or-text "owner" server "op" "propose" "expert" "nobody"
                                            "text" "x" "cases" '("correction/1"))))
    (ok (search "no such lesson" (reason-or-text "owner" server "op" "accept" "id" 9)))
    (ok (failed-p "owner" server "op" "lessons" "state" "nonsense"))
    (ok (failed-p "owner" server "op" "trial"))
    (ok (failed-p "owner" server "op" "reject" "id" 1))
    (ok (null (space:space-lessons s)))
    (ok (null (space:learning-cases s)))))

(deftest lessons-pass-the-gate-of-the-tool
  (with-lesson-server (s server)
    (incident s "ci-7" "oom")
    (ok (failed-p "claude-win" server "op" "correct" "key" "verdicts" "reason" "No."
                  "expect" "((:lacks 1))")
        "whose corrections count is for the policy")
    (correct-over-the-tool server)
    (propose-over-the-tool server)
    (testing "who may not read a lesson or a case is not told of one"
      (ok (equalp #() (gethash "lessons" (call-as "guest" server "op" "lessons"))))
      (ok (equalp #() (gethash "cases" (call-as "guest" server "op" "cases")))))
    (flet ((refusal (id op)
             (let ((text (reason-or-text "guest" server "op" op "id" id "reason" "No.")))
               ;; the number is the one it asked for
               (remove-if #'digit-char-p text))))
      (dolist (op '("trial" "accept" "reject" "retire"))
        (ok (search "may not" (refusal 1 op)))
        (ok (equal (refusal 1 op) (refusal 9 op)) "nor whether there is one")))
    (flet ((refusal (expert)
             (reason-or-text "guest" server "op" "propose" "expert" expert "text" *memory-rule*
                             "cases" '("correction/1"))))
      (ok (search "may not propose" (refusal "triage")))
      (ok (search "may not propose" (refusal "nobody"))))
    (ok (equal '(:proposed) (mapcar (lambda (lesson) (getf lesson :state))
                                    (space:space-lessons s))))))

(deftest an-ask-about-a-lesson-waits-for-a-person
  (with-lesson-server (s server)
    (incident s "ci-7" "oom")
    (correct-over-the-tool server)
    (propose-over-the-tool server)
    (call-as "claude-win" server "op" "trial" "id" 1)
    (let* ((answer (in-thread (lambda ()
                                (multiple-value-list
                                 (call-as "scribe" server "op" "accept" "id" 1)))))
           (approval (served-approval server)))
      (ok (equal "accept" (gethash "action" approval)))
      (ok (search "more-memory" (gethash "arguments" approval)) "the person sees the rule")
      (ok (eq :passed (getf (lesson s 1) :state)))
      (call-as "owner" server "op" "answer" "id" (gethash "id" approval) "answer" "approve")
      (destructuring-bind (content error-p) (funcall answer)
        (ok (not error-p))
        (ok (equal "accepted" (gethash "state" content)))
        (ok (null (gethash "text" content)) "the scribe may not read lessons")))
    (ok (equal "scribe" (getf (lesson s 1) :decided-by)))))

(deftest a-wire-that-knows-nobody-accepts-no-lesson-of-its-own
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (let ((server (serve:make-space-server (list s) :member "owner")))
        (unwind-protect
             (progn
               (incident s "ci-7" "oom")
               (correct-over-the-tool server)
               (propose-over-the-tool server)
               (call-as nil server "op" "trial" "id" 1)
               (ok (equal "owner" (getf (lesson s 1) :by)) "a principal counts for nothing")
               (ok (search "authenticated" (reason-or-text nil server "op" "accept" "id" 1))
                   "whoever proposed it may be an agent")
               (ok (eq :passed (getf (lesson s 1) :state)))
               (testing "the lesson of another it may"
                 (space:reject-lesson s "owner" 1 "Another says it.")
                 (space:propose-rule s "claude-win" "triage"
                                     "(rule more (:verdict ?b \"more-memory\") :- (:incident ?b \"oom\"))"
                                     :cases '("correction/1"))
                 (try-it s 2)
                 (ok (equal "accepted" (gethash "state" (call-as nil server "op" "accept" "id" 2))))))
          (serve:stop-space-server server))))))

(deftest a-prompt-for-the-assistant-over-the-tool
  (with-assistant-space (s)
    (let ((server (serve:make-space-server (list s))))
      (unwind-protect
           (progn
             (correct-it s :expect '((:has "short")))
             (ok (equal "correction/1"
                        (get-in (call-as "claude-win" server "op" "cases" "expert" "assistant")
                                "cases" 0 "case")))
             (let ((proposed
                     ;; not claude: who wrote a lesson is refused by another rule first
                     (call-as "owner" server "op" "propose" "expert" "assistant"
                              "text" "Be short." "cases" '("correction/1"))))
               (ok (equal "prompt" (gethash "kind" proposed))))
             (ok (equal "passed" (gethash "state" (call-as "claude-win" server "op" "trial" "id" 1))))
             (ok (search "a-person-puts-a-prompt-in-force"
                         (reason-or-text "claude-win" server "op" "accept" "id" 1)))
             (call-as "owner" server "op" "accept" "id" 1)
             (ok (equal "Be short." (space:assistant-prompt s)))
             (testing "nobody is the assistant of a person over the wire"
               (ok (reason-or-text "assistant for owner" server "op" "read" "key" "plan"))))
        (serve:stop-space-server server)))))
