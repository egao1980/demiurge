(in-package #:demiurge/space/tests)

;;; Drafts, slice D5 (docs/DRAFTS.md, sections 10 and 18), the rest: lessons in force in a
;;; draft only, a draft turned down as a case, and what a draft cost.

(defun open-with-lessons (space member lessons &rest options)
  "The draft MEMBER opens with LESSONS in force, and its number."
  (let ((id (apply #'space:open-draft space member :title "With a lesson" :lessons lessons
                   options)))
    (values (space:draft-space space id) id)))

(defun lessons-in (space expert)
  "The numbers of the lessons in force for EXPERT in SPACE."
  (loop for lesson in (space:space-read space "owner" (format nil "space/learned/~a" expert))
        collect (getf lesson :id)))

(deftest a-lesson-in-force-in-a-draft-only
  (call-with-worker-space
   (lambda (s)
     (let (id)
       (with-open-space (s s)
         (correct-verdict s "ci-7" "more-memory")
         (propose-memory s)
         (multiple-value-bind (draft number) (open-with-lessons s "claude-win" '(1))
           (setf id number)
           (settle draft)
           (ok (equal '(("ci-7" "more-memory")) (verdicts draft)))
           (let ((shown (space:draft-changes s "owner" id)))
             (ok (equal '((1) ()) (list (getf shown :lessons) (getf shown :changes)))))
           (settle s)
           (ok (null (verdicts s)))
           (ok (null (lessons-in s "triage")))
           (incident draft "ci-8" "oom")))
       (with-open-space (s s)
         (let ((draft (space:draft-space s id)))
           (settle draft)
           (ok (equal '(("ci-8" "more-memory")) (verdicts draft)) "it survives a reopen")
           (ok (equal '("incidents") (accept-it s id)))
           (settle s)
           (ok (null (verdicts s)) "accepting the draft accepts no lesson")
           (ok (null (lessons-in s "triage")))
           (ok (eq :proposed (getf (lesson s 1) :state)))
           (ok (signals (space:accept-lesson s "owner" 1) 'space:lesson-not-trialled))
           (ok (eq :passed (try-it s 1)))
           (ok (refusal (lambda () (space:accept-lesson s "claude-win" 1))))
           (space:accept-lesson s "owner" 1)
           (settle s)
           (ok (equal '(("ci-8" "more-memory")) (verdicts s)))))))))

(deftest who-may-put-a-lesson-in-a-draft
  (with-worker-space (s)
    (correct-verdict s "ci-7" "more-memory")
    (propose-memory s)
    (space:accept-policy s (policy:parse-policy
                            '(defpolicy "later" ()
                              (forbid :id "no-trials" :action "trial" :when (role "agent"))
                              (default (permit :id "rest")))))
    (flet ((refused-p (type member lessons)
             (not-opened type s (lambda () (open-with-lessons s member lessons)))))
      (let ((condition (refused-p 'space:space-forbidden "claude-win" '(1))))
        (ok (equal '("trial" "space/learned/triage")
                   (and condition (list (space:space-forbidden-action condition)
                                        (space:space-forbidden-resource condition))))))
      (ok (refused-p 'space:lesson-error "owner" '(2)) "there is none")
      (ok (refused-p 'space:draft-error "owner" '("1")))
      (space:reject-lesson s "owner" 1 "No.")
      (ok (refused-p 'space:lesson-error "owner" '(1)) "it is decided"))))

(deftest a-skill-in-a-draft
  (with-worker-space (s :backend (advised-backend "Look twice"))
    (ask-in s "Release it.")
    (space:correct-entry s "owner" :result "Too quick." :expect '((:has "careful")))
    (space:propose-skill s "claude-win" "worker" "Look twice." :cases '("correction/1"))
    (ok (refused 'space:draft-error s (lambda () (open-with-lessons s "owner" '(1))))
        "its expert does not run there")
    (let ((draft (open-with-lessons s "owner" '(1) :experts '("worker"))))
      (ok (equal "careful" (ask-in draft "Release it now.")))
      (ok (equal "quick" (ask-in s "Release it now.")))
      (ok (null (space:learned-skills s "worker"))))))

(deftest-parametrize a-refresh-keeps-a-lesson-once
    ((what there)
     (:nothing '(1))
     (:another '(2 1))
     (:the-same '(1))
     (:rejected '())
     (:retired '()))
  (call-with-worker-space
   (lambda (s)
     (let (id)
       (with-open-space (s s)
         (correct-verdict s "ci-7" "more-memory")
         (propose-memory s)
         (let ((draft (multiple-value-bind (draft number) (open-with-lessons s "owner" '(1))
                        (setf id number)
                        draft)))
           (ecase what
             (:nothing (space:space-write s "owner" :plan "another"))
             (:another
              (space:propose-rule s "claude-win" "triage"
                                  "(rule drop (:verdict ?build \"more-memory\") :- (:incident ?build \"oom\"))"
                                  :cases '("correction/1"))
              (try-it s 2)
              (space:accept-lesson s "owner" 2))
             ((:the-same :retired)
              (try-it s 1)
              (space:accept-lesson s "owner" 1)
              (when (eq :retired what)
                (space:retire-lesson s "owner" 1 "No more.")))
             (:rejected (space:reject-lesson s "owner" 1 "No.")))
           (loop repeat 2 do (space:refresh-draft s "owner" id))
           (ok (equal there (lessons-in draft "triage")))
           (ok (equal (if (member what '(:nothing :another)) '(1) '())
                      (getf (space:draft-changes s "owner" id) :lessons)))
           (ok (equal (and there '(("ci-7" "more-memory"))) (verdicts draft)))
           (ok (equal (case what (:another '(2)) (:the-same '(1))) (lessons-in s "triage")))))
       (with-open-space (s s)
         (ok (equal there (lessons-in (space:draft-space s id) "triage")) "and after a reopen"))))))

(deftest no-checker-is-satisfied-by-a-lesson-that-is-not-in-force
  (space:register-section-checker "d5-known" (lambda (value verdicts)
                                               (declare (ignore value))
                                               (if verdicts t (values nil "no verdict"))))
  (with-worker-space (s :entries (list (checked-entry "s5f/note" '("known"))
                                       (checker-entry "known" "d5-known" "verdicts")))
    (correct-verdict s "ci-7" "more-memory")
    (propose-memory s)
    (multiple-value-bind (draft id) (open-with-lessons s "claude-win" '(1))
      (settle draft)
      (space:space-write draft "claude-win" :s5f/note "give it more")
      (ok (refused 'space:draft-error s (lambda () (accept-it s id))))
      (try-it s 1)
      (space:accept-lesson s "owner" 1)
      (settle s)
      (space:refresh-draft s "owner" id)
      (ok (equal '("s5f/note") (accept-it s id)) "once it is in force"))))

;;; A draft that was turned down is a case

(defun draft-cases (space &optional expert)
  (remove-if-not (lambda (case) (getf case :draft))
                 (space:learning-cases space :expert expert)))

(deftest a-draft-turned-down-is-a-case
  (call-with-worker-space
   (lambda (s)
     (with-open-space (s s)
       (multiple-value-bind (draft id) (open-with-worker s)
         (ask-in draft "Release it.")
         (space:space-write draft "owner" :plan "another")
         (space:reject-draft s "owner" id "Too quick.")))
     (with-open-space (s s)
       (let ((cases (draft-cases s "worker")))
         (ok (equal cases (draft-cases s)) "what no expert can be tried on is no case")
         (ok (= 1 (length cases)))
         (let ((case (first cases)))
           (ok (equal '("result" (("prompt" "Release it.")) ((:not "quick")) "Too quick." "owner")
                      (mapcar (lambda (field) (getf case field))
                              '(:section :given :expect :reason :by))))
           (ok (not (search "result" (getf case :case))) "its name tells no section")
           (space:propose-skill s "claude-win" "worker" "Look twice."
                                :cases (list (getf case :case)))
           (ok (eq :passed (try-it s 1)))
           (space:propose-skill s "claude-win" "worker" "Hurry up."
                                :cases (list (getf case :case)))
           (ok (eq :failed (try-it s 2)))
           (let ((failed (first (getf (getf (lesson s 2) :trial) :failed))))
             (ok (equal (getf case :case) (getf failed :case)))
             (ok (null (or (getf failed :expect) (getf failed :got)))
                 "who reads the lesson may not read the section"))))))
   :backend (advised-backend "Look twice")))

(deftest what-is-no-case
  (testing "its question came after the answer"
    (with-worker-space (s)
      (multiple-value-bind (draft id) (open-with-worker s)
        (ask-in draft "one")
        (space:space-write draft "owner" :prompt "two")
        (space:reject-draft s "owner" id "No.")
        (ok (null (draft-cases s))))))
  (testing "an accepted one, and a closed one"
    (with-worker-space (s)
      (multiple-value-bind (draft id) (open-with-worker s)
        (ask-in draft "one")
        (accept-it s id))
      (multiple-value-bind (draft id) (open-with-worker s)
        (ask-in draft "two")
        (space:close-draft s "owner" id))
      (ok (null (draft-cases s))))))

(deftest-parametrize a-case-keeps-no-secret
    ((reopen) (nil) (t))
  (call-with-worker-space
   (lambda (s)
     (let (id)
       (with-open-space (s s)
         (let ((draft (multiple-value-bind (draft number) (open-with-worker s)
                        (setf id number)
                        draft)))
           (space:space-write draft "owner" :prompt '(:password "hunter3" :n 1))
           (space:space-write draft "worker" :result "fine")
           (unless reopen
             (space:reject-draft s "owner" id "No."))))
       (with-open-space (s s)
         (when reopen
           (space:reject-draft s "owner" id "No."))
         (ok (null (draft-cases s)) "what the expert had before it is not known")
         (ok (not (search "hunter3" (princ-to-string (everything s))))))))))

(deftest a-case-is-shown-to-who-may-read-all-of-it
  (with-worker-space (s :backend (worker-backend #'constant-answer))
    (multiple-value-bind (draft id) (open-with-worker s)
      (ask-in draft "Release it.")
      (space:reject-draft s "owner" id "Too quick."))
    (let ((case (first (draft-cases s))))
      (flet ((shown-p (member) (space:case-readable-p s member case)))
        (ok (shown-p "owner"))
        (ok (shown-p "claude-win"))
        (ok (not (shown-p "guest")))
        (space:accept-policy s (policy:parse-policy
                                '(defpolicy "later" ()
                                  (forbid :id "no-prompts" :action "read"
                                          :resource (:exact "prompt") :when (role "agent"))
                                  (default (permit :id "rest")))))
        (ok (not (shown-p "claude-win")) "not what it worked from")
        (ok (not (search "Release it." (princ-to-string (space:draft-record s "claude-win" 1)))))
        (ok (shown-p "scribe"))))))

(deftest a-case-of-a-draft-over-the-tool
  (with-worker-space (s :backend (worker-backend #'constant-answer))
    (multiple-value-bind (draft id) (open-with-worker s)
      (ask-in draft "Release it.")
      (space:reject-draft s "owner" id "Too quick."))
    (let ((server (serve:make-space-server (list s))))
      (unwind-protect
           (flet ((cases (member)
                    (coerce (gethash "cases" (call-as member server "op" "cases")) 'list)))
             (let ((case (first (cases "claude-win"))))
               (ok (equal '("result" "Too quick." "space/draft/1")
                          (mapcar (lambda (field) (gethash field case))
                                  '("section" "reason" "draft")))))
             (space:accept-policy s (policy:parse-policy
                                     '(defpolicy "later" ()
                                       (forbid :id "no-prompts" :action "read"
                                               :resource (:exact "prompt") :when (role "agent"))
                                       (default (permit :id "rest")))))
             (ok (null (cases "claude-win")))
             (ok (= 1 (length (cases "owner")))))
        (serve:stop-space-server server)))))

;;; What it cost

(defun cost-of (space id)
  (getf (space:draft-changes space "owner" id) :cost))

(deftest what-a-draft-cost
  (call-with-worker-space
   (lambda (s)
     (let (id)
       (with-open-space (s s)
         (ask-in s "in the space")
         (multiple-value-bind (draft number) (open-with-worker s)
           (setf id number)
           (ok (equal '(:turns 0 :input 0 :output 0 :unknown 0) (cost-of s id)))
           (ask-in draft "one")
           (ok (equal '(:turns 1 :input 10 :output 5 :unknown 0) (cost-of s id)))
           (ask-in s "again in the space")))
       (with-open-space (s s)
         (ok (equal '(:turns 1 :input 10 :output 5 :unknown 0) (cost-of s id)) "after a reopen")
         (ask-in (space:draft-space s id) "two")
         (handler-bind ((space:draft-conflict
                          (lambda (condition)
                            (invoke-restart (find-restart 'space:use-draft condition)))))
           (space:refresh-draft s "owner" id))
         (ok (equal '(:turns 2 :input 20 :output 10 :unknown 0) (cost-of s id)) "after a refresh")
         (accept-it s id)
         (ok (equal '(:turns 2 :input 20 :output 10 :unknown 0)
                    (getf (space:draft-record s "owner" id) :cost))
             "when the draft is gone"))))))

(defun tool-then-text-backend (fail-p)
  "A scripted model that calls a tool and then says done, or fails when FAIL-P says so."
  (let ((calls 0))
    (llm:make-mock-llm-backend
     :handler (lambda (backend turns &key &allow-other-keys)
                (declare (ignore backend turns))
                (incf calls)
                (let ((first-p (oddp calls)))
                  (when (and (not first-p) (funcall fail-p))
                    (error "the line is dead"))
                  (llm:make-llm-response
                   :usage (llm:make-llm-usage :input-tokens 10 :output-tokens 5)
                   :finish-reason (if first-p :tool-calls :stop)
                   :parts (list (if first-p
                                    (llm:make-llm-tool-call-part
                                     :id (format nil "call-~d" calls) :name "s5g-lab/s5g-square"
                                     :arguments (let ((table (make-hash-table :test 'equal)))
                                                  (setf (gethash "n" table) 2)
                                                  table))
                                    (llm:make-llm-text-part :text "done")))))))))

(deftest the-receipt-has-all-that-a-turn-used
  (let ((catalogue (cap:make-capability-catalogue :name :s5g-lab))
        (fail-p nil))
    (cap:register-capability catalogue (make-instance 's5g-lab-capability))
    (with-worker-space (s :catalogue catalogue
                          :entries (list *lab-tools*)
                          :backend (tool-then-text-backend (lambda () fail-p)))
      (flet ((receipt ()
               (let ((receipt (first (last (demiurge:harness-turns s)))))
                 (list (getf receipt :outcome) (getf receipt :usage)))))
        (ok (equal "done" (ask-in s "go")))
        (ok (equal '(:success (:input 20 :output 10)) (receipt))
            "of both times the model was asked")
        (setf fail-p t)
        (space:space-write s "owner" :prompt "again")
        (space:run-space s :timeout 30)
        (ok (equal '(:failure (:input 10 :output 5)) (receipt)) "a turn that failed cost too")))))
