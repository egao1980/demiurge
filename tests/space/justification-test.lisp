(in-package #:demiurge/space/tests)

;;; Slice S5b (docs/SPACE-S5B.md): where an entry came from, what it was
;;; computed from and what supports it.

(defun justified-space (root)
  "count derives from collab/tasks; status from plan and count; idea and proof
are declared with a level. Second value: its directory."
  (function-space root
                  (section-entry "count")
                  (section-entry "status" "schema = \"string\"")
                  (section-entry "idea" "level = \"hypothesis\"")
                  (function-entry "stater" "s5a-status" '("plan" "count") "status")
                  (function-entry "counter" "s5a-count" '("collab/tasks") "count")))

(defun event-of (space key)
  (getf (space:entry-justification space key) :event))

(defun reasons (space key which)
  "The entries of the justification of KEY under WHICH, as (entry current-p)."
  (loop for reason in (getf (space:entry-justification space key) which)
        collect (list (getf reason :entry) (and (getf reason :current) t))))

(defun call-reopening (space dir function)
  "Call FUNCTION on SPACE, then on a fresh load of DIR after closing SPACE."
  (testing "as written"
    (funcall function space))
  (space:close-space space)
  (testing "closed and opened again"
    (with-open-space (again (space:load-space dir))
      (funcall function again))))

(deftest every-entry-has-an-origin
  (with-space-root (root)
    (multiple-value-bind (s dir) (justified-space root)
      (space:open-space s)
      (space:space-write s "owner" :plan "P")
      (space:space-write s "claude-win" :collab/tasks '("a"))
      (space:with-space-member (s "claude-win")
        (bb:write-section (space:space-board s) :member.claude-win/note "n"))
      (settle s)
      (call-reopening
       s dir
       (lambda (s)
         (ok (eq :entered (space:entry-origin s :plan)))
         (ok (eq :asserted (space:entry-origin s "collab/tasks")))
         (ok (eq :asserted (space:entry-origin s :member.claude-win/note)))
         (ok (eq :computed (space:entry-origin s :count)))
         (testing "the instance's own and what is not there have none"
           (ok (null (space:entry-origin s :space/manifest)))
           (ok (null (space:entry-origin s :prompt)))
           (ok (null (space:entry-justification s :prompt))))
         (testing "a model's word is an assumption, nothing else is"
           (flet ((assumption (key)
                    (getf (space:entry-justification s key) :assumption)))
             (ok (assumption :collab/tasks))
             (ok (not (assumption :plan)))
             (ok (not (assumption :count))))))))))

(deftest the-kind-of-an-expert-gives-the-origin
  (ok (eq :computed (space:expert-kind-origin :function)))
  (ok (eq :derived (space:expert-kind-origin :rules)))
  (ok (eq :asserted (space:expert-kind-origin :agent)))
  (ok (eq :asserted (space:expert-kind-origin :a-kind-of-tomorrow))))

(deftest a-computed-entry-names-what-it-was-computed-from
  (with-space-root (root)
    (multiple-value-bind (s dir) (justified-space root)
      (space:open-space s)
      (space:space-write s "owner" :plan "P")
      (space:space-write s "owner" :collab/tasks '("a" "b"))
      (settle s)
      (call-reopening
       s dir
       (lambda (s)
         (let ((why (space:entry-justification s :status)))
           (ok (equal "status" (getf why :entry)))
           (ok (equal "stater" (getf why :author)))
           (ok (eq :computed (getf why :origin)))
           (ok (integerp (getf why :event)))
           (ok (equal (list (list :entry "plan" :event (event-of s :plan) :current t)
                            (list :entry "count" :event (event-of s :count) :current t))
                      (getf why :from)))
           (ok (null (getf why :support))))
         (testing "an entry that was written has no such entries"
           (ok (null (getf (space:entry-justification s :plan) :from)))))))))

(deftest an-input-that-changed-is-not-current-until-the-expert-ran
  (with-space-root (root)
    (multiple-value-bind (s dir) (justified-space root)
      (space:open-space s)
      (space:space-write s "owner" :plan "P")
      (space:space-write s "owner" :collab/tasks '("a"))
      (settle s)
      (space:space-write s "owner" :plan "Q")
      (call-reopening
       s dir
       (lambda (s)
         (ok (equal '(("plan" nil) ("count" t)) (reasons s :status :from)))))
      (with-open-space (again (space:load-space dir))
        (settle again)
        (ok (equal '(("plan" t) ("count" t)) (reasons again :status :from)))))))

(deftest the-same-value-from-new-inputs-is-justified-by-them
  (with-space-root (root)
    (multiple-value-bind (s dir) (justified-space root)
      (space:open-space s)
      (space:with-space-member (s "owner")
        (bb:write-section (space:space-board s) :collab/tasks '("a")))
      (settle s)
      (let ((event (event-of s :count)))
        (space:with-space-member (s "owner")
          (bb:write-section (space:space-board s) :collab/tasks '("b")))
        (settle s)
        (call-reopening
         s dir
         (lambda (s)
           (ok (eql 1 (bb:read-section (space:space-board s) :count)))
           (ok (eql event (event-of s :count)) "the entry was not written again")
           (ok (equal '(("collab/tasks" t)) (reasons s :count :from)))
           (ok (equal "counter" (space:section-author s :count)))))))))

(deftest reopening-adds-no-justification-that-is-there
  (with-space-root (root)
    (multiple-value-bind (s dir) (justified-space root)
      (space:open-space s)
      (space:space-write s "owner" :collab/tasks '("a"))
      (settle s)
      (space:close-space s)
      (flet ((steps (space)
               (length (task-protocol:journal-events
                        (blackboard-journal:board-journal (space:space-board space))
                        (blackboard-journal:board-journal-task (space:space-board space))))))
        (with-open-space (again (space:load-space dir))
          (let ((before (steps again)))
            (settle again)
            (ok (= before (steps again)))))))))

(deftest an-entry-names-the-entries-that-support-it
  (with-space-root (root)
    (multiple-value-bind (s dir) (justified-space root)
      (space:open-space s)
      (space:space-write s "owner" :prompt "why is it slow?")
      (space:space-write s "owner" :collab/tasks '("profile"))
      (space:space-write s "owner" :idea "the cache is cold"
                         :support '(:prompt "collab/tasks"))
      (call-reopening
       s dir
       (lambda (s)
         (ok (equal '(("prompt" t) ("collab/tasks" t)) (reasons s :idea :support)))
         (ok (eq :entered (space:entry-origin s :idea)))
         (ok (equal "hypothesis" (getf (space:entry-justification s :idea) :level)))
         (ok (null (getf (space:entry-justification s :prompt) :level)))))
      (with-open-space (again (space:load-space dir))
        (testing "a change of the evidence shows"
          (space:space-write again "owner" :prompt "why is it slow on Windows?")
          (ok (equal '(("prompt" nil) ("collab/tasks" t)) (reasons again :idea :support))))
        (testing "so does its removal"
          (space:with-space-member (again "owner")
            (bb:remove-section (space:space-board again) :collab/tasks))
          (ok (equal '(("prompt" nil) ("collab/tasks" nil))
                     (reasons again :idea :support))))
        (testing "a write without support has none"
          (space:space-write again "owner" :idea "no idea")
          (ok (null (reasons again :idea :support))))))))

(deftest-parametrize support-must-be-on-the-board
    ((support) :ids ("missing" "itself")
     ('(:plan :result))
     ('(:plan :idea)))
  (with-space-root (root)
    (with-open-space (s (justified-space root))
      (space:space-write s "owner" :plan "P")
      (space:space-write s "owner" :idea "old")
      (ok (signals (space:space-write s "owner" :idea "new" :support support)
                   'space:invalid-support))
      (ok (equal "old" (bb:read-section (space:space-board s) :idea)))
      (testing "continue writes it with the support that is there"
        (let ((refused nil))
          (handler-bind ((space:invalid-support
                           (lambda (c)
                             (setf refused (list (space:invalid-support-key c)
                                                 (space:invalid-support-entry c)))
                             (continue c))))
            (space:space-write s "owner" :idea "new" :support support))
          (ok (equal (list "idea" (string-downcase (second support))) refused)))
        (ok (equal '(("plan" t)) (reasons s :idea :support)))))))

(deftest support-is-read-through-the-gate
  (with-space-root (root)
    (with-open-space (s (justified-space root))
      (space:space-write s "owner" :secrets/k "k")
      (ok (refusal (lambda ()
                     (space:space-write s "claude-win" :collab/tasks '("t")
                                        :support '(:secrets/k)))))
      (ok (null (bb:read-section (space:space-board s) :collab/tasks))))))

(deftest an-entry-knows-what-rests-on-it
  (with-space-root (root)
    (multiple-value-bind (s dir) (justified-space root)
      (space:open-space s)
      (space:space-write s "owner" :plan "P")
      (space:space-write s "owner" :collab/tasks '("a"))
      (space:space-write s "owner" :idea "i" :support '(:collab/tasks :plan))
      (settle s)
      (call-reopening
       s dir
       (lambda (s)
         (ok (equal '("count" "idea") (space:entry-dependents s :collab/tasks)))
         (ok (equal '("idea" "status") (space:entry-dependents s "plan")))
         (ok (equal '("status") (space:entry-dependents s :count)))
         (ok (null (space:entry-dependents s :status)))))
      (with-open-space (again (space:load-space dir))
        (testing "what is withdrawn rests on nothing"
          (space:with-space-member (again "owner")
            (bb:remove-section (space:space-board again) :plan))
          (settle again)
          (ok (equal '("idea") (space:entry-dependents again :plan)))
          (ok (null (space:entry-justification again :status))))))))

(deftest the-level-of-a-section-is-in-the-manifest
  (with-space-root (root)
    (with-open-space (s (justified-space root))
      (ok (equal "hypothesis" (space:section-level (space:find-section s :idea))))
      (ok (null (space:section-level (space:find-section s :plan))))
      (ok (equal '((:section "idea" :level "hypothesis"))
                 (getf (space:space-read s "owner" :space/manifest) :levels))))))

(deftest author-and-write-are-one-event
  (with-space-root (root)
    (with-open-space (s (justified-space root))
      (let* ((board (space:space-board s))
             (events (lambda ()
                       (task-protocol:journal-events
                        (blackboard-journal:board-journal board)
                        (blackboard-journal:board-journal-task board))))
             (before (length (funcall events))))
        (space:space-write s "owner" :plan "P")
        (ok (= (1+ before) (length (funcall events))))
        (space:with-space-member (s "claude-win")
          (bb:write-section board :member.claude-win/note "n"))
        (ok (= (+ 2 before) (length (funcall events))))))))

(deftest a-journal-from-before-justifications-keeps-its-authors
  (with-space-root (root)
    (multiple-value-bind (s dir) (justified-space root)
      (space:open-space s)
      ;; what 0.6.0 left: events without metadata and a section of authors
      (let* ((board (space:space-board s))
             (journal (blackboard-journal:board-journal board))
             (task (blackboard-journal:board-journal-task board)))
        (loop for (key value) in '((:collab/tasks ("a")) (:plan "P") (:count 1)
                                   (:space/authors (("count" . "counter")
                                                    ("plan" . "owner")
                                                    ("collab/tasks" . "claude-win"))))
              for number from 100
              do (task-protocol:append-event
                  journal
                  (make-instance 'task-protocol:step-completed
                                 :task-id (task-protocol:durable-task-id task)
                                 :name "write-section"
                                 :result (list :workspace nil :key key :value value)
                                 :idempotency-key (format nil "write-section/~d" number)))))
      (space:close-space s)
      (with-open-space (again (space:load-space dir))
        (ok (equal "owner" (space:section-author again :plan)))
        (ok (eq :entered (space:entry-origin again :plan)))
        (ok (eq :asserted (space:entry-origin again :collab/tasks)))
        (testing "a derived section gets its justification when its expert ran"
          (settle again)
          (ok (equal '(("collab/tasks" t)) (reasons again :count :from))))
        (testing "a new write replaces the old author"
          (space:with-space-member (again "owner")
            (bb:write-section (space:space-board again) :collab/tasks '("b")))
          (ok (equal "owner" (space:section-author again :collab/tasks))))))))

(deftest an-anonymous-space-knows-its-writer-too
  (let ((s (space:make-anonymous-space)))
    (space:space-write s "owner" :a 1)
    (space:space-write s "owner" :b 2 :support '(:a))
    (ok (equal "owner" (space:section-author s :b)))
    (ok (eq :entered (space:entry-origin s :b)))
    (ok (equal '("b") (space:entry-dependents s :a)))
    (testing "without a journal there is no event to name"
      (ok (null (event-of s :b))))))
