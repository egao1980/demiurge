(in-package #:demiurge/space/tests)

;;; Writes made straight on the board of a named space go through the gate
;;; too (the section-write interceptor of blackboard-protocol 0.6.0).

(defun bound-p (s key)
  (bb:section-bound-p (space:space-board s) key))

(deftest a-raw-write-with-no-acting-member-is-refused
  (with-space-root (root)
    (let* ((s (space:open-space (load-fixture root)))
           (board (space:space-board s)))
      (ok (null (space:space-acting-member s)))
      (let ((c (refusal (lambda () (bb:write-section board :plan "x")))))
        (ok c "a member with no role")
        (ok (equal "write" (space:space-forbidden-action c)))
        (ok (equal "plan" (space:space-forbidden-resource c))))
      (ok (not (bound-p s :plan)) "nothing is written")
      (space:space-write s "owner" :plan "kept")
      (ok (refusal (lambda () (bb:remove-section board :plan))) "a removal too")
      (ok (equal "kept" (space:space-read s "owner" :plan)))
      (testing "the instance's own section stays readable and is not writable"
        (ok (equal (space:space-name s)
                   (getf (space:space-read s "guest" :space/manifest) :name)))
        (ok (refusal (lambda () (bb:write-section board :space/manifest nil)))))
      (space:close-space s))))

(deftest a-raw-write-is-decided-for-the-acting-member
  (with-space-root (root)
    (let* ((s (space:open-space (load-fixture root)))
           (board (space:space-board s)))
      (testing "the owner"
        (space:with-space-member (s "owner")
          (ok (equal "owner" (space:space-acting-member s)))
          (ok (equal "p" (bb:write-section board :plan "p"))))
        (ok (null (space:space-acting-member s)))
        (ok (equal "p" (space:space-read s "owner" :plan)))
        (ok (equal "owner" (space:section-author s :plan))))
      (testing "an agent: what the operator rules permit"
        (space:with-space-member (s "claude-win")
          (bb:write-section board :collab/tasks '("a"))
          (bb:write-section board :member.claude-win/notes "n")
          (let ((c (refusal (lambda () (bb:write-section board :result "r")))))
            (ok c)
            (ok (equal "claude-win" (space:space-forbidden-member c)))
            (ok (equal "no-operator-rule"
                       (policy:policy-rule-id
                        (policy:decision-rule (space:space-forbidden-decision c))))))
          (ok (refusal (lambda () (bb:write-section board :scratch 1)))
              "an undeclared section outside its namespace"))
        (ok (equal '("a") (space:space-read s "owner" :collab/tasks)))
        (ok (equal "claude-win" (space:section-author s :collab/tasks)))
        (ok (equal "claude-win" (space:section-author s :member.claude-win/notes)))
        (ok (not (bound-p s :result)))
        (ok (not (bound-p s :scratch))))
      (testing "a member object, and the function form"
        (ok (equal "q" (space:call-with-space-member
                        s (space:find-member s "owner")
                        (lambda () (bb:write-section board :plan "q")))))
        (ok (equal "owner" (space:section-author s :plan))))
      (testing "the instance's namespace, for the owner too"
        (space:with-space-member (s "owner")
          (ok (refusal (lambda () (bb:write-section board :space/manifest nil))))
          (ok (refusal (lambda () (bb:write-section board :space/authors nil))))))
      (testing "removal is a write"
        (space:with-space-member (s "claude-win")
          (ok (refusal (lambda () (bb:remove-section board :plan)))))
        (ok (bound-p s :plan))
        (space:with-space-member (s "owner")
          (bb:remove-section board :plan))
        (ok (not (bound-p s :plan))))
      (testing "a name the manifest does not know"
        (space:with-space-member (s "stranger")
          (ok (refusal (lambda () (bb:write-section board :plan "x"))))))
      (space:close-space s))))

(deftest an-ask-on-a-raw-write
  (with-space-root (root)
    (let* ((s (space:open-space (load-fixture root)))
           (board (space:space-board s)))
      (space:with-space-member (s "claude-win")
        (ok (signals (bb:write-section board :plan "x") 'space:space-approval-required))
        (ok (not (bound-p s :plan)) "nobody answered: not written")
        (multiple-value-bind (value asked)
            (call-approving (lambda () (bb:write-section board :plan "approved")))
          (ok (equal "approved" value))
          (ok (= 1 asked))))
      (ok (equal "approved" (space:space-read s "owner" :plan)))
      (ok (equal "claude-win" (space:section-author s :plan)))
      (space:close-space s))))

(deftest a-raw-write-is-checked-against-the-schema
  (with-space-root (root)
    (let* ((s (space:open-space (load-fixture root)))
           (board (space:space-board s)))
      (space:with-space-member (s "owner")
        (ok (signals (bb:write-section board :plan 42) 'space:section-schema-error))
        (ok (not (bound-p s :plan)))
        (testing "the merge rule of the section is space-write's: a raw write stores what it is given"
          (bb:write-section board :collab/tasks '("a"))
          (bb:write-section board :collab/tasks '("b"))
          (ok (equal '("b") (bb:read-section board :collab/tasks)))
          (ok (signals (bb:write-section board :collab/tasks "not a list")
                       'space:section-schema-error))))
      (space:close-space s))))

(deftest one-update-is-refused-as-a-whole
  (with-space-root (root)
    (let* ((s (space:open-space (load-fixture root)))
           (board (space:space-board s)))
      (space:with-space-member (s "claude-win")
        (ok (refusal (lambda ()
                       (bb:update-sections
                        board
                        (lambda (update)
                          (bb:write-section update :collab/tasks '("a"))
                          (bb:write-section update :result "r")))))))
      (ok (not (bound-p s :collab/tasks)))
      (ok (not (bound-p s :result)))
      (ok (null (space:section-author s :collab/tasks)) "no author of a refused write")
      (space:with-space-member (s "owner")
        (bb:update-sections board
                            (lambda (update)
                              (bb:write-section update :collab/tasks '("a"))
                              (bb:write-section update :result "r"))))
      (ok (equal "owner" (space:section-author s :collab/tasks)))
      (ok (equal "owner" (space:section-author s :result)))
      (space:close-space s))))

(deftest space-write-is-gated-once-and-names-its-own-member
  (with-space-root (root)
    (let ((s (space:open-space (load-fixture root))))
      (multiple-value-bind (value asked)
          (call-approving (lambda () (space:space-write s "claude-win" :plan "x")))
        (ok (equal "x" value))
        (ok (= 1 asked) "asked once, not again at the board"))
      (ok (equal "claude-win" (space:section-author s :plan)))
      (testing "inside another member's scope the member of space-write decides"
        (space:with-space-member (s "guest")
          (space:space-write s "owner" :plan "y")
          (ok (refusal (lambda () (space:space-write s "guest" :plan "z")))))
        (ok (equal "y" (space:space-read s "owner" :plan)))
        (ok (equal "owner" (space:section-author s :plan))))
      (space:close-space s))))

(deftest a-raw-write-and-space-write-do-not-wait-for-each-other
  ;; The gate runs with the lock of the board held, and SPACE-WRITE takes the lock of the
  ;; space first: the gate must not take that one.
  (with-space-root (root)
    (let* ((s (space:open-space (load-fixture root)))
           (enough (+ (get-internal-real-time) (* 3 internal-time-units-per-second)))
           (threads
             (flet ((repeat (write)
                      (bordeaux-threads-2:make-thread
                       (lambda ()
                         (handler-case (loop for n from 0
                                             while (< (get-internal-real-time) enough)
                                             do (funcall write n)
                                             finally (return :done))
                           (error (condition) (princ-to-string condition)))))))
               (list (repeat (lambda (n) (space:space-write s "owner" :plan (format nil "~d" n))))
                     (repeat (lambda (n)
                               (space:with-space-member (s "owner")
                                 (bb:write-section (space:space-board s) :plan (format nil "raw ~d" n)))))))))
      ;; one write is all that is left to do after that time, on a slow machine too
      (loop repeat 300
            while (some #'bordeaux-threads-2:thread-alive-p threads) do (sleep 0.1))
      (if (some #'bordeaux-threads-2:thread-alive-p threads)
          (fail "two writers wait for each other")
          (progn
            (ok (equal '(:done :done) (mapcar #'bordeaux-threads-2:join-thread threads)))
            (space:close-space s))))))

(deftest acting-as-a-member-is-per-space
  (with-space-root (root)
    (let* ((s1 (space:open-space (load-fixture root)))
           (s2 (space:open-space (load-fixture root))))
      (space:with-space-member (s1 "owner")
        (ok (null (space:space-acting-member s2)))
        (ok (refusal (lambda () (bb:write-section (space:space-board s2) :plan "x"))))
        (space:with-space-member (s2 "claude-win")
          (ok (equal "owner" (space:space-acting-member s1)))
          (ok (equal "claude-win" (space:space-acting-member s2)))
          (bb:write-section (space:space-board s1) :plan "one")))
      (ok (equal "owner" (space:section-author s1 :plan)))
      (ok (not (bound-p s2 :plan)))
      (space:close-space s1)
      (space:close-space s2))))

(deftest authors-of-raw-writes-survive-close-and-open
  (with-space-root (root)
    (let ((s (space:open-space (load-fixture root))))
      (space:with-space-member (s "claude-win")
        (bb:write-section (space:space-board s) :collab/tasks '("a")))
      (space:close-space s)
      (space:open-space s)
      (ok (equal '("a") (space:space-read s "owner" :collab/tasks)) "replay is the instance's")
      (ok (equal "claude-win" (space:section-author s :collab/tasks)))
      (space:close-space s))))

(deftest an-anonymous-space-gates-no-raw-write
  (let* ((s (space:make-anonymous-space))
         (board (space:space-board s)))
    (ok (equal 1 (bb:write-section board :anything 1)))
    (ok (null (bb:list-section-write-interceptors board)))
    (ok (null (space:section-author s :anything)))))

;;; Knowledge sources run on worker threads: a binding made around RUN-SPACE
;;; is not theirs.

(defclass raw-writer (bb:knowledge-source)
  ((as :initarg :as :initform nil :reader raw-writer-as)
   (refused :initform nil :accessor raw-writer-refused)))

(defmethod bb:ks-precondition ((ks raw-writer) board)
  (declare (ignore board))
  t)

(defmethod bb:ks-execute ((ks raw-writer) board)
  (flet ((put () (bb:write-section board :result "raw")))
    (handler-case
        (if (raw-writer-as ks)
            (space:with-space-member ((space:board-space board) (raw-writer-as ks))
              (put))
            (put))
      (space:space-forbidden (c)
        (setf (raw-writer-refused ks) c)
        nil))))

(deftest a-binding-around-run-space-does-not-reach-a-worker
  (with-space-root (root)
    (let* ((s (space:open-space (load-fixture root)))
           (board (space:space-board s))
           (ks (make-instance 'raw-writer :name 'raw-writer)))
      (bb:register-ks board ks :requires '(:prompt))
      (space:with-space-member (s "owner")
        (bb:write-section board :prompt "go")
        (space:run-space s :timeout 30))
      (ok (raw-writer-refused ks) "no acting member on the worker: refused")
      (ok (not (bound-p s :result)))
      (testing "bound at the worker site it is the member's write"
        (bb:unregister-ks board 'raw-writer)
        (let ((ks (make-instance 'raw-writer :name 'raw-writer-2 :as "owner")))
          (bb:register-ks board ks :requires '(:prompt))
          (space:space-write s "owner" :prompt "again")
          (space:run-space s :timeout 30)
          (ok (null (raw-writer-refused ks)))
          (ok (equal "raw" (space:space-read s "owner" :result)))
          (ok (equal "owner" (space:section-author s :result)))))
      (space:close-space s))))

;;; An agent knowledge source of an [[expert]] acts as that expert.

(deftest an-agent-expert-is-the-author-of-what-it-writes
  (with-space-root (root)
    (let* ((record (list nil))
           (domain-name (unique "domain")))
      (with-registered-domain ((make-recording-domain domain-name record))
        (let ((s (agent-space root domain-name)))
          (space:open-space s)
          (space:space-write s "owner" :prompt "hi")
          (space:run-space s :timeout 30)
          (ok (equal "done" (space:space-read s "owner" :result)))
          (ok (equal "worker" (space:section-author s :result)))
          (ok (equal "owner" (space:section-author s :prompt)))
          (testing "and after close and open"
            (space:close-space s)
            (space:open-space s)
            (ok (equal "worker" (space:section-author s :result))))
          (space:close-space s))))))

(deftest call-with-space-expert-writes-for-the-expert
  (with-space-root (root)
    (let ((domain-name (unique "domain")))
      (with-registered-domain ((make-recording-domain domain-name (list nil)))
        (let* ((s (space:open-space (agent-space root domain-name :roles "[\"owner\"]")))
               (board (space:space-board s)))
          (ok (equal "r" (space:call-with-space-expert
                          s "worker"
                          (lambda ()
                            (ok (equal "worker" (space:space-acting-member s)))
                            (bb:write-section board :result "r")))))
          (ok (equal "worker" (space:section-author s :result)))
          (ok (signals (space:call-with-space-expert
                        s "worker" (lambda () (bb:write-section board :plan 42)))
                       'space:section-schema-error)
              "the schema of a declared section holds for an expert")
          (space:close-space s))))))

;;; What an expert writes is put to the policy like any member's write (#67).

(deftest an-expert-s-own-writes-are-asked-at-the-gate
  (with-space-root (root)
    (let ((domain-name (unique "domain")))
      (with-registered-domain ((make-recording-domain domain-name (list nil)))
        (let* ((s (space:open-space (agent-space root domain-name)))
               (board (space:space-board s)))
          (flet ((refused (key)
                   (refusal (lambda ()
                              (space:call-with-space-expert
                               s "worker"
                               (lambda () (bb:write-section board key "x")))))))
            (testing "a declared section no rule gives it"
              (let ((c (refused :prompt)))
                (ok (typep c 'space:space-forbidden))
                (ok (equal "worker" (space:space-forbidden-member c)))
                (ok (equal "prompt" (space:space-forbidden-resource c)))
                (ok (not (bound-p s :prompt)))))
            (testing "the instance's namespace"
              (let ((manifest (space:space-read s "owner" :space/manifest)))
                (ok (refused :space/manifest))
                (ok (equal manifest (space:space-read s "owner" :space/manifest)))
                (ok (refused :space/agenda))
                (ok (not (bound-p s :space/agenda)))))
            (testing "an ask"
              (ok (typep (refused :plan) 'space:space-approval-required))
              (ok (not (bound-p s :plan))))
            (testing "a removal"
              (space:space-write s "owner" :prompt "hi")
              (ok (signals (space:call-with-space-expert
                            s "worker" (lambda () (bb:remove-section board :prompt)))
                           'space:space-forbidden))
              (ok (bound-p s :prompt))
              (ok (equal "owner" (space:section-author s :prompt))))
            (testing "what a rule permits is written"
              (ok (null (refused :result)))
              (ok (equal "worker" (space:section-author s :result)))))
          (space:close-space s))))))

(deftest a-refused-write-of-a-running-expert-is-on-the-error-log-of-the-board
  (with-space-root (root)
    (let ((domain-name (unique "domain"))
          (record (list nil)))
      (with-registered-domain ((make-recording-domain domain-name record))
        (let ((s (space:open-space (agent-space root domain-name :roles "[]"))))
          (space:space-write s "owner" :prompt "hi")
          (space:run-space s :timeout 30)
          (ok (= 1 (length (car record))) "the expert ran")
          (ok (not (bound-p s :result)))
          (let ((text (getf (first (bb:blackboard-errors (space:space-board s)))
                            :condition)))
            (ok (search "worker" text))
            (ok (search "result" text)))
          (space:close-space s))))))
