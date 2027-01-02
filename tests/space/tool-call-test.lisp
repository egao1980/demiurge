(in-package #:demiurge/space/tests)

;;; Recorded tool calls (docs/SPACE-S5G.md). The fixture space lets the owner
;;; call every tool of collab and lisp-dev, and an agent lisp-dev/lookup-symbol.

(defparameter *tool* "lisp-dev/lookup-symbol")

(defun counting (function)
  "FUNCTION as a tool body that counts its runs, and a function that returns the
count."
  (let ((count 0))
    (values (lambda (request-id)
              (declare (ignore request-id))
              (incf count)
              (funcall function))
            (lambda () count))))

(defun numbering ()
  "A tool body that returns 1, 2, 3, ... and a function that returns how often
it ran."
  (let ((n 0))
    (counting (lambda () (incf n)))))

(defmacro with-open-fixture ((space root) &body body)
  `(with-space-root (,root)
     (let ((,space (space:open-space (load-fixture ,root))))
       (unwind-protect (progn ,@body)
         (space:close-space ,space)))))

(defun reopened (space)
  "SPACE closed, loaded again from its directory and opened."
  (space:close-space space)
  (space:open-space (space:load-space (space:space-directory space))))

(defun signalled (type thunk)
  "The condition of TYPE that THUNK signals, or NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (condition (c) (and (typep c type) c))))

(deftest a-tool-call-is-recorded
  (with-open-fixture (s root)
    (let ((before (get-universal-time)))
      (multiple-value-bind (result call replayed-p)
          (space:space-call-tool s "claude-win" *tool* '(:name "car")
                                 (constantly "a function") :effects :reads)
        (ok (equal "a function" result))
        (ok (not replayed-p))
        (ok (equal (list call) (space:space-tool-calls s)))
        (ok (equal "claude-win" (space:tool-call-author call)))
        (ok (equal *tool* (space:tool-call-tool call)))
        (ok (equal '(:name "car") (space:tool-call-arguments call)))
        (ok (equal '(:reads) (space:tool-call-effects call)))
        (ok (equal "a function" (space:tool-call-result call)))
        (ok (= 64 (length (space:tool-call-result-hash call))))
        (ok (null (space:tool-call-error call)))
        (ok (<= before (space:tool-call-time call) (get-universal-time)))
        (ok (plusp (length (space:tool-call-request-id call))))))))

(deftest the-tool-gets-the-request-id
  "It is the idempotency key an effectful tool can pass on."
  (with-open-fixture (s root)
    (let ((seen '()))
      (flet ((call (&rest options)
               (apply #'space:space-call-tool s "owner" "collab/post" nil
                      (lambda (request-id) (push request-id seen) "ok")
                      :effects '(:writes :network) options)))
        (call :request-id "post-1")
        (call)
        (call)
        (ok (equal "post-1" (third seen)))
        (ok (= 3 (length (remove-duplicates seen :test #'equal))))
        (ok (equal (reverse seen)
                   (mapcar #'space:tool-call-request-id (space:space-tool-calls s))))))))

(deftest a-tool-call-passes-the-gate
  (with-open-fixture (s root)
    (multiple-value-bind (body runs) (numbering)
      (ok (signals (space:space-call-tool s "claude-win" "lisp-dev/search-corpus" nil body)
              'space:space-forbidden))
      (ok (signals (space:space-call-tool s "guest" *tool* nil body)
              'space:space-forbidden))
      (ok (signals (space:space-call-tool s "owner" "lisp-dev/run-tests" nil body)
              'space:space-forbidden)
          "not granted by a [[tool]] entry")
      (ok (= 0 (funcall runs)))
      (ok (null (space:space-tool-calls s))))))

(deftest a-replay-passes-the-gate-too
  (with-open-fixture (s root)
    (space:space-call-tool s "owner" "collab/post" nil (constantly 1)
                           :effects :pure :request-id "r")
    (ok (signals (space:with-tool-replay (s)
                   (space:space-call-tool s "claude-win" "collab/post" nil (constantly 2)
                                          :effects :pure))
            'space:space-forbidden))))

(deftest a-closed-space-takes-no-tool-call
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (ok (signals (space:space-call-tool s "owner" *tool* nil (constantly 1))
              'space:space-not-open))
      (ok (signals (space:space-tool-calls s) 'space:space-not-open)))))

(deftest declared-effects-are-checked
  (with-open-fixture (s root)
    (flet ((refused-p (effects)
             (signalled 'type-error
                        (lambda ()
                          (space:space-call-tool s "owner" *tool* nil (constantly 1)
                                                 :effects effects)))))
      (ok (refused-p :sometimes))
      (ok (refused-p '(:pure :writes)) "a pure tool has no other effect")
      (ok (not (refused-p '(:reads :network))))
      (ok (not (refused-p nil)) "not declared"))))

(deftest the-audit-filters
  (with-open-fixture (s root)
    (flet ((call (member tool)
             (nth-value 1 (space:space-call-tool s member tool nil (constantly 1)))))
      (let ((a (call "owner" *tool*))
            (b (call "claude-win" *tool*))
            (c (call "owner" "collab/post")))
        (ok (equal (list a b c) (space:space-tool-calls s)) "oldest first")
        (ok (equal (list a c) (space:space-tool-calls s :author "owner")))
        (ok (equal (list b) (space:space-tool-calls
                             s :author (space:find-member s "claude-win"))))
        (ok (equal (list a b) (space:space-tool-calls s :tool *tool*)))
        (ok (equal (list a) (space:space-tool-calls s :tool *tool* :author "owner")))
        (ok (equal (list b c) (space:space-tool-calls s :since a)) "after a call")
        (ok (equal (list a b c)
                   (space:space-tool-calls s :since (space:tool-call-time a)))
            "from a time on")
        (ok (null (space:space-tool-calls s :since (+ 10 (space:tool-call-time c)))))))))

(deftest the-record-survives-close-and-open
  (with-open-fixture (s root)
    (let ((arguments (make-hash-table :test 'equal)))
      (setf (gethash "name" arguments) "car")
      (space:space-call-tool s "claude-win" *tool* arguments (constantly '(1 "two" (:three . 3.5)))
                             :effects :reads :request-id "r-1")
      (let* ((before (first (space:space-tool-calls s)))
             (calls (space:space-tool-calls (setf s (reopened s))))
             (after (first calls)))
        (ok (= 1 (length calls)))
        (ok (equal "r-1" (space:tool-call-request-id after)))
        (ok (equal "claude-win" (space:tool-call-author after)))
        (ok (equal '(:reads) (space:tool-call-effects after)))
        (ok (equal '(1 "two" (:three . 3.5)) (space:tool-call-result after)))
        (ok (equal "car" (gethash "name" (space:tool-call-arguments after))))
        (ok (equal (space:tool-call-result-hash before) (space:tool-call-result-hash after)))
        (ok (= (space:tool-call-time before) (space:tool-call-time after)))))))

(deftest sections-and-tool-calls-do-not-disturb-each-other
  (with-open-fixture (s root)
    (space:space-write s "owner" :plan "one")
    (space:space-call-tool s "owner" *tool* nil (constantly 1))
    (space:space-write s "owner" :plan "two")
    (setf s (reopened s))
    (ok (equal "two" (space:space-read s "owner" :plan)))
    (ok (= 1 (length (space:space-tool-calls s))))))

;;; Replay

(deftest a-pure-tool-is-answered-from-the-record-on-replay
  (with-open-fixture (s root)
    (multiple-value-bind (body runs) (numbering)
      (flet ((call (member &rest arguments)
               (multiple-value-list
                (space:space-call-tool s member *tool* arguments body :effects :pure))))
        (call "owner" :name "car")
        (ok (= 1 (funcall runs)))
        (setf s (reopened s))
        (space:with-tool-replay (s)
          (destructuring-bind (result call replayed-p) (call "owner" :name "car")
            (ok (eql 1 result))
            (ok replayed-p)
            (ok (eq call (first (space:space-tool-calls s)))))
          (ok (eql 1 (first (call "owner" :name "car"))) "any number of times")
          (ok (eql 1 (first (call "claude-win" :name "car"))) "whoever asks")
          (ok (= 1 (funcall runs)) "the tool did not run")
          (ok (= 1 (length (space:space-tool-calls s))) "and nothing was added")
          (testing "other arguments are another call: it runs and is recorded"
            (ok (eql 2 (first (call "owner" :name "cdr"))))
            (ok (= 2 (length (space:space-tool-calls s))))))
        (testing "outside a replay the tool runs"
          (ok (eql 3 (first (call "owner" :name "car")))))))))

(deftest the-order-of-json-members-does-not-matter
  (with-open-fixture (s root)
    (flet ((table (&rest pairs)
             (let ((table (make-hash-table :test 'equal)))
               (loop for (key value) on pairs by #'cddr
                     do (setf (gethash key table) value))
               table)))
      (multiple-value-bind (body runs) (numbering)
        (space:space-call-tool s "owner" *tool* (table "a" 1 "b" (table "x" 1 "y" 2)) body
                               :effects :pure)
        (space:with-tool-replay (s)
          (space:space-call-tool s "owner" *tool* (table "b" (table "y" 2 "x" 1) "a" 1) body
                                 :effects :pure))
        (ok (= 1 (funcall runs)))))))

(deftest other-tools-give-their-recorded-results-in-order
  (with-open-fixture (s root)
    (multiple-value-bind (body runs) (numbering)
      (flet ((call (member)
               (space:space-call-tool s member *tool* '(:name "car") body :effects :runs)))
        (call "owner")
        (call "claude-win")
        (call "owner")
        (setf s (reopened s))
        (space:with-tool-replay (s)
          (ok (eql 1 (call "owner")))
          (ok (eql 3 (call "owner")))
          (ok (eql 2 (call "claude-win")) "each author has its own")
          (ok (signals (call "owner") 'space:tool-call-not-recorded)))
        (ok (= 3 (funcall runs)))
        (testing "a second replay starts again"
          (space:with-tool-replay (s)
            (ok (eql 1 (call "owner")))))
        (testing "a replay from a point on"
          (space:with-tool-replay (s :since (first (space:space-tool-calls s)))
            (ok (eql 3 (call "owner")))))))))

(deftest a-call-the-record-does-not-have-can-be-answered
  (with-open-fixture (s root)
    (multiple-value-bind (body runs) (numbering)
      (flet ((call (restart &rest arguments)
               (handler-bind ((space:tool-call-not-recorded
                                (lambda (c)
                                  (ok (equal *tool* (space:tool-call-not-recorded-tool c)))
                                  (apply #'invoke-restart restart arguments))))
                 (space:with-tool-replay (s)
                   (space:space-call-tool s "owner" *tool* nil body :effects :writes)))))
        (ok (eql 42 (call 'use-value 42)))
        (ok (null (space:space-tool-calls s)))
        (ok (= 0 (funcall runs)))
        (ok (eql 1 (call 'space:run-tool)))
        (ok (= 1 (length (space:space-tool-calls s))))))))

;;; The request id

(deftest a-request-runs-once
  (with-open-fixture (s root)
    (multiple-value-bind (body runs) (numbering)
      (flet ((call (&optional (arguments '(:to "all")) (member "owner"))
               (space:space-call-tool s member *tool* arguments body
                                      :effects :writes :request-id "post-7")))
        (ok (eql 1 (call)))
        (ok (eql 1 (call)) "no replay needed")
        (setf s (reopened s))
        (ok (eql 1 (call)))
        (ok (= 1 (funcall runs)))
        (ok (= 1 (length (space:space-tool-calls s))))
        (testing "its id is not good for another call"
          (let ((c (signalled 'space:tool-request-conflict (lambda () (call '(:to "one"))))))
            (ok c)
            (ok (equal "post-7" (space:tool-request-conflict-request-id c))))
          (ok (signals (call '(:to "all") "claude-win") 'space:tool-request-conflict)))))))

(deftest a-request-that-is-still-running-is-not-started-again
  (with-open-fixture (s root)
    (flet ((call (function)
             (space:space-call-tool s "owner" *tool* nil function :request-id "once")))
      (let ((inner nil))
        (call (lambda (id)
                (declare (ignore id))
                (setf inner (signalled 'space:tool-request-conflict
                                       (lambda () (call (constantly 2)))))
                1))
        (ok inner))
      (ok (eql 1 (call (constantly 3)))))))

;;; Failures

(deftest a-failed-call-is-recorded-and-not-run-again
  (with-open-fixture (s root)
    (multiple-value-bind (body runs) (counting (lambda () (error "the disk is full")))
      (flet ((call (body)
               (space:space-call-tool s "owner" *tool* nil body
                                      :effects :writes :request-id "save-1")))
        (ok (signals (call body) 'simple-error) "the tool's own error")
        (let ((call (first (space:space-tool-calls s))))
          (ok (equal "the disk is full" (space:tool-call-error call)))
          (ok (null (space:tool-call-result call))))
        (setf s (reopened s))
        (let ((c (signalled 'space:recorded-tool-error (lambda () (call body)))))
          (ok c)
          (ok (search "the disk is full" (princ-to-string c)))
          (ok (eq (first (space:space-tool-calls s)) (space:recorded-tool-error-call c))))
        (ok (= 1 (funcall runs)))
        (testing "unless it is asked for"
          (ok (eql 5 (handler-bind ((space:recorded-tool-error
                                      (lambda (c)
                                        (declare (ignore c))
                                        (invoke-restart 'space:run-tool))))
                       (call (constantly 5)))))
          (ok (eql 5 (call body)) "then that is the answer"))))))

(deftest a-pure-tool-that-failed-runs-again
  (with-open-fixture (s root)
    (flet ((call (body)
             (space:space-call-tool s "owner" *tool* nil body :effects :pure :request-id "p")))
      (ok (signals (call (lambda (id) (declare (ignore id)) (error "no")))))
      (ok (eql 1 (space:with-tool-replay (s) (call (constantly 1))))))))

(deftest a-handled-error-inside-the-tool-is-no-failure
  (with-open-fixture (s root)
    (ok (eql 1 (handler-bind ((error (lambda (c) (declare (ignore c)) (invoke-restart 'go-on))))
                 (space:space-call-tool s "owner" *tool* nil
                                        (lambda (id)
                                          (declare (ignore id))
                                          (restart-case (error "well")
                                            (go-on () 1)))))))
    (ok (null (space:tool-call-error (first (space:space-tool-calls s)))))))

;;; What the journal does not keep

(deftest a-secret-is-not-answered-from-the-record
  "The journal redacts secrets, so the recorded result is not the result."
  (with-open-fixture (s root)
    (multiple-value-bind (body runs) (counting (constantly "password=hunter2"))
      (flet ((call (effects)
               (space:space-call-tool s "owner" *tool* nil body :effects effects)))
        (ok (equal "password=hunter2" (call :pure)) "the caller gets the result")
        (let ((call (first (space:space-tool-calls s))))
          (ok (not (search "hunter2" (space:tool-call-result call))))
          (ok (not (space:tool-call-result-kept-p call))))
        (space:with-tool-replay (s)
          (ok (equal "password=hunter2" (call :pure)))
          (ok (= 2 (funcall runs)) "a pure tool runs again")
          (ok (signals (call :reads) 'space:tool-call-not-recorded)))))))

(deftest a-command-line-in-a-json-array-is-redacted
  (with-open-fixture (s root)
    (let ((arguments (make-hash-table :test 'equal)))
      (setf (gethash "argv" arguments) (vector "login" "--password" "hunter2")
            (gethash "names" arguments) (vector "car" "cdr")
            (gethash "one" arguments) (vector "x")
            (gethash "none" arguments) (vector))
      (space:space-call-tool s "owner" *tool* arguments (constantly (vector 1 (vector "a" "b")))
                             :effects :reads)
      (ok (equal "hunter2" (aref (gethash "argv" arguments) 2)) "the caller's own stays")
      (dolist (again '(nil t))
        (when again (setf s (reopened s)))
        (let* ((call (first (space:space-tool-calls s)))
               (kept (space:tool-call-arguments call)))
          (ok (equalp #("login" "--password" (:secret-ref "--password")) (gethash "argv" kept)))
          (ok (equalp #("car" "cdr") (gethash "names" kept)))
          (ok (equalp #("x") (gethash "one" kept)))
          (ok (equalp #() (gethash "none" kept)))
          (ok (equalp #(1 #("a" "b")) (space:tool-call-result call)))
          (ok (space:tool-call-result-kept-p call)))))))

(deftest a-result-that-cannot-be-written-down
  (with-open-fixture (s root)
    (let ((stream (make-string-input-stream "")))
      (ok (eq stream (space:space-call-tool s "owner" *tool* nil (constantly stream))))
      (ok (= 1 (length (space:space-tool-calls s))))
      (ok (not (space:tool-call-result-kept-p (first (space:space-tool-calls s))))))))

(deftest several-threads-record
  (with-open-fixture (s root)
    (let ((threads (loop repeat 6
                         collect (bt2:make-thread
                                  (lambda ()
                                    (loop repeat 20
                                          do (space:space-call-tool
                                              s "owner" *tool* nil (constantly 1))))))))
      (loop for i below 20 do (space:space-write s "owner" :plan (format nil "~d" i)))
      (mapc #'bt2:join-thread threads)
      (ok (= 120 (length (space:space-tool-calls s))))
      (setf s (reopened s))
      (ok (= 120 (length (space:space-tool-calls s))))
      (ok (equal "19" (space:space-read s "owner" :plan))))))

(deftest an-anonymous-space-records-in-memory
  (let ((s (space:make-anonymous-space)))
    (space:space-call-tool s "owner" "any/tool" nil (constantly 1))
    (ok (= 1 (length (space:space-tool-calls s))))))

;;; An agent expert's tools

(cap:defcapability :s5g-lab
    "Tools of these tests."
  (:operation s5g-square ((n t)) :doc "N times N." :effect-class :pure)
  (:operation s5g-dice ((sides t)) :doc "A number." :effect-class '(:reads))
  (:operation s5g-plain ((n t)) :doc "Says nothing of its effects."))

(defvar *s5g-runs* nil "The operations that ran, newest first.")

(defvar *s5g-runs-lock* (bordeaux-threads-2:make-lock :name "s5g runs"))

(defun note-s5g-run (operation)
  "The tools of one model answer run at once, each on its own thread."
  (bordeaux-threads-2:with-lock-held (*s5g-runs-lock*)
    (push operation *s5g-runs*)))

(defmethod s5g-square ((cap s5g-lab-capability) n &key)
  (note-s5g-run :square)
  (* n n))

(defmethod s5g-dice ((cap s5g-lab-capability) sides &key)
  (note-s5g-run :dice)
  (+ sides (length *s5g-runs*)))

(defmethod s5g-plain ((cap s5g-lab-capability) n &key)
  (note-s5g-run :plain)
  n)

(defun calling-backend (calls &optional (before (constantly nil)))
  "A scripted model. Asked by a person it calls BEFORE and then the tools of
CALLS, entries (name . arguments); given their results it says done."
  (flet ((table (arguments)
           (let ((table (make-hash-table :test 'equal)))
             (loop for (key value) on arguments by #'cddr
                   do (setf (gethash key table) value))
             table)))
    (llm:make-mock-llm-backend
     :handler (lambda (backend turns &key &allow-other-keys)
                (declare (ignore backend))
                (cond
                  ((some (lambda (part) (typep part 'llm:llm-tool-result-part))
                         (llm:llm-turn-parts (first (last turns))))
                   (llm:make-llm-response
                    :parts (list (llm:make-llm-text-part :text "done"))))
                  (t
                   (funcall before)
                   (llm:make-llm-response
                    :finish-reason :tool-calls
                    :parts (loop for (name . arguments) in calls
                                 for i from 1
                                 collect (llm:make-llm-tool-call-part
                                          :id (format nil "call-~d" i)
                                          :name name
                                          :arguments (table arguments))))))))))

(defparameter *lab-tools*
  (lines "[[tool]]" "catalogue = \"s5g-lab\"" ""))

(defparameter *lab-policy*
  "(defpolicy operator ()
  (permit :id owner :when (role owner))
  (permit :id lab :action call :resource \"s5g-lab/*\" :when (role agent))
  (permit :id result :action write :resource \"result\" :when (role agent))
  (default (forbid :id no-operator-rule)))
")

(defun call-with-lab-expert (root backend function)
  "Call FUNCTION with an open space whose expert worker runs BACKEND with the lab
tools."
  (ensure-fixture-names)
  (setf *s5g-runs* nil)
  (let* ((domain-name (unique "lab"))
         (catalogue (cap:make-capability-catalogue :name :s5g-lab))
         (name (unique "lab-space")))
    (cap:register-capability catalogue (make-instance 's5g-lab-capability))
    (with-registered-domain
        ((demiurge:make-expert-domain
          :name domain-name
          :catalogue catalogue
          :ks-set (list (demiurge:make-agent-ks
                         :name 'lab-worker
                         :agent (agent:make-ai-agent :name "lab-worker" :backend backend)))))
      (unwind-protect
           (funcall function
                    (space:open-space
                     (space:load-space
                      (make-space-dir root name
                                      (concatenate
                                       'string (header name) (members) (sections)
                                       *lab-tools*
                                       (expert-entry "worker" "agent"
                                                     (format nil "bundle = \"~a@1\"" domain-name)
                                                     "roles = [\"agent\"]")
                                       (policy-key))
                                      "rules/space.policy" *lab-policy*))))
        (space:close-space (space:find-space name))))))

(defun ask-worker (s text)
  (space:space-write s "owner" :prompt text)
  (space:run-space s :timeout 30)
  (space:space-read s "owner" :result))

(deftest an-agent-expert-s-tool-calls-are-recorded-and-replayed
  (with-space-root (root)
    (let ((asked 0))
      (call-with-lab-expert
       root
       (calling-backend '(("s5g-lab/s5g-square" "n" 7) ("s5g-lab/s5g-dice" "sides" 6)
                          ("s5g-lab/s5g-plain" "n" 1))
                        (lambda () (incf asked)))
       (lambda (s)
         (ok (equal "done" (ask-worker s "go")))
         (let ((calls (sort (copy-list (space:space-tool-calls s :author "worker"))
                            #'string< :key #'space:tool-call-tool)))
           (ok (equal '("s5g-lab/s5g-dice" "s5g-lab/s5g-plain" "s5g-lab/s5g-square")
                      (mapcar #'space:tool-call-tool calls)))
           (ok (equal '((:reads) nil (:pure)) (mapcar #'space:tool-call-effects calls)))
           (ok (equal "49" (space:tool-call-result (third calls))))
           (ok (equal 7 (gethash "n" (space:tool-call-arguments (third calls))))))
         (setf s (reopened s))
         (space:with-tool-replay (s)
           (ok (equal "done" (ask-worker s "go again"))))
         (ok (= 2 asked) "the model asked for its tools twice")
         (ok (= 3 (length *s5g-runs*)) "each ran once")
         (ok (= 3 (length (space:space-tool-calls s))) "nothing was added"))))))

(deftest an-agent-expert-s-tool-is-asked-at-the-gate-when-called
  "A policy accepted after the tool was offered holds."
  (with-space-root (root)
    (let ((the-space nil))
      (call-with-lab-expert
       root
       (calling-backend
        '(("s5g-lab/s5g-square" "n" 7))
        (lambda ()
          (space:accept-policy
           the-space
           (policy:parse-policy
            '(defpolicy "no-more-tools" ()
              (forbid :id "stop" :action "call"))))))
       (lambda (s)
         (setf the-space s)
         (ask-worker s "go")
         (ok (find "no-more-tools" (space:space-accepted-policies s)
                   :key #'policy:policy-name :test #'equal)
             "the model was asked")
         (ok (null *s5g-runs*))
         (ok (null (space:space-tool-calls s))))))))
