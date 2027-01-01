(in-package #:demiurge/space/tests)

;;; Approvals: a request the policy asks about waits for a person. In the
;;; fixture space agents ask before they write :plan.

(defun in-thread (function)
  "Run FUNCTION in a thread. Returns a function that waits for it and returns its
value, or the error it ended with."
  (let ((thread (bt2:make-thread (lambda ()
                                   (handler-case (funcall function)
                                     (error (condition) condition))))))
    (lambda () (bt2:join-thread thread))))

(defun wait-for (function &optional (seconds 10))
  "FUNCTION's first true value, tried for SECONDS, or NIL."
  (loop repeat (* 50 seconds)
        thereis (funcall function)
        do (sleep 1/50)))

(defun open-approval (space)
  "The one open approval of SPACE, once there is one."
  (wait-for (lambda () (first (space:space-approvals space "owner")))))

(defun ask-to-write (space value &key (member "claude-win") (timeout 10))
  "Write :plan as MEMBER in a thread, asking a person."
  (in-thread (lambda ()
               (space:call-with-approvals
                space (lambda () (space:space-write space member :plan value))
                :timeout timeout))))

(defmacro with-fixture ((space) &body body)
  (let ((root (gensym "ROOT")))
    `(with-space-root (,root)
       (let ((,space (space:open-space (load-fixture ,root))))
         (unwind-protect (progn ,@body)
           (space:close-space ,space))))))

(deftest an-approved-request-goes-through
  (with-fixture (s)
    (let* ((result (ask-to-write s "ship"))
           (approval (open-approval s)))
      (ok (equal '("claude-win" "write" "plan")
                 (list (getf approval :member) (getf approval :action)
                       (getf approval :resource))))
      (ok (search "ship" (getf approval :arguments)) "a person sees what is written")
      (ok (not (bb:section-bound-p (space:space-board s) :plan)) "not before the answer")
      (space:answer-approval s "owner" (getf approval :id) :approve)
      (ok (equal "ship" (funcall result)))
      (ok (equal "ship" (space:space-read s "owner" :plan)))
      (ok (equal "claude-win" (space:section-author s :plan)))
      (ok (null (space:space-approvals s "owner")))
      (testing "the section says what became of it"
        (let ((section (space:space-read s "owner" (format nil "approval/~d" (getf approval :id)))))
          (ok (eq :approved (getf section :state)))
          (ok (equal "owner" (getf section :answered-by))))))))

(deftest a-denied-request-does-not-go-through
  (with-fixture (s)
    (let* ((result (ask-to-write s "ship"))
           (id (getf (open-approval s) :id)))
      (space:answer-approval s "owner" id :deny :note "not today")
      (let ((condition (funcall result)))
        (ok (typep condition 'space:space-approval-denied))
        (ok (eq :denied (space:space-approval-denied-state condition)))
        (ok (equal "not today" (space:space-approval-denied-note condition))))
      (ok (not (bb:section-bound-p (space:space-board s) :plan)))
      (ok (signals (space:answer-approval s "owner" id :approve) 'space:approval-not-open)
          "a denial is not taken back"))))

(deftest no-answer-by-the-deadline-is-a-denial
  (with-fixture (s)
    (let* ((result (ask-to-write s "ship" :timeout 1))
           (id (getf (open-approval s) :id))
           (condition (funcall result)))
      (ok (typep condition 'space:space-approval-denied))
      (ok (eq :expired (space:space-approval-denied-state condition)))
      (ok (signals (space:answer-approval s "owner" id :approve) 'space:approval-not-open))
      (ok (not (bb:section-bound-p (space:space-board s) :plan))))))

(deftest closing-the-space-withdraws-the-question
  (with-fixture (s)
    (let ((result (ask-to-write s "ship")))
      (open-approval s)
      (space:close-space s)
      (ok (typep (funcall result) 'space:space-approval-denied)))))

(defun approval-state (space id)
  (getf (space:space-read space "owner" (format nil "approval/~d" id)) :state))

(defun answer-refused-p (space id)
  (handler-case (progn (space:answer-approval space "owner" id :approve) nil)
    (space:approval-not-open () t)))

(deftest no-approval-is-valid-after-a-reopen
  "Used, denied, expired and still open ones: their sections are there again, and
none can be answered or lets the same request through."
  (dolist (fresh '(nil t))
    (testing (if fresh "loaded from its files" "the same space object")
      (with-space-root (root)
        (multiple-value-bind (s dir) (load-fixture root)
          (space:open-space s)
          (unwind-protect
               (let (used denied expired pending waiting)
                 (flet ((answered (answer)
                          (let* ((result (ask-to-write s "ship"))
                                 (id (getf (open-approval s) :id)))
                            (space:answer-approval s "owner" id answer)
                            (funcall result)
                            id)))
                   (setf used (answered :approve)
                         denied (answered :deny)))
                 (let ((result (ask-to-write s "ship" :timeout 1)))
                   (setf expired (getf (open-approval s) :id))
                   (funcall result))
                 (setf waiting (ask-to-write s "ship" :timeout 30)
                       pending (getf (open-approval s) :id))
                 (space:space-write s "owner" :plan "old")
                 (space:close-space s)
                 (setf s (space:open-space (if fresh (space:load-space dir) s)))
                 (ok (equal '(:approved :denied :expired :withdrawn)
                            (mapcar (lambda (id) (approval-state s id))
                                    (list used denied expired pending))))
                 (ok (null (space:space-approvals s "owner")))
                 (dolist (id (list used denied expired pending))
                   (ok (answer-refused-p s id)))
                 (ok (typep (funcall waiting) 'space:space-approval-denied)
                     "who waited is refused")
                 (ok (equal "old" (space:space-read s "owner" :plan)))
                 (testing "the request that was approved asks again, under a new number"
                   (let* ((result (ask-to-write s "ship"))
                          (id (getf (open-approval s) :id)))
                     (ok (> id pending))
                     (space:answer-approval s "owner" id :deny)
                     (ok (typep (funcall result) 'space:space-approval-denied))
                     (ok (equal "old" (space:space-read s "owner" :plan))))))
            (space:close-space s)))))))

(deftest only-a-person-answers
  (with-fixture (s)
    ;; whatever later layers permit, the instance's forbids stand
    (space:accept-policy
     s (policy:parse-policy '(defpolicy "loose" () (default (permit :id "all")))))
    (let* ((result (ask-to-write s "ship"))
           (id (getf (open-approval s) :id))
           (key (format nil "approval/~d" id)))
      (ok (refusal (lambda () (space:answer-approval s "claude-win" id :approve)))
          "not the one who asks")
      (ok (refusal (lambda () (space:answer-approval s "nobody" id :approve))))
      (ok (refusal (lambda () (space:answer-approval s "guest" id :approve)))
          "nor a person the operator gives no role")
      (ok (refusal (lambda ()
                     (space:with-space-member (s "claude-win")
                       (space:answer-approval s "owner" id :approve))))
          "nor an agent that gives the name of a person")
      (ok (refusal (lambda () (space:space-read s "claude-win" key))))
      (ok (null (space:space-approvals s "claude-win")))
      (space:answer-approval s "owner" id :deny)
      (funcall result))))

(deftest nobody-writes-approvals
  "Not with a write, an update, a removal or a merge; the owner neither."
  (with-fixture (s)
    (let* ((result (ask-to-write s "ship"))
           (id (getf (open-approval s) :id))
           (key (intern (format nil "APPROVAL/~d" id) :keyword))
           (forged '(:state :approved :answered-by "owner")))
      (flet ((refused-p (function)
               (refusal function)))
        (dolist (member '("claude-win" "owner"))
          (testing member
            (ok (refused-p (lambda () (space:space-write s member key forged))))
            (ok (refused-p (lambda ()
                             (space:with-space-member (s member)
                               (bb:update-sections (space:space-board s)
                                                   `((:write ,key ,forged)))))))
            (ok (refused-p (lambda ()
                             (space:with-space-member (s member)
                               (bb:remove-section (space:space-board s) key)))))
            (ok (refused-p (lambda ()
                             (space:with-space-member (s member)
                               (let ((w (bb:fork-workspace (space:space-board s)
                                                           (unique "w"))))
                                 (bb:write-section (bb:workspace-blackboard w) key forged)
                                 (bb:merge-workspace w :strategy :overwrite)))))))))
      (ok (not (bb:section-bound-p (space:space-board s) :plan)) "the write still waits")
      (ok (open-approval s))
      (space:answer-approval s "owner" id :deny)
      (ok (typep (funcall result) 'space:space-approval-denied)))))

(deftest an-approval-covers-the-request-it-was-given-for
  "A request that comes back with another value is another request."
  (with-fixture (s)
    (let* ((count 0)
           (result (in-thread
                    (lambda ()
                      (space:call-with-approvals
                       s (lambda ()
                           (space:space-write s "claude-win" :plan
                                              (format nil "plan ~d" (incf count))))
                       :timeout 10))))
           (first (open-approval s)))
      (ok (search "plan 1" (getf first :arguments)))
      (space:answer-approval s "owner" (getf first :id) :approve)
      (let ((second (wait-for (lambda ()
                                (let ((a (open-approval s)))
                                  (and a (/= (getf a :id) (getf first :id)) a))))))
        (ok (search "plan 2" (getf second :arguments)) "asked again")
        (space:answer-approval s "owner" (getf second :id) :deny))
      (ok (typep (funcall result) 'space:space-approval-denied))
      (ok (not (bb:section-bound-p (space:space-board s) :plan))))
    (testing "and the same request made later asks again"
      (let ((result (ask-to-write s "a")))
        (space:answer-approval s "owner" (getf (open-approval s) :id) :approve)
        (funcall result))
      (let ((result (ask-to-write s "a")))
        (let ((again (open-approval s)))
          (ok again)
          (space:answer-approval s "owner" (getf again :id) :deny))
        (ok (typep (funcall result) 'space:space-approval-denied))))))

(deftest two-requests-have-two-approvals
  (with-fixture (s)
    (let ((one (ask-to-write s "one"))
          (two (ask-to-write s "two")))
      (ok (wait-for (lambda () (= 2 (length (space:space-approvals s "owner"))))))
      (let ((for-two (find-if (lambda (a) (search "two" (getf a :arguments)))
                              (space:space-approvals s "owner"))))
        (space:answer-approval s "owner" (getf for-two :id) :approve)
        (ok (equal "two" (funcall two)))
        (space:answer-approval s "owner" (getf (open-approval s) :id) :deny)
        (ok (typep (funcall one) 'space:space-approval-denied)))
      (ok (equal "two" (space:space-read s "owner" :plan))))))

(deftest approval-sections-cannot-be-declared
  (with-space-root (root)
    (let ((name (unique "space")))
      (ok (signals (space:load-space
                    (make-space-dir root name
                                    (concatenate 'string (header name) (members)
                                                 (lines "[[section]]" "key = \"approval/1\"" ""))))
                   'space:space-manifest-error)))))

;;; The tool calls of an expert

(cap:defcapability :probe
    "A tool of the catalogue that counts its calls."
  (:operation look ((query t)) :returns t :doc "Look"))

(cap:defcatalogue :probe-tests
    "Vocabulary of the probe experts."
  :probe)

(defvar *looked* 0
  "How often a tool of the probe experts ran.")

(defmethod look ((cap probe-capability) query &key)
  (incf *looked*)
  (format nil "seen ~a" query))

(defun probe-catalogue ()
  (let ((catalogue (cap:make-catalogue :probe-tests)))
    (cap:register-capability catalogue (make-instance 'probe-capability))
    catalogue))

(defun probe-backend (tool-name &key before)
  "A scripted model that calls TOOL-NAME once, after BEFORE, and then answers."
  (let ((called nil))
    (llm:make-mock-llm-backend
     :handler (lambda (backend turns &key &allow-other-keys)
                (declare (ignore backend turns))
                (llm:make-llm-response
                 :parts (cond (called (list (llm:make-llm-text-part :text "done")))
                              (t (setf called t)
                                 (when before (funcall before))
                                 (list (llm:make-llm-tool-call-part
                                        :id "call-1" :name tool-name
                                        :arguments "{\"query\": \"car\"}")))))))))

(defparameter *probe-policy*
  "(defpolicy operator ()
  (permit :id owner :when (role owner))
  (permit :id agents-read :action read :when (role agent))
  (permit :id experts-result :action write :resource \"result\" :when (kind expert))
  (ask :id ask-probe :action call :resource \"probe/look\")
  (permit :id own :action call :resource \"own/permitted\")
  (ask :id ask-own :action call :resource \"own/asked\")
  (permit :id peer :action call :resource \"peer/permitted\")
  (ask :id ask-peer :action call :resource \"peer/asked\")
  (default (forbid :id no-operator-rule)))
")

(defun probe-peer ()
  "An MCP server whose tools count their runs."
  (let ((server (make-instance 'mcp:mcp-server :name "peer" :version "1")))
    (dolist (name '("peer/permitted" "peer/asked" "peer/forbidden") server)
      (mcp:register-tool
       server (mcp:make-mcp-tool
               name
               :description "Look"
               :input-schema (mcp:json-object "type" "object")
               :handler (lambda (arguments)
                          (declare (ignore arguments))
                          (incf *looked*)
                          "seen"))))))

(defun call-with-probe-expert (tool-name function &key before)
  "Call FUNCTION with an open space whose expert's model calls TOOL-NAME:
probe/look of its catalogue, peer/<something> of its MCP server, or
own/<something>, which the agent brings itself. BEFORE gets the space just before
the call."
  (ensure-fixture-names)
  (setf *looked* 0)
  (with-space-root (root)
    (let* ((space nil)
           (name (unique "probe-space"))
           (domain-name (unique "probe"))
           (own (loop for name in '("own/permitted" "own/asked" "own/forbidden" "stray")
                      collect (agent:make-function-tool
                               :name name :description "Look"
                               :handler (lambda (&rest arguments)
                                          (declare (ignore arguments))
                                          (incf *looked*)
                                          "seen"))))
           (backend (probe-backend tool-name
                                     :before (lambda ()
                                               (when before (funcall before space)))))
           (domain (demiurge:make-expert-domain
                    :name domain-name
                    :catalogue (probe-catalogue)
                    :ks-set (list (demiurge:make-agent-ks
                                   :name 'prober
                                   :mcp-peer (probe-peer)
                                   :agent (agent:make-ai-agent :name "prober"
                                                               :backend backend
                                                               :tools own))))))
      (with-registered-domain (domain)
        (setf space
              (space:load-space
               (make-space-dir root name
                               (concatenate 'string (header name) (members) (sections)
                                            (lines "[[tool]]" "catalogue = \"probe\"" ""
                                                   "[[tool]]" "catalogue = \"own\"" ""
                                                   "[[tool]]" "catalogue = \"peer\"" "")
                                            (expert-entry "worker" "agent"
                                                          (format nil "bundle = \"~a@1\"" domain-name)
                                                          "roles = [\"agent\"]")
                                            (policy-key))
                               "rules/space.policy" *probe-policy*)))
        (space:open-space space)
        (unwind-protect (funcall function space)
          (space:close-space space))))))

(deftest an-expert-s-tool-call-waits-for-a-person
  (loop for (tool answer expected) in '(("probe/look" :approve 1) ("probe/look" :deny 0)
                                        ("peer/asked" :approve 1) ("peer/asked" :deny 0))
        do (testing (format nil "~a ~(~a~)" tool answer)
             (call-with-probe-expert
              tool
              (lambda (s)
                (space:space-write s "owner" :prompt "look")
                (let* ((run (in-thread (lambda () (space:run-space s :timeout 30))))
                       (approval (open-approval s)))
                  (ok (equal (list "worker" "call" tool)
                             (list (getf approval :member) (getf approval :action)
                                   (getf approval :resource))))
                  (ok (search "car" (getf approval :arguments)))
                  (ok (zerop *looked*) "not before the answer")
                  (space:answer-approval s "owner" (getf approval :id) answer)
                  (funcall run)
                  (ok (= expected *looked*))
                  (ok (null (space:space-approvals s "owner"))
                      "one question for one call")
                  (when (string= "probe/look" tool)
                    (ok (= expected (length (space:space-tool-calls s :author "worker")))
                        "the call that ran is on record"))
                  (ok (equal "done" (space:space-read s "owner" :result)))))))))

(deftest the-tools-of-an-mcp-server-pass-the-gate
  (loop for (tool expected) in '(("peer/permitted" 1) ("peer/forbidden" 0))
        do (testing tool
             (call-with-probe-expert
              tool
              (lambda (s)
                (space:space-write s "owner" :prompt "look")
                (space:run-space s :timeout 30)
                (ok (= expected *looked*)))))))

(deftest a-tool-call-can-wait-for-a-person
  "SPACE-CALL-TOOL: the tool runs once, an ask raised by the tool itself is not
covered by the approval, and without WAIT-FOR-APPROVAL an ask is a refusal."
  (call-with-probe-expert
   "probe/look"
   (lambda (s)
     (flet ((call (arguments &rest options)
              (apply #'space:space-call-tool s "worker" "probe/look" arguments
                     (lambda (id) (declare (ignore id)) (incf *looked*))
                     options)))
       (ok (signals (call '(:n 1)) 'space:space-approval-required))
       (let ((result (in-thread (lambda () (values (call '(:n 1) :wait-for-approval t))))))
         (space:answer-approval s "owner" (getf (open-approval s) :id) :approve)
         (ok (eql 1 (funcall result))))
       (ok (signals (call '(:n 1)) 'space:space-approval-required)
           "the same call again is another request")
       (ok (= 1 *looked* (length (space:space-tool-calls s))))
       (let ((runs 0))
         (let ((result (in-thread
                        (lambda ()
                          (space:space-call-tool
                           s "worker" "probe/look" '(:n 2)
                           (lambda (id)
                             (declare (ignore id))
                             (incf runs)
                             (space:require-space-permission s "worker" :call "own/asked"))
                           :wait-for-approval t)))))
           (space:answer-approval s "owner" (getf (open-approval s) :id) :approve)
           (ok (typep (funcall result) 'space:space-approval-required))
           (ok (= 1 runs))))))))

(deftest an-expert-s-tool-call-is-checked-when-it-is-made
  "The tool was offered; before the model calls it, a policy forbids it."
  (dolist (tool '("probe/look" "own/permitted" "peer/permitted"))
    (testing tool
      (call-with-probe-expert
       tool
       (lambda (s)
         (space:space-write s "owner" :prompt "look")
         (space:run-space s :timeout 30)
         (ok (zerop *looked*))
         (ok (null (space:space-approvals s "owner")) "and nobody is asked"))
       :before (lambda (space)
                 (space:accept-policy
                  space (policy:parse-policy
                         '(defpolicy "no-calls" ()
                           (forbid :id "no-calls" :action "call")
                           (default (permit :id "rest"))))))))))

(deftest the-tools-an-agent-brings-itself-pass-the-gate
  "A permit runs the call. An ask refuses it: the gate has no arguments to show."
  (loop for (tool expected) in '(("own/permitted" 1) ("own/asked" 0)
                                 ("own/forbidden" 0) ("stray" 0))
        do (testing tool
             (call-with-probe-expert
              tool
              (lambda (s)
                (space:space-write s "owner" :prompt "look")
                (space:run-space s :timeout 30)
                (ok (= expected *looked*)))))))

(deftest a-catalogue-tool-gets-the-arguments-the-model-sent
  "A model sends the text of a JSON object (#39)."
  (let ((answer nil)
        (called nil))
    (flet ((model (backend turns &key &allow-other-keys)
             (declare (ignore backend))
             (llm:make-llm-response
              :parts (if called
                         (progn
                           (setf answer
                                 (loop for turn in turns
                                       append (loop for part in (llm:llm-turn-parts turn)
                                                    when (typep part 'llm:llm-tool-result-part)
                                                      collect (llm:llm-tool-result-part-content part))))
                           (list (llm:make-llm-text-part :text "done")))
                         (progn
                           (setf called t)
                           (list (llm:make-llm-tool-call-part
                                  :id "call-1" :name "probe/look"
                                  :arguments "{\"query\": \"car\"}")))))))
      (demiurge:run-expert
       (demiurge:make-expert-domain
        :name (unique "arguments")
        :catalogue (probe-catalogue)
        :ks-set (list (demiurge:make-agent-ks
                       :name 'asker
                       :agent (agent:make-ai-agent
                               :name "asker"
                               :backend (llm:make-mock-llm-backend :handler #'model)))))
       :trigger '(:prompt "look")))
    (ok (equal '("seen car") answer))))
