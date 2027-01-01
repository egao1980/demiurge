(in-package #:demiurge/space/tests)

(defun s4-space (root)
  (ensure-fixture-names)
  (let ((name (unique "harness")))
    (space:load-space
     (make-space-dir root name
                     (concatenate 'string (header name) (members)
                                  (lines "[[member]]" "name = \"outside\""
                                         "kind = \"harness\"" "roles = [\"agent\"]")
                                  (sections) (tools)
                                  (lines "[[tool]]" "catalogue = \"fs\""
                                         "[[tool]]" "catalogue = \"terminal\"")
                                  (policy-key))
                     "rules/space.policy" *operator-policy*))))

(deftest s4-native-turn
  (with-space-root (root)
    (let* ((s (s4-space root))
           (record (list nil))
           (agent (agent:make-ai-agent :name "probe" :backend (recording-backend record)))
           (ks (demiurge:make-agent-ks :name 'probe :agent agent))
           (events nil)
           (telemetry-protocol:*telemetry-backend*
             (telemetry-protocol:make-recording-telemetry-backend)))
      (space:open-space s)
      (ok (eq :harness (space:member-kind (space:find-member s "outside"))))
      (ok (null (space:space-running-experts s)))
      (let* ((native (demiurge:agent-ks-harness ks))
             (result (demiurge:run-harness-turn
                      native s "outside" (list :prompt "hi" :agent agent)
                      :on-event (lambda (event) (push event events)))))
        (ok (typep native 'demiurge:native-harness))
        (ok (equal "done" (getf result :text)))
        (ok (agent:agent-run-p (getf result :run)))
        (ok (member :usage result))
        (ok (member :tool-calls result))
        (ok events)
        (ng (demiurge:interrupt-harness-turn native "absent"))
        (ok (find "demiurge.harness.turn"
                  (telemetry-protocol:recorded-spans telemetry-protocol:*telemetry-backend*)
                  :key #'telemetry-protocol:telemetry-span-name :test #'equal))))))

(deftest s4-delegation-only-narrows
  (with-space-root (root)
    (let* ((s (s4-space root))
           (record (list nil))
           (agent (agent:make-ai-agent :name "probe" :backend (recording-backend record)))
           (tools (loop for name in '("lisp-dev/lookup-symbol" "lisp-dev/search-corpus")
                        collect (agent:make-function-tool :name name :handler #'identity))))
      (space:open-space s)
      (dolist (member '("claude-win" "guest"))
        (space:with-space-member (s member)
          (demiurge:run-harness-turn
           (make-instance 'demiurge:native-harness) s "owner"
           (list :prompt "hi" :agent agent :tools tools))))
      (ok (equal '(nil ("lisp-dev/lookup-symbol")) (car record))))))

(defmethod demiurge:run-harness-turn ((h (eql :s4-probe)) space expert request &key on-event)
  (declare (ignore space on-event))
  (list :text (format nil "~A/~A/~A" expert (getf request :prompt) (getf request :context))
        :tool-calls nil :usage nil))

(deftest s4-ks-projects-and-journals
  (with-space-root (root)
    (let* ((record (list nil))
           (name (unique "projector"))
           (ks (demiurge:make-agent-ks
                :name 'projector :harness :s4-probe
                :agent (agent:make-ai-agent :name "unused" :backend (recording-backend record))
                :projection '(:sections (:secrets/k :best :plan) :query "alpha" :budget 5))))
      (with-registered-domain ((demiurge:make-expert-domain :name name :ks-set (list ks)))
        (let ((s (agent-space root name)))
          (space:open-space s)
          (space:space-write s "owner" :secrets/k "secret alpha")
          (space:space-write s "owner" :best "skip")
          (space:space-write s "owner" :plan "alpha beta")
          (space:space-write s "owner" :prompt "go")
          (space:run-space s :timeout 30)
          (ok (equal "worker/go/alpha" (space:space-read s "owner" :result)))
          (ok (null (car record)))
          (space:space-write s "owner" :plan "changed")
          (space:close-space s)
          (space:open-space s)
          (let ((turns (demiurge:harness-turns s)))
            (ok (= 1 (length turns)))
            (ok (equal "worker" (getf (first turns) :expert)))
            (ok (equal "alpha" (getf (first turns) :context)))
            (ok (equal "go" (getf (first turns) :prompt)))))))))

(defclass s4-child (acp-protocol:acp-agent)
  ((answers :initform nil :accessor s4-answers)))

(defmethod acp-protocol:acp-initialize ((child s4-child) request)
  (acp-protocol:make-acp 'acp-protocol:initialize-response
                         :agent-capabilities (acp-protocol:make-acp 'acp-protocol:agent-capabilities)))

(defmethod acp-protocol:acp-new-session ((child s4-child) request)
  (acp-protocol:make-acp 'acp-protocol:new-session-response :session-id "s4"))

(defmethod acp-protocol:acp-prompt ((child s4-child) request)
  (let ((client acp-protocol:*acp-remote*)
        (sid (acp-protocol:session-id request)))
    (flet ((ask (id name)
             (acp-protocol:acp-ask-permission
              client sid
              (acp-protocol:make-acp 'acp-protocol:tool-call-update
                                     :tool-call-id id :title name)
              (loop for kind in '("allow_once" "reject_once")
                    collect (acp-protocol:make-acp 'acp-protocol:permission-option
                                                   :option-id kind :kind kind :name kind)))))
      (setf (s4-answers child)
            (list (ask "one" "fs/read_text_file")
                  (ask "two" "fs/write_text_file"))))
    (let ((text (acp-protocol:content
                 (acp-protocol:acp-read-text-file
                  client (acp-protocol:make-acp 'acp-protocol:read-text-file-request
                                                :session-id sid :path "/virtual/s4"))))
          (id (acp-protocol:terminal-id
               (acp-protocol:acp-create-terminal
                client (acp-protocol:make-acp 'acp-protocol:create-terminal-request
                                              :session-id sid :command "virtual-s4")))))
      (dolist (chunk (list text id))
        (acp-protocol:acp-send-update
         client sid
         (acp-protocol:make-acp 'acp-protocol:update-agent-message-chunk
                                :content (acp-protocol:make-acp 'acp-protocol:text-content
                                                               :text chunk)))))
    (acp-protocol:make-acp 'acp-protocol:prompt-response :stop-reason "end_turn")))

(deftest s4-acp-turn
  (with-space-root (root)
    (let* ((s (s4-space root))
           (child (make-instance 's4-child))
           (events nil)
           (tools (list (agent:make-function-tool
                         :name "fs/read_text_file"
                         :handler (lambda (args)
                                    (when (equal "/virtual/s4" (gethash "path" args)) "paper")))
                        (agent:make-function-tool
                         :name "terminal/create"
                         :handler (lambda (args)
                                    (when (equal "virtual-s4" (gethash "command" args)) "tty"))))))
      (space:open-space s)
      (let* ((h (make-instance 'demiurge:acp-harness :agent child))
             (result (demiurge:run-harness-turn
                      h s "owner" (list :prompt "go" :tools tools)
                      :on-event (lambda (event) (push event events)))))
        (ok (member :interrupt (demiurge:harness-capabilities h)))
        (ok (equal '(:allow-once :reject-once) (s4-answers child)))
        (ok (equal "papertty" (getf result :text)))
        (ok (>= (length events) 2))
        (ok (= 1 (length (demiurge:harness-turns s))))))))

(deftest s4-default-ks-records-a-turn
  (with-space-root (root)
    (let ((record (list nil)) (name (unique "native")))
      (with-registered-domain ((make-recording-domain name record))
        (let ((s (agent-space root name)))
          (space:open-space s)
          (space:space-write s "owner" :prompt "hi")
          (space:run-space s :timeout 30)
          (ok (equal "done" (space:space-read s "owner" :result)))
          (ok (= 1 (length (demiurge:harness-turns s)))))))))
