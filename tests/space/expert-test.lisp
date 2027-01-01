(in-package #:demiurge/space/tests)

;;; Experts in a space. The space knows an expert through START-EXPERT and
;;; STOP-EXPERT, specialised on the entry's kind; the core supplies :AGENT.

(defvar *probe-log* '()
  "What the :S1-PROBE expert kind of these tests was asked to do, newest first.")

(defmethod space:start-expert (space expert (kind (eql :s1-probe)))
  (push (list :start (space:space-name space) (space:expert-entry-name expert))
        *probe-log*))

(defmethod space:stop-expert (space expert (kind (eql :s1-probe)))
  (push (list :stop (space:space-name space) (space:expert-entry-name expert))
        *probe-log*))

(defun expert-entry (name kind &rest more-lines)
  (apply #'lines "[[expert]]"
         (format nil "name = ~s" name)
         (format nil "kind = ~s" kind)
         (append more-lines (list ""))))

(defun probe-log (name)
  "The log entries of the space NAME, oldest first, without the name."
  (loop for (what space expert) in (reverse *probe-log*)
        when (equal space name)
          collect (list what expert)))

(deftest open-starts-the-experts-and-close-stops-them
  (with-space-root (root)
    (let* ((name (unique "probe"))
           (s (space:load-space
               (make-space-dir root name
                               (concatenate 'string (header name) (members)
                                            (expert-entry "probe-a" "s1-probe")
                                            (expert-entry "probe-b" "s1-probe"))))))
      (ok (equal '(:s1-probe :s1-probe)
                 (mapcar #'space:expert-entry-kind (space:space-experts s))))
      (ok (null (probe-log name)) "loading starts nothing")
      (ok (null (space:space-running-experts s)))
      (space:open-space s)
      (ok (equal '((:start "probe-a") (:start "probe-b")) (probe-log name))
          "in manifest order")
      (ok (equal '("probe-a" "probe-b") (space:space-running-experts s)))
      (space:open-space s)
      (ok (= 2 (length (probe-log name))) "an open space is not started twice")
      (space:close-space s)
      (ok (null (space:space-running-experts s)))
      (ok (equal '((:stop "probe-a") (:stop "probe-b"))
                 (sort (subseq (probe-log name) 2) #'string< :key #'second))
          "each started expert is stopped once")
      (space:close-space s)
      (ok (= 4 (length (probe-log name)))))))

(defun open-skipping (space)
  "Open SPACE, skipping experts of unknown kinds. Returns what was skipped:
(kind expert-name) each."
  (let ((skipped '()))
    (handler-bind ((space:unknown-expert-kind
                     (lambda (c)
                       (push (list (space:unknown-expert-kind-kind c)
                                   (space:expert-entry-name
                                    (space:unknown-expert-kind-expert c)))
                             skipped)
                       (invoke-restart (find-restart 'space:skip-expert c)))))
      (space:open-space space))
    (nreverse skipped)))

(deftest an-expert-kind-nobody-supplies-is-an-error
  (with-space-root (root)
    (let* ((name (unique "kinds"))
           (s (space:load-space
               (make-space-dir root name
                               (concatenate 'string (header name) (members)
                                            (expert-entry "probe-a" "s1-probe")
                                            (expert-entry "oracle" "s1-no-such-kind")
                                            (expert-entry "probe-b" "s1-probe"))))))
      (ok (signals (space:open-space s) 'space:unknown-expert-kind))
      (ok (signals (space:open-space s) 'space:space-error))
      (ok (not (space:space-open-p s)) "a failed open leaves the space closed")
      (ok (null (space:space-running-experts s)))
      (ok (equal '((:s1-no-such-kind "oracle")) (open-skipping s)))
      (ok (space:space-open-p s))
      (ok (equal '("probe-a" "probe-b") (space:space-running-experts s))
          "SKIP-EXPERT opens the space without that expert"))))

;;; Kind agent: an expert-domain of the core, on the space's board

(defun recording-backend (record)
  "A scripted model. Each call pushes the names of the tools it was offered
onto (CAR RECORD) and answers with the echo of the last user text."
  (llm:make-mock-llm-backend
   :handler (lambda (backend turns &key tools &allow-other-keys)
              (declare (ignore backend turns))
              (push (sort (mapcar #'llm:llm-tool-name tools) #'string<)
                    (car record))
              (llm:make-llm-response
               :parts (list (llm:make-llm-text-part :text "done"))))))

(defun make-recording-domain (name record)
  "An expert-domain NAME with the cl-dev catalogue (lisp-dev/lookup-symbol,
search-corpus, run-tests) and one agent KS: :prompt -> :result."
  (demiurge:make-expert-domain
   :name name
   :catalogue (demiurge:make-cl-dev-catalogue)
   :ks-set (list (demiurge:make-agent-ks
                  :name 'recorder
                  :agent (agent:make-ai-agent
                          :name "recorder"
                          :backend (recording-backend record))))))

(defmacro with-registered-domain ((domain) &body body)
  (let ((d (gensym "DOMAIN")))
    `(let ((,d ,domain))
       (demiurge:register-expert ,d)
       (unwind-protect (progn ,@body)
         (demiurge:unregister-expert (demiurge:expert-name ,d))))))

(defun agent-space (root domain-name &key (roles "[\"agent\"]") (tools (tools)))
  "The fixture space plus one expert of kind agent, named worker, whose
bundle is DOMAIN-NAME at some version."
  (ensure-fixture-names)
  (let ((name (unique "agent-space")))
    (space:load-space
     (make-space-dir root name
                     (concatenate 'string (header name) (members) (sections) tools
                                  (expert-entry "worker" "agent"
                                                (format nil "bundle = \"~a@0.4.5\"" domain-name)
                                                (format nil "roles = ~a" roles))
                                  (policy-key))
                     "rules/space.policy" *operator-policy*))))

(deftest the-baseline-offers-the-whole-catalogue
  "Fixture check: outside a named space the recording domain is offered the
three lisp-dev tools."
  (let* ((record (list nil))
         (board (demiurge:run-expert (make-recording-domain (unique "bare-tools") record)
                                     :trigger '(:prompt "hi"))))
    (ok (equal "done" (bb:read-section board :result)))
    (ok (equal '(("lisp-dev/lookup-symbol" "lisp-dev/run-tests" "lisp-dev/search-corpus"))
               (car record)))))

(deftest an-agent-expert-works-on-the-space-s-board
  (with-space-root (root)
    (let* ((record (list nil))
           (domain-name (unique "domain")))
      (with-registered-domain ((make-recording-domain domain-name record))
        (let ((s (agent-space root domain-name)))
          (space:open-space s)
          (ok (equal '("worker") (space:space-running-experts s)))
          (ok (eq s (space:run-space s)) "nothing to do yet")
          (ok (null (car record)))
          (space:space-write s "owner" :prompt "hi")
          (ok (eq s (space:run-space s :timeout 30)))
          (ok (= 1 (length (car record))) "the expert ran once")
          (ok (equal "done" (space:space-read s "owner" :result)))
          (testing "reopening replays sections, not activations"
            (space:close-space s)
            (space:open-space s)
            (space:run-space s :timeout 30)
            (ok (= 1 (length (car record))) "the expert did not run again")
            (ok (equal "done" (space:space-read s "owner" :result)))
            (ok (equal "hi" (space:space-read s "owner" :prompt))))
          (testing "and a new prompt runs it again"
            (space:space-write s "owner" :prompt "again")
            (space:run-space s :timeout 30)
            (ok (= 2 (length (car record))))))))))

(deftest an-agent-expert-gets-the-tools-the-gate-permits
  "[[tool]] grants lookup-symbol and search-corpus; the operator rules let
an agent call lookup-symbol only."
  (with-space-root (root)
    (let* ((record (list nil))
           (domain-name (unique "domain")))
      (with-registered-domain ((make-recording-domain domain-name record))
        (let ((s (agent-space root domain-name)))
          (ok (eq :expert (space:member-kind (space:find-member s "worker"))))
          (space:open-space s)
          (space:space-write s "owner" :prompt "hi")
          (space:run-space s :timeout 30)
          (ok (equal '(("lisp-dev/lookup-symbol")) (car record))))))))

(deftest an-expert-with-the-owner-role-gets-what-tool-grants
  (with-space-root (root)
    (let* ((record (list nil))
           (domain-name (unique "domain")))
      (with-registered-domain ((make-recording-domain domain-name record))
        (let ((s (agent-space root domain-name :roles "[\"owner\"]")))
          (space:open-space s)
          (space:space-write s "owner" :prompt "hi")
          (space:run-space s :timeout 30)
          (ok (equal '(("lisp-dev/lookup-symbol" "lisp-dev/search-corpus")) (car record))
              "run-tests is not among the [[tool]] grants"))))))

(deftest an-expert-with-no-role-gets-no-tools
  (with-space-root (root)
    (let* ((record (list nil))
           (domain-name (unique "domain")))
      (with-registered-domain ((make-recording-domain domain-name record))
        (let ((s (agent-space root domain-name :roles "[]")))
          (space:open-space s)
          (space:space-write s "owner" :prompt "hi")
          (space:run-space s :timeout 30)
          (ok (equal '(nil) (car record)) "it ran, with no tools"))))))

(deftest a-space-that-grants-no-tools-gives-none
  (with-space-root (root)
    (let* ((record (list nil))
           (domain-name (unique "domain")))
      (with-registered-domain ((make-recording-domain domain-name record))
        (let ((s (agent-space root domain-name :roles "[\"owner\"]" :tools "")))
          (space:open-space s)
          (space:space-write s "owner" :prompt "hi")
          (space:run-space s :timeout 30)
          (ok (equal '(nil) (car record))
              "no [[tool]] entry: not the full catalogue, nothing"))))))

(deftest an-agent-expert-whose-domain-is-not-registered
  (with-space-root (root)
    (let ((s (agent-space root (unique "absent-domain"))))
      (ok (signals (space:open-space s) 'demiurge:unknown-expert))
      (ok (not (space:space-open-p s))))))

;;; tool-grants of an expert.toml knowledge source restrict

(defun expert-toml (name &rest ks-lines)
  "An expert.toml: one skill (something a grant can name) and one
knowledge source, with KS-LINES added to the knowledge source."
  (concatenate 'string
               (lines "[expert]"
                      (format nil "name = ~s" name)
                      "catalogue = \"cl-dev\""
                      ""
                      "[[skill]]"
                      "name = \"cite-docs\""
                      ""
                      "[[ks]]"
                      "name = \"recorder\""
                      "instructions = \"Record.\"")
               (apply #'lines ks-lines)))

(defun tools-offered-to (root toml)
  "Load the expert.toml text TOML, give its (empty) catalogue the lisp-dev
capability, run it once, and return the tool names its model was offered.
Second value: the result section."
  (let* ((record (list nil))
         (path (write-text (merge-pathnames (format nil "~a.toml" (unique "expert")) root)
                           toml))
         (domain (demiurge:load-expert-config path :llm (recording-backend record))))
    (capability-protocol:register-capability
     (demiurge:expert-catalogue domain)
     (capability-protocol:get-capability (demiurge:make-cl-dev-catalogue) :lisp-dev))
    (let ((board (demiurge:run-expert domain :trigger '(:prompt "hi"))))
      (values (first (car record)) (bb:read-section board :result)))))

(deftest expert-toml-tool-grants-restrict
  ;; An expert.toml catalogue starts empty, so a grant can name a skill
  ;; (or anything, next to an MCP URL) and no catalogue operation. The
  ;; lisp-dev capability is registered after loading: a knowledge source
  ;; with a tool-grants key gets only what its grants name.
  (with-space-root (root)
    (testing "no tool-grants key: the expert's catalogue, as before"
      (multiple-value-bind (offered result)
          (tools-offered-to root (expert-toml (unique "grants-none")))
        (ok (equal "done" result))
        (ok (equal '("lisp-dev/lookup-symbol" "lisp-dev/run-tests" "lisp-dev/search-corpus")
                   offered))))
    (testing "with the key, only what the grants name"
      (multiple-value-bind (offered result)
          (tools-offered-to root
                            (expert-toml (unique "grants-skill")
                                         "tool-grants = [\"cite-docs\"]"))
        (ok (equal "done" result))
        (ok (null offered) "no catalogue tool was granted")))
    (testing "a grant that names nothing declared is still refused"
      (ok (signals (tools-offered-to root
                                     (expert-toml (unique "grants-bad")
                                                  "tool-grants = [\"lisp-dev/no-such-op\"]"))
                   'demiurge:invalid-expert)))))

;;; RUN-EXPERT on a bare domain: an anonymous one-member space

(deftest make-anonymous-space-is-open-and-the-owner-s
  (let* ((s (space:make-anonymous-space))
         (members (space:space-members s)))
    (ok (typep s 'space:space))
    (ok (space:space-anonymous-p s))
    (ok (space:space-open-p s))
    (ok (null (space:space-directory s)) "it has no directory and no journal of its own")
    (ok (typep (space:space-board s) 'bb:blackboard))
    (ok (eq s (space:board-space (space:space-board s))))
    (ok (not (member s (space:list-spaces))) "it is not registered")
    (ok (null (space:find-space (space:space-name s))))
    (ok (= 1 (length members)))
    (ok (equal "owner" (space:member-name (first members))))
    (ok (equal '("owner") (space:member-roles (first members))))
    (testing "the owner does everything: nothing is declared, nothing is refused"
      (ok (eq :permit (effect s "owner" :write :prompt)))
      (ok (eq :permit (effect s "owner" :read :anything/at-all)))
      (ok (eq :permit (effect s "owner" :call "lisp-dev/run-tests")))
      (ok (equal "hi" (space:space-write s "owner" :prompt "hi")))
      (ok (equal "hi" (space:space-read s "owner" :prompt)))
      (ok (equal "owner" (space:section-author s :prompt))))
    (testing "and nobody else does anything"
      (ok (eq :forbid (effect s "stranger" :read :prompt)))
      (ok (eq :permit (effect s "stranger" :read :space/manifest))))
    (space:close-space s)
    (ok (not (space:space-open-p s)))))

(deftest make-anonymous-space-takes-a-board
  (let* ((board (bb:make-blackboard))
         (s (space:make-anonymous-space :board board)))
    (ok (eq board (space:space-board s)))
    (ok (eq s (space:board-space board)))
    (bb:write-section board :note 1)
    (ok (eql 1 (space:space-read s "owner" :note)))))

(deftest run-expert-on-a-bare-domain-runs-in-an-anonymous-space
  (let* ((domain (demiurge:make-echo-expert :backend (llm:make-mock-llm-backend)
                                            :name (unique "bare")))
         (board (demiurge:run-expert domain :trigger '(:prompt "hi")))
         (s (space:board-space board)))
    (ok (equal "echo: hi" (bb:read-section board :result)) "as before")
    (ok (typep s 'space:space))
    (ok (space:space-anonymous-p s))
    (ok (eq board (space:space-board s)))
    (ok (not (member s (space:list-spaces))))
    (ok (equal '(("owner")) (mapcar #'space:member-roles (space:space-members s))))
    (ok (equal "echo: hi" (space:space-read s "owner" :result)))
    (ok (eq :permit (effect s "owner" :write :prompt)))))

(deftest run-expert-keeps-the-board-it-is-given
  (let* ((domain (demiurge:make-echo-expert :backend (llm:make-mock-llm-backend)
                                            :name (unique "bare-board")))
         (mine (bb:make-blackboard))
         (board (demiurge:run-expert domain :board mine :trigger '(:prompt "yo")))
         (s (space:board-space mine)))
    (ok (eq mine board))
    (ok (equal "echo: yo" (bb:read-section mine :result)))
    (ok (and s (space:space-anonymous-p s)))
    (ok (eq mine (space:space-board s)))))
