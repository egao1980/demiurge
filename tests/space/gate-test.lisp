(in-package #:demiurge/space/tests)

;;; SPACE-REQUEST: one gate, a layered policy, fail closed. None of these
;;; tests opens the space: the gate needs the manifest only.

(deftest the-policy-has-an-instance-and-an-operator-layer
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (ok (typep (space:space-policy s) 'policy:layered-policy))
      (ok (equal '("instance" "operator")
                 (mapcar #'policy:policy-name
                         (policy:layered-policy-layers (space:space-policy s)))))
      (ok (null (space:space-accepted-policies s))))))

(deftest space-request-returns-a-decision
  (with-space-root (root)
    (let* ((s (load-fixture root))
           (d (space:space-request s "owner" :read :plan)))
      (ok (typep d 'policy:decision))
      (ok (eq :permit (policy:decision-effect d)))
      (ok (eq :permit (effect s (space:find-member s "owner") :read :plan))
          "a member object or its name")
      (ok (eq :permit (effect s "owner" "read" "plan"))
          "action and section as strings")
      (ok (eq :permit (policy:decision-effect
                       (space:space-request s "owner" :call "collab/task-take"
                                            :arguments '(:id 7))))
          "a call carries its arguments"))))

(deftest a-member-with-no-role-reads-the-manifest-and-nothing-else
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (ok (eq :permit (effect s "guest" :read :space/manifest)))
      (ok (equal '(:forbid "no-role" "instance") (decide s "guest" :read :plan)))
      (ok (eq :forbid (effect s "guest" :write :plan)))
      (ok (eq :forbid (effect s "guest" :write :member.guest/notes)))
      (ok (eq :forbid (effect s "guest" :call "collab/task-take")))
      (ok (eq :forbid (effect s "guest" :start "triage"))
          "an action no rule names is forbidden too"))))

(deftest a-name-the-manifest-does-not-know-has-no-role
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (ok (eq :permit (effect s "nobody" :read :space/manifest)))
      (ok (equal '(:forbid "no-role" "instance") (decide s "nobody" :read :plan)))
      (ok (eq :forbid (effect s "nobody" :call "collab/task-take"))))))

(deftest the-owner-is-permitted
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (ok (eq :permit (effect s "owner" :read :plan)))
      (ok (eq :permit (effect s "owner" :write :plan)))
      (ok (eq :permit (effect s "owner" :write :collab/tasks)))
      (ok (eq :permit (effect s "owner" :read :secrets/k)))
      (ok (eq :permit (effect s "owner" :read :scratch))
          "reading needs no declaration")
      (ok (eq :permit (effect s "owner" :call "lisp-dev/lookup-symbol"))))))

(deftest no-operator-rule-means-forbidden
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (ok (eq :permit (effect s "claude-win" :read :plan)))
      (ok (eq :permit (effect s "claude-win" :write :collab/tasks)))
      (ok (equal '(:forbid "no-operator-rule" "operator")
                 (decide s "claude-win" :write :result))
          "declared, and no operator rule lets an agent write it")
      (ok (equal '(:forbid "no-operator-rule" "operator")
                 (decide s "claude-win" :call "lisp-dev/search-corpus"))
          "granted by [[tool]], and no operator rule lets an agent call it")
      (ok (eq :permit (effect s "claude-win" :call "lisp-dev/lookup-symbol"))))))

(deftest an-operator-rule-forbids-with-its-name
  (with-space-root (root)
    (let* ((s (load-fixture root))
           (d (space:space-request s "claude-win" :read :secrets/k))
           (text (policy:policy-explain d)))
      (ok (eq :forbid (policy:decision-effect d)))
      (ok (equal "no-secrets" (policy:policy-rule-id (policy:decision-rule d))))
      (ok (search "no-secrets" text) "the explanation names the rule")
      (ok (search "Only the owner sees secrets." text) "and gives its feedback")
      (ok (search "operator" text) "and the layer"))))

(deftest the-instance-rules-hold-for-the-owner-too
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (ok (equal '(:forbid "instance-namespace" "instance")
                 (decide s "owner" :write :space/manifest))
          "space/ is the instance's own")
      (ok (equal '(:forbid "undeclared-section" "instance")
                 (decide s "owner" :write :scratch))
          "an undeclared section outside the writer's namespace")
      (ok (eq :permit (effect s "owner" :write :member.owner/notes))
          "undeclared, inside the writer's own namespace")
      (ok (eq :permit (effect s "claude-win" :write :member.claude-win/notes)))
      (ok (equal '(:forbid "undeclared-section" "instance")
                 (decide s "claude-win" :write :member.owner/notes))
          "an operator permit does not open another member's namespace"))))

(deftest tool-grants-restrict-the-gate
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (ok (eq :permit (effect s "owner" :call "lisp-dev/lookup-symbol")))
      (ok (eq :permit (effect s "owner" :call "lisp-dev/search-corpus")))
      (ok (equal '(:forbid "tool-not-granted" "instance")
                 (decide s "owner" :call "lisp-dev/run-tests"))
          "an operation the [[tool]] entry does not grant")
      (ok (eq :permit (effect s "owner" :call "collab/task-take"))
          "an entry without grants gives every operation of its catalogue")
      (ok (equal '(:forbid "tool-not-granted" "instance")
                 (decide s "owner" :call "shell/run"))
          "a catalogue with no [[tool]] entry"))))

(deftest a-space-without-operator-rules-is-the-owner-s
  (with-space-root (root)
    (ensure-fixture-names)
    (let* ((name (unique "no-policy"))
           (s (space:load-space
               (make-space-dir root name
                               (concatenate 'string (header name) (members)
                                            (sections) (tools))))))
      (ok (equal '("instance" "operator")
                 (mapcar #'policy:policy-name
                         (policy:layered-policy-layers (space:space-policy s))))
          "the built-in operator layer")
      (ok (eq :permit (effect s "owner" :write :plan)))
      (ok (eq :permit (effect s "owner" :call "lisp-dev/lookup-symbol")))
      (ok (eq :permit (effect s "claude-win" :read :space/manifest)))
      (ok (eq :forbid (effect s "claude-win" :read :plan))
          "a role alone permits nothing")
      (ok (eq :forbid (effect s "claude-win" :call "lisp-dev/lookup-symbol")))
      (ok (eq :forbid (effect s "guest" :read :plan))))))

(deftest an-ask-rule-asks
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (ok (equal '(:ask "agents-ask-plan" "operator")
                 (decide s "claude-win" :write :plan))))))

;;; Accepted policies: inner layers only tighten

(defun agent-policy ()
  (policy:parse-policy
   '(defpolicy "agent-a" ()
     (permit :id "let-me-in" :resource "secrets/*")
     (permit :id "my-scratch" :action "write" :resource "scratch")
     (forbid :id "plan-is-frozen" :action "write" :resource "plan"
      :feedback "The plan is frozen."))))

(deftest an-accepted-policy-only-tightens
  (with-space-root (root)
    (let ((s (load-fixture root))
          (p (agent-policy)))
      (ok (eq s (space:accept-policy s p)))
      (ok (equal (list p) (space:space-accepted-policies s)))
      (ok (equal '("instance" "operator" "agent-a")
                 (mapcar #'policy:policy-name
                         (policy:layered-policy-layers (space:space-policy s)))))
      (ok (equal '(:forbid "no-secrets" "operator")
                 (decide s "claude-win" :read :secrets/k))
          "an inner permit does not lift an operator forbid")
      (ok (equal '(:forbid "undeclared-section" "instance")
                 (decide s "owner" :write :scratch))
          "nor an instance rule")
      (ok (equal '(:forbid "plan-is-frozen" "agent-a")
                 (decide s "owner" :write :plan))
          "an inner forbid tightens, for the owner too")
      (ok (eq :permit (effect s "owner" :read :plan))
          "what it does not mention stays as it was"))))

;;; The enforcing entry point

(deftest require-space-permission-returns-the-permit
  (with-space-root (root)
    (let* ((s (load-fixture root))
           (d (space:require-space-permission s "owner" :write :plan)))
      (ok (typep d 'policy:decision))
      (ok (eq :permit (policy:decision-effect d))))))

(deftest a-refusal-is-space-forbidden-with-the-explanation
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (ok (signals (setf *sink* (space:require-space-permission
                                 s "claude-win" :read :secrets/k))
                   'space:space-forbidden))
      (ok (signals (setf *sink* (space:require-space-permission
                                 s "claude-win" :read :secrets/k))
                   'space:space-error))
      (let ((c (refusal (lambda ()
                          (space:require-space-permission
                           s "claude-win" :read :secrets/k)))))
        (ok (typep c 'space:space-forbidden))
        (ok (not (typep c 'space:space-approval-required)))
        (ok (eq s (space:space-error-space c)))
        (ok (equal "claude-win" (space:space-forbidden-member c)))
        (ok (equal "read" (space:space-forbidden-action c)))
        (ok (equal "secrets/k" (space:space-forbidden-resource c)))
        (ok (eq :forbid (policy:decision-effect (space:space-forbidden-decision c))))
        (ok (equal (policy:policy-explain (space:space-forbidden-decision c))
                   (space:space-forbidden-explanation c))
            "the explanation is POLICY-EXPLAIN's")
        (ok (search "no-secrets" (space:space-forbidden-explanation c)))
        (ok (search "no-secrets" (princ-to-string c))
            "the report shows the explanation")))))

(deftest an-ask-nobody-answers-is-a-refusal
  (with-space-root (root)
    (let* ((s (load-fixture root))
           (c (refusal (lambda ()
                         (space:require-space-permission
                          s "claude-win" :write :plan)))))
      (ok (typep c 'space:space-approval-required))
      (ok (typep c 'space:space-forbidden) "an ask is a kind of refusal")
      (ok (eq :ask (policy:decision-effect (space:space-forbidden-decision c))))
      (ok (search "agents-ask-plan" (space:space-forbidden-explanation c))))))

(deftest an-ask-can-be-approved-in-process
  (with-space-root (root)
    (let ((s (load-fixture root)))
      (multiple-value-bind (d asked)
          (call-approving (lambda ()
                            (space:require-space-permission
                             s "claude-win" :write :plan)))
        (ok (= 1 asked))
        (ok (typep d 'policy:decision))
        (ok (eq :ask (policy:decision-effect d))
            "the approved decision is returned as it was"))
      (multiple-value-bind (d asked)
          (call-approving (lambda ()
                            (space:require-space-permission s "owner" :write :plan)))
        (ok (zerop asked) "a permit asks nobody")
        (ok (eq :permit (policy:decision-effect d))))
      (ok (signals (call-approving (lambda ()
                                     (setf *sink*
                                           (space:require-space-permission
                                            s "claude-win" :read :secrets/k))))
                   'space:space-forbidden)
          "a forbid offers no approval"))))
