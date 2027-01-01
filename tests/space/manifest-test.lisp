(in-package #:demiurge/space/tests)

;;; The manifest: checked plain data. Every key has a reader; an unknown key
;;; is an error.

(defun full-manifest (name)
  "Every key of the S1 manifest, once."
  (lines "[space]"
         (format nil "name = ~s" name)
         "description = \"Work on the cl-stack repositories\""
         ""
         "[[member]]"
         "name = \"owner\""
         "kind = \"person\""
         "roles = [\"owner\"]"
         ""
         "[[member]]"
         "name = \"claude-win\""
         "kind = \"harness\""
         "roles = [\"agent\", \"reviewer\"]"
         "harness = \"claude-code\""
         ""
         "[[section]]"
         "key = \"collab/tasks\""
         "schema = \"s1-string-list\""
         "merge = \"union\""
         "relation = \"task\""
         ""
         "[[section]]"
         "key = \"plan\""
         "relation = \"plan\""
         ""
         "[[section]]"
         "key = \"todo\""
         "relation = \"todo\""
         ""
         "[[expert]]"
         "name = \"triage\""
         "kind = \"rules\""
         "rules = \"rules/triage.dl\""
         "watch = [\"collab/tasks\", \"plan\"]"
         "sections = [\"todo\"]"
         "roles = [\"agent\"]"
         ""
         "[[expert]]"
         "name = \"cl-dev\""
         "kind = \"agent\""
         "bundle = \"cl-dev-expert@0.4\""
         "harness = \"native\""
         ""
         "[[harness]]"
         "name = \"native\""
         "kind = \"ai-agent\""
         ""
         "[[harness]]"
         "name = \"claude-code\""
         "kind = \"acp\""
         "command = [\"claude\", \"--acp\"]"
         ""
         "[[tool]]"
         "catalogue = \"collab\""
         ""
         "[[tool]]"
         "catalogue = \"lisp\""
         "grants = [\"read\", \"compile\"]"
         ""
         "[[app]]"
         "name = \"console\""
         "program = \"demiurge/console\""
         ""
         "[policy]"
         "rules = \"rules/space.policy\""))

(defun load-full (root name)
  (ensure-fixture-names)
  (let ((dir (make-space-dir root name (full-manifest name)
                             "rules/space.policy" *operator-policy*
                             "rules/triage.dl" "(rule (:todo ?task) :- (:task ?task))")))
    (values (space:load-space dir) dir)))

(deftest load-space-reads-the-space-table
  (with-space-root (root)
    (let ((name (unique "full")))
      (multiple-value-bind (s dir) (load-full root name)
        (ok (typep s 'space:space))
        (ok (equal name (space:space-name s)))
        (ok (equal "Work on the cl-stack repositories" (space:space-description s)))
        (ok (uiop:pathname-equal dir (space:space-directory s)))
        (ok (not (space:space-anonymous-p s)))
        (ok (not (space:space-open-p s)) "loading does not open")
        (ok (equal "rules/space.policy" (space:space-policy-rules s)))))))

(deftest load-space-takes-the-manifest-file-too
  (with-space-root (root)
    (let ((name (unique "file")))
      (multiple-value-bind (s dir) (load-full root name)
        (declare (ignore s))
        (let ((again (space:load-space (merge-pathnames "space.toml" dir))))
          (ok (equal name (space:space-name again)))
          (ok (uiop:pathname-equal dir (space:space-directory again))))))))

(deftest every-member-key-has-a-reader
  (with-space-root (root)
    (let* ((s (load-full root (unique "members")))
           (members (space:space-members s)))
      (ok (equal '("owner" "claude-win") (mapcar #'space:member-name members)))
      (ok (every (lambda (m) (typep m 'space:space-member)) members))
      (ok (equal '(:person :harness) (mapcar #'space:member-kind members)))
      (ok (equal '(("owner") ("agent" "reviewer"))
                 (mapcar #'space:member-roles members)))
      (ok (equal '(nil "claude-code") (mapcar #'space:member-harness members)))
      (ok (eq (second members) (space:find-member s "claude-win")))
      (ok (null (space:find-member s "nobody"))))))

(deftest every-section-key-has-a-reader
  (with-space-root (root)
    (let* ((s (load-full root (unique "sections")))
           (sections (space:space-sections s)))
      (ok (equal '(:collab/tasks :plan :todo) (mapcar #'space:section-key sections))
          "a key is a keyword; the namespace is the part before the first /")
      (ok (equal '("s1-string-list" "any" "any") (mapcar #'space:section-schema sections))
          "the schema defaults to any")
      (ok (equal '("union" "overwrite" "overwrite") (mapcar #'space:section-merge sections))
          "the merge rule defaults to overwrite")
      (ok (eq (first sections) (space:find-section s :collab/tasks)))
      (ok (null (space:find-section s :scratch))))))

(deftest every-expert-key-has-a-reader
  (with-space-root (root)
    (let* ((s (load-full root (unique "experts")))
           (experts (space:space-experts s)))
      (ok (equal '("triage" "cl-dev") (mapcar #'space:expert-entry-name experts)))
      (ok (equal '(:rules :agent) (mapcar #'space:expert-entry-kind experts)))
      (ok (equal '("rules/triage.dl" nil) (mapcar #'space:expert-entry-rules experts)))
      (ok (equal '((:collab/tasks :plan) nil)
                 (mapcar #'space:expert-entry-watch experts)))
      (ok (equal '(("agent") nil) (mapcar #'space:expert-entry-roles experts)))
      (ok (equal '(nil "cl-dev-expert@0.4")
                 (mapcar #'space:expert-entry-bundle experts)))
      (ok (equal '(nil "native") (mapcar #'space:expert-entry-harness experts))))))

(deftest an-expert-is-a-member-of-kind-expert
  (with-space-root (root)
    (let* ((s (load-full root (unique "expert-member")))
           (m (space:find-member s "triage")))
      (ok (typep m 'space:space-member))
      (ok (eq :expert (space:member-kind m)))
      (ok (equal '("agent") (space:member-roles m)))
      (ok (equal '("owner" "claude-win") (mapcar #'space:member-name (space:space-members s)))
          "SPACE-MEMBERS lists the [[member]] entries only"))))

(deftest harness-tool-and-app-keys-have-readers
  (with-space-root (root)
    (let ((s (load-full root (unique "rest"))))
      (let ((harnesses (space:space-harnesses s)))
        (ok (equal '("native" "claude-code")
                   (mapcar #'space:harness-entry-name harnesses)))
        (ok (equal '(:ai-agent :acp) (mapcar #'space:harness-entry-kind harnesses)))
        (ok (equal '(nil ("claude" "--acp"))
                   (mapcar #'space:harness-entry-command harnesses))))
      (let ((tools (space:space-tools s)))
        (ok (equal '("collab" "lisp") (mapcar #'space:tool-entry-catalogue tools)))
        (ok (equal '(:all ("read" "compile")) (mapcar #'space:tool-entry-grants tools))
            "no grants key: every operation of the catalogue, :ALL"))
      (let ((apps (space:space-apps s)))
        (ok (equal '("console") (mapcar #'space:app-entry-name apps)))
        (ok (equal '("demiurge/console") (mapcar #'space:app-entry-program apps)))))))

(deftest a-minimal-manifest-loads
  (with-space-root (root)
    (let* ((name (unique "minimal"))
           (s (space:load-space (make-space-dir root name (header name)))))
      (ok (equal name (space:space-name s)))
      (ok (null (space:space-members s)))
      (ok (null (space:space-sections s)))
      (ok (null (space:space-experts s)))
      (ok (null (space:space-harnesses s)))
      (ok (null (space:space-tools s)))
      (ok (null (space:space-apps s)))
      (ok (null (space:space-policy-rules s))))))

;;; Errors

(defun unknown-key-report (dir)
  "Load DIR with a handler that continues past unknown keys. Returns the
space and, per unknown key, (name section valid-keys continue-restart-p)."
  (let ((seen '()))
    (values (handler-bind ((space:unknown-space-manifest-key
                             (lambda (c)
                               (push (list (space:unknown-space-manifest-key-name c)
                                           (space:unknown-space-manifest-key-section c)
                                           (space:unknown-space-manifest-key-valid-keys c)
                                           (and (find-restart 'continue c) t))
                                     seen)
                               (continue c))))
              (space:load-space dir))
            (nreverse seen))))

(deftest an-unknown-key-is-an-error
  (with-space-root (root)
    (let* ((name (unique "unknown-key"))
           (dir (make-space-dir root name
                                (concatenate 'string
                                             (header name)
                                             (lines "[[member]]"
                                                    "name = \"owner\""
                                                    "kind = \"person\""
                                                    "colour = \"blue\"")))))
      (ok (signals (space:load-space dir) 'space:unknown-space-manifest-key))
      (ok (signals (space:load-space dir) 'space:space-manifest-error)
          "an unknown key is a manifest error")
      (ok (signals (space:load-space dir) 'space:space-error))
      (multiple-value-bind (s seen) (unknown-key-report dir)
        (ok (= 1 (length seen)))
        (destructuring-bind (key section valid restart-p) (first seen)
          (ok (equal "colour" key))
          (ok (equal "member" section))
          (ok (equal '("harness" "kind" "name" "roles")
                     (sort (copy-list valid) #'string<)))
          (ok restart-p "CONTINUE is offered"))
        (ok (equal '("owner") (mapcar #'space:member-name (space:space-members s)))
            "CONTINUE drops the key and goes on")))))

(deftest an-unknown-table-is-an-error
  (with-space-root (root)
    (let* ((name (unique "unknown-table"))
           (dir (make-space-dir root name
                                (concatenate 'string
                                             (header name)
                                             (lines "[serve]" "port = 8080")))))
      (ok (signals (space:load-space dir) 'space:unknown-space-manifest-key))
      (multiple-value-bind (s seen) (unknown-key-report dir)
        (ok (equal name (space:space-name s)))
        (ok (equal "serve" (first (first seen))))
        (ok (member "section" (third (first seen)) :test #'equal)
            "the valid top-level keys are listed")))))

(defun bad-manifest-p (root &rest body-lines)
  "Does a manifest made of a header and BODY-LINES signal SPACE-MANIFEST-ERROR
(and not the unknown-key kind)?"
  (ensure-fixture-names)
  (let* ((name (unique "bad"))
         (dir (make-space-dir root name
                              (concatenate 'string (header name)
                                           (apply #'lines body-lines)))))
    (handler-case (progn (space:load-space dir) nil)
      (space:unknown-space-manifest-key () nil)
      (space:space-manifest-error (c)
        (and (space:space-manifest-error-path c) t)))))

(deftest a-manifest-that-does-not-check-is-refused
  (with-space-root (root)
    (ok (bad-manifest-p root "[[member]]" "kind = \"person\"")
        "a member needs a name")
    (ok (bad-manifest-p root "[[member]]" "name = \"x\"" "kind = \"robot\"")
        "member kinds: person, agent, harness, service")
    (ok (bad-manifest-p root "[[member]]" "name = \"x\"" "kind = \"person\"" "roles = \"owner\"")
        "roles is a list of strings")
    (ok (bad-manifest-p root
                        "[[member]]" "name = \"x\"" "kind = \"person\""
                        "[[member]]" "name = \"x\"" "kind = \"agent\"")
        "member names are unique")
    (ok (bad-manifest-p root
                        "[[member]]" "name = \"x\"" "kind = \"person\""
                        "[[expert]]" "name = \"x\"" "kind = \"agent\"")
        "an expert is a member: its name is not a member's")
    (ok (bad-manifest-p root
                        "[[member]]" "name = \"x\"" "kind = \"harness\"" "harness = \"nowhere\"")
        "a harness reference names a [[harness]] entry")
    (ok (bad-manifest-p root "[[section]]" "key = \"plan\"" "schema = \"s1-no-such-schema\"")
        "a schema name is registered")
    (ok (bad-manifest-p root "[[section]]" "key = \"plan\"" "merge = \"s1-no-such-rule\"")
        "a merge rule is registered")
    (ok (bad-manifest-p root "[[section]]" "key = \"space/agenda\"")
        "the space/ namespace is the instance's own")
    (ok (bad-manifest-p root "[policy]" "rules = \"rules/absent.policy\"")
        "the operator rules file exists")))

(deftest a-manifest-without-a-space-name-is-refused
  (with-space-root (root)
    (let ((dir (make-space-dir root (unique "nameless")
                               (lines "[space]" "description = \"no name\""))))
      (ok (signals (space:load-space dir) 'space:space-manifest-error)))))

(deftest a-directory-without-a-manifest-is-refused
  (with-space-root (root)
    (ok (signals (space:load-space (merge-pathnames "nothing-here/" root))
                 'space:space-manifest-error))))

(deftest operator-rules-must-fail-closed
  "The operator policy decides every request: a file with no default for
every action is refused."
  (with-space-root (root)
    (let* ((name (unique "no-default"))
           (dir (make-space-dir root name
                                (concatenate 'string (header name) (policy-key))
                                "rules/space.policy"
                                "(defpolicy operator () (permit :id owner :when (role owner)))")))
      (ok (signals (space:load-space dir) 'space:space-manifest-error)))))
