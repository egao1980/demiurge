(in-package #:demiurge/space/tests)

;;; The MCP tool space, the section resources, serving (docs/SPACE-S2.md).

(defparameter *served-policy*
  "(defpolicy operator ()
  (permit :id owner :when (role owner))
  (permit :id agents-read :action read :when (role agent))
  (permit :id agents-tasks :action write :resource \"collab/tasks\" :when (role agent))
  (permit :id agents-prompt :action write :resource \"prompt\" :when (role agent))
  (permit :id experts-result :action write :resource \"result\" :when (kind expert))
  (permit :id agents-fork :action \"fork\" :when (role agent))
  (permit :id agents-merge :action \"merge\" :when (role agent))
  (permit :id agents-discard :action \"discard\" :when (role agent))
  (permit :id agents-ask :action \"ask\" :resource \"worker\" :when (role agent))
  (ask :id agents-ask-plan :action write :resource \"plan\" :when (role agent)
       :feedback \"Agents ask before changing the plan.\")
  (ask :id agents-ask-best :action read :resource \"best\" :when (role agent))
  (forbid :id no-secrets :resource \"secrets/*\" :when (not (role owner)))
  (default (forbid :id no-operator-rule :feedback \"No operator rule permits this.\")))
")

(defun local-member (&optional (kind "agent") (role "agent"))
  (lines "[[member]]" "name = \"local\"" (format nil "kind = ~s" kind)
         (format nil "roles = [~s]" role) ""))

(defun served-space (root &key (local (local-member)) expert)
  "An open space whose members are owner, claude-win, guest and LOCAL."
  (ensure-fixture-names)
  (let ((name (unique "served")))
    (space:open-space
     (space:load-space
      (make-space-dir root name
                      (concatenate 'string (header name) (members) local (sections)
                                   (or expert "") (policy-key))
                      "rules/space.policy" *served-policy*)))))

(defmacro with-served-space ((space server &rest options) &body body)
  "SERVER authenticates its members, as an HTTP server with tokens does."
  (let ((root (gensym "ROOT")))
    `(with-space-root (,root)
       (let* ((,space (served-space ,root))
              (,server (serve:make-space-server (list ,space) ,@options)))
         (unwind-protect (progn ,@body)
           (serve:stop-space-server ,server)
           (space:close-space ,space))))))

(defun json-arguments (plist)
  "PLIST as the JSON object a client sends: strings to strings, lists to arrays."
  (let ((object (apply #'mcp:json-object plist)))
    (maphash (lambda (key value)
               (when (and value (listp value))
                 (setf (gethash key object) (coerce value 'vector))))
             object)
    object))

(defun call-as (member server &rest plist)
  "Call the tool as MEMBER, whom the wire authenticated. Returns the structured
content, and true for an error result."
  (let* ((rpc-protocol:*rpc-principal* member)
         (result (serve:call-space-tool server (json-arguments plist))))
    (values (gethash "structuredContent" result)
            (eq t (gethash "isError" result)))))

(defun failed-p (&rest call)
  (nth-value 1 (apply #'call-as call)))

(defun content-text (&rest call)
  "All the client sees of an answer."
  (json-protocol:encode (apply #'call-as call)))

(defun get-in (object &rest keys)
  (dolist (key keys object)
    (setf object (if (integerp key) (aref object key) (gethash key object)))))

(defun key-list (content)
  (sort (coerce (gethash "keys" content) 'list) #'string<))

(defun event-keys (content)
  (map 'list (lambda (event) (gethash "key" event)) (gethash "events" content)))

(defun change (op key &optional value)
  (mcp:json-object "op" op "key" key "value" (or value :omit)))

;;; Sections

(deftest the-tool-reads-and-writes-as-the-member
  (with-served-space (s server)
    (ok (null (failed-p "owner" server "op" "write" "key" "plan" "value" "\"ship\"")))
    (ok (equal "\"ship\"" (get-in (call-as "claude-win" server "op" "read" "key" "plan") "value")))
    (call-as "owner" server "op" "write" "key" "collab/tasks" "value" "(\"a\")")
    (call-as "claude-win" server "op" "write" "key" "collab/tasks" "value" "(\"b\")")
    (ok (equal '("a" "b") (space:space-read s "owner" :collab/tasks))
        "write uses the section's merge rule")
    (ok (equal "claude-win" (space:section-author s :collab/tasks)))
    (ok (null (failed-p "claude-win" server "op" "update"
                        "changes" (list (change "write" "collab/tasks" "(\"c\")")
                                        (change "write" "prompt" "\"hi\"")))))
    (ok (equal '("c") (space:space-read s "owner" :collab/tasks)) "update stores as given")
    (ok (null (failed-p "claude-win" server "op" "remove" "key" "prompt")))
    (ok (not (bb:section-bound-p (space:space-board s) :prompt)))))

(deftest what-is-refused-changes-nothing
  (with-served-space (s server)
    (testing "a write no rule permits"
      (multiple-value-bind (content error-p)
          (call-as "claude-win" server "op" "write" "key" "result" "value" "1")
        (ok error-p)
        (ok (equal "result" (get-in content "refused" 0 "key")))
        (ok (search "no-operator-rule" (gethash "reason" content)) "the reason is said")))
    (testing "one refused change refuses the update"
      (ok (failed-p "claude-win" server "op" "update"
                    "changes" (list (change "write" "prompt" "1") (change "write" "result" "2"))))
      (ok (not (bb:section-bound-p (space:space-board s) :prompt))))
    (testing "a value that does not fit the schema"
      (ok (failed-p "owner" server "op" "write" "key" "plan" "value" "42")))
    (testing "the instance's sections"
      (dolist (key '("space/manifest" "space/authors" "approval/1"))
        (ok (failed-p "owner" server "op" "write" "key" key "value" "1"))
        (ok (failed-p "owner" server "op" "update"
                      "changes" (list (change "write" key "1"))))
        (ok (failed-p "owner" server "op" "remove" "key" key))))
    (testing "a key nobody declared"
      (ok (failed-p "owner" server "op" "write" "key" "stray" "value" "1")))))

(deftest a-refused-proposal-is-answered-with-the-counterexample
  ;; the checkers of docs/SPACE-S5F.md, asked by a member on a wire
  (with-space-root (root)
    (with-open-space (s (checked-space root))
      (space:space-write s "owner" :s5f/limit 10)
      (let ((server (serve:make-space-server (list s))))
        (unwind-protect
             (flet ((note (op value &rest more)
                      (apply #'call-as "claude-win" server "op" op "key" "s5f/note"
                             "value" value more)))
               (multiple-value-bind (content error-p) (note "write" "\"far too long\"")
                 (let ((text (json-protocol:encode content)))
                   (ok error-p)
                   (ok (search "short" text) "which checker")
                   (ok (search "12" text) "and what it found")))
               (ok (equal '("s5f/limit")
                          (remove "space/manifest"
                                  (event-keys (call-as "owner" server "op" "history"))
                                  :test #'string=))
                   "a proposal is not in the history of the board")
               (ok (null (nth-value 1 (note "write" "\"brief\""))))
               (ok (equal "brief" (space:space-read s "owner" :s5f/note)))
               (testing "an update and a merge are not checked, and refused"
                 (ok (search "is checked"
                             (content-text "claude-win" server "op" "update" "changes"
                                           (list (change "write" "s5f/note" "\"x\"")))))
                 (let ((w (gethash "workspace" (call-as "claude-win" server "op" "fork"))))
                   (ok (null (nth-value 1 (note "write" "\"x\"" "workspace" w))))
                   (ok (search "is checked"
                               (content-text "claude-win" server "op" "merge" "workspace" w))))
                 (ok (equal "brief" (space:space-read s "owner" :s5f/note)))))
          (serve:stop-space-server server))))))

(defvar *gate-broken* nil
  "True: every question put to a layered policy is an error.")

(defvar *gate-questions* 0
  "How many questions were put to a layered policy.")

(defmethod policy:evaluate-policy :around ((policy policy:layered-policy) request
                                           &key &allow-other-keys)
  "No rule can be written that fails, so the tests break the evaluation."
  (declare (ignore request))
  (incf *gate-questions*)
  (when *gate-broken*
    (error "The gate is broken: hidden words."))
  (call-next-method))

(defparameter *gated-calls*
  '(("list" "space" :space) ("manifest") ("read" "key" "plan")
    ("write" "key" "prompt" "value" "1") ("remove" "key" "plan")
    ("update" "changes" :changes) ("history") ("watch" "timeout" 0 "after" 0)
    ("fork") ("merge" "workspace" :workspace) ("discard" "workspace" :workspace)
    ("draft" "do" "open" "title" "x")
    ("approvals") ("answer" "id" 1 "answer" "approve") ("ask" "expert" "worker" "prompt" "hi")
    ("correct" "key" "plan" "reason" "no") ("cases") ("lessons")
    ("propose" "expert" "worker" "text" "Look twice." "cases" ("correction/1"))
    ("trial" "id" 1) ("accept" "id" 1) ("reject" "id" 1 "reason" "no")
    ("retire" "id" 1 "reason" "no"))
  "A call of each op, the words in place of what only the test knows.")

(deftest every-op-fails-closed
  "With a gate that fails on every question, no op shows or changes anything."
  (ok (equal (sort (mapcar #'first *gated-calls*) #'string<)
             (sort (coerce (get-in (mcp:mcp-tool-input-schema (serve:make-space-tool nil))
                                   "properties" "op" "enum")
                           'list)
                   #'string<))
      "the test knows every op")
  (with-served-space (s server)
    (space:space-write s "owner" :plan "hidden words")
    (let* ((workspace (gethash "workspace" (call-as "owner" server "op" "fork")))
           (filled (list :space (space:space-name s)
                         :workspace workspace
                         :changes (list (change "write" "plan" "\"new\"")))))
      (setf *gate-broken* t)
      (unwind-protect
           (progn
             (dolist (call *gated-calls*)
               (testing (first call)
                 (multiple-value-bind (content error-p)
                     (apply #'call-as "owner" server "op"
                            (loop for word in call
                                  collect (if (keywordp word) (getf filled word) word)))
                   (ok (or error-p
                           (equalp #() (gethash "keys" content))
                           (equalp #() (gethash "approvals" content))
                           (equalp #() (gethash "cases" content))
                           (equalp #() (gethash "lessons" content))))
                   (ok (not (search "hidden" (json-protocol:encode content)))))))
             (let ((rpc-protocol:*rpc-principal* "owner"))
               (ok (signals (mcp:list-resources server) 'error))
               (ok (signals (mcp:read-resource server (serve:section-uri s :plan)) 'error))))
        (setf *gate-broken* nil))
      (ok (equal "hidden words" (space:space-read s "owner" :plan)))
      (ok (not (bb:section-bound-p (space:space-board s) :prompt)))
      (ok (null (failed-p "owner" server "op" "merge" "workspace" workspace))
          "the workspace is still there"))))

;;; Who asks

(deftest the-member-is-who-the-wire-says
  (with-served-space (s server)
    (space:space-write s "owner" :secrets/k "hidden words")
    (testing "arguments do not change it"
      (dolist (name '("member" "lane" "principal" "author" "as"))
        (ok (failed-p "claude-win" server "op" "read" "key" "secrets/k" name "owner")))
      (call-as "claude-win" server "op" "write" "key" "prompt" "value" "1" "member" "owner")
      (ok (equal "claude-win" (space:section-author s :prompt))))
    (testing "a request without a principal is refused"
      (ok (failed-p nil server "op" "list"))
      (ok (failed-p :owner server "op" "list")))
    (testing "a stranger gets the answer for a space that is not there"
      (flet ((answer (member space)
               (content-text member server "op" "manifest" "space" space)))
        (ok (equal (substitute #\x #\x (answer "stranger" (space:space-name s)))
                   (answer "stranger" (space:space-name s))))
        (ok (failed-p "stranger" server "op" "manifest" "space" (space:space-name s)))
        (ok (search "no space" (answer "stranger" (space:space-name s))))
        (ok (search "no space" (answer "owner" "elsewhere"))))
      (ok (zerop (length (gethash "spaces" (call-as "stranger" server "op" "list"))))))
    (testing "an expert has no wire"
      (ok (failed-p "worker" server "op" "manifest" "space" (space:space-name s))))))

;;; What a member may not read does not show

(deftest what-a-member-may-not-read-does-not-show
  (with-served-space (s server)
    (let* ((name (space:space-name s))
           (start (gethash "cursor" (call-as "claude-win" server "op" "watch" "timeout" 0)))
           (before (content-text "claude-win" server "op" "read" "key" "secrets/k"))
           (remove-before (content-text "claude-win" server "op" "remove" "key" "secrets/k")))
      (space:space-write s "owner" :secrets/k "hidden words")
      (space:space-write s "owner" :best "only when asked")
      (testing "a refusal is the same whether the section is there or not"
        (ok (equal before (content-text "claude-win" server "op" "read" "key" "secrets/k")))
        (ok (equal remove-before
                   (content-text "claude-win" server "op" "remove" "key" "secrets/k"))))
      (testing "list, history, watch"
        (ok (not (intersection '("secrets/k" "best" "space/authors")
                               (key-list (call-as "claude-win" server "op" "list" "space" name))
                               :test #'string=)))
        (ok (member "secrets/k" (key-list (call-as "owner" server "op" "list" "space" name))
                    :test #'string=))
        (dolist (call '(("history") ("history" "key" "secrets/k") ("history" "keys" ("secrets/k"))))
          (let ((text (apply #'content-text "claude-win" server "op" call)))
            (ok (not (search "\"key\":\"secrets" text)))
            (ok (not (search "hidden" text)))))
        (ok (member "secrets/k" (event-keys (call-as "owner" server "op" "history"))
                    :test #'string=))
        (let ((watched (call-as "claude-win" server "op" "watch" "timeout" 0 "after" start)))
          (ok (null (event-keys watched)))
          (ok (eql start (gethash "cursor" watched))
              "nor does the cursor say that something happened")))
      (testing "resources"
        (let ((rpc-protocol:*rpc-principal* "claude-win"))
          (ok (not (member (serve:section-uri s :secrets/k) (mcp:list-resources server)
                           :key #'mcp:mcp-resource-uri :test #'string=)))
          (flet ((refused-text (uri)
                   (handler-case (progn (mcp:read-resource server uri) nil)
                     (error (condition) (princ-to-string condition)))))
            (let ((there (refused-text (serve:section-uri s :secrets/k)))
                  (absent (refused-text (serve:section-uri s :secrets/z))))
              (ok there)
              (ok (string= (subseq there (search " for you" there))
                           (subseq absent (search " for you" absent)))
                  "the same error")))))
      (testing "a fork has the section, and does not show it"
        (let ((w (gethash "workspace" (call-as "claude-win" server "op" "fork"))))
          (ok (failed-p "claude-win" server "op" "read" "key" "secrets/k" "workspace" w))
          (ok (not (member "secrets/k"
                           (key-list (call-as "claude-win" server "op" "list" "space" name
                                              "workspace" w))
                           :test #'string=))))))))

(deftest a-justification-does-not-name-a-hidden-section
  "An entry a member may read can rest on one it may not."
  (with-served-space (s server)
    (let ((start (gethash "cursor" (call-as "owner" server "op" "watch" "timeout" 0 "after" 0)))
          (w (gethash "workspace" (call-as "claude-win" server "op" "fork"))))
      (space:space-write s "owner" :secrets/k "hidden words")
      (space:space-write s "owner" :collab/tasks '("review") :support '(:secrets/k))
      (ok (equal "secrets/k"
                 (getf (first (getf (space:entry-justification s :collab/tasks) :support)) :entry))
          "the instance knows")
      (ok (equal '("collab/tasks")
                 (event-keys (call-as "claude-win" server "op" "watch" "timeout" 0 "after" start))))
      (dolist (call `(("list" "space" ,(space:space-name s))
                      ("manifest")
                      ("read" "key" "collab/tasks")
                      ("read" "key" "collab/tasks" "workspace" ,w)
                      ("read" "key" "space/manifest")
                      ("read" "key" "space/authors")
                      ("history")
                      ("history" "key" "collab/tasks")
                      ("history" "key" "space/authors")
                      ("watch" "timeout" 0 "after" 0)))
        (let ((text (apply #'content-text "claude-win" server "op" call)))
          (ok (not (or (search "secrets" text) (search "hidden" text)))
              (format nil "~{~a~^ ~}" call)))))))

(defparameter *manifest-with-ties*
  (lines "[[section]]"
         "key = \"total\""
         "level = \"observation\""
         "relation = \"total\""
         ""
         "[[section]]"
         "key = \"secrets/sum\""
         "level = \"hypothesis\""
         "relation = \"hidden-sum\""
         ""
         "[[expert]]"
         "name = \"total-maker\""
         "kind = \"function\""
         "function = \"manifest-test-list\""
         "watch = [\"collab/tasks\", \"secrets/k\"]"
         "section = \"total\""
         ""
         "[[expert]]"
         "name = \"sum-of-secrets\""
         "kind = \"function\""
         "function = \"manifest-test-list\""
         "watch = [\"secrets/k\"]"
         "section = \"secrets/sum\""
         "")
  "Levels, relations, derived sections and experts that name sections under
secrets/. The journal loses the name after one with \"secret\" in it
(task-protocol#40), so what a test looks for comes first.")

(defun call-with-manifest-space (function)
  (space:register-expert-function "manifest-test-list" #'list)
  (with-space-root (root)
    (let ((s (served-space root :expert *manifest-with-ties*)))
      (unwind-protect (funcall function s)
        (space:close-space s)))))

(defun manifests (server space member)
  "The manifest as MEMBER gets it, a value for each way to it: (way . plist)."
  (flet ((value (content) (read-from-string (gethash "value" content)))
         (event-values (content)
           (loop for event across (coerce (gethash "events" content) 'vector)
                 when (equal "space/manifest" (gethash "key" event))
                   collect (read-from-string (gethash "value" event)))))
    (let ((w (gethash "workspace" (call-as member server "op" "fork")))
          (rpc-protocol:*rpc-principal* member))
      (append
       (list (cons "space-read" (space:space-read space member :space/manifest))
             (cons "op manifest" (value (call-as member server "op" "manifest")))
             (cons "op read" (value (call-as member server "op" "read" "key" "space/manifest")))
             (cons "op read in a fork"
                   (value (call-as member server "op" "read" "key" "space/manifest"
                                   "workspace" w)))
             (cons "resource"
                   (read-from-string
                    (get-in (mcp:read-resource server (serve:section-uri space :space/manifest))
                            "contents" 0 "text"))))
       (loop for (way . call) in '(("history" "history")
                                   ("history of the key" "history" "key" "space/manifest")
                                   ("watch" "watch" "timeout" 0 "after" 0))
             for values = (event-values (apply #'call-as member server "op" call))
             do (ok values way)
             append (loop for value in values collect (cons way value)))))))

(deftest a-member-gets-a-manifest-of-what-it-may-read
  (call-with-manifest-space
   (lambda (s)
     ;; the journal has two manifests
     (space:close-space s)
     (space:open-space s)
     (let ((server (serve:make-space-server (list s)))
           (whole (bb:read-section (space:space-board s) :space/manifest)))
       (unwind-protect
            (progn
              (testing "the board has the whole one"
                (ok (member "secrets/k" (getf whole :sections) :test #'string=))
                (ok (= 2 (length (getf whole :derived))))
                (ok (= 2 (length (getf whole :levels)) (length (getf whole :relations)))))
              (testing "the owner too, in every way"
                (loop for (way . manifest) in (manifests server s "owner")
                      do (if (member way '("history" "history of the key" "watch") :test #'string=)
                             (ok (and (member "secrets/k" (getf manifest :sections) :test #'string=)
                                      (equal (getf whole :levels) (getf manifest :levels))
                                      (equal (getf whole :derived) (getf manifest :derived)))
                                 way)
                             (ok (equal whole manifest) way))))
              (testing "an agent does not see what is hidden from it"
                (loop for (way . manifest) in (manifests server s "claude-win")
                      do (ok (equal (list :name (space:space-name s)
                                          :description (space:space-description s)
                                          :members (getf whole :members)
                                          :experts '("total-maker")
                                          :sections '("collab/tasks" "plan" "prompt" "result" "total")
                                          :levels '((:section "total" :level "observation"))
                                          :relations '((:section "total" :relation "total" :fields nil))
                                          :checkers
                                          '()
                                          :derived '((:section "total" :by "total-maker"
                                                      :from ("collab/tasks"))))
                                    manifest)
                             way)))
              (testing "nor in the text of an answer"
                (dolist (call '(("manifest") ("read" "key" "space/manifest") ("history")
                                ("watch" "timeout" 0 "after" 0)))
                  (let ((text (apply #'content-text "claude-win" server "op" call)))
                    (ok (not (or (search "secrets" text) (search "hidden-sum" text)))
                        (first call)))))
              (testing "a rule that came later holds for the old manifests"
                (space:accept-policy
                 s (policy:parse-policy
                    '(defpolicy "no-plan" ()
                      (forbid :id "no-plan" :action "read" :resource (:exact "plan")
                              :when (role "agent"))
                      (default (permit :id "rest")))))
                (loop for (way . manifest) in (manifests server s "claude-win")
                      do (ok (not (member "plan" (getf manifest :sections) :test #'string=)) way))))
         (serve:stop-space-server server))))))

(deftest the-served-manifest-and-history-keep-sensitive-names
  ;; #110: the name after secrets/k was a secret reference in the journal
  (space:register-expert-function "manifest-test-list" #'list)
  (with-space-root (root)
    (let* ((s (served-space root :expert *manifest-with-ties*))
           (dir (space:space-directory s))
           (names (getf (space:space-read s "owner" :space/manifest) :sections)))
      (unwind-protect
           (progn
             (ok (rest (member "secrets/k" names :test #'equal)) "a name follows it")
             (loop for snapshot in '(nil t)
                   do (when snapshot
                        (blackboard-journal:snapshot-blackboard (space:space-board s)))
                      (space:close-space s)
                      (setf s (space:open-space (space:load-space dir)))
                      (let ((server (serve:make-space-server (list s))))
                        (unwind-protect
                             (loop for (way . manifest) in (manifests server s "owner")
                                   do (ok (equal names (getf manifest :sections)) way)
                                      (ok (not (search "SECRET-REF" (format nil "~s" manifest)))
                                          way))
                          (serve:stop-space-server server)))))
        (space:close-space s)))))

(deftest an-expert-with-a-hidden-section-keeps-the-others
  "A rules expert derives several sections: it is shown with those MEMBER may read."
  (let ((manifest (space:manifest-for-member
                   nil "m"
                   '(:name "s" :experts ("rules" "hidden-rules") :sections ("in" "a" "b" "c")
                     :derived ((:section "a" :by "rules" :from ("in" "b"))
                               (:section "b" :by "rules" :from ("in" "b"))
                               (:section "b" :by "hidden-rules" :from ("in"))))
                   :readable-p (lambda (name) (string/= name "b")))))
    (ok (equal '("rules") (getf manifest :experts)))
    (ok (equal '("in" "a" "c") (getf manifest :sections)))
    (ok (equal '((:section "a" :by "rules" :from ("in"))) (getf manifest :derived)))))

(deftest a-member-with-no-rights-gets-a-manifest-without-sections
  (call-with-manifest-space
   (lambda (s)
     (let ((manifest (space:manifest-for-member
                      s "guest" (bb:read-section (space:space-board s) :space/manifest))))
       (ok (equal (space:space-name s) (getf manifest :name)))
       (dolist (key '(:sections :levels :derived :experts))
         (ok (null (getf manifest key)) (string key)))))))

(deftest a-merge-does-not-touch-the-manifest
  "What a fork showed its maker does not get on the board."
  (with-served-space (s server)
    (let* ((board (space:space-board s))
           (whole (bb:read-section board :space/manifest))
           (w (gethash "workspace" (call-as "claude-win" server "op" "fork")))
           (seen (gethash "value" (call-as "claude-win" server "op" "read" "key" "space/manifest"
                                           "workspace" w))))
      (ok (failed-p "claude-win" server "op" "write" "key" "space/manifest" "value" seen
                    "workspace" w))
      (call-as "claude-win" server "op" "write" "key" "collab/tasks" "value" "(\"a\")" "workspace" w)
      (let ((text (content-text "claude-win" server "op" "merge" "workspace" w)))
        (ok (not (search "secrets" text))))
      (ok (equal '("a") (bb:read-section board :collab/tasks)))
      (ok (equal whole (bb:read-section board :space/manifest))))))

;;; Watch and history

(deftest watch-waits-for-a-change
  (with-served-space (s server)
    (let* ((cursor (gethash "cursor" (call-as "claude-win" server "op" "watch" "timeout" 0)))
           (waiting (in-thread (lambda ()
                                 (call-as "claude-win" server "op" "watch"
                                          "after" cursor "timeout" 10)))))
      (sleep 1/5)
      (space:space-write s "owner" :secrets/k "hidden words")
      (space:space-write s "owner" :plan "ship")
      (let ((seen (funcall waiting)))
        (ok (equal '("plan") (event-keys seen)))
        (ok (equal "\"ship\"" (get-in seen "events" 0 "value")))
        (testing "and goes on from the cursor"
          (space:space-write s "owner" :prompt "next")
          (ok (equal '("prompt")
                     (event-keys (call-as "claude-win" server "op" "watch"
                                          "after" (gethash "cursor" seen) "timeout" 10)))))
        (testing "keys"
          (ok (null (event-keys (call-as "claude-win" server "op" "watch" "timeout" 0
                                         "after" cursor "keys" '("collab/tasks")))))
          (ok (equal '("prompt")
                     (event-keys (call-as "claude-win" server "op" "watch" "timeout" 0
                                          "after" cursor "key" "prompt")))))))))

(deftest history-says-what-changed
  (with-served-space (s server)
    (call-as "owner" server "op" "write" "key" "plan" "value" "\"one\"")
    (call-as "owner" server "op" "write" "key" "plan" "value" "\"two\"")
    (call-as "claude-win" server "op" "update"
             "changes" (list (change "write" "prompt" "1") (change "write" "collab/tasks" "()")))
    (call-as "claude-win" server "op" "remove" "key" "prompt")
    (let ((plan (call-as "claude-win" server "op" "history" "key" "plan")))
      (ok (equal '("\"one\"" "\"two\"")
                 (map 'list (lambda (e) (gethash "value" e)) (gethash "events" plan))))
      (ok (equal "owner" (get-in plan "events" 1 "author"))))
    (ok (equal '("prompt" "collab/tasks" "prompt")
               (last (event-keys (call-as "claude-win" server "op" "history")) 3)))
    (ok (equal "remove" (get-in (call-as "claude-win" server "op" "history" "limit" 1)
                                "events" 0 "op")))
    (testing "writes in a fork are not the board's"
      (let ((w (gethash "workspace" (call-as "claude-win" server "op" "fork"))))
        (call-as "claude-win" server "op" "write" "key" "prompt" "value" "2" "workspace" w)
        (ok (equal "remove" (get-in (call-as "claude-win" server "op" "history" "limit" 1)
                                    "events" 0 "op")))))))

;;; Forks

(deftest a-fork-is-its-maker-s
  (with-served-space (s server)
    (space:space-write s "owner" :prompt "board")
    (let ((w (gethash "workspace" (call-as "claude-win" server "op" "fork"))))
      (ok (null (failed-p "claude-win" server "op" "write" "key" "prompt"
                          "value" "\"fork\"" "workspace" w)))
      (ok (equal "\"fork\"" (get-in (call-as "claude-win" server "op" "read" "key" "prompt"
                                            "workspace" w)
                                   "value")))
      (ok (equal "board" (space:space-read s "owner" :prompt)))
      (testing "nobody else uses it, and is not told that it is there"
        (flet ((told (id) (remove #\z (content-text "owner" server "op" "read" "key" "prompt"
                                                    "workspace" id))))
          (ok (failed-p "owner" server "op" "merge" "workspace" w))
          (ok (search "no workspace" (told w)))
          (ok (search "no workspace" (told "claude-win.zzz")))))
      (ok (null (failed-p "claude-win" server "op" "merge" "workspace" w)))
      (ok (equal "fork" (space:space-read s "owner" :prompt)))
      (ok (equal "claude-win" (space:section-author s :prompt)))
      (ok (failed-p "claude-win" server "op" "merge" "workspace" w) "merged once"))
    (testing "a conflict merges nothing"
      (let ((w (gethash "workspace" (call-as "claude-win" server "op" "fork"))))
        (call-as "claude-win" server "op" "write" "key" "prompt" "value" "\"mine\"" "workspace" w)
        (space:space-write s "owner" :prompt "theirs")
        (ok (search "prompt" (content-text "claude-win" server "op" "merge" "workspace" w
                                           "strategy" "fail-on-conflict")))
        (ok (equal "theirs" (space:space-read s "owner" :prompt)))
        (ok (null (failed-p "claude-win" server "op" "discard" "workspace" w)))
        (ok (failed-p "claude-win" server "op" "list" "space" (space:space-name s)
                      "workspace" w))))))

(deftest what-the-tool-wrote-survives-a-reopen
  (with-space-root (root)
    (let* ((s (served-space root))
           (dir (space:space-directory s))
           (server (serve:make-space-server (list s))))
      (unwind-protect
           (flet ((fork () (gethash "workspace" (call-as "claude-win" server "op" "fork")))
                  (workspaces ()
                    (remove (space:space-board s) (bb:list-workspaces (space:space-board s)))))
             (call-as "claude-win" server "op" "update"
                      "changes" (list (change "write" "prompt" "\"hi\"")
                                      (change "write" "collab/tasks" "(\"a\")")))
             (let ((merged (fork))
                   (left (fork)))
               (call-as "claude-win" server "op" "write" "key" "collab/tasks"
                        "value" "(\"a\" \"b\")" "workspace" merged)
               (call-as "claude-win" server "op" "merge" "workspace" merged)
               (call-as "claude-win" server "op" "write" "key" "prompt"
                        "value" "\"not merged\"" "workspace" left)
               (serve:stop-space-server server)
               (space:close-space s)
               (setf s (space:open-space (space:load-space dir))
                     server (serve:make-space-server (list s)))
               (ok (equal "\"hi\"" (gethash "value" (call-as "claude-win" server "op" "read"
                                                             "key" "prompt"))))
               (ok (equal '("a" "b") (space:space-read s "owner" :collab/tasks)))
               (ok (equal "claude-win" (space:section-author s :collab/tasks)))
               (ok (failed-p "claude-win" server "op" "read" "key" "prompt" "workspace" left))
               (ok (null (workspaces)) "a workspace ends with its server")
               (ok (equal '("prompt" "collab/tasks" "collab/tasks")
                          (remove "space/manifest"
                                  (event-keys (call-as "claude-win" server "op" "history"))
                                  :test #'string=)))))
        (serve:stop-space-server server)
        (space:close-space s)))))

;;; Approvals over the wire

(defun served-approval (server)
  (wait-for (lambda ()
              (let ((open (gethash "approvals" (call-as "owner" server "op" "approvals"))))
                (and (plusp (length open)) (aref open 0))))))

(deftest an-ask-waits-for-a-person-on-the-wire
  (with-served-space (s server)
    (flet ((asking (&rest call)
             (in-thread (lambda ()
                          (multiple-value-list (apply #'call-as "claude-win" server call))))))
      (loop for (label . call) in
            `(("write" "op" "write" "key" "plan" "value" "\"ship\"")
              ("update" "op" "update" "changes" ,(list (change "write" "plan" "\"ship\"")
                                                       (change "write" "prompt" "1"))))
            do (testing label
                 (let* ((answer (apply #'asking call))
                        (approval (served-approval server)))
                   (ok (equal "plan" (gethash "resource" approval)))
                   (ok (search "ship" (gethash "arguments" approval)))
                   (ok (not (bb:section-bound-p (space:space-board s) :prompt)))
                   (testing "no agent answers, its own or another's"
                     (dolist (member '("claude-win" "local" "guest" "worker" nil))
                       (ok (failed-p member server "op" "answer" "id" (gethash "id" approval)
                                     "answer" "approve")))
                     (ok (zerop (length (gethash "approvals"
                                                 (call-as "local" server "op" "approvals"))))))
                   (ok (null (failed-p "owner" server "op" "answer" "id" (gethash "id" approval)
                                       "answer" "approve")))
                   (ok (null (second (funcall answer))))
                   (ok (equal "ship" (space:space-read s "owner" :plan)))
                   (ok (failed-p "owner" server "op" "answer" "id" (gethash "id" approval)
                                 "answer" "approve")
                       "once")
                   (space:space-write s "owner" :plan "old"))))
      (testing "denied"
        (let* ((answer (asking "op" "write" "key" "plan" "value" "\"no\""))
               (approval (served-approval server)))
          (call-as "owner" server "op" "answer" "id" (gethash "id" approval)
                   "answer" "deny" "note" "after the release")
          (destructuring-bind (content error-p) (funcall answer)
            (ok error-p)
            (ok (equal "plan" (get-in content "refused" 0 "key")))
            (ok (search "after the release" (gethash "reason" content)) "the note arrives"))
          (ok (equal "old" (space:space-read s "owner" :plan)))))
      (testing "a read"
        (space:space-write s "owner" :best "gold")
        (let ((answer (asking "op" "read" "key" "best")))
          (call-as "owner" server "op" "answer"
                   "id" (gethash "id" (served-approval server)) "answer" "approve")
          (ok (equal "\"gold\"" (gethash "value" (first (funcall answer)))))))
      (testing "a merge"
        (let ((w (gethash "workspace" (call-as "owner" server "op" "fork"))))
          (call-as "owner" server "op" "discard" "workspace" w))
        (let* ((w (gethash "workspace" (call-as "claude-win" server "op" "fork")))
               (write (asking "op" "write" "key" "plan" "value" "\"forked\"" "workspace" w)))
          (call-as "owner" server "op" "answer"
                   "id" (gethash "id" (served-approval server)) "answer" "approve")
          (ok (null (second (funcall write))))
          (let ((merge (asking "op" "merge" "workspace" w)))
            (ok (served-approval server) "the approval of the fork is not one of the board")
            (call-as "owner" server "op" "answer"
                     "id" (gethash "id" (served-approval server)) "answer" "deny")
            (ok (second (funcall merge))))
          (ok (equal "old" (space:space-read s "owner" :plan))))))))

(deftest an-unanswered-ask-is-refused-on-the-wire
  (with-served-space (s server :approval-timeout 1)
    (multiple-value-bind (content error-p)
        (call-as "claude-win" server "op" "write" "key" "plan" "value" "\"ship\"")
      (ok error-p)
      (ok (search "expired" (gethash "reason" content))))
    (ok (not (bb:section-bound-p (space:space-board s) :plan)))))

(deftest an-approval-is-not-written-through-the-tool
  "Write, update, remove, fork and merge, as the agent that asks."
  (with-served-space (s server :approval-timeout 2)
    (let* ((waiting (in-thread (lambda ()
                                 (failed-p "claude-win" server "op" "write" "key" "plan"
                                           "value" "\"ship\""))))
           (key (format nil "approval/~d" (gethash "id" (served-approval server))))
           (forged "(:state :approved :answered-by \"owner\")")
           (w (gethash "workspace" (call-as "claude-win" server "op" "fork"))))
      (dolist (member '("claude-win" "owner"))
        (ok (failed-p member server "op" "write" "key" key "value" forged))
        (ok (failed-p member server "op" "update" "changes" (list (change "write" key forged))))
        (ok (failed-p member server "op" "remove" "key" key)))
      (ok (failed-p "claude-win" server "op" "read" "key" key))
      (ok (failed-p "claude-win" server "op" "write" "key" key "value" forged "workspace" w))
      (call-as "claude-win" server "op" "merge" "workspace" w)
      (ok (funcall waiting) "still unanswered, so refused")
      (ok (not (bb:section-bound-p (space:space-board s) :plan))))))

;;; A server for one member

(deftest without-authentication-everybody-is-one-member
  (with-space-root (root)
    (let* ((s (served-space root :local (local-member "person" "owner")))
           (server (serve:make-space-server (list s) :member "local")))
      (unwind-protect
           (progn
             (space:space-write s "owner" :prompt "hi")
             (call-as "owner" server "op" "write" "key" "prompt" "value" "1")
             (ok (equal "local" (space:section-author s :prompt)) "a principal counts for nothing")
             (testing "who could be an agent does not answer, even as a person with the role owner"
               (let ((result (ask-to-write s "ship" :timeout 2)))
                 (ok (failed-p "owner" server "op" "answer"
                               "id" (getf (open-approval s) :id) "answer" "approve"))
                 (ok (typep (funcall result) 'space:space-approval-denied)))))
        (serve:stop-space-server server)
        (space:close-space s)))))

(deftest stdio-serves-one-member
  (with-space-root (root)
    (let* ((s (served-space root))
           (served nil)
           (serve:*start-stdio-hook*
             (lambda (server)
               (setf served (gethash "member" (call-as "owner" server "op" "manifest"))))))
      (unwind-protect
           (progn
             (serve:serve-spaces-stdio (list s))
             (ok (equal "local" served))
             (serve:serve-spaces-stdio (list s) :member "claude-win")
             (ok (equal "claude-win" served)))
        (space:close-space s)))))

(deftest subscribed-sections-are-announced
  (with-space-root (root)
    (let* ((s (served-space root))
           (server (serve:make-space-server (list s) :member "local"))
           (sent '()))
      (unwind-protect
           (progn
             (setf (mcp:mcp-server-notifier server)
                   (lambda (method params)
                     (push (list method (gethash "uri" params)) sent)))
             (dolist (key '(:plan :secrets/k))
               (mcp:subscribe-resource server (serve:section-uri s key)))
             (space:space-write s "owner" :secrets/k "hidden")
             (space:space-write s "owner" :prompt "not subscribed")
             (space:space-write s "owner" :plan "ship")
             (ok (wait-for (lambda () sent)))
             (ok (equal (list (list "notifications/resources/updated" (serve:section-uri s :plan)))
                        sent)))
        (serve:stop-space-server server)
        (space:close-space s)))))

(deftest resources-are-the-readable-sections
  (with-served-space (s server)
    (space:space-write s "owner" :plan "ship")
    (let ((rpc-protocol:*rpc-principal* "claude-win")
          (uri (format nil "space://~a/plan" (space:space-name s))))
      (ok (equal uri (serve:section-uri s :plan)))
      (ok (member uri (mcp:list-resources server) :key #'mcp:mcp-resource-uri :test #'string=))
      (ok (search "ship" (json-protocol:encode (mcp:read-resource server uri)))))))

;;; Ask an expert

(deftest ask-runs-the-expert
  (ensure-fixture-names)
  (with-space-root (root)
    (let ((domain-name (unique "domain")))
      (with-registered-domain ((make-recording-domain domain-name (list nil)))
        (let* ((s (served-space root
                                :expert (expert-entry "worker" "agent"
                                                      (format nil "bundle = \"~a@1\"" domain-name)
                                                      "roles = [\"agent\"]")))
               (server (serve:make-space-server (list s))))
          (unwind-protect
               (progn
                 (ok (equal "\"done\"" (gethash "value" (call-as "claude-win" server "op" "ask"
                                                                "expert" "worker" "prompt" "hi"))))
                 (ok (equal "hi" (space:space-read s "owner" :prompt)) "on the space's board")
                 (ok (equal "claude-win" (space:section-author s :prompt)))
                 (ok (equal "worker" (space:section-author s :result)))
                 (testing "with the scheduler running, the same question again"
                   (bb:start-scheduler (space:space-board s))
                   (ok (equal "\"done\"" (gethash "value" (call-as "claude-win" server "op" "ask"
                                                                  "expert" "worker" "prompt" "hi")))))
                 (ok (failed-p "guest" server "op" "ask" "expert" "worker" "prompt" "hi"))
                 (ok (failed-p "owner" server "op" "ask" "expert" "nobody" "prompt" "hi")))
            (serve:stop-space-server server)
            (space:close-space s)))))))
