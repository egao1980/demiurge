(in-package #:demiurge/space/tests)

;;; Experts and lessons of a draft over the tool `space` (docs/DRAFTS.md, section 22), over HTTP
;;; with a token for each member and a scripted model. What is refused comes first.

(defparameter *worker-tokens*
  '(("token-owner" . "owner") ("token-win" . "claude-win") ("token-scribe" . "scribe")
    ("token-reader" . "reader") ("token-outsider" . "outsider"))
  "scribe may have the worker asked in a draft, claude-win may open and accept one and not
that. reader sees and works in drafts, and tries no lesson; outsider does not see a lesson.")

(defparameter *worker-tool-policy*
  (let ((head (1+ (position #\Newline *expert-draft-policy*))))
    (concatenate 'string
                 (subseq *expert-draft-policy* 0 head)
                 (lines "  (forbid :id the-worker-is-dear :action ask-model :resource (:exact \"expert/worker\") :when (role agent) :feedback \"The worker costs a lot.\")"
                        "  (forbid :id members-read-no-brief :action read :resource \"private/*\" :when (kind agent))"
                        "  (permit :id scribes-ask-the-worker :action \"ask\" :resource \"worker\" :when (role scribe))"
                        "  (permit :id agents-accept :action accept :resource \"space/draft/*\" :when (role agent))"
                        "  (permit :id readers-draft :action open :resource \"space/draft\" :when (role reader))"
                        "  (permit :id readers-work :action work :resource \"space/draft/*\" :when (role reader))"
                        "  (permit :id readers-read :action read :when (role reader))"
                        "  (permit :id readers-write :action write :resource \"prompt\" :when (role reader))"
                        "  (permit :id outsiders-draft :action open :resource \"space/draft\" :when (role outsider))")
                 (subseq *expert-draft-policy* head))))

(defun worker-service-entries ()
  (list (member-entry "reader" "agent" "reader")
        (member-entry "outsider" "agent" "outsider")
        (section-entry "private/brief")))

(defmacro with-service-of ((service space) &body body)
  `(let ((,service (serve:serve-spaces ,space :port 0 :tokens *worker-tokens*
                                              :approval-timeout 5)))
     (unwind-protect (progn ,@body)
       (serve:stop-serving-spaces ,service))))

(defmacro with-worker-service ((space service &rest options &key entries &allow-other-keys)
                               &body body)
  "A space with the agent expert worker, and its service."
  (let ((options (copy-list options)))
    (remf options :entries)
    `(with-worker-space (,space :policy *worker-tool-policy*
                         :entries (append (worker-service-entries) ,entries)
                         ,@options)
       (with-service-of (,service ,space) ,@body))))

(defun open-naming (service token &rest more)
  "The answer to TOKEN who opens a draft with MORE, such as experts. Second value: an error?"
  (apply #'draft-do service token "open" "title" "Ask it here" more))

(defun open-refused (space service token &rest more)
  "What TOKEN is told when MORE opened no draft, and no model was asked; else NIL."
  (let ((text (apply #'refused-over-http space service token
                     "op" "draft" "do" "open" "title" "Ask it here" more)))
    (and text
         (null (space:space-drafts space))
         (null *asked*)
         text)))

(defun ask-over-http (service token id prompt &optional (expert "worker"))
  (call-over-http service token "op" "ask" "draft" id "expert" expert "prompt" prompt))

(defun cost-over-http (service token id)
  "The cost of a draft as (TURNS INPUT OUTPUT UNKNOWN HIDDEN)."
  (let ((cost (gethash "cost" (draft-do service token "show" "draft" id))))
    (and cost
         (mapcar (lambda (field) (gethash field cost))
                 '("turns" "input" "output" "unknown" "hidden")))))

(defun without-name (text name)
  (let ((at (and text (search name text))))
    (if at
        (concatenate 'string (subseq text 0 at) "<name>"
                     (without-name (subseq text (+ at (length name))) name))
        text)))

(defun call-with-helper (function)
  "Call FUNCTION with the entry of an assistant, which answers when its person asks."
  (let ((house (unique "helper")))
    (with-registered-domain
        ((demiurge:make-expert-domain
          :name house
          :ks-set (list (demiurge:make-agent-ks
                         :name 'd5-helper
                         :agent (agent:make-ai-agent :name "d5-helper"
                                                     :backend (worker-backend #'last-line))))))
      (funcall function (expert-entry "helper" "assistant" (format nil "bundle = \"~a@1\"" house)
                                      "roles = [\"agent\"]")))))

;;; Who names an expert

(deftest who-may-have-no-model-asked-learns-nothing-of-the-experts
  (call-with-helper
   (lambda (helper)
     (with-worker-service (s service :entries (list helper))
       (let ((never (without-name (open-refused s service "token-win" "experts" '("nobody"))
                                  "nobody")))
         (ok never)
         ;; one with a rule of its own, one that asks no model, an assistant, a member
         (dolist (name '("worker" "triage" "helper" "claude-win"))
           (ok (equal never (without-name (open-refused s service "token-win" "experts" (list name))
                                          name))
               name)))
       (testing "beside others, in any order"
         (ok (equal (without-name (open-refused s service "token-scribe" "experts" '("worker" "triage"))
                                  "triage")
                    (without-name (open-refused s service "token-scribe" "experts" '("worker" "nobody"))
                                  "nobody"))))))))

(deftest what-cannot-be-named-over-http
  (call-with-helper
   (lambda (helper)
     (with-worker-service (s service
                             :worker-lines '("harness = \"child\"")
                             :entries (list helper
                                            (lines "[[harness]]" "name = \"child\"" "kind = \"acp\""
                                                   "command = [\"/nowhere/child\"]")))
       (loop for (name why) in '(("nobody" "no expert") ("claude-win" "no expert")
                                 ("helper" "when a person asks") ("worker" "ACP"))
             for text = (open-refused s service "token-owner" "experts" (list name))
             do (ok (and text (search why text)) name))
       (dolist (experts (list "triage" 7 '(7) (mcp:json-object "triage" t)))
         (ok (open-refused s service "token-owner" "experts" experts) (format nil "~s" experts)))
       (dolist (lessons (list "1" 1 '("1") '(1.5) '(0) '(7)))
         (ok (open-refused s service "token-owner" "lessons" lessons) (format nil "~s" lessons)))
       (testing "only open takes them"
         (draft-do service "token-owner" "open" "title" "x")
         (ok (refused-over-http s service "token-owner" "op" "draft" "do" "refresh" "draft" 1
                                                        "experts" '("triage")))
         (ok (refused-over-http s service "token-owner" "op" "draft" "do" "show" "draft" 1
                                                        "lessons" '(1))))))))

(deftest the-token-says-who-names-an-expert
  (with-worker-service (s service)
    (ok (open-refused s service "token-win" "experts" '("worker") "member" "scribe"))
    (let ((answer (open-naming service "token-scribe" "experts" '("worker"))))
      (ok (equal "scribe" (gethash "by" answer)))
      (ok (equalp #("worker") (gethash "experts" answer))))))

;;; Who names a lesson

(deftest a-lesson-is-named-by-who-may-try-it
  (with-worker-service (s service)
    (correct-verdict s "ci-7" "more-memory")
    (propose-memory s)
    (let ((there (open-refused s service "token-outsider" "lessons" '(1)))
          (never (open-refused s service "token-outsider" "lessons" '(7))))
      (ok there)
      (ok (equal (without-name never "lesson/7") (without-name there "lesson/1"))
          "who may not read it is told of it as of one that never was"))
    (let ((text (open-refused s service "token-reader" "lessons" '(1))))
      (ok (and text (search "trial" text)) "to read it is not enough"))
    (let ((answer (open-naming service "token-win" "lessons" '(1 1))))
      (ok (equalp #(1) (gethash "lessons" answer)))
      (let ((shown (draft-do service "token-reader" "show" "draft" (gethash "draft" answer))))
        (ok (equalp #(1) (gethash "lessons" shown)))
        (ok (find "verdicts" (gethash "follows" shown) :test #'equal
                                                       :key (lambda (change) (gethash "key" change)))
            "it is in force there")))
    (ok (null (verdicts s)) "and not in the space")))

;;; Ask in a draft

(deftest who-does-not-ask-in-a-draft
  (with-worker-service (s service)
    (draft-do service "token-scribe" "open" "title" "Nobody was named")
    (open-naming service "token-scribe" "experts" '("worker"))
    (flet ((refused-in (id token expert)
             (let ((text (refused-over-http s service token "op" "ask" "draft" id "expert" expert
                                                            "prompt" "go")))
               (and text (null *asked*) (without-name text expert)))))
      (let ((text (refused-in 1 "token-scribe" "worker")))
        (ok (and text (search "not-in-a-draft" text)) "an expert that was not named"))
      (ok (refused-in 2 "token-scribe" "triage") "nor is another one, in a draft with the worker")
      (ok (refused-in 2 "token-reader" "worker") "who may work in it, and not ask the worker")
      (ok (equal (refused-in 2 "token-win" "triage") (refused-in 2 "token-win" "nobody")))
      (ok (refused-in 2 "token-outsider" "worker")))))

(deftest an-expert-is-asked-in-the-draft-only
  (with-worker-service (s service)
    (let ((id (gethash "draft" (open-naming service "token-scribe" "experts" '("worker"))))
          (before (everything s)))
      (ok (equal '(0 0 0 0 nil) (cost-over-http service "token-scribe" id)))
      (ok (equal "\"answer to go\""
                 (gethash "value" (ask-over-http service "token-scribe" id "go"))))
      (ok (= 1 (length *asked*)))
      (ok (equal '(1 10 5 0 nil) (cost-over-http service "token-scribe" id)))
      (testing "the same question is asked again, as in the space, and that is in the cost"
        (ok (equal "\"answer to go\""
                   (gethash "value" (ask-over-http service "token-scribe" id "go"))))
        (ok (equal '(2 20 10 0 nil) (cost-over-http service "token-scribe" id))))
      (testing "nothing of it is in the space"
        (ok (equalp before (everything s)))
        (ok (null (demiurge:harness-turns s)))
        (ok (null (space:space-read s "owner" :result))))
      (testing "accepted, the space has the answer and asks nobody"
        (let* ((asked (length *asked*))
               (record (draft-do service "token-owner" "accept" "draft" id
                                                       "seen" (seen-over-http service "token-owner" id))))
          (ok (equal "accepted" (gethash "state" record)))
          (ok (equalp #("worker") (gethash "experts" record)))
          (ok (equal (list asked (* 10 asked) (* 5 asked) 0 nil)
                     (cost-over-http service "token-scribe" id)))
          (bb:wait-until-idle (space:space-board s) :timeout 20)
          (ok (equal "answer to go" (space:space-read s "owner" :result)))
          (ok (equal "\"answer to go\""
                     (gethash "value" (call-over-http service "token-scribe" "op" "ask"
                                                      "expert" "worker" "prompt" "go")))
              "asked there too it has the answer")
          (ok (= asked (length *asked*))))))))

(deftest who-may-not-write-the-answer-does-not-accept-it
  (with-worker-service (s service)
    (let ((id (gethash "draft" (open-naming service "token-scribe" "experts" '("worker")))))
      (ask-over-http service "token-scribe" id "go")
      (let ((text (refused-over-http s service "token-win" "op" "draft" "do" "accept" "draft" id
                                     "seen" (seen-over-http service "token-win" id))))
        (ok (and text (search "may not write" text)) "and is told why")))))

;;; What a refresh says

(deftest a-refresh-says-that-it-may-ask
  (with-worker-service (s service)
    (let* ((id (gethash "draft" (open-naming service "token-scribe" "experts" '("worker"))))
           (other (gethash "draft" (draft-do service "token-scribe" "open" "title" "Nobody"))))
      (ask-over-http service "token-scribe" id "go")
      (space:space-write s "owner" :prompt "stop")
      (bb:wait-until-idle (space:space-board s) :timeout 20)
      (let ((asked (length *asked*)))
        (multiple-value-bind (content error-p) (draft-do service "token-scribe" "refresh" "draft" id)
          (ok (and error-p (gethash "conflict" content)))
          (ok (equalp #("worker") (gethash "mayAsk" content)) "before it is done")
          (ok (= asked (length *asked*)))))
      (let ((content (draft-do service "token-scribe" "refresh" "draft" id
                                                      "choices" (mcp:json-object
                                                                 "prompt" (mcp:json-object "value" "\"wait\"")
                                                                 "result" "draft"))))
        (ok (equalp #("worker") (gethash "mayAsk" content)))
        (ok (eql 2 (gethash "turns" (gethash "cost" content))) "and what it came to"))
      (ok (null (nth-value 1 (gethash "mayAsk" (draft-do service "token-scribe" "refresh" "draft" other))))
          "where nobody was named nobody is asked"))
    (ok (search "may ask the experts named for the draft"
                (mcp:mcp-tool-description
                 (serve:make-space-tool (serve:make-space-server (list s))))))))

;;; The cost tells nothing of what one may not read

(deftest the-cost-does-not-tell-how-much-is-in-a-section-one-may-not-read
  (call-with-worker-space
   (lambda (s)
     (let (id)
       (flet ((told (service when)
                (ok (equal '(1 nil nil nil t) (cost-over-http service "token-scribe" id)) when)
                (ok (equal '(1 10 5 0 nil) (cost-over-http service "token-owner" id)) when)
                (let ((text (told-over-http service "token-scribe" "op" "draft" "do" "show"
                                            "draft" id)))
                  (ok (not (or (search "private" text) (search "hunter" text))) when))))
         (with-open-space (s s)
           (with-service-of (service s)
             (space:space-write s "owner" :private/brief "hunter2 hunter2 hunter2")
             (setf id (gethash "draft" (open-naming service "token-scribe" "experts" '("worker"))))
             (ok (equal '(0 0 0 0 nil) (cost-over-http service "token-scribe" id)))
             (ask-over-http service "token-scribe" id "go")
             (ok (search "hunter2" (getf (first (demiurge:harness-turns (space:draft-space s id)))
                                         :context))
                 "the worker was given it")
             (told service "open")))
         (with-open-space (s s)
           (with-service-of (service s)
             (told service "after a reopen")
             (draft-do service "token-owner" "accept" "draft" id
                       "seen" (seen-over-http service "token-owner" id))
             (told service "accepted")
             (let ((record (string-downcase
                            (told-over-http service "token-scribe" "op" "read" "key"
                                            (format nil "space/draft/~d" id)))))
               (ok (search ":turns 1" record))
               (ok (not (search ":input" record)) "nor does the record on the board")))))))
   :policy *worker-tool-policy*
   :ks-options '(:projection (:sections (:private/brief)))
   :entries (worker-service-entries)))

;;; A call the draft did not cause

(deftest a-call-the-draft-did-not-cause-is-marked-over-http
  (with-chat (s)
    (setf *chat-down-p* t)
    (space:space-write s "owner" :note "Four builds.")
    (settle s)
    (let ((service (serve:serve-spaces s :port 0 :tokens '(("token-owner" . "owner")
                                                           ("token-win" . "claude-win")))))
      (unwind-protect
           (let ((id (gethash "draft" (draft-do service "token-win" "open" "title" "x"))))
             (flet ((marks (token)
                      (map 'list (lambda (call)
                                   (multiple-value-list (gethash "asInSpace" call)))
                           (gethash "intended" (draft-do service token "show" "draft" id)))))
               (ok (equal '((t t)) (marks "token-win")) "the space has still to make it")
               (ok (equal '((t t)) (marks "token-owner")))
               (write-in-draft service "token-win" id "note" "\"Five builds.\"")
               (ok (equal '((t t) (nil nil)) (marks "token-win")) "the other comes from the draft")
               (draft-do service "token-owner" "reject" "draft" id "reason" "No.")
               (ok (equal '((t t) (nil nil)) (marks "token-win")) "and so in the record")))
        (serve:stop-serving-spaces service)))))
