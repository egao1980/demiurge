(in-package #:demiurge/space/tests)

;;; Drafts, slice D5 (docs/DRAFTS.md, sections 5, 6, 10 and 18): experts that ask a model,
;;; and what they answered. The models are scripted.

(defvar *asked* '()
  "What the scripted model was asked, newest first: all it was told each time.")

(defparameter *expert-draft-policy*
  (let ((head (1+ (position #\Newline *learning-policy*))))
    (concatenate 'string
                 (subseq *learning-policy* 0 head)
                 (lines "  (permit :id agents-draft :action open :resource \"space/draft\" :when (role agent))"
                        "  (permit :id scribes-draft :action open :resource \"space/draft\" :when (role scribe))"
                        "  (permit :id scribes-read :action read :when (role scribe))"
                        "  (permit :id scribes-write :action write :resource \"prompt\" :when (role scribe))"
                        "  (permit :id scribes-ask-models :action ask-model :resource \"expert/worker\" :when (role scribe))"
                        "  (permit :id lab :action call :resource \"s5g-lab/*\" :when (role agent))")
                 (subseq *learning-policy* head)))
  "The rules for lessons and drafts; of those who are not the owner only a scribe may have
a model asked in a draft.")

(defun told-text (turns)
  (format nil "~{~a~%~}" (mapcar (lambda (turn) (or (llm:turn-text turn) "")) turns)))

(defun worker-backend (answer)
  "A scripted model that notes what it is asked, says what ANSWER makes of it, and used 10
and 5 tokens."
  (llm:make-mock-llm-backend
   :handler (lambda (backend turns &key &allow-other-keys)
              (declare (ignore backend))
              (let ((told (told-text turns)))
                (push told *asked*)
                (llm:make-llm-response
                 :parts (list (llm:make-llm-text-part :text (funcall answer told)))
                 :usage (llm:make-llm-usage :input-tokens 10 :output-tokens 5))))))

(defun last-line (told)
  "Another answer to each prompt."
  (let ((lines (remove "" (uiop:split-string told :separator '(#\Newline)) :test #'string=)))
    (format nil "answer to ~a" (first (last lines)))))

(defun constant-answer (told)
  (declare (ignore told))
  "always this")

(defun call-with-worker-space (function &key (backend (worker-backend #'last-line)) entries
                                          worker-lines ks-options catalogue
                                          (policy *expert-draft-policy*))
  "Call FUNCTION with a space, not open yet, that has the agent expert worker."
  (ensure-fixture-names)
  (ensure-functions)
  (ensure-checkers)
  (setf *asked* '())
  (let ((house (unique "house"))
        (name (unique "d5")))
    (with-registered-domain
        ((apply #'demiurge:make-expert-domain
                :name house
                :ks-set (list (apply #'demiurge:make-agent-ks
                                     :name 'd5-worker
                                     :agent (agent:make-ai-agent :name "d5-worker"
                                                                 :backend backend)
                                     ks-options))
                (and catalogue (list :catalogue catalogue))))
      (with-space-root (root)
        (funcall
         function
         (space:load-space
          (make-space-dir
           root name
           (apply #'concatenate 'string (fixture-manifest name)
                  (lines "[[member]]" "name = \"scribe\"" "kind = \"agent\"" "roles = [\"scribe\"]" "")
                  (section-entry "incidents" "relation = \"incident\"" "fields = [\"build\", \"kind\"]")
                  (section-entry "verdicts" "relation = \"verdict\"" "fields = [\"build\", \"action\"]")
                  (section-entry "rejections")
                  (section-entry "space/lesson")
                  (section-entry "space/draft")
                  (rules-entry "triage" '("incidents") '("verdicts"))
                  (apply #'expert-entry "worker" "agent" (format nil "bundle = \"~a@1\"" house)
                         "roles = [\"agent\"]" worker-lines)
                  entries)
           "rules/space.policy" policy
           "rules/test.dl" *retry-rule*)))))))

(defmacro with-worker-space ((space &rest options) &body body)
  `(call-with-worker-space
    (lambda (,space) (with-open-space (,space ,space) ,@body))
    ,@options))

(defun open-with-worker (space &rest options)
  "The draft the owner opens for the worker to run in, and its number."
  (let ((id (apply #'space:open-draft space "owner" :title "Ask it here"
                                                    :experts '("worker") options)))
    (values (space:draft-space space id) id)))

(defun result-of (space)
  (space:space-read space "owner" :result))

(defun ask-in (space prompt)
  (space:space-write space "owner" :prompt prompt)
  (settle space)
  (result-of space))

(defun accept-it (space id)
  (space:accept-draft space "owner" id :seen (seen space id)))

(defun not-opened (type space thunk)
  "The condition of TYPE that THUNK signals, when it opened no draft and wrote nothing."
  (let ((condition (refused type space thunk)))
    (and condition
         (null (space:space-drafts space))
         (null (uiop:subdirectories
                (merge-pathnames "drafts/" (space:space-directory space))))
         (null *asked*)
         condition)))

;;; Who may have a model asked, and which

(deftest a-model-is-asked-in-a-draft-only-when-its-expert-was-named
  (with-worker-space (s)
    (let* ((id (space:open-draft s "owner" :title "without"))
           (draft (space:draft-space s id)))
      (ok (null (member "worker" (space:space-running-experts draft) :test #'string=)))
      (ok (null (ask-in draft "go")))
      (ok (null *asked*)))
    (multiple-value-bind (draft id) (open-with-worker s)
      (ok (member "worker" (space:space-running-experts draft) :test #'string=))
      (ok (equal '("worker") (getf (space:draft-changes s "owner" id) :experts)))
      (ok (equal "answer to go" (ask-in draft "go")))
      (ok (= 1 (length *asked*)))
      (ok (equal "worker" (space:section-author draft :result)))
      (settle s)
      (ok (null (result-of s)) "the space does not change")
      (ok (= 1 (length *asked*))))))

(deftest who-may-name-an-expert-that-asks-a-model
  (with-worker-space (s)
    (let ((condition (not-opened 'space:space-forbidden s
                                 (lambda ()
                                   (space:open-draft s "claude-win" :title "x"
                                                                    :experts '("worker"))))))
      (ok (equal '("ask-model" "expert/worker")
                 (and condition (list (space:space-forbidden-action condition)
                                      (space:space-forbidden-resource condition))))
          "who may open a draft may not for that have a model asked"))
    (let ((draft (space:draft-space s (space:open-draft s "scribe" :title "x"
                                                                   :experts '("worker")))))
      (ok (equal "answer to go" (ask-in draft "go"))))))

(deftest-parametrize what-cannot-be-named
    ((name) ("nobody") ("claude-win") ("helper") (:worker) (7))
  (let ((house (unique "helper")))
    (with-registered-domain
        ((demiurge:make-expert-domain
          :name house
          :ks-set (list (demiurge:make-agent-ks
                         :name 'd5-helper
                         :agent (agent:make-ai-agent :name "d5-helper"
                                                     :backend (worker-backend #'last-line))))))
      (with-worker-space (s :entries (list (expert-entry "helper" "assistant"
                                                         (format nil "bundle = \"~a@1\"" house)
                                                         "roles = [\"agent\"]")))
        (ok (not-opened 'space:draft-error s
                        (lambda () (space:open-draft s "owner" :title "x"
                                                               :experts (list name)))))))))

(deftest an-expert-that-asks-nobody-runs-without-being-named
  (with-worker-space (s)
    (let ((id (space:open-draft s "claude-win" :title "x" :experts '("triage" "triage"))))
      (ok (null (getf (space:draft-changes s "owner" id) :experts)))
      (ok (equal '("triage") (space:space-running-experts (space:draft-space s id)))))))

(deftest a-program-over-acp-is-not-named
  (testing "by the manifest"
    (with-worker-space (s :worker-lines '("harness = \"child\"")
                          :entries (list (lines "[[harness]]" "name = \"child\"" "kind = \"acp\""
                                                "command = [\"/nowhere/child\"]")))
      (ok (not-opened 'space:draft-error s (lambda () (open-with-worker s))))))
  (testing "by its bundle"
    (let ((child (make-instance 's4-child)))
      (with-worker-space (s :ks-options (list :harness (make-instance 'demiurge:acp-harness
                                                                      :agent child)))
        (ok (not-opened 'space:draft-error s (lambda () (open-with-worker s))))
        (ok (null (s4-answers child)))))))

(deftest what-its-turn-tries-with-an-effect-is-noted
  (let ((catalogue (cap:make-capability-catalogue :name :s5g-lab)))
    (cap:register-capability catalogue (make-instance 's5g-lab-capability))
    (setf *s5g-runs* nil)
    (with-worker-space (s :backend (calling-backend '(("s5g-lab/s5g-plain" "n" 7)
                                                      ("s5g-lab/s5g-square" "n" 7)))
                          :catalogue catalogue
                          :entries (list *lab-tools*))
      (multiple-value-bind (draft id) (open-with-worker s)
        (ok (equal "done" (ask-in draft "go")))
        (ok (= 1 (length *s5g-runs*)) "only the one without an effect ran")
        (ok (equal '(("s5g-lab/s5g-plain" "worker"))
                   (loop for call in (getf (space:draft-changes s "owner" id) :intended)
                         collect (list (getf call :tool) (getf call :by)))))))))

(defclass noting-store (conversation-protocol:in-memory-conversation-store)
  ((kept :initform '() :accessor kept))
  (:documentation "Keeps all that any session of an agent was ever given to remember."))

(defmethod conversation-protocol:save-session :before ((store noting-store) session turns)
  (declare (ignore session))
  (push (told-text turns) (kept store)))

(deftest a-turn-in-a-draft-leaves-nothing-in-the-memory-of-its-agent
  (let ((store (make-instance 'noting-store))
        (chronicle (mem:make-in-memory-store)))
    (flet ((kept-p (text)
             (list (and (some (lambda (told) (search text told)) (kept store)) t)
                   (and (mem:memory-result-hits
                         (mem:query-memory chronicle
                                           (mem:make-memory-query :text text
                                                                  :identity "d5-worker")))
                        t))))
      (with-worker-space (s :ks-options (list :memory (conversation-protocol:make-window-memory
                                                       :store store)
                                              :chronicle chronicle))
        (ask-in s "budget")
        (ok (equal '(t t) (kept-p "budget")))
        (let ((draft (open-with-worker s)))
          (ok (equal "answer to zebra" (ask-in draft "zebra")))
          (ok (not (search "budget" (first *asked*))) "nor does it recall what was before")
          (ok (equal '(nil nil) (kept-p "zebra"))))
        (ask-in s "holiday")
        (ok (equal '(t t) (kept-p "holiday")))
        (ok (not (search "zebra" (first *asked*))))))))

(deftest a-named-expert-is-there-after-a-reopen
  (call-with-worker-space
   (lambda (s)
     (let ((id (with-open-space (s s)
                 (multiple-value-bind (draft id) (open-with-worker s)
                   (ask-in draft "one")
                   id))))
       (with-open-space (s s)
         (let ((draft (space:draft-space s id)))
           (settle draft)
           (ok (= 1 (length *asked*)) "what it answered is not asked again")
           (ok (equal "answer to two" (ask-in draft "two")))
           (ok (= 2 (length *asked*)))))))))

(deftest a-reflection-expert-runs-when-it-is-named
  (let ((domain-name (unique "domain")))
    (with-space-root (root)
      (with-registered-domain ((scripted-domain domain-name :answer "Tests are slow."))
        (with-open-space (s (memory-space
                             root (list (section-entry "finding")
                                        (section-entry "space/draft")
                                        (section-entry "memory/summary" "limit = 40")
                                        (reflection-entry '("finding")
                                                          (format nil "bundle = \"~a@1\"" domain-name)))))
          (write-and-settle s :finding "the tests take an hour")
          (ok (= 1 (length *model-saw*)))
          (let ((draft (space:draft-space s (space:open-draft s "owner" :title "without"))))
            (write-and-settle draft :finding "two hours")
            (ok (= 1 (length *model-saw*))))
          (let ((draft (space:draft-space s (space:open-draft s "owner" :title "with"
                                                                        :experts '("scribe")))))
            (settle draft)
            (ok (= 1 (length *model-saw*)) "what the space condensed is not condensed again")
            (write-and-settle draft :finding "two hours")
            (ok (= 2 (length *model-saw*)))))))))

;;; An accepted answer is not asked for again

(deftest-parametrize an-accepted-answer-is-not-asked-for-again
    ((before answer)
     (nil 'last-line)
     ("before" 'last-line)
     ;; the answer is the one that was there: accepting writes only the prompt
     ("before" 'constant-answer))
  (call-with-worker-space
   (lambda (s)
     (with-open-space (s s)
       (when before
         (ask-in s before))
       (let ((asked (length *asked*)))
         (multiple-value-bind (draft id) (open-with-worker s)
           (settle draft)
           (ok (= asked (length *asked*)) "what is answered is not asked in a new draft")
           (let ((answer (ask-in draft "go")))
             (ok (= (1+ asked) (length *asked*)))
             (ok (member "prompt" (accept-it s id) :test #'string=))
             (settle s)
             (ok (equal answer (result-of s)))
             (ok (= (1+ asked) (length *asked*)) "it was asked in the draft")))))
     (let ((asked (length *asked*)))
       (with-open-space (s s)
         (settle s)
         (ok (= asked (length *asked*)) "nor after a reopen")
         (ask-in s "something else")
         (ok (= (1+ asked) (length *asked*)) "another question is asked"))))
   :backend (worker-backend answer)))

(deftest an-answer-the-space-still-waited-for-is-not-asked-again
  (with-worker-space (s)
    (space:space-write s "owner" :prompt "go")
    (multiple-value-bind (draft id) (open-with-worker s)
      (settle draft)
      (ok (equal "answer to go" (result-of draft)) "a question nobody answered is asked")
      (ok (equal '("result") (accept-it s id)))
      (settle s)
      (ok (= 1 (length *asked*))))))

(deftest two-writes-of-a-question-are-one-question
  (with-worker-space (s)
    (let ((draft (open-with-worker s)))
      (space:space-write draft "owner" :prompt "one")
      (ok (equal "answer to two" (ask-in draft "two")))
      (ok (= 1 (length *asked*))))))

(deftest the-answer-to-a-derived-question-is-not-asked-again
  (space:register-expert-function "d5-question" (lambda (tasks) (format nil "Do ~{~a~^, ~}." tasks)))
  (with-space-root (root)
    (let ((house (unique "house")))
      (setf *asked* '())
      (with-registered-domain
          ((demiurge:make-expert-domain
            :name house
            :ks-set (list (demiurge:make-agent-ks
                           :name 'd5-derived :watch '(:question) :prompt-key :question
                           :agent (agent:make-ai-agent :name "d5-derived"
                                                       :backend (worker-backend #'last-line))))))
        (with-open-space (s (drafted-space
                             root (section-entry "question")
                             (function-entry "asker" "d5-question" '("collab/tasks") "question")
                             (expert-entry "worker" "agent" (format nil "bundle = \"~a@1\"" house)
                                           "roles = [\"agent\"]")))
          (multiple-value-bind (draft id) (open-with-worker s)
            (space:space-write draft "owner" :collab/tasks '("a" "b"))
            (settle draft)
            (ok (equal "answer to Do a, b." (result-of draft)))
            (ok (equal '("collab/tasks" "result") (accept-it s id)))
            (settle s)
            (ok (equal "Do a, b." (space:space-read s "owner" :question)))
            (ok (= 1 (length *asked*)))))))))

(deftest a-later-handoff-asks-again
  (with-worker-space (s :worker-lines '("on-handoff = true")
                        :entries (list (section-entry "space/control/handoff")))
    (multiple-value-bind (draft id) (open-with-worker s)
      (space:space-write draft "owner" :space/control/handoff '(:to "worker"))
      (ask-in draft "go")
      (ok (= 1 (length *asked*)))
      (accept-it s id)
      (settle s)
      (ok (= 1 (length *asked*)) "the handoff was accepted with its answer")
      (space:space-write s "owner" :space/control/handoff '(:to "worker" :why "look again"))
      (settle s)
      (ok (= 2 (length *asked*))))))

(deftest a-question-without-its-answer-is-asked-after-accepting
  (testing "the draft did not ask"
    (with-worker-space (s)
      (let* ((id (space:open-draft s "owner" :title "x"))
             (draft (space:draft-space s id)))
        (ask-in draft "go")
        (accept-it s id)
        (settle s)
        (ok (equal "answer to go" (result-of s)))
        (ok (= 1 (length *asked*))))))
  (testing "the answer is to what was asked before"
    (with-worker-space (s)
      (multiple-value-bind (draft id) (open-with-worker s)
        (ask-in draft "one")
        (space:space-write draft "owner" :prompt "two")
        (ok (equal '("prompt" "result") (accept-it s id)))
        (settle s)
        (ok (equal "answer to two" (result-of s)))
        (ok (= 2 (length *asked*)))))))

(deftest a-prompt-that-moved-makes-its-answer-out-of-date
  (with-worker-space (s)
    (space:space-write s "owner" :prompt "go")
    (multiple-value-bind (draft id) (open-with-worker s)
      (settle draft)
      (space:space-write s "owner" :prompt "another")
      (ok (equal '("prompt") (behind s "owner" id))))))

;;; Brought up to date

(deftest a-refresh-asks-only-what-is-not-answered
  (testing "nothing it asks about changed"
    (with-worker-space (s)
      (multiple-value-bind (draft id) (open-with-worker s)
        (ask-in draft "go")
        (space:space-write s "owner" :plan "another")
        (space:refresh-draft s "owner" id)
        (settle draft)
        (ok (= 1 (length *asked*)))
        (ok (equal "answer to go" (result-of draft)))
        (accept-it s id)
        (settle s)
        (ok (= 1 (length *asked*))))))
  (testing "the question of the space is another, and nobody answered it"
    (with-worker-space (s)
      (space:space-write s "owner" :prompt "one")
      (multiple-value-bind (draft id) (open-with-worker s)
        (settle draft)
        (space:space-write s "owner" :prompt "two")
        (space:refresh-draft s "owner" id)
        (ok (equal "answer to two" (result-of draft)) "the refresh asked")
        (ok (= 2 (length *asked*)))
        (space:refresh-draft s "owner" id)
        (ok (= 2 (length *asked*))))))
  (testing "the space has its answer"
    (with-worker-space (s)
      (multiple-value-bind (draft id) (open-with-worker s)
        (space:space-write draft "owner" :plan "another")
        (ask-in s "two")
        (ok (= 1 (length *asked*)))
        (space:refresh-draft s "owner" id)
        (ok (equal "answer to two" (result-of draft)))
        (ok (= 1 (length *asked*)))))))
