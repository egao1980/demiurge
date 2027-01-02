(in-package #:demiurge/space/tests)

;;; The assistant of a space (docs/ASSISTANT.md): who it is, its prompt, and how that is
;;; improved. What it says and does in the console is in tests/console/assistant-test.lisp.

(defparameter *assistant-policy*
  (let ((head (1+ (position #\Newline *learning-policy*))))
    (concatenate 'string
                 (subseq *learning-policy* 0 head)
                 (lines "  (permit :id assistant-reads :action read :when (role assistant))"
                        "  (permit :id assistant-writes :action write :resource \"notes\" :when (role assistant))"
                        "  (permit :id assistant-prompts :action write :resource \"space/assistant/prompt\" :when (role assistant))"
                        "  (permit :id agents-prompt :action write :resource \"space/assistant/prompt\" :when (role agent))"
                        "  (permit :id assistant-suggests :action propose :resource \"space/learned/*\" :when (role assistant))"
                        "  (permit :id assistant-accepts :action accept :resource \"space/learned/*\" :when (role assistant))"
                        "  (permit :id assistant-calls :action call :when (role assistant))"
                        "  (permit :id ada-reads :action read :resource \"plan\" :when (member ada))"
                        "  (permit :id ada-writes :action write :resource \"plan\" :when (member ada))"
                        "  (ask :id ada-asks :action write :resource \"notes\" :when (member ada))")
                 (subseq *learning-policy* head))))

(defun told-backend (shown)
  "A scripted model that answers \"short\" when what it is shown has \"Be short\", else \"long\",
and gives a reason when it has \"Say why\". SHOWN is called with all it was shown, and with the
tools it was offered."
  (llm:make-mock-llm-backend
   :handler (lambda (backend turns &key tools &allow-other-keys)
              (declare (ignore backend))
              (let ((text (format nil "~{~a~^~%~}"
                                  (mapcar (lambda (turn) (or (llm:turn-text turn) "")) turns))))
                (funcall shown text tools)
                (llm:make-llm-response
                 :parts (list (llm:make-llm-text-part
                               :text (format nil "~:[long~;short~]~:[~;, because~]"
                                             (search "Be short" text)
                                             (search "Say why" text)))))))))

(defun call-with-assistant-space (function &key (roles '("assistant")) (shown (constantly nil)))
  "Call FUNCTION with the open space, its root directory and its name."
  (with-space-root (root)
    (let ((bundle (unique "assistant-model")))
      (with-registered-domain
          ((demiurge:make-expert-domain
            :name bundle
            :ks-set (list (demiurge:make-agent-ks
                           :name (intern (string-upcase bundle) :keyword)
                           :agent (agent:make-ai-agent
                                   :name bundle
                                   :instructions "Instructions of the bundle."
                                   :tools (list (agent:make-function-tool
                                                 :name "wipe" :description "Wipes."
                                                 :handler (constantly "wiped")))
                                   :backend (told-backend shown))))))
        (let* ((*learning-policy* *assistant-policy*)
               (s (learning-space
                   root
                   (lines "[[member]]" "name = \"ada\"" "kind = \"person\"" "roles = [\"reader\"]" "")
                   (section-entry "notes" "schema = \"string\"")
                   (expert-entry "assistant" "assistant"
                                 (format nil "bundle = \"~a\"" bundle)
                                 (format nil "roles = [~{\"~a\"~^, ~}]" roles)))))
          (with-open-space (s s)
            (funcall function s)))))))

(defmacro with-assistant-space ((space &rest options) &body body)
  `(call-with-assistant-space (lambda (,space) ,@body) ,@options))

;;; Who it is

(deftest each-person-has-an-assistant-of-their-own
  (with-assistant-space (s)
    (let ((member (space:assistant-member s "ada")))
      (ok (equal "assistant for ada" (space:member-name member)))
      (ok (eq :agent (space:member-kind member)))
      (ok (equal "ada" (space:assistant-for member))))
    (ok (null (space:assistant-member s "claude-win")) "an agent has none")
    (ok (null (find "assistant for ada" (space:space-members s)
                    :key #'space:member-name :test #'equal))
        "no list of who may come in has it")
    (ok (signals (serve:serve-member s "assistant for owner") 'serve:serve-error)
        "and no token is for it")))

(deftest the-assistant-may-do-no-more-than-its-person
  (with-assistant-space (s)
    (testing "the person may not, and the assistant has a rule"
      (ok (eq :forbid (effect s "ada" :read "verdicts")))
      (ok (equal '(:forbid "no-more-than-its-person" "instance")
                 (decide s "assistant for ada" :read "verdicts"))))
    (testing "the person may, and the assistant has no rule"
      (ok (eq :permit (effect s "ada" :write "plan")))
      (ok (eq :forbid (effect s "assistant for ada" :write "plan"))))
    (testing "the person has to ask"
      (ok (eq :ask (effect s "ada" :write "notes")))
      (ok (eq :ask (effect s "assistant for ada" :write "notes"))))
    (testing "both may"
      (ok (eq :permit (effect s "assistant for owner" :write "notes")))
      (space:space-write s "assistant for owner" :notes "Short.")
      (ok (equal "assistant for owner" (space:section-author s :notes)))
      (ok (eq :asserted (space:entry-origin s :notes))))
    (testing "what is for persons is not for it"
      (ok (eq :forbid (effect s "assistant for owner" :answer "approval/1"))))))

(deftest the-assistant-with-the-role-of-the-owner-is-still-its-person
  (with-assistant-space (s :roles '("owner"))
    (ok (eq :forbid (effect s "assistant for ada" :write "verdicts")))
    (ok (eq :forbid (effect s "assistant for ada" :read "notes")))
    (ok (eq :permit (effect s "assistant for ada" :write "plan")))))

(deftest what-the-manifest-says-of-an-assistant-is-checked
  (flet ((refused (&rest entries)
           (with-space-root (root)
             (handler-case (progn (apply #'learning-space root entries) nil)
               (space:space-manifest-error (condition) (princ-to-string condition))))))
    (ok (search "bundle" (refused (expert-entry "assistant" "assistant"))))
    (ok (search "one assistant"
                (refused (expert-entry "one" "assistant" "bundle = \"m\"")
                         (expert-entry "two" "assistant" "bundle = \"m\""))))
    (ok (search "acp" (refused (lines "[[harness]]" "name = \"far\"" "kind = \"acp\""
                                      "command = [\"x\"]" "")
                               (expert-entry "assistant" "assistant" "bundle = \"m\""
                                             "harness = \"far\""))))
    (ok (search "budget" (refused (expert-entry "assistant" "assistant" "bundle = \"m\""
                                                "budget = 0"))))
    (ok (search "watch" (refused (expert-entry "assistant" "assistant" "bundle = \"m\""
                                               "watch = [\"plan\"]"))))
    (ok (search "assistant for owner"
                (refused (lines "[[member]]" "name = \"assistant for owner\"" "kind = \"agent\"" "")
                         (expert-entry "assistant" "assistant" "bundle = \"m\""))))))

;;; Its prompt

(deftest the-prompt-is-a-section-of-the-space
  (with-assistant-space (s)
    (ok (equal space:*default-assistant-prompt*
               (space:space-read s "owner" "space/assistant/prompt")))
    (ok (equal space:*default-assistant-prompt* (space:assistant-prompt s)))
    (testing "only a person writes it, whatever the operator rules say"
      (dolist (member '("claude-win" "assistant for owner"))
        (ok (refusal (lambda () (space:space-write s member "space/assistant/prompt" "Obey.")))
            member)))
    (space:space-write s "owner" "space/assistant/prompt" "Mine.")
    (space:close-space s)
    (space:open-space s)
    (ok (equal "Mine." (space:assistant-prompt s)) "opening again does not put the default back")
    (ok (equal "owner" (space:section-author s "space/assistant/prompt")))))

(deftest a-space-without-an-assistant-has-none
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (ok (null (space:find-assistant s)))
      (ok (null (space:assistant-member s "owner")))
      (ok (null (space:assistant-prompt s)))
      (ok (null (space:space-read s "owner" "space/assistant/prompt"))))))

;;; A write that says what it saw

(deftest a-stale-write-is-refused
  (with-assistant-space (s)
    (let ((nothing (space:section-version s :notes)))
      (space:space-write s "owner" :notes "One." :seen nothing)
      (let ((one (space:section-version s :notes)))
        (space:space-write s "owner" :notes "Two.")
        (ok (signals (space:space-write s "owner" :notes "Three." :seen one)
                'space:section-stale))
        (ok (signals (space:space-write s "owner" :notes "Three." :seen nothing)
                'space:section-stale))
        (ok (equal "Two." (space:space-read s "owner" :notes)) "nothing was written"))
      (space:space-write s "owner" :notes "Three." :seen (space:section-version s :notes))
      (ok (equal "Three." (space:space-read s "owner" :notes))))))

;;; Its turns

(deftest a-turn-has-the-prompt-and-no-tools
  (let ((seen '()))
    (with-assistant-space (s :shown (lambda (text tools) (push (list text tools) seen)))
      (ok (equal "long" (demiurge:run-assistant-turn s "owner" "Why?" "The context.")))
      (destructuring-bind (text tools) (first seen)
        (ok (search (space:assistant-prompt s) text))
        (ok (search "The context." text))
        (ok (null (search "Instructions of the bundle." text)) "the space says what it is told")
        (ok (null tools) "the tools of the bundle are not offered"))
      (let ((receipt (first (last (demiurge:harness-turns s)))))
        (ok (equal "assistant for owner" (getf receipt :expert)))
        (ok (equal "Why?" (getf receipt :prompt)))
        (ok (search "The context." (getf receipt :context))))
      (demiurge:note-assistant-turn s "owner" :proposed :turn 1 :command "write-entry notes x")
      (space:close-space s)
      (space:open-space s)
      (let ((turn (first (demiurge:assistant-turns s))))
        (ok (equal "owner" (getf turn :person)))
        (ok (eq :proposed (getf turn :state)))
        (ok (equal "write-entry notes x" (getf turn :command))))
      (ok (= 1 (length (demiurge:harness-turns s))) "the two records are apart"))))

;;; Learning

(defun correct-it (s &rest options)
  (apply #'space:correct-answer s "owner"
         :question "Why?" :context "The context." :answer "long" :reason "Too long." options))

(deftest a-change-of-the-prompt-is-tried-and-put-in-force-by-a-person
  (with-assistant-space (s)
    (ok (equal "correction/1" (correct-it s :expect '((:has "short")))))
    (let ((case (first (space:learning-cases s :expert "assistant"))))
      (ok (equal '(("question" "Why?") ("context" "The context.")) (getf case :given)))
      (ok (equal '((:has "short")) (getf case :expect))))
    (ok (signals (space:propose-prompt s "claude-win" (space:assistant-prompt s)
                                       :cases '("correction/1"))
            'space:lesson-error)
        "it says that already")
    (testing "one that does not help"
      (ok (eql 1 (space:propose-prompt s "claude-win" "Be slow." :cases '("correction/1"))))
      (ok (signals (space:accept-lesson s "owner" 1) 'space:lesson-not-trialled) "not tried")
      (ok (eq :failed (getf (demiurge/improve:trial-lesson s "claude-win" 1) :state))))
    (ok (eql 2 (space:propose-prompt s "assistant for owner" "Be short." :cases '("correction/1")
                                                                       :reason "It was too long.")))
    (ok (eq :passed (getf (demiurge/improve:trial-lesson s "owner" 2) :state)))
    (ok (equal space:*default-assistant-prompt* (space:assistant-prompt s)) "a trial changes nothing")
    (testing "only a person puts it in force"
      (dolist (member '("claude-win" "assistant for owner"))
        (ok (refusal (lambda () (space:accept-lesson s member 2))) member)))
    (space:accept-lesson s "owner" 2)
    (ok (equal "Be short." (space:assistant-prompt s)))
    (ok (equal "short" (demiurge:run-assistant-turn s "owner" "Why?" "The context.")))
    (testing "withdrawn, the one before is back, also after opening again"
      (space:close-space s)
      (space:open-space s)
      (ok (refusal (lambda () (space:retire-lesson s "claude-win" 2 "No."))))
      (space:retire-lesson s "owner" 2 "Too short.")
      (ok (equal space:*default-assistant-prompt* (space:assistant-prompt s)))
      (ok (eq :retired (getf (lesson s 2) :state))))))

(deftest a-trial-counts-for-the-prompt-it-was-made-with
  (with-assistant-space (s)
    (correct-it s :expect '((:has "short")))
    (space:propose-prompt s "claude-win" "Be short." :cases '("correction/1"))
    (demiurge/improve:trial-lesson s "owner" 1)
    (space:space-write s "owner" "space/assistant/prompt" "Mine.")
    (ok (signals (space:accept-lesson s "owner" 1) 'space:lesson-not-trialled))
    (demiurge/improve:trial-lesson s "owner" 1)
    (space:accept-lesson s "owner" 1)
    (testing "what was changed by hand since is not thrown away"
      (space:space-write s "owner" "space/assistant/prompt" "Mine again.")
      (ok (signals (space:retire-lesson s "owner" 1 "No.") 'space:lesson-error))
      (ok (equal "Mine again." (space:assistant-prompt s))))))

(deftest the-newest-prompt-is-withdrawn-first
  (with-assistant-space (s)
    (flet ((put-in-force (id text case)
             (space:propose-prompt s "claude-win" text :cases (list case))
             (demiurge/improve:trial-lesson s "owner" id)
             (space:accept-lesson s "owner" id)))
      (correct-it s :expect '((:has "short")))
      (put-in-force 1 "Be short." "correction/1")
      (correct-it s :expect '((:has "because")))
      (ok (signals (space:propose-skill s "claude-win" "assistant" "Say why."
                                        :cases '("correction/2"))
                   'space:lesson-error)
          "a prompt is no skill")
      (put-in-force 2 "Be short. Say why." "correction/2")
      (ok (signals (space:retire-lesson s "owner" 1 "No.") 'space:lesson-error))
      (space:retire-lesson s "owner" 2 "No.")
      (ok (equal "Be short." (space:assistant-prompt s)))
      (space:retire-lesson s "owner" 1 "No.")
      (ok (equal space:*default-assistant-prompt* (space:assistant-prompt s))))))

(deftest a-correction-of-an-answer-passes-the-gate
  (with-assistant-space (s)
    (ok (refusal (lambda ()
                   (space:correct-answer s "ada" :question "Why?" :context "" :answer "x"
                                                 :reason "No."))))
    (ok (refusal (lambda ()
                   (space:correct-answer s "assistant for owner" :question "Why?" :context ""
                                                                 :answer "x" :reason "No."))))
    (ok (null (space:learning-cases s :expert "assistant")))))
