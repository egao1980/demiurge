(in-package #:demiurge/space/tests)

;;; Slice S11 (docs/SPACE-S11.md): corrections and resolved impasses as cases, and
;;; rules and skills that are tried on them before somebody accepts them.

(defparameter *learning-policy*
  (let ((head (1+ (position #\Newline *impasse-policy*))))
    (concatenate 'string
                 (subseq *impasse-policy* 0 head)
                 (lines "  (permit :id lessons-propose :action propose :resource \"space/learned/*\" :when (role agent))"
                        "  (permit :id lessons-try :action trial :resource \"space/learned/*\" :when (role agent))"
                        "  (permit :id lessons-accept :action accept :resource \"space/learned/*\" :when (role agent))"
                        "  (ask :id scribes-ask :action accept :resource \"space/learned/*\" :when (role scribe))"
                        "  (permit :id scribes-try :action trial :resource \"space/learned/*\" :when (role scribe))")
                 (subseq *impasse-policy* head)))
  "The operator rules of the fixture space; agents may propose, try and accept lessons,
and a scribe asks before it accepts one.")

(defparameter *retry-rule*
  "(rule retry (:verdict ?build \"retry\") :- (:incident ?build \"timeout\"))
")

(defparameter *memory-rule*
  "(rule memory (:verdict ?build \"more-memory\") :- (:incident ?build \"oom\"))")

(defun learning-space (root &rest entries)
  "The fixture space with the rules expert triage, which derives verdicts from
incidents, a place for corrections, lessons, and ENTRIES."
  (ensure-fixture-names)
  (ensure-functions)
  (let ((name (unique "s11")))
    (space:load-space
     (make-space-dir
      root name
      (apply #'concatenate 'string (fixture-manifest name)
             (lines "[[member]]" "name = \"scribe\"" "kind = \"agent\"" "roles = [\"scribe\"]" "")
             (section-entry "incidents" "relation = \"incident\"" "fields = [\"build\", \"kind\"]")
             (section-entry "verdicts" "relation = \"verdict\"" "fields = [\"build\", \"action\"]")
             (section-entry "rejections")
             (section-entry "space/lesson")
             (rules-entry "triage" '("incidents") '("verdicts"))
             entries)
      "rules/space.policy" *learning-policy*
      "rules/test.dl" *retry-rule*))))

(defun incident (space build kind)
  "KIND befell BUILD and nothing else did; the experts ran."
  (space:space-write space "owner" :incidents (list (list :build build :kind kind)))
  (space:run-space space :timeout 30))

(defun verdicts (space)
  (loop for verdict in (space:space-read space "owner" :verdicts)
        collect (list (getf verdict :build) (getf verdict :action))))

(defun correct-verdict (space build action &optional (kind "oom"))
  "The owner says what the verdict on BUILD, which had KIND, should be."
  (incident space build kind)
  (space:correct-entry space "owner" :verdicts "That is not it."
                       :expect `((:has (:build ,build :action ,action)))))

(defun try-it (space id &optional (member "claude-win"))
  (getf (demiurge/improve:trial-lesson space member id) :state))

(defun lesson (space id)
  (find id (space:space-lessons space) :key (lambda (lesson) (getf lesson :id))))

(defun propose-memory (space &rest options)
  (apply #'space:propose-rule space "claude-win" "triage" *memory-rule*
         (append options '(:cases ("correction/1")))))

;;; Cases

(deftest a-correction-is-a-case
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (correct-verdict s "ci-7" "more-memory")
      (let ((case (first (space:learning-cases s :expert "triage"))))
        (ok (equal "correction/1" (getf case :case)))
        (ok (equal "verdicts" (getf case :section)))
        (ok (equal '(("incidents" ((:build "ci-7" :kind "oom")))) (getf case :given)))
        (ok (equal '((:has (:build "ci-7" :action "more-memory"))) (getf case :expect)))
        (ok (equal "owner" (getf case :by))))
      (testing "its inputs stay what they were"
        (incident s "ci-8" "timeout")
        (ok (equal '(("incidents" ((:build "ci-7" :kind "oom"))))
                   (getf (first (space:learning-cases s)) :given))))
      (testing "without an expectation the value is wrong"
        (space:correct-entry s "owner" :verdicts "No.")
        (ok (equal '((:not ((:build "ci-8" :action "retry"))))
                   (getf (second (space:learning-cases s)) :expect)))
        (ok (equal '(("ci-8" "retry")) (verdicts s)) "a derived entry stays"))
      (testing "what is not there needs one"
        (incident s "ci-9" "oom")
        (ok (signals (space:correct-entry s "owner" :verdicts "No.") 'space:lesson-error))))))

(deftest a-correction-passes-the-gate
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (incident s "ci-7" "timeout")
      (ok (signals (space:correct-entry s "claude-win" :verdicts "No.") 'space:space-forbidden))
      (ok (null (space:learning-cases s))))))

(deftest a-resolved-impasse-is-a-case
  (with-space-root (root)
    (with-open-space (s (learning-space root (section-entry "s5e/cause")
                                        (section-entry "space/impasse")
                                        (section-entry "space/control/goal")))
      (space:space-write s "owner" :space/control/goal '("s5e/cause" "verdicts"))
      (incident s "ci-7" "oom")
      (let ((id (getf (find '("s5e/cause") (space:space-impasses s)
                            :key (lambda (impasse) (getf impasse :about)) :test #'equal)
                      :id)))
        (space:with-space-member (s "claude-win")
          (bb:write-section (space:impasse-board s id) :s5e/cause "no memory"))
        (space:resolve-impasse s "claude-win" id)
        (ok (null (space:learning-cases s)) "an answer is no case until it settled it")
        (space:run-space s :timeout 30)
        (let ((case (first (space:learning-cases s))))
          (ok (equal (format nil "impasse/~a/s5e/cause" id) (getf case :case)))
          (ok (equal '((:is "no memory")) (getf case :expect)))
          (ok (search "s5e/cause" (getf case :text)))
          (ok (equal "claude-win" (getf case :by)))))
      (testing "a correction names the impasse it settles"
        (space:correct-entry s "owner" :verdicts "More memory."
                             :expect '((:has (:action "more-memory"))))
        (ok (search "space/impasse/"
                    (getf (first (space:learning-cases s :expert "triage")) :impasse)))))))

(deftest-parametrize an-expectation
    ((expectation value met)
     ('(:is 3) 3 t)
     ('(:is 3) 4 nil)
     ('(:is nil) nil t)
     ('(:not "a") "a" nil)
     ('(:not "a") nil t)
     ('(:has "b") '("a" "b") t)
     ('(:has "b") '("a") nil)
     ('(:has "mem") "more memory" t)
     ('(:lacks "mem") "more memory" nil)
     ('(:has (:b 1)) '((:a 2 :b 1)) t)
     ('(:has (:b 1)) '(:a 2 :b 1) t)
     ('(:has (:b 1 :c 3)) '((:a 2 :b 1)) nil)
     ('(:lacks (:b 1)) nil t))
  (ok (equal (if met nil expectation)
             (space:unmet-expectation (list :expect (list expectation)) value))))

;;; A rule

(deftest a-rule-is-tried-and-accepted-before-it-counts
  (with-space-root (root)
    (let ((s (learning-space root)))
      (with-open-space (s s)
        (correct-verdict s "ci-7" "more-memory")
        (ok (= 1 (propose-memory s :reason "Seen twice.")))
        (ok (equal '("space/lesson/1") (space:space-read s "owner" :space/lesson)))
        (let ((lesson (lesson s 1)))
          (ok (eq :proposed (getf lesson :state)))
          (ok (equal "claude-win" (getf lesson :by)))
          (ok (equal "Seen twice." (getf lesson :reason))))
        (ok (signals (space:accept-lesson s "owner" 1) 'space:lesson-not-trialled))
        (ok (eq :passed (try-it s 1)))
        (space:run-space s :timeout 30)
        (ok (null (verdicts s)) "a trial changes nothing")
        (ok (refusal (lambda () (space:accept-lesson s "claude-win" 1)))
            "nobody but a person accepts a lesson of their own, whatever the operator says")
        (ok (eq :accepted (getf (space:accept-lesson s "owner" 1) :state)))
        (ok (null (space:space-read s "owner" :space/lesson)))
        (space:run-space s :timeout 30)
        (ok (equal '(("ci-7" "more-memory")) (verdicts s)))
        (ok (equal '("memory")
                   (getf (first (getf (space:entry-justification s :verdicts) :because)) :rules)))
        (ok (equal "owner" (space:section-author s :space/learned/triage)))
        (ok (equal '(("space/lesson/1" t))
                   (loop for from in (getf (space:entry-justification s :space/learned/triage) :from)
                         collect (list (getf from :entry) (getf from :current))))))
      (with-open-space (s s)
        (incident s "ci-8" "oom")
        (ok (equal '(("ci-8" "more-memory")) (verdicts s)) "it survives a reopen")
        (incident s "ci-9" "timeout")
        (ok (equal '(("ci-9" "retry")) (verdicts s)) "the rules of the file are there")
        (space:retire-lesson s "owner" 1 "Memory is cheap now.")
        (incident s "ci-8" "oom")
        (ok (null (verdicts s)))
        (ok (eq :retired (getf (lesson s 1) :state)))
        (ok (equal "Memory is cheap now." (getf (lesson s 1) :note)))))))

(deftest a-rule-that-misses-its-case-stays-on-the-board-with-it
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (correct-verdict s "ci-7" "more-memory")
      (space:propose-rule s "claude-win" "triage"
                          "(rule memory (:verdict ?build \"reboot\") :- (:incident ?build \"oom\"))"
                          :cases '("correction/1"))
      (ok (eq :failed (try-it s 1)))
      (let ((failed (first (getf (getf (lesson s 1) :trial) :failed))))
        (ok (equal "correction/1" (getf failed :case)))
        (ok (equal '(:refuted) (getf failed :why)))
        (ok (equal '(:has (:build "ci-7" :action "more-memory")) (getf failed :expect)))
        (ok (equal '((:build "ci-7" :action "reboot")) (getf failed :got))))
      (ok (signals (space:accept-lesson s "owner" 1) 'space:lesson-not-trialled))
      (testing "the same again is refused"
        (let ((condition (signalled 'space:lesson-repeated
                                    (lambda ()
                                      (space:propose-rule
                                       s "claude-win" "triage"
                                       "(rule memory (:verdict ?build \"reboot\")  :- (:incident ?build \"oom\"))"
                                       :cases '("correction/1"))))))
          (ok condition)
          (ok (eql 1 (and condition (space:lesson-error-id condition)))))))))

(deftest a-rule-may-not-break-another-case
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (correct-verdict s "ci-7" "more-memory")
      (incident s "ci-8" "timeout")
      (space:correct-entry s "owner" :verdicts "Right, and nothing else."
                           :expect '((:is ((:build "ci-8" :action "retry")))))
      (space:propose-rule s "claude-win" "triage"
                          "(rule memory (:verdict ?build \"more-memory\") :- (:incident ?build ?kind))"
                          :cases '("correction/1"))
      (ok (eq :failed (try-it s 1)))
      (ok (equal '(("correction/2" (:regression)))
                 (loop for failed in (getf (getf (lesson s 1) :trial) :failed)
                       collect (list (getf failed :case) (getf failed :why))))))))

(deftest a-rule-that-improves-nothing-fails
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (incident s "ci-8" "timeout")
      (space:correct-entry s "owner" :verdicts "Right."
                           :expect '((:has (:build "ci-8" :action "retry"))))
      (propose-memory s)
      (ok (eq :failed (try-it s 1)))
      (ok (null (getf (getf (lesson s 1) :trial) :failed))))))

(deftest a-trial-is-for-the-cases-and-rules-of-its-time
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (correct-verdict s "ci-7" "more-memory")
      (propose-memory s)
      (space:propose-rule s "claude-win" "triage"
                          "(rule large (:verdict ?build \"more-memory\") :- (:incident ?build \"oom\"))"
                          :cases '("correction/1"))
      (ok (eq :passed (try-it s 1)))
      (ok (eq :passed (try-it s 2)))
      (correct-verdict s "ci-8" "more-memory")
      (ok (signals (space:accept-lesson s "owner" 1) 'space:lesson-not-trialled) "a new case")
      (ok (eq :passed (try-it s 1)))
      (ok (eq :passed (try-it s 2)))
      (space:accept-lesson s "owner" 1)
      (ok (signals (space:accept-lesson s "owner" 2) 'space:lesson-not-trialled) "a new rule")
      (ok (eq :failed (try-it s 2)) "which already does it"))))

(deftest a-rule-takes-the-place-of-another
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (correct-verdict s "ci-7" "report" "timeout")
      (flet ((propose (&rest options)
               (apply #'space:propose-rule s "claude-win" "triage"
                      "(rule report (:verdict ?build \"report\") :- (:incident ?build \"timeout\"))"
                      :cases '("correction/1") options)))
        (ok (signals (propose :replaces "nothing") 'space:lesson-error))
        (propose :replaces "retry"))
      (ok (eq :passed (try-it s 1)))
      (space:accept-lesson s "owner" 1)
      (space:run-space s :timeout 30)
      (ok (equal '(("ci-7" "report")) (verdicts s)))
      (space:retire-lesson s "owner" 1 "It was right.")
      (space:run-space s :timeout 30)
      (ok (equal '(("ci-7" "retry")) (verdicts s)) "what it replaced is back"))))

(defun rewrite-file (path function)
  "Put what FUNCTION makes of the text of PATH there."
  (let ((text (funcall function (uiop:read-file-string path))))
    (with-open-file (stream path :direction :output :if-exists :supersede)
      (write-string text stream))))

(deftest a-rule-that-no-longer-fits-stops-its-expert
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (correct-verdict s "ci-7" "more-memory")
      (propose-memory s)
      (try-it s 1)
      (space:accept-lesson s "owner" 1)
      (space:run-space s :timeout 30)
      (ok (verdicts s)))
    (let ((manifest (first (directory (merge-pathnames "*/space.toml" root))))
          (fields "\"build\", \"kind\""))
      (rewrite-file manifest
                    (lambda (text)
                      (let ((end (+ (search fields text) (length fields))))
                        (concatenate 'string (subseq text 0 end) ", \"host\""
                                     (subseq text end)))))
      (rewrite-file (merge-pathnames "rules/test.dl" manifest)
                    (constantly "(rule retry (:verdict ?b \"retry\") :- (:incident ?b \"timeout\" ?host))"))
      (with-open-space (s (space:load-space (uiop:pathname-directory-pathname manifest)))
        (incident s "ci-8" "timeout")
        (ok (null (verdicts s)))
        (ok (find 'space:lesson-error (bb:blackboard-errors (space:space-board s))
                  :key (lambda (failure) (getf failure :type))))
        (space:retire-lesson s "owner" 1 "The facts have a host now.")
        (space:space-write s "owner" :incidents '((:build "ci-8" :kind "timeout" :host "a")))
        (space:run-space s :timeout 30)
        (ok (equal '(("ci-8" "retry")) (verdicts s)))))))

(deftest-parametrize a-rule-is-checked-when-it-is-proposed
    ((text)
     ("")
     ("(rule memory")
     ("(rule a (:verdict ?b \"x\") :- (:incident ?b \"y\")) (rule b (:verdict ?b \"z\") :- (:incident ?b \"y\"))")
     ("(rule memory (:verdict ?b ?c) :- (:incident ?b \"oom\"))")
     ("(rule memory (:verdict ?b \"x\") :- (:incident ?b))")
     ("(rule memory (:verdict ?b \"x\") :- (:unknown ?b))")
     ("(rule memory (:incident ?b \"oom\") :- (:verdict ?b \"retry\"))")
     ("(rule memory (:verdict ?b \"x\") :- (:incident ?b \"y\") (not (:verdict ?b \"x\")))")
     ("(rule memory (:verdict ?b #.(error \"read\")) :- (:incident ?b \"y\"))")
     ("(rule retry (:verdict ?b \"x\") :- (:incident ?b \"y\"))"))
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (correct-verdict s "ci-7" "more-memory")
      (ok (signals (space:propose-rule s "claude-win" "triage" text :cases '("correction/1"))
                   'space:lesson-error))
      (ok (null (space:space-lessons s))))))

(deftest a-lesson-rests-on-a-case-of-its-expert
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (space:space-write s "owner" :plan "Wait.")
      (space:correct-entry s "owner" :plan "No.")
      (ok (null (space:space-read s "owner" :plan)) "what a person wrote leaves the board")
      (dolist (cases '(() ("correction/9") ("correction/1")))
        (ok (signals (space:propose-rule s "claude-win" "triage" *memory-rule* :cases cases)
                     'space:lesson-error)))
      (ok (signals (space:propose-rule s "claude-win" "nobody" *memory-rule*
                                       :cases '("correction/1"))
                   'space:lesson-error))
      (ok (signals (space:propose-skill s "claude-win" "triage" "Be careful."
                                        :cases '("correction/1"))
                   'space:lesson-error)
          "a rules expert takes no skill"))))

;;; Who may

(deftest lessons-pass-the-gate
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (correct-verdict s "ci-7" "more-memory")
      (ok (signals (space:propose-rule s "guest" "triage" *memory-rule* :cases '("correction/1"))
                   'space:space-forbidden))
      (propose-memory s)
      (ok (signals (demiurge/improve:trial-lesson s "guest" 1) 'space:space-forbidden))
      (ok (eq :passed (try-it s 1)))
      (dolist (key '(:space/lesson :space/lesson/1 :space/learned/triage))
        (ok (signals (space:space-write s "owner" key '()) 'space:space-forbidden)
            "only the instance writes them"))
      (testing "an ask waits for a person"
        (ok (signals (space:accept-lesson s "scribe" 1) 'space:space-approval-required))
        (ok (eq :passed (getf (lesson s 1) :state)))
        (ok (eq :accepted (getf (handler-bind ((space:space-approval-required
                                                 (lambda (condition)
                                                   (invoke-restart (find-restart 'space:approve
                                                                                 condition)))))
                                  (space:accept-lesson s "scribe" 1))
                                :state)))))))

(deftest a-person-rejects-a-lesson
  (with-space-root (root)
    (with-open-space (s (learning-space root))
      (correct-verdict s "ci-7" "more-memory")
      (propose-memory s)
      (ok (signals (space:reject-lesson s "scribe" 1 "No.") 'space:space-approval-required))
      (space:reject-lesson s "owner" 1 "The machine is full.")
      (ok (eq :rejected (getf (lesson s 1) :state)))
      (ok (equal "owner" (getf (lesson s 1) :decided-by)))
      (ok (signals (try-it s 1) 'space:lesson-error))
      (ok (search "The machine is full."
                  (princ-to-string (signalled 'space:lesson-repeated
                                              (lambda () (propose-memory s))))))
      (testing "its author may take one back"
        (space:propose-rule s "claude-win" "triage"
                            "(rule other (:verdict ?build \"more-memory\") :- (:incident ?build \"oom\"))"
                            :cases '("correction/1"))
        (space:reject-lesson s "claude-win" 2 "A mistake.")
        (ok (eq :rejected (getf (lesson s 2) :state)))))))

(deftest without-the-section-there-are-no-lessons
  (with-space-root (root)
    (with-open-space (s (rules-space root *retry-rule*
                                     (section-entry "incidents" "relation = \"incident\""
                                                    "fields = [\"build\", \"kind\"]")
                                     (section-entry "verdicts" "relation = \"verdict\""
                                                    "fields = [\"build\", \"action\"]")
                                     (rules-entry "triage" '("incidents") '("verdicts"))))
      (incident s "ci-7" "timeout")
      (ok (signals (space:correct-entry s "owner" :verdicts "No.") 'space:lesson-error)
          "there is no place for the case")
      (ok (signals (space:propose-rule s "owner" "triage" *memory-rule* :cases '("correction/1"))
                   'space:lesson-error)))))

;;; A skill

(defun advised-backend (word)
  "A scripted model that says \"careful\" when what it is shown has WORD, else \"quick\"."
  (llm:make-mock-llm-backend
   :handler (lambda (backend turns &key &allow-other-keys)
              (declare (ignore backend))
              (llm:make-llm-response
               :parts (list (llm:make-llm-text-part
                             :text (if (some (lambda (turn)
                                               (search word (or (llm:turn-text turn) "")))
                                             turns)
                                       "careful"
                                       "quick")))))))

(deftest a-skill-is-tried-and-accepted-before-it-counts
  (with-space-root (root)
    (let ((name (unique "advised")))
      (with-registered-domain
          ((demiurge:make-expert-domain
            :name name
            :catalogue (demiurge:make-cl-dev-catalogue)
            :ks-set (list (demiurge:make-agent-ks
                           :name 'advised
                           :agent (agent:make-ai-agent :name "advised"
                                                       :backend (advised-backend "Look twice"))))))
        (let ((s (learning-space root
                                 (expert-entry "worker" "agent"
                                               (format nil "bundle = \"~a\"" name)
                                               "roles = [\"agent\"]"))))
          (with-open-space (s s)
            (space:space-write s "owner" :prompt "Release it.")
            (space:run-space s :timeout 30)
            (ok (equal "quick" (space:space-read s "owner" :result)))
            (space:correct-entry s "owner" :result "Too quick." :expect '((:has "careful")))
            (ok (equal '(("prompt" "Release it."))
                       (getf (first (space:learning-cases s :expert "worker")) :given)))
            (space:propose-skill s "claude-win" "worker" "Hurry up." :cases '("correction/1"))
            (ok (eq :failed (try-it s 1)))
            (ok (equal "quick" (getf (first (getf (getf (lesson s 1) :trial) :failed)) :got)))
            (space:propose-skill s "claude-win" "worker" "Look twice." :cases '("correction/1"))
            (ok (eq :passed (getf (demiurge/improve:trial-lesson s "claude-win" 2 :trials 2)
                                  :state)))
            (ok (null (space:space-read s "owner" :result)) "a trial changes nothing")
            (space:accept-lesson s "owner" 2)
            (ok (equal '("Look twice.") (space:learned-skills s "worker")))
            (space:space-write s "owner" :prompt "Release it now.")
            (space:run-space s :timeout 30)
            (ok (equal "careful" (space:space-read s "owner" :result)))
            (ok (search "Look twice."
                        (getf (first (last (demiurge:harness-turns s))) :context))
                "the receipt of the turn has it")))))))

(cap:defcapability :lamp "A lamp."
  (:operation look-at-lamp () :doc "Is it on?")
  (:operation break-lamp () :doc "Break it."))

(deftest a-trial-offers-no-tool-that-changes-something
  (demiurge/improve:tag-operation :lamp 'break-lamp :side-effecting)
  (with-space-root (root)
    (let* ((name (unique "armed"))
           (offered '())
           (catalogue (cap:make-capability-catalogue
                       :name :lamps :description "Lamps." :defined-names '(:lamp)))
           (backend (llm:make-mock-llm-backend
                     :handler (lambda (backend turns &key tools &allow-other-keys)
                                (declare (ignore backend turns))
                                (setf offered (mapcar #'llm:llm-tool-name tools))
                                (llm:make-llm-response
                                 :parts (list (llm:make-llm-text-part :text "done")))))))
      (cap:register-capability catalogue (make-instance 'lamp-capability))
      (with-registered-domain
          ((demiurge:make-expert-domain
            :name name
            :catalogue catalogue
            :ks-set (list (demiurge:make-agent-ks
                           :name 'armed
                           :agent (agent:make-ai-agent
                                   :name "armed" :backend backend
                                   :tools (list (agent:make-function-tool
                                                 :name "own" :description "Its own."
                                                 :parameters '()
                                                 :handler (constantly "done"))))))))
        (with-open-space (s (learning-space root
                                            (expert-entry "worker" "agent"
                                                          (format nil "bundle = \"~a\"" name)
                                                          "roles = [\"agent\"]")))
          (space:space-write s "owner" :prompt "Release it.")
          (space:run-space s :timeout 30)
          (space:correct-entry s "owner" :result "No.")
          (space:propose-skill s "claude-win" "worker" "Be careful." :cases '("correction/1"))
          (setf offered '())
          (try-it s 1)
          (ok (equal '("lamp/look-at-lamp") offered)))))))
