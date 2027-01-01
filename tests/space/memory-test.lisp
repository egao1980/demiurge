(in-package #:demiurge/space/tests)

;;; Slice S9 (docs/SPACE-S9.md): memory blocks, the chronicle on the board, and the
;;; reflection expert that condenses the journal.

(defvar *condensed* '()
  "The calls of the function s9-condense, newest first, each (ENTRIES PREVIOUS).")

(defvar *during-condense* nil
  "Called with no arguments by s9-condense while it runs, or NIL.")

(defun told (entries)
  "ENTRIES as a test states them: (name value), oldest first."
  (loop for entry in entries
        collect (list (getf entry :entry) (getf entry :value))))

(defun ensure-condense ()
  "s9-condense says what it was given, so a test sees what a summary knows."
  (setf *condensed* '()
        *during-condense* nil)
  (space:register-expert-function
   "s9-condense"
   (lambda (entries previous)
     (push (list entries previous) *condensed*)
     (when *during-condense* (funcall *during-condense*))
     (format nil "~@[(~a) ~]~{~{~a=~a~}~^ ~}" previous (told entries))))
  (space:register-expert-function "s9-broken"
                                  (lambda (entries previous)
                                    (declare (ignore entries previous))
                                    :no-text)))

(defparameter *memory-policy*
  (let ((head (1+ (position #\Newline *checker-policy*))))
    (concatenate 'string
                 (subseq *checker-policy* 0 head)
                 (lines "  (permit :id agents-remember :action write :resource \"memory/*\" :when (role agent))"
                        "  (permit :id agents-find :action write :resource \"finding\" :when (role agent))")
                 (subseq *checker-policy* head)))
  "The operator rules of the fixture space, and agents may write memory/* and finding.")

(defun memory-space (root entries &key (policy *memory-policy*))
  "The fixture space plus ENTRIES, a list of manifest texts, loaded. Second value: its
directory."
  (ensure-fixture-names)
  (ensure-functions)
  (ensure-checkers)
  (ensure-condense)
  (let* ((name (unique "s9"))
         (dir (make-space-dir root name
                              (apply #'concatenate 'string (fixture-manifest name) entries)
                              "rules/space.policy" policy)))
    (values (space:load-space dir) dir)))

(defun reflection-entry (watch &rest more-lines)
  "The [[expert]] scribe, which keeps memory/summary."
  (apply #'expert-entry "scribe" "reflection"
         (format nil "watch = [~{~s~^, ~}]" watch)
         "section = \"memory/summary\""
         "roles = [\"agent\", \"deriver\"]"
         more-lines))

(defparameter *by-function* "function = \"s9-condense\"")

(defun reflecting-space (root &rest more-lines)
  "scribe condenses finding and plan into memory/summary."
  (memory-space root (list (section-entry "finding")
                           (section-entry "memory/summary")
                           (apply #'reflection-entry '("finding" "plan")
                                  *by-function* more-lines))))

(defun summary (space)
  (board-value space :memory/summary))

(defun write-and-settle (space key &rest values)
  (dolist (value values)
    (space:space-write space "owner" key value))
  (settle space))

(defun rests-on (space &optional (key :memory/summary))
  "What KEY rests on, without the event numbers: (name current versions kept)."
  (loop for reference in (getf (space:entry-justification space key) :from)
        collect (list (getf reference :entry) (getf reference :current)
                      (getf reference :versions) (getf reference :kept))))

(defun compact (space)
  (blackboard-journal:snapshot-blackboard (space:space-board space) :compact t))

(defun errors-of-type (space type)
  "The texts of the errors of TYPE on the board of SPACE, newest first."
  (loop for entry in (bb:blackboard-errors (space:space-board space))
        when (subtypep (getf entry :type) type)
          collect (getf entry :condition)))

;;; Blocks

(deftest a-member-edits-a-block-under-the-gate
  (with-space-root (root)
    (with-open-space (s (memory-space root (list (section-entry "memory/project" "limit = 10"))))
      (ok (equal "short" (space:space-write s "claude-win" :memory/project "short")))
      (ok (equal "claude-win" (space:section-author s :memory/project)))
      (ok (equal "0123456789" (space:space-write s "claude-win" :memory/project "0123456789")))
      (ok (typep (refusal (lambda () (space:space-write s "guest" :memory/project "x")))
                 'space:space-forbidden))
      (flet ((refused (write)
               (handler-case (progn (funcall write) nil)
                 (space:section-schema-error (c) (space:section-schema-error-reason c)))))
        (ok (search "limit" (refused (lambda ()
                                       (space:space-write s "claude-win" :memory/project
                                                          "01234567890")))))
        (ok (refused (lambda () (space:space-write s "claude-win" :memory/project 7))))
        (ok (refused (lambda ()
                       (space:with-space-member (s "claude-win")
                         (bb:write-section (space:space-board s) :memory/project
                                           "01234567890"))))
            "a write straight on the board too"))
      (ok (equal "0123456789" (board-value s :memory/project)))
      (ok (= 10 (space:section-limit (space:find-section s :memory/project))))
      (ok (equal '((:section "memory/project" :limit 10))
                 (getf (space:space-read s "owner" :space/manifest) :limits)))
      (ok (equal '((:section "memory/project" :limit 10))
                 (getf (space:manifest-for-member
                        s "claude-win" (space:space-read s "owner" :space/manifest))
                       :limits))))))

;;; The chronicle

(defvar *model-saw* '()
  "The texts of the turns each call of the scripted model got, newest first.")

(defun scripted-domain (name &key chronicle memory (answer "done"))
  "An expert-domain with one agent knowledge source, prompt -> result, whose model always
says ANSWER. MEMORY: the conversations of the agent are kept."
  (setf *model-saw* '())
  (demiurge:make-expert-domain
   :name name
   :ks-set (list (demiurge:make-agent-ks
                  :name 'scripted
                  :chronicle chronicle
                  :agent (agent:make-ai-agent
                          :name "scripted"
                          :memory (and memory
                                       (conversation-protocol:make-window-memory :window-size 20))
                          :backend (llm:make-mock-llm-backend
                                    :handler (lambda (backend turns &key &allow-other-keys)
                                               (declare (ignore backend))
                                               (push (mapcar #'llm:turn-text turns) *model-saw*)
                                               (llm:make-llm-response
                                                :parts (list (llm:make-llm-text-part
                                                              :text answer))))))))))

(defun chronicle-entries (domain-name &rest more)
  (list* (section-entry "memory/chronicle")
         (expert-entry "worker" "agent" (format nil "bundle = ~s" domain-name)
                       "roles = [\"agent\"]")
         more))

(defun recalled (space text)
  "The texts of the records of worker that TEXT finds."
  (mapcar (lambda (hit) (mem:memory-record-text (mem:memory-hit-record hit)))
          (mem:memory-result-hits
           (mem:query-memory (space:make-space-memory-store space "worker")
                             (mem:make-memory-query :text text :identity "worker")))))

(defun remember (space text &rest more)
  (mem:append-record (space:make-space-memory-store space "worker")
                     (apply #'mem:make-memory-record :text text :identity "worker" more)))

(deftest the-chronicle-of-an-agent-is-on-the-board
  (with-space-root (root)
    (let* ((domain-name (unique "domain"))
           (elsewhere (mem:make-in-memory-store))
           (demiurge:*chronicle-store* elsewhere))
      (with-registered-domain ((scripted-domain domain-name))
        (multiple-value-bind (s dir) (memory-space root (chronicle-entries domain-name))
          (with-open-space (s s)
            (write-and-settle s :prompt "freeze the budget")
            (ok (equal "done" (board-value s :result)))
            (let ((first (board-value s :memory/chronicle/worker/1))
                  (second (board-value s :memory/chronicle/worker/2)))
              (ok (equal '(:user "freeze the budget") (list (getf first :role) (getf first :text))))
              (ok (equal '(:assistant "done") (list (getf second :role) (getf second :text)))))
            (ok (equal "worker" (space:section-author s :memory/chronicle/worker/1)))
            (ok (eq :asserted (space:entry-origin s :memory/chronicle/worker/1)))
            (compact s))
          (with-open-space (again (space:load-space dir))
            (ok (equal '("freeze the budget") (recalled again "budget")))
            (write-and-settle again :prompt "what now")
            (ok (search "freeze the budget" (format nil "~{~a~%~}" (first *model-saw*)))
                "the next turn knows where we are")
            (ok (equal "what now" (getf (board-value again :memory/chronicle/worker/3) :text))))))
      (ok (null (mem:memory-result-hits (mem:query-memory elsewhere "budget")))
          "the store of the image is not used"))))

(deftest a-knowledge-source-keeps-the-chronicle-it-was-given
  (with-space-root (root)
    (let ((domain-name (unique "domain"))
          (own (mem:make-in-memory-store)))
      (with-registered-domain ((scripted-domain domain-name :chronicle own))
        (with-open-space (s (memory-space root (chronicle-entries domain-name)))
          (write-and-settle s :prompt "freeze the budget")
          (ok (eq :gone (board-value s :memory/chronicle/worker/1)))
          (ok (mem:memory-result-hits
               (mem:query-memory own (mem:make-memory-query :text "budget" :identity "scripted")))))))))

(deftest the-chronicle-passes-the-gate
  (with-space-root (root)
    (let ((domain-name (unique "domain")))
      (with-registered-domain ((scripted-domain domain-name))
        (testing "no rule lets the expert write its turns: the turn fails"
          (with-open-space (s (memory-space root (chronicle-entries domain-name)
                                            :policy *checker-policy*))
            (write-and-settle s :prompt "hi")
            (ok (eq :gone (board-value s :result)))
            (ok (null *model-saw*))
            (ok (errors-of-type s 'space:space-forbidden))))
        (with-open-space (s (memory-space root (chronicle-entries domain-name)))
          (remember s "mine")
          (flet ((write-as (member value)
                   (space:space-write s member :memory/chronicle/worker/1 value)))
            (testing "no agent writes in the chronicle of another"
              (ok (equal '(:forbid "chronicle-of-another" "instance")
                         (decide s "claude-win" :write "memory/chronicle/worker/1"))))
            (testing "what is no record is refused, and a person may take one out"
              (ok (signals (write-as "owner" "no record") 'space:section-schema-error))
              (ok (signals (space:with-space-member (s "worker")
                             (bb:write-section (space:space-board s)
                                               :memory/chronicle/worker/1 "no record"))
                           'space:section-schema-error))
              (ok (equal '("mine") (recalled s "mine")))
              (space:with-space-member (s "owner")
                (bb:remove-section (space:space-board s) :memory/chronicle/worker/1))
              (ok (null (recalled s "mine")))))
          (ok (typep (refusal (lambda ()
                                (mem:query-memory (space:make-space-memory-store s "guest") "x")))
                     'space:space-forbidden)))))))

(deftest what-is-said-about-a-record-is-kept
  (with-space-root (root)
    (let ((domain-name (unique "domain")))
      (with-registered-domain ((scripted-domain domain-name))
        (multiple-value-bind (s dir) (memory-space root (chronicle-entries domain-name))
          (with-open-space (s s)
            (let ((store (space:make-space-memory-store s "worker"))
                  (record (remember s "keep this" :role :user)))
              (ok (equal "memory/chronicle/worker/1" (mem:memory-record-id record)))
              (remember s "forget this")
              (remember s "a dead end" :session "draft")
              (mem:mark-priority store (mem:memory-record-id record) :high)
              (ok (signals (mem:mark-priority store "memory/chronicle/worker/99" :high)
                           'mem:memory-not-found))
              (ok (= 1 (length (mem:forget-records
                                store (mem:make-memory-query :text "forget" :identity "worker")))))
              (ok (= 1 (mem:mark-branch-dead store "draft" :identity "worker")))
              (ok (equal "" (getf (board-value s :memory/chronicle/worker/2) :text)))))
          (with-open-space (again (space:load-space dir))
            (ok (equal '("keep this") (recalled again "this")))
            (ok (null (recalled again "dead")))
            (let ((store (space:make-space-memory-store again "worker")))
              (flet ((priority ()
                       (mem:state-entry-priority
                        (first (mem:state-index-entries
                                (mem:current-state store :identity "worker"))))))
                (ok (eq :high (priority)))
                (mem:clear-priority store "memory/chronicle/worker/1")
                (ok (null (priority)))))))))))

;;; Reflection

(deftest a-summary-is-made-from-the-journal-and-says-so
  (with-space-root (root)
    (with-open-space (s (reflecting-space root))
      (space:space-write s "claude-win" :finding "slow")
      (write-and-settle s :finding "slow tests")
      (ok (equal "finding=slow finding=slow tests" (summary s)))
      (destructuring-bind (first second) (first (first *condensed*))
        (ok (equal '("claude-win" :asserted) (list (getf first :author) (getf first :origin))))
        (ok (equal '("owner" :entered) (list (getf second :author) (getf second :origin))))
        (ok (< (getf first :event) (getf second :event)))
        (let ((why (space:entry-justification s :memory/summary)))
          (ok (equal '("scribe" :asserted t)
                     (list (getf why :author) (getf why :origin) (getf why :assumption))))
          (ok (equal (list (list :entry "finding" :event (getf second :event) :current t
                                 :first (getf first :event) :versions 2 :kept 2))
                     (getf why :from)))))
      (write-and-settle s :plan "split them")
      (ok (equal "finding=slow finding=slow tests plan=split them" (summary s))
          "from the journal again, and not from the last summary")
      (ok (null (second (first *condensed*))))
      (ok (equal '(("finding" t 2 2) ("plan" t nil nil)) (rests-on s)))
      (ok (equal '("memory/summary") (space:entry-dependents s :finding)))
      (ok (equal "scribe" (space:section-derived-by s :memory/summary)))
      (ok (typep (refusal (lambda () (space:space-write s "owner" :memory/summary "mine")))
                 'space:space-forbidden)))))

(deftest with-nothing-new-nobody-is-asked
  (with-space-root (root)
    (multiple-value-bind (s dir) (reflecting-space root)
      (with-open-space (s s)
        (write-and-settle s :finding "slow")
        (settle s)
        (ok (= 1 (length *condensed*))))
      (with-open-space (again (space:load-space dir))
        (let ((why (space:entry-justification again :memory/summary))
              (steps (journal-length again)))
          (settle again)
          (ok (= 1 (length *condensed*)))
          (ok (= steps (journal-length again)))
          (ok (equal why (space:entry-justification again :memory/summary)))
          (ok (equal '(("finding" t nil nil)) (rests-on again))))
        (space:space-write again "owner" :finding "fast"))
      (testing "closed before the expert ran"
        (with-open-space (again (space:load-space dir))
          (settle again)
          (ok (equal "finding=slow finding=fast" (summary again))))))))

(deftest it-waits-for-enough-that-is-new
  (with-space-root (root)
    (with-open-space (s (reflecting-space root "every = 3"))
      (write-and-settle s :finding "1" "2")
      (ok (eq :gone (summary s)))
      (write-and-settle s :plan "3")
      (ok (equal "finding=1 finding=2 plan=3" (summary s)))
      (ok (null (space:stale-entries s)))
      (write-and-settle s :finding "4" "5")
      (ok (equal "finding=1 finding=2 plan=3" (summary s)))
      (ok (equal '("memory/summary") (space:stale-entries s)))
      (ok (equal '(("finding" nil 2 2) ("plan" t nil nil)) (rests-on s)))
      (write-and-settle s :finding "6")
      (ok (equal "finding=1 finding=2 plan=3 finding=4 finding=5 finding=6" (summary s)))
      (ok (null (space:stale-entries s))))))

(defun take-off (space key)
  (space:with-space-member (space "owner")
    (bb:remove-section (space:space-board space) key)))

(deftest-parametrize a-summary-goes-with-an-entry-it-read
    ((compacted) :ids ("journal" "compacted")
     (nil)
     (t))
  (with-space-root (root)
    (with-open-space (s (reflecting-space root "every = 2"))
      (flet ((maybe-compact () (when compacted (compact s))))
        (write-and-settle s :finding "wrong")
        (write-and-settle s :plan "p")
        (ok (equal "finding=wrong plan=p" (summary s)))
        (maybe-compact)
        (testing "what is left is condensed at once, and not from the last summary"
          (take-off s :finding)
          (maybe-compact)
          (settle s)
          (ok (equal "plan=p" (summary s)))
          (ok (equal '(("plan" t nil nil)) (rests-on s))))
        (testing "written again before the expert ran, it is another entry"
          (write-and-settle s :finding "bad" "worse")
          (ok (search "finding=bad finding=worse" (summary s)))
          (take-off s :finding)
          (space:space-write s "owner" :finding "right")
          (maybe-compact)
          (settle s)
          (ok (equal "plan=p finding=right" (summary s)))
          (ok (null (second (first *condensed*)))))
        (testing "with nothing left there is no summary"
          (take-off s :finding)
          (take-off s :plan)
          (settle s)
          (ok (eq :gone (summary s))))))))

(deftest what-goes-while-it-works-is-not-written
  (with-space-root (root)
    (with-open-space (s (reflecting-space root))
      (let ((others '()))
        (setf *during-condense*
              (lambda ()
                (setf *during-condense* nil)
                (push (on-another-thread (lambda () (take-off s :finding))) others)))
        (space:space-write s "owner" :finding "wrong")
        (write-and-settle s :plan "p")
        (ok (equal '(t) others) "no lock is held")
        (ok (equal "plan=p" (summary s)))
        (ok (notany (lambda (change) (search "wrong" (getf change :value)))
                    (blackboard-journal:section-changes (space:space-board s)
                                                        :keys '(:memory/summary))))))))

(deftest a-justification-outlives-the-journal-it-was-made-from
  (with-space-root (root)
    (multiple-value-bind (s dir) (reflecting-space root)
      (let (before)
        (with-open-space (s s)
          (write-and-settle s :finding "1" "2" "3")
          (write-and-settle s :plan "p")
          (setf before (space:entry-justification s :memory/summary))
          (compact s))
        (with-open-space (again (space:load-space dir))
          (settle again)
          (ok (= 2 (length *condensed*)) "a compaction is nothing new")
          (let ((after (space:entry-justification again :memory/summary)))
            (ok (equal (getf (first (getf before :from)) :event)
                       (getf (first (getf after :from)) :event)))
            (ok (equal '(("finding" t 3 1) ("plan" t nil nil)) (rests-on again)))
            (ok (equal (getf before :event) (getf after :event))))
          (ok (null (space:stale-entries again)))
          (testing "the last summary stands in for what is gone"
            (write-and-settle again :finding "4")
            (ok (equal "(finding=1 finding=2 finding=3 plan=p) finding=3 plan=p finding=4"
                       (summary again)))
            (ok (equal '(("finding" t 4 2) ("plan" t nil nil)) (rests-on again)))
            (ok (eql (getf (first (getf before :from)) :first)
                     (getf (first (getf (space:entry-justification again :memory/summary) :from))
                           :first)))))))))

(deftest a-budget-leaves-the-old-entries-to-the-last-summary
  (with-space-root (root)
    (with-open-space (s (reflecting-space root "budget = 10"))
      (write-and-settle s :finding "aaaaa" "bbbbb")
      (ok (equal "finding=aaaaa finding=bbbbb" (summary s)))
      (write-and-settle s :plan "ccccc")
      (ok (equal "(finding=aaaaa finding=bbbbb) finding=bbbbb plan=ccccc" (summary s)))
      (ok (equal '(("finding" t 2 2) ("plan" t nil nil)) (rests-on s)))
      (testing "one that does not fit alone is not cut"
        (let ((last (summary s)))
          (write-and-settle s :plan "ccccccccccc")
          (ok (equal last (summary s)))
          (ok (equal '("memory/summary") (space:stale-entries s)))
          (ok (search "budget" (first (errors-of-type s 'space:reflection-failed)))))))))

(deftest a-failure-keeps-the-last-summary
  (with-space-root (root)
    (with-open-space (s (memory-space root (list (section-entry "finding")
                                                 (section-entry "memory/summary" "limit = 12")
                                                 (reflection-entry '("finding") *by-function*))))
      (write-and-settle s :finding "a")
      (ok (equal "finding=a" (summary s)))
      (write-and-settle s :finding "too long")
      (ok (equal "finding=a" (summary s)))
      (ok (errors-of-type s 'space:section-schema-error))
      (ok (equal '("memory/summary") (space:stale-entries s)))
      (testing "but not one that rests on what is gone"
        (take-off s :finding)
        (write-and-settle s :finding "much too long")
        (ok (eq :gone (summary s)))))
    (with-open-space (s (memory-space root (list (section-entry "finding")
                                                 (section-entry "memory/summary")
                                                 (reflection-entry
                                                  '("finding") "function = \"s9-broken\""))))
      (write-and-settle s :finding "a")
      (ok (eq :gone (summary s)))
      (ok (errors-of-type s 'space:reflection-failed)))))

(deftest a-summary-may-be-checked
  (with-space-root (root)
    (with-open-space (s (memory-space root (list (section-entry "finding")
                                                 (section-entry "s5f/limit")
                                                 (checked-entry "memory/summary" '("short"))
                                                 (checker-entry "short" "s5f-short" "s5f/limit")
                                                 (reflection-entry '("finding") *by-function*))))
      (space:space-write s "owner" :s5f/limit 9)
      (write-and-settle s :finding "a")
      (ok (equal "finding=a" (summary s)))
      (ok (= 1 (length (checks s :memory/summary))))
      (ok (null (getf (space:entry-justification s :memory/summary) :assumption)))
      (ok (equal '(("finding" t nil nil)) (rests-on s)))
      (write-and-settle s :finding "b")
      (ok (equal "finding=a" (summary s)))
      (ok (proposal s "memory/summary")))))

(deftest it-reads-only-what-its-expert-may-read
  (with-space-root (root)
    (with-open-space (s (memory-space root (list (section-entry "memory/summary")
                                                 (reflection-entry '("secrets/k" "plan")
                                                                   *by-function*))))
      (write-and-settle s :plan "p")
      (ok (equal "plan=p" (summary s)))
      (write-and-settle s :secrets/k "k")
      (ok (equal "plan=p" (summary s)))
      (ok (= 1 (length *condensed*)))
      (ok (errors-of-type s 'space:space-forbidden)))))

(deftest a-reflection-on-the-chronicle
  (with-space-root (root)
    (let ((domain-name (unique "domain")))
      (with-registered-domain ((scripted-domain domain-name))
        (with-open-space (s (memory-space
                             root (chronicle-entries
                                   domain-name
                                   (section-entry "memory/summary")
                                   (reflection-entry '("memory/chronicle") *by-function*
                                                     "every = 2"))))
          (write-and-settle s :prompt "freeze")
          (ok (equal '(("memory/chronicle/worker/1" "user: freeze")
                       ("memory/chronicle/worker/2" "assistant: done"))
                     (told (first (first *condensed*)))))
          (ok (equal '(("memory/chronicle/worker/1" t nil nil)
                       ("memory/chronicle/worker/2" t nil nil))
                     (rests-on s)))
          (testing "a forgotten record takes the summary with it"
            (mem:forget-records (space:make-space-memory-store s "worker")
                                (mem:make-memory-query :text "freeze" :identity "worker"))
            (settle s)
            (ok (equal '(("memory/chronicle/worker/2" "assistant: done"))
                       (told (first (first *condensed*)))))
            (ok (null (second (first *condensed*))))
            (ok (equal '(("memory/chronicle/worker/2" t nil nil)) (rests-on s)))))))))

;;; A model condenses

(defun modelled-space (root domain-name &rest more-lines)
  (memory-space root (list (section-entry "finding")
                           (section-entry "memory/summary" "limit = 40")
                           (apply #'reflection-entry '("finding")
                                  (format nil "bundle = \"~a@1\"" domain-name) more-lines))))

(deftest a-model-condenses-in-a-turn-of-its-harness
  (with-space-root (root)
    (let ((domain-name (unique "domain")))
      (with-registered-domain ((scripted-domain domain-name :answer "Tests are slow."))
        (multiple-value-bind (s dir) (modelled-space root domain-name)
          (with-open-space (s s)
            (space:space-write s "claude-win" :finding "the tests take an hour")
            (settle s)
            (ok (equal "Tests are slow." (summary s)))
            (ok (eq :asserted (space:entry-origin s :memory/summary)))
            (let ((prompt (format nil "~{~a~%~}" (first *model-saw*))))
              (ok (search "the tests take an hour" prompt))
              (ok (search "claude-win" prompt))
              (ok (search "40 characters" prompt)))
            (let ((turns (demiurge:harness-turns s)))
              (ok (= 1 (length turns)))
              (ok (equal "scribe" (getf (first turns) :expert)))))
          (with-open-space (again (space:load-space dir))
            (settle again)
            (ok (= 1 (length *model-saw*)) "opening asks no model again")
            (compact again)
            (write-and-settle again :finding "an hour and a half" "two hours")
            (compact again)
            (write-and-settle again :finding "three hours")
            (ok (search "Tests are slow." (format nil "~{~a~%~}" (first *model-saw*)))
                "it gets the last summary for what is gone")))))
    (testing "a bundle nobody registered"
      (let ((s (modelled-space root (unique "nobody"))))
        (ok (signals (space:open-space s) 'demiurge:unknown-expert))
        (with-open-space (s (handler-bind ((demiurge:unknown-expert
                                             (lambda (c)
                                               (declare (ignore c))
                                               (invoke-restart 'space:skip-expert))))
                              (space:open-space s)))
          (ok (null (space:space-running-experts s))))))))

(deftest a-model-does-not-remember-what-was-withdrawn
  (with-space-root (root)
    (let ((domain-name (unique "domain")))
      (with-registered-domain ((scripted-domain domain-name :memory t))
        (with-open-space (s (modelled-space root domain-name))
          (write-and-settle s :finding "it is the cache")
          (take-off s :finding)
          (write-and-settle s :finding "it is the disk")
          (ok (= 2 (length *model-saw*)))
          (let ((seen (format nil "~{~a~%~}" (first *model-saw*))))
            (ok (search "it is the disk" seen))
            (ok (null (search "it is the cache" seen)))))))))

;;; The manifest

(defun memory-refusal (entries)
  (with-space-root (root)
    (handler-case (progn (memory-space root entries) nil)
      (space:space-manifest-error (c) (princ-to-string c)))))

(deftest-parametrize a-reflection-entry-is-checked-at-load
    ((part lines) :ids ("function" "both" "unregistered" "watch" "section" "undeclared"
                        "itself" "every" "budget" "handoff" "rules")
     ("function" '("watch = [\"plan\"]" "section = \"memory/summary\""))
     ("bundle" '("watch = [\"plan\"]" "section = \"memory/summary\""
                 "function = \"s9-condense\"" "bundle = \"x\""))
     ("s9-nobody" '("watch = [\"plan\"]" "section = \"memory/summary\""
                    "function = \"s9-nobody\""))
     ("watch" '("section = \"memory/summary\"" "function = \"s9-condense\""))
     ("section" '("watch = [\"plan\"]" "function = \"s9-condense\""))
     ("memory/other" '("watch = [\"plan\"]" "section = \"memory/other\""
                       "function = \"s9-condense\""))
     ("cycle" '("watch = [\"memory/summary\"]" "section = \"memory/summary\""
                "function = \"s9-condense\""))
     ("every" '("watch = [\"plan\"]" "section = \"memory/summary\""
                "function = \"s9-condense\"" "every = 0"))
     ("budget" '("watch = [\"plan\"]" "section = \"memory/summary\""
                 "function = \"s9-condense\"" "budget = 0"))
     ("on-impasse" '("watch = [\"plan\"]" "section = \"memory/summary\""
                     "function = \"s9-condense\"" "on-impasse = true"))
     ("rules" '("watch = [\"plan\"]" "section = \"memory/summary\""
                "function = \"s9-condense\"" "rules = \"x.dl\"")))
  (let ((report (memory-refusal (list (section-entry "memory/summary")
                                      (section-entry "space/impasse")
                                      (apply #'expert-entry "scribe" "reflection" lines)))))
    (ok (and report (search part report)) (princ-to-string report))))

(deftest the-keys-of-memory-are-checked-at-load
  (flet ((refused (part &rest entries)
           (let ((report (memory-refusal entries)))
             (ok (and report (search part report)) (princ-to-string report)))))
    (refused "limit" (section-entry "memory/project" "limit = 0"))
    (refused "every" (section-entry "total")
             (function-entry "adder" "s5a-count" '("collab/tasks") "total")
             (expert-entry "a" "agent" "every = 2"))
    (refused "merge" (section-entry "memory/summary" "merge = \"union\"")
             (reflection-entry '("plan") *by-function*))))
