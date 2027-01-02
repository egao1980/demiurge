(in-package #:demiurge/space/tests)

;;; Drafts, slice D1 (docs/DRAFTS.md, sections 1, 3, 4 and 5): a draft is a space of
;;; its own, and nothing with an effect runs in it. The refusals come first.

(defparameter *tool-name* "lisp-dev/lookup-symbol")

(defparameter *draft-policy*
  (let ((head (1+ (position #\Newline *deriver-policy*))))
    (concatenate 'string
                 (subseq *deriver-policy* 0 head)
                 (lines "  (permit :id agents-draft :action open :resource \"space/draft\" :when (role agent))"
                        "  (permit :id agents-checked :action write :resource \"checked\" :when (role agent))"
                        "  (permit :id agents-start :action start-image :when (role agent))")
                 (subseq *deriver-policy* head)))
  "The operator rules of the fixture space with derivers, and agents that may open drafts.")

(defun draft-space-dir (root policy entries)
  (ensure-fixture-names)
  (ensure-functions)
  (let ((name (unique "drafted")))
    (make-space-dir root name
                    (apply #'concatenate 'string (fixture-manifest name) entries)
                    "rules/space.policy" policy)))

(defun drafted-space (root &rest entries)
  "The fixture space with drafts, an agent codex, and ENTRIES, loaded."
  (space:load-space
   (draft-space-dir root *draft-policy*
                    (list* (section-entry "space/draft")
                           (section-entry "count")
                           (lines "[[member]]" "name = \"codex\"" "kind = \"agent\""
                                  "roles = [\"agent\"]")
                           entries))))

(defmacro with-draft ((space draft id &rest entries) &body body)
  "SPACE is open with a plan and two tasks; claude-win has opened DRAFT, number ID."
  (let ((root (gensym "ROOT")))
    `(with-space-root (,root)
       (with-open-space (,space (drafted-space ,root ,@entries))
         (space:space-write ,space "owner" :plan "as it was")
         (space:space-write ,space "owner" :collab/tasks '("a" "b"))
         (settle ,space)
         (let* ((,id (space:open-draft ,space "claude-win" :title "Two more"))
                (,draft (space:draft-space ,space ,id)))
           (declare (ignorable ,id ,draft))
           ,@body)))))

(defun intended (space id)
  "The intended calls of the draft ID as its opener sees them, as (TOOL BY)."
  (mapcar (lambda (call) (list (getf call :tool) (getf call :by)))
          (getf (space:draft-changes space "owner" id) :intended)))

(defun journaled (space)
  "The number of events in the journal of SPACE, of any kind."
  (let ((board (space:space-board space)))
    (length (task-protocol:journal-events (blackboard-journal:board-journal board)
                                          (blackboard-journal:board-journal-task board)))))

(defun on-the-board (space)
  "The sections of SPACE but the record of its drafts, with their events."
  (let ((board (space:space-board space)))
    (sort (loop for key in (bb:list-sections board)
                for name = (string-downcase key)
                unless (eql 0 (search "space/draft" name))
                  collect (list name (bb:read-section board key)
                                (values (blackboard-journal:section-last-event board key))))
          #'string< :key #'first)))

(defun draft-directory (space id)
  (merge-pathnames (format nil "drafts/~a/" id) (space:space-directory space)))

;;; Case 1: a tool with an effect, on every way to one

(deftest-parametrize a-tool-with-an-effect-does-not-run-in-a-draft
    ((effects runs-p)
     (nil nil)
     (:writes nil)
     (:network nil)
     (:runs nil)
     ('(:reads :network) nil)
     ('(:reads :writes) nil)
     (:pure t)
     (:reads t))
    (with-draft (s draft id)
    (let* ((runs 0)
           (condition (signalled 'space:space-forbidden
                                 (lambda ()
                                   (space:space-call-tool
                                    draft "claude-win" *tool-name* '(:name "car")
                                    (lambda (request) (declare (ignore request)) (incf runs))
                                    :effects effects)))))
      (cond (runs-p
             (ok (null condition))
             (ok (= 1 runs))
             (ok (null (intended s id))))
            (t
             (ok condition)
             (ok (search "This is a draft" (princ-to-string condition)) "it says what to do instead")
             (ok (= 0 runs))
             (ok (equal `((,*tool-name* "claude-win")) (intended s id)))
             (ok (equal '(:name "car")
                        (getf (first (getf (space:draft-changes s "claude-win" id) :intended))
                              :arguments)))
             (ok (null (space:space-tool-calls draft)))))
      (ok (null (space:space-tool-calls s)) "the space has no such call"))))

(deftest the-owner-calls-nothing-with-an-effect-either
  (with-draft (s draft id)
    (ok (signals (space:space-call-tool draft "owner" *tool-name* '() #'identity :effects :writes)
                 'space:space-forbidden))
    (ok (equal `((,*tool-name* "owner")) (intended s id)))))

(deftest a-call-the-space-forbids-is-not-an-intended-one
  (with-draft (s draft id)
    (ok (signals (space:space-call-tool draft "claude-win" "collab/post" '() #'identity
                                        :effects :writes)
                 'space:space-forbidden))
    (ok (signals (space:space-call-tool draft "owner" "nobody/granted" '() #'identity
                                        :effects :writes)
                 'space:space-forbidden))
    (ok (null (intended s id)))))

(deftest the-gate-alone-refuses-and-notes-a-call
  ;; A peer's tool, a skill, an asynchronous tool and the tool collab are asked at the
  ;; gate and do not go through SPACE-CALL-TOOL.
  (with-draft (s draft id)
    (ok (signals (space:require-space-permission draft "claude-win" :call *tool-name*
                                                 :arguments '(:name "car"))
                 'space:space-forbidden))
    (ok (equal `((,*tool-name* "claude-win")) (intended s id)))
    (ok (space:require-space-permission draft "claude-win" :call *tool-name* :effects '(:reads)))
    (ok (= 1 (length (intended s id))))))

(deftest asking-for-a-call-does-not-get-it-run-in-a-draft
  (with-draft (s draft id)
    (space:accept-policy s (policy:parse-policy
                            '(defpolicy "ask" ()
                              (ask :id "ask" :action "call")
                              (default (permit :id "rest")))))
    (let ((runs 0))
      (dolist (effects '(:pure :writes))
        (ok (signals (space:space-call-tool draft "claude-win" *tool-name* '()
                                            (lambda (request) (declare (ignore request)) (incf runs))
                                            :effects effects :wait-for-approval t)
                     'space:space-forbidden)))
      (ok (= 0 runs))
      (ok (= 2 (length (intended s id))))
      (ok (null (space:space-approvals draft "owner")) "nobody was asked")
      (ok (null (space:space-approvals s "owner"))))))

(deftest other-actions-with-an-effect-are-refused-in-a-draft
  (with-draft (s draft id)
    (ok (eq :permit (effect s "owner" :start-image "repl/new")))
    (loop for (action resource) in '((:start-image "repl/new") (:attach-instance "instance")
                                     (:anything-new "x") (:open "space/draft"))
          do (ok (eq :forbid (effect draft "owner" action resource)) (string action)))))

(defvar *reached* nil "The space the code of an expert reaches for, out of its draft.")

(defvar *tried* nil "What came of each try: a condition type, or :DONE.")

(defun reaching-function (value)
  "An expert's function that tries every way to an effect in *REACHED*."
  (let ((space *reached*))
    (when space
      (flet ((try (name function)
               (push (list name (handler-case (progn (funcall function) :done)
                                  (error (condition) (type-of condition))))
                     *tried*)))
        (try :call (lambda ()
                     (space:space-call-tool space "owner" *tool-name* '() (constantly 1)
                                            :effects :writes)))
        (try :pure-call (lambda ()
                          (space:space-call-tool space "owner" *tool-name* '()
                                                 (constantly 1) :effects :pure)))
        (try :write (lambda () (space:space-write space "owner" :result "from a draft")))
        (try :raw-write (lambda ()
                          (space:with-space-member (space "owner")
                            (bb:write-section (space:space-board space) :result "from a draft"))))
        (try :run (lambda () (space:run-space space :timeout 1)))
        (try :open (lambda () (space:open-draft space "owner" :title "another")))
        (try :close (lambda () (space:close-draft space "owner" 1))))))
  (if (listp value) (length value) 0))

(deftest-parametrize the-code-of-an-expert-does-not-reach-out-of-its-draft
    ((way) (:expert) (:checker)) (space:register-expert-function "d1-reaching" 'reaching-function)
  (space:register-section-checker "d1-reaching" (lambda (value) (reaching-function value) t))
  (with-draft (s draft id
                 (section-entry "reached")
                 (section-entry "checked" "checkers = [\"reaching\"]")
                 (lines "[[checker]]" "name = \"reaching\"" "function = \"d1-reaching\"")
                 (function-entry "reacher" "d1-reaching" '("collab/tasks") "reached"))
    (settle draft)
    (let ((before (journaled s)))
      ;; experts run on threads of their own, which see global values only
      (setf *reached* s
            *tried* '())
      (unwind-protect
           (ecase way
             (:expert
              (space:space-write draft "claude-win" :collab/tasks '("c"))
              (settle draft)
              (ok (equal 3 (bb:read-section (space:space-board draft) :reached)) "it ran"))
             (:checker
              (ok (equal "x" (space:space-write draft "claude-win" :checked "x")))))
        (setf *reached* nil))
      (ok (= 7 (length *tried*)) "each way was tried")
      (loop for (name came) in *tried*
            do (ok (subtypep came 'space:space-error) (format nil "~a: ~a" name came)))
      (ok (= before (journaled s)) "the space has no new event")
      (ok (null (bb:read-section (space:space-board s) :result)))
      (ok (member `(,*tool-name* "owner") (intended s id) :test #'equal)))))

(deftest-parametrize a-harness-turn-in-a-draft-has-no-effect
    ((tool argument ran-p)
     ("s5g-lab/s5g-square" "n" t)
     ("s5g-lab/s5g-dice" "sides" t)
     ("s5g-lab/s5g-plain" "n" nil))
  (ensure-fixture-names)
  (setf *s5g-runs* nil)
  (let* ((catalogue (cap:make-capability-catalogue :name :s5g-lab))
         (name (unique "lab"))
         (domain (progn
                   (cap:register-capability catalogue (make-instance 's5g-lab-capability))
                   (demiurge:make-expert-domain
                    :name name
                    :catalogue catalogue
                    :ks-set (list (demiurge:make-agent-ks
                                   :name 'lab-worker
                                   :agent (agent:make-ai-agent
                                           :name "lab-worker"
                                           :backend (calling-backend
                                                     (list (list tool argument 7))))))))))
    (with-registered-domain (domain)
      (with-space-root (root)
        (with-open-space
            (s (space:load-space
                (draft-space-dir
                 root *lab-policy*
                 (list *lab-tools*
                       (section-entry "space/draft")
                       (expert-entry "lab-worker" "agent"
                                     (format nil "bundle = \"~a@1\"" name)
                                     "roles = [\"agent\"]")))))
          (let* ((id (space:open-draft s "owner" :title "a turn"))
                 (draft (space:draft-space s id))
                 (before (journaled s)))
            ;; D1 starts no agent in a draft: its knowledge source is put there by hand
            (demiurge:register-expert-ks (space:space-board draft) domain)
            (ask-worker draft "go")
            (ok (= (if ran-p 1 0) (length *s5g-runs*)))
            (ok (equal (if ran-p '() (list (list tool "lab-worker"))) (intended s id)))
            (ok (= before (journaled s)))))))))

(deftest no-child-with-tools-of-its-own-takes-a-turn-in-a-draft
  (with-draft (s draft id)
    (let ((child (make-instance 's4-child)))
      (ok (signals (demiurge:run-harness-turn (make-instance 'demiurge:acp-harness :agent child)
                                              draft "owner" (list :prompt "go"))
                   'space:draft-error))
      (ok (null (s4-answers child)) "it was not asked"))))

(deftest the-tool-space-has-no-way-around-a-draft
  (with-draft (s draft id)
    (let ((server (serve:make-space-server (list draft) :approval-timeout 1))
          (before (journaled s)))
      (unwind-protect
           (flet ((failed (&rest call)
                    (nth-value 1 (apply #'call-as "claude-win" server call))))
             (ok (not (failed "op" "write" "key" "collab/tasks" "value" "(\"z\")")))
             (ok (failed "op" "write" "key" "result" "value" "\"z\""))
             (ok (failed "op" "write" "key" "space/intended" "value" "()"))
             (ok (failed "op" "read" "key" "secrets/k"))
             (ok (failed "op" "read" "key" "space/base")))
        (serve:stop-space-server server))
      (ok (= before (journaled s))))))

;;; Case 2: what the policy forbids stays forbidden

(deftest a-write-the-space-forbids-is-forbidden-in-a-draft
  (with-draft (s draft id (function-entry "counter" "s5a-count" '("collab/tasks") "count"))
    (dolist (key '("result" "secrets/k" "count" "space/draft" "space/draft/1" "space/base"
                   "space/intended" "space/manifest" "approval/1" "member.codex/x"))
      (ok (signals (space:space-write draft "claude-win" key "x") 'space:space-forbidden) key)
      (ok (signals (space:with-space-member (draft "claude-win")
                     (bb:write-section (space:space-board draft)
                                       (intern (string-upcase key) :keyword) "x"))
                   'space:space-forbidden)
          (format nil "~a on the board" key)))
    (ok (signals (bb:write-section (space:space-board draft) :plan "x") 'space:space-forbidden)
        "nobody writes")
    (ok (equal "as it was" (space:space-read draft "claude-win" :plan)))
    (ok (null (getf (space:draft-changes s "claude-win" id) :changes)))))

(deftest a-policy-accepted-later-holds-in-a-draft
  (with-draft (s draft id)
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (space:accept-policy s (policy:parse-policy
                            '(defpolicy "frozen" () (forbid :id "frozen" :action "write"))))
    (ok (signals (space:space-write draft "claude-win" :collab/tasks '("d"))
                 'space:space-forbidden))))

(deftest an-ask-on-a-write-waits-for-the-end
  (with-draft (s draft id)
    (ok (equal "mine" (space:space-write draft "claude-win" :plan "mine")) "nobody is asked")
    (ok (equal '(:key "plan" :asked t)
               (let ((change (first (getf (space:draft-changes s "claude-win" id) :changes))))
                 (list :key (getf change :key) :asked (getf change :asked)))))
    (space:with-space-member (draft "claude-win")
      (bb:write-section (space:space-board draft) :plan "mine too"))
    (ok (getf (first (getf (space:draft-changes s "claude-win" id) :changes)) :asked))
    (space:space-write draft "owner" :collab/tasks '("c"))
    (ok (equal '(nil t)
               (mapcar (lambda (change) (getf change :asked))
                       (getf (space:draft-changes s "claude-win" id) :changes))))
    (ok (null (space:space-approvals draft "owner")))))

;;; Case 10: what cannot be opened

(deftest no-more-drafts-than-the-limit
  (with-space-root (root)
    (with-open-space (s (drafted-space root (lines "[drafts]" "open = 2")))
      (let ((first (space:open-draft s "claude-win" :title "one")))
        (space:open-draft s "claude-win" :title "two")
        (let ((condition (signalled 'space:space-forbidden
                                    (lambda () (space:open-draft s "claude-win" :title "three")))))
          (ok condition)
          (ok (search "enough-drafts" (princ-to-string condition))))
        (ok (space:open-draft s "codex" :title "for each member"))
        (space:close-draft s "claude-win" first)
        (ok (space:open-draft s "claude-win" :title "three")))
      (ok (signals (space:open-draft s "guest" :title "no rule") 'space:space-forbidden))
      (ok (= 3 (length (space:space-drafts s)))))))

(deftest several-threads-do-not-pass-the-limit
  (with-space-root (root)
    (with-open-space (s (drafted-space root (lines "[drafts]" "open = 2")))
      (let ((ids (mapcar #'bt2:join-thread
                         (loop repeat 6
                               collect (bt2:make-thread
                                        (lambda ()
                                          (handler-case (space:open-draft s "claude-win" :title "x")
                                            (space:space-forbidden () nil))))))))
        (ok (equal '(1 2) (sort (remove nil ids) #'<)))))))

(deftest some-spaces-have-no-drafts
  (with-draft (s draft id)
    (ok (signals (space:open-draft draft "owner" :title "of a draft") 'space:draft-error)))
  (with-open-fixture (s root)
    (ok (signals (space:open-draft s "owner" :title "not declared") 'space:draft-error))
    (ok (not (uiop:directory-exists-p (merge-pathnames "drafts/" (space:space-directory s))))))
  (ok (signals (space:open-draft (space:make-anonymous-space) "owner" :title "x")
               'space:draft-error)))

(deftest-parametrize the-limits-are-checked-at-load
    ((text) ("open = 0") ("open = -1") ("open = \"many\"") ("days = 0") ("days = \"week\"")) (with-space-root (root)
    (ok (signals (drafted-space root (lines "[drafts]" text)) 'space:space-manifest-error))))

;;; Case 11: who costs money does not run

(deftest an-expert-that-asks-a-model-is-not-started-in-a-draft
  (let ((asked 0)
        (ensured (ensure-fixture-names))
        (domain-name (unique "lab")))
    (declare (ignore ensured))
    (with-registered-domain
        ((demiurge:make-expert-domain
          :name domain-name
          :ks-set (list (demiurge:make-agent-ks
                         :name 'd1-worker
                         :agent (agent:make-ai-agent
                                 :name "d1-worker"
                                 :backend (calling-backend '() (lambda () (incf asked))))))))
      (with-draft (s draft id
                   (expert-entry "worker" "agent" (format nil "bundle = \"~a@1\"" domain-name)
                                 "roles = [\"agent\"]")
                   (function-entry "counter" "s5a-count" '("collab/tasks") "count"))
        (ok (equal '("worker" "counter") (space:space-running-experts s)))
        (ok (equal '("counter") (space:space-running-experts draft)))
        (space:space-write draft "owner" :prompt "go")
        (settle draft)
        (ok (= 0 asked))
        (ok (null (space:space-read draft "owner" :result)))))))

;;; The space does not change

(deftest a-draft-changes-nothing-in-the-space-but-its-record
  (with-space-root (root)
    (with-open-space (s (drafted-space root
                                       (section-entry "space/impasse")
                                       (function-entry "counter" "s5a-count"
                                                       '("collab/tasks") "count")))
      (space:space-write s "owner" :collab/tasks '("a" "b"))
      (settle s)
      (let* ((board (on-the-board s))
             (events (journaled s))
             (id (space:open-draft s "claude-win" :title "Two more"))
             (draft (space:draft-space s id))
             (opened (journaled s)))
        (ok (= 1 (- opened events)) "opening it is one event")
        (space:space-write draft "claude-win" :collab/tasks '("c" "d"))
        (space:space-write draft "claude-win" :plan "another")
        (ignore-errors (space:space-call-tool draft "claude-win" *tool-name* '() #'identity))
        (settle draft)
        (space:draft-changes s "claude-win" id)
        (space:space-drafts s)
        (space:close-space draft)
        (space:draft-space s id)
        (ok (equal board (on-the-board s)))
        (settle s)
        (ok (equal board (on-the-board s)))
        (let ((before (journaled s)))
          (space:ready-draft s "claude-win" id "Fits the budget.")
          (ok (= 1 (- (journaled s) before))))
        (space:close-draft s "claude-win" id)
        (settle s)
        (ok (equal board (on-the-board s)))
        (ok (every (lambda (change)
                     (eql 0 (search "space/draft" (string-downcase (getf change :key)))))
                   (space:space-changes s :after opened)))))))

;;; What is in it

(deftest derived-sections-follow-the-candidate
  (with-draft (s draft id
               (section-entry "status")
               (function-entry "counter" "s5a-count" '("collab/tasks") "count")
               (function-entry "reporter" "s5a-status" '("plan" "count") "status"))
    (ok (equal 2 (space:space-read draft "owner" :count)) "copied")
    (space:space-write draft "claude-win" :collab/tasks '("c" "d"))
    (settle draft)
    (ok (equal 4 (space:space-read draft "owner" :count)))
    (ok (equal "as it was: 4 open" (space:space-read draft "owner" :status)))
    (ok (equal 2 (space:space-read s "owner" :count)))
    (let ((difference (space:draft-changes s "claude-win" id)))
      (ok (equal '(("collab/tasks" :write ("a" "b" "c" "d") ("a" "b") "claude-win"))
                 (mapcar (lambda (change)
                           (mapcar (lambda (field) (getf change field))
                                   '(:key :kind :value :was :by)))
                         (getf difference :changes))))
      (ok (equal '(("count" 4 2) ("status" "as it was: 4 open" "as it was: 2 open"))
                 (mapcar (lambda (change)
                           (mapcar (lambda (field) (getf change field)) '(:key :value :was)))
                         (getf difference :follows)))))))

(deftest an-expert-runs-once-for-what-a-draft-starts-with
  (with-draft (s draft id (function-entry "counter" "s5a-counting" '("collab/tasks") "count"))
    (let ((calls (car *calls*)))
      (settle draft)
      (ok (= 1 (- (car *calls*) calls)))
      (ok (null (getf (space:draft-changes s "claude-win" id) :follows))))))

(deftest a-draft-does-not-follow-the-space
  (with-draft (s draft id)
    (space:space-write s "owner" :plan "moved")
    (ok (equal "as it was" (space:space-read draft "owner" :plan)))
    (let ((difference (space:draft-changes s "claude-win" id)))
      (ok (null (getf difference :changes)))
      (ok (equal '("plan") (getf difference :moved))))))

(deftest a-section-put-back-is-no-change
  (with-draft (s draft id)
    (space:space-write draft "claude-win" :plan "other")
    (space:space-write draft "claude-win" :plan "as it was")
    (ok (null (getf (space:draft-changes s "claude-win" id) :changes)))
    (space:with-space-member (draft "owner")
      (bb:remove-section (space:space-board draft) :plan))
    (ok (equal '(("plan" :remove "as it was" "owner"))
               (mapcar (lambda (change)
                         (mapcar (lambda (field) (getf change field)) '(:key :kind :was :by)))
                       (getf (space:draft-changes s "claude-win" id) :changes))))))

(deftest what-a-draft-does-not-copy
  (with-space-root (root)
    (with-open-space (s (drafted-space root (section-entry "space/control/focus")
                                       (section-entry "space/impasse")))
      (space:space-write s "owner" :space/control/focus '("plan"))
      (space:space-write s "owner" :member.owner/note "kept")
      (space:open-draft s "owner" :title "first")
      (let* ((draft (space:draft-space s (space:open-draft s "owner" :title "second")))
             (names (mapcar #'string-downcase (bb:list-sections (space:space-board draft)))))
        (ok (subsetp '("space/control/focus" "member.owner/note" "space/manifest") names
                     :test #'string=))
        (ok (notany (lambda (name)
                      (some (lambda (prefix) (eql 0 (search prefix name)))
                            '("space/draft" "space/impasse" "approval/" "space/lesson"
                              "space/authors")))
                    names))))))

;;; Who sees it

(deftest a-draft-shows-nobody-more-than-the-space
  (with-draft (s draft id)
    (space:space-write s "owner" :secrets/k "hunter2")
    (let* ((id (space:open-draft s "claude-win" :title "with a secret in it"))
           (draft (space:draft-space s id)))
      (ok (equal "hunter2" (space:space-read draft "owner" :secrets/k)) "it is copied")
      (dolist (member '("owner" "claude-win" "codex" "guest" "nobody"))
        (dolist (key (append (bb:list-sections (space:space-board draft))
                             (bb:list-sections (space:space-board s))))
          (ok (or (not (space:section-readable-p draft member key))
                  (space:section-readable-p s member key))
              (format nil "~a ~a" member key))))
      (ok (signals (space:space-read draft "claude-win" :secrets/k) 'space:space-forbidden))
      (ok (signals (space:space-read draft "owner" :space/base) 'space:space-forbidden)
          "it names every section")
      (space:space-write draft "owner" :secrets/k "hunter3")
      (let ((seen (space:draft-changes s "claude-win" id)))
        (ok (null (getf seen :changes)))
        (ok (= 1 (getf seen :hidden)) "only the number is told")
        (ok (not (search "hunter" (princ-to-string seen))))
        (ok (not (search "secrets" (string-downcase (princ-to-string seen))))))
      (space:space-write s "owner" :secrets/k "hunter4")
      (ok (not (search "secrets" (string-downcase
                                  (princ-to-string (space:draft-changes s "claude-win" id))))))
      (ok (equal '("secrets/k") (mapcar (lambda (change) (getf change :key))
                                        (getf (space:draft-changes s "owner" id) :changes)))))))

(deftest an-intended-call-of-another-is-told-without-its-arguments
  (with-draft (s draft id)
    (ignore-errors (space:space-call-tool draft "owner" *tool-name* '(:name "hunter2") #'identity))
    (let ((call (first (getf (space:draft-changes s "claude-win" id) :intended))))
      (ok (equal *tool-name* (getf call :tool)))
      (ok (not (search "hunter2" (princ-to-string call)))))
    (ok (signals (space:space-read draft "claude-win" :space/intended) 'space:space-forbidden))
    (ok (search "hunter2" (princ-to-string (getf (space:draft-changes s "owner" id) :intended))))))

(deftest another-member-needs-a-rule
  (with-draft (s draft id)
    (ok (equal "as it was" (space:space-read draft "codex" :plan)) "agents may read everything")
    (space:accept-policy s (policy:parse-policy
                            '(defpolicy "private" ()
                              (forbid :id "private" :action "read" :resource "space/draft/*"
                                      :when (member "codex")))))
    (ok (signals (space:space-read draft "codex" :plan) 'space:space-forbidden))
    (ok (signals (space:space-read draft "codex" :space/manifest) 'space:space-forbidden))
    (ok (signals (space:draft-changes s "codex" id) 'space:space-forbidden))
    (ok (equal "as it was" (space:space-read draft "claude-win" :plan)))
    (ok (signals (space:space-write draft "codex" :collab/tasks '("z")) 'space:space-forbidden))
    (ok (signals (space:ready-draft s "codex" id "done") 'space:space-forbidden))
    (ok (signals (space:close-draft s "codex" id) 'space:space-forbidden))
    (ok (equal "as it was" (space:space-read draft "owner" :plan))))
  (with-space-root (root)
    (let ((dir (draft-space-dir
                root
                (let ((head (1+ (position #\Newline *draft-policy*))))
                  (concatenate 'string (subseq *draft-policy* 0 head)
                               (lines "  (permit :id together :action work :resource \"space/draft/*\" :when (role agent))")
                               (subseq *draft-policy* head)))
                (list (section-entry "space/draft")
                      (lines "[[member]]" "name = \"codex\"" "kind = \"agent\""
                             "roles = [\"agent\"]")))))
      (with-open-space (s (space:load-space dir))
        (let ((draft (space:draft-space s (space:open-draft s "claude-win" :title "ours"))))
          (ok (equal '("z") (space:space-write draft "codex" :collab/tasks '("z"))))
          (ok (signals (space:space-write draft "codex" :result "z") 'space:space-forbidden)))))))

(deftest who-may-see-a-draft
  (with-draft (s draft id)
    (flet ((ids (&rest arguments)
             (mapcar (lambda (draft) (getf draft :id)) (apply #'space:space-drafts s arguments))))
      (ok (space:draft-readable-p s "claude-win" id) "who opened it")
      (ok (space:draft-readable-p s "owner" id))
      (ok (not (space:draft-readable-p s "guest" id)))
      (ok (not (space:draft-readable-p s "owner" 7)) "there is none")
      (ok (equal (list id) (ids :member "claude-win")))
      (ok (equal '() (ids :member "guest")))
      (ok (equal (list id) (ids)) "without a member no gate is asked")
      (space:close-draft s "claude-win" id)
      (ok (not (space:draft-readable-p s "claude-win" id)) "it is gone"))))

;;; Its states

(deftest an-assistant-has-no-more-in-a-draft-than-its-person
  (let ((house (unique "house")))
    (with-registered-domain
        ((demiurge:make-expert-domain
          :name house
          :ks-set (list (demiurge:make-agent-ks
                         :name 'd1-model
                         :agent (agent:make-ai-agent :name "d1-model"
                                                     :backend (calling-backend '()))))))
      (with-draft (s draft id
                     (expert-entry "assistant" "assistant" (format nil "bundle = \"~a@1\"" house)
                                   "roles = [\"agent\"]"))
        (let* ((ours (space:open-draft s "assistant for owner" :title "several at once"))
               (mine (space:draft-space s ours)))
          (testing "what the assistant opened is its person's too"
            (ok (member "z" (space:space-write mine "assistant for owner" :collab/tasks '("z"))
                        :test #'equal))
            (ok (space:draft-changes s "owner" ours))
            (ok (space:space-call-tool mine "assistant for owner" *tool-name* '() #'identity
                                       :effects :pure))
            (ok (signals (space:space-call-tool mine "assistant for owner" *tool-name* '()
                                                #'identity)
                         'space:space-forbidden)))
          (testing "guest reads nothing, and agents read everything"
            (ok (signals (space:space-read draft "assistant for guest" :plan)
                         'space:space-forbidden))
            (ok (signals (space:draft-changes s "assistant for guest" id)
                         'space:space-forbidden))
            (ok (signals (space:open-draft s "assistant for guest" :title "x")
                         'space:space-forbidden)))
          (testing "its prompt is the one of the space"
            (ok (equal (space:assistant-prompt s) (space:assistant-prompt draft)))
            (ok (null (getf (space:draft-changes s "owner" id) :changes)))))))))

(deftest a-draft-is-ready-until-somebody-writes-in-it
  (with-draft (s draft id)
    (flet ((state () (getf (first (space:space-drafts s)) :state)))
      (ok (eq :open (state)))
      (space:space-write draft "claude-win" :plan "new")
      (let ((record (space:ready-draft s "claude-win" id "Fits the budget.")))
        (ok (eq :ready (getf record :state)))
        (ok (equal "Fits the budget." (getf record :note)))
        (ok (= (getf record :seen) (getf (space:draft-changes s "owner" id) :seen))))
      (settle draft)
      (space:close-space draft)
      (ok (eq :ready (state)) "closing it is no change")
      (space:space-write (space:draft-space s id) "claude-win" :plan "newer")
      (ok (eq :open (state)))
      (ok (signals (space:ready-draft s "claude-win" id "") 'space:draft-error)))))

(deftest a-closed-draft-is-gone
  (with-draft (s draft id)
    (ok (uiop:directory-exists-p (draft-directory s id)))
    (ok (= id (space:close-draft s "claude-win" id)))
    (ok (not (uiop:directory-exists-p (draft-directory s id))))
    (ok (null (space:space-drafts s)))
    (ok (not (bb:section-bound-p (space:space-board s) :space/draft)))
    (ok (signals (space:draft-space s id) 'space:draft-not-open))
    (ok (signals (space:close-draft s "claude-win" id) 'space:draft-not-open))
    (ok (signals (space:space-read draft "owner" :plan) 'space:space-not-open))
    (ok (signals (space:open-space draft) 'space:draft-not-open) "nor by its object")
    (ok (not (uiop:directory-exists-p (draft-directory s id))))
    (ok (< id (space:open-draft s "claude-win" :title "next")) "a number is not used twice")))

(deftest what-was-seen-is-what-is-ready-or-closed
  (with-draft (s draft id)
    (flet ((seen () (getf (space:draft-changes s "owner" id) :seen)))
      (space:space-write draft "claude-win" :plan "new")
      (settle draft)
      (let ((old (seen)))
        (space:space-write draft "claude-win" :plan "newer")
        (settle draft)
        (let ((condition (handler-case (space:ready-draft s "claude-win" id "Fits." :seen old)
                           (space:draft-changed (condition) condition))))
          (ok (typep condition 'space:draft-changed))
          (ok (eql old (space:draft-changed-seen condition)))
          (ok (eql (seen) (space:draft-changed-now condition))))
        (ok (signals (space:close-draft s "claude-win" id :seen old) 'space:draft-changed))
        (ok (eq :open (getf (first (space:space-drafts s)) :state)) "nothing was done")
        (testing "who may not work in it learns nothing of its state"
          (ok (signals (space:close-draft s "codex" id :seen old) 'space:space-forbidden))
          (ok (signals (space:ready-draft s "codex" id "Fits." :seen old) 'space:space-forbidden)))
        (ok (eq :ready (getf (space:ready-draft s "claude-win" id "Fits." :seen (seen)) :state)))
        (ok (= id (space:close-draft s "claude-win" id :seen (seen))))
        (ok (null (space:space-drafts s)))))))

(deftest a-draft-is-reached-through-its-space-only
  (with-draft (s draft id)
    (ok (eq s (space:draft-parent draft)))
    (ok (null (space:draft-parent s)))
    (ok (= id (space:draft-id draft)))
    (ok (eq draft (space:draft-space s id)))
    (ok (null (space:find-space (space:space-name draft))))
    (ok (not (member draft (space:list-spaces))))
    (ok (eq s (space:find-space (space:space-name s))))))

;;; Close and open

(deftest a-draft-survives-the-reopen-of-its-space
  (with-draft (s draft id (function-entry "counter" "s5a-count" '("collab/tasks") "count"))
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (space:space-write draft "claude-win" :plan "new")
    (ignore-errors (space:space-call-tool draft "claude-win" *tool-name* '(:name "car") #'identity))
    (settle draft)
    (space:ready-draft s "claude-win" id "Look.")
    (let ((before (space:draft-changes s "claude-win" id))
          (again (space:open-space (space:load-space (space:space-directory s)))))
      (unwind-protect
           (let ((reopened (space:draft-space again id)))
             (ok (not (space:space-open-p draft)) "it closed with its space")
             (ok (equal before (space:draft-changes again "claude-win" id)))
             (ok (eq :ready (getf (first (space:space-drafts again)) :state)))
             (settle reopened)
             (ok (equal before (space:draft-changes again "claude-win" id)) "nothing ran again")
             (ok (equal 3 (space:space-read reopened "owner" :count)))
             (ok (signals (space:open-space draft) 'space:space-not-open)
                 "the draft of a closed space does not open"))
        (space:close-space again)))))

(deftest what-the-journal-redacts-or-copies-is-no-change
  ;; What was read from a journal is another object, and without its secrets.
  (with-draft (s draft id)
    (let ((table (make-hash-table :test 'equal)))
      (setf (gethash "n" table) (vector 1 2))
      (space:space-write s "owner" :member.owner/table table)
      (space:space-write s "owner" :member.owner/password "hunter2")
      (let* ((id (space:open-draft s "claude-win" :title "copies"))
             (draft (space:draft-space s id)))
        (ok (null (getf (space:draft-changes s "owner" id) :changes)))
        (ok (equal "hunter2" (space:space-read draft "owner" :member.owner/password)))
        (space:close-space draft)
        (ok (null (getf (space:draft-changes s "owner" id) :changes)))
        (ok (null (getf (space:draft-changes s "owner" id) :moved)))))))

(deftest a-space-loaded-again-closes-the-drafts-it-had
  (with-draft (s draft id)
    (let ((again (space:load-space (space:space-directory s))))
      (ok (not (space:space-open-p draft)))
      (with-open-space (again again)
        (ok (not (eq draft (space:draft-space again id))))
        (ok (signals (space:open-space draft) 'space:space-not-open))))))

(deftest a-space-closes-while-its-drafts-are-at-work
  (with-space-root (root)
    (let ((s (drafted-space root (function-entry "counter" "s5a-count" '("collab/tasks") "count")))
          (told '()) (slow 0))
      (space:open-space s)
      (let ((id (space:open-draft s "claude-win" :title "busy")))
        (loop for round from 1 to 25
              do (space:open-space s)
                 (let* ((draft (space:draft-space s id))
                        (threads
                          (loop for work in
                                (list (lambda (n) (space:space-write draft "claude-win" :plan
                                                                     (format nil "~a" n)))
                                      (lambda (n) (declare (ignore n))
                                        (space:draft-changes s "claude-win" id))
                                      (lambda (n) (declare (ignore n))
                                        (space:space-drafts s))
                                      (lambda (n)
                                        (space:space-write draft "claude-win" :collab/tasks
                                                           (list (format nil "~a" (mod n 5))))
                                        (space:run-space draft :timeout 5)))
                                collect (let ((work work))
                                          (bt2:make-thread
                                           (lambda ()
                                             (handler-case
                                                 (loop for n from 0 do (funcall work n) (sleep 0.0005))
                                               (error (condition) (type-of condition)))))))))
                   (sleep (random 0.02))
                   (let ((start (get-internal-real-time)))
                     (space:close-space s)
                     (setf slow (max slow (/ (- (get-internal-real-time) start)
                                             internal-time-units-per-second))))
                   (dolist (thread threads)
                     (pushnew (bt2:join-thread thread) told))
                   (unless (and (not (space:space-open-p draft)) (not (space:space-open-p s)))
                     (fail "something is still open"))))
        (ok (equal '(space:space-not-open) told))
        (ok (< slow 5) (format nil "the slowest close took ~,2f s" (float slow)))))))

;;; Directories

(defun touch (path)
  (ensure-directories-exist path)
  (write-text path "x"))

(deftest a-directory-without-a-record-is-removed-on-open
  (with-space-root (root)
    (let* ((s (space:open-space (drafted-space root)))
           (kept (space:open-draft s "claude-win" :title "kept")))
      (space:close-space s)
      (touch (merge-pathnames "journal.sqlite" (draft-directory s 7)))
      (touch (merge-pathnames "journal.sqlite-wal" (draft-directory s 7)))
      (touch (merge-pathnames "mine.txt" (draft-directory s 8)))
      (touch (merge-pathnames "journal.sqlite" (draft-directory s "notes")))
      (with-open-space (s s)
        (ok (not (uiop:directory-exists-p (draft-directory s 7))))
        (ok (uiop:file-exists-p (merge-pathnames "mine.txt" (draft-directory s 8)))
            "a file no draft writes is nobody's to remove")
        (ok (uiop:directory-exists-p (draft-directory s "notes")) "no draft has such a name")
        (ok (uiop:directory-exists-p (draft-directory s kept)))
        (ok (equal "kept" (getf (first (space:space-drafts s)) :title)))))))

(defun link (target path)
  (uiop:run-program (list "ln" "-s" (string-right-trim "/" (uiop:native-namestring target))
                          (string-right-trim "/" (uiop:native-namestring path)))))

(deftest nothing-outside-of-drafts-is-removed
  (unless (uiop:os-unix-p)
    (skip "needs ln -s"))
  (when (uiop:os-unix-p)
    (with-space-root (root)
      (let* ((s (drafted-space root))
             (outside (merge-pathnames "outside/" root))
             (precious (merge-pathnames "journal.sqlite" outside)))
        (touch precious)
        (testing "a draft directory that is a link"
          (ensure-directories-exist (draft-directory s 1))
          (link outside (draft-directory s 7))
          (space:open-space s)
          (space:close-space s)
          (ok (uiop:file-exists-p precious))
          (ok (not (uiop:directory-exists-p (draft-directory s 1)))))
        (testing "a journal that is a link"
          (ensure-directories-exist (draft-directory s 6))
          (link precious (merge-pathnames "journal.sqlite" (draft-directory s 6)))
          (space:open-space s)
          (space:close-space s)
          (ok (uiop:file-exists-p precious))
          (ok (not (uiop:directory-exists-p (draft-directory s 6)))))
        (testing "the directory of all drafts is a link"
          (let* ((s (drafted-space root))
                 (inside (merge-pathnames "3/journal.sqlite" outside)))
            (touch inside)
            (link outside (merge-pathnames "drafts/" (space:space-directory s)))
            (with-open-space (s s)
              (ok (uiop:file-exists-p inside))
              (ok (signals (space:open-draft s "owner" :title "x") 'space:draft-error))
              (ok (null (space:space-drafts s))))))))))

(deftest-parametrize a-number-that-is-no-number-reaches-no-directory
    ((id) ("../..") ("..") ("1/../..") (0) (-1) (nil) (1.0)) (with-draft (s draft first)
    (ok (signals (space:draft-space s id) 'error))
    (ok (signals (space:close-draft s "owner" id) 'error))
    (ok (uiop:directory-exists-p (space:space-directory s)))
    (ok (uiop:directory-exists-p (draft-directory s first)))))

(deftest an-expired-draft-is-thrown-away
  (with-space-root (root)
    (let* ((s (space:open-space (drafted-space root (lines "[drafts]" "open = 1" "days = 0.00001"))))
           (id (space:open-draft s "claude-win" :title "old")))
      (sleep 2.1)
      (ok (eq :expired (getf (first (space:space-drafts s)) :state)))
      (ok (eq :forbid (effect s "owner" :accept (format nil "space/draft/~a" id))))
      (testing "when another is opened"
        (ok (= 2 (space:open-draft s "claude-win" :title "new")))
        (ok (not (uiop:directory-exists-p (draft-directory s id)))))
      (testing "when the space is opened"
        (sleep 2.1)
        (space:close-space s)
        (with-open-space (s s)
          (ok (null (space:space-drafts s)))
          (ok (not (uiop:directory-exists-p (draft-directory s 2)))))))))

(deftest a-write-keeps-a-draft-from-expiring
  (with-draft (s draft id (lines "[drafts]" "days = 0.00004"))
    (loop repeat 3
          for n from 0
          do (sleep 1.5)
             (space:space-write draft "claude-win" :plan (format nil "~a" n)))
    (ok (eq :open (getf (first (space:space-drafts s)) :state)))
    (ok (eq :permit (effect s "owner" :accept (format nil "space/draft/~a" id))))))

(deftest a-record-without-its-journal-is-taken-back
  (with-space-root (root)
    (let* ((s (space:open-space (drafted-space root)))
           (id (space:open-draft s "claude-win" :title "lost")))
      (space:close-space s)
      (uiop:delete-directory-tree (draft-directory s id) :validate t)
      (with-open-space (s s)
        (ok (null (space:space-drafts s)))
        (ok (signals (space:draft-space s id) 'space:draft-not-open))))))
