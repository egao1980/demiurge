(in-package #:demiurge/space/tests)

;;; Drafts, slice D2 (docs/DRAFTS.md, sections 4, 6 and 7): accepting one as one update,
;;; turning it down, bringing it up to date. The numbers are the cases of section 1.

(defparameter *accept-policy*
  (let ((head (1+ (position #\Newline *draft-policy*))))
    (concatenate 'string
                 (subseq *draft-policy* 0 head)
                 (lines "  (permit :id agents-accept :action accept :resource \"space/draft/*\" :when (role agent))"
                        "  (permit :id agents-together :action work :resource \"space/draft/*\" :when (role agent))"
                        "  (permit :id agents-propose :action write :resource \"s5f/*\" :when (role agent))"
                        "  (permit :id agents-best :action write :resource \"best\" :when (role agent))")
                 (subseq *draft-policy* head)))
  "The operator rules of the drafts, and agents that work in each other's and accept them.")

(defun accepting-space (root &rest entries)
  "The space of DRAFTED-SPACE under *ACCEPT-POLICY*: s5f/note must be polite and no longer
than s5f/limit says, count is derived from collab/tasks."
  (ensure-checkers)
  (space:load-space
   (draft-space-dir root *accept-policy*
                    (list* (section-entry "space/draft")
                           (section-entry "count")
                           (section-entry "s5f/limit")
                           (checked-entry "s5f/note" '("polite" "short") "schema = \"string\"")
                           (checker-entry "polite" "s5f-polite")
                           (checker-entry "short" "s5f-short" "s5f/limit")
                           (function-entry "counter" "s5a-count" '("collab/tasks") "count")
                           (lines "[[member]]" "name = \"codex\"" "kind = \"agent\""
                                  "roles = [\"agent\"]")
                           entries))))

(defun call-with-accepting (entries function)
  (with-space-root (root)
    (with-open-space (s (apply #'accepting-space root entries))
      (space:space-write s "owner" :plan "as it was")
      (space:space-write s "owner" :collab/tasks '("a" "b"))
      (space:space-write s "owner" :s5f/limit 10)
      (settle s)
      (let ((id (space:open-draft s "claude-win" :title "Two more")))
        (funcall function s (space:draft-space s id) id)))))

(defmacro with-accepting ((space draft id &rest entries) &body body)
  "SPACE is open with a plan, two tasks, their count and a limit; claude-win has opened
DRAFT, number ID."
  `(call-with-accepting (list ,@entries)
                        (lambda (,space ,draft ,id)
                          (declare (ignorable ,space ,draft ,id))
                          ,@body)))

(defun seen (space id)
  (getf (space:draft-changes space "owner" id) :seen))

(defun accept (space member id)
  "Accept what the draft ID is now."
  (space:accept-draft space member id :seen (seen space id)))

(defun everything (space)
  "All that is on the board of SPACE, and how many events its journal has."
  (let ((board (space:space-board space)))
    (list (journaled space)
          (sort (loop for key in (bb:list-sections board)
                      collect (cons (string key) (bb:read-section board key)))
                #'string< :key #'first))))

(defun refused (type space thunk)
  "The condition of TYPE that THUNK signals, when nothing was written in SPACE; else NIL."
  (let* ((before (everything space))
         (condition (signalled type thunk)))
    (and (equalp before (everything space))
         condition)))

(defun names (changes)
  (mapcar (lambda (change) (getf change :key)) changes))

(defun state-of (space id)
  (getf (find id (space:space-drafts space) :key (lambda (draft) (getf draft :id))) :state))

;;; Accepted: one update

(deftest an-accepted-draft-is-one-update
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (settle draft)
    (space:space-write draft "claude-win" :plan "another" :support '(:count :collab/tasks))
    (ignore-errors (space:space-call-tool draft "claude-win" *tool-name* '(:name "x") #'identity))
    (space:ready-draft s "claude-win" id "One more.")
    (let ((before (reduce #'max (space:space-changes s) :key (lambda (change) (getf change :event)))))
      (ok (equal '("collab/tasks" "plan") (accept s "owner" id)))
      (ok (= 1 (length (remove-duplicates
                        (mapcar (lambda (change) (getf change :event))
                                (space:space-changes s :after before)))))
          "the changes and the record are one event"))
    (ok (equal "another" (space:space-read s "owner" :plan)))
    (ok (null (set-exclusive-or '("a" "b" "c") (space:space-read s "owner" :collab/tasks)
                                :test #'string=)))
    (settle s)
    (ok (= 3 (space:space-read s "owner" :count)) "the space derives its own")
    (testing "what is written down"
      (ok (eq :accepted (state-of s id)))
      (let ((why (space:entry-justification s :plan)))
        (ok (equal "owner" (getf why :author)))
        (ok (equal '("claude-win") (getf why :written-by)))
        (ok (equal (format nil "space/draft/~a" id) (getf why :draft)))
        (ok (equal '("collab/tasks")
                   (mapcar (lambda (on) (getf on :entry)) (getf why :support)))
            "the count was worked out in the draft, from the tasks")
        (ok (every (lambda (on) (getf on :current)) (getf why :support))))
      (ok (null (space:stale-entries s))))
    (testing "the draft is gone, its record stays"
      (ok (not (uiop:directory-exists-p (draft-directory s id))))
      (ok (null (space:space-read s "owner" :space/draft)))
      (let ((record (space:draft-record s "owner" id)))
        (ok (equal '(:accepted "owner" "claude-win" "One more.")
                   (mapcar (lambda (field) (getf record field)) '(:state :decided-by :by :note))))
        (ok (equal '(("collab/tasks" ("claude-win")) ("plan" ("claude-win")))
                   (loop for change in (getf record :changes)
                         collect (list (getf change :key) (getf change :by)))))))))

(deftest what-was-accepted-survives-a-reopen
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :s5f/note "short")
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (accept s "owner" id)
    (let ((why (space:entry-justification s :s5f/note))
          (tasks (space:space-read s "owner" :collab/tasks))
          (record (space:draft-record s "owner" id)))
      (ok (equal '("polite" "short")
                 (mapcar (lambda (check) (getf check :checker)) (getf why :checks))))
      (space:close-space s)
      (space:open-space s)
      (ok (equal why (space:entry-justification s :s5f/note)))
      (ok (equal record (space:draft-record s "owner" id)))
      (ok (equal tasks (space:space-read s "owner" :collab/tasks)))
      (ok (eql (1+ id) (space:open-draft s "claude-win" :title "the next"))))))

(deftest accepting-runs-no-intended-call
  (with-accepting (s draft id)
    (let ((ran 0))
      (ignore-errors (space:space-call-tool draft "claude-win" *tool-name* '(:name "x")
                                            (lambda (&rest arguments)
                                              (declare (ignore arguments))
                                              (incf ran))))
      (space:space-write draft "claude-win" :collab/tasks '("c"))
      (accept s "owner" id)
      (settle s)
      (ok (zerop ran))
      (let ((calls (getf (space:draft-record s "owner" id) :intended)))
        (ok (equal (list *tool-name*) (mapcar (lambda (call) (getf call :tool)) calls)))
        (ok (search "x" (princ-to-string (getf (first calls) :arguments)))))
      (ok (null (getf (first (getf (space:draft-record s "codex" id) :intended)) :arguments))
          "of another's only that there was one"))))

(deftest what-was-shown-is-what-is-accepted
  ;; A merge rule has been applied in the draft already.
  (with-accepting (s draft id)
    (space:with-space-member (draft "owner")
      (bb:write-section (space:space-board draft) :collab/tasks '("b")))
    (ok (equal '("b") (getf (first (getf (space:draft-changes s "owner" id) :changes)) :value)))
    (accept s "owner" id)
    (ok (equal '("b") (space:space-read s "owner" :collab/tasks)))))

(deftest a-draft-that-changes-nothing-is-not-accepted
  (with-accepting (s draft id)
    (ok (refused 'space:draft-error s (lambda () (accept s "owner" id))))
    (ok (eq :open (state-of s id)))))

;;; Case 3: whose draft it is

(deftest-parametrize nobody-accepts-a-draft-they-have-a-part-in
    ((writers member accepted-p)
     ('() "claude-win" nil)                        ; has opened it
     ('("claude-win") "claude-win" nil)
     ('("codex") "codex" nil)
     ('("codex") "claude-win" nil)
     ('("claude-win") "codex" t)
     ('("owner") "owner" t)                        ; a person may
     ('("assistant for owner") "owner" t)
     ('("owner") "assistant for owner" nil)
     ('("assistant for owner") "assistant for owner" nil)
     ('("codex" "owner") "codex" nil)              ; written over since, and still
     ('("codex") "assistant for owner" t))
    (let ((house (unique "house")))
    (with-registered-domain
        ((demiurge:make-expert-domain
          :name house
          :ks-set (list (demiurge:make-agent-ks
                         :name 'd2-model
                         :agent (agent:make-ai-agent :name "d2-model"
                                                     :backend (calling-backend '()))))))
      (with-accepting (s draft id
                         (expert-entry "assistant" "assistant" (format nil "bundle = \"~a@1\"" house)
                                       "roles = [\"agent\"]"))
        (dolist (writer writers)
          (space:space-write draft writer :collab/tasks (list writer)))
        (if accepted-p
            (ok (accept s member id))
            (let ((refusal (refused 'space:space-forbidden s (lambda () (accept s member id)))))
              (ok refusal)
              (ok (equal '("accept" "another-accepts-a-draft")
                         (and refusal
                              (list (space:space-forbidden-action refusal)
                                    (policy:policy-rule-id
                                     (policy:decision-rule
                                      (space:space-forbidden-decision refusal)))))))))))))

(deftest an-expert-that-wrote-in-a-draft-does-not-accept-it
  (with-accepting (s draft id (function-entry "critic" "s5a-count" '("prompt") nil '("agent")))
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (ok (eq :permit (effect s "critic" :accept (format nil "space/draft/~a" id))))
    (space:call-with-space-expert draft "critic"
                                  (lambda ()
                                    (bb:write-section (space:space-board draft)
                                                      :collab/tasks '("d"))))
    (ok (eq :forbid (effect s "critic" :accept (format nil "space/draft/~a" id))))))

(deftest without-a-rule-only-the-owner-accepts
  (with-draft (s draft id)
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (ok (refused 'space:space-forbidden s (lambda () (accept s "codex" id))))
    (ok (refused 'space:space-forbidden s (lambda () (accept s "guest" id))))
    (ok (equal '("collab/tasks") (accept s "owner" id)))))

(deftest nobody-accepts-from-inside-a-draft
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (let ((seen (seen s id)))
      (dolist (place (list draft (space:draft-space s (space:open-draft s "codex" :title "mine"))))
        (space:with-space-member (place "owner")
          (ok (signals (space:accept-draft s "owner" id :seen seen) 'space:space-forbidden))
          (ok (signals (space:reject-draft s "owner" id "no") 'space:space-forbidden))
          (ok (signals (space:refresh-draft s "owner" id) 'space:space-forbidden)))))
    (ok (eq :open (state-of s id)))))

;;; Case 4: a section the draft changes has changed in the space

(defun behind (space member id)
  "The sections the DRAFT-BEHIND of accepting names, when nothing was written."
  (let ((condition (refused 'space:draft-behind space (lambda () (accept space member id)))))
    (and condition (space:draft-behind-sections condition))))

(deftest a-section-that-changed-meanwhile-is-not-overwritten
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (space:space-write s "owner" :plan "mine")
    (ok (equal '("plan") (behind s "owner" id)))
    (ok (equal '("plan") (getf (space:draft-changes s "owner" id) :behind)))
    (ok (eq :open (state-of s id)))
    (testing "a restart leaves it as it is"
      (ok (null (handler-bind ((space:draft-behind
                                 (lambda (c) (declare (ignore c)) (invoke-restart 'space:abandon))))
                  (accept s "owner" id))))
      (ok (equal "mine" (space:space-read s "owner" :plan))))))

(deftest a-section-removed-meanwhile-moved-too
  (with-accepting (s draft id)
    (space:with-space-member (s "owner")
      (bb:remove-section (space:space-board s) :plan))
    (space:space-write draft "claude-win" :plan "another")
    (ok (equal '("plan") (behind s "owner" id))))
  (with-accepting (s draft id)
    (space:with-space-member (draft "owner")
      (bb:remove-section (space:space-board draft) :plan)
      (bb:remove-section (space:space-board draft) :collab/tasks))
    (space:space-write s "owner" :collab/tasks '("new"))
    (ok (equal '("collab/tasks") (behind s "owner" id))
        "a removal is no joining, whatever the merge rule")))

(deftest what-undoes-nothing-is-accepted
  (testing "the same value"
    (with-accepting (s draft id)
      (space:space-write draft "owner" :prompt (list :n (vector 1 2)))
      (space:space-write s "owner" :prompt (list :n (vector 1 2)))
      (ok (equal '("prompt") (accept s "owner" id)))))
  (testing "a rule that joins"
    (with-accepting (s draft id)
      (space:space-write draft "claude-win" :collab/tasks '("c"))
      (space:space-write s "owner" :collab/tasks '("d"))
      (ok (accept s "owner" id))
      (ok (equal '("a" "b" "c" "d")
                 (sort (copy-list (space:space-read s "owner" :collab/tasks)) #'string<)))))
  (testing "another section"
    (with-accepting (s draft id)
      (space:space-write draft "claude-win" :collab/tasks '("c"))
      (space:space-write s "owner" :plan "mine")
      (ok (equal '("plan") (getf (space:draft-changes s "owner" id) :moved)))
      (ok (null (getf (space:draft-changes s "owner" id) :behind)))
      (ok (accept s "owner" id))
      (ok (equal "mine" (space:space-read s "owner" :plan)))))
  (testing "a section that was there once, before the draft"
    (with-accepting (s draft id)
      (space:space-write s "owner" :prompt "gone")
      (space:with-space-member (s "owner")
        (bb:remove-section (space:space-board s) :prompt))
      (let ((id (space:open-draft s "claude-win" :title "again")))
        (space:space-write (space:draft-space s id) "owner" :prompt "back")
        (ok (accept s "owner" id))
        (ok (equal "back" (space:space-read s "owner" :prompt)))))))

(deftest a-rule-joins-only-what-was-added
  ;; union would bring back what the draft took out
  (with-accepting (s draft id)
    (space:with-space-member (draft "owner")
      (bb:write-section (space:space-board draft) :collab/tasks '("b")))
    (space:space-write s "owner" :collab/tasks '("d"))
    (ok (equal '("collab/tasks") (behind s "owner" id)))))

(deftest two-drafts-of-one-space
  (with-accepting (s one first)
    (let* ((second (space:open-draft s "codex" :title "other"))
           (third (space:open-draft s "codex" :title "elsewhere")))
      (space:space-write one "claude-win" :plan "of the first")
      (space:space-write (space:draft-space s second) "codex" :plan "of the second")
      (space:space-write (space:draft-space s third) "codex" :best "of the third")
      (ok (equal "as it was" (space:space-read (space:draft-space s third) "owner" :plan)))
      (ok (accept s "owner" first))
      (ok (equal '("plan") (behind s "owner" second)))
      (ok (accept s "owner" third) "it touches other sections")
      (ok (equal '("of the first" "of the third")
                 (list (space:space-read s "owner" :plan) (space:space-read s "owner" :best)))))))

;;; Case 5: what its values rest on has changed

(deftest-parametrize what-a-value-rests-on-moved
    ((support moved)
     (:collab/tasks "collab/tasks")
     (:count "collab/tasks")                      ; not derived again yet
     (:s5f/limit "s5f/limit"))
    (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "worked out" :support (list support))
    (ok (null (getf (space:draft-changes s "owner" id) :behind)))
    (if (equal "s5f/limit" moved)
        (space:space-write s "owner" :s5f/limit 12)
        (space:space-write s "owner" :collab/tasks '("d")))
    (ok (member moved (behind s "owner" id) :test #'string=))
    (settle s)
    (ok (member moved (behind s "owner" id) :test #'string=))))

(deftest what-a-verdict-rests-on-moved
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :s5f/note "short")
    (space:space-write s "owner" :s5f/limit 20)
    (ok (equal '("s5f/limit") (behind s "owner" id)))))

(deftest what-moved-and-may-not-be-read-is-a-number
  (with-accepting (s draft id)
    (space:space-write s "owner" :secrets/k "one")
    (let ((id (space:open-draft s "claude-win" :title "on a secret")))
      (space:space-write (space:draft-space s id) "owner" :collab/tasks '("c")
                         :support '(:secrets/k))
      (space:space-write s "owner" :secrets/k "two")
      (let ((behind (refused 'space:draft-behind s (lambda () (accept s "codex" id)))))
        (ok behind)
        (when behind
          (ok (equal '(() 1) (list (space:draft-behind-sections behind)
                                   (space:draft-behind-hidden behind))))
          (ok (not (search "secrets" (princ-to-string behind))))))
      (ok (not (search "secrets" (string-downcase
                                  (princ-to-string (space:draft-changes s "codex" id)))))))))

;;; Case 6: another state than the one that was shown

(deftest a-write-after-the-look-is-not-accepted
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (let ((seen (seen s id)))
      (space:space-write draft "claude-win" :collab/tasks '("d"))
      (let ((changed (refused 'space:draft-changed s
                              (lambda () (space:accept-draft s "owner" id :seen seen)))))
        (ok (equal (list seen (seen s id))
                   (and changed
                        (list (space:draft-changed-seen changed)
                              (space:draft-changed-now changed))))))
      (ok (refused 'space:draft-changed s (lambda () (space:accept-draft s "owner" id)))
          "who says nothing has seen nothing")
      (testing "an intended call counts"
        (let ((seen (seen s id)))
          (ignore-errors (space:space-call-tool draft "claude-win" *tool-name* '() #'identity))
          (ok (refused 'space:draft-changed s
                       (lambda () (space:accept-draft s "owner" id :seen seen))))))
      (testing "a reopen does not"
        (let ((seen (seen s id)))
          (space:close-space draft)
          (ok (space:accept-draft s "owner" id :seen seen)))))))

(deftest what-the-space-was-when-it-was-looked-at
  (flet ((try (s id shown)
           (space:accept-draft s "owner" id :seen (getf shown :seen)
                                            :space-seen (getf shown :space-seen))))
    (testing "a task more in the space: it would be joined, and is not what was shown"
      (with-accepting (s draft id)
        (space:space-write draft "claude-win" :collab/tasks '("c"))
        (let ((shown (space:draft-changes s "owner" id)))
          (space:space-write s "owner" :collab/tasks '("d"))
          (settle s)
          (ok (refused 'space:draft-changed s (lambda () (try s id shown)))))
        (ok (equal '("collab/tasks") (try s id (space:draft-changes s "owner" id))))))
    (testing "what has nothing to do with it does not count"
      (with-accepting (s draft id)
        (space:space-write draft "claude-win" :collab/tasks '("c"))
        (let ((shown (space:draft-changes s "owner" id)))
          (space:space-write s "owner" :plan "another")
          (ok (equal '("collab/tasks") (try s id shown))))))))

(defun longest-left (tasks secret)
  "An expert's function: made from a section that only the owner reads."
  (- (length secret) (length tasks)))

(deftest what-a-member-may-not-read-is-not-in-space-seen
  (space:register-expert-function "d2-room" 'longest-left)
  (with-accepting (s draft id (section-entry "room") (section-entry "secrets/limit")
                     (function-entry "roomer" "d2-room" '("collab/tasks" "secrets/limit")
                                     "room"))
    (flet ((space-seen (member)
             (getf (space:draft-changes s member id) :space-seen))
           (owner-writes (value)
             (space:space-write s "owner" :secrets/limit value)
             (settle s)))
      (owner-writes "hunter2")
      (space:refresh-draft s "claude-win" id)
      (space:space-write draft "claude-win" :collab/tasks '("c"))
      (space:run-space draft)
      (ok (not (space:section-readable-p s "codex" "secrets/limit")))
      (let ((codex (space-seen "codex"))
            (owner (space-seen "owner")))
        (ok (notany (lambda (name) (eql codex (space:section-version s name)))
                    '("room" "collab/tasks" "count" "secrets/limit"))
            "it is not the number of an event")
        (owner-writes "hunter5")
        (ok (eql codex (space-seen "codex")) "room is the same")
        (ok (not (eql owner (space-seen "owner"))) "who may read it is told")
        (ok (refused 'space:draft-changed s
                     (lambda () (space:accept-draft s "owner" id :seen (seen s id) :space-seen owner))))
        (owner-writes "hunter55")
        (ok (not (eql codex (space-seen "codex"))) "room is another one")
        (ok (refused 'space:draft-changed s
                     (lambda () (space:accept-draft s "codex" id :seen (seen s id) :space-seen codex))))
        (let ((codex (space-seen "codex")))
          (owner-writes "hunter56")
          (ok (equal '("collab/tasks")
                     (space:accept-draft s "codex" id :seen (seen s id) :space-seen codex))))))))

(deftest a-write-while-the-checkers-run-is-not-accepted
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :s5f/note "short")
    (let* ((seen (seen s id))
           (*during-check* (lambda ()
                             (setf *during-check* nil)
                             (on-another-thread
                              (lambda ()
                                (space:space-write draft "claude-win" :collab/tasks '("late")))))))
      (ok (refused 'space:draft-changed s
                   (lambda () (space:accept-draft s "owner" id :seen seen)))))))

(deftest the-space-moves-while-the-checkers-run
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :s5f/note "short")
    (let* ((seen (seen s id))
           (*during-check* (lambda ()
                             (setf *during-check* nil)
                             (on-another-thread
                              (lambda () (space:space-write s "owner" :s5f/note "mine"))))))
      (ok (signals (space:accept-draft s "owner" id :seen seen) 'space:draft-behind)))
    (ok (equal "mine" (space:space-read s "owner" :s5f/note)))
    (ok (eq :open (state-of s id)))))

;;; Case 7: a checker refuses, whoever accepts

(deftest a-yes-carries-no-value-past-a-checker
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (space:space-write draft "owner" :s5f/limit 30)
    (space:space-write draft "claude-win" :s5f/note "longer than ten")
    (space:space-write draft "owner" :s5f/limit 5)
    (dolist (member '("owner" "codex"))
      (let ((failed (refused 'space:section-check-failed s (lambda () (accept s member id)))))
        (ok (equal '("short" "claude-win")
                   (and failed
                        (list (space:section-check-failed-checker failed)
                              (space:section-check-failed-member failed))))
            "the one who wrote it is named")))
    (ok (eq :open (state-of s id)))
    (testing "what a person enters is not checked"
      (space:space-write draft "owner" :s5f/note "longer than five")
      (ok (accept s "owner" id))
      (ok (equal "longer than five" (space:space-read s "owner" :s5f/note))))))

(deftest a-value-several-wrote-is-checked-when-one-of-them-may-be-a-model
  (with-accepting (s draft id
                     (checked-entry "s5f/list" '("few") "merge = \"union\"")
                     (checker-entry "few" "s5f-few"))
    (space:space-write draft "claude-win" :s5f/list '("1" "2"))
    (space:space-write draft "owner" :s5f/list '("3"))
    (ok (refused 'space:section-check-failed s (lambda () (accept s "owner" id))))))

(deftest a-checker-sees-what-the-draft-shows
  (space:register-section-checker "d2-counted" (lambda (value count) (eql value count)))
  (with-accepting (s draft id
                     (checked-entry "s5f/told" '("counted"))
                     (checker-entry "counted" "d2-counted" "count"))
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (settle draft)
    (ok (eql 3 (space:space-write draft "claude-win" :s5f/told 3)))
    (ok (accept s "owner" id) "the count that follows from the draft, not the one of now")
    (settle s)
    (ok (null (space:stale-entries s)))
    (ok (equal '(3 3) (list (space:space-read s "owner" :count)
                            (space:space-read s "owner" :s5f/told))))))

;;; Case 8: the gate, for who accepts

(deftest one-section-the-gate-refuses-and-nothing-is-written
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (space:space-write draft "owner" :result "of the owner")
    (let ((refusal (refused 'space:space-forbidden s (lambda () (accept s "codex" id)))))
      (ok (equal '("codex" "write" "result")
                 (and refusal
                      (list (space:space-forbidden-member refusal)
                            (space:space-forbidden-action refusal)
                            (space:space-forbidden-resource refusal))))))))

(deftest one-section-the-schema-refuses-and-nothing-is-written
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :best "longest of all")
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (unwind-protect
         (progn
           ;; another one than when it was written in the draft
           (space:register-section-schema "s1-string-list" 'string)
           (ok (refused 'space:section-schema-error s (lambda () (accept s "owner" id)))))
      (ensure-fixture-names))
    (ok (accept s "owner" id))))

(deftest a-section-that-may-not-be-read-is-not-hidden-in-the-yes
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (space:space-write draft "owner" :secrets/k "hunter2")
    (ok (= 1 (getf (space:draft-changes s "codex" id) :hidden)))
    (let ((refusal (refused 'space:space-forbidden s (lambda () (accept s "codex" id)))))
      (ok refusal)
      (when refusal
        (let ((text (string-downcase (princ-to-string refusal))))
          (ok (search "1 of the sections" text) "the number is told")
          (ok (not (search "secrets" text)))
          (ok (not (search "hunter" text))))
        (ok (not (search "secrets" (policy:policy-explain
                                    (space:space-forbidden-decision refusal)))))))
    (ok (eq :forbid (effect s "codex" :accept (format nil "space/draft/~a" id))))
    (testing "turning it down tells nothing"
      (ok (space:reject-draft s "codex" id "I do not see all of it."))
      (let ((record (space:draft-record s "codex" id)))
        (ok (equal '("collab/tasks") (names (getf record :changes))))
        (ok (= 1 (getf record :hidden)))
        (ok (not (search "secrets" (string-downcase (princ-to-string record)))))))))

(deftest what-the-records-name-is-read-through-the-gate
  (with-accepting (s draft id)
    (space:space-write draft "owner" :secrets/k "hunter2")
    (accept s "owner" id)
    (ok (equal "hunter2" (space:space-read s "owner" :secrets/k)))
    (dolist (key (bb:list-sections (space:space-board s)))
      (when (space:section-readable-p s "claude-win" key)
        (ok (not (search "secrets" (string-downcase
                                    (princ-to-string (space:space-read s "claude-win" key)))))
            (format nil "~a" key))))
    (ok (equal '(() 1) (let ((record (space:draft-record s "claude-win" id)))
                         (list (getf record :changes) (getf record :hidden)))))
    (ok (equal '("secrets/k") (names (getf (space:draft-record s "owner" id) :changes))))))

(deftest the-question-is-put-to-who-accepts
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (testing "agents ask before changing the plan"
      (let ((ask (refused 'space:space-approval-required s (lambda () (accept s "codex" id)))))
        (ok (equal '("codex" "write" "plan" (:write "another"))
                   (and ask
                        (list (space:space-forbidden-member ask) (space:space-forbidden-action ask)
                              (space:space-forbidden-resource ask)
                              (space:space-forbidden-arguments ask))))))
      (multiple-value-bind (names asked) (call-approving (lambda () (accept s "codex" id)))
        (ok (equal '(("plan") 1) (list names asked)))))
    (ok (equal "another" (space:space-read s "owner" :plan))))
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (multiple-value-bind (names asked) (call-approving (lambda () (accept s "owner" id)))
      (ok (equal '(("plan") 0) (list names asked)) "the owner need not ask"))))

(deftest a-policy-accepted-while-the-checkers-run-holds-for-a-draft
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :s5f/note "short")
    (let* ((seen (seen s id))
           (*during-check*
             (lambda ()
               (setf *during-check* nil)
               (space:accept-policy s (policy:parse-policy
                                       '(defpolicy "closed" ()
                                         (forbid :id "closed" :action "accept")))))))
      (ok (refused 'space:space-forbidden s
                   (lambda () (space:accept-draft s "owner" id :seen seen)))))))

;;; Case 9: it is not open any more

(deftest what-is-decided-is-not-accepted
  (with-accepting (s draft id)
    (flet ((not-open-p (id seen)
             (every (lambda (thunk) (refused 'space:draft-not-open s thunk))
                    (list (lambda () (space:accept-draft s "owner" id :seen seen))
                          (lambda () (space:reject-draft s "owner" id "no"))
                          (lambda () (space:refresh-draft s "owner" id)))))
           (another ()
             (let ((id (space:open-draft s "claude-win" :title "another")))
               (space:space-write (space:draft-space s id) "claude-win" :collab/tasks
                                  (list (unique "task")))
               (values id (seen s id)))))
      (ok (not-open-p 77 1) "there is none")
      (multiple-value-bind (id seen) (another)
        (space:accept-draft s "owner" id :seen seen)
        (ok (not-open-p id seen) "accepted"))
      (multiple-value-bind (id seen) (another)
        (space:reject-draft s "owner" id "no")
        (ok (not-open-p id seen) "turned down"))
      (multiple-value-bind (id seen) (another)
        (space:close-draft s "claude-win" id)
        (ok (not-open-p id seen) "closed")))))

(deftest an-expired-draft-is-not-accepted
  (with-accepting (s draft id (lines "[drafts]" "days = 0.00001"))
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (let ((seen (seen s id)))
      (sleep 2.1)
      (ok (refused 'space:draft-not-open s
                   (lambda () (space:accept-draft s "owner" id :seen seen))))
      (ok (refused 'space:draft-not-open s (lambda () (space:refresh-draft s "owner" id)))))))

(deftest one-of-several-who-accept-at-once-wins
  (loop repeat 8
        do (with-accepting (s draft id)
             (space:space-write draft "claude-win" :s5f/note "short")
             (let* ((seen (seen s id))
                    (events (journaled s))
                    (go (bt2:make-semaphore))
                    (threads (loop for member in '("owner" "codex" "owner")
                                   collect (let ((member member))
                                             (bt2:make-thread
                                              (lambda ()
                                                (bt2:wait-on-semaphore go)
                                                (handler-case
                                                    (space:accept-draft s member id :seen seen)
                                                  (error (c) (type-of c)))))))))
               (bt2:signal-semaphore go :count 3)
               (let ((results (mapcar #'bt2:join-thread threads)))
                 (ok (and (= 1 (count '("s5f/note") results :test #'equal))
                          (= 2 (count 'space:draft-not-open results)))
                     (format nil "~s" results))
                 (ok (= 1 (- (journaled s) events))))))))

;;; Case 12: all of it or nothing

(defvar *before-append* nil
  "Called with each event before a journal takes it, or NIL.")

(defmethod task-protocol:append-event :before (journal event)
  (declare (ignore journal))
  (when *before-append*
    (funcall *before-append* event)))

(defun whole-or-nothing (space id)
  "Is the draft ID accepted with both its sections, or open with none?"
  (member (list (state-of space id) (space:space-read space "owner" :plan)
                (length (space:space-read space "owner" :collab/tasks)))
          '((:accepted "another" 3) (:open "as it was" 2))
          :test #'equal))

(deftest-parametrize a-journal-that-fails-leaves-no-half
    ((written) (0) (1) (2))
  ;; the disk is full after WRITTEN events
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (let* ((seen (seen s id))
           (*before-append* (lambda (event)
                              (declare (ignore event))
                              (when (minusp (decf written))
                                (error "the disk is full")))))
      (ignore-errors (space:accept-draft s "owner" id :seen seen))
      (setf *before-append* nil)
      (ok (whole-or-nothing s id)))))

(deftest when-the-journal-fails-nothing-is-accepted
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (let ((seen (seen s id)))
      (ok (refused 'error s
                   (lambda ()
                     (let ((*before-append* (lambda (event)
                                              (declare (ignore event))
                                              (error "the disk is full"))))
                       (space:accept-draft s "owner" id :seen seen)))))
      (ok (eq :open (state-of s id)))
      (ok (equal "another" (space:space-read (space:draft-space s id) "owner" :plan)))
      (ok (space:accept-draft s "owner" id :seen seen) "and it can be tried again"))))

(defun copy-files (from to)
  "Copy the files below the directory FROM to TO."
  (labels ((copy (from to)
             (ensure-directories-exist to)
             (dolist (file (uiop:directory-files from))
               (uiop:copy-file file (merge-pathnames (file-namestring file) to)))
             (dolist (directory (uiop:subdirectories from))
               (copy directory
                     (uiop:ensure-directory-pathname
                      (merge-pathnames (first (last (pathname-directory directory))) to))))))
    (copy (truename from) to)))

(deftest-parametrize a-process-that-dies-while-accepting
    ((at) (1) (2) (:end))
  ;; The files as they are right before the event number AT of accepting is written; or after
  ;; the last one, with the directory of the draft still there.
  (with-space-root (elsewhere)
    (with-accepting (s draft id)
      (space:space-write draft "claude-win" :plan "another")
      (space:space-write draft "claude-win" :collab/tasks '("c"))
      (let* ((seen (seen s id))
             (from (space:space-directory s))
             (to (uiop:ensure-directory-pathname
                  (merge-pathnames (space:space-name s) elsewhere)))
             (written 0))
        (let ((*before-append* (lambda (event)
                                 (declare (ignore event))
                                 (incf written)
                                 (when (if (eq :end at) (= 1 written) (= at written))
                                   (copy-files from to)))))
          (space:accept-draft s "owner" id :seen seen))
        (space:close-space s)
        (when (eq :end at)
          (dolist (file (uiop:directory-files from))
            (uiop:copy-file file (merge-pathnames (file-namestring file) to)))
          (ok (uiop:directory-exists-p (merge-pathnames (format nil "drafts/~a/" id) to))))
        (with-open-space (again (space:load-space to))
          (let ((accepted-p (not (eql 1 at))))
            (ok (whole-or-nothing again id))
            (ok (eq (if accepted-p :accepted :open) (state-of again id)))
            (ok (eq accepted-p (not (uiop:directory-exists-p (draft-directory again id)))))
            (unless accepted-p
              (ok (equal '("collab/tasks" "plan") (accept again "owner" id))))))))))

(deftest a-space-closes-while-its-drafts-are-accepted
  (with-space-root (root)
    (let ((s (accepting-space root (lines "[drafts]" "open = 1000"))) (told '()) (slow 0) (accepted 0))
      (loop repeat 15
            do (space:open-space s)
               (space:space-write s "owner" :s5f/limit 30)
               (let ((threads
                       (loop for member in '("claude-win" "codex")
                             collect
                             (let ((member member))
                               (bt2:make-thread
                                (lambda ()
                                  (handler-case
                                      (loop
                                        (let ((id (space:open-draft s member :title "busy")))
                                          (space:space-write (space:draft-space s id) member
                                                             :s5f/note (unique "note"))
                                          (handler-case (when (accept s "owner" id) (incf accepted))
                                            (space:draft-behind ()
                                              (space:reject-draft s "owner" id "late")))))
                                    (error (c) (type-of c)))))))))
                 ;; a slow machine too is at work when the space closes
                 (loop repeat 400
                       while (zerop accepted)
                       do (sleep 0.05))
                 (sleep (+ 0.05 (random 0.15)))
                 (let ((start (get-internal-real-time)))
                   (space:close-space s)
                   (setf slow (max slow (/ (- (get-internal-real-time) start)
                                           internal-time-units-per-second))))
                 (dolist (thread threads)
                   (pushnew (bt2:join-thread thread) told))))
      (ok (equal '(space:space-not-open) told) (format nil "~s" told))
      (ok (plusp accepted) (format nil "~a were accepted" accepted))
      (ok (< slow 5) (format nil "the slowest close took ~,2f s" (float slow))))))

;;; What the journal hid

(defun write-hidden (draft how)
  "Write in DRAFT what its journal will not keep: a secret inside a value, with (:INSIDE) no
other difference, or a section with a sensitive name together with another."
  (ecase how
    (:inside (space:space-write draft "owner" :prompt '(:password "hunter3" :n 1)))
    (:more (space:space-write draft "owner" :prompt '(:password "hunter3" :n 2)))
    (:name (space:with-space-member (draft "owner")
             (bb:update-sections (space:space-board draft)
                                 '((:write :secrets/k "hunter3") (:write :best "longer")))))))

(deftest-parametrize what-the-journal-hid-is-not-accepted
    ((how key) (:inside :prompt) (:more :prompt) (:name :secrets/k))
    (flet ((prepared (s)
           (space:space-write s "owner" :prompt '(:password "hunter2" :n 1))
           (space:space-write s "owner" :secrets/k "hunter2")
           (let ((id (space:open-draft s "claude-win" :title "with a secret")))
             (write-hidden (space:draft-space s id) how)
             id))
         (there-p (s)
           (search "hunter3" (princ-to-string (space:space-read s "owner" key)))))
    (with-accepting (s draft other)
      (testing "while the draft stays open the value is there"
        (ok (accept s "owner" (prepared s)))
        (ok (there-p s))))
    (with-accepting (s draft other)
      (let* ((id (prepared s))
             (before (space:space-read s "owner" key)))
        (space:close-space (space:draft-space s id))
        (let ((change (find (string-downcase key)
                            (getf (space:draft-changes s "owner" id) :changes)
                            :key (lambda (change) (getf change :key)) :test #'string=)))
          (ok (getf change :lost) "it is shown as a change that is lost"))
        (let ((refusal (refused 'space:draft-error s (lambda () (accept s "owner" id)))))
          (ok (and refusal (search (string-downcase key) (princ-to-string refusal)))))
        (ok (equal before (space:space-read s "owner" key)))
        (ok (signals (space:refresh-draft s "owner" id) 'space:draft-error))
        (testing "written again it is accepted"
          (write-hidden (space:draft-space s id) how)
          (ok (accept s "owner" id))
          (ok (there-p s)))))))

(deftest what-the-journal-keeps-is-accepted-after-a-reopen
  (with-accepting (s draft other)
    (space:space-write s "owner" :secrets/k "hunter2")
    (let ((id (space:open-draft s "claude-win" :title "a secret alone")))
      (space:space-write (space:draft-space s id) "owner" :secrets/k "hunter3")
      (space:close-space (space:draft-space s id))
      (ok (equal '("secrets/k") (accept s "owner" id)))
      (ok (equal "hunter3" (space:space-read s "owner" :secrets/k))))))

(deftest a-draft-of-an-older-version-is-written-again-first
  ;; Its journal does not say what it hid.
  (with-accepting (s draft other)
    (let ((id nil))
      (labels ((forget (tree)
                 (loop for rest on tree
                       do (when (eq :noted (car rest)) (setf (cadr rest) nil))
                          (when (consp (car rest)) (forget (car rest)))
                       while (consp (cdr rest)))))
        (let ((*before-append* (lambda (event)
                                 (when (typep event 'task-protocol:step-completed)
                                   (forget (task-protocol:step-result event))))))
          (setf id (space:open-draft s "claude-win" :title "of 0.36.0"))))
      (space:space-write (space:draft-space s id) "claude-win" :plan "another")
      (space:close-space (space:draft-space s id))
      (ok (refused 'space:draft-error s (lambda () (accept s "owner" id))))
      (space:space-write (space:draft-space s id) "claude-win" :plan "another")
      (ok (accept s "owner" id)))))

;;; Turned down

(deftest a-draft-is-turned-down-with-a-reason
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another" :support '(:s5f/limit))
    (space:space-write draft "owner" :prompt '(:password "hunter3"))
    (ok (refused 'space:draft-error s (lambda () (space:reject-draft s "owner" id ""))))
    (ok (refused 'space:space-forbidden s
                 (lambda () (space:reject-draft s "claude-win" id "mine")))
        "who opened it closes it")
    (let ((board (on-the-board s)) (events (journaled s)))
      (ok (eq :rejected (getf (space:reject-draft s "owner" id "Too soon.") :state)))
      (ok (= 1 (- (journaled s) events)))
      (ok (equal board (on-the-board s))))
    (ok (not (uiop:directory-exists-p (draft-directory s id))))
    (let* ((record (space:draft-record s "owner" id))
           (plan (find "plan" (getf record :changes) :key (lambda (c) (getf c :key)) :test #'string=)))
      (ok (equal '(:rejected "Too soon." "owner")
                 (mapcar (lambda (field) (getf record field)) '(:state :reason :decided-by))))
      (ok (equal '("another" ("claude-win") "s5f/limit")
                 (list (getf plan :value) (getf plan :by) (first (first (getf plan :from)))))
          "it is a case: what it would have been, and from what")
      (ok (not (search "hunter3" (princ-to-string record))) "a secret is not in it"))))

;;; Sent back

(deftest who-may-not-accept-a-draft-may-not-send-it-back
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (space:ready-draft s "claude-win" id "Longer.")
    (dolist (text '(nil "" 7))
      (ok (refused 'space:draft-error s (lambda () (space:return-draft s "owner" id text)))
          "it says nothing"))
    (let ((refusal (refused 'space:space-forbidden s
                            (lambda () (space:return-draft s "claude-win" id "mine")))))
      (ok refusal "who opened it is not somebody else")
      (ok (equal (list "accept" (format nil "space/draft/~a" id))
                 (and refusal (list (space:space-forbidden-action refusal)
                                    (space:space-forbidden-resource refusal))))))
    (ok (eq :ready (state-of s id)))
    (space:with-space-member (draft "owner")
      (ok (signals (space:return-draft s "owner" id "from inside") 'space:space-forbidden)))
    (space:close-draft s "claude-win" id)
    (ok (refused 'space:draft-not-open s
                 (lambda () (space:return-draft s "owner" id "too late"))))))

(deftest a-draft-is-sent-back-with-a-sentence
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (space:ready-draft s "claude-win" id "Longer.")
    (let ((board (on-the-board s)) (events (journaled s)) (seen (seen s id)))
      (let ((sent (space:return-draft s "owner" id "Say why.")))
        (ok (eq :open (getf sent :state)))
        (ok (equal '(("owner" "Say why."))
                   (loop for asked in (getf sent :asked-for)
                         collect (list (getf asked :by) (getf asked :text))))))
      (ok (= 1 (- (journaled s) events)))
      (ok (equal board (on-the-board s)) "nothing of it reaches the space")
      (ok (eql seen (seen s id)) "the draft itself is as it was"))
    (ok (eq :open (state-of s id)))
    (testing "its author goes on, and who asked sees what they asked for"
      (space:space-write draft "claude-win" :plan "another, because")
      (space:ready-draft s "claude-win" id "With the reason.")
      (let ((shown (space:draft-changes s "owner" id)))
        (ok (eq :ready (getf shown :state)))
        (ok (string= "With the reason." (getf shown :note)))
        (ok (equal '("Say why.") (mapcar (lambda (asked) (getf asked :text))
                                         (getf shown :asked-for)))))
      (space:return-draft s "codex" id "Shorter.")
      (ok (equal '("owner" "codex") (mapcar (lambda (asked) (getf asked :by))
                                            (getf (space:draft-changes s "claude-win" id)
                                                  :asked-for)))
          "oldest first"))
    (testing "it can be accepted all the same, and the record keeps the sentences"
      (ok (equal '("plan") (accept s "owner" id)))
      (ok (= 2 (length (getf (space:draft-record s "owner" id) :asked-for)))))))

(deftest who-may-not-read-all-of-a-draft-may-send-it-back
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (space:space-write draft "owner" :secrets/k "hunter2")
    (ok (space:return-draft s "codex" id "Without what I cannot see."))
    (ok (refused 'space:space-forbidden s (lambda () (accept s "codex" id)))
        "and accepts it no more than before")))

(deftest what-was-asked-for-survives-a-reopen
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (space:ready-draft s "claude-win" id "Longer.")
    (space:return-draft s "owner" id "Say why.")
    (space:close-space s)
    (space:open-space s)
    (let ((shown (space:draft-changes s "owner" id)))
      (ok (eq :open (getf shown :state)))
      (ok (equal '("Say why.") (mapcar (lambda (asked) (getf asked :text))
                                       (getf shown :asked-for)))))))

;;; Brought up to date

(defun refresh-with (space member id choice)
  "Refresh the draft ID; CHOICE is the restart for each conflict, with its arguments."
  (handler-bind ((space:draft-conflict
                   (lambda (c)
                     (declare (ignore c))
                     (apply #'invoke-restart choice))))
    (space:refresh-draft space member id)))

(deftest a-draft-is-brought-up-to-date
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (space:space-write draft "claude-win" :s5f/note "short")
    (space:ready-draft s "claude-win" id "Look.")
    (let ((seen (seen s id)))
      (space:space-write s "owner" :collab/tasks '("d"))
      (space:space-write s "owner" :plan "mine")
      (space:space-write s "owner" :s5f/limit 20)
      (settle s)
      (ok (equal '("s5f/limit") (behind s "owner" id)))
      (let* ((space-before (everything s))
             (after (space:refresh-draft s "claude-win" id)))
        (ok (equalp space-before (everything s)) "nothing is written in the space")
        (ok (equal '(() ()) (list (getf after :behind) (getf after :moved))))
        (ok (equal '("collab/tasks" "s5f/note") (names (getf after :changes))))
        (ok (equal '("claude-win" "claude-win")
                   (mapcar (lambda (change) (getf change :by)) (getf after :changes))))
        (ok (null (getf after :refused)))
        (ok (eq :open (state-of s id)) "somebody has to say again that it is ready"))
      (ok (equal '("mine" 4 20)
                 (mapcar (lambda (key) (space:space-read draft "owner" key))
                         '(:plan :count :s5f/limit)))
          "its experts ran")
      (ok (refused 'space:draft-changed s (lambda () (space:accept-draft s "owner" id :seen seen)))
          "and somebody has to look again")
      (testing "also after a reopen"
        (let ((changes (space:draft-changes s "owner" id)))
          (space:close-space draft)
          (ok (equal changes (space:draft-changes s "owner" id)))))
      (ok (refused 'space:space-forbidden s (lambda () (accept s "claude-win" id)))
          "whose it is did not change")
      (ok (accept s "owner" id))
      (ok (null (set-exclusive-or '("a" "b" "c" "d") (space:space-read s "owner" :collab/tasks)
                                  :test #'string=)))
      (ok (equal '("claude-win") (getf (space:entry-justification s :collab/tasks) :written-by))))))

(deftest-parametrize a-section-both-changed-is-asked-about
    ((choice in-the-draft changes accepted)
     ('(space:use-draft) "another" '("plan") "another")
     ('(space:use-space) "mine" '() nil)
     ('(use-value "both") "both" '("plan") "both"))
    (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (space:space-write s "owner" :plan "mine")
    (let ((conflict (signalled 'space:draft-conflict
                               (lambda () (space:refresh-draft s "claude-win" id)))))
      (ok (equal '("plan" :write "another" "mine" "owner" nil)
                 (and conflict
                      (list (space:draft-conflict-key conflict) (space:draft-conflict-kind conflict)
                            (space:draft-conflict-value conflict)
                            (space:draft-conflict-space-value conflict)
                            (space:draft-conflict-by conflict)
                            (space:draft-conflict-removed-p conflict))))))
    (ok (equal '("plan") (getf (space:draft-changes s "owner" id) :behind)) "and nothing is done")
    (let ((after (refresh-with s "claude-win" id choice)))
      (ok (equal changes (names (getf after :changes))))
      (ok (null (getf after :behind))))
    (ok (equal in-the-draft (space:space-read draft "owner" :plan)))
    (space:close-space draft)
    (ok (equal changes (names (getf (space:draft-changes s "owner" id) :changes))) "after a reopen")
    (when accepted
      (ok (accept s "owner" id))
      (ok (equal accepted (space:space-read s "owner" :plan))))))

(deftest nothing-is-done-before-every-conflict-is-decided
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (space:space-write draft "claude-win" :s5f/limit 20)
    (space:space-write s "owner" :plan "mine")
    (space:space-write s "owner" :s5f/limit 30)
    (let ((before (journaled draft))
          (asked '()))
      ;; a value for the first, and no word about the second
      (block refresh
        (handler-bind ((space:draft-conflict
                         (lambda (conflict)
                           (push (space:draft-conflict-key conflict) asked)
                           (if (rest asked)
                               (return-from refresh)
                               (use-value (if (equal "plan" (first asked)) "both" 25) conflict)))))
          (space:refresh-draft s "claude-win" id)))
      (ok (= 2 (length asked)))
      (ok (= before (journaled draft)) "the value is not written"))
    (testing "decided, both are in it"
      (let ((after (handler-bind ((space:draft-conflict
                                    (lambda (conflict)
                                      (use-value (if (equal "plan" (space:draft-conflict-key conflict))
                                                     "both"
                                                     25)
                                                 conflict))))
                     (space:refresh-draft s "claude-win" id))))
        (ok (null (getf after :behind)))
        (ok (equal "both" (space:space-read draft "owner" :plan)))
        (ok (eql 25 (space:space-read draft "owner" :s5f/limit)))))))

(deftest what-was-removed-on-one-side
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (space:with-space-member (s "owner")
      (bb:remove-section (space:space-board s) :plan)
      (bb:remove-section (space:space-board s) :s5f/limit))
    (ok (space:draft-conflict-removed-p
         (signalled 'space:draft-conflict (lambda () (space:refresh-draft s "claude-win" id)))))
    (refresh-with s "claude-win" id '(space:use-draft))
    (ok (null (space:space-read draft "owner" :s5f/limit)))
    (ok (equal '("plan") (accept s "owner" id)))
    (ok (equal "another" (space:space-read s "owner" :plan)))))

(deftest the-restart-of-a-draft-that-is-behind-refreshes-it
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :plan "another")
    (space:space-write s "owner" :plan "mine")
    (let ((before (everything s)))
      (ok (null (handler-bind ((space:draft-behind
                                 (lambda (c) (declare (ignore c)) (invoke-restart 'space:refresh-draft)))
                               (space:draft-conflict
                                 (lambda (c) (declare (ignore c)) (invoke-restart 'space:use-draft))))
                  (accept s "owner" id))))
      (ok (equalp before (everything s)) "nothing is accepted"))
    (ok (accept s "owner" id))
    (ok (equal "another" (space:space-read s "owner" :plan)))))

(deftest a-refresh-runs-the-checkers-again
  (with-accepting (s draft id)
    (space:space-write draft "claude-win" :s5f/note "nine char")
    (space:space-write s "owner" :s5f/limit 5)
    (let ((after (space:refresh-draft s "claude-win" id)))
      (ok (equal '(("s5f/note" "short"))
                 (loop for refusal in (getf after :refused)
                       collect (list (getf refusal :key) (getf refusal :checker))))))
    (ok (refused 'space:section-check-failed s (lambda () (accept s "owner" id))))))

(deftest a-conflict-in-what-may-not-be-read
  (with-accepting (s draft id)
    (space:space-write draft "owner" :secrets/k "hunter2")
    (space:space-write s "owner" :secrets/k "hunter3")
    (let ((refusal (signalled 'space:draft-error
                              (lambda () (space:refresh-draft s "claude-win" id)))))
      (ok refusal)
      (ok (not (typep refusal 'space:draft-conflict)))
      (ok (not (search "secrets" (string-downcase (princ-to-string refusal))))))
    (ok (refresh-with s "owner" id '(space:use-draft)))))

(deftest who-may-bring-it-up-to-date
  (with-draft (s draft id)
    (space:space-write draft "claude-win" :collab/tasks '("c"))
    (ok (signals (space:refresh-draft s "codex" id) 'space:space-forbidden))
    (ok (space:refresh-draft s "claude-win" id))))
