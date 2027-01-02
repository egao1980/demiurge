;;;; Every part of Demiurge spaces on one space, doing one job (#124): the release desk of
;;;; demos/desk. The demo does the steps, this file says what each must leave on the board.
;;;; A test of a slice says that the slice works. Here they have to work with each other.

(defpackage #:demiurge/integration/tests
  (:use #:cl #:rove #:demiurge/desk)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:bb #:blackboard-protocol)))

(in-package #:demiurge/integration/tests)

(defmacro not-yet (form issue &optional description)
  "FORM should be true and is not until ISSUE is done. When this fails, ISSUE is done here:
make it an OK."
  `(ng ,form (format nil "not yet, ~a~@[: ~a~]" ,issue ,description)))

(defun left (desk key)
  "What a step of the job left for its checks."
  (getf (desk-remembered desk) key))

(defun why (desk key)
  (space:entry-justification (desk-space desk) key))

(defun sources (desk key)
  (mapcar (lambda (input) (getf input :entry)) (getf (why desk key) :from)))

(defun impasses (desk kind)
  (remove kind (space:space-impasses (desk-space desk))
          :key (lambda (impasse) (getf impasse :kind)) :test-not #'eq))

(defun check-errors (desk)
  "The only errors a board of this job records are refusals of checkers."
  (ok (null (remove 'space:section-check-failed
                    (bb:blackboard-errors (space:space-board (desk-space desk)))
                    :key (lambda (entry) (getf entry :type))))
      "no expert failed"))

(defun check-opening (desk)
  (testing "the manifest: who is there, and what runs"
    (ok (equal '("owner" "claude-win" "claude-mac" "visitor" "collab")
               (mapcar #'space:member-name (space:space-members (desk-space desk)))))
    (ok (equal '("buyer" "counter" "detective" "farm" "planner" "scribe" "triage" "writer")
               (sort (copy-list (space:space-running-experts (desk-space desk))) #'string<))))
  (testing "without a role a member sees the manifest, and in it no section it may not read"
    (ok (search "textkit-1.4" (left desk :visitor-manifest)))
    (ng (search "verdicts" (left desk :visitor-manifest)))
    (destructuring-bind (answer failed) (left desk :visitor-read)
      (ok failed)
      (ok (search "no-role" (told answer "reason")))))
  (testing "a tie is an impasse until the control board settles it"
    (ok (eq :open (getf (left desk :first-tie) :state)))
    (ok (eq :dissolved (getf (first (impasses desk :tie)) :state))))
  (not-yet (zerop (left desk :asked-at-opening)) "demiurge#133"
           "no model is asked about a tie it has nothing to say on"))

(defun check-reports (desk)
  (testing "each kind of expert without a model concludes, and from what"
    (ok (equal "1 of 4 jobs passed" (entry desk :status)))
    (ok (equal '((:job "unit-mac" :action "retry") (:job "unit-windows" :action "fix"))
               (entry desk :verdicts)))
    (ok (equal '((:job "unit-mac" :slot "tuesday") (:job "unit-windows" :slot "monday"))
               (entry desk :schedule)))
    (ok (equal '(54/5) (entry desk :cost)))
    (ok (equal '(:computed :derived :derived :derived)
               (mapcar (lambda (key) (space:entry-origin (desk-space desk) key))
                       '(:status :verdicts :schedule :cost)))))
  (testing "the plan rests on the verdicts, those on what an agent reported over MCP"
    (ok (equal '("verdicts" "slots") (sources desk :schedule)))
    (ok (equal '("reports") (sources desk :verdicts)))
    (ok (equal '("claude-win" :asserted)
               (list (getf (why desk :reports) :author) (getf (why desk :reports) :origin))))
    (ok (equal '("machines" "tests") (sources desk :cost)))))

(defun check-gate (desk)
  (testing "one rule answers in Lisp, over MCP and in the console"
    (ok (search "no-operator-rule" (left desk :refused-here)))
    (ok (equal (left desk :refused-here) (left desk :refused-over-mcp)))
    (ok (search "claude-mac" (left desk :refused-in-the-console)))
    (ok (equal '("monday" "tuesday") (entry desk :slots)))))

(defun check-shared-work (desk)
  (testing "an expert bids beside the agents, and the rule awards"
    (ok (equal '("claude-mac" "claude-win" "farm")
               (sort (mapcar (lambda (bid) (getf bid :lane)) (left desk :bids)) #'string<)))
    (ok (equal "claude-win" (left desk :taker)) "the cheapest that has the cores")
    (ok (eq :done (left desk :task-state))))
  (testing "the bid of the expert is withdrawn when the task is gone"
    (ok (null (entry desk :farm/bids)))))

(defun check-cause (desk)
  (testing "the child read the log through the gate of the space, and the call is recorded"
    (let ((calls (space:space-tool-calls (desk-space desk) :author "detective")))
      (ok calls)
      (ok (every (lambda (call) (equal "fs/read_text_file" (space:tool-call-tool call))) calls))))
  (testing "its guess was refused and nothing of it is on the board"
    (let ((failed (getf (left desk :goal-impasse) :failed)))
      (ok (equal '("detective") (mapcar (lambda (attempt) (getf attempt :by)) failed)))
      (ok (search "the network was slow" (getf (first failed) :reason))))
    (ok (null (left desk :cause-before))))
  (testing "an agent resolved it in the workspace, past the same checker"
    (ok (equal "a backslash is not taken as a separator" (entry desk :cause)))
    (ok (equal "claude-win" (getf (why desk :cause) :author)))
    (ok (equal '(:resolved "claude-win")
               (let ((impasse (first (impasses desk :goal))))
                 (list (getf impasse :state) (getf impasse :by)))))))

(defun check-notes (desk)
  (testing "the writer runs on a handoff and not before"
    (ok (eql 0 (left desk :before-the-handoff)))
    (ok (eql 2 (count "writer" (desk-models-asked desk) :test #'string=))
        "once for the tool, once for the draft"))
  (testing "its draft and the first of the agent met the same counterexample"
    (ok (eq :refused (getf (left desk :proposal) :state)))
    (ok (search "a backslash" (princ-to-string (getf (left desk :proposal) :checks))))
    (ok (second (left desk :second-draft))))
  (testing "the one that says the cause is accepted"
    (ok (equal "claude-mac" (getf (why desk :notes) :author)))
    (ok (equal '(:accepted) (mapcar (lambda (check) (getf check :verdict))
                                    (getf (why desk :notes) :checks)))))
  (not-yet (notany (lambda (impasse) (eq :open (getf impasse :state))) (impasses desk :refused))
           "demiurge#131" "the notes are written, nobody is stuck"))

(defun check-memory (desk)
  (testing "the block the agents keep, within its limit"
    (ok (equal "Notes are short." (entry desk :memory/project)))
    (ok (second (left desk :too-long))))
  (testing "the writer saw it, and its turn is in the chronicle"
    (ok (search "Notes are short." (getf (entry desk :memory/chronicle/writer/1) :text))))
  (testing "the scribe condensed the cause, the notes and the turn"
    (ok (equal "1.4.0: a backslash was no separator on Windows; notes written."
               (entry desk :memory/summary)))
    (ok (null (set-exclusive-or '("cause" "notes" "memory/chronicle/writer/1"
                                  "memory/chronicle/writer/2")
                                (sources desk :memory/summary) :test #'string=)))))

(defun check-same (pair)
  "PAIR is what was there before the desk was closed and after it was opened."
  (destructuring-bind (before after) pair
    (loop for (key value) on before by #'cddr
          do (ok (equalp value (getf after key)) (format nil "~(~a~) are as they were" key)))))

(defun check-overnight (desk)
  (testing "closed and opened: everything is there and nothing ran twice"
    (check-same (left desk :overnight)))
  (testing "in a replay the writer is asked again and its tool is not"
    (ok (eql 0 (left desk :looked-up-in-replay)))
    (destructuring-bind (notes author) (left desk :notes-in-replay)
      (ok (equal "writer" author))
      (ok (search "Fixed: a backslash" notes)))))

(defun check-learning (desk)
  (testing "the correction made in the console is the case the rule was tried on"
    (ok (equal "correction/1" (left desk :case)))
    (let ((lesson (first (space:space-lessons (desk-space desk)))))
      (ok (equal '("correction/1") (getf lesson :cases)))
      (ok (equal '(:accepted "claude-win" "owner")
                 (list (getf lesson :state) (getf lesson :by) (getf lesson :decided-by))))))
  (testing "an agent does not accept its lesson, and until then it changes nothing"
    (ok (second (left desk :own-lesson)))
    (ng (find "docs" (left desk :before-accepting)
              :key (lambda (verdict) (getf verdict :job)) :test #'string=)))
  (testing "the learned verdict reaches the planner: no plan, and why"
    (destructuring-bind (schedule conflict) (left desk :conflict)
      (ok (null schedule))
      (ok (find "one-slot" conflict :key (lambda (entry) (getf entry :constraint))
                                    :test #'string=))))
  (testing "with one slot more there is a plan, and no conflict"
    (destructuring-bind (schedule conflict) (left desk :three-slots)
      (ok (eql 3 (length schedule)))
      (ok (null conflict))))
  (testing "what rested on a failure goes with it, all the way"
    (ok (equal "3 of 4 jobs passed" (entry desk :status)))
    (ok (equal '((:job "docs" :action "more-memory")) (entry desk :verdicts)))
    (ok (equal '("docs") (mapcar (lambda (at) (getf at :job)) (entry desk :schedule))))))

(defun check-release (desk)
  (testing "the agent's write waited for the person, and then it was the agent's"
    (ok (null (left desk :release-before)))
    (ng (second (left desk :release-answer)))
    (ok (equal "textkit 1.4.0 is out" (entry desk :release)))
    (ok (equal "claude-win" (space:section-author (desk-space desk) :release)))))

(defun check-record (desk)
  (testing "opened once more, after the lesson and the release"
    (check-same (left desk :at-the-end)))
  (testing "a console in this process shows what the one over the wire shows"
    (destructuring-bind (here there) (left desk :two-consoles)
      (ok (search "textkit 1.4.0 is out" here))
      (ok (equal here there)))))

(deftest a-release-on-one-space
  (call-with-desk
   (lambda (desk)
     (loop for (step check) in '((the-desk-opens check-opening)
                                 (reports-come-in check-reports)
                                 (one-gate-on-every-way check-gate)
                                 (work-is-shared check-shared-work)
                                 (nobody-knows-the-cause check-cause)
                                 (the-notes-are-drafted check-notes)
                                 (what-is-remembered check-memory)
                                 (the-desk-closes-overnight check-overnight)
                                 (the-desk-learns check-learning)
                                 (the-release check-release)
                                 (the-record check-record))
           do (funcall step desk)
              (progn (funcall check desk) (check-errors desk))))))

(deftest enter-sends-a-form-over-the-wire
  (call-with-desk
   (lambda (desk)
     (the-desk-opens desk)
     (reports-come-in desk)
     (let ((owner (desk-terminal desk)))
       (open-entry desk "verdicts" "It is marked as a conclusion.")
       (click owner "[ This is wrong... ]")
       (shows owner "What is wrong with it")
       (type-line owner "The docs job is missing.")
       (shows owner "What is wrong with it: The docs job is missing.")
       (press-enter owner)
       (loop repeat 20 until (entry desk :rejections) do (sleep 0.1))
       (not-yet (entry desk :rejections) "ui-backend-tui#37"
                "Enter does here what it does in the terminal of this process")
       (click owner "[ Say so ]")
       (shows owner "owner said verdicts is wrong.")
       (ok (entry desk :rejections) "the button does")))))
