(in-package #:demiurge/console/tests)

;;; What is shown -------------------------------------------------------------------------

(deftest the-four-origins-look-different
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (testing "in the table"
        (ok (shows-p run "\"report\" | \"● entered\" | \"owner\""))
        (ok (shows-p run "\"slowest\" | \"ƒ computed\" | \"slowest-step\" | \"tests\""))
        (ok (shows-p run "\"clashes\" | \"∴ derived\" | \"clash-finder\""))
        (ok (shows-p run "\"cause\" | \"? asserted\" | \"claude\""))
        (ok (shows-p run "\"assumption\"")))
      (testing "and beside the value"
        (click-entry run "cause")
        (ok (until run "asserted by claude, an assumption"))
        (ok (shows-p run "Level: hypothesis"))
        (click-entry run "report")
        (ok (until run "entered by owner")))
      (testing "a declared section with no value is there, empty"
        (ok (shows-p run "\"release\" | \"  (empty)\""))))))

(deftest a-write-elsewhere-shows-up
  (with-space (s)
    (with-console (run s)
      (space:space-write s "claude" :cause "The cache is cold.")
      (ok (until run "The cache is cold."))
      (testing "from another thread, while the experts work"
        (bt2:join-thread
         (bt2:make-thread (lambda ()
                            (space:space-write s "owner" :timings '(("link" 5)))
                            (space:run-space s))))
        (ok (until run "\"slowest\" | \"ƒ computed\""))
        (ok (until run "0 waiting" :test #'not)))
      (testing "a removal too"
        (space:with-space-member (s "owner")
          (bb:remove-section (space:space-board s) :cause))
        (ok (until run "The cache is cold." :test #'not))))))

(deftest a-member-sees-what-it-may-read
  (with-space (s)
    (space:space-write s "owner" :salaries '(("ada" 10)))
    (space:run-space s)
    (space:space-write s "owner" :cause "Money." :support '(:salaries))
    (with-console (run s :member "ada")
      (ok (shows-p run "You are ada"))
      (ng (shows-p run "salaries"))
      (click-entry run "cause")
      (until run "Level: hypothesis")
      (press run "How?")
      (ok (until run "supported by an entry you may not read"))
      (ng (shows-p run "salaries"))
      (testing "by its name neither"
        (run-line run "claude" "why-entry \"salaries\"")
        (ok (until run "An entry you may not read."))))
    (with-console (run s)
      (ok (shows-p run "salaries")))))

(deftest only-a-member-has-a-console
  (with-space (s)
    (ok (signals (console:make-console s "nobody") 'console:not-a-member))
    (testing "an expert is a member of the space and has none"
      (ok (signals (console:make-console s "slowest-step") 'console:not-a-member)))
    (testing "another name"
      (let ((console (handler-bind ((console:not-a-member
                                      (lambda (condition) (use-value "ada" condition))))
                       (console:make-console s "nobody"))))
        (ok (equal "ada" (console:console-member console)))))))

(deftest records-are-a-table
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (click-entry run "lanes")
      (ok (until run "columns \"Version\" | \"Lane\""))
      (ok (shows-p run "\"0.9\" | \"win\"")))))

;;; How and why -----------------------------------------------------------------------------

(deftest how-walks-down-to-what-was-entered
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (click-entry run "cause")
      (until run "Level: hypothesis")
      (press run "How?")
      (ok (until run "How: cause"))
      (ok (until run "computed from"))
      (ok (shows-p run ": asserted by claude, an assumption"))
      (ok (shows-p run ": computed by slowest-step"))
      (testing "what changed since is said"
        (space:space-write s "owner" :report "Three minutes.")
        (ok (until run ": entered by owner, changed since"))
        (ok (shows-p run "\"stale, assumption\"")))
      (testing "a derived entry has its rule and its facts"
        (run-line run "claude" "how-entry \"clashes\"")
        (ok (until run "clash 0.9, by the rule one-lane-per-version"))
        (ok (shows-p run "because lane 0.9 mac"))))))

(deftest entries-that-support-each-other
  (with-space (s)
    (space:space-write s "owner" :report "a")
    (space:space-write s "owner" :cause "b" :support '(:report))
    (space:space-write s "owner" :report "c" :support '(:cause))
    (with-console (run s)
      (run-line run "claude" "how-entry \"report\"")
      (ok (until run "as above"))
      (run-line run "claude" "why-entry \"report\"")
      (ok (until run "rests on it")))))

(deftest why-walks-up-to-what-rests-on-it
  (with-space (s)
    (fill-board s)
    (space:space-write s "owner" :space/control/goal '("release"))
    (space:run-space s)
    (with-console (run s)
      (click-entry run "timings")
      (until run "entered by owner")
      (press run "Why?")
      (ok (until run "the expert slowest-step watches it"))
      (ok (shows-p run "rests on it: computed by slowest-step"))
      (ok (shows-p run "rests on it: asserted by claude"))
      (testing "a goal and its impasse"
        (run-line run "claude" "why-entry \"release\"")
        (ok (until run "the space wants it"))
        (ok (until run "is about it: Nothing gives")))
      (testing "nothing"
        (run-line run "claude" "why-entry \"cause\"")
        (ok (until run "no expert watches it and nothing rests on it"))))))

(deftest the-control-tab
  (with-space (s)
    (fill-board s)
    (space:space-write s "owner" :space/control/goal '("release"))
    (space:run-space s)
    (with-console (run s)
      (person run '("main" "body" "tabs") :select "control")
      (ok (until run "0 waiting. They run when you say so."))
      (ok (shows-p run "\"slowest-step\" | \"function\" | \"timings\""))
      (ok (shows-p run "Impasse 1: "))
      (ok (shows-p run "space/control/goal"))
      (testing "an expert is an object too"
        (click-row run '("main" "body" "tabs" "control-tab" "experts") "slowest-step")
        (ok (until run "Why did slowest-step run?"))))))

;;; Objects that fill arguments ----------------------------------------------------------------

(deftest a-click-fills-the-argument
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (testing "first the command, then the entry"
        (press run "How?")
        (ok (until run "Click an entry: The entry to explain."))
        (click-entry run "slowest")
        (ok (until run "How: slowest"))
        (ng (shows-p run "Click an entry: ")))
      (testing "an entry that a line names is the same object"
        (press run "timings")
        (ok (until run "heading \"timings\"")))
      (testing "two clicks and a form"
        (press run "Conclude...")
        (ok (until run "Click an entry: The entry to write."))
        (click-entry run "release")
        (ok (until run "Click an entry: The entries it rests on"))
        (click-entry run "cause")
        (ok (until run "command-form"))
        (person run '("main" "command-form" "form") :submit '(:value "Ship it."))
        (ok (until run "Ship it."))
        (ok (equal "owner" (space:section-author s :release)))
        (ok (equal '("cause") (mapcar (lambda (support) (getf support :entry))
                                      (getf (space:entry-justification s :release) :support)))))
      (testing "cancelled"
        (press run "Conclude...")
        (until run "Click an entry")
        (press run "Cancel")
        (ok (until run "Click an entry: " :test #'not))
        (click-entry run "report")
        (ok (until run "heading \"report\""))))))

(deftest an-agent-names-the-same-object
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (press run "How?")
      (until run "Click an entry")
      (let ((ui:*ui-agent* "claude"))
        (ui:ui-act '("main" "body" "tabs" "entries") :activate :value "slowest" :run run))
      (ok (until run "How: slowest"))
      (ok (eq :ran (run-line run "claude" "show-entry \"cause\"")))
      (ok (until run "heading \"cause\"")))))

;;; Writing -----------------------------------------------------------------------------------------

(deftest an-agent-writes-as-its-member
  (with-space (s)
    (with-console (run s)
      (testing "what its member may write"
        (ok (eq :ran (run-line run "claude" "write-entry \"cause\" \"The disk is slow.\"")))
        (ok (until run "The disk is slow."))
        (ok (until run "claude writes cause"))
        (ok (equal "claude" (space:section-author s :cause)))
        (ok (eq :asserted (space:entry-origin s :cause))))
      (testing "not what it may not, though the person at the console may"
        (run-line run "claude" "write-entry \"report\" \"All is well.\"")
        (ok (until run "claude writes report: refused."))
        (ng (space:entry-justification s :report)))
      (testing "nobody else is anybody"
        (ok (eq :refused (run-line run "stranger" "write-entry \"cause\" \"x\"")))
        (ok (eq :refused (run-line run "owner" "write-entry \"cause\" \"x\"")))
        (ok (equal "The disk is slow." (space:space-read s "owner" :cause)))))))

(deftest another-person-writes-as-herself
  (with-space (s)
    (with-console (run s)
      (let ((ada (headless:make-headless-view run :principal "ada")))
        (ok (until run "You are owner"))
        (person run '("main" "body" "tabs") :select "members")
        (ok (until run "\"ada\" | \"looks at this console\""))
        (person run '("main" "body" "tabs") :select "board")
        (headless:headless-view-fire ada '("main" "body" "tabs" "entries") :activate
                                     (row-index run "cause"))
        (until run "empty")
        (headless:headless-view-fire ada '("main" "commands" "write-entry") :click)
        (ok (until run "command-form"))
        (headless:headless-view-fire ada '("main" "command-form" "form") :submit
                                     '(:value "The linker."))
        (ok (until run "The linker."))
        (ok (equal "ada" (space:section-author s :cause)))))))

(deftest values-are-data
  (with-space (s)
    (with-console (run s)
      (flet ((write-timings (text)
               (click-entry run "timings")
               (until run "heading \"timings\"")
               (press run "Write...")
               (until run "command-form")
               (person run '("main" "command-form" "form") :submit (list :value text))))
        (write-timings "((\"a\" 1) (\"b\" 2))")
        (ok (until run "owner writes timings"))
        (ok (until run "((\\\"a\\\" 1)" :test #'identity))
        (ok (equal '(("a" 1) ("b" 2)) (space:space-read s "owner" :timings)))
        (write-timings "#.(error \"evaluated\")")
        (ok (until run "is one S-expression"))
        (write-timings "((\"a\" 1)")
        (ok (until run "Not one: (("))
        (ok (equal '(("a" 1) ("b" 2)) (space:space-read s "owner" :timings)))))))

(deftest a-refused-proposal-is-seen
  (with-space (s)
    (with-console (run s)
      (run-line run "claude" "write-entry \"plan\" \"(1 2 3 4)\"")
      (ok (until run "proposal of claude refused"))
      (click-entry run "plan")
      (ok (until run "claude proposes (1 2 3 4): the checker short refused it"))
      (ng (space:entry-justification s :plan)))))

;;; Approvals ------------------------------------------------------------------------------------------

(deftest a-person-answers-a-request
  (with-space (s)
    (with-console (run s)
      (run-line run "claude" "write-entry \"release\" \"0.16.0\"")
      (ok (until run "Waiting for an answer: 1."))
      (person run '("main" "body" "tabs") :select "requests")
      (ok (until run "claude asks to write release"))
      (testing "an agent does not"
        (ok (member (run-line run "claude" "approve-request 1") '(:unavailable :not-allowed)))
        (ok (shows-p run "Waiting for an answer: 1.")))
      (press run "Approve")
      (ok (until run "Nobody waits for an answer."))
      (ok (until run "claude writes release"))
      (ok (equal "0.16.0" (space:space-read s "owner" :release)))
      (ok (equal "claude" (space:section-author s :release)))
      (testing "no is no"
        (run-line run "claude" "write-entry \"release\" \"9.9.9\"")
        (ok (until run "Waiting for an answer: 1."))
        (run-line run "claude" "show-entry \"release\"")
        (press run "Deny")
        (ok (until run "claude writes release: refused."))
        (ok (equal "0.16.0" (space:space-read s "owner" :release)))))))

;;; Rejecting ---------------------------------------------------------------------------------------------

(defun reject (run name reason)
  (click-entry run name)
  (until run (format nil "heading ~s" name))
  (press run "Reject...")
  (until run "command-form")
  (person run '("main" "command-form" "form") :submit (list :reason reason)))

(deftest a-person-rejects-a-conclusion
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (testing "an agent does not"
        (ok (member (run-line run "claude" "reject-entry \"cause\" \"no\"")
                    '(:unavailable :not-allowed)))
        (ok (space:entry-justification s :cause)))
      (reject run "cause" "They run in parallel.")
      (ok (until run "rejected cause"))
      (ng (space:entry-justification s :cause))
      (testing "the case is kept, with what it rested on"
        (let ((case (first (space:space-read s "owner" :rejections))))
          (ok (equal "cause" (getf case :entry)))
          (ok (equal "The tests run one by one." (getf case :value)))
          (ok (equal "claude" (getf case :author)))
          (ok (eq :asserted (getf case :origin)))
          (ok (equal "They run in parallel." (getf case :reason)))
          (ok (equal "owner" (getf case :by)))
          (ok (equal "correction/1" (getf case :case)))
          (ok (equal '((:not "The tests run one by one.")) (getf case :expect)))
          (ok (equal '("slowest" "report")
                     (mapcar (lambda (support) (getf support :entry)) (getf case :support))))))
      (testing "and a person reads it, field by field"
        (click-entry run "rejections")
        (ok (until run "They run in parallel.")))
      (testing "what an expert keeps stays; the case is kept"
        (reject run "slowest" "The clock is wrong.")
        (ok (until run "rejected slowest (slowest-step keeps it"))
        (ok (equal "tests" (space:space-read s "owner" :slowest)))
        (ok (= 2 (length (space:space-read s "owner" :rejections))))))))

(deftest a-rejection-without-a-place-for-the-case
  (with-space (s :rejections nil)
    (fill-board s)
    (with-console (run s)
      (reject run "slowest" "The clock is wrong.")
      (ok (until run "slowest cannot be rejected: the expert slowest-step makes it again"))
      (reject run "cause" "No.")
      (ok (until run "rejected cause"))
      (ng (space:entry-justification s :cause)))))

;;; The run --------------------------------------------------------------------------------------------------

(deftest experts-run-when-the-person-says-so
  (with-space (s)
    (space:space-write s "owner" :timings '(("link" 5)))
    (with-console (run s)
      (testing "an agent does not say so"
        (ok (member (run-line run "claude" "run-experts") '(:unavailable :not-allowed))))
      (press run "Run experts")
      (ok (until run "\"ƒ computed\" | \"slowest-step\" | \"link\""))
      (ok (until run "the experts ran")))))

(deftest experts-that-run-by-themselves
  (with-space (s)
    (bb:start-scheduler (space:space-board s))
    (unwind-protect
         (with-console (run s)
           (ok (shows-p run "button \"Run experts\" [main commands run-experts] (disabled)")))
      (bb:stop-scheduler (space:space-board s)))))

(deftest an-agent-is-let-in-by-the-host
  (testing "run-console keeps agents out unless it is told otherwise"
    (with-space (s)
      (let* ((backend (make-instance 'headless:headless-backend))
             (seen nil)
             (thread (bt2:make-thread
                      (lambda ()
                        (console:run-console s "owner" :backend backend :name "console-test")))))
        (loop repeat 500
              until (setf seen (ui:find-ui-run "console-test"))
              do (sleep 0.01))
        (ok (eq :none (ui:ui-run-agent-access seen)))
        (ok (signals (ui:ui-tree :run seen) 'ui:ui-not-actionable))
        (ui:ui-stop seen)
        (bt2:join-thread thread)
        (testing "and leaves nothing on the board"
          (ng (find-if (lambda (id) (typep id 'console:console))
                       (bb:list-section-write-interceptors (space:space-board s)))))))))

(deftest a-closed-space
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (space:close-space s)
      (click-entry run "cause")
      (ok (until run "not open")))))

;;; A terminal ---------------------------------------------------------------------------------------------------

(defun screen (run)
  (format nil "~{~a~%~}" (uit:ui-tui-screen run)))

(defun click-text (run text)
  "Press and release the mouse where the screen has TEXT."
  (loop for line in (uit:ui-tui-screen run)
        for row from 0
        for col = (search text line)
        when col
          do (dolist (action '(:press :release))
               (uit:ui-tui-input run (tui:make-mouse-message :action action :button :left
                                                             :x (1+ col) :y row)))
             (ui:ui-run-step run)
             (return t)))

(deftest a-person-clicks-in-a-terminal
  (with-space (s)
    (fill-board s)
    (with-console (run s :backend (uit:make-ui-tui-backend :cols 150 :rows 36 :clock :virtual))
      (ok (search "? asserted" (screen run)))
      (ok (click-text run "[ How? ]"))
      (ok (until run "Click an entry"))
      (ok (click-text run "slowest"))
      (ok (until run "computed from"))
      (ok (search "[ timings ]: entered by owner" (screen run)))
      (testing "a value draws only itself"
        (space:space-write s "claude" :cause (format nil "red~c[31m" (code-char 27)))
        (ok (until run "31m"))
        (ng (find (code-char 27) (screen run)))))))
