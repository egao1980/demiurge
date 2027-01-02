(in-package #:demiurge/console/tests)

;;; The console for people (docs/CONSOLE-PEOPLE.md): values as people read them, plain
;;; words, what needs the member, what happened, forms made from the section, and actions
;;; where they apply.

(defun home (run)
  (person run '("main" "body" "tabs") :select "home"))

(defun fill-form (run fields)
  (until run "item-form")
  (person run '("main" "item-form" "form") :submit fields))

;;; Values ---------------------------------------------------------------------------------

(deftest values-read-as-people-read-them
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (testing "rows are said row by row, not printed"
        (ok (shows-p run "\"lanes\" | \"0.9 mac · 0.9 win\""))
        (ok (shows-p run "\"timings\" | \"compile 40 · tests 75\""))
        (ng (shows-p run "((:version"))
        (ng (shows-p run "((\\\"compile")))
      (testing "a text is the text"
        (ok (shows-p run "\"report\" | \"The build takes two minutes.\"")))
      (testing "an item with no value says so"
        (ok (shows-p run "\"release\" | \"nothing yet\"")))
      (testing "on the right a text is text and rows are a table with the fields"
        (click-entry run "lanes")
        (ok (until run "columns \"Version\" | \"Lane\""))
        (click-entry run "timings")
        (ok (until run "\"compile\" | \"40\""))))))

(deftest lisp-is-shortened-by-whole-forms
  (with-space (s)
    (space:space-write s "owner" :timings
                       (list (make-list 30 :initial-element :a) #(1 2 3) "tail"))
    (with-console (run s)
      (let* ((text (outline run))
             (start (search "\"timings\" | \"" text))
             (cell (and start (subseq text (+ start (length "\"timings\" | \""))
                                      (search "\" | " text :start2 (+ start 14))))))
        (ok cell)
        (ok (<= (length cell) 60))
        (testing "every parenthesis that opens closes"
          (ok (= (count #\( cell) (count #\) cell))))))))

(deftest a-section-names-its-presentation
  (with-space (s :extra "[[section]]~%key = \"notes\"~%presentation = \"list\"~%")
    (space:space-write s "owner" :notes '("one" "two"))
    (with-console (run s)
      (ok (shows-p run "\"notes\" | \"one, two\""))
      (click-entry run "notes")
      (ok (until run "list [main body detail value]")))))

;;; Words --------------------------------------------------------------------------------------

(deftest plain-words
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (testing "where an item comes from is said in words"
        (ok (shows-p run "\"written by owner\""))
        (ok (shows-p run "\"worked out by slowest-step\""))
        (ok (shows-p run "\"from the rules of clash-finder\""))
        (ok (shows-p run "\"concluded by claude, not checked\"")))
      (testing "the program's words are not on the screen"
        (ng (shows-p run "● entered"))
        (ng (shows-p run "? asserted"))
        (ng (shows-p run "\"Origin\""))
        (ng (shows-p run "\"Entry\"")))
      (testing "on the right, a sentence"
        (click-entry run "cause")
        (ok (until run "claude concluded it from slowest and report."))
        (ok (shows-p run "Nobody checked it."))
        (ok (shows-p run "It is marked as a hypothesis."))
        (click-entry run "slowest")
        (ok (until run "slowest-step worked it out from timings.")))
      (testing "the precise terms on demand"
        (press run "Exact terms")
        (ok (until run "\"Origin\""))
        (ok (shows-p run "\"asserted\""))
        (press run "Plain words")
        (ok (until run "\"Origin\"" :test #'not))))))

(deftest the-corrections-are-called-corrections
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (testing "the section that keeps them has the word of the screen"
        (ok (shows-p run "\"corrections\" | "))
        (ng (shows-p run "\"rejections\" | ")))
      (testing "and its own name in the exact terms"
        (press run "Exact terms")
        (ok (until run "\"rejections\" | "))))))

(deftest what-changed-since-is-out-of-date
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (space:space-write s "owner" :report "Three minutes.")
      (ok (until run "\"out of date; concluded by claude\""))
      (click-entry run "cause")
      (ok (until run "It is out of date: what it rests on changed since.")))))

;;; What needs the member ----------------------------------------------------------------------

(deftest home-says-what-needs-you
  (with-space (s :lessons t)
    (with-console (run s)
      (testing "nothing"
        (ok (shows-p run "Nothing needs you.")))
      (testing "somebody asks for permission"
        (run-line run "claude" "write-entry \"release\" \"0.16.0\"")
        (ok (until run "claude asks your permission to change release: 0.16.0"))
        (ok (shows-p run "Needs you (1)"))
        (press run "Allow")
        (ok (until run "Nothing needs you."))
        (ok (equal "0.16.0" (space:space-read s "owner" :release))))
      (testing "a change that a check refused"
        (run-line run "claude" "write-entry \"plan\" \"(1 2 3 4)\"")
        (ok (until run "claude proposed a change to plan. The check short refused it.")))
      (testing "the space is stuck"
        (space:space-write s "owner" :space/control/goal '("release2"))
        (space:run-space s)
        (ok (until run "Stuck: Nothing gives ")))
      (testing "a suggestion waits"
        (fill-board s)
        (space:correct-entry s "owner" :clashes "wrong" :expect '((:lacks (:version "0.9"))))
        (space:propose-rule s "claude" "clash-finder"
                            "(rule x (:clash ?v) :- (:lane ?v \"zzz\"))"
                            :cases '("correction/1"))
        (ok (until run "claude suggests a rule for clash-finder. Nobody tried it yet."))
        (press run "Try it")
        (ok (until run "The rule claude suggests for clash-finder failed its trial."))))))

(deftest what-needs-you-is-for-the-member
  (with-space (s :lessons t)
    (fill-board s)
    (space:correct-entry s "owner" :clashes "wrong" :expect '((:lacks (:version "0.9"))))
    (space:propose-rule s "claude" "clash-finder" "(rule x (:clash ?v) :- (:lane ?v \"zzz\"))"
                        :cases '("correction/1"))
    (testing "ada may not read the lessons, so none waits for her"
      (with-console (run s :member "ada")
        (ok (shows-p run "Nothing needs you."))
        (ng (shows-p run "suggests a rule"))))
    (testing "the owner may"
      (with-console (run s)
        (ok (shows-p run "claude suggests a rule for clash-finder."))))))

;;; What happened ------------------------------------------------------------------------------

(deftest the-feed-says-who-did-what
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (ok (shows-p run "What happened"))
      (ok (shows-p run "claude concluded "))
      (ok (shows-p run " from slowest and report: The tests run one by one."))
      (ok (shows-p run "slowest-step worked out "))
      (ok (shows-p run "the rules of clash-finder gave "))
      (testing "all of it is under History"
        (person run '("main" "body" "tabs") :select "history")
        (ok (until run "owner wrote "))
        (ok (shows-p run ": The build takes two minutes.")))
      (testing "an item in it is an object"
        (press run "report")
        (ok (until run "heading \"report\"")))
      (testing "a correction"
        (home run)
        (reject run "cause" "They run in parallel.")
        (ok (until run " is wrong: They run in parallel."))
        (ok (shows-p run "owner said "))))))

(deftest the-feed-has-what-the-member-may-read
  (with-space (s)
    (space:space-write s "owner" :salaries '(("ada" 10)))
    (space:space-write s "owner" :report "Fine.")
    (with-console (run s :member "ada")
      (person run '("main" "body" "tabs") :select "history")
      (ok (until run ": Fine."))
      (ng (shows-p run "salaries")))))

;;; Forms --------------------------------------------------------------------------------------

(deftest a-form-from-the-fields
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (click-entry run "lanes")
      (until run "heading \"lanes\"")
      (press run "Change...")
      (ok (until run "item-form"))
      (testing "a field for each field of the section"
        (ok (shows-p run "[main item-form form version]"))
        (ok (shows-p run "[main item-form form lane]")))
      (testing "a row is added"
        (fill-form run '(:version "1.0" :lane "linux"))
        (ok (until run "1.0 linux"))
        (ok (equal '((:version "0.9" :lane "mac") (:version "0.9" :lane "win")
                     (:version "1.0" :lane "linux"))
                   (space:space-read s "owner" :lanes))))
      (testing "and one is taken out"
        (press run "Change...")
        (fill-form run '(:version "" :lane "" :remove-0 t))
        (ok (until run "\"0.9 win · 1.0 linux\""))))))

(deftest a-form-for-a-text
  (with-space (s)
    (with-console (run s)
      (click-entry run "report")
      (until run "heading \"report\"")
      (press run "Change...")
      (ok (until run "[main item-form form value]"))
      (fill-form run '(:value "It is slow."))
      (ok (until run "It is slow."))
      (ok (equal "It is slow." (space:space-read s "owner" :report)))
      (testing "the form goes away, and another view's person writes as herself"
        (ok (until run "item-form" :test #'not))
        (let ((ada (headless:make-headless-view run :principal "ada")))
          (click-entry run "cause")
          (until run "heading \"cause\"")
          (press run "Change...")
          (until run "item-form")
          (headless:headless-view-fire ada '("main" "item-form" "form") :submit
                                       '(:value "The linker."))
          (ok (until run "The linker."))
          (ok (equal "ada" (space:section-author s :cause))))))))

(deftest a-correction-without-lisp
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (click-entry run "clashes")
      (until run "heading \"clashes\"")
      (press run "This is wrong...")
      (ok (until run "item-form"))
      (testing "it asks in words, with the fields of the section"
        (ok (shows-p run "What is wrong with it"))
        (ok (shows-p run "combobox \"What should be there\""))
        (ok (shows-p run "[main item-form form version]"))
        (ng (shows-p run "(:has")))
      (fill-form run '(:reason "Two lanes may share it." :expect "lacks" :version "0.9"))
      (ok (until run " is wrong: Two lanes may share it."))
      (let ((case (first (space:space-read s "owner" :rejections))))
        (ok (equal "clashes" (getf case :entry)))
        (ok (equal '((:lacks (:version "0.9"))) (getf case :expect)))))))

(deftest a-correction-of-a-text
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (click-entry run "cause")
      (until run "heading \"cause\"")
      (press run "This is wrong...")
      (fill-form run '(:reason "No." :expect "is" :value "The cache is cold."))
      (ok (until run " is wrong: No."))
      (ok (equal '((:is "The cache is cold."))
                 (getf (first (space:space-read s "owner" :rejections)) :expect))))))

;;; Actions where they apply -------------------------------------------------------------------

(deftest actions-are-on-the-item
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (testing "no command waits at the top for an item"
        (ng (shows-p run "button \"How do we know?\"")))
      (testing "what a helper keeps is not changed by hand"
        (click-entry run "slowest")
        (ok (until run "button \"How do we know?\""))
        (ok (shows-p run "button \"This is wrong...\""))
        (ng (shows-p run "button \"Change...\"")))
      (testing "what somebody wrote is"
        (click-entry run "report")
        (ok (until run "button \"Change...\""))))
    (testing "and only what the gate would allow"
      (with-console (run s :member "ada")
        (click-entry run "report")
        (until run "heading \"report\"")
        (ok (until run "button \"How do we know?\""))
        (ng (shows-p run "button \"Change...\""))
        (click-entry run "cause")
        (ok (until run "button \"Change...\""))))))

(deftest a-refusal-says-who-may
  (with-space (s)
    (with-console (run s)
      (run-line run "claude" "write-entry \"report\" \"All is well.\"")
      (ok (until run "claude may not change report. owner and user may."))
      (ng (shows-p run "Deciding layer"))
      (testing "the decision of the policy is there on demand"
        (press run "Exact terms")
        (ok (until run "Deciding layer"))))))

;;; Empty and first run ------------------------------------------------------------------------

(deftest a-first-run-says-what-to-do
  (with-space (s)
    (with-console (run s)
      (ok (shows-p run "Nothing is written yet."))
      (ok (shows-p run "Nothing needs you."))
      (ok (shows-p run "Pick an item to read it"))
      (space:space-write s "owner" :report "x")
      (ok (until run "Nothing is written yet." :test #'not)))))

;;; The rules ----------------------------------------------------------------------------------

(deftest what-is-offered-has-a-proof
  (with-space (s)
    (fill-board s)
    (with-console (run s)
      (press run "Exact terms")
      (click-entry run "report")
      (ok (until run "Change... is offered by the rule change"))
      (click-entry run "slowest")
      (ok (until run "Change... is not offered"))
      (ok (until run "This is wrong... is offered by the rule wrong-kept")))))
