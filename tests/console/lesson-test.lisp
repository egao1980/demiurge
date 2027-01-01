(in-package #:demiurge/console/tests)

;;; Lessons in the console (docs/SPACE-S6.md, Lessons): the expert clash-finder misses a
;;; lane, the owner says so, and claude proposes a rule.

(defparameter *lane-rule*
  "(rule nobody-s-lane (:clash ?version) :- (:lane ?version \"nobody\"))")

(defun miss-a-lane (space)
  "Nobody has the lane of 2.0, and clash-finder does not see it."
  (space:space-write space "owner" :lanes '((:version "2.0" :lane "nobody")))
  (space:run-space space))

(defun teach (space &optional (rule *lane-rule*))
  (miss-a-lane space)
  (space:correct-entry space "owner" :clashes "Nobody has it."
                       :expect '((:has (:version "2.0"))))
  (space:propose-rule space "claude" "clash-finder" rule :cases '("correction/1")
                                                         :reason "A lane without an agent."))

(defun lesson-state (space id)
  (getf (find id (space:space-lessons space) :key (lambda (lesson) (getf lesson :id))) :state))

(defun open-lesson (run id)
  (person run '("main" "body" "tabs") :select "lessons")
  (until run (format nil " key ~s" id))
  (click-row run '("main" "body" "tabs" "lessons-tab" "lessons") id)
  (until run (format nil "heading \"Suggestion ~d" id)))

(defun submit-form (run &rest arguments)
  (until run "command-form")
  (person run '("main" "command-form" "form") :submit arguments))

(defun say-wrong (run &rest fields &key expect &allow-other-keys)
  "Fill in the form of `This is wrong...`: choose what should be there, then the rest."
  (press run "This is wrong...")
  (until run "item-form")
  (person run '("main" "item-form" "form" "expect") :change expect)
  (until run (format nil "[main item-form form expect] = ~s" expect))
  (person run '("main" "item-form" "form") :submit fields))

(defun terminal-backend ()
  (uit:make-ui-tui-backend :cols 150 :rows 36 :clock :virtual))

(defun until-screen (run text)
  "Step RUN until the terminal shows TEXT: the labels of tabs are not in an outline."
  (loop with end = (+ (get-internal-real-time) (* *patience* internal-time-units-per-second))
        do (ui:ui-run-step run)
        when (search text (screen run)) return t
        when (> (get-internal-real-time) end)
          do (format t "~&not on the screen: ~a~%~a~%" text (screen run))
             (return nil)
        do (sleep 0.01)))

(deftest a-correction-says-what-should-be-there
  (with-space (s :lessons t)
    (miss-a-lane s)
    (with-console (run s)
      (testing "Lisp data that does not read is refused"
        (click-entry run "clashes")
        (until run "heading \"clashes\"")
        (say-wrong run :reason "Nobody has it." :expect "lisp" :value "(:has")
        (ok (until run "owner could not correct clashes"))
        (ok (null (space:learning-cases s))))
      (testing "of what is missing, what should be there has to be said"
        (say-wrong run :reason "Nobody has it." :expect "not")
        (ok (until run "clashes cannot be corrected")))
      (say-wrong run :reason "Nobody has it." :expect "has" :version "2.0")
      (ok (until run "owner said clashes is wrong. clash-finder keeps working it out"))
      (let ((case (first (space:learning-cases s :expert "clash-finder"))))
        (ok (equal '((:has (:version "2.0"))) (getf case :expect)))
        (ok (equal "owner" (getf case :by))))
      (testing "more than one thing is a list, as Lisp data"
        (say-wrong run :reason "Both." :expect "lisp"
                       :value "((:has (:version \"2.0\")) (:lacks (:version \"1.0\")))")
        (ok (loop repeat 200
                  thereis (= 2 (length (space:learning-cases s)))
                  do (sleep 0.01)))
        (ok (equal '(:has :lacks)
                   (mapcar #'first (getf (second (space:learning-cases s)) :expect))))))))

(deftest a-person-works-a-lesson
  (with-space (s :lessons t)
    (teach s)
    (with-console (run s)
      (open-lesson run 1)
      (testing "it says what it is, and that it was not tried"
        (ok (shows-p run "claude suggests this rule for clash-finder:"))
        (ok (shows-p run "nobody-s-lane"))
        (ok (shows-p run "A lane without an agent."))
        (ok (shows-p run "correction/1"))
        (ok (shows-p run "Nobody tried it yet."))
        (ng (shows-p run "button \"Put in force\"")))
      (press run "Try it")
      (ok (until run "Suggestion 1 passed its trial."))
      (ok (until run "button \"Put in force\""))
      (testing "a trial changes nothing"
        (ok (null (space:space-read s "owner" :clashes))))
      (press run "Put in force")
      (ok (until run "in force by owner"))
      (ok (eq :accepted (lesson-state s 1)))
      (press run "Let the helpers work")
      (until run "The helpers worked.")
      (testing "the rule works, once the helpers had their turn on their own threads"
        (ok (loop repeat 1000
                  thereis (equal '((:version "2.0")) (space:space-read s "owner" :clashes))
                  do (sleep 0.01))))
      (press run "Withdraw...")
      (submit-form run :reason "Lanes are gone.")
      (ok (until run "withdrawn by owner: Lanes are gone."))
      (ng (shows-p run "button \"Withdraw...\"")))))

(deftest a-person-clicks-through-a-lesson
  (with-space (s :lessons t)
    (teach s)
    (with-console (run s :backend (terminal-backend))
      (ok (until-screen run "Nobody tried it yet.") "Home says that it waits")
      (ok (click-text run "Suggestions (1)") "the tab says how many wait")
      (ok (until-screen run "not tried yet"))
      (ok (click-text run "not tried yet"))
      (ok (until-screen run "Suggestion 1"))
      (ok (click-text run "[ Try it ]"))
      (ok (until-screen run "Suggestion 1 passed its trial."))
      (ok (until-screen run "[ Put in force ]"))
      (ok (click-text run "[ Put in force ]"))
      (ok (until-screen run "in force by owner"))
      (ng (search "Suggestions (" (screen run)) "none waits"))))

(deftest a-failed-trial-shows-its-cases
  (with-space (s :lessons t)
    (teach s "(rule no-help (:clash \"1.0\") :- (:lane ?version \"nobody\"))")
    (with-console (run s)
      (open-lesson run 1)
      (press run "Try it")
      (ok (until run "Suggestion 1 failed its trial at correction/1."))
      (ok (until run "correction/1: refuted"))
      (ok (shows-p run "It should "))
      (ok (shows-p run "2.0"))
      (ok (shows-p run "It was: 1.0"))
      (ng (shows-p run "button \"Put in force\""))
      (press run "Turn down...")
      (submit-form run :reason "It says 1.0.")
      (ok (until run "turned down by owner: It says 1.0."))
      (ng (shows-p run "button \"Try it\"")))))

(deftest an-agent-works-a-lesson-as-its-member
  (with-space (s :lessons t)
    (teach s)
    (with-console (run s)
      (ok (eq :ran (run-line run "claude" "try-lesson 1")))
      (ok (until run "Suggestion 1 passed its trial."))
      (testing "its own it may not put in force: the space says so"
        (run-line run "claude" "accept-lesson 1")
        (ok (until run "claude may not decide about suggestions for clash-finder."))
        (ok (eq :passed (lesson-state s 1))))
      (testing "a suggestion that is not there"
        (run-line run "claude" "try-lesson 7")
        (ok (until run "That did not work for suggestion 7"))))))

(deftest lessons-a-member-may-not-read-do-not-show
  (with-space (s :lessons t)
    (teach s)
    (with-console (run s :member "ada" :backend (terminal-backend))
      (ok (click-text run "Suggestions"))
      (ok (until-screen run "Nobody suggested anything yet."))
      (ng (search "Suggestions (1)" (screen run)))
      (run-line run "claude" "show-lesson 1")
      (ok (until run "There is no such suggestion for you to read."))
      (ng (shows-p run "nobody-s-lane")))))

(deftest a-space-without-lessons-has-no-tab-for-them
  (with-space (s)
    (with-console (run s :backend (terminal-backend))
      (ok (search "Helpers" (screen run)))
      (ng (search "Suggestions" (screen run))))))
