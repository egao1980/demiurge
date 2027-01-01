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
  (click-row run '("main" "body" "tabs" "lessons") id)
  (until run (format nil "heading \"Lesson ~d" id)))

(defun submit-form (run &rest arguments)
  (until run "command-form")
  (person run '("main" "command-form" "form") :submit arguments))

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
      (testing "what does not read is refused"
        (click-entry run "clashes")
        (until run "heading \"clashes\"")
        (press run "Reject...")
        (submit-form run :reason "Nobody has it." :expect "(:has")
        (ok (until run "refused."))
        (ok (null (space:learning-cases s))))
      (testing "without it there is nothing to reject"
        (press run "Reject...")
        (submit-form run :reason "Nobody has it.")
        (ok (until run "clashes cannot be rejected")))
      (press run "Reject...")
      (submit-form run :reason "Nobody has it." :expect "(:has (:version \"2.0\"))")
      (ok (until run "rejected clashes (clash-finder keeps it"))
      (let ((case (first (space:learning-cases s :expert "clash-finder"))))
        (ok (equal '((:has (:version "2.0"))) (getf case :expect)))
        (ok (equal "owner" (getf case :by))))
      (testing "more than one expectation is a list"
        (press run "Reject...")
        (submit-form run :reason "Both."
                         :expect "((:has (:version \"2.0\")) (:lacks (:version \"1.0\")))")
        (ok (until run "the case is in rejections"))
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
        (ok (shows-p run "A rule for clash-finder, proposed by claude"))
        (ok (shows-p run "nobody-s-lane"))
        (ok (shows-p run "A lane without an agent."))
        (ok (shows-p run "correction/1"))
        (ok (shows-p run "Not tried yet."))
        (ng (shows-p run "button \"Accept\"")))
      (press run "Try")
      (ok (until run "lesson 1 passed its trial"))
      (ok (until run "button \"Accept\""))
      (testing "a trial changes nothing"
        (ok (null (space:space-read s "owner" :clashes))))
      (press run "Accept")
      (ok (until run "accepted by owner"))
      (ok (eq :accepted (lesson-state s 1)))
      (press run "Run experts")
      (until run "the experts ran")
      (ok (equal '((:version "2.0")) (space:space-read s "owner" :clashes)))
      (press run "Retire...")
      (submit-form run :reason "Lanes are gone.")
      (ok (until run "retired by owner: Lanes are gone."))
      (ng (shows-p run "button \"Retire...\"")))))

(deftest a-person-clicks-through-a-lesson
  (with-space (s :lessons t)
    (teach s)
    (with-console (run s :backend (terminal-backend))
      (ok (click-text run "Lessons (1)") "the tab says how many wait")
      (ok (until-screen run "claude"))
      (ok (click-text run "proposed"))
      (ok (until-screen run "Lesson 1"))
      (ok (click-text run "[ Try ]"))
      (ok (until-screen run "lesson 1 passed its trial"))
      (ok (until-screen run "[ Accept ]"))
      (ok (click-text run "[ Accept ]"))
      (ok (until-screen run "accepted by owner"))
      (ng (search "Lessons (" (screen run)) "none waits"))))

(deftest a-failed-trial-shows-its-cases
  (with-space (s :lessons t)
    (teach s "(rule no-help (:clash \"1.0\") :- (:lane ?version \"nobody\"))")
    (with-console (run s)
      (open-lesson run 1)
      (press run "Try")
      (ok (until run "lesson 1 failed its trial at correction/1"))
      (ok (until run "correction/1: refuted"))
      (ok (shows-p run "(:has (:version \\\"2.0\\\"))"))
      (ok (shows-p run "((:version \\\"1.0\\\"))"))
      (ng (shows-p run "button \"Accept\""))
      (press run "Reject lesson...")
      (submit-form run :reason "It says 1.0.")
      (ok (until run "rejected by owner: It says 1.0."))
      (ng (shows-p run "button \"Try\"")))))

(deftest an-agent-works-a-lesson-as-its-member
  (with-space (s :lessons t)
    (teach s)
    (with-console (run s)
      (ok (eq :ran (run-line run "claude" "try-lesson 1")))
      (ok (until run "lesson 1 passed its trial"))
      (testing "its own it may not accept: the space says so"
        (run-line run "claude" "accept-lesson 1")
        (ok (until run "claude accepts lesson 1: refused."))
        (ok (shows-p run "may not accept"))
        (ok (eq :passed (lesson-state s 1))))
      (testing "a lesson that is not there"
        (run-line run "claude" "try-lesson 7")
        (ok (until run "claude tries lesson 7: refused."))))))

(deftest lessons-a-member-may-not-read-do-not-show
  (with-space (s :lessons t)
    (teach s)
    (with-console (run s :member "ada" :backend (terminal-backend))
      (ok (click-text run "Lessons"))
      (ok (until-screen run "No lessons for you to read."))
      (ng (search "Lessons (1)" (screen run)))
      (run-line run "claude" "show-lesson 1")
      (ok (until run "There is no such lesson for you to read."))
      (ng (shows-p run "nobody-s-lane")))))

(deftest a-space-without-lessons-has-no-tab-for-them
  (with-space (s)
    (with-console (run s :backend (terminal-backend))
      (ok (search "Requests" (screen run)))
      (ng (search "Lessons" (screen run))))))
