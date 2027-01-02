(in-package #:demiurge/console/tests)

;;; A person opens a draft, works in it, says that it is ready and throws one away
;;; (docs/DRAFTS.md, section 21; #208). What is refused comes first, then what must never reach
;;; the space.

(defparameter *guest*
  "
[[member]]
name = \"guest\"
kind = \"person\"
roles = [\"guest\"]
")

(defun call-with-guest (function &optional (more ""))
  (let ((*drafts-manifest* (format nil "~a~a~a" *drafts-manifest* *guest* more))
        (*drafts-policy* (format nil "~a~%  (permit :id guests-read :action read :when (role guest))"
                                 *drafts-policy*)))
    (call-with-drafts function)))

(defun drafts-tab (run)
  (person run '("main" "body" "tabs") :select "drafts")
  (until run "A draft is a copy of this space"))

(defun open-page (run id)
  "The page of the draft ID is on the screen."
  (run-line run "claude" (format nil "show-draft ~d" id))
  (ok (until run (format nil "heading \"Draft ~d\"" id)))
  (ok (until run "has not said that it is ready")))

(defun submit-command (run &rest fields)
  (until run "command-form")
  (person run '("main" "command-form" "form") :submit fields))

(defun new-draft (run title)
  "The person opens a draft in the tab Drafts."
  (drafts-tab run)
  (press run "Open a draft...")
  (submit-command run :title title))

(defun item-in-draft (run id name)
  "The person goes from the page of the draft ID to the item NAME in it."
  (until run "What you can change in it")
  (person run (find-if (lambda (path)
                         (and (member "detail" path :test #'equal)
                              (member "items" path :test #'equal)))
                       (ui:ui-find :run run :role :button :name name))
          :click)
  (ok (until run (format nil "This is draft ~d, not the space." id))))

(defun draft-form (run id)
  "The path of the form of an item in the draft ID, once it is there."
  (until run (format nil "item-form-~d" id))
  (list "main" (format nil "item-form-~d" id) "form"))

(defun report (space)
  (space:space-read space "owner" :report))

;;; Who may not

(deftest who-may-not-open-a-draft-sees-why
  (call-with-guest
   (lambda (s)
     (with-console (run s :member "guest")
       (drafts-tab run)
       (ok (until run "You may not open a draft here."))
       (ok (until run "owner"))
       (ok (no-button-p run "Open a draft..."))))))

(deftest who-has-enough-drafts-sees-why
  (call-with-guest
   (lambda (s)
     (with-console (run s)
       (drafts-tab run)
       (ok (until run "button \"Open a draft...\""))
       (let ((id (space:open-draft s "owner" :title "One")))
         (ok (until run "You have 1 draft open, and nobody may have more here."))
         (ok (no-button-p run "Open a draft..."))
         (run-line run "claude" "open-draft Mine")
         (ok (until run "claude opened draft 2.") "the limit is for each member")
         (run-line run "claude" "open-draft More")
         (ok (until run "claude may not open a draft. They have as many open as one may have."))
         (space:close-draft s "owner" id)
         (ok (until run "button \"Open a draft...\"")))))
   "
[drafts]
open = 1
"))

(deftest an-expired-draft-is-none-too-many
  (call-with-guest
   (lambda (s)
     (let ((id (space:open-draft s "owner" :title "One")))
       (ok (loop repeat 2000
                 thereis (eq :expired (draft-state s id))
                 do (sleep 0.01)))
       (with-console (run s)
         (new-draft run "Another")
         (ok (until run (format nil "owner opened draft ~d." (1+ id)))))))
   "
[drafts]
open = 1
days = 0.00001
"))

(deftest who-may-not-work-in-a-draft-sees-why
  (call-with-guest
   (lambda (s)
     (let ((id (space:open-draft s "claude" :title "One more")))
       (with-console (run s :member "guest")
         (open-page run id)
         (ok (until run "You may not work in it, so you do not say that it is ready and do not throw it away."))
         (ok (no-button-p run "Say it is ready..."))
         (ok (no-button-p run "Throw away..."))
         (ok (not (shows-p run "What you can change in it"))))
       (with-console (run s)
         (testing "and a command is refused in words"
           (run-line run "codex" (format nil "close-draft ~d ~a" id (state-text s id)))
           (ok (until run (format nil "codex may not work in draft ~d." id)))
           (ok (eq :open (draft-state s id)))
           (run-line run "claude" (format nil "ready-draft ~d Done" id))
           (ok (until run "Nothing is said yet.") "something else is said meanwhile")
           (run-line run "codex" (format nil "ready-draft ~d Done ~a" id (state-text s id)))
           (ok (until run (format nil "codex may not work in draft ~d." id)))
           (ok (eq :open (draft-state s id)))))))))

(deftest an-empty-draft-is-not-said-to-be-ready
  (with-drafts (s)
    (let ((id (space:open-draft s "owner" :title "One more")))
      (with-console (run s)
        (open-page run id)
        (ok (until run "When you have changed something in it, you can say that it is ready."))
        (ok (no-button-p run "Say it is ready..."))
        (space:space-write (space:draft-space s id) "owner" :plan '("build 2"))
        (ok (until run "button \"Say it is ready...\""))))))

;;; Ready is for what was on the screen

(deftest a-draft-that-changed-is-not-said-to-be-ready
  (with-drafts (s)
    (let* ((id (space:open-draft s "owner" :title "One more"))
           (draft (space:draft-space s id)))
      (space:space-write draft "owner" :plan '("build 2"))
      (with-console (run s)
        (open-page run id)
        (press run "Say it is ready...")
        (until run "command-form")
        ;; while the person writes the sentence
        (space:space-write draft "owner" :plan '("build 9"))
        (submit-command run :note "It fits.")
        (ok (until run (format nil "Draft ~d changed since you looked at it, so it is not said to be ready. You wrote: It fits." id)))
        (ok (until run "build 9") "what it is now is on the screen")
        (ok (eq :open (draft-state s id)))
        (testing "without the state it is shown"
          (run-line run "claude" (format nil "ready-draft ~d Fits" id))
          (ok (until run "Nothing is said yet."))
          (ok (eq :open (draft-state s id))))
        (press run "Say it is ready...")
        (submit-command run :note "It fits now.")
        (ok (until run (format nil "owner says that draft ~d is ready." id)))
        (ok (until run "owner says it is ready: It fits now."))
        (ok (eq :ready (draft-state s id)))
        (ok (no-button-p run "Say it is ready..."))))))

;;; Thrown away

(deftest throwing-away-asks-once-and-says-what-is-lost
  (with-drafts (s)
    (let* ((id (space:open-draft s "owner" :title "One more"))
           (draft (space:draft-space s id)))
      (space:space-write draft "owner" :plan '("build 2"))
      (with-console (run s)
        (open-page run id)
        (press run "Throw away...")
        (ok (until run (format nil "Throw draft ~d away?" id)))
        (ok (until run "Lost with it: what it would change, plan."))
        (ok (until run "Nobody can bring it back. The space stays as it is."))
        (ok (eq :open (draft-state s id)) "a question is no answer")
        (ok (no-button-p run "Throw away..."))
        (press run "Keep it")
        (ok (until run "button \"Throw away...\""))
        (ok (eq :open (draft-state s id)))
        (testing "more is lost than was said"
          (press run "Throw away...")
          (until run "button \"Throw it away\"")
          (let ((old (path-of run :button "Throw it away")))
            (space:space-write draft "owner" :tasks '("a" "b" "c"))
            (person run old :click)
            (ok (until run (format nil "Draft ~d changed since you looked at it, so it is not thrown away." id)))
            (ok (eq :open (draft-state s id)))
            (ok (until run "Lost with it: what it would change, plan and tasks."))
            (ok (not (equal old (path-of run :button "Throw it away"))))))
        (press run "Throw it away")
        (ok (until run (format nil "owner threw draft ~d away. The space is as it was." id)))
        (ok (null (space:space-drafts s)))
        (ok (until run "Pick an item to read it") "nothing is left on the right")
        (ok (equal '("build 1") (plan s)))))))

(deftest the-command-alone-throws-nothing-away
  (with-drafts (s)
    (let ((id (draft-of s "claude" "One more" :plan '("build 2"))))
      (with-console (run s)
        (run-line run "claude" (format nil "close-draft ~d" id))
        (ok (until run (format nil "Throw draft ~d away?" id)))
        (ok (eq :ready (draft-state s id)))
        (testing "another page, and the question is gone"
          (person run '("main" "body" "detail" "close") :click)
          (look-at run id)
          (ok (not (shows-p run "away?"))))))))

;;; A change meant for a draft never lands in the space

(deftest a-form-of-a-draft-that-is-gone-writes-nothing
  (with-drafts (s)
    (let ((id (space:open-draft s "owner" :title "One more"))
          (before (report s)))
      (with-console (run s)
        (open-page run id)
        (item-in-draft run id "report")
        (press run "Change it in the draft...")
        (ok (until run (format nil "Change report in draft ~d" id)))
        (let ((form (draft-form run id)))
          ;; the click arrives before the run hears of it
          (space:close-draft s "owner" id)
          (person run form :submit '(:value "For the draft.")))
        (ok (until run (format nil "Draft ~d is not open any more" id)))
        (ok (not (shows-p run "item-form")))
        (ok (equal before (report s)))))))

(deftest a-form-of-a-draft-closes-with-the-draft
  (with-drafts (s)
    (let ((id (space:open-draft s "owner" :title "One more")))
      (with-console (run s)
        (open-page run id)
        (item-in-draft run id "report")
        (press run "Change it in the draft...")
        (draft-form run id)
        (space:close-draft s "owner" id)
        (ok (until run (format nil "report in draft ~d is not there for you any more, so nothing was saved. The space is as it was." id)))
        (ok (until run (format nil "Draft ~d is not open any more, or this is not for you to read." id)))
        (ok (not (shows-p run "item-form")))))))

(deftest a-form-of-the-space-is-another-one
  (with-drafts (s)
    (let ((id (space:open-draft s "owner" :title "One more"))
          (before (report s)))
      (with-console (run s)
        (open-page run id)
        (item-in-draft run id "report")
        (press run "Change it in the draft...")
        (let ((form (draft-form run id)))
          ;; the form of the space opens in its place before the person's click arrives
          (run-line run "claude" "write-entry report")
          (ok (until run "Change report in the space"))
          (ignore-errors (person run form :submit '(:value "For the draft."))))
        (run-line run "claude" "show-entry plan")
        (ok (until run "heading \"plan\""))
        (ok (equal before (report s)))))))

(defun notice-line (run)
  "What the console said last."
  (find-if (lambda (line) (search "[main notice]" line))
           (uiop:split-string (outline run) :separator '(#\Newline))))

(defun call-at-question (number function)
  "Call FUNCTION when a thread other than this one asks a gate for the NUMBERth time. Returns a
function that stops this and returns how often it was asked."
  (let ((here (bt2:current-thread)) (asked 0))
    ;; set and not bound: a console asks on another thread
    (setf *on-request* (lambda (request)
                         (declare (ignore request))
                         (when (and (not (eq here (bt2:current-thread)))
                                    (eql number (incf asked)))
                           (funcall function))))
    (lambda ()
      (setf *on-request* nil)
      asked)))

(deftest-parametrize a-draft-that-ends-while-it-is-read
    ((page end stride) ("show-draft ~d" :close 1) ("show-draft ~d" :reject 6)
     ("show-drafted ~d plan" :close 1))
  ;; the console reads the draft on another thread, in many steps. Here it ends at one question to
  ;; the gate, then at a later one, and so on, until a reading has no more of them. The first
  ;; ones are about the space: as many as a reading has with no draft on the screen
  (with-drafts (s)
    (with-console (run s)
      (let ((rounds 0) (ended 0) (wrong '()))
        (labels ((reading (number function)
                   ;; one reading, and how many questions it had
                   (let ((stop (call-at-question number function))
                         (text (format nil "Round ~d." (incf rounds))))
                     (unwind-protect
                          (progn (space:space-write s "owner" :report text)
                            (unless (until run text) (push text wrong)))
                       (funcall stop))
                     (funcall stop)))
                 (end-draft (id)
                   (incf ended)
                   (if (eq end :close)
                       (space:close-draft s "owner" id)
                       (space:reject-draft s "owner" id "No."))))
          (loop for step from (loop repeat 3 minimize (reading 0 #'identity)) by stride
                for id = (draft-of s "owner" "One more" :plan '("build 2"))
                for before = ended
                do (run-line run "claude" (format nil page id))
                   (until run (format nil "raft ~d\" [main body detail title]" id))
                   (until run "One moment" :test #'not)
                   (let ((said (notice-line run)))
                     (reading step (lambda () (end-draft id)))
                     (unless (equal said (notice-line run))
                       (push (notice-line run) wrong)))
                while (< before ended)))
        (ok (< 2 ended) "it ended in the middle of a reading")
        (ok (null wrong) (format nil "and nobody was told of an error: ~{~a~^, ~}" wrong))))))

(deftest an-item-of-the-space-leads-to-the-draft
  (with-drafts (s)
    (let ((id (space:open-draft s "owner" :title "One more")))
      (draft-of s "claude" "Another" :plan '("build 2"))
      (with-console (run s)
        (run-line run "claude" "show-entry report")
        (ok (until run "This is the space: a change here is there for everybody at once."))
        (ok (no-button-p run "In draft 2") "only one's own")
        (press run (format nil "In draft ~d" id))
        (ok (until run (format nil "This is draft ~d, not the space." id)))))))

(deftest the-helpers-of-the-space-are-not-those-of-the-draft
  (with-drafts (s)
    (let ((id (space:open-draft s "owner" :title "One more")))
      (with-console (run s)
        (open-page run id)
        (press run "Let the helpers work")
        (ok (until run (format nil "The helpers worked, in the space and not in draft ~d." id)))
        (person run '("main" "body" "detail" "close") :click)
        (press run "Let the helpers work")
        (ok (until run "The helpers worked."))))))

;;; All of it

(deftest a-person-works-in-a-draft
  (with-drafts (s)
    (let ((timings (space:space-read s "owner" :timings)))
      (with-console (run s)
        (new-draft run "Faster tests")
        (ok (until run "owner opened draft 1."))
        (ok (until run "owner has not said that it is ready."))
        (ok (until run "What you change here changes the draft, and not the space"))
        (item-in-draft run 1 "report")
        (press run "Change it in the draft...")
        (person run (draft-form run 1) :submit '(:value "The tests are slow."))
        (ok (until run "owner changed report in draft 1. The space is as it was."))
        (ok (not (equal "The tests are slow." (report s))))
        (press run "Back to draft 1")
        (item-in-draft run 1 "timings")
        (press run "Change it in the draft...")
        (person run (draft-form run 1) :submit '(:value "((\"lint\" 900))"))
        (ok (until run "owner changed timings in draft 1."))
        (ok (equal timings (space:space-read s "owner" :timings)))
        (press run "Back to draft 1")
        (ok (until run "What would follow from it") "the helpers of the draft have worked")
        (ok (until run "slowest would say lint"))
        (press run "Say it is ready...")
        (submit-command run :note "Lint is the slow one.")
        (ok (until run "owner says it is ready: Lint is the slow one."))
        (press run "Accept")
        (ok (until run "owner accepted draft 1"))
        (ok (equal "The tests are slow." (report s)))))))

(deftest at-the-terminal
  (with-drafts (s)
    (with-console (run s :backend (terminal-backend))
      (flet ((type-line (text)
               (loop for char across text
                     do (uit:ui-tui-input run (tui:make-key-message :key (tui:char-key char)
                                                                    :text (string char)))
                        (ui:ui-run-step run))
               (uit:ui-tui-input run (tui:make-key-message :key :enter))))
        (until-screen run "Drafts")
        (click-text run "Drafts")
        (ok (until-screen run "[ Open a draft... ]"))
        (click-text run "[ Open a draft... ]")
        (ok (until-screen run "What it is for"))
        (type-line "faster")
        (ok (until-screen run "owner opened draft 1."))
        (ok (until-screen run "[ Throw away... ]"))
        (click-text run "[ Throw away... ]")
        (ok (until-screen run "Throw draft 1 away?"))
        (ok (until-screen run "Nothing was changed in it"))
        (ok (until-screen run "[ Throw it away ]"))
        (click-text run "[ Throw it away ]")
        (ok (until-screen run "owner threw draft 1 away."))
        (ok (null (space:space-drafts s)))))))

;;; The assistant works in one of its own

(deftest the-assistant-has-a-draft-of-its-own
  (call-with-drafting-assistant
   (lambda (s)
     (with-console (run s)
       (answers "> open-draft \"Two builds\"")
       (ask run "Work it out in a draft.")
       (ok (until run "It would open a draft of its own: Two builds."))
       (ok (null (space:space-drafts s)) "not before the yes")
       (press run "Do it")
       (ok (until run "assistant for owner opened draft 1."))
       (answers "> write-drafted 1 plan \"(\\\"build 1\\\" \\\"build 2\\\")\"")
       (ask run "Add build 2.")
       (press run "Do it")
       (ok (until run "assistant for owner changed plan in draft 1."))
       (ok (equal '("build 1") (plan s)))
       (testing "it says that it is ready, as it read it"
         (answers "> ready-draft 1 \"Two builds fit.\"")
         (ask run "Say so.")
         (ok (until run "did not say all of it"))
         (ok (search (format nil "its state is ~a" (state-text s 1)) *shown*))
         (answers (format nil "> ready-draft 1 \"Two builds fit.\" ~a" (state-text s 1)))
         (ask run "Say so.")
         (press run "Do it")
         (ok (until run "assistant for owner says that draft 1 is ready.")))
       (testing "it does not accept it, and does not throw it away"
         (answers (format nil "> accept-draft 1 ~a" (state-text s 1)))
         (ask run "Accept it.")
         (ok (until run "assistant for owner may not accept draft 1."))
         (ng (offers-p run "Do it"))
         (answers (format nil "> close-draft 1 ~a" (state-text s 1)))
         (ask run "Throw it away.")
         (ok (until run "You throw a draft away yourself"))
         (ng (offers-p run "Do it"))
         (ok (eq :ready (draft-state s 1))))
       (look-at run 1)
       (press run "Accept")
       (ok (until run "owner accepted draft 1: plan changed."))
       (ok (equal '("build 1" "build 2") (plan s)))))))

(deftest the-assistant-opens-none-without-a-rule
  (let ((*drafting-assistant* "(permit :id assistant-reads :action read :when (role assistant))"))
    (call-with-drafting-assistant
     (lambda (s)
       (with-console (run s)
         (answers "> open-draft \"Two builds\"")
         (ask run "Work it out in a draft.")
         (ok (until run "assistant for owner may not open a draft."))
         (ng (offers-p run "Do it"))
         (ok (not (search "open-draft" *shown*)) "it is not told of it either")
         (ok (null (space:space-drafts s))))))))

;;; Over the wire

(deftest a-draft-from-begin-to-end-over-the-wire
  (with-drafts (s)
    (with-served-apps (wire s :agent-access :act)
      (let ((owner (dial (app-wire:app-url wire s "owner") :token "owner-token"))
            (claude (dial (app-wire:app-url wire s "claude") :token "claude-token")))
        (ok (and (sees claude "You are claude.") (sees owner "You are owner.")))
        (testing "claude opens one"
          (command-line claude "open-draft Later")
          (ok (sees claude "claude opened draft 1."))
          (ok (sees claude "What you can change in it")))
        (fire owner '("main" "body" "tabs") :select "drafts")
        (ok (sees owner "Open a draft..."))
        (fire owner (labelled owner "Open a draft...") :click)
        (ok (sees owner "command-form"))
        (fire owner '("main" "command-form" "form") :submit '(:title "Say more"))
        (ok (sees owner "owner opened draft 2."))
        (ok (sees owner "What you can change in it"))
        (fire owner (labelled owner "report") :click)
        (ok (sees owner "This is draft 2, not the space."))
        (ok (sees owner "Change it in the draft..."))
        (fire owner (labelled owner "Change it in the draft...") :click)
        (ok (sees owner "item-form-2"))
        (fire owner '("main" "item-form-2" "form") :submit '(:value "Much more."))
        (ok (sees owner "owner changed report in draft 2. The space is as it was."))
        (ok (not (equal "Much more." (report s))))
        (fire owner (labelled owner "Back to draft 2") :click)
        (ok (sees owner "Throw away..."))
        (fire owner (labelled owner "Throw away...") :click)
        (ok (sees owner "Lost with it: what it would change, report."))
        (testing "a click on a page that is old throws nothing away"
          (let ((old (labelled owner "Throw it away")))
            (ok old)
            (space:space-write (space:draft-space s 2) "owner" :plan '("build 9"))
            (fire owner old :click)
            (ok (sees owner "what it would change, plan and report."))
            (ok (eq :open (draft-state s 2)))))
        (fire owner (labelled owner "Throw it away") :click)
        (ok (sees owner "owner threw draft 2 away. The space is as it was."))
        (ok (equal '(1) (mapcar (lambda (draft) (getf draft :id)) (space:space-drafts s))))
        (ok (equal '("build 1") (plan s)))))))
