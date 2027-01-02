(in-package #:demiurge/console/tests)

;;; Drafts in the console (docs/DRAFTS.md, sections 9 and 17). Refusals first.

(defparameter *drafts-manifest*
  "[[section]]
key = \"space/draft\"

[[section]]
key = \"tasks\"
merge = \"union\"

[[section]]
key = \"notes\"

[[tool]]
catalogue = \"github\"

[[member]]
name = \"codex\"
kind = \"agent\"
roles = [\"agent\"]
")

(defparameter *drafts-policy*
  "(permit :id agents-draft :action open :resource \"space/draft\" :when (role agent))
  (permit :id agents-decide :action accept :resource \"space/draft/*\" :when (role agent))
  (permit :id agents-call :action call :resource \"github/*\" :when (role agent))
  (permit :id agents-time :action write :resource \"timings\" :when (role agent))
  (permit :id agents-task :action write :resource \"tasks\" :when (role agent))
  (permit :id agents-pay :action write :resource \"salaries\" :when (role agent))")

(defun call-with-drafts (function)
  (let ((*policy* (let ((head (1+ (position #\Newline *policy*))))
                    (format nil "~a  ~a~%~a" (subseq *policy* 0 head) *drafts-policy*
                            (subseq *policy* head)))))
    (with-space (s :extra *drafts-manifest*)
      (fill-board s)
      (space:space-write s "owner" :plan '("build 1"))
      (space:space-write s "owner" :tasks '("a" "b"))
      (funcall function s))))

(defmacro with-drafts ((space) &body body)
  "SPACE is filled, has a plan and two tasks, and takes drafts. Agents open and accept them."
  `(call-with-drafts (lambda (,space) ,@body)))

(defun draft-of (space member title &rest writes)
  "The number of a new draft of MEMBER, ready, in which the sections WRITES were written."
  (let* ((id (space:open-draft space member :title title))
         (draft (space:draft-space space id)))
    (loop for (key value) on writes by #'cddr
          do (space:space-write draft member key value))
    (space:run-space draft)
    (space:ready-draft space member id "Fits the budget.")
    id))

(defun plan (space)
  (space:space-read space "owner" :plan))

(defun draft-state (space id)
  (getf (find id (space:space-drafts space) :key (lambda (draft) (getf draft :id))) :state))

(defun accept-path (run)
  "The path of the button that accepts the draft on the screen."
  (path-of run :button "Accept"))

(defun look-at (run id)
  (press run "Look at it")
  (ok (until run (format nil "heading \"Draft ~d\"" id)))
  (ok (until run "What it would change")))

(defun no-button-p (run name)
  (not (shows-p run (format nil "button ~s" name))))

;;; The click is for what was on the screen

(deftest a-draft-that-changed-before-the-click-is-shown-again
  (with-drafts (s)
    (let ((id (draft-of s "claude" "One more" :plan '("build 1" "build 2"))))
      (with-console (run s)
        (look-at run id)
        ;; the run has the click before it hears of the write
        (let ((path (accept-path run)))
          (space:space-write (space:draft-space s id) "claude" :plan '("build 1" "build 9"))
          (person run path :click))
        (ok (until run "changed since you looked at it. Nothing was accepted."))
        (ok (equal '("build 1") (plan s)))
        (ok (until run "build 9") "what it is now is on the screen")
        (ok (until run "claude has not said that it is ready."))
        (testing "and the next click is for that"
          (press run "Accept")
          (ok (until run (format nil "owner accepted draft ~d: plan changed." id)))
          (ok (equal '("build 1" "build 9") (plan s))))))))

(deftest a-space-that-changed-before-the-click-is-shown-again
  (with-drafts (s)
    (let ((id (draft-of s "claude" "A task" :tasks '("c"))))
      (with-console (run s)
        (look-at run id)
        (let ((path (accept-path run)))
          ;; the rule of the section would join them: it is not what was looked at
          (space:space-write s "owner" :tasks '("d"))
          (person run path :click))
        (ok (until run "changed since you looked at it. Nothing was accepted."))
        (ok (not (member "c" (space:space-read s "owner" :tasks) :test #'string=)))
        (ok (eq :ready (draft-state s id)))))))

(deftest a-button-of-an-old-page-is-gone
  (with-drafts (s)
    (let ((id (draft-of s "claude" "One more" :plan '("build 1" "build 2"))))
      (with-console (run s)
        (look-at run id)
        (let ((old (accept-path run)))
          (space:space-write (space:draft-space s id) "claude" :plan '("build 1" "build 9"))
          (ok (until run "build 9") "a write in the draft is heard of")
          (ok (not (equal old (accept-path run))))
          (ignore-errors (person run old :click))
          (ui:ui-run-step run)
          (ok (equal '("build 1") (plan s))))))))

(deftest without-the-state-nothing-is-accepted
  (with-drafts (s)
    (let ((id (draft-of s "claude" "One more" :plan '("build 1" "build 2"))))
      (with-console (run s)
        (dolist (line (list (format nil "accept-draft ~d" id) (format nil "accept-draft ~d now" id)
                            (format nil "accept-draft ~d 1-1" id)))
          (run-line run "codex" line)
          (ok (until run "Nothing "))
          (ok (until run "What it would change") "it is shown"))
        (ok (until run "One moment" :test #'not))
        (ok (equal '("build 1") (plan s)))))))

;;; Who may not accept sees why, and no button

(deftest who-may-not-read-all-of-it-learns-a-number
  (with-drafts (s)
    (let ((id (draft-of s "claude" "More pay" :plan '("build 1" "build 2")
                                             :salaries '(("ada" 4711)))))
      (with-console (run s :member "ada")
        (run-line run "codex" (format nil "show-draft ~d" id))
        (ok (until run "It also changes 1 item you may not read."))
        (ok (until run "You cannot accept it: it changes 1 item you may not read."))
        (ok (no-button-p run "Accept"))
        (ok (not (shows-p run "has draft")) "and it does not wait for them")
        (ok (not (shows-p run "4711")))
        (ok (not (shows-p run "salaries")))
        (testing "they may still send it back"
          (press run "Ask for changes...")
          (submit-form run :text "Without what I cannot see.")
          (ok (until run "ada asked for changes: Without what I cannot see."))
          (ok (eq :open (draft-state s id))))))))

(deftest who-opened-it-does-not-accept-it
  (with-drafts (s)
    (let ((id (draft-of s "claude" "One more" :plan '("build 1" "build 2"))))
      (with-console (run s :member "claude")
        (ok (until run "Drafts" :test (constantly t)))
        (ok (not (shows-p run "has draft")) "it does not wait for who opened it")
        (run-line run "claude" (format nil "show-draft ~d" id))
        (ok (until run "You opened it or wrote in it, so you do not accept it"))
        (dolist (name '("Accept" "Turn down..." "Ask for changes..."))
          (ok (no-button-p run name)))
        (testing "an agent that names the command gets no more than the gate gives it"
          (let ((shown (space:draft-changes s "claude" id)))
            (run-line run "claude" (format nil "accept-draft ~d ~d-~d" id (getf shown :seen)
                                           (getf shown :space-seen))))
          (ok (until run (format nil "claude may not accept draft ~d. They opened it or wrote in it." id)))
          (ok (equal '("build 1") (plan s))))))))

(deftest what-the-member-may-not-write-is-not-accepted
  (with-drafts (s)
    (let* ((id (space:open-draft s "claude" :title "A report"))
           (draft (space:draft-space s id)))
      (space:space-write draft "owner" :report "Three minutes.")
      (space:ready-draft s "claude" id "It is shorter.")
      (with-console (run s :member "ada")
        (run-line run "codex" (format nil "show-draft ~d" id))
        (ok (until run "You cannot accept it: it changes report, which you may not change."))
        (ok (no-button-p run "Accept"))))))

;;; What moved, what was lost, what a check says

(deftest a-draft-that-is-behind-is-brought-up-to-date
  (with-drafts (s)
    (let ((id (draft-of s "claude" "One more" :plan '("build 1" "build 2"))))
      (space:space-write s "owner" :plan '("build 7"))
      (with-console (run s)
        (look-at run id)
        (ok (until run "It cannot be accepted yet: plan changed in the space since it began."))
        (ok (no-button-p run "Accept"))
        (press run "Bring up to date")
        (testing "what both changed is asked about"
          (ok (until run "plan changed in the draft and in the space. Which one holds?"))
          (ok (until run "In the draft it says: build 1, build 2"))
          (ok (until run "In the space owner wrote: build 7"))
          (ok (equal '("build 7") (plan s))))
        (testing "an answer is for what was shown"
          (let ((path (path-of run :button "Keep the draft's")))
            (space:space-write s "owner" :plan '("build 8"))
            (person run path :click))
          (ok (until run "In the space owner wrote: build 8")))
        (press run "Keep the draft's")
        (ok (until run (format nil "owner brought draft ~d up to date. Nothing is accepted" id)))
        (ok (equal '("build 8") (plan s)))
        (press run "Accept")
        (ok (until run (format nil "owner accepted draft ~d" id)))
        (ok (equal '("build 1" "build 2") (plan s)))))))

(deftest a-lost-secret-is-said-in-words
  (with-drafts (s)
    (let* ((id (space:open-draft s "claude" :title "A password"))
           (draft (space:draft-space s id)))
      (space:space-write draft "owner" :notes '(:password "hunter3" :n 1))
      (space:ready-draft s "claude" id "It is needed.")
      (space:close-space s)
      (space:open-space s)
      (with-console (run s)
        (look-at run id)
        (ok (until run "A secret in notes was not kept when the draft was closed"))
        (ok (until run "Write notes in the draft again, with the secret, or turn the draft down."))
        (ok (no-button-p run "Accept"))
        (ok (not (shows-p run "secret-ref")))
        (testing "written again, it can be accepted"
          (run-line run "claude" (format nil "show-draft ~d" id))
          (space:space-write (space:draft-space s id) "owner" :notes '(:password "hunter4" :n 1))
          (ok (until run "button \"Accept\"")))))))

(deftest a-check-refuses-whoever-accepts
  (with-drafts (s)
    (let* ((id (space:open-draft s "claude" :title "Many"))
           (draft (space:draft-space s id)))
      ;; the check takes fewer than three
      (ignore-errors (space:space-write draft "claude" :plan '("1" "2" "3" "4")))
      (space:space-write draft "claude" :tasks '("c"))
      (space:run-space draft)
      (space:ready-draft s "claude" id "Four builds.")
      (with-console (run s)
        (look-at run id)
        (ok (until run "claude also wanted to change plan. The check short refused it, so it is not in the draft."))))))

;;; What would change, what would follow, what was only intended

(deftest what-a-check-read-is-told-to-who-may-read-it
  (space:register-section-checker "console-test-fair"
                                  (lambda (bonus salaries)
                                    (declare (ignore bonus))
                                    (values nil (format nil "more than ~a" salaries))))
  (let ((*drafts-manifest*
          (format nil "~a~%[[section]]~%key = \"bonus\"~%checkers = [\"fair\"]~%~%[[checker]]~%name = \"fair\"~%function = \"console-test-fair\"~%watch = [\"salaries\"]~%"
                  *drafts-manifest*))
        (*drafts-policy*
          (format nil "~a~%  (permit :id agents-bonus :action write :resource \"bonus\" :when (role agent))"
                  *drafts-policy*)))
    (with-drafts (s)
      (space:space-write s "owner" :salaries '(("ada" 4711)))
      (loop for (member told-p) in '(("owner" t) ("ada" nil))
                  do (with-console (run s :member member)
                       (press run "Exact terms")
                       (until run "button \"Plain words\"")
                       (run-line run "claude" "write-entry bonus \"(9)\"")
                       (ok (until run "One moment" :test #'not))
                       (ok (until run "The check fair refused it."))
                       (if told-p
                           (ok (until run "more than"))
                           (ok (not (shows-p run "more than")))))))))

(deftest three-things-are-told-apart
  (with-drafts (s)
    (let* ((id (space:open-draft s "claude" :title "Faster tests"))
           (draft (space:draft-space s id))
           (ran nil))
      (space:space-write draft "claude" :timings '(("compile" 90) ("tests" 20)))
      (space:run-space draft)
      (ignore-errors (space:space-call-tool draft "claude" "github/create-issue" '(:title "Faster")
                                            (lambda (&rest arguments)
                                              (declare (ignore arguments))
                                              (setf ran t))))
      (space:ready-draft s "claude" id "The tests run side by side.")
      (with-console (run s)
        (ok (until run (format nil "claude has draft ~d ready: Faster tests." id)))
        (look-at run id)
        (ok (until run "claude says it is ready: The tests run side by side."))
        (ok (until run "timings would change, by claude."))
        (ok (until run "It adds: compile 90 · tests 20"))
        (ok (until run "What would follow from it"))
        (ok (until run "slowest would say "))
        (ok (until run "slowest-step works it out."))
        (ok (until run "What was only intended"))
        (ok (until run "claude wanted to call github/create-issue, with title Faster. That has not happened."))
        (ok (until run "Accepting the draft runs none of these calls."))
        (ok (until run "Nothing else changed in the space meanwhile."))
        (ok (until run "No model was asked in it."))
        (press run "Accept")
        (ok (until run (format nil "owner accepted draft ~d: timings changed." id)))
        (ok (null ran))
        (ok (until run "owner accepted it. It is in the space now."))
        (testing "and it says who wrote it and who accepted it"
          (click-entry run "timings")
          (ok (until run "claude wrote it in a draft, and owner accepted it.")))))))

(deftest a-call-the-draft-did-not-cause-is-told-apart
  (let* ((space nil)
         (*drafts-manifest*
           (format nil "~a~%[[section]]~%key = \"told\"~%~%[[expert]]~%name = \"teller\"~%kind = \"function\"~%function = \"console-test-tell\"~%watch = [\"notes\"]~%section = \"told\"~%roles = [\"agent\", \"expert\"]~%"
                   *drafts-manifest*)))
    (space:register-expert-function
     "console-test-tell"
     (lambda (notes)
       (handler-case (space:space-call-tool space "teller" "github/create-issue" (list :title notes)
                                            (lambda (&rest arguments)
                                              (declare (ignore arguments))
                                              (error "the host is down")))
         (error () "not told"))))
    (with-drafts (s)
      (setf space s)
      (space:space-write s "owner" :notes "Slow")
      (space:run-space s)
      (let* ((id (space:open-draft s "claude" :title "Say it"))
             (draft (space:draft-space s id)))
        (space:run-space draft)
        (space:space-write draft "owner" :notes "Faster")
        (space:run-space draft)
        (space:ready-draft s "claude" id "It is faster.")
        (with-console (run s)
          (look-at run id)
          (ok (until run "teller wanted to call github/create-issue, with title Slow. That has not happened, and it is not because of this draft."))
          (ok (until run "teller wanted to call github/create-issue, with title Faster. That has not happened.")))))))

(deftest a-suggestion-in-force-in-a-draft-only
  (let ((*drafts-manifest* (format nil "~a~%[[section]]~%key = \"space/lesson\"~%" *drafts-manifest*)))
    (with-drafts (s)
      (let* ((lesson (teach s))
             (id (space:open-draft s "owner" :title "With the rule" :lessons (list lesson))))
        (space:run-space (space:draft-space s id))
        (with-console (run s)
          (run-line run "claude" (format nil "show-draft ~d" id))
          (ok (until run "in force in it and not in the space")))))))

(deftest what-a-draft-cost
  (let* ((name (format nil "draft-model-~36r" (random (expt 36 6) (make-random-state t))))
         (*drafts-manifest*
           (format nil "~a~%[[section]]~%key = \"answer\"~%schema = \"string\"~%~%[[expert]]~%name = \"answerer\"~%kind = \"agent\"~%bundle = \"~a\"~%roles = [\"expert\"]~%"
                   *drafts-manifest* name))
         (model *model*) (shown *shown*))
    (demiurge:register-expert
     (demiurge:make-expert-domain
      :name name
      :ks-set (list (demiurge:make-agent-ks
                     :name (intern (string-upcase name) :keyword)
                     :watch '(:notes) :prompt-key :notes :result-key :answer
                     ;; ada may not read them
                     :projection '(:sections (:salaries))
                     :agent (agent:make-ai-agent :name name :backend (scripted-model))))))
    (answers "Because of the linker.")
    (unwind-protect
         (with-drafts (s)
           (let* ((id (space:open-draft s "owner" :title "Ask it here" :experts '("answerer")))
                  (draft (space:draft-space s id)))
             (space:space-write draft "owner" :notes "Why is it slow?")
             (space:run-space draft)
             (with-console (run s :member "ada")
               (run-line run "ada" (format nil "show-draft ~d" id))
               (ok (until run "Cost so far: 1 model turn. How many tokens is not shown: you may not read all that the model was given.")))
             (with-console (run s)
               (run-line run "claude" (format nil "show-draft ~d" id))
               (ok (until run "Cost so far: 1 model turn"))
               (space:space-write s "owner" :notes "Another question.")
               (ok (until run "That may ask a model again, for answerer.")))))
      (setf *model* model *shown* shown)
      (demiurge:unregister-expert name))))

(deftest an-item-as-it-is-in-the-draft
  (with-drafts (s)
    (let ((id (draft-of s "claude" "One more" :plan '("build 1" "build 2"))))
      (with-console (run s)
        (look-at run id)
        (run-line run "codex" (format nil "show-drafted ~d plan" id))
        (ok (until run (format nil "This is draft ~d, not the space." id)))
        (ok (until run "claude concluded plan."))
        (testing "a person enters their own value there"
          (run-line run "codex" (format nil "write-drafted ~d plan \"(1)\"" id))
          (ok (until run (format nil "codex may not work in draft ~d." id)))
          (press run "Change it in the draft...")
          (ok (until run (format nil "Change plan in draft ~d" id)))
          (press run "Cancel"))
        (press run (format nil "Back to draft ~d" id))
        (ok (until run "What it would change"))
        (ok (equal '("build 1") (plan s)))))))

;;; Sent back, turned down, side by side

(deftest a-draft-is-looked-at-sent-back-and-accepted
  (with-drafts (s)
    (let ((id (draft-of s "claude" "One more" :plan '("build 1" "build 2"))))
      (with-console (run s :backend (terminal-backend))
        (ok (until-screen run (format nil "ready: One more")))
        (ok (click-text run "[ Look at it ]"))
        (ok (until-screen run "What it would change"))
        (ok (until-screen run "[ Ask for changes... ]"))
        (click-text run "[ Ask for changes... ]")
        (ok (until-screen run "What should be different"))
        (loop for char across "Say why."
                      do (uit:ui-tui-input run (tui:make-key-message :key (tui:char-key char)
                                                                     :text (string char)))
                         (ui:ui-run-step run))
        (uit:ui-tui-input run (tui:make-key-message :key :enter))
        (ok (until-screen run "owner asked for changes: Say why."))
        (ok (eq :open (draft-state s id)))
        (space:space-write (space:draft-space s id) "claude" :plan '("build 1" "build 3"))
        (space:ready-draft s "claude" id "Build 2 was too early.")
        ;; on its page: what happened can be told a moment before the page is the new one
        (ok (until-screen run "claude says it is ready: Build 2 was too early."))
        (ok (until-screen run "[ Accept ]"))
        (click-text run "[ Accept ]")
        (ok (until-screen run (format nil "owner accepted draft ~d: plan changed." id)))
        (ok (equal '("build 1" "build 3") (plan s)))))))

(deftest a-draft-is-turned-down
  (with-drafts (s)
    (let ((id (draft-of s "claude" "One more" :plan '("build 1" "build 2"))))
      (with-console (run s)
        (look-at run id)
        (press run "Turn down...")
        (submit-form run :reason "Too soon.")
        (ok (until run "owner turned it down: Too soon."))
        (ok (until run (format nil "owner turned draft ~d down: Too soon." id)))
        (ok (equal '("build 1") (plan s)))))))

(deftest two-drafts-side-by-side
  (with-drafts (s)
    (let ((one (draft-of s "claude" "One more" :plan '("build 1" "build 2")))
          (two (draft-of s "codex" "Another way" :timings '(("compile" 90) ("tests" 20)))))
      (with-console (run s :backend (terminal-backend))
        (ok (eq :ran (run-line run "claude" (format nil "compare-drafts ~d ~d" one two))))
        (ok (until-screen run (format nil "Draft ~d beside draft ~d" one two)))
        (ok (until-screen run "In the space now"))
        (ok (until-screen run "build 1, build 2"))
        (ok (until-screen run "compile 90"))
        (ok (until-screen run "as it is"))
        (ok (until-screen run "What would follow"))
        (ok (not (search "[ Accept ]" (screen run))) "each is accepted from its own page")
        (click-text run (format nil "[ Look at draft ~d ]" two))
        (ok (until-screen run "Another way"))
        (ok (until run "button \"Accept\""))))))

(deftest the-author-is-told-what-was-asked-for
  (with-drafts (s)
    (let ((id (draft-of s "claude" "One more" :plan '("build 1" "build 2"))))
      (space:return-draft s "owner" id "Say why.")
      (with-console (run s :member "claude")
        (ok (until run (format nil "owner asks for changes of draft ~d: Say why." id)))))))

;;; What it costs

(defvar *on-request* nil "Called with the action and the resource of each question to a gate, or NIL.")

(defmethod policy:evaluate-policy :before ((policy policy:layered-policy) request &key &allow-other-keys)
  (when *on-request*
    (funcall *on-request* request)))

(deftest the-gate-is-not-asked-again-for-every-change
  (with-drafts (s)
    (let* ((asked '())
           (lock (bt2:make-lock))
           (one (draft-of s "claude" "One more" :plan '("build 1" "build 2")))
           (name (format nil "space/draft/~d" one)))
      (draft-of s "claude" "Another" :tasks '("c"))
      (flet ((count-asked ()
               (bt2:with-lock-held (lock) (shiftf asked '()))))
        ;; set and not bound: a console asks on another thread
        (setf *on-request* (lambda (request)
                             (let ((resources (princ-to-string (policy:request-resources request))))
                               (when (and (string-equal "accept" (policy:request-action request))
                                          (search "space/draft/" resources))
                                 (bt2:with-lock-held (lock) (push resources asked))))))
        (unwind-protect
             (with-console (run s)
               (ok (until run (format nil "claude has draft ~d ready" one)))
               (ok (= 2 (length (count-asked))) "once for each")
               (dotimes (number 5)
                 (space:space-write s "owner" :report (format nil "Change ~d." number))
                 (until run (format nil "Change ~d." number)))
               (dotimes (number 5)
                 (person run '("main" "body" "tabs") :select (if (evenp number) "members" "home")))
               (ok (null (count-asked)) "not for what has nothing to do with a draft")
               (person run '("main" "body" "tabs") :select "home")
               (space:space-write (space:draft-space s one) "claude" :plan '("build 1" "build 9"))
               (ok (until run (format nil "claude has draft ~d ready" one) :test #'not))
               (ok (every (lambda (text) (search name text)) (count-asked))
                   "after work in one, at most for that one"))
          (setf *on-request* nil))))))

;;; The assistant proposes, and accepts nothing it or its person wrote

(defparameter *drafting-assistant*
  "(permit :id assistant-reads :action read :when (role assistant))
  (permit :id assistant-drafts :action open :resource \"space/draft\" :when (role assistant))
  (permit :id assistant-plans :action write :resource \"plan\" :when (role assistant))
  (permit :id assistant-decides :action accept :resource \"space/draft/*\" :when (role assistant))")

(defun call-with-drafting-assistant (function)
  (let ((*policy* (let ((head (1+ (position #\Newline *policy*))))
                    (format nil "~a  ~a~%~a" (subseq *policy* 0 head) *drafts-policy*
                            (subseq *policy* head)))))
    (call-with-assistant (lambda (s)
                           (space:space-write s "owner" :plan '("build 1"))
                           (funcall function s))
                         :rules *drafting-assistant* :extra *drafts-manifest*)))

(defun state-text (space id)
  (let ((shown (space:draft-changes space "owner" id)))
    (format nil "~d-~d" (getf shown :seen) (getf shown :space-seen))))

(deftest-parametrize the-assistant-accepts-nothing-of-its-own
    ((author) ("owner") ("assistant for owner"))
  (call-with-drafting-assistant
   (lambda (s)
     (let ((id (draft-of s author "One more" :plan '("build 1" "build 2"))))
       (with-console (run s)
         (answers (format nil "It is fine.~%> accept-draft ~d ~a" id (state-text s id)))
         (ask run "Accept it.")
         (ok (until run (format nil "assistant for owner may not accept draft ~d. They opened it or wrote in it." id)))
         (ng (offers-p run "Do it"))
         (ok (equal '("build 1") (plan s)))
         (testing "the person does it themselves"
           (look-at run id)
           (press run "Accept")
           (ok (until run (format nil "owner accepted draft ~d: plan changed." id)))
           (ok (equal '("build 1" "build 2") (plan s)))))))))

(deftest the-assistant-proposes-to-accept
  (call-with-drafting-assistant
   (lambda (s)
     (let ((id (draft-of s "claude" "One more" :plan '("build 1" "build 2"))))
       (with-console (run s)
         (testing "it has to name the state it read"
           (answers (format nil "> accept-draft ~d" id))
           (ask run "Accept it.")
           (ok (until run "did not say all of it"))
           (ok (search (format nil "its state is ~a" (state-text s id)) *shown*))
           (ok (search "plan would say build 1, build 2" *shown*)))
         (testing "a draft that is not there"
           (answers "> accept-draft 77 1-1")
           (ask run "Accept it.")
           (ok (until run "There is no draft 77 on record")))
         (testing "what changed before the yes is not accepted"
           (answers (format nil "> accept-draft ~d ~a" id (state-text s id)))
           (ask run "Accept it.")
           (ok (until run "button \"Do it\""))
           (ok (until run "It would accept"))
           (ok (equal '("build 1") (plan s)))
           (space:space-write (space:draft-space s id) "claude" :plan '("build 1" "build 9"))
           (press run "Do it")
           (ok (until run "Nothing was accepted."))
           (ok (equal '("build 1") (plan s))))
         (testing "a yes is for what was read"
           (answers (format nil "> accept-draft ~d ~a" id (state-text s id)))
           (ask run "Accept it.")
           (press run "Do it")
           (ok (until run (format nil "assistant for owner accepted draft ~d: plan changed." id)))
           (ok (equal '("build 1" "build 9") (plan s)))))))))

;;; Over the wire

(deftest a-draft-over-the-wire
  (with-drafts (s)
    (let ((id (draft-of s "claude" "One more" :plan '("build 1" "build 2"))))
      (with-served-apps (wire s :agent-access :act)
        (let ((owner (dial (app-wire:app-url wire s "owner") :token "owner-token"))
              (claude (dial (app-wire:app-url wire s "claude") :token "claude-token")))
          (ok (and (sees claude "You are claude.")
                   (sees owner (format nil "claude has draft ~d ready" id))))
          (testing "who wrote it gets no more than the gate gives it"
            (command-line claude (format nil "accept-draft ~d ~a" id (state-text s id)))
            (ok (sees claude (format nil "claude may not accept draft ~d." id)))
            (ok (equal '("build 1") (plan s))))
          (fire owner (labelled owner "Look at it") :click)
          (ok (sees owner "What it would change"))
          (testing "a click on a page that is old"
            (let ((old (labelled owner "Accept")))
              (ok old)
              (space:space-write (space:draft-space s id) "claude" :plan '("build 1" "build 9"))
              ;; the view has not heard of it yet: nobody pumped it
              (fire owner old :click)
              (ok (sees owner "build 9"))
              (ok (equal '("build 1") (plan s)) "nothing is accepted")
              (ok (signals (fire owner old :click)) "later there is no such button")))
          (testing "sent back, and accepted"
            (fire owner (labelled owner "Ask for changes...") :click)
            (ok (sees owner "command-form"))
            (fire owner '("main" "command-form" "form") :submit '(:text "Say why."))
            (ok (sees owner "owner asked for changes: Say why."))
            (space:ready-draft s "claude" id "Nine is enough.")
            (ok (sees owner "claude says it is ready: Nine is enough."))
            (fire owner (labelled owner "Accept") :click)
            (ok (sees owner (format nil "owner accepted draft ~d: plan changed." id)))
            (ok (equal '("build 1" "build 9") (plan s)))))))))
