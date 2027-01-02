(in-package :demiurge/space/tests)

;;; Which refused calls of a draft come from the draft (docs/DRAFTS.md, section 20): its
;;; experts look at what it starts from too, and the space has made those calls.

(defvar *chat* nil "The space whose chat the announcer posts to.")
(defvar *posts* '() "What was posted to the chat, newest first.")
(defvar *signature* "" "What the announcer adds to a post. No section says so.")
(defvar *chat-down-p* nil "Does a post fail?")

(defparameter *chat-policy*
  (let ((head (1+ (position #\Newline *accept-policy*))))
    (concatenate 'string
                 (subseq *accept-policy* 0 head)
                 (lines "  (permit :id derivers-post :action call :resource \"chat/*\" :when (role deriver))"
                        "  (permit :id agents-post :action call :resource \"chat/*\" :when (role agent))"
                        "  (permit :id agents-note :action write :resource \"note\" :when (role agent))"
                        "  (permit :id agents-choose :action write :resource \"channel\" :when (role agent))")
                 (subseq *accept-policy* head)))
  "The operator rules of the drafts, and who may post to the chat.")

(defun post (member text)
  "Post TEXT to the chat as MEMBER, and say whether that was done."
  (handler-case
      (space:space-call-tool *chat* member "chat/post" (list :text text)
                             (lambda (request-id)
                               (declare (ignore request-id))
                               (when *chat-down-p*
                                 (error "the chat is down"))
                               (push text *posts*)
                               "sent")
                             :effects '(:writes :network))
    (space:space-forbidden () "not posted")
    (error () "failed")))

(defun chat-space (root &rest entries)
  "A space with ENTRIES, or with the expert announcer, which posts each note, loaded."
  (ensure-functions)
  (space:register-expert-function
   "s203-announce"
   (lambda (note &rest more)
     (declare (ignore more))
     (post "announcer" (format nil "~a~a" note *signature*))))
  (space:register-expert-function
   "s203-tell" (lambda (count) (declare (ignore count)) (post "teller" "The tasks changed.")))
  (space:load-space
   (draft-space-dir root *chat-policy*
                    (list* (section-entry "space/draft")
                           (section-entry "count")
                           (section-entry "note")
                           (section-entry "channel")
                           (section-entry "announced")
                           (section-entry "told")
                           (lines "[[tool]]" "catalogue = \"chat\"")
                           (or entries
                               (list (function-entry "announcer" "s203-announce" '("note")
                                                     "announced")))))))

(defmacro with-chat ((space &rest entries) &body body)
  "SPACE is open with a plan, and nothing was posted."
  (let ((root (gensym "ROOT")))
    `(with-space-root (,root)
       ;; the experts run on other threads: no LET
       (setf *posts* '() *signature* "" *chat-down-p* nil)
       (with-open-space (,space (chat-space ,root ,@entries))
         (setf *chat* ,space)
         (space:space-write ,space "owner" :plan "as it was")
         ,@body))))

(defun open-settled (space)
  "A draft claude-win opens, whose experts have looked at what it starts from, and its number."
  (let* ((id (space:open-draft space "claude-win" :title "Another plan"))
         (draft (space:draft-space space id)))
    (settle draft)
    (values draft id)))

(defun intended-calls (space id)
  (getf (space:draft-changes space "owner" id) :intended))

(defun texts (calls)
  (mapcar (lambda (call) (getf (getf call :arguments) :text)) calls))

(defun as-in-space (calls)
  (mapcar (lambda (call) (getf call :as-in-space)) calls))

;;; What the space has made

(deftest a-refresh-notes-no-call-the-space-has-made
  (with-chat (s)
    (multiple-value-bind (draft id) (open-settled s)
      (space:space-write draft "claude-win" :plan "another")
      (space:space-write s "owner" :note "Four builds.")
      (settle s)
      (ok (equal '("Four builds.") *posts*))
      (let ((after (space:refresh-draft s "owner" id)))
        (ok (equal "not posted" (space:space-read draft "owner" :announced))
            "the announcer ran, and the gate refused its call")
        (ok (null (getf after :intended)))
        (ok (equal '("plan") (names (getf after :changes))))
        (ok (equal '("Four builds.") *posts*) "nothing ran")))))

(deftest the-opening-notes-no-call-the-space-has-made
  (with-chat (s)
    (space:space-write s "owner" :note "Four builds.")
    (settle s)
    (multiple-value-bind (draft id) (open-settled s)
      (ok (equal "not posted" (space:space-read draft "owner" :announced)) "the announcer ran")
      (ok (null (intended-calls s id)))
      (testing "a second run, for another note and for the same again"
        (space:space-write draft "claude-win" :note "Five builds.")
        (settle draft)
        (ok (equal '("Five builds.") (texts (intended-calls s id))))
        (space:space-write draft "claude-win" :note "Four builds.")
        (settle draft)
        (ok (equal '("Five builds.") (texts (intended-calls s id)))))
      (ok (equal '("Four builds.") *posts*)))))

(deftest a-draft-opened-before-the-space-has-worked
  (with-chat (s)
    (space:space-write s "owner" :note "Four builds.")
    (let ((id (nth-value 1 (open-settled s))))
      (testing "the space has not made the call: it is told, and that the draft is not why"
        (ok (equal '("Four builds.") (texts (intended-calls s id))))
        (ok (equal '(t) (as-in-space (intended-calls s id)))))
      (settle s)
      (ok (equal '("Four builds.") *posts*))
      (ok (null (intended-calls s id)) "now it has"))))

(deftest a-call-that-failed-in-the-space-was-not-made
  (with-chat (s)
    (multiple-value-bind (draft id) (open-settled s)
      (space:space-write draft "claude-win" :plan "another")
      (setf *chat-down-p* t)
      (space:space-write s "owner" :note "Four builds.")
      (settle s)
      (let ((calls (getf (space:refresh-draft s "owner" id) :intended)))
        (ok (equal '("Four builds.") (texts calls)))
        (ok (equal '(t) (as-in-space calls)))))))

;;; What comes from the draft is never left out

(deftest a-call-for-what-the-draft-changed-is-intended
  (with-chat (s)
    (multiple-value-bind (draft id) (open-settled s)
      (space:space-write draft "claude-win" :note "Five builds.")
      (settle draft)
      (ok (equal '("Five builds.") (texts (intended-calls s id))))
      (ok (equal '(nil) (as-in-space (intended-calls s id)))))))

(deftest one-changed-input-is-enough
  (with-chat (s (function-entry "announcer" "s203-announce" '("note" "channel") "announced"))
    (space:space-write s "owner" :note "Four builds.")
    (space:space-write s "owner" :channel "team")
    (settle s)
    (ok (equal '("Four builds.") *posts*))
    (multiple-value-bind (draft id) (open-settled s)
      (space:space-write draft "claude-win" :channel "everybody")
      (settle draft)
      (ok (equal '("Four builds.") (texts (intended-calls s id)))
          "the same call as in the space, and accepting the draft would make it again")
      (ok (equal '(nil) (as-in-space (intended-calls s id)))))))

(deftest another-call-for-the-same-input-is-told
  (with-chat (s)
    (multiple-value-bind (draft id) (open-settled s)
      (space:space-write draft "claude-win" :plan "another")
      (space:space-write s "owner" :note "Four builds.")
      (settle s)
      (setf *signature* " Bye.")
      (let ((calls (getf (space:refresh-draft s "owner" id) :intended)))
        (ok (equal '("Four builds. Bye.") (texts calls)))
        (ok (equal '(t) (as-in-space calls)) "what it was given is as in the space")))))

(deftest a-derived-section-between
  (with-chat (s (function-entry "counter" "s5a-count" '("collab/tasks") "count")
                (function-entry "teller" "s203-tell" '("count") "told"))
    (multiple-value-bind (draft id) (open-settled s)
      (space:space-write draft "claude-win" :plan "another")
      (space:space-write s "owner" :collab/tasks '("a" "b"))
      (settle s)
      (ok (equal '("The tasks changed.") *posts*))
      (ok (null (getf (space:refresh-draft s "owner" id) :intended))
          "both are as in the space")
      (space:space-write draft "claude-win" :collab/tasks '("c"))
      (settle draft)
      (ok (equal '("The tasks changed.") (texts (intended-calls s id)))
          "the draft changed what the count is made from")
      (ok (equal '(nil) (as-in-space (intended-calls s id)))))))

(defun lab-catalogue ()
  (let ((catalogue (cap:make-capability-catalogue :name :s5g-lab)))
    (cap:register-capability catalogue (make-instance 's5g-lab-capability))
    (setf *s5g-runs* '())
    catalogue))

(deftest a-handoff-in-the-draft-is-an-input
  (with-worker-space (s :backend (calling-backend '(("s5g-lab/s5g-plain" "n" 7)))
                        :catalogue (lab-catalogue)
                        :worker-lines '("on-handoff = true")
                        :entries (list *lab-tools* (section-entry "space/control/handoff")))
    (space:space-write s "owner" :prompt "go")
    (space:space-write s "owner" :space/control/handoff '(:to "worker"))
    (settle s)
    (ok (= 1 (length *s5g-runs*)))
    (multiple-value-bind (draft id) (open-with-worker s)
      (settle draft)
      (ok (null (intended-calls s id)))
      (space:space-write draft "owner" :space/control/handoff '(:to "worker" :why "look again"))
      (settle draft)
      (let ((calls (intended-calls s id)))
        (ok (= 1 (length calls)) "the same call for the same question, because of the handoff")
        (ok (equal '(nil) (as-in-space calls)))))))

(deftest a-call-by-hand-is-always-intended
  (with-chat (s)
    (ok (equal "sent" (post "claude-win" "Hello.")))
    (multiple-value-bind (draft id) (open-settled s)
      (ignore-errors (space:space-call-tool draft "claude-win" "chat/post" '(:text "Hello.")
                                            #'identity))
      (ok (equal '("Hello.") (texts (intended-calls s id))))
      (ok (equal '(nil) (as-in-space (intended-calls s id)))))))

(deftest a-named-expert-with-a-derived-question
  (space:register-expert-function
   "s203-ask" (lambda (incidents) (format nil "~d incidents" (length incidents))))
  (with-worker-space (s :backend (calling-backend '(("s5g-lab/s5g-plain" "n" 7)))
                        :catalogue (lab-catalogue)
                        :entries (list *lab-tools*
                                       (function-entry "asker" "s203-ask" '("incidents") "prompt"
                                                       '("owner"))))
    (space:space-write s "owner" :incidents '(("linux" "timeout")))
    (multiple-value-bind (draft id) (open-with-worker s)
      (settle draft)
      (let ((calls (intended-calls s id)))
        (ok (equal '("worker") (mapcar (lambda (call) (getf call :by)) calls)))
        (ok (equal '(t) (as-in-space calls))))
      (settle s)
      (ok (= 1 (length *s5g-runs*)) "the worker of the space made the call")
      (ok (null (intended-calls s id)))
      (space:space-write draft "owner" :incidents '(("linux" "timeout") ("mac" "timeout")))
      (settle draft)
      (let ((calls (intended-calls s id)))
        (ok (= 1 (length calls)) "the same call, for another question")
        (ok (equal '(nil) (as-in-space calls))))
      (ok (= 1 (length *s5g-runs*))))))

;;; What else a draft says

(deftest what-the-space-has-made-is-still-in-the-draft
  (with-chat (s)
    (multiple-value-bind (draft id) (open-settled s)
      (space:space-write draft "claude-win" :plan "another")
      (space:space-write s "owner" :note "Four builds.")
      (settle s)
      (let ((after (space:refresh-draft s "owner" id)))
        (ok (null (getf after :intended)))
        (ok (equal '("Four builds.") (texts (space:space-read draft "owner" :space/intended)))
            "the gate noted it, and who may read the section sees it")
        (ok (= (getf after :seen)
               (loop for change in (space:space-changes draft)
                     when (or (eq :space/intended (getf change :key))
                              (getf (getf change :metadata) :author))
                       maximize (getf change :event)))
            "the state that was shown counts it")
        (ok (equal '(:turns 0 :input 0 :output 0 :unknown 0) (getf after :cost)))
        (testing "close and open"
          (space:close-space draft)
          (ok (equal (remove :refused (subseq after 0 (position :refused after)))
                     (space:draft-changes s "owner" id)))
          ;; a function expert runs once more whenever its space is opened
          (settle (space:draft-space s id))
          (ok (null (intended-calls s id))))
        (ok (equal '("plan") (accept s "owner" id)))
        (ok (null (getf (space:draft-record s "owner" id) :intended)))
        (settle s)
        (ok (equal '("Four builds.") *posts*))))))

(deftest what-was-intended-survives-a-reopen-of-the-space
  (with-chat (s)
    (space:space-write s "owner" :note "Four builds.")
    (multiple-value-bind (draft id) (open-settled s)
      (settle s)
      (space:space-write draft "claude-win" :note "Five builds.")
      (settle draft)
      (let ((before (intended-calls s id))
            (again (space:open-space (space:load-space (space:space-directory s)))))
        (unwind-protect
             (progn
               (setf *chat* again)
               (ok (equal '("Five builds.") (texts before)))
               (ok (equal before (intended-calls again id)))
               (testing "and is in the record of a draft that is turned down"
                 (space:reject-draft again "owner" id "Not now.")
                 (ok (equal before (getf (space:draft-record again "owner" id) :intended)))))
          (space:close-space again))))))
