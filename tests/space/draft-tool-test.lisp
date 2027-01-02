(in-package #:demiurge/space/tests)

;;; Drafts, slice D3 (docs/DRAFTS.md, section 9): drafts over the MCP tool space, with real
;;; HTTP and a token for each member. First what is refused.

(defparameter *draft-tokens*
  '(("token-owner" . "owner") ("token-win" . "claude-win") ("token-codex" . "codex")
    ("token-outsider" . "outsider") ("token-reader" . "reader"))
  "claude-win and codex are agents that work in drafts and accept them. outsider is an agent
that may read no draft, reader one that only reads them.")

(defparameter *draft-tool-policy*
  (let ((head (1+ (position #\Newline *accept-policy*))))
    (concatenate 'string
                 (subseq *accept-policy* 0 head)
                 (lines "  (forbid :id not-for-outsiders :action read :resource \"space/draft/*\" :when (role outsider))"
                        "  (permit :id outsiders-work :action work :resource \"space/draft/*\" :when (role outsider))"
                        "  (permit :id outsiders-accept :action accept :resource \"space/draft/*\" :when (role outsider))"
                        "  (permit :id outsiders-read :action read :when (role outsider))"
                        "  (permit :id outsiders-write :action write :when (role outsider))"
                        "  (permit :id readers-read :action read :when (role reader))"
                        "  (permit :id experts-look-up :action call :resource \"lisp-dev/lookup-symbol\" :when (kind expert))")
                 (subseq *accept-policy* head))))

(defun member-entry (name kind role)
  (lines "[[member]]" (format nil "name = ~s" name) (format nil "kind = ~s" kind)
         (format nil "roles = [~s]" role)))

(defun ensure-draft-tool-names ()
  (ensure-checkers)
  ;; says in its refusal what it read
  (space:register-section-checker
   "d3-telling" (lambda (value secret)
                  (or (and (equal value "fine") (equal secret "hunter2"))
                      (values nil (format nil "secrets/limit says ~a" secret))))))

(defun call-with-draft-service (tokens entries function)
  "Call FUNCTION with an open space and its service. The space has a plan, two tasks and a
limit; secrets/* is for the owner, and the checker of s5f/memo reads some of it."
  (ensure-draft-tool-names)
  (with-space-root (root)
    (let ((s (space:open-space
              (space:load-space
               (draft-space-dir
                root *draft-tool-policy*
                (list* (section-entry "space/draft")
                       (section-entry "count")
                       (section-entry "s5f/limit")
                       (section-entry "secrets/limit")
                       (checked-entry "s5f/note" '("polite" "short") "schema = \"string\"")
                       (checked-entry "s5f/memo" '("telling"))
                       (checker-entry "polite" "s5f-polite")
                       (checker-entry "short" "s5f-short" "s5f/limit")
                       (checker-entry "telling" "d3-telling" "secrets/limit")
                       (function-entry "counter" "s5a-count" '("collab/tasks") "count")
                       (member-entry "codex" "agent" "agent")
                       (member-entry "outsider" "agent" "outsider")
                       (member-entry "reader" "agent" "reader")
                       (local-member "person" "owner")
                       entries)))))
          (service nil))
      (unwind-protect
           (progn
             (space:space-write s "owner" :plan "as it was")
             (space:space-write s "owner" :collab/tasks '("a" "b"))
             (space:space-write s "owner" :s5f/limit 10)
             (space:space-write s "owner" :secrets/limit "hunter2")
             (settle s)
             (setf service (serve:serve-spaces s :port 0 :tokens tokens :approval-timeout 5))
             (funcall function s service))
        (when service
          (serve:stop-serving-spaces service))
        (space:close-space s)))))

(defmacro with-draft-service ((space service &key (tokens '*draft-tokens*) entries) &body body)
  `(call-with-draft-service ,tokens (list ,@entries) (lambda (,space ,service)
                                                       (declare (ignorable ,space))
                                                       ,@body)))

(defun told-over-http (service token &rest call)
  "All the client sees of an answer over HTTP. Second value: is it an error? An argument that
does not fit the schema of the tool is one of the protocol."
  (handler-case
      (multiple-value-bind (content error-p) (apply #'call-over-http service token call)
        (values (json-protocol:encode content) error-p))
    (mcp:mcp-error (condition)
      (values (princ-to-string condition) t))))

(defun draft-do (service token do &rest more)
  (apply #'call-over-http service token "op" "draft" "do" do more))

(defun open-over-http (service token &optional (title "Two more"))
  (gethash "draft" (draft-do service token "open" "title" title)))

(defun seen-over-http (service token id)
  (gethash "seen" (draft-do service token "show" "draft" id)))

(defun write-in-draft (service token id key value)
  "True when it was written."
  (not (nth-value 1 (call-over-http service token "op" "write" "draft" id "key" key
                                                  "value" value))))

(defun json-keys (content name)
  (map 'list (lambda (entry) (gethash "key" entry)) (gethash name content)))

(defun refused-over-http (space service token &rest call)
  "What the client is told, when it is an error and nothing was written in SPACE; else NIL."
  (let ((before (everything space)))
    (multiple-value-bind (text error-p) (apply #'told-over-http service token call)
      (and error-p (equalp before (everything space)) text))))

;;; Who accepts

(deftest nobody-accepts-over-a-wire-that-knows-nobody
  (with-draft-service (s service :tokens nil)
    (let ((id (open-over-http service nil)))
      (ok (eql 1 id))
      (ok (write-in-draft service nil id "plan" "\"mine\""))
      (let ((seen (seen-over-http service nil id)))
        (dolist (do '("accept" "reject" "return"))
          (let ((text (refused-over-http s service nil "op" "draft" "do" do "draft" id "seen" seen
                                                       "reason" "no")))
            (ok (and text (search "authenticate" text)) do)
            (ok (equal text (told-over-http service nil "op" "draft" "do" do "draft" 7 "seen" seen
                                              "reason" "no"))
                "the same for a draft that never was"))))
      (ok (equal "as it was" (space:space-read s "owner" :plan)))
      (ok (eq :open (state-of s id)))
      (testing "a token of somebody is no name there"
        (ok (refused-over-http s service "token-owner" "op" "draft" "do" "accept" "draft" id
                                                       "seen" (seen-over-http service nil id)))))))

(deftest the-member-is-who-the-token-says-in-a-draft-too
  (with-draft-service (s service)
    (let ((id (gethash "draft" (draft-do service "token-win" "open" "title" "x"
                                                             "member" "owner" "by" "owner"))))
      (ok (equal "claude-win" (getf (first (space:space-drafts s)) :by)))
      (call-over-http service "token-win" "op" "write" "draft" id "member" "owner"
                                          "key" "collab/tasks" "value" "(\"c\")")
      (ok (equal "claude-win" (space:section-author (space:draft-space s id) :collab/tasks)))
      (let ((text (refused-over-http s service "token-win" "op" "draft" "do" "accept" "draft" id
                                                           "seen" (seen-over-http service "token-win" id)
                                                           "member" "owner")))
        (ok (and text (search "another-accepts-a-draft" text)) "its own draft")))))

(deftest what-was-not-looked-at-is-not-accepted-over-http
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (write-in-draft service "token-win" id "collab/tasks" "(\"c\")")
      (let ((seen (princ-to-string (seen-over-http service "token-codex" id)))
            (shown (space:draft-changes s "codex" id)))
        (flet ((refused (&rest more)
                 (apply #'refused-over-http s service "token-codex" "op" "draft" "do" "accept"
                        "draft" id more)))
          (let ((draft-part (getf shown :seen))
                (space-part (getf shown :space-seen)))
            (ok (equal (format nil "~d-~d" draft-part space-part) seen))
            (dolist (wrong (list (format nil "~d-~d" (1+ draft-part) space-part)
                                 (format nil "~d-~d" (1- draft-part) space-part)
                                 (format nil "~d-~d" draft-part (1+ space-part))
                                 (format nil "~d-~d" draft-part (1- space-part))
                                 (format nil "~d-~d" space-part draft-part)))
              (let ((text (refused "seen" wrong)))
                (ok (and text (search "not what you have looked at" text))
                    (format nil "another one: ~a" wrong))))
            (testing "what a client sends that knows only the number of the draft, and what is no value"
              (dolist (call (list '()
                                  (list "seen" draft-part)
                                  (list "seen" (princ-to-string draft-part))
                                  (list "seen" (format nil "~d-" draft-part))
                                  (list "seen" (format nil "-~d" space-part))
                                  (list "seen" (format nil "~a-1" seen))
                                  (list "seen" (format nil " ~a" seen))
                                  (list "seen" (format nil "~d-+~d" draft-part space-part))
                                  (list "seen" (format nil "~d-nil" draft-part))
                                  (list "seen" "") (list "seen" "all") (list "seen" 0)))
                (let ((text (apply #'refused call)))
                  (ok (and text (search "do show" text)) (format nil "~s is told what to send" call))
                  (ok (and text (not (search seen text))) "and not the value itself")))))
          (write-in-draft service "token-win" id "collab/tasks" "(\"d\")")
          (let ((text (refused "seen" seen)))
            (ok text "a write after the look")
            (ok (and text (not (search (princ-to-string (seen-over-http service "token-codex" id))
                                       text)))
                "and the value to accept it with is not in the answer"))))
      (ok (eq :open (state-of s id))))))

(deftest a-list-that-somebody-added-to-meanwhile-is-not-accepted-over-http
  ;; a merge rule joins collab/tasks, so the draft is not behind
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (write-in-draft service "token-win" id "collab/tasks" "(\"c\")")
      (let ((seen (seen-over-http service "token-codex" id)))
        (call-over-http service "token-owner" "op" "write" "key" "collab/tasks" "value" "(\"d\")")
        (settle s)
        (let ((text (refused-over-http s service "token-codex" "op" "draft" "do" "accept" "draft" id
                                       "seen" seen)))
          (ok (and text (search "Show it again" text)) "codex was not shown that list")
          (ok (equal '("a" "b" "d") (space:space-read s "owner" :collab/tasks)))
          (when text
            (let* ((content (draft-do service "token-codex" "show" "draft" id))
                   (now (gethash "seen" content)))
              (ok (not (equal seen now)))
              (ok (not (search (princ-to-string now) text)) "the new value is not told")
              (ok (find "collab/tasks" (gethash "moved" content) :test #'equal))
              (ok (equalp #() (gethash "behind" content)))
              (testing "what has nothing to do with the draft does not count"
                (call-over-http service "token-owner" "op" "write" "key" "plan" "value" "\"theirs\"")
                (ok (equal now (seen-over-http service "token-codex" id)))
                (ok (equal "accepted" (gethash "state" (draft-do service "token-codex" "accept" "draft" id
                                                                 "seen" now))))
                (ok (equal '("a" "b" "c" "d")
                           (sort (copy-list (space:space-read s "owner" :collab/tasks)) #'string<)))))))))))

(defun room-left (tasks secret)
  "An expert's function: made from a section that only the owner reads."
  (- (length secret) (length tasks)))

(deftest a-change-that-may-not-be-read-is-not-told-by-seen
  (space:register-expert-function "d3-room" 'room-left)
  (with-draft-service (s service :entries ((section-entry "room")
                                           (function-entry "roomer" "d3-room"
                                                           '("collab/tasks" "secrets/limit") "room")))
    (let ((id (open-over-http service "token-win")))
      (write-in-draft service "token-win" id "collab/tasks" "(\"c\")")
      (flet ((shown (token)
               (told-over-http service token "op" "draft" "do" "show" "draft" id))
             (owner-writes (value)
               (call-over-http service "token-owner" "op" "write" "key" "secrets/limit" "value" value)
               (settle s))
             (refused (token seen)
               (refused-over-http s service token "op" "draft" "do" "accept" "draft" id "seen" seen)))
        (let ((codex (shown "token-codex"))
              (seen (seen-over-http service "token-codex" id))
              (owners (seen-over-http service "token-owner" id)))
          (testing "room comes out the same"
            (owner-writes "\"hunter5\"")
            (ok (equal codex (shown "token-codex")) "the same answer, its seen too")
            (ok (not (equal owners (seen-over-http service "token-owner" id))) "who may read it is told")
            (ok (refused "token-owner" owners)))
          (testing "room comes out otherwise: codex may read that"
            (owner-writes "\"hunter55\"")
            (ok (not (equal seen (seen-over-http service "token-codex" id))))
            (let ((text (refused "token-codex" seen)))
              (ok (says-no-secret-p text))
              (ok (and text (search "Show it again" text)))))
          (testing "no refusal tells it either"
            (let ((seen (seen-over-http service "token-codex" id)))
              (owner-writes "\"hunter56\"")
              (ok (equal "accepted" (gethash "state" (draft-do service "token-codex" "accept" "draft" id
                                                               "seen" seen)))))))))))

(deftest what-a-change-rests-on-and-may-not-be-read-is-behind-over-http
  ;; seen does not tell it: hiddenBehind does, and the draft is refused for it
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (write-in-draft service "token-win" id "s5f/memo" "\"fine\"")
      (let ((seen (seen-over-http service "token-codex" id)))
        (call-over-http service "token-owner" "op" "write" "key" "secrets/limit" "value" "\"hunter5\"")
        (ok (equal seen (seen-over-http service "token-codex" id)))
        (let ((text (refused-over-http s service "token-codex" "op" "draft" "do" "accept" "draft" id
                                       "seen" seen)))
          (ok (says-no-secret-p text))
          (ok (and text (search "\"hiddenBehind\":1" text))))))))

(deftest a-draft-that-moved-is-not-accepted-over-http
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (write-in-draft service "token-win" id "best" "\"the draft\"")
      (write-in-draft service "token-win" id "plan" "\"mine\"")
      (call-over-http service "token-owner" "op" "write" "key" "plan" "value" "\"theirs\"")
      (let ((seen (seen-over-http service "token-owner" id))
            (before (everything s)))
        (multiple-value-bind (content error-p)
            (draft-do service "token-owner" "accept" "draft" id "seen" seen)
          (ok error-p)
          (ok (equalp #("plan") (gethash "behind" content)))
          (ok (search "refresh" (gethash "error" content))))
        (ok (equalp before (everything s)))))))

;;; A draft one may not read is one that never was

(defparameter *draft-calls*
  '(("list") ("read" "key" "plan") ("read") ("write" "key" "plan" "value" "1") ("write" "key" "plan")
    ("remove" "key" "plan") ("update" "changes" :changes) ("history") ("history" "limit" 0)
    ("ask" "expert" "counter" "prompt" "hi") ("read" "key" "plan" "workspace" "w")
    ("watch" "timeout" 0) ("draft" "do" "show") ("draft" "do" "ready" "note" "x")
    ("draft" "do" "ready") ("draft" "do" "refresh") ("draft" "do" "refresh" "choices" :choices)
    ("draft" "do" "accept" "seen" "3-3") ("draft" "do" "accept") ("draft" "do" "reject" "reason" "x")
    ("draft" "do" "reject") ("draft" "do" "return" "reason" "x") ("draft" "do" "return")
    ("draft" "do" "close"))
  "A call of each op that takes a draft, right ones and wrong ones.")

(deftest a-draft-that-may-not-be-read-is-one-that-never-was
  (with-draft-service (s service)
    (let ((open (open-over-http service "token-win"))
          (accepted (open-over-http service "token-win"))
          (closed (open-over-http service "token-win")))
      (write-in-draft service "token-win" open "plan" "\"mine\"")
      (write-in-draft service "token-win" accepted "best" "\"this is the best\"")
      (draft-do service "token-codex" "accept" "draft" accepted
                                               "seen" (seen-over-http service "token-codex" accepted))
      (ok (eq :accepted (state-of s accepted)))
      (draft-do service "token-win" "close" "draft" closed)
      (flet ((answer (call id)
               ;; the text with N for the number, and how often the gate was asked
               (setf *gate-questions* 0)
               (let ((text (apply #'told-over-http service "token-outsider" "op" (first call) "draft" id
                                  (sublis (list (cons :changes (list (change "write" "plan" "1")))
                                                (cons :choices (mcp:json-object "plan" "mine")))
                                          (rest call)))))
                 (list (substitute #\N (digit-char id) text) *gate-questions*))))
        (let ((before (everything s)))
          (dolist (call *draft-calls*)
            (let ((never (answer call 7)))
              (dolist (id (list open accepted closed))
                (ok (equal never (answer call id)) (format nil "~s, draft ~d" call id)))))
          (ok (equalp before (everything s)) "and nothing was done")))
      (ok (equalp #() (gethash "drafts" (draft-do service "token-outsider" "list"))))
      (ok (= 2 (length (gethash "drafts" (draft-do service "token-reader" "list")))))
      (ok (equal "mine" (space:space-read (space:draft-space s open) "owner" :plan))))))

(deftest who-may-read-a-draft-and-not-work-in-it
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (ok (equal "\"as it was\"" (gethash "value" (call-over-http service "token-reader" "op" "read"
                                                                 "draft" id "key" "plan"))))
      (dolist (call '(("write" "key" "collab/tasks" "value" "(\"z\")") ("remove" "key" "collab/tasks")
                      ("draft" "do" "ready" "note" "x") ("draft" "do" "refresh")
                      ("draft" "do" "accept" "seen" "0-0") ("draft" "do" "reject" "reason" "x")
                      ("draft" "do" "return" "reason" "x") ("draft" "do" "close")))
        (ok (apply #'refused-over-http s service "token-reader" "op" (first call) "draft" id
                   (rest call))
            (format nil "~s" call)))
      (ok (refused-over-http s service "token-reader" "op" "draft" "do" "open" "title" "x"))
      (ok (equal '("a" "b") (space:space-read (space:draft-space s id) "owner" :collab/tasks))))))

;;; What a member may not read is not named

(defun says-no-secret-p (text)
  (and text (not (search "secrets" text)) (not (search "hunter" text))))

(deftest no-answer-about-a-draft-names-what-may-not-be-read
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (write-in-draft service "token-win" id "collab/tasks" "(\"c\")")
      (ok (write-in-draft service "token-owner" id "secrets/k" "\"hunter3\""))
      (testing "what it changes"
        (let ((content (draft-do service "token-codex" "show" "draft" id)))
          (ok (equal '("collab/tasks") (json-keys content "changes")))
          (ok (eql 1 (gethash "hidden" content)))
          (ok (says-no-secret-p (json-protocol:encode content))))
        (let ((text (refused-over-http s service "token-codex" "op" "draft" "do" "accept" "draft" id
                                                               "seen" (seen-over-http service "token-codex" id))))
          (ok (says-no-secret-p text))
          (ok (and text (search "1 of the sections" text)))))
      (testing "what moved, and what both changed"
        (space:space-write s "owner" :secrets/k "hunter4")
        (let ((content (draft-do service "token-codex" "show" "draft" id)))
          (ok (eql 1 (gethash "hiddenBehind" content)))
          (ok (says-no-secret-p (json-protocol:encode content))))
        (ok (says-no-secret-p (refused-over-http s service "token-codex" "op" "draft" "do" "refresh"
                                                                         "draft" id "choices"
                                                                         (mcp:json-object "plan" "draft")))))
      (testing "the lists"
        (ok (says-no-secret-p (told-over-http service "token-codex" "op" "list" "draft" id)))
        (ok (says-no-secret-p (told-over-http service "token-codex" "op" "history" "draft" id)))
        (ok (says-no-secret-p (told-over-http service "token-codex" "op" "read" "draft" id "key" "space/manifest")))
        (ok (refused-over-http s service "token-codex" "op" "read" "draft" id "key" "space/base")))
      (testing "what was decided"
        (let ((content (draft-do service "token-codex" "reject" "draft" id "reason" "Not all of it is shown.")))
          (ok (equal "rejected" (gethash "state" content)))
          (ok (eql 1 (gethash "hidden" content)))
          (ok (says-no-secret-p (json-protocol:encode content))))
        (ok (says-no-secret-p (told-over-http service "token-codex" "op" "draft" "do" "show" "draft" id)))))))

(deftest a-checker-does-not-say-what-it-read-where-one-may-not-read
  ;; the checker of s5f/memo reads secrets/limit and has it in its counterexample
  (with-draft-service (s service)
    (flet ((kept-back-p (text)
             (and (says-no-secret-p text) (search "telling" text) t)))
      (let* ((id (open-over-http service "token-win")))
        (ok (kept-back-p (refused-over-http s service "token-win" "op" "write" "draft" id
                                                                  "key" "s5f/memo" "value" "\"x\""))
            "on a write in a draft")
        (ok (write-in-draft service "token-win" id "s5f/memo" "\"fine\""))
        ;; now the checker thinks otherwise
        (space:space-write s "owner" :secrets/limit "hunter5")
        (let ((text (told-over-http service "token-codex" "op" "draft" "do" "refresh" "draft" id)))
          (ok (kept-back-p text) "when it is brought up to date")
          (ok (search "\"refused\"" text)))
        (ok (kept-back-p (refused-over-http s service "token-codex" "op" "draft" "do" "accept"
                                                                    "draft" id "seen"
                                                                    (seen-over-http service "token-codex" id)))
            "when it is accepted")
        (ok (search "hunter5" (told-over-http service "token-owner" "op" "draft" "do" "accept" "draft" id
                                                          "seen" (seen-over-http service "token-owner" id)))
            "who may read it is told"))
      (ok (kept-back-p (told-over-http service "token-win" "op" "write" "key" "s5f/memo" "value" "\"x\""))
          "on a write in the space"))))

;;; A refused effect

(defvar *served* nil "The space whose expert calls a tool.")
(defvar *tool-runs* 0 "How often the tool of that expert ran.")

(defun calling-function (tasks)
  "An expert's function that files each list of tasks with a tool."
  (if *served*
      (handler-case
          (space:space-call-tool *served* "filer" *tool-name*
                                 (list :name (format nil "~{~a~^ ~}" tasks))
                                 (lambda (&rest arguments)
                                   (declare (ignore arguments))
                                   (incf *tool-runs*)
                                   "filed")
                                 :effects :writes)
        (space:space-forbidden () "not filed"))
      "not filed"))

(deftest an-effect-asked-for-through-the-tool-is-noted-and-does-not-run
  (space:register-expert-function "d3-calling" 'calling-function)
  (with-draft-service (s service :entries ((section-entry "filed")
                                           (function-entry "filer" "d3-calling" '("collab/tasks") "filed")))
    (let ((id (open-over-http service "token-win")))
      (setf *served* s *tool-runs* 0)
      (unwind-protect
           (progn
             (ok (write-in-draft service "token-win" id "collab/tasks" "(\"c\")"))
             (ok (equal "\"not filed\"" (gethash "value" (call-over-http service "token-win" "op" "read"
                                                                     "draft" id "key" "filed")))
                 "the expert has run when the write is answered")
             (ok (= 0 *tool-runs*))
             (flet ((calls (token)
                      (gethash "intended" (draft-do service token "show" "draft" id))))
               (ok (equal '(("lisp-dev/lookup-symbol" "filer"))
                          (map 'list (lambda (call) (list (gethash "tool" call) (gethash "by" call)))
                               (calls "token-owner"))))
               (ok (search "a b c" (json-protocol:encode (calls "token-owner"))))
               (ok (not (search "a b c" (json-protocol:encode (calls "token-codex"))))
                   "somebody else's call is told without its arguments"))
             (testing "accepting it does not run it"
               ;; the expert of the space files what is accepted, as after any write
               (setf *served* nil)
               (let ((content (draft-do service "token-codex" "accept" "draft" id
                                                              "seen" (seen-over-http service "token-codex" id))))
                 (ok (equal "accepted" (gethash "state" content)))
                 (ok (= 1 (length (gethash "intended" content)))))
               (ok (= 0 *tool-runs*))))
        (setf *served* nil)))))

(deftest an-expert-that-asks-a-model-is-not-asked-in-a-draft
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (let ((text (refused-over-http s service "token-owner" "op" "ask" "draft" id
                                                             "expert" "counter" "prompt" "hi")))
        (ok (and text (search "not-in-a-draft" text)))))))

;;; An argument draft where there is none

(deftest an-op-without-drafts-does-not-do-it-in-the-space-instead
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (dolist (call '(("watch" "timeout" 0) ("fork") ("merge" "workspace" "w") ("discard" "workspace" "w")
                      ("manifest") ("approvals") ("answer" "id" 1 "answer" "approve")
                      ("correct" "key" "plan" "reason" "x") ("cases") ("lessons")
                      ("propose" "expert" "counter" "text" "x" "cases" ("c")) ("trial" "id" 1)
                      ("accept" "id" 1) ("reject" "id" 1) ("retire" "id" 1)))
        (let ((text (apply #'refused-over-http s service "token-owner" "op" (first call) "draft" id
                           (rest call))))
          (ok (and text (search "takes no draft" text)) (first call))))
      (dolist (draft (list 0 -1 1.5 "" "one" (list 1)))
        (ok (refused-over-http s service "token-owner" "op" "write" "draft" draft "key" "plan"
                                                       "value" "\"mine\"")
            (format nil "draft ~s" draft)))
      (ok (refused-over-http s service "token-owner" "op" "write" "draft" id "workspace" "w"
                                                     "key" "plan" "value" "\"mine\""))
      (testing "what do is, and what it needs"
        (dolist (call '(("do" "merge") () ("do" "show") ("do" "open") ("do" "open" "title" "")
                        ("do" "list" "state" "passed")))
          (ok (apply #'refused-over-http s service "token-owner" "op" "draft" call)
              (format nil "~s" call)))))))

;;; What is done

(deftest a-member-works-in-a-draft-over-http
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win" "Two more"))
          (on-the-board (on-the-board s)))
      (ok (write-in-draft service "token-win" id "collab/tasks" "(\"c\")"))
      (ok (write-in-draft service "token-win" id "plan" "\"mine\"") "nobody is asked in a draft")
      (ok (not (nth-value 1 (call-over-http service "token-win" "op" "update" "draft" id "changes"
                                                                (list (change "write" "best" "\"long\""))))))
      (flet ((read-as (key)
               (gethash "value" (call-over-http service "token-win" "op" "read" "draft" id "key" key))))
        (ok (equal "(\"a\" \"b\" \"c\")" (read-as "collab/tasks")))
        (ok (equal "3" (read-as "count")) "its experts have run"))
      (ok (not (nth-value 1 (call-over-http service "token-win" "op" "remove" "draft" id "key" "best"))))
      (ok (member "plan" (key-list (call-over-http service "token-win" "op" "list" "draft" id))
                  :test #'string=))
      (ok (subsetp '("collab/tasks" "plan" "count" "best")
                   (event-keys (call-over-http service "token-win" "op" "history" "draft" id))
                   :test #'string=))
      (ok (equal on-the-board (on-the-board s)) "the space is as it was")
      (let ((content (draft-do service "token-win" "ready" "draft" id "note" "Fits.")))
        (ok (equal '("ready" "Fits." "claude-win")
                   (list (gethash "state" content) (gethash "note" content) (gethash "by" content)))))
      (let* ((content (draft-do service "token-codex" "show" "draft" id))
             (plan (find "plan" (gethash "changes" content) :test #'string=
                                                            :key (lambda (change) (gethash "key" change)))))
        (ok (equal '("collab/tasks" "plan") (sort (json-keys content "changes") #'string<)))
        (ok (equal '("count") (json-keys content "follows")))
        (ok (equal '("write" "\"mine\"" "\"as it was\"" "claude-win" t)
                   (mapcar (lambda (name) (gethash name plan)) '("op" "value" "was" "by" "asked")))))
      (ok (equal (list id) (map 'list (lambda (draft) (gethash "draft" draft))
                                (gethash "drafts" (draft-do service "token-codex" "list"
                                                                                 "state" "ready"))))))))

(deftest a-draft-is-accepted-over-http
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (write-in-draft service "token-win" id "collab/tasks" "(\"c\")")
      (write-in-draft service "token-win" id "best" "\"long\"")
      (let ((content (draft-do service "token-codex" "accept" "draft" id
                                                     "seen" (seen-over-http service "token-codex" id))))
        (ok (equal '("accepted" "codex") (list (gethash "state" content) (gethash "decidedBy" content))))
        (ok (equal '("best" "collab/tasks") (sort (json-keys content "changes") #'string<))))
      (ok (equal '("a" "b" "c") (space:space-read s "owner" :collab/tasks)))
      (ok (equal "codex" (space:section-author s :best)))
      (settle s)
      (testing "it is decided"
        (dolist (call '(("write" "key" "best" "value" "\"z\"") ("read" "key" "best")
                        ("draft" "do" "accept" "seen" "1-1") ("draft" "do" "refresh") ("draft" "do" "close")))
          (let ((text (apply #'refused-over-http s service "token-codex" "op" (first call) "draft" id
                             (rest call))))
            (ok (and text (search "not open" text)) (format nil "~s" call))))
        (ok (equal "accepted" (gethash "state" (draft-do service "token-win" "show" "draft" id))))))))

(deftest an-ask-of-the-policy-is-put-when-a-draft-is-accepted
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (write-in-draft service "token-win" id "plan" "\"ours\"")
      (let* ((seen (seen-over-http service "token-codex" id))
             (agent (in-thread (lambda ()
                                 (gethash "state" (draft-do service "token-codex" "accept"
                                                                                   "draft" id "seen" seen)))))
             (approval (wait-for
                        (lambda ()
                          (let ((open (gethash "approvals" (call-over-http service "token-owner"
                                                                           "op" "approvals"))))
                            (and (plusp (length open)) (aref open 0)))))))
        (ok (equal '("codex" "plan") (list (gethash "member" approval) (gethash "resource" approval))))
        (ok (equal "as it was" (space:space-read s "owner" :plan)))
        (call-over-http service "token-owner" "op" "answer" "id" (gethash "id" approval)
                                              "answer" "approve")
        (ok (equal "accepted" (funcall agent)))
        (ok (equal "ours" (space:space-read s "owner" :plan)))))))

(deftest a-draft-goes-back-and-is-turned-down-over-http
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win"))
          (on-the-board (on-the-board s)))
      (write-in-draft service "token-win" id "best" "\"long\"")
      (draft-do service "token-win" "ready" "draft" id "note" "Better.")
      (ok (refused-over-http s service "token-codex" "op" "draft" "do" "reject" "draft" id)
          "without a reason")
      (ok (refused-over-http s service "token-codex" "op" "draft" "do" "return" "draft" id))
      (ok (refused-over-http s service "token-win" "op" "draft" "do" "return" "draft" id "reason" "x")
          "its own")
      (let ((content (draft-do service "token-codex" "return" "draft" id "reason" "Say why.")))
        (ok (equal "open" (gethash "state" content)))
        (ok (search "Say why." (json-protocol:encode (gethash "askedFor" content)))))
      (ok (search "Say why." (told-over-http service "token-win" "op" "draft" "do" "show" "draft" id)))
      (let ((content (draft-do service "token-codex" "reject" "draft" id "reason" "No.")))
        (ok (equal '("rejected" "No." "codex")
                   (list (gethash "state" content) (gethash "reason" content)
                         (gethash "decidedBy" content))))
        (ok (equal "\"long\"" (gethash "value" (aref (gethash "changes" content) 0)))))
      (ok (equal on-the-board (on-the-board s))))))

(deftest a-draft-is-brought-up-to-date-over-http
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (write-in-draft service "token-win" id "plan" "\"mine\"")
      (write-in-draft service "token-win" id "s5f/limit" "20")
      (space:space-write s "owner" :plan "theirs")
      (space:space-write s "owner" :s5f/limit 30)
      (let ((before (seen-over-http service "token-win" id)))
        (flet ((refresh (&rest choices)
                 (apply #'draft-do service "token-win" "refresh" "draft" id
                        (and choices (list "choices" (apply #'mcp:json-object choices))))))
          (testing "a choice that is missing: nothing is done, not the ones that were made either"
            (dolist (choices (list '() (list "plan" (mcp:json-object "value" "\"both\""))
                                   (list "s5f/limit" (mcp:json-object "value" "25"))))
              (multiple-value-bind (content error-p) (apply #'refresh choices)
                (ok error-p)
                (let ((conflict (gethash "conflict" content)))
                  (ok (member (gethash "key" conflict) '("plan" "s5f/limit") :test #'equal))
                  (ok (equal "owner" (gethash "by" conflict)))
                  (ok (gethash "draftValue" conflict))
                  (ok (gethash "spaceValue" conflict))))
              (ok (equal before (seen-over-http service "token-win" id)))))
          (testing "a choice that is none"
            (dolist (choice (list "mine" 1 (mcp:json-object "value" "(") (mcp:json-object)))
              (ok (nth-value 1 (refresh "plan" choice "s5f/limit" "space"))))
            (ok (equal before (seen-over-http service "token-win" id))))
          (let ((content (refresh "plan" (mcp:json-object "value" "\"both\"") "s5f/limit" "space"
                                  "best" "draft")))
            (ok (equal '("plan") (json-keys content "changes")))
            (ok (equalp #() (gethash "behind" content)))
            (ok (equalp #("best") (gethash "unused" content)) "a choice nobody asked for")
            (ok (not (equal before (gethash "seen" content)))))))
      (ok (equal "both" (space:space-read (space:draft-space s id) "owner" :plan)))
      (ok (equal "theirs" (space:space-read s "owner" :plan)))
      (ok (null (nth-value 1 (draft-do service "token-owner" "accept" "draft" id
                                                             "seen" (seen-over-http service "token-owner" id)))))
      (ok (equal "both" (space:space-read s "owner" :plan))))))

(deftest a-draft-is-thrown-away-over-http
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (ok (eq t (gethash "ok" (draft-do service "token-win" "close" "draft" id))))
      (ok (null (space:space-drafts s)))
      (ok (equal (told-over-http service "token-win" "op" "draft" "do" "show" "draft" id)
                 (substitute (digit-char id) #\7
                             (told-over-http service "token-win" "op" "draft" "do" "show" "draft" 7)))))))

(deftest a-draft-is-a-remote-board
  (with-draft-service (s service)
    (let ((id (open-over-http service "token-win")))
      (call-with-http-client
       (lambda ()
         (let ((board (blackboard-wire/mcp:make-remote-blackboard
                       (connect service "token-win")
                       :tool-name "space"
                       :arguments (list "space" (space:space-name s) "draft" id))))
           (bb:write-section board :best "from afar")
           (ok (equal "from afar" (bb:read-section board :best))))))
      (ok (equal "from afar" (space:space-read (space:draft-space s id) "owner" :best)))
      (ok (not (bb:section-bound-p (space:space-board s) :best))))))
