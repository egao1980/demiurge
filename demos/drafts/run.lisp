;;;; Drafts over the MCP tool `space`: two agents each work in a copy of a board, somebody
;;;; else accepts one, as one update. No real model. See README.md.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (dolist (system '("demiurge/serve" "event-backend-libuv" "http-backend-async"
                    "json-backend-jzon" "toml-backend-tomlet" "sql-backend-sqlite3"
                    "crypto-backend-ironclad"))
    (asdf:load-system system)))

(defpackage #:demiurge/serve/drafts-demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:serve #:demiurge/serve)
                    (#:mcp #:mcp-protocol)
                    (#:llm #:llm-protocol)
                    (#:agent #:ai-agent-protocol)
                    (#:bb #:blackboard-protocol))
  (:export #:run))

(in-package #:demiurge/serve/drafts-demo)

(defparameter *source* (merge-pathnames "builds/" (or *load-truename* *default-pathname-defaults*))
  "The space directory of the demo. It is copied, never opened.")

(defparameter *tokens* '(("demo-owner" . "owner") ("demo-claude" . "claude-win")
                         ("demo-codex" . "codex") ("demo-visitor" . "visitor"))
  "Who a bearer token stands for. A real one is long and random.")

(defvar *space* nil "The open space. The expert announcer calls its tool.")
(defvar *service* nil "The running server.")
(defvar *posted* '() "What was posted to the chat, newest first.")

(defvar *asked* 0 "How often the model of the expert advisor was asked.")

(defvar *chat-down-p* nil "Does a post fail?")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun without-times (value)
  "VALUE, decoded JSON, without the members of its objects that differ from run to run."
  (cond ((hash-table-p value)
         (let ((shown (make-hash-table :test 'equal)))
           (maphash (lambda (name member)
                      (unless (member name '("at" "openedAt" "decidedAt") :test #'equal)
                        (setf (gethash name shown) (without-times member))))
                    value)
           shown))
        ((and (vectorp value) (not (stringp value))) (map 'vector #'without-times value))
        (t value)))

;;; Clients

(defun call-with-client (token function)
  "Call FUNCTION with an MCP client whose bearer token is TOKEN."
  (let* ((backend (event-backend-libuv:make-libuv-backend))
         (http-backend-async:*event-backend-maker* (lambda () backend))
         (event-protocol:*event-backend* backend)
         (loop (event-protocol:make-event-loop backend)))
    (unwind-protect
         (event-protocol:with-event-loop-var (loop)
           (let ((http-protocol:*http-backend* (http-backend-async:make-async-backend)))
             (funcall function
                      (mcp:mcp-connect
                       :backend (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
                       :url (serve:space-service-url *service*)
                       :headers (and token
                                     `(("Authorization" . ,(format nil "Bearer ~a" token))))
                       :probe t))))
      (event-protocol:close-event-loop backend loop))))

(defun call (token &rest arguments)
  "Call the tool space and return its structured content."
  (call-with-client token
                    (lambda (client)
                      (gethash "structuredContent"
                               (mcp:call-tool client "space"
                                              (apply #'mcp:json-object arguments))))))

(defun show (who token &rest arguments)
  "Make the call, print it and its answer, and return that."
  (let ((content (apply #'call token arguments)))
    (say "~10a ~a" who (json-protocol:encode (apply #'mcp:json-object arguments)))
    (format t "~&~13@t=> ~a~%" (json-protocol:encode (without-times content)))
    content))

(defun owner (&rest arguments) (apply #'show "owner" "demo-owner" arguments))
(defun claude-win (&rest arguments) (apply #'show "claude-win" "demo-claude" arguments))
(defun codex (&rest arguments) (apply #'show "codex" "demo-codex" arguments))
(defun visitor (&rest arguments) (apply #'show "visitor" "demo-visitor" arguments))

(defun settle ()
  "Wait for the experts of the space."
  (bb:wait-until-idle (space:space-board *space*)))

;;; The experts and the checker: plain functions

(defun announce (note)
  "Post NOTE to the chat, and say whether that was done."
  (handler-case
      (space:space-call-tool *space* "announcer" "chat/post" (list :text note)
                             (lambda (request-id)
                               (declare (ignore request-id))
                               (when *chat-down-p*
                                 (error "the chat is down"))
                               (push note *posted*)
                               "sent")
                             :effects '(:writes :network))
    (space:space-forbidden () "not posted")
    (error () "failed")))

(defun affordable (plan paid-for)
  (or (<= (length plan) paid-for)
      (values nil (format nil "accounts pay for ~d builds" paid-for))))

(defun make-advisor ()
  "An expert-domain whose agent answers the section question, with a scripted model."
  (demiurge:make-expert-domain
   :name "drafts-advisor"
   :ks-set (list (demiurge:make-agent-ks
                  :name 'advisor :prompt-key :question :watch '(:question) :result-key :answer
                  :agent (agent:make-ai-agent
                          :name "advisor"
                          :backend (llm:make-mock-llm-backend
                                    :handler (lambda (backend turns &key &allow-other-keys)
                                               (declare (ignore backend turns))
                                               (incf *asked*)
                                               (llm:make-llm-response
                                                :parts (list (llm:make-llm-text-part
                                                              :text "Windows: most crashes come from there."))
                                                :usage (llm:make-llm-usage :input-tokens 120
                                                                           :output-tokens 9)))))))))

;;; The work

(defun side-by-side ()
  (heading 1 "Two drafts of one space, side by side")
  (claude-win "op" "draft" "do" "open" "title" "Build on Windows and ARM too")
  (claude-win "op" "write" "draft" 1 "key" "plan"
              "value" "(\"linux\" \"mac\" \"windows\" \"arm\")")
  (codex "op" "draft" "do" "open" "title" "Save a build")
  (codex "op" "write" "draft" 2 "key" "plan" "value" "(\"linux\")")
  (say "The owner compares; load is what the expert counter makes of each plan:")
  (flet ((value (key &rest draft)
           (gethash "value" (apply #'call "demo-owner" "op" "read" "key" key draft))))
    (say "  ~5a ~20a ~34a ~a" "" "space" "draft 1" "draft 2")
    (dolist (key '("plan" "load"))
      (say "  ~5a ~20a ~34a ~a" key (value key) (value key "draft" 1) (value key "draft" 2)))))

(defun refused-effect ()
  (heading 2 "An effect does not happen in a draft")
  (claude-win "op" "write" "draft" 1 "key" "note" "value" "\"Four builds from Monday.\"")
  (say "The expert announcer posts each note to the chat. In the draft it was refused:")
  (claude-win "op" "read" "draft" 1 "key" "announced")
  (say "Posted: ~d. Who looks at the draft sees what it wanted to do:" (length *posted*))
  (claude-win "op" "draft" "do" "ready" "draft" 1 "note" "Four builds, and the team is told.")
  (owner "op" "draft" "do" "show" "draft" 1))

(defun refusals ()
  (heading 3 "What is refused")
  (let ((seen (gethash "seen" (call "demo-claude" "op" "draft" "do" "show" "draft" 1))))
    (say "Its own draft:")
    (claude-win "op" "draft" "do" "accept" "draft" 1 "seen" seen)
    (say "Without a look, and after another write:")
    (codex "op" "draft" "do" "accept" "draft" 1)
    (claude-win "op" "write" "draft" 1 "key" "plan" "value" "(\"linux\" \"mac\" \"windows\")")
    (codex "op" "draft" "do" "accept" "draft" 1 "seen" seen))
  (say "A checker, which read what the agent may not read:")
  (claude-win "op" "write" "draft" 1 "key" "plan"
              "value" "(\"linux\" \"mac\" \"windows\" \"arm\" \"bsd\")")
  (say "Who may read no draft is told the same of draft 1 and of one that never was:")
  (visitor "op" "draft" "do" "show" "draft" 1)
  (visitor "op" "draft" "do" "show" "draft" 9)
  (say "An op without drafts does not do it in the space instead:")
  (claude-win "op" "watch" "draft" 1 "timeout" 0))

(defun accepted ()
  (heading 4 "Somebody else looks at it and accepts it: one update")
  (let ((seen (gethash "seen" (codex "op" "draft" "do" "show" "draft" 1))))
    (codex "op" "draft" "do" "accept" "draft" 1 "seen" seen))
  (settle)
  (let ((events (map 'list (lambda (event) (list (gethash "key" event) (gethash "event" event)))
                     (gethash "events" (call "demo-owner" "op" "history" "keys" #("plan" "note")
                                                          "limit" 2)))))
    (say "plan and note have the same event in the history: ~:[no~;yes~]"
         (eql (second (first events)) (second (second events)))))
  (owner "op" "read" "key" "plan")
  (say "The intended call was not run. The announcer of the space saw the new note and made")
  (say "its own, at the gate: ~s" *posted*))

(defun moved ()
  (heading 5 "The space moved under the other draft")
  (let ((seen (gethash "seen" (call "demo-owner" "op" "draft" "do" "show" "draft" 2))))
    (owner "op" "draft" "do" "accept" "draft" 2 "seen" seen))
  (codex "op" "draft" "do" "refresh" "draft" 2)
  (codex "op" "draft" "do" "refresh" "draft" 2
         "choices" (mcp:json-object "plan" (mcp:json-object "value" "(\"linux\" \"windows\")")))
  (say "The announcer looked at the note of the space here too, and its call was refused. It is not")
  (say "under intended: draft 2 did not change the note, and the space has made the call."))

(defun turned-down ()
  (heading 6 "Sent back, and turned down")
  (codex "op" "draft" "do" "ready" "draft" 2 "note" "One build less.")
  (owner "op" "draft" "do" "return" "draft" 2 "reason" "Who tests on the Mac then?")
  (codex "op" "draft" "do" "ready" "draft" 2 "note" "One build less. Nobody tests on the Mac.")
  (owner "op" "draft" "do" "reject" "draft" 2 "reason" "We need the Mac.")
  (claude-win "op" "draft" "do" "list")
  (owner "op" "read" "key" "plan"))

(defun joined ()
  (heading 7 "Somebody adds to the same list meanwhile")
  (say "A merge rule joins wishes, so the draft is not behind. But codex was not shown that list:")
  (owner "op" "write" "key" "wishes" "value" "(\"faster\")")
  (let ((id (gethash "draft" (claude-win "op" "draft" "do" "open" "title" "A wish"))))
    (claude-win "op" "write" "draft" id "key" "wishes" "value" "(\"signed\")")
    (let ((seen (gethash "seen" (codex "op" "draft" "do" "show" "draft" id))))
      (owner "op" "write" "key" "wishes" "value" "(\"smaller\")")
      (codex "op" "draft" "do" "accept" "draft" id "seen" seen)
      (say "A client that sends only the number of the draft is told what to send:")
      (codex "op" "draft" "do" "accept" "draft" id
             "seen" (parse-integer seen :junk-allowed t)))
    (say "Looked at again, and accepted:")
    (let ((seen (gethash "seen" (codex "op" "draft" "do" "show" "draft" id))))
      (codex "op" "draft" "do" "accept" "draft" id "seen" seen)))
  (owner "op" "read" "key" "wishes"))

(defun expert-asked ()
  (heading 8 "An expert that asks a model, in a draft only")
  (say "It costs, so a rule says who may name one. Who may not learns no name from it:")
  (claude-win "op" "draft" "do" "open" "title" "Which build next?" "experts" '("advisor"))
  (claude-win "op" "draft" "do" "open" "title" "Which build next?" "experts" '("wizard"))
  (say "codex may:")
  (let ((id (gethash "draft" (codex "op" "draft" "do" "open" "title" "Which build next?"
                                    "experts" '("advisor")))))
    (codex "op" "ask" "draft" id "expert" "advisor" "prompt" "Which build next?")
    (say "The space has neither the question nor the answer:")
    (owner "op" "read" "key" "answer")
    (say "A refresh says whom it may ask. Nothing the advisor answers has changed, so it does not:")
    (codex "op" "draft" "do" "refresh" "draft" id)
    (say "The answer is a section like others: who may not write it does not accept it.")
    (claude-win "op" "draft" "do" "accept" "draft" id
                "seen" (gethash "seen" (call "demo-claude" "op" "draft" "do" "show" "draft" id)))
    (owner "op" "draft" "do" "accept" "draft" id
           "seen" (gethash "seen" (call "demo-owner" "op" "draft" "do" "show" "draft" id))))
  (settle)
  (owner "op" "read" "key" "answer")
  (say "The advisor of the space was not asked again. Turns of the model: ~d" *asked*))

(defun not-because-of-it ()
  (heading 9 "A call that is not because of the draft")
  (say "The chat is down, so the space has not posted its note. In a draft the announcer tries too:")
  (setf *chat-down-p* t)
  (owner "op" "write" "key" "note" "value" "\"Windows is next.\"")
  (settle)
  (let ((id (gethash "draft" (claude-win "op" "draft" "do" "open" "title" "A wish more"))))
    (owner "op" "draft" "do" "show" "draft" id)
    (claude-win "op" "draft" "do" "close" "draft" id))
  (setf *chat-down-p* nil))

(defun in-lisp ()
  (heading 10 "A draft that is behind, in Lisp, with its restarts")
  (let* ((id (space:open-draft *space* "claude-win" :title "ARM after all"))
         (draft (space:draft-space *space* id)))
    (space:space-write draft "claude-win" :note "ARM from Tuesday.")
    (space:run-space draft)
    (space:space-write *space* "owner" :note "No builds on Sunday.")
    (settle)
    (flet ((seen ()
             (getf (space:draft-changes *space* "owner" id) :seen)))
      (say "(space:accept-draft s \"owner\" ~d :seen ...)" id)
      (handler-bind
          ((space:draft-conflict
             (lambda (condition)
               (say "          => ~(~a~) in ~a: ~s here, ~s in the space; restart use-draft"
                    (type-of condition) (space:draft-conflict-key condition)
                    (space:draft-conflict-value condition)
                    (space:draft-conflict-space-value condition))
               (invoke-restart (find-restart 'space:use-draft condition))))
           (space:draft-behind
             (lambda (condition)
               (say "          => ~(~a~): ~a" (type-of condition) condition)
               (say "             restarts: ~(~{~a~^, ~}~)"
                    (loop for name in '(space:refresh-draft space:abandon)
                          when (find-restart name condition)
                            collect name))
               (say "             restart refresh-draft")
               (invoke-restart (find-restart 'space:refresh-draft condition)))))
        (say "          => ~s: nothing was accepted, and it has to be looked at again"
             (space:accept-draft *space* "owner" id :seen (seen))))
      (say "(space:accept-draft s \"owner\" ~d :seen ...)" id)
      (say "          => ~s" (space:accept-draft *space* "owner" id :seen (seen)))
      (settle)
      (let ((entry (space:entry-justification *space* :note)))
        (say "note is by ~a, written by ~{~a~^, ~} in draft ~d"
             (space:section-author *space* :note) (getf entry :written-by) (getf entry :draft))))))

(defun without-tokens ()
  (heading 11 "On a wire without tokens nobody accepts")
  (serve:stop-serving-spaces *service*)
  (setf *service* (serve:serve-spaces *space* :port 0))
  (flet ((anybody (&rest arguments)
           (apply #'show "anybody" nil arguments)))
    (let ((id (gethash "draft" (anybody "op" "draft" "do" "open" "title" "Mine"))))
      (anybody "op" "write" "draft" id "key" "plan" "value" "()")
      (anybody "op" "draft" "do" "accept" "draft" id
               "seen" (gethash "seen" (call nil "op" "draft" "do" "show" "draft" id))))))

;;; The space directory

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-drafts-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (log-protocol:set-level :error)
  (space:register-section-schema "builds" '(list string))
  (space:register-expert-function "count-builds" 'length)
  (space:register-expert-function "announce" 'announce)
  (space:register-section-checker "affordable" 'affordable)
  (demiurge:register-expert (make-advisor))
  (let ((root (copy-space-directory)))
    (setf *posted* '()
          *asked* 0
          *space* (space:open-space (space:load-space root)))
    (unwind-protect
         (progn
           (space:space-write *space* "owner" :accounts 4)
           (space:space-write *space* "owner" :plan '("linux" "mac"))
           (setf *service* (serve:serve-spaces *space* :port 0 :tokens *tokens*))
           (settle)
           (say "Space ~a at http://127.0.0.1:<port>/mcp, a token for each member"
                (space:space-name *space*))
           (side-by-side)
           (refused-effect)
           (refusals)
           (accepted)
           (moved)
           (turned-down)
           (joined)
           (expert-asked)
           (not-because-of-it)
           (in-lisp)
           (without-tokens))
      (when *service* (serve:stop-serving-spaces *service*))
      (space:close-space *space*)
      (setf *service* nil
            *space* nil)
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
