;;;; A space served over HTTP: a person and an agent, each a client of its own.
;;;; README.md says how to run it and what to look for.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (dolist (system '("demiurge/serve" "event-backend-libuv" "http-backend-async"
                    "json-backend-jzon" "toml-backend-tomlet" "sql-backend-sqlite3"
                    "crypto-backend-ironclad"))
    (asdf:load-system system)))

(defpackage #:demiurge/serve/demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:serve #:demiurge/serve)
                    (#:mcp #:mcp-protocol)
                    (#:bb #:blackboard-protocol)
                    (#:bt2 #:bordeaux-threads-2)
                    (#:llm #:llm-protocol)
                    (#:agent #:ai-agent-protocol))
  (:export #:run))

(in-package #:demiurge/serve/demo)

(defparameter *source* (merge-pathnames "cl-stack/" (or *load-truename* *default-pathname-defaults*))
  "The space directory of the demo. It is copied, never opened.")

(defparameter *tokens* '(("owner-token" . "owner") ("agent-token" . "claude-win"))
  "Who a bearer token stands for. A real one is long and random.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun without-times (text)
  "TEXT without the members of a JSON object that differ from run to run."
  (dolist (name '("time" "askedAt" "deadline") text)
    (loop for start = (search (format nil ",\"~a\":" name) text)
          while start
          do (setf text (concatenate 'string (subseq text 0 start)
                                     (subseq text (position-if (lambda (c) (find c ",}"))
                                                               text :start (1+ start))))))))

;;; Clients

(defvar *service* nil
  "The running server. Set and never bound: the agent's calls are made in threads.")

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
                       :headers `(("Authorization" . ,(format nil "Bearer ~a" token)))
                       :probe t))))
      (event-protocol:close-event-loop backend loop))))

(defun call (token &rest arguments)
  "Call the tool space and return its structured content."
  (call-with-client token
                    (lambda (client)
                      (gethash "structuredContent"
                               (mcp:call-tool client "space"
                                              (apply #'mcp:json-object arguments))))))

(defun show (who arguments content)
  (say "~a ~a" (format nil "~10a" who) (without-times (json-protocol:encode
                                                       (apply #'mcp:json-object arguments))))
  (format t "~&~13@t=> ~a~%" (without-times (json-protocol:encode content))))

(defun owner (&rest arguments)
  (show "owner" arguments (apply #'call "owner-token" arguments)))

(defun claude-win (&rest arguments)
  (show "claude-win" arguments (apply #'call "agent-token" arguments)))

(defun in-background (&rest arguments)
  "The agent's call in a thread. Returns a function that waits for the answer and
prints it."
  (say "~10a ~a   ...waits" "claude-win"
       (json-protocol:encode (apply #'mcp:json-object arguments)))
  (let ((thread (bt2:make-thread (lambda () (apply #'call "agent-token" arguments)))))
    (lambda ()
      (let ((content (bt2:join-thread thread)))
        (say "~10a   the answer to its call:" "claude-win")
        (format t "~&~13@t=> ~a~%" (without-times (json-protocol:encode content)))))))

(defun next-approval ()
  "The number of the open approval, once there is one."
  (loop repeat 500
        for open = (gethash "approvals" (call "owner-token" "op" "approvals"))
        when (plusp (length open))
          return (gethash "id" (aref open 0))
        do (sleep 1/50)
        finally (error "Nobody asked.")))

;;; The librarian expert: a scripted model

(defun make-librarian ()
  (demiurge:make-expert-domain
   :name "librarian"
   :ks-set (list (demiurge:make-agent-ks
                  :name 'librarian
                  :agent (agent:make-ai-agent
                          :name "librarian"
                          :backend (llm:make-mock-llm-backend
                                    :handler (lambda (backend turns &key &allow-other-keys)
                                               (declare (ignore backend turns))
                                               (llm:make-llm-response
                                                :parts (list (llm:make-llm-text-part
                                                              :text "SERVE-SPACES is in demiurge/serve."))))))))))

;;; The work

(defun sections ()
  (heading 1 "Two members on one board")
  (owner "op" "write" "key" "plan" "value" "\"Ship slice S2.\"")
  (claude-win "op" "read" "key" "plan")
  (owner "op" "write" "key" "collab/tasks" "value" "(\"review\")")
  (claude-win "op" "write" "key" "collab/tasks" "value" "(\"write the demo\")")
  (owner "op" "history" "key" "collab/tasks"))

(defun refusals ()
  (heading 2 "What the gate refuses, and that a request cannot name its member")
  (claude-win "op" "write" "key" "plan" "value" "\"Rewrite everything.\"")
  (claude-win "op" "write" "key" "plan" "value" "\"Rewrite everything.\"" "member" "owner")
  (claude-win "op" "read" "key" "accounts")
  (claude-win "op" "list" "space" "cl-stack")
  (owner "op" "list" "space" "cl-stack"))

(defun approvals ()
  (heading 3 "A release needs a person: the agent's call waits")
  (let ((answer (in-background "op" "write" "key" "release" "value" "\"0.7.0\""))
        (id (next-approval)))
    (owner "op" "approvals")
    (claude-win "op" "answer" "id" id "answer" "approve")
    (claude-win "op" "write" "key" (format nil "approval/~d" id)
                "value" "(:state :approved :answered-by \"owner\")")
    (owner "op" "answer" "id" id "answer" "approve")
    (funcall answer))
  (heading 4 "Another value is another request: the person says no")
  (let ((answer (in-background "op" "write" "key" "release" "value" "\"0.8.0\"")))
    (owner "op" "answer" "id" (next-approval) "answer" "deny" "note" "One release a day.")
    (funcall answer))
  (heading 5 "Nobody answers: refused at the deadline")
  (claude-win "op" "write" "key" "release" "value" "\"0.9.0\"")
  (owner "op" "read" "key" "release"))

(defun forks ()
  (heading 6 "A workspace: nothing is on the board until it is merged")
  (let ((workspace (gethash "workspace" (call "agent-token" "op" "fork"))))
    (flet ((agent (&rest arguments)
             (show "claude-win" (append arguments (list "workspace" "<its workspace>"))
                   (apply #'call "agent-token" (append arguments (list "workspace" workspace))))))
      (agent "op" "write" "key" "collab/tasks" "value" "(\"try another order\")")
      (owner "op" "read" "key" "collab/tasks")
      (agent "op" "merge" "strategy" "union")
      (owner "op" "read" "key" "collab/tasks"))))

(defun expert-and-board ()
  (heading 7 "Ask an expert; its answer is a section too")
  (claude-win "op" "ask" "expert" "librarian" "prompt" "Where is SERVE-SPACES?")
  (heading 8 "The same space as a board in the agent's own image")
  (call-with-client
   "agent-token"
   (lambda (client)
     (let ((board (blackboard-wire/mcp:make-remote-blackboard
                   client :tool-name "space" :arguments '("space" "cl-stack"))))
       (say "(bb:list-sections board)~%             => ~(~s~)" (bb:list-sections board))
       (say "(bb:read-section board :result)~%             => ~s" (bb:read-section board :result))
       (say "(bb:write-section board :plan \"Mine now.\")")
       (handler-case (bb:write-section board :plan "Mine now.")
         (bb:section-write-refused (condition)
           (say "          => ~(~a~)" (type-of condition)))))))
  (heading 9 "The sections are MCP resources")
  (call-with-client
   "agent-token"
   (lambda (client)
     (dolist (resource (mcp:list-resources client))
       (say "~a" (mcp:mcp-resource-uri resource))))))

(defun open-server (s)
  (heading 10 "Without tokens a space is served on loopback only")
  (say "(serve:serve-spaces s :host \"0.0.0.0\")")
  (handler-case (serve:serve-spaces s :host "0.0.0.0" :port 0)
    (serve:serve-error (condition)
      (say "          => ~(~a~): ~a" (type-of condition) condition))))

;;; The space directory

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-serve-space-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (log-protocol:set-level :error)
  (space:register-section-schema "task-list" '(list string))
  (demiurge:register-expert (make-librarian))
  (let* ((root (copy-space-directory))
         (s (space:open-space (space:load-space root))))
    (unwind-protect
         (progn
           ;; three seconds to answer, so that the demo is short
           (setf *service* (serve:serve-spaces s :port 0 :tokens *tokens* :approval-timeout 3))
           (say "Space ~a at http://127.0.0.1:<port>/mcp, two tokens: owner and claude-win"
                (space:space-name s))
           (space:space-write s "owner" :accounts "not for agents")
           (sections)
           (refusals)
           (approvals)
           (forks)
           (expert-and-board)
           (open-server s))
      (when *service* (serve:stop-serving-spaces *service*))
      (space:close-space s)
      (demiurge:unregister-expert "librarian")
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
