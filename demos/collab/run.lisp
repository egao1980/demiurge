;;;; Two lanes use the tool collab of a space, a person watches the sections.
;;;; README.md says how to run it.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (dolist (system '("demiurge/collab" "collab-mcp" "collab-backend-sql"
                    "event-backend-libuv" "http-backend-async" "json-backend-jzon"
                    "toml-backend-tomlet" "sql-backend-sqlite3" "crypto-backend-ironclad"))
    (asdf:load-system system)))

(defpackage #:demiurge/collab/demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:serve #:demiurge/serve)
                    (#:collab #:demiurge/collab)
                    (#:sql #:collab-backend-sql)
                    (#:mcp #:mcp-protocol)
                    (#:json #:json-protocol)
                    (#:bt2 #:bordeaux-threads-2))
  (:export #:run))

(in-package #:demiurge/collab/demo)

(defparameter *source* (merge-pathnames "lanes/" (or *load-truename* *default-pathname-defaults*))
  "The space directory of the demo. It is copied, never opened.")

(defparameter *tokens*
  '(("demo-owner" . "owner") ("demo-mac" . "claude-mac") ("demo-win" . "claude-win"))
  "Who a bearer token stands for. A real one is long and random.")

(defvar *root* nil "The temporary directory of this run.")
(defvar *service* nil "The running server. Set and never bound: one call is made in a thread.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

;;; A lane: the command line of collab-mcp

(defun collab-call (token arguments)
  "Run `collab-mcp call` with ARGUMENTS. Returns its output as JSON data, and its
exit status."
  (let* ((file (merge-pathnames (format nil "~a.token" token) *root*))
         (status nil)
         (output (progn
                   (with-open-file (out file :direction :output :if-exists :supersede)
                     (format out "~a me~%" token))
                   (with-output-to-string (*standard-output*)
                     (let ((*error-output* (make-broadcast-stream)))
                       (setf status
                             (collab-mcp:main
                              (list* "call" (first arguments)
                                     "--url" (serve:space-service-url *service*)
                                     "--token-file" (uiop:native-namestring file)
                                     (rest arguments)))))))))
    (values (and (plusp (length output)) (json:decode output)) status)))

(defun show-call (who token arguments)
  "Print the command and how it ended: an error with its message, else ok."
  (say "~a$ collab-mcp call ~{~a~^ ~}" who
       (mapcar (lambda (argument)
                 (if (find #\Space argument) (format nil "'~a'" argument) argument))
               arguments))
  (multiple-value-bind (answer status) (collab-call token arguments)
    (let ((message (and (plusp status) answer (gethash "message" answer))))
      (say "  => exit ~d~@[ ~a~]~@[: ~a~]" status
           (and (plusp status) answer (gethash "error" answer))
           (and message (first (uiop:split-string message :separator '(#\Newline))))))
    answer))

(defun mac (&rest arguments)
  (show-call "mac" "demo-mac" arguments))

(defun win (&rest arguments)
  (show-call "win" "demo-win" arguments))

;;; The person: the tool space

(defun call-with-http (function)
  (let* ((backend (event-backend-libuv:make-libuv-backend))
         (http-backend-async:*event-backend-maker* (lambda () backend))
         (event-protocol:*event-backend* backend)
         (loop (event-protocol:make-event-loop backend)))
    (unwind-protect
         (event-protocol:with-event-loop-var (loop)
           (let ((http-protocol:*http-backend* (http-backend-async:make-async-backend)))
             (funcall function)))
      (event-protocol:close-event-loop backend loop))))

(defun owner-call (&rest arguments)
  (call-with-http
   (lambda ()
     (let ((client (mcp:mcp-connect
                    :backend (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
                    :url (serve:space-service-url *service*)
                    :headers '(("Authorization" . "Bearer demo-owner"))
                    :probe t)))
       (gethash "structuredContent"
                (mcp:call-tool client "space" (apply #'mcp:json-object arguments)))))))

(defun section (key)
  "The entries of a section, which the tool gives as the text of an S-expression.
NIL when nothing was written to it yet."
  (let ((text (gethash "value" (owner-call "op" "read" "key" key)))
        (*read-eval* nil))
    (and text (values (read-from-string text)))))

(defun owner-view ()
  "What the owner sees: one line per record."
  (flet ((rows (title key control &rest fields)
           (say "| ~a" title)
           (dolist (entry (or (section key) '(nil)))
             (if entry
                 (say "|   ~?" control (mapcar (lambda (field) (getf entry field)) fields))
                 (say "|   -")))))
    (rows "lanes" "collab/lanes" "~a on ~a, ~a: ~a" :lane :host :repo :item)
    (rows "reserved" "collab/reservations" "~a ~a by ~a" :repo :version :lane)
    (rows "messages" "collab/board" "#~a ~(~a~) from ~a: ~a" :cursor :kind :author :text)
    (rows "tasks" "collab/tasks" "#~a ~(~a~), asked by ~a, taken by ~a: ~a"
          :id :state :asker :taker :what)))

;;; The work

(defun base-url ()
  (let ((url (serve:space-service-url *service*)))
    (subseq url 0 (search "/mcp" url))))

(defun body-text (response)
  (let ((body (http-protocol:response-body response)))
    (if (stringp body) body (encoding-protocol:decode-octets body :encoding :utf-8))))

(defun two-lanes ()
  (heading 1 "Two lanes say what they work on")
  (let ((health (call-with-http
                 (lambda () (body-text (http:get (format nil "~a/health" (base-url))))))))
    (say "GET /health => ~a <version>" (subseq health 0 (position #\Space health))))
  (mac "announce" "lane=parser" "host=mac" "repo=json-lib" "item=number parsing")
  (win "announce" "lane=writer" "host=win" "repo=json-lib" "item=pretty printer")
  (mac "reserve" "repo=json-lib" "version=1.4.0" "lane=parser")
  (heading 2 "The owner sees the same records")
  (owner-view))

(defun version-held ()
  (heading 3 "A version that is taken")
  (win "reserve" "repo=json-lib" "version=1.4.0" "lane=writer")
  (win "reserve" "repo=json-lib" "version=1.5.0" "lane=writer"))

(defun bare-unread (host)
  "One tools/call without initialize, as a shell script sends it with curl."
  (let* ((request (mcp:json-object
                   "jsonrpc" "2.0" "id" 1 "method" "tools/call"
                   "params" (mcp:json-object
                             "name" "collab"
                             "arguments" (mcp:json-object "op" "unread" "host" host))))
         (body (call-with-http
                (lambda ()
                  (body-text
                   (http:post (serve:space-service-url *service*)
                              :headers '(("content-type" . "application/json")
                                         ("accept" . "application/json, text/event-stream")
                                         ("authorization" . "Bearer demo-win"))
                              :content (json:encode request))))))
         ;; the answer is JSON in one event of an event stream
         (answer (json:decode (subseq body (position #\{ body))))
         (content (gethash "content" (gethash "result" answer))))
    (string-right-trim '(#\Newline) (gethash "text" (elt content 0)))))

(defun question ()
  (heading 4 "A question and its answer")
  (mac "post" "author=parser" "topic=lane:writer" "kind=question"
       "text=Does the printer write 1e3 or 1000?")
  (say "curl, for the prompt of win: ~a" (bare-unread "win"))
  (win "post" "author=writer" "reply-to:=1" "text=1000, up to ten digits."))

(defun task ()
  (heading 5 "A task for the other machine")
  (mac "task-post" "asker=parser" "what=Run the tests on Windows")
  (win "task-take" "lane=writer" "host=win" "id:=1")
  (win "task-result" "lane=writer" "id:=1" "outcome=pass" "log=212 tests")
  (owner-view))

(defun next-approval ()
  "The number of the open approval, once there is one."
  (loop repeat 100
        for open = (gethash "approvals" (owner-call "op" "approvals"))
        when (plusp (length open)) return (gethash "id" (elt open 0))
        do (sleep 1/20)
        finally (error "No approval was asked for.")))

(defun refusals ()
  (heading 6 "What the rules of the space refuse")
  (win "delete-reservation" "repo=json-lib" "version=1.4.0")
  (say "An agent deletes a message: a person decides. The owner says no.")
  (let ((owner (bt2:make-thread
                (lambda ()
                  (owner-call "op" "answer" "id" (next-approval) "answer" "deny"
                              "note" "Questions stay.")))))
    (win "delete-message" "cursor:=1")
    (bt2:join-thread owner))
  (say "The owner writes the section by hand:")
  (let ((answer (owner-call "op" "write" "key" "collab/board" "value" "()")))
    (say "  => ~a" (if (gethash "refused" answer)
                       (find-if (lambda (line) (search "Deciding rule" line))
                                (uiop:split-string (gethash "reason" answer)
                                                   :separator '(#\Newline)))
                       "written"))))

;;; The instance

(defun call-with-instance (function)
  "Open the space and the store in *ROOT*, serve them, call FUNCTION."
  (let ((s (space:open-space (space:load-space *root*)))
        (store (sql:make-sql-store
                :database-name (uiop:native-namestring (merge-pathnames "collab.sqlite" *root*)))))
    (unwind-protect
         (let ((mount (collab:mount-collab s store)))
           (setf *service* (serve:serve-spaces s :port 0 :tokens *tokens* :approval-timeout 10
                                                 :tools (list (collab:collab-tool mount))))
           (funcall function))
      (when *service*
        (serve:stop-serving-spaces *service*)
        (setf *service* nil))
      (space:close-space s)
      (sql:close-store store))))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-collab-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (log-protocol:set-level :error)
  (setf *root* (copy-space-directory))
  (unwind-protect
       (progn
         (say "Space lanes at http://127.0.0.1:<port>/mcp, tools space and collab")
         (call-with-instance (lambda ()
                               (two-lanes)
                               (version-held)
                               (question)
                               (task)
                               (refusals)))
         (heading 7 "After a restart")
         (call-with-instance #'owner-view))
    (uiop:delete-directory-tree *root* :validate t :if-does-not-exist :ignore))
  (format t "~&~%Done.~%"))

(run)
