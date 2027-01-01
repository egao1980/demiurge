;;;; The records of an old collab server move into a space, a server of its own
;;;; process serves them, is killed in the middle of work, and goes on. README.md.
;;;;
;;;;   cl-repo ros run --load demos/collab-server/run.lisp --quit

;;; Compiler and load messages are not part of the transcript.
(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream))
      (*trace-output* (make-broadcast-stream))
      (*compile-verbose* nil)
      (*load-verbose* nil))
  (handler-bind ((warning #'muffle-warning))
    (asdf:load-system "demiurge/collab-server")))

(defpackage #:demiurge/collab-server/demo
  (:use #:cl)
  (:local-nicknames (#:bb #:blackboard-protocol)
                    (#:bt2 #:bordeaux-threads-2)
                    (#:c #:collab-protocol)
                    (#:json #:json-protocol)
                    (#:server #:demiurge/collab-server)
                    (#:space #:demiurge/space)
                    (#:sql #:collab-backend-sql)))

(in-package #:demiurge/collab-server/demo)

(defvar *root*)
(setf (documentation '*root* 'variable) "The state directory of this run.")

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments)
  (finish-output))

(defun native (path)
  (uiop:native-namestring path))

(defun without-paths (text)
  "TEXT with the directory of this run as DIR: every run prints the same."
  (let* ((root (string-right-trim "/" (native *root*)))
         (at (search root text)))
    (if at
        (uiop:strcat (subseq text 0 at) "DIR" (without-paths (subseq text (+ at (length root)))))
        (string-trim '(#\Newline) text))))

(defun command (&rest arguments)
  "Run the command line of the server here. Its exit status and what it said."
  (let* ((status nil)
         (text (with-output-to-string (out)
                 (let ((*standard-output* out) (*error-output* out))
                   (setf status (server:main arguments))))))
    (values status text)))

(defun show-command (&rest arguments)
  (multiple-value-bind (status text) (apply #'command arguments)
    (say "$ demiurge-collab ~a" (without-paths (format nil "~{~a~^ ~}" arguments)))
    (say "  => exit ~d ~a" status (without-paths text))))

(defun ask (url op &rest arguments)
  "One call of the tool, as scripts/collab.sh makes it: its data, its status."
  (multiple-value-bind (status text) (apply #'command "call" op "--url" url arguments)
    (values (and (find #\{ text) (json:decode text)) status)))

(defun get-in (object &rest keys)
  (reduce (lambda (value key) (and (hash-table-p value) (gethash key value))) keys
          :initial-value object))

;;; The server in a process of its own

(defun start-process ()
  "`demiurge-collab serve`. The process and its URL."
  (let ((program (merge-pathnames "serve.lisp" *root*))
        (log (merge-pathnames "serve.log" *root*))
        (version (merge-pathnames "server.version" *root*))
        (directories (remove-duplicates
                      (loop for name in (asdf:registered-systems)
                            for file = (asdf:system-source-file (asdf:registered-system name))
                            when file
                              collect (native (uiop:pathname-directory-pathname file)))
                      :test #'equal)))
    ;; the one that was killed left its files
    (uiop:delete-file-if-exists version)
    (with-open-file (out program :direction :output :if-exists :supersede
                                 :external-format :utf-8)
      (with-standard-io-syntax
        (format out "(require :asdf)~%~{~s~%~}"
                `((asdf:initialize-source-registry
                   '(:source-registry ,@(mapcar (lambda (directory) (list :directory directory))
                                                directories)
                     :ignore-inherited-configuration))
                  (asdf:load-system "demiurge/collab-server")
                  (uiop:quit (uiop:symbol-call
                              :demiurge/collab-server :main
                              '("serve" "--port" "0" "--state-dir" ,(native *root*))))))))
    (let ((process (uiop:launch-program
                    (list (native sb-ext:*runtime-pathname*)
                          "--core" (native sb-ext:*core-pathname*)
                          "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit"
                          "--load" (native program))
                    :output log :error-output log)))
      (loop until (uiop:file-exists-p version)
            do (unless (uiop:process-alive-p process)
                 (error "the server ended: ~a" (uiop:read-file-string log)))
               (sleep 1/10))
      (values process
              (format nil "http://127.0.0.1:~a/mcp"
                      (uiop:read-file-line (merge-pathnames "server.port" *root*)))))))

(defun end-process (process signal)
  (process-protocol:signal-pid (uiop:process-info-pid process) signal)
  (uiop:wait-process process))

;;; The work

(defun old-server ()
  "The file of a collab-mcp server that lanes worked with."
  (let ((file (merge-pathnames "collab.sqlite" *root*)))
    (sql:with-sql-store (store :database-name (native file))
      (c:announce store "parser" "mac" :repo "json-lib" :item "json-lib#12" :ttl 86400)
      (c:mark-published store "json-lib" "1.4.0" :lane "parser" :host "mac")
      (c:post-message store '(:lane "parser") :question "Is 1e3 a float?" :author "writer"
                                                                          :host "win")
      (c:read-inbox store "parser" "mac")
      (c:post-message store '(:lane "parser") :notice "The tests moved." :author "writer"
                                                                         :host "win")
      (c:post-task store "Run the tests on Windows" "parser" :needs '(:os "windows")))
    (say "collab.sqlite: messages up to #~d, one task, and what parser has read" 3)
    file))

(defun inbox (url lane host)
  (multiple-value-bind (status text)
      (command "call" "inbox" "--url" url (format nil "lane=~a" lane) (format nil "host=~a" host))
    (declare (ignore status))
    (dolist (line (uiop:split-string (string-trim '(#\Newline) text) :separator '(#\Newline)))
      (say "  ~a" line))))

(defun killed-while-working (process url)
  "A lane publishes versions, one call after the other, until the server is killed.
The number of calls that were answered."
  (let* ((answered 0)
         (lane (bt2:make-thread
                (lambda ()
                  (loop for n from 1
                        while (get-in (ask url "published" "repo=big" (format nil "version=0.~d.0" n))
                                      "message")
                        do (setf answered n))))))
    (loop until (>= answered 25) do (sleep 1/100))
    (end-process process :kill)
    (bt2:join-thread lane)
    answered))

(defun published-p (url n)
  "Is version 0.N.0 taken? Asked without reserving one that is free for long."
  (= 4 (nth-value 1 (ask url "reserve" "repo=big" "lane=check" "ttl:=1"
                         (format nil "version=0.~d.0" n)))))

(defun sections-of-one-op ()
  "What one op writes, seen from Lisp."
  (let ((server (server:start-collab-server *root* :port 0)))
    (unwind-protect
         (let ((board (space:space-board (server:collab-server-space server)))
               (updates '()))
           (bb:add-section-write-interceptor
            board 'demo (lambda (board changes)
                          (declare (ignore board))
                          (push (mapcar #'bb:section-change-key changes) updates)))
           (ask (server:collab-server-url server) "published" "repo=json-lib" "version=1.5.0")
           (loop for keys in (reverse updates)
                 for n from 1
                 do (say "update ~d" n)
                    (dolist (key keys)
                      (say "  ~a" (if (uiop:string-prefix-p "MEMBER.COLLAB/MESSAGE/" key)
                                      "member.collab/message/<n>"
                                      (string-downcase key)))))
           (say "written by: ~a"
                (space:section-author (server:collab-server-space server)
                                      (first (car (last updates))))))
      (server:stop-collab-server server))))

(defun run ()
  (heading 1 "The records of an old server")
  (let ((file (old-server)))
    (heading 2 "They move into a space, once")
    (show-command "import" (native file) "--state-dir" (native *root*))
    (show-command "import" (native file) "--state-dir" (native *root*)))
  (heading 3 "A server in a process of its own. A client needs its URL only")
  (multiple-value-bind (process url) (start-process)
    (say "parser reads on where it was: the question is not news, it is open")
    (inbox url "parser" "mac")
    (say "the next message is #~d, the next task ~d"
         (get-in (ask url "post" "topic=everyone" "text=We moved.") "message" "cursor")
         (get-in (ask url "task-post" "what=Look" "asker=parser") "task" "id"))
    (say "1.4.0 is published there, and so it is here:")
    (progn
      (say "  ~a" (get-in (ask url "reserve" "repo=json-lib" "version=1.4.0" "lane=writer") "message"))
      (say "  the restart take-next-version (next:=true) reserves ~a"
           (get-in (ask url "reserve" "repo=json-lib" "version=1.4.0" "lane=writer" "next:=true")
                   "reservation" "version")))
    (heading 4 "One process has the records")
    (show-command "serve" "--port" "0" "--state-dir" (native *root*))
    (heading 5 "The server is killed while a lane publishes versions")
    (let ((answered (killed-while-working process url)))
      (say "kill -9 after more than 24 answers")
      (multiple-value-bind (process url) (start-process)
        (let ((kept (loop for n from 1 while (published-p url n) finally (return (1- n))))
              (messages (count "repo:big" (get-in (ask url "read") "messages")
                               :key (lambda (message) (gethash "topic" message)) :test #'equal)))
          (say "every answered version is there: ~:[no~;yes~]" (>= kept answered))
          (say "versions without their message, or messages without a version: ~d"
               (abs (- kept messages))))
        (end-process process :term)
        ;; until the reservations PUBLISHED-P made have expired
        (sleep 2)))
    (heading 6 "What `published` writes: one update for the records, one for what members see")
    (sections-of-one-op))
  (format t "~%Done.~%"))

(setf *root* (ensure-directories-exist
              (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "demiurge-collab-server-~(~36r~)"
                                        (random (expt 36 8) (make-random-state t)))
                                (uiop:temporary-directory)))))
(unwind-protect (run)
  (uiop:delete-directory-tree *root* :validate t))
