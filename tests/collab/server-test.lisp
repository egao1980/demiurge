(in-package #:demiurge/collab/tests)

;;; docs/SPACE-S7.md, section 5: the server and its command line. Each test has a
;;; state directory and a free port of its own.

(defun call-with-state-directory (function)
  (let ((dir (fresh-directory)))
    (unwind-protect (funcall function dir)
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defmacro with-state-directory ((dir) &body body)
  `(call-with-state-directory (lambda (,dir) ,@body)))

(defmacro with-server ((server dir &rest options) &body body)
  `(let ((,server (server:start-collab-server ,dir :port 0 ,@options)))
     (unwind-protect (progn ,@body)
       (server:stop-collab-server ,server))))

(defun command (&rest arguments)
  "Run the command line. Its exit status, standard output and error output."
  (let* ((status nil)
         (errors (make-string-output-stream))
         (out (with-output-to-string (*standard-output*)
                (let ((*error-output* errors))
                  (setf status (server:main arguments))))))
    (values status out (get-output-stream-string errors))))

(defun ask (url op &rest arguments)
  "The JSON data the server at URL answers, and the exit status."
  (multiple-value-bind (status out) (apply #'command "call" op "--url" url arguments)
    (values (and (plusp (length out)) (char= #\{ (char out 0)) (json:decode out)) status)))

(defun native (path)
  (uiop:native-namestring path))

(deftest clients-need-a-url-only
  (with-state-directory (dir)
    (with-server (server dir)
      (let ((url (server:collab-server-url server)))
        (ok (eql 1 (get-in (ask url "post" "topic=everyone" "text=hello") "message" "cursor")))
        (ok (equal "l1" (get-in (ask url "reserve" "repo=r1" "version=0.2.0" "lane=l1")
                                "reservation" "lane")))
        (ok (= 4 (nth-value 1 (ask url "reserve" "repo=r1" "version=0.2.0" "lane=l2"))))
        (testing "deleting too, as with collab-mcp"
          (ok (eq t (get-in (ask url "delete-message" "cursor:=1") "deleted"))))))
    (testing "the next start has the records"
      (with-server (server dir)
        (let ((url (server:collab-server-url server)))
          (ok (eql 2 (get-in (ask url "post" "topic=everyone" "text=again") "message" "cursor")))
          (ok (= 4 (nth-value 1 (ask url "reserve" "repo=r1" "version=0.2.0" "lane=l2")))))))))

(deftest the-manifest-is-the-owners
  (with-state-directory (dir)
    (with-server (server dir) (ok server))
    (let ((file (merge-pathnames "space/space.policy" dir)))
      (write-file file "(defpolicy operator ()
  (permit :id records :action write :resource \"member.collab/*\" :when (role records))
  (permit :id shown-records :action write :resource \"collab/*\" :when (role records))
  (default (forbid :id closed)))")
      (with-server (server dir)
        (ok (= 4 (nth-value 1 (ask (server:collab-server-url server) "who"))))))))

(deftest one-process-for-a-state-directory
  (with-state-directory (dir)
    (with-server (server dir)
      (ok (signals (server:start-collab-server dir :port 0) 'server:state-directory-in-use))
      (testing "an import is refused too, and says why"
        (let ((file (merge-pathnames "old.sqlite" dir)))
          (sql:close-store (sql:make-sql-store :database-name (native file)))
          (multiple-value-bind (status out errors)
              (command "import" (native file) "--state-dir" (native dir))
            (declare (ignore out))
            (ok (= 1 status))
            (ok (search "runs on" errors))))))
    (with-server (server dir) (ok server "stopped, it is free again"))))

(deftest a-lan-address-needs-tokens
  (with-state-directory (dir)
    (ok (signals (server:start-collab-server dir :port 0 :hosts '("192.0.2.1"))
                 'serve:serve-error))
    (testing "what failed to start holds nothing"
      (with-server (server dir) (ok server)))
    (testing "more addresses, one port"
      (with-server (server dir :hosts '(#+linux "127.0.0.2" #-linux "::1")
                               :tokens '(("t-1" . "local")))
        (let ((file (write-file (merge-pathnames "token" dir) (format nil "t-1 me~%")))
              (port (server:collab-server-port server)))
          (dolist (host '("127.0.0.1" #+linux "127.0.0.2" #-linux "[::1]"))
            (let ((url (format nil "http://~a:~d/mcp" host port)))
              (ok (ask url "who" "--token-file" (native file)) host)
              (ok (= 5 (nth-value 1 (ask url "who"))) "no token"))))))))

(deftest import-at-the-command-line
  (with-state-directory (dir)
    (let ((file (merge-pathnames "collab.sqlite" dir)))
      (sql:with-sql-store (old :database-name (native file))
        (some-of-everything old))
      (multiple-value-bind (status out) (command "import" (native file) "--state-dir" (native dir))
        (ok (= 0 status))
        (ok (search "15 records" out)))
      (multiple-value-bind (status out errors)
          (command "import" (native file) "--state-dir" (native dir))
        (declare (ignore out))
        (ok (= 1 status) "once")
        (ok (search "there are some already" errors)))
      (with-server (server dir)
        (ok (eql 5 (get-in (ask (server:collab-server-url server)
                                "post" "topic=everyone" "text=next")
                           "message" "cursor")))))))

(deftest compacting-loses-no-record
  (with-state-directory (dir)
    (let ((cursor nil))
      (with-server (server dir)
        (let ((url (server:collab-server-url server)))
          (dotimes (n 5)
            (ask url "post" "topic=everyone" (format nil "text=~d" n)))
          (ok (plusp (server:compact-journal server)))
          (setf cursor (get-in (ask url "post" "topic=everyone" "text=last") "message" "cursor"))))
      (ok (eql 6 cursor))
      (with-server (server dir)
        (ok (= 6 (length (get-in (ask (server:collab-server-url server) "read") "messages"))))))))

(deftest wrong-command-lines
  (ok (= 2 (command)))
  (ok (= 2 (command "dance")))
  (ok (= 2 (command "serve")))
  (ok (= 2 (command "serve" "--state-dir" "/nowhere/" "--db" "x.sqlite")))
  (ok (= 2 (command "import" "/no/such.sqlite" "--state-dir" "/nowhere/")))
  (with-state-directory (dir)
    (ok (search "not running" (nth-value 1 (command "stop" "--state-dir" (native dir)))))))

;;; A process that is killed

#+sbcl
(defun launch-server (dir)
  "`serve` in a process of its own, with the systems of this one. The process and
the URL."
  (let* ((log (merge-pathnames "child.log" dir))
         (directories (remove-duplicates
                       (loop for name in (asdf:registered-systems)
                             for source = (asdf:system-source-file (asdf:registered-system name))
                             when source
                               collect (native (uiop:pathname-directory-pathname source)))
                       :test #'equal))
         (forms `((asdf:initialize-source-registry
                   '(:source-registry ,@(loop for directory in directories
                                              collect (list :directory directory))
                     :ignore-inherited-configuration))
                  (asdf:load-system "demiurge/collab-server")
                  (uiop:quit (uiop:symbol-call :demiurge/collab-server :main
                                               '("serve" "--port" "0" "--state-dir" ,(native dir))))))
         (program (merge-pathnames "child.lisp" dir)))
    (with-open-file (out program :direction :output :external-format :utf-8)
      (with-standard-io-syntax
          (format out "(require :asdf)~%~{~s~%~}" forms)))
    (let ((process (uiop:launch-program
                    (list (native sb-ext:*runtime-pathname*)
                          "--core" (native sb-ext:*core-pathname*)
                          "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit"
                          "--load" (native program))
                    :output log :error-output log))
          (file (merge-pathnames "server.version" dir)))
      (loop repeat 1500
            until (uiop:file-exists-p file)
            do (unless (uiop:process-alive-p process)
                 (error "the server ended: ~a" (uiop:read-file-string log)))
               (sleep 1/5))
      (values process (format nil "http://127.0.0.1:~a/mcp"
                              (uiop:read-file-line (merge-pathnames "server.port" dir)))))))

(deftest a-killed-server-loses-nothing-it-answered
  #-sbcl (skip "starts an SBCL")
  #+sbcl
  (with-state-directory (dir)
    (multiple-value-bind (process url) (launch-server dir)
      (let* ((answered 0)
             (stop nil)
             ;; each op is a message, a published version and a counter
             (client (bt2:make-thread
                      (lambda ()
                        (loop until stop
                              for n from 1
                              while (eql n (get-in (ask url "published" "repo=r1"
                                                        (format nil "version=0.~d.0" n))
                                                   "message" "cursor"))
                              do (setf answered n))))))
        (loop repeat 300 until (> answered 30) do (sleep 1/20))
        (process-protocol:signal-pid (uiop:process-info-pid process) :kill)
        (uiop:wait-process process)
        (setf stop t)
        (bt2:join-thread client)
        (ok (> answered 30))
        (testing "the next one starts at once, on the lock and the pid file it left"
          (with-server (server dir)
            (let* ((url (server:collab-server-url server))
                   (kept (length (get-in (ask url "read") "messages"))))
              (ok (<= answered kept (1+ answered)) "at most the op that got no answer is more")
              (ok (= 4 (nth-value 1 (ask url "reserve" "repo=r1" "lane=l1"
                                         (format nil "version=0.~d.0" kept))))
                  "a message is there with its version")
              (ok (= 0 (nth-value 1 (ask url "reserve" "repo=r1" "lane=l1"
                                         (format nil "version=0.~d.0" (1+ kept)))))
                  "and no version without its message"))))))))
