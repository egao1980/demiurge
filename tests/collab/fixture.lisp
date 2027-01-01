(in-package #:demiurge/collab/tests)

;;; A space with the records of a collab store. Every test has a database and a
;;; port of its own.

(defparameter *manifest*
  "[space]
name = \"~a\"

[[member]]
name = \"owner\"
kind = \"person\"
roles = [\"owner\"]

[[member]]
name = \"win\"
kind = \"agent\"
roles = [\"agent\"]

[[member]]
name = \"guest\"
kind = \"agent\"
roles = [\"guest\"]

[[member]]
name = \"collab\"
kind = \"service\"
roles = [\"collab\"]

[[tool]]
catalogue = \"collab\"
~{
[[section]]
key = \"~a\"
~}
[policy]
rules = \"space.policy\"
")

(defparameter *policy*
  "(defpolicy operator ()
  (permit :id owner :when (role owner))
  (permit :id agents-read :action read :when (role agent))
  (permit :id agents-write :action write :resource \"collab/*\" :when (role agent))
  (permit :id agents-write-records :action write :resource \"member.collab/*\" :when (role agent))
  (permit :id agents-merge :action \"merge\" :when (role agent))
  (permit :id agents-fork :action \"fork\" :when (role agent))
  (ask :id ask-delete :action call :resource \"collab/delete-message\" :when (role agent))
  (permit :id agents-collab :action call :resource \"collab/*\" :when (role agent))
  (permit :id guests-look :action call :resource \"collab/list\" :when (role guest))
  (permit :id mirror :action write :resource \"collab/*\" :when (role collab))
  (permit :id records :action write :resource \"member.collab/*\" :when (role collab))
  (default (forbid :id no-operator-rule)))
")

(defparameter *tokens* '(("t-owner" . "owner") ("t-win" . "win") ("t-guest" . "guest")))

(defvar *count* 0)

(defun fresh-directory ()
  (ensure-directories-exist
   (uiop:ensure-directory-pathname
    (merge-pathnames (format nil "demiurge-collab-~36r-~d"
                             (random (expt 36 8) (make-random-state t))
                             (incf *count*))
                     (uiop:temporary-directory)))))

(defun write-file (path text)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-string text out))
  path)

(defun open-store (dir &rest options)
  (apply #'sql:make-sql-store
         :database-name (uiop:native-namestring (merge-pathnames "collab.sqlite" dir))
         options))

(defun make-space (dir &key (sections (mapcar #'first collab:*collab-sections*)))
  (write-file (merge-pathnames "space.toml" dir)
              (format nil *manifest*
                      (format nil "collab-~d" (incf *count*))
                      (mapcar #'string-downcase sections)))
  (write-file (merge-pathnames "space.policy" dir) *policy*)
  (space:open-space (space:load-space dir)))

(defun call-with-collab (function &key (tokens *tokens*) (clock #'get-universal-time))
  (let* ((dir (fresh-directory))
         (store (open-store dir :clock clock))
         (space (make-space dir))
         (mount (collab:mount-collab space store))
         (service (serve:serve-spaces space :port 0 :tokens tokens :approval-timeout 5
                                            :tools (list (collab:collab-tool mount)))))
    (unwind-protect (funcall function service space store mount)
      (serve:stop-serving-spaces service)
      (space:close-space space)
      (sql:close-store store)
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defmacro with-collab ((service space store &optional (mount (gensym "MOUNT"))) (&rest options)
                       &body body)
  `(call-with-collab (lambda (,service ,space ,store ,mount)
                       (declare (ignorable ,service ,space ,store ,mount))
                       ,@body)
                     ,@options))

(defun collab-call (service token op &rest arguments)
  "The command line of collab-mcp, as scripts use it. Returns what it printed, as
JSON data, and its exit status."
  (let* ((file (write-file (merge-pathnames (format nil "demiurge-collab-~a.token" token)
                                            (uiop:temporary-directory))
                           (format nil "~a me~%" token)))
         (status nil)
         (out (with-output-to-string (*standard-output*)
                (let ((*error-output* (make-broadcast-stream)))
                  (setf status
                        (collab-mcp:main
                         (list* "call" op "--url" (serve:space-service-url service)
                                "--token-file" (uiop:native-namestring file)
                                arguments)))))))
    (values (and (plusp (length out)) (json:decode out)) status)))

(defun get-in (object &rest keys)
  (reduce (lambda (object key) (and (hash-table-p object) (gethash key object)))
          keys :initial-value object))

(defun call-with-http-client (function)
  (let* ((backend (event-backend-libuv:make-libuv-backend))
         (http-backend-async:*event-backend-maker* (lambda () backend))
         (event-protocol:*event-backend* backend)
         (loop (event-protocol:make-event-loop backend)))
    (unwind-protect
         (event-protocol:with-event-loop-var (loop)
           (let ((http-protocol:*http-backend* (http-backend-async:make-async-backend)))
             (funcall function)))
      (event-protocol:close-event-loop backend loop))))

(defun body-text (response)
  (let ((body (http-protocol:response-body response)))
    (if (stringp body) body (encoding-protocol:decode-octets body :encoding :utf-8))))

(defun shown (space key)
  (space:space-read space "owner" key))

;;; The store cases of collab-protocol, on a store that a space shows

(defvar *cleanups* '())

(defun mounted-store (&key clock lease)
  (let* ((dir (fresh-directory))
         (store (open-store dir :clock clock :lease lease))
         (space (make-space dir)))
    (push (lambda ()
            (space:close-space space)
            (sql:close-store store)
            (uiop:delete-directory-tree dir :validate t))
          *cleanups*)
    (collab:mount-collab space store)
    store))

(defun sections-store (&key (clock #'get-universal-time) (lease 300))
  "A store whose records are sections of a space of its own."
  (let* ((dir (fresh-directory))
         (space (make-space dir))
         (store (collab:make-space-store space :clock clock :lease lease)))
    (push (lambda ()
            (space:close-space space)
            (uiop:delete-directory-tree dir :validate t))
          *cleanups*)
    (collab:mount-collab space store)
    store))

(defun call-with-space-store (function)
  (let* ((dir (fresh-directory))
         (space (make-space dir)))
    (unwind-protect (funcall function space (collab:make-space-store space))
      (space:close-space space)
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defmacro with-space-store ((space store) &body body)
  "An open space and the store on its board."
  `(call-with-space-store (lambda (,space ,store) (declare (ignorable ,space ,store)) ,@body)))

(defun same-rows-p (a b)
  (and (= (length a) (length b))
       (null (set-exclusive-or a b :test #'equal))))

(defun reopened (space)
  "The store of SPACE after it was closed and opened again."
  (space:close-space space)
  (space:open-space space)
  (collab:make-space-store space))

(defun records-in-copy (space)
  "The records in the journal file of SPACE as it is on disk now: what a process
that starts after a crash would replay."
  (let* ((dir (fresh-directory))
         (board (bb:make-blackboard))
         (task (blackboard-journal:board-journal-task (space:space-board space))))
    (dolist (file (uiop:directory-files (space:space-directory space) "journal*.*"))
      (uiop:copy-file file (merge-pathnames (file-namestring file) dir)))
    (let ((connection (sql-protocol:connect
                       :driver :sqlite3
                       :database-name (uiop:native-namestring
                                       (merge-pathnames "journal.sqlite" dir)))))
      (unwind-protect
           (blackboard-journal:replay-blackboard
            (task-backend-sql:make-sql-task-journal :connection connection)
            :blackboard board :task-id (task-protocol:durable-task-id task) :agenda nil)
        (sql-protocol:disconnect connection)
        (uiop:delete-directory-tree dir :validate t)))
    (loop for key in (bb:list-sections board)
          when (uiop:string-prefix-p "MEMBER.COLLAB/" (string key))
            collect (bb:read-section board key))))

(defun run-suites (system)
  "The store cases of collab-protocol on a store that a space shows and on one
whose records are its sections, then the cases of SYSTEM."
  (unwind-protect
       (let ((shown (collab-protocol/conformance:run-conformance #'mounted-store)))
         (and (collab-protocol/conformance:run-conformance #'sections-store
                                                           :systems (list system))
              shown))
    (mapc #'funcall *cleanups*)
    (setf *cleanups* '())))
