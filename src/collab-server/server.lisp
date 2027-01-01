(in-package #:demiurge/collab-server)

;;; docs/SPACE-S7.md, section 5. A state directory holds all of a server:
;;;   space/        the space: space.toml, space.policy, the journal
;;;   space.lock    held while a process has the space open
;;;   server.*      port, host, pid and version of the one that runs

(defparameter *manifest*
  "# The collab records of a workspace. The server wrote this file once; it is yours
# to change. A caller with a token is the member the token names, without tokens
# everybody is \"local\".

[space]
name = \"collab\"
description = \"Lanes, version reservations, the board and the task queue.\"

[[member]]
name = \"owner\"
kind = \"person\"
roles = [\"owner\"]

[[member]]
name = \"local\"
kind = \"agent\"
roles = [\"lane\"]

# writes the records, and nobody else does
[[member]]
name = \"collab\"
kind = \"service\"
roles = [\"records\"]

[[tool]]
catalogue = \"collab\"
~{
[[section]]
key = \"~a\"
~}
[policy]
rules = \"space.policy\"
"
  "The space.toml of a new state directory; a FORMAT control for the section keys.")

(defparameter *policy*
  "(defpolicy operator ()
  (permit :id owner :when (role owner))
  (permit :id lanes-read :action read :when (role lane))
  (permit :id lanes-collab :action call :resource \"collab/*\" :when (role lane))
  (permit :id records :action write :resource \"member.collab/*\" :when (role records))
  (permit :id shown-records :action write :resource \"collab/*\" :when (role records))
  (default (forbid :id no-operator-rule :feedback \"No rule of space.policy permits this.\")))
")

(defclass collab-server ()
  ((space :initarg :space :reader collab-server-space)
   (service :initarg :service :reader %server-service)
   (directory :initarg :directory :reader %server-directory)
   (release :initarg :release :reader %server-release))
  (:documentation "A running server. START-COLLAB-SERVER."))

(defun collab-server-url (server)
  "http://HOST:PORT/mcp of SERVER."
  (serve:space-service-url (%server-service server)))

(defun collab-server-port (server)
  (serve:space-service-port (%server-service server)))

;;; One process for a state directory

(define-condition state-directory-in-use (error)
  ((directory :initarg :directory :reader state-directory-in-use-directory))
  (:report (lambda (condition stream)
             (format stream "a server runs on ~a already"
                     (uiop:native-namestring (state-directory-in-use-directory condition)))))
  (:documentation "Another process has the space of this state directory open."))

(defun %lock (directory)
  "Hold the lock of DIRECTORY until the function this returns is called, or the
process ends, however it ends: it is the write lock of an SQLite file."
  (let ((connection (sql-protocol:connect
                     :driver :sqlite3
                     :database-name (uiop:native-namestring
                                     (merge-pathnames "space.lock" directory))))
        (held nil))
    (flet ((run (statement)
             (sql-protocol:execute connection statement)))
      (unwind-protect
           (handler-case
               (progn
                 (run "PRAGMA busy_timeout = 0")
                 (run "BEGIN EXCLUSIVE")
                 (setf held t)
                 (lambda () (sql-protocol:disconnect connection)))
             (sql-protocol:sql-busy-error ()
               (error 'state-directory-in-use :directory directory)))
        (unless held
          (sql-protocol:disconnect connection))))))

(defun %write-new (path text)
  (with-open-file (out path :direction :output :if-exists nil :external-format :utf-8)
    (when out
      (write-string text out))))

(defun %open-space (directory)
  "The space of the state directory DIRECTORY, open; a new one when it has none."
  (let ((home (ensure-directories-exist (merge-pathnames "space/" directory))))
    (%write-new (merge-pathnames "space.policy" home) *policy*)
    (%write-new (merge-pathnames "space.toml" home)
                (format nil *manifest*
                        (loop for (key) in collab:*collab-sections*
                              collect (string-downcase key))))
    (space:open-space (space:load-space home))))

(defun %call-with-space (directory keep function)
  "Call FUNCTION with the space of DIRECTORY and the function that closes it, which
is called here unless KEEP and FUNCTION returned."
  (let* ((directory (ensure-directories-exist (uiop:ensure-directory-pathname directory)))
         (unlock (%lock directory))
         (space nil)
         (done nil))
    (flet ((release ()
             (unwind-protect (when space (space:close-space space))
               (funcall unlock))))
      (unwind-protect
           (multiple-value-prog1
               (funcall function (setf space (%open-space directory)) #'release)
             (setf done keep))
        (unless done
          (release))))))

;;; Start and stop

(defun compact-journal (server)
  "Put a snapshot of the board in place of the journal before it. Every record is in
it; what is gone is the history of the sections, which would only grow. Returns
the number of events removed."
  (nth-value 1 (blackboard-journal:snapshot-blackboard
                (space:space-board (collab-server-space server)) :compact t)))

(defun start-collab-server (directory &key (host "127.0.0.1") hosts
                                        (port collab-mcp:*default-port*) tokens allowed-hosts)
  "Open the space in the state directory DIRECTORY, a new one when there is none, and
serve it with the tools `collab` and `space`. HOST, HOSTS, PORT, TOKENS and
ALLOWED-HOSTS are as for DEMIURGE/SERVE:SERVE-SPACES: without tokens on a loopback
address only. Signals STATE-DIRECTORY-IN-USE when another process has it open."
  (%call-with-space
   directory t
   (lambda (space release)
     (let* ((mount (collab:mount-collab space (collab:make-space-store space)))
            (server (make-instance
                     'collab-server
                     :space space :release release
                     :directory (uiop:ensure-directory-pathname directory)
                     :service (serve:serve-spaces space :host host :hosts hosts :port port
                                                        :tokens tokens
                                                        :allowed-hosts allowed-hosts
                                                        :tools (list (collab:collab-tool mount))))))
       (compact-journal server)
       server))))

(defun stop-collab-server (server)
  "Stop serving, close the space and let the state directory go."
  (unwind-protect (serve:stop-serving-spaces (%server-service server))
    (funcall (%server-release server))))

(defun import-collab-file (directory file)
  "Put the records of FILE, the SQLite file of a collab-mcp server, into the space of
the state directory DIRECTORY, once: see DEMIURGE/COLLAB:IMPORT-COLLAB-RECORDS.
No server may run on DIRECTORY. FILE is read only, and has to have the schema of
today. Returns the number of records."
  ;; SQLite would make a file that is not there
  (truename file)
  (collab-backend-sql:with-sql-store (store :database-name (uiop:native-namestring file)
                                            :ensure-schema nil)
    (%call-with-space directory nil
                      (lambda (space release)
                        (declare (ignore release))
                        (collab:import-collab-records space store)))))
