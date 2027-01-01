(in-package #:demiurge/collab-server)

;;; The command line. `call` and the options of `serve` are those of collab-mcp, so
;;; that a script can start either server.

(defparameter *version*
  (asdf:component-version (asdf:find-system "demiurge/collab-server")))

(defparameter *usage*
  "usage: demiurge-collab serve --state-dir DIR [--port N] [--host ADDR]... [--allow-host NAME]...
                              [--token-file FILE] [--log FILE]
       demiurge-collab stop --state-dir DIR
       demiurge-collab import FILE --state-dir DIR    the records of a collab-mcp server, once
       demiurge-collab call OP [key=value | key:=json]... [--url URL] [--token-file FILE]
       demiurge-collab --version")

(defparameter *compact-every* 86400
  "Seconds between two COMPACT-JOURNAL of a running server.")

(defun %usage-error (control &rest arguments)
  (error 'collab-mcp:usage-error :reason (apply #'format nil control arguments)))

(defun %state-directory (options)
  (uiop:ensure-directory-pathname
   (or (getf options :state-dir) (%usage-error "--state-dir is missing"))))

(defun %say (stream control &rest arguments)
  (format stream "demiurge-collab: ~?~%" control arguments)
  (finish-output stream))

;;; serve

(defparameter *state-files* '("server.port" "server.host" "server.pid" "server.version"))

(defun %write-state-files (directory port)
  (loop for name in *state-files*
        for value in (list port "127.0.0.1" (sysinfo-protocol:current-pid) *version*)
        do (with-open-file (out (merge-pathnames name directory)
                                :direction :output :if-exists :supersede :external-format :utf-8)
             (format out "~a~%" value))))

(defun %remove-state-files (directory)
  (dolist (name *state-files*)
    (uiop:delete-file-if-exists (merge-pathnames name directory))))

(defun %run-until-signal (server log)
  "Wait for SIGTERM or SIGINT."
  (let* ((stop nil)
         (compacted (get-universal-time))
         (handler (lambda (signum) (declare (ignore signum)) (setf stop t))))
    (when (process-protocol:signals-supported-p)
      (dolist (name '(:term :int))
        (process-protocol:set-signal name handler)))
    (handler-case
        (loop until stop
              do (sleep 1/4)
                 (when (> (- (get-universal-time) compacted) *compact-every*)
                   (setf compacted (get-universal-time))
                   (%say log "journal: ~d events compacted" (compact-journal server))))
      (process-protocol:user-interrupt () nil))))

(defun %serve (options)
  (when (getf options :db)
    (%usage-error "--db is for collab-mcp: the records are in the state directory (see import)"))
  (let* ((directory (%state-directory options))
         (log-file (getf options :log))
         (log (if log-file
                  (open (ensure-directories-exist (uiop:ensure-pathname log-file))
                        :direction :output :if-exists :append :if-does-not-exist :create
                        :external-format :utf-8)
                  *error-output*)))
    (unwind-protect
         (let* ((token-file (getf options :token-file))
                (server (start-collab-server
                         directory
                         :hosts (getf options :hosts)
                         :port (or (getf options :port) collab-mcp:*default-port*)
                         :tokens (and token-file (collab-mcp:read-token-file token-file))
                         :allowed-hosts (getf options :allow-hosts))))
           (unwind-protect
                (progn
                  (%write-state-files directory (collab-server-port server))
                  (%say log "demiurge ~a: up on ~a~{, ~a~}, pid ~a, space ~a" *version*
                        (collab-server-url server) (getf options :hosts)
                        (sysinfo-protocol:current-pid)
                        (uiop:native-namestring (space:space-directory (collab-server-space server))))
                  (%run-until-signal server log)
                  (%say log "stopping"))
             (stop-collab-server server)
             (%remove-state-files directory))
           0)
      (when log-file (close log)))))

;;; stop

(defun %recorded-pid (directory)
  (let ((file (merge-pathnames "server.pid" directory)))
    (and (uiop:file-exists-p file)
         (parse-integer (uiop:read-file-line file) :junk-allowed t))))

(defun %in-use-p (directory)
  (and (uiop:directory-exists-p directory)
       (handler-case (progn (funcall (%lock directory)) nil)
         (state-directory-in-use () t))))

(defun %gone-p (directory seconds)
  (loop repeat (* 4 seconds)
        thereis (not (%in-use-p directory))
        do (sleep 1/4)))

(defun %stop (options)
  "End the process that has the state directory. Its lock says that there is one, so
a pid file left by a crash stops nobody else."
  (let* ((directory (%state-directory options))
         (pid (%recorded-pid directory)))
    (cond ((not (%in-use-p directory))
           (%remove-state-files directory)
           (%say *standard-output* "not running")
           0)
          ((null pid)
           (%say *error-output* "running, but no pid is recorded in ~a"
                 (uiop:native-namestring directory))
           1)
          ((or (progn (process-protocol:signal-pid pid :term) (%gone-p directory 10))
               (progn (process-protocol:signal-pid pid :kill) (%gone-p directory 5)))
           (%remove-state-files directory)
           (%say *standard-output* "stopped pid ~d" pid)
           0)
          (t (%say *error-output* "pid ~d did not exit" pid)
             1))))

;;; import

(defun %import (arguments)
  (let* ((file (or (first arguments) (%usage-error "import takes a file")))
         (directory (%state-directory
                     (nth-value 1 (collab-mcp:parse-command-line (cons "stop" (rest arguments)))))))
    (unless (uiop:file-exists-p file)
      (%usage-error "there is no file ~a" file))
    (%say *standard-output* "~d records imported from ~a"
          (import-collab-file directory (uiop:parse-native-namestring file)) file)
    0))

(defun main (arguments)
  "Run the command line ARGUMENTS (no program name). Returns the exit status: 0, 1
for what failed, 2 for a usage error, and those of `collab-mcp call`. Never quits."
  (let ((command (first arguments)))
    (flet ((options ()
             (nth-value 1 (collab-mcp:parse-command-line arguments))))
      (handler-case
          (cond ((equal command "call") (collab-mcp:main arguments))
                ((equal command "serve") (%serve (options)))
                ((equal command "stop") (%stop (options)))
                ((equal command "import") (%import (rest arguments)))
                ((equal command "--version") (format t "demiurge ~a~%" *version*) 0)
                (t (%usage-error "no such command: ~:[none~;~:*~a~]" command)))
        (collab-mcp:usage-error (condition)
          (format *error-output* "demiurge-collab: ~a~%~a~%" condition *usage*)
          2)
        ;; the end of a command, with the reason for whoever started it
        (error (condition)
          (%say *error-output* "~a" condition)
          1)))))

(defun toplevel ()
  "Entry point of a saved executable."
  (uiop:quit (main (uiop:command-line-arguments)) t))
