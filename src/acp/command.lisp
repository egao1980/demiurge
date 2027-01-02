(in-package #:demiurge/acp)

;;; The command an editor starts (docs/ACP-AGENT.md, section 2).

(defun call-with-space-lock (space function)
  "Call FUNCTION with the directory of SPACE taken: an editor starts the command again for each of
its windows, and two processes must not write one record."
  (let* ((file (merge-pathnames ".acp.lock" (space:space-directory space)))
         (lock (handler-case (path:lock-file file :timeout 0)
                 (path:file-lock-timeout ()
                   (error "The space ~a is open in another window of an editor. One at a time has it."
                          (space:space-name space))))))
    (unwind-protect (funcall function)
      (path:unlock-file lock))))

(defun serve-space-acp (space &key (member "local") input output)
  "Serve the open SPACE to the editor on the other end of INPUT and OUTPUT, standard input and
output by default, as MEMBER: who starts this says who that is. Returns when the editor is gone.
The space stays open."
  (let ((agent (make-space-agent space :member member)))
    (unwind-protect (stdio:serve-acp-agent agent :input input :output output)
      (end-sessions agent))))

(defun make-command ()
  (cli-backend-clingon:use-clingon-backend)
  (cli:make-command
   :name "demiurge-acp"
   :description "A demiurge space as an agent in an editor, over standard input and output."
   :version *version*
   :options (list (cli:make-option :name "space" :long "space" :kind :string :key :space
                                   :required t :help "The directory with space.toml")
                  (cli:make-option :name "member" :long "member" :kind :string :key :member
                                   :default "local"
                                   :help "The member of the space who sits at the editor")
                  (cli:make-option :name "expert" :long "expert" :kind :list :key :expert
                                   :help "An expert.toml that the space names as a bundle"))))

(defun run-command (options)
  (dolist (file (getf options :expert))
    (demiurge/bundle:load-expert-config file :register t))
  (let ((space (space:load-space (uiop:ensure-directory-pathname (getf options :space)))))
    (call-with-space-lock
     space
     (lambda ()
       (space:open-space space)
       (unwind-protect (serve-space-acp space :member (getf options :member))
         (space:close-space space))))))

(defun main (arguments)
  "Run the command with ARGUMENTS, without the name of the program. Returns the exit status. What
is wrong is said on standard error: standard output is the protocol's."
  (flet ((complain (condition)
           (format *error-output* "demiurge-acp: ~a~%" condition)
           (finish-output *error-output*)))
    (handler-case
        (let ((options (cli:parse (make-command) arguments)))
          (cond ((getf options :help)
                 (write-string (cli:format-usage (make-command)) *error-output*))
                ((getf options :version)
                 (format *error-output* "demiurge-acp ~a~%" *version*))
                (t (run-command options)))
          0)
      (cli:cli-parse-error (condition) (complain condition) 2)
      (error (condition) (complain condition) 1))))

(defun toplevel ()
  "Entry point of a saved executable. Whatever prints to standard output from here on, on any
thread, is on standard error; the protocol has the descriptor itself."
  (uiop:setup-stderr)
  (let ((log *error-output*))
    (setf *standard-output* log
          *trace-output* log
          *debug-io* (make-two-way-stream (make-concatenated-stream) log)
          *query-io* *debug-io*
          ;; nobody sits at a debugger: a thread that fails says so and ends
          *debugger-hook* (lambda (condition hook)
                            (declare (ignore hook))
                            (format log "~&demiurge-acp: ~a~%" condition)
                            (finish-output log)
                            (abort))))
  (let ((arguments (uiop:command-line-arguments)))
    (uiop:quit (main (if (equal "--" (first arguments)) (rest arguments) arguments)))))
