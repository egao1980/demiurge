(in-package #:demiurge/acp/tests)

;;; The command, in a process of its own (docs/ACP-AGENT.md, section 1, lines 2 to 4, 19 and 21)

(defun run-main (&rest arguments)
  "The exit status of the command line, and what it said on standard error and standard output."
  (let* ((errors (make-string-output-stream)) (output (make-string-output-stream))
         (status (let ((*error-output* errors) (*standard-output* output))
                   (editor:main arguments))))
    (values status (get-output-stream-string errors) (get-output-stream-string output))))

(deftest wrong-command-lines
  (call-with-directory
   (lambda (directory)
     (write-space directory "here" "model")
     (uiop:with-current-directory (directory)
       (multiple-value-bind (status errors output) (run-main)
         (ok (= 2 status) "a space in the working directory is not opened")
         (ok (search "space" errors))
         (ok (equal "" output))))
     (ok (= 1 (run-main "--space" (uiop:native-namestring (merge-pathnames "nowhere/" directory)))))
     (ok (= 2 (run-main "--spaces" "x"))))))

(defun child-command (directory space-directory)
  "The command with the space in SPACE-DIRECTORY and a scripted model. A helper and a library of it
print where they should not."
  (append
   (lisp-command
    directory "agent.lisp"
    "(let ((*standard-output* *error-output*)) (asdf:load-system \"demiurge/acp\") (asdf:load-system \"llm-protocol\"))"
    "(demiurge/space:register-expert-function \"acp-test-count\"
  (lambda (plan)
    (format t \"a helper prints~%\")
    (format *trace-output* \"and traces~%\")
    (format *debug-io* \"and debugs~%\")
    (warn \"and warns\")
    (finish-output)
    (length plan)))"
    "(demiurge:register-expert (demiurge:make-expert-domain :name \"model\"
  :ks-set (list (demiurge:make-agent-ks :name :model
    :agent (ai-agent-protocol:make-ai-agent :name \"model\"
      :backend (llm-protocol:make-mock-llm-backend
        :handler (lambda (backend turns &key &allow-other-keys)
                   (declare (ignore backend turns))
                   (print \"the model prints\")
                   (finish-output)
                   (when (probe-file \"slow\") (sleep 60))
                   (llm-protocol:make-llm-response :parts (list (llm-protocol:make-llm-text-part
                     :text \"> write-entry plan \\\"Seven é\\\"\"))))))))))"
    "(demiurge/acp:toplevel)")
   (list "--end-toplevel-options" "--" "--space" (uiop:native-namestring space-directory)
         "--member" "ada")))

(defun call-with-child (function)
  "Call FUNCTION with an editor whose agent is the command in a process, its connection and the
directory of the space. What it writes to standard error is in the file `errors` there."
  (call-with-directory
   (lambda (root)
     (let ((directory (merge-pathnames "project/" root)) (space (merge-pathnames "space/" root)))
       (ensure-directories-exist directory)
       (write-space space (fresh-name "builds") "model")
       (let ((editor (make-instance 'editor :directory directory)))
         (multiple-value-bind (connection remote)
             (stdio:spawn-acp-agent (child-command root space)
                                    :client editor :directory directory
                                    :env (list (cons "DEMIURGE_PATHS__DATA_DIR"
                                                     (uiop:native-namestring (merge-pathnames "data/" root))))
                                    :error-output (merge-pathnames "errors" root))
           (unwind-protect
                (handler-bind ((acp:acp-internal-error
                                 (lambda (condition)
                                   (declare (ignore condition))
                                   (format t "~&~a~%" (uiop:read-file-string (merge-pathnames "errors" root))))))
                  (start editor remote)
                  (open-session editor)
                  (funcall function editor connection space root))
             (stdio:close-acp-connection connection :timeout 20))))))))

#+sbcl
(deftest the-command-speaks-the-protocol-only
  (call-with-child
   (lambda (e connection space root)
     (acp:acp-set-session-mode (editor-agent e)
                               (acp:make-acp 'acp:set-session-mode-request
                                             :session-id (editor-session e) :mode-id "work"))
     ;; a line that is no message of the protocol is answered with an error, which the client
     ;; would take as the end: so an answer says that there was none
     (ok (equal "end_turn" (ask e "Write a plan.")))
     (ok (search "Seven é" (request-text (first (requests e)))))
     (ok (says-p e "changed plan" "The helpers worked"))
     (testing "a second one on the same space is refused"
       (multiple-value-bind (status errors) (run-main "--space" (uiop:native-namestring space) "--member" "ada")
         (ok (= 1 status))
         (ok (search "another" errors))))
     (testing "it ends when the editor closes it"
       (ok (eql 0 (stdio:close-acp-connection connection :timeout 30)))
       (let ((errors (uiop:read-file-string (merge-pathnames "errors" root))))
         (dolist (printed '("a helper prints" "and traces" "and debugs" "and warns" "the model prints"))
           (ok (search printed errors) (format nil "~a is on standard error" printed))))))))

#+sbcl
(deftest an-editor-that-dies-leaves-the-space-usable
  (call-with-child
   (lambda (e connection space root)
     (declare (ignore root))
     (write-text (merge-pathnames "slow" (editor-directory e)) "")
     (let ((asking (bt2:make-thread (lambda ()
                                      (handler-case (ask e "Write a plan.")
                                        (acp:acp-error () :gone))))))
       (sleep 2)
       (let ((start (get-internal-real-time)))
         (ok (eql 0 (stdio:close-acp-connection connection :timeout 30)) "in order, and not killed")
         (ok (< (- (get-internal-real-time) start) (* 15 internal-time-units-per-second))
             "without waiting for the model"))
       (ok (eq :gone (bt2:join-thread asking))))
     (testing "the space opens again"
       (ok (probe-file (merge-pathnames "space.toml" space)))
       (stdio:close-acp-connection connection)))))
