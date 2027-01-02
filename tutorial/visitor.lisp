;;;; An agent that comes from outside: another program, which knows the space only through the
;;;; MCP tool `space`. It is a script, as the models are.

(in-package #:demiurge-tutorial)

(defun visitor-connection (directory)
  "The address and the token in the file that the open space in DIRECTORY has."
  (let ((file (visitor-file (house-directory directory))))
    (unless (uiop:file-exists-p file)
      (error "The space in ~a is not open. Start it in another terminal first." directory))
    (let ((server (gethash "house" (gethash "mcpServers" (json:decode (uiop:read-file-string file))))))
      (values (gethash "url" server)
              (gethash "Authorization" (gethash "headers" server))))))

(defun call-with-tool (directory function)
  "Call FUNCTION with a function that calls the tool `space` with names and values, and returns
its answer."
  (multiple-value-bind (url authorization) (visitor-connection directory)
    (let* ((backend (event-backend-libuv:make-libuv-backend))
           (http-backend-async:*event-backend-maker* (lambda () backend))
           (event-protocol:*event-backend* backend)
           (loop (event-protocol:make-event-loop backend)))
      (unwind-protect
           (event-protocol:with-event-loop-var (loop)
             (let* ((http-protocol:*http-backend* (http-backend-async:make-async-backend))
                    (client (mcp:mcp-connect
                             :backend (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
                             :url url :headers `(("Authorization" . ,authorization))
                             :probe t)))
               (funcall function
                        (lambda (&rest arguments)
                          (gethash "structuredContent"
                                   (mcp:call-tool client "space"
                                                  (apply #'mcp:json-object arguments)))))))
        (event-protocol:close-event-loop backend loop)))))

(defun visit (directory)
  "What the agent does in the open space of DIRECTORY. It says each step."
  (log-protocol:set-level :error)
  (call-with-tool
   directory
   (lambda (call)
     (flet ((ask (&rest arguments) (apply call arguments))
            (say (control &rest arguments)
              (format t "~&~?~%" control arguments)
              (finish-output)))
       (let ((repairs (let ((*read-eval* nil))
                        (read-from-string (or (gethash "value" (ask "op" "read" "key" "repairs"))
                                              ;; nobody wrote any yet
                                              "()"))))
             (corrections (gethash "cases" (ask "op" "cases" "expert" "caller"))))
         (say "I read repairs: ~d of them." (length repairs))
         (loop for correction across corrections
               do (say "I read what is wrong with ~a: ~a" (gethash "section" correction)
                       (gethash "reason" correction)))
         (if (plusp (length corrections))
             (let ((lesson (ask "op" "propose" "expert" "caller"
                                "text" "(rule lift (:call ?place \"lift company\") :- (:repair ?place \"stuck\"))"
                                "cases" (map 'vector (lambda (correction) (gethash "case" correction))
                                             corrections)
                                "reason" "What is stuck is a lift.")))
               (say "I suggest a rule for that. It is ~a."
                    (gethash (if (gethash "refused" lesson) "reason" "state") lesson)))
             (say "Nothing is said to be wrong, so I suggest nothing."))
         (say "I ask to add a repair: the door does not close. Now I wait for the owner.")
         (let ((answer (ask "op" "write" "key" "repairs"
                            "value" (with-standard-io-syntax
                                        (prin1-to-string
                                         (append repairs
                                                 '((:place "door" :problem "does not close"))))))))
           (say "The owner said ~:[yes~;no~]." (gethash "refused" answer))))))))
