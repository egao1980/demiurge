;;;; The detective's model: a program of its own that speaks ACP on its standard input and
;;;; output. It reads the log through the client, which asks the space, and guesses. The
;;;; desk copies this file next to registry.conf, which says where the systems are.

(require :asdf)

;; nobody is there to answer a debugger
(setf *debugger-hook* (lambda (condition hook)
                        (declare (ignore hook))
                        (format *error-output* "~&~a~%" condition)
                        (uiop:quit 1)))
(let ((*standard-output* *error-output*) (*compile-verbose* nil) (*load-verbose* nil))
  (asdf:initialize-source-registry (merge-pathnames "registry.conf" *load-truename*))
  (asdf:load-system "acp-backend-stdio")
  (asdf:load-system "json-backend-jzon"))

(defpackage #:demiurge/desk/child
  (:use #:cl)
  (:local-nicknames (#:acp #:acp-protocol)))

(in-package #:demiurge/desk/child)

(defclass detective (acp:acp-agent) ())

(defmethod acp:acp-initialize ((agent detective) request)
  (declare (ignore request))
  (acp:make-acp 'acp:initialize-response
                :protocol-version acp:+acp-protocol-version+
                :agent-capabilities (acp:make-acp 'acp:agent-capabilities)))

(defmethod acp:acp-new-session ((agent detective) request)
  (declare (ignore request))
  (acp:make-acp 'acp:new-session-response :session-id "desk"))

(defmethod acp:acp-prompt ((agent detective) request)
  (let* ((client acp:*acp-remote*)
         (session (acp:session-id request))
         (log (acp:content
               (acp:acp-read-text-file
                client (acp:make-acp 'acp:read-text-file-request
                                     :session-id session :path "build.log")))))
    (acp:acp-send-update
     client session
     (acp:make-acp 'acp:update-agent-message-chunk
                   :content (acp:make-acp 'acp:text-content
                                          :text (if (search "FAILED" log)
                                                    "the network was slow"
                                                    "nothing failed"))))
    (acp:make-acp 'acp:prompt-response :stop-reason "end_turn")))

(acp-backend-stdio:serve-acp-agent (make-instance 'detective))
