(in-package #:demiurge/space/tests)

;;; Spaces over HTTP: a real server on a free loopback port, real clients.

(defparameter *tokens*
  '(("token-owner" . "owner") ("token-win" . "claude-win")))

(defun call-with-http-client (function)
  "Call FUNCTION with an HTTP client on an event loop of this thread."
  (let* ((backend (event-backend-libuv:make-libuv-backend))
         (http-backend-async:*event-backend-maker* (lambda () backend))
         (event-protocol:*event-backend* backend)
         (loop (event-protocol:make-event-loop backend)))
    (unwind-protect
         (event-protocol:with-event-loop-var (loop)
           (let ((http-protocol:*http-backend* (http-backend-async:make-async-backend)))
             (funcall function)))
      (event-protocol:close-event-loop backend loop))))

(defun connect (service token)
  (mcp:mcp-connect
   :backend (mcp-backend-streamable-http:make-streamable-http-mcp-backend)
   :url (serve:space-service-url service)
   :headers (and token `(("Authorization" . ,(format nil "Bearer ~a" token))))
   :probe t))

(defun call-over-http (service token &rest plist)
  "One call of the tool on a connection of its own, as CALL-AS."
  (call-with-http-client
   (lambda ()
     (let ((result (mcp:call-tool (connect service token) "space" (json-arguments plist))))
       (values (gethash "structuredContent" result)
               (eq t (gethash "isError" result)))))))

(defmacro with-service ((space service &rest options) &body body)
  (let ((root (gensym "ROOT")))
    `(with-space-root (,root)
       (let* ((,space (served-space ,root))
              (,service (serve:serve-spaces ,space :port 0 ,@options)))
         (unwind-protect (progn ,@body)
           (serve:stop-serving-spaces ,service)
           (space:close-space ,space))))))

(deftest members-work-over-http
  (with-service (s service :tokens *tokens*)
    (call-over-http service "token-owner" "op" "write" "key" "prompt" "value" "\"hi\"")
    (ok (equal "hi" (space:space-read s "owner" :prompt)))
    (ok (equal "owner" (space:section-author s :prompt)))
    (ok (equal "\"hi\"" (gethash "value" (call-over-http service "token-win"
                                                         "op" "read" "key" "prompt"))))
    (testing "a request does not choose its member"
      (call-over-http service "token-win" "op" "write" "key" "prompt" "value" "1"
                                          "member" "owner")
      (ok (equal "claude-win" (space:section-author s :prompt))))
    (testing "no token, a wrong token"
      (ok (signals (call-over-http service nil "op" "list") 'error))
      (ok (signals (call-over-http service "token" "op" "list") 'error)))))

(deftest a-person-answers-over-http
  "The agent's request waits on its connection while the person uses another."
  (with-service (s service :tokens *tokens*)
    (let* ((agent (in-thread
                   (lambda ()
                     (multiple-value-list
                      (call-over-http service "token-win" "op" "write" "key" "plan"
                                                          "value" "\"ship\"")))))
           (approval (wait-for
                      (lambda ()
                        (let ((open (gethash "approvals" (call-over-http service "token-owner"
                                                                         "op" "approvals"))))
                          (and (plusp (length open)) (aref open 0)))))))
      (ok (equal "claude-win" (gethash "member" approval)))
      (ok (nth-value 1 (call-over-http service "token-win" "op" "answer"
                                       "id" (gethash "id" approval) "answer" "approve"))
          "the agent does not answer itself")
      (ok (not (bb:section-bound-p (space:space-board s) :plan)))
      (call-over-http service "token-owner" "op" "answer"
                      "id" (gethash "id" approval) "answer" "approve")
      (ok (null (second (funcall agent))))
      (ok (equal "ship" (space:space-read s "owner" :plan))))))

(deftest a-space-is-a-remote-board
  (with-service (s service :tokens *tokens* :approval-timeout 1)
    (space:space-write s "owner" :secrets/k "hidden")
    (call-with-http-client
     (lambda ()
       (let ((board (blackboard-wire/mcp:make-remote-blackboard
                     (connect service "token-win")
                     :tool-name "space" :arguments (list "space" (space:space-name s)))))
         (bb:write-section board :prompt "from afar")
         (ok (equal "from afar" (bb:read-section board :prompt)))
         (ok (equal "claude-win" (space:section-author s :prompt)))
         (bb:update-sections board '((:write :collab/tasks ("a")) (:remove :prompt)))
         (ok (not (bb:section-bound-p board :prompt)))
         (ok (member :collab/tasks (bb:list-sections board)))
         (ok (not (member :secrets/k (bb:list-sections board))))
         (ok (signals (bb:read-section board :secrets/k) 'blackboard-wire:wire-refused))
         (ok (signals (bb:write-section board :result 1) 'bb:section-write-refused))
         (ok (signals (bb:write-section board :approval/1 '(:state :approved))
                      'bb:section-write-refused))
         (ok (signals (bb:write-section board :plan "unanswered") 'bb:section-write-refused)))))
    (ok (not (bb:section-bound-p (space:space-board s) :plan)))))

(deftest a-remote-board-has-the-manifest-of-its-member
  (with-service (s service :tokens *tokens*)
    (call-with-http-client
     (lambda ()
       (flet ((sections (token)
                (getf (bb:read-section
                       (blackboard-wire/mcp:make-remote-blackboard
                        (connect service token)
                        :tool-name "space" :arguments (list "space" (space:space-name s)))
                       :space/manifest)
                      :sections)))
         (ok (equal '("collab/tasks" "plan" "prompt" "result" "space/draft") (sections "token-win")))
         (ok (equal (getf (bb:read-section (space:space-board s) :space/manifest) :sections)
                    (sections "token-owner"))))))))

(deftest without-tokens-only-on-loopback
  (with-space-root (root)
    (let ((s (served-space root)))
      (unwind-protect
           (progn
             (dolist (host '("0.0.0.0" "::" "192.0.2.1" "example.com"))
               (ok (signals (serve:serve-spaces s :host host :port 0) 'serve:serve-error) host))
             (ok (signals (serve:serve-spaces s :port 0 :allowed-hosts :any) 'serve:serve-error))
             (testing "a token for nobody, an empty token"
               (dolist (tokens '((("t" . "stranger")) (("" . "owner")) (("t" . "worker"))))
                 (ok (signals (serve:serve-spaces s :port 0 :tokens tokens) 'serve:serve-error))))
             (let ((service (serve:serve-spaces s :port 0)))
               (unwind-protect
                    (progn
                      (ok (equal "local"
                                 (gethash "member" (call-over-http service nil
                                                                   "op" "manifest" "member" "owner"))))
                      (ok (equal "local"
                                 (gethash "member" (call-over-http service "token-owner"
                                                                   "op" "manifest")))))
                 (serve:stop-serving-spaces service))))
        (space:close-space s)))))

(deftest health-tells-the-version-only
  (with-service (s service :tokens *tokens*)
    (let* ((url (serve:space-service-url service))
           (health (concatenate 'string (subseq url 0 (search "/mcp" url)) "/health"))
           (body (call-with-http-client
                  (lambda () (http-protocol:response-body (http:get health)))))
           (text (if (stringp body) body (encoding-protocol:decode-octets body :encoding :utf-8))))
      (ok (eql 0 (search "demiurge " text)))
      (ok (not (search (space:space-name s) text))))))
