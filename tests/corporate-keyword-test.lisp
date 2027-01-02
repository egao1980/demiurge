(in-package #:demiurge/tests)

;;; The keyword :corporate (#169): it makes the corporate profile of the
;;; configuration or is refused, and what says corporate is never served without
;;; a login. Helpers: corporate-config-test.

(defun %complete-config (&rest more)
  (apply #'make-instance 'demiurge-config
         (append more
                 (list :corporate-session-secret (%corporate-hs-key)
                       :corporate-oidc-issuer "https://idp.example"
                       :corporate-oidc-client-id "app"
                       :corporate-tenant-id "acme"
                       :corporate-ldap-url "ldap://127.0.0.1:389"
                       :corporate-ldap-base-dn "dc=example,dc=com"
                       :corporate-ldap-group-role-map
                       '(("cn=readers,ou=groups,dc=example,dc=com" . "reader"))
                       :corporate-role-grants '(("reader" . ("lookup-symbol")))))))

(defun %packed-echo (tmp profile)
  "An echo expert packed with PROFILE, its registration forgotten."
  (clear-bundle-installs)
  (prog1 (pack-expert (make-echo-expert :backend (mock-llm) :name "packed" :profile profile)
                      :registry (merge-pathnames "oci/" tmp) :version "1.0.0")
    (clear-expert-registry)))

(defun %corporate-by (path tmp)
  "The domain that PATH makes corporate by keyword."
  (ecase path
    (:make (make-expert-domain :name "keyword" :profile :corporate))
    (:instantiate (instantiate-expert-domain :name "keyword" :profile :corporate))
    (:defexpert (eval '(defexpert "keyword-expert" (:profile :corporate)))
                (find-expert "keyword-expert"))
    (:load (load-expert-config (%write-tmp-toml (format nil "[expert]~%name = \"keyword\"~%"))
                               :profile :corporate :llm (mock-llm)))
    (:install (install-expert (%packed-echo tmp :personal) :profile :corporate :llm (mock-llm))
              (find-expert "packed"))
    (:install-what-says-so
     (install-expert (%packed-echo tmp (%memory-corporate tmp :config (%complete-config)))
                     :llm (mock-llm))
     (find-expert "packed"))
    (:rollback
     (install-expert (%packed-echo tmp :personal) :llm (mock-llm))
     (rollback-expert "packed" "1.0.0" :profile :corporate :llm (mock-llm))
     (find-expert "packed"))
    (:install-again
     (let ((packed (%packed-echo tmp :personal))
           (journal (task:make-in-memory-journal)))
       (install-expert packed :journal journal :llm (mock-llm))
       (install-expert packed :journal journal :profile :corporate :llm (mock-llm))
       (find-expert "packed")))))

(deftest-parametrize the-keyword-corporate-makes-the-corporate-profile
    ((path) (:make) (:instantiate) (:defexpert) (:load) (:install) (:install-what-says-so)
     (:rollback) (:install-again))
  (with-corporate-maker (:options (list :ldap-directory (%corporate-ldap))
                         :config (%complete-config))
    (with-tmp-dir (tmp)
      (let ((profile (expert-profile (%corporate-by path tmp))))
        (ok (corporate-profile-p profile))
        (ok (profile-authenticates-p profile))
        (ok (equal "acme" (and (corporate-profile-p profile) (profile-tenant profile))))
        (ok (equal '(("reader" . ("lookup-symbol"))) (profile-role-grants profile)))))))

(deftest-parametrize the-keyword-corporate-without-a-configuration-is-refused
    ((path) (:make) (:instantiate) (:defexpert) (:load) (:install) (:install-what-says-so)
     (:rollback) (:install-again))
  (with-corporate-maker ()
    (with-tmp-dir (tmp)
      (ok (%refused-p 'corporate-configuration-error '("corporate.oidc.issuer" "corporate.role-grants")
                      (lambda () (%corporate-by path tmp)))))))

(deftest an-unknown-profile-keyword-is-refused-by-install
  (with-corporate-maker ()
    (with-tmp-dir (tmp)
      (let ((packed (%packed-echo tmp :personal)))
        (ok (signals (install-expert packed :profile :corparate :llm (mock-llm))
                     'invalid-expert))))))

;;; What is served

(defun %domain-that-says-corporate (how)
  (let ((domain (make-echo-expert :backend (mock-llm) :name "says-corporate")))
    (setf (expert-profile domain)
          (ecase how
            (:keyword :corporate)
            (:kind (make-instance 'personal-profile :kind :corporate))))
    domain))

(deftest-parametrize what-says-corporate-is-not-served-without-a-login
    ((how host) (:keyword "127.0.0.1") (:keyword "localhost") (:keyword "::1") (:keyword "0.0.0.0")
     (:kind "127.0.0.1") (:kind "0.0.0.0"))
  (let ((domain (%domain-that-says-corporate how)))
    (dolist (insecure '(nil t))
      (ok (signals (serve-expert domain :transports '(:http) :host host :start nil
                                        :insecure-local insecure)
                   'serve-error)))
    (ok (signals (make-expert-app domain (expert-profile domain)) 'serve-error))))

(deftest a-corporate-expert-is-not-served-under-another-profile
  (with-tmp-dir (tmp)
    (let ((corporate (make-expert-domain
                      :name "corp" :profile (%memory-corporate tmp :config (%corporate-cfg))))
          (personal (make-echo-expert :backend (mock-llm) :name "personal")))
      (ok (signals (serve-expert corporate :transports '(:http) :profile :personal :start nil)
                   'serve-error)
          "no login")
      (ok (signals (make-expert-app personal (expert-profile corporate)) 'serve-error)
          "a login, and the grants of no profile"))))

;;; From the configuration to the answer of a server on loopback

(defun call-with-served-expert (domain function)
  "Serve DOMAIN over HTTP on a free loopback port and call FUNCTION with its URL."
  (let* ((http-server-protocol:*http-server-backend* nil)
         (http.async:*event-backend-maker* #'event-backend-libuv:make-libuv-backend)
         (http.p:*http-backend* (http.async:make-async-backend))
         (server (serve-session-server
                  (serve-expert domain :transports '(:http) :port 0)))
         (events (event-backend-libuv:make-libuv-backend))
         (loop (event-protocol:make-event-loop events)))
    (unwind-protect
         (event-protocol:with-event-backend (events)
           (event-protocol:with-event-loop-var (loop)
             (funcall function (format nil "http://127.0.0.1:~d"
                                       (http-server-protocol:server-port server)))))
      (event-protocol:close-event-loop events loop)
      (http-server-protocol:stop server))))

(defun %response-cookie (response)
  "The cookie RESPONSE sets, (name . value), or NIL."
  (let* ((header (http.p:response-header response "set-cookie"))
         (cookie (if (listp header) (first header) header))
         (equals (and cookie (position #\= cookie))))
    (and equals (cons (subseq cookie 0 equals)
                      (subseq cookie (1+ equals) (position #\; cookie))))))

(defun %log-in (url &rest claims)
  "The login of CLAIMS (see %CORPORATE-ID-TOKEN) with the made-up issuer
→ (values status session-cookie)."
  (let* ((login (http:get (format nil "~a/login" url) :max-redirects 0))
         (query (quri:uri-query-params
                 (quri:uri (http.p:response-header login "location"))))
         (back (http:get (format nil "~a/callback?state=~a&id_token=~a" url
                                 (quri:url-encode (cdr (assoc "state" query :test #'string=)))
                                 (apply #'%corporate-id-token
                                        :nonce (cdr (assoc "nonce" query :test #'string=))
                                        claims))
                         :max-redirects 0
                         :cookies (list (%response-cookie login)))))
    (values (http.p:response-status back) (%response-cookie back))))

(defun %mcp-over-http (url cookie method params &optional session)
  "→ (values status text session) of one MCP request."
  (let* ((response (http:post (format nil "~a/mcp" url)
                              :max-redirects 0
                              :content (format nil "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"~a\",\"params\":~a}"
                                               method params)
                              :cookies (and cookie (list cookie))
                              :headers `(("content-type" . "application/json")
                                         ("accept" . "application/json, text/event-stream")
                                         ,@(when session `(("mcp-session-id" . ,session))))))
         (body (http.p:response-body response)))
    (values (http.p:response-status response)
            (if (stringp body) body (map 'string #'code-char body))
            (http.p:response-header response "mcp-session-id"))))

(defun %call-tool-over-http (url cookie tool arguments)
  (multiple-value-bind (status text session)
      (%mcp-over-http url cookie "initialize"
                      "{\"protocolVersion\":\"2025-06-18\",\"capabilities\":{},\"clientInfo\":{\"name\":\"t\",\"version\":\"1\"}}")
    (if (= 200 status)
        (%mcp-over-http url cookie "tools/call"
                        (format nil "{\"name\":\"~a\",\"arguments\":~a}" tool arguments)
                        session)
        (values status text))))

(defun %corporate-domain-by (path)
  "A corporate domain made by PATH, with the tools of the cl-dev expert."
  (let ((domain (ecase path
                  (:expert.toml
                   (load-expert-config (%corporate-toml *corporate-section*) :llm (mock-llm)))
                  (:keyword
                   (make-expert-domain :name "corp" :profile :corporate :catalogue :cl-dev))
                  (:lisp
                   (make-expert-domain :name "corp" :catalogue :cl-dev
                                       :profile (make-corporate-profile
                                                 :config (%complete-config)))))))
    (cap:register-capability (expert-catalogue domain)
                             (cap:get-capability (make-cl-dev-catalogue) :lisp-dev))
    domain))

(deftest-parametrize a-corporate-configuration-holds-over-http
    ((path) (:expert.toml) (:keyword) (:lisp))
  (with-corporate-maker (:options (list :ldap-directory (%corporate-ldap))
                         :config (if (eq path :keyword)
                                     (%complete-config)
                                     (make-instance 'demiurge-config
                                                    :corporate-session-secret (%corporate-hs-key))))
    (call-with-served-expert
     (%corporate-domain-by path)
     (lambda (url)
       (flet ((call (cookie tool arguments)
                (%call-tool-over-http url cookie tool arguments)))
         (testing "no login, no access"
           (dolist (cookie '(nil ("demiurge_session" . "made-up")))
             (multiple-value-bind (status text)
                 (call cookie "lisp-dev/lookup-symbol" "{\"name\":\"car\"}")
               (ok (= 302 status))
               (ng (search "COMMON-LISP" text)))))
         (testing "another tenant or none, no access"
           (dolist (tenant '("globex" nil))
             (multiple-value-bind (status cookie) (%log-in url :tenant tenant)
               (ok (= 403 status))
               (ok (null cookie))))
           ;; cookies another service signed with the same secret
           (with-tmp-dir (tmp)
             (let ((globex (%memory-corporate tmp :tenant "globex")))
               (dolist (token (list (encode-session-cookie globex "alice" :tenant "globex"
                                                                          :roles '("reader"))
                                    (%cookie-without-a-tenant)))
                 (ok (= 302 (call (cons "demiurge_session" token)
                                  "lisp-dev/lookup-symbol" "{\"name\":\"car\"}")))))))
         (testing "a role with a grant, and only that"
           (multiple-value-bind (status cookie) (%log-in url)
             (ok (= 302 status))
             (ok (search "COMMON-LISP:CAR"
                         (nth-value 1 (call cookie "lisp-dev/lookup-symbol" "{\"name\":\"car\"}"))))
             (ok (search "not granted"
                         (nth-value 1 (call cookie "lisp-dev/search-corpus" "{\"query\":\"car\"}"))))))
         (testing "no role in the directory, no tool, whatever the token says"
           (multiple-value-bind (status cookie) (%log-in url :sub "mallory" :roles '("reader"))
             (ok (= 302 status))
             (ok (search "not granted"
                         (nth-value 1 (call cookie "lisp-dev/lookup-symbol" "{\"name\":\"car\"}")))))))))))
