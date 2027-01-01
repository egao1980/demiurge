;;;; A login with the corporate profile, and what its roles allow. The issuer and
;;;; the directory are made up and in this image. Loaded by run.lisp.

(in-package #:demiurge/corporate-demo)

(defvar *issuer-key*
  (format nil "~(~36r~)" (random (expt 36 48) (make-random-state t)))
  "What the made-up issuer signs with in this run.")

(defun directory-of-people ()
  (ldap-protocol:make-mock-ldap-directory
   :entries
   '(("dc=example,dc=com" ("objectClass" "domain") ("dc" "example"))
     ("cn=alice,ou=people,dc=example,dc=com"
      ("objectClass" "person") ("cn" "alice") ("uid" "alice")
      ("memberOf" "cn=readers,ou=groups,dc=example,dc=com"))
     ("cn=readers,ou=groups,dc=example,dc=com"
      ("objectClass" "groupOfNames") ("cn" "readers")
      ("member" "cn=alice,ou=people,dc=example,dc=com")))))

(defvar *nonce* nil "The nonce of the login in progress, which the issuer signs.")

(defun id-token ()
  (let ((now (cl-stack-jwt:unix-time)))
    (cl-stack-jwt:encode :hs256 *issuer-key*
                         `(("iss" . "https://idp.example") ("aud" . "app")
                           ("sub" . "alice") ("tenant" . "acme")
                           ("nonce" . ,*nonce*) ("iat" . ,now) ("exp" . ,(+ now 600)))
                         :headers '(("kid" . "k1")))))

(defun profile-with-issuer ()
  (let ((keys (cl-stack-oauth2:make-jwks-cache)))
    (cl-stack-oauth2:jwks-cache-put keys "k1" *issuer-key*)
    (make-profile (corporate-config)
                  :oidc-discovery (cl-stack-oauth2:parse-oidc-discovery
                                   "{\"issuer\": \"https://idp.example\",
\"authorization_endpoint\": \"https://idp.example/authorize\",
\"token_endpoint\": \"https://idp.example/token\",
\"jwks_uri\": \"https://idp.example/jwks\"}")
                  :oidc-jwks keys
                  :oidc-key *issuer-key*
                  :oidc-algorithms '("HS256")
                  :token-exchange (lambda (code profile)
                                    (declare (ignore code profile))
                                    (id-token))
                  :ldap-directory (directory-of-people))))

(defun request (app path &key cookie query)
  (let ((headers (make-hash-table :test #'equal)))
    (when cookie
      (setf (gethash "cookie" headers) cookie))
    (funcall app (list :request-method :get :path-info path :query-string query
                       :url-scheme :https :server-name "app.example"
                       :server-port 443 :headers headers))))

(defun cookie-of (response)
  (let ((set-cookie (getf (second response) :set-cookie)))
    (and set-cookie (subseq set-cookie 0 (position #\; set-cookie)))))

(defun query-of (response)
  (quri:uri-query-params (quri:uri (getf (second response) :location))))

(defun field (name alist)
  (cdr (assoc name alist :test #'string=)))

(defun try-operation (catalogue name &rest arguments)
  (handler-case
      (progn (apply #'capability-protocol:invoke-operation
                    (capability-protocol:get-capability catalogue :lisp-dev)
                    name arguments)
             (say "  ~(~a~) ran" name))
    (demiurge:capability-denied (condition)
      (say "  ~a" condition))))

(let* ((profile (profile-with-issuer))
       (domain (demiurge:make-expert-domain
                :name "cl-dev" :profile profile
                :catalogue (demiurge:make-cl-dev-catalogue :grant-compute t)))
       (app (demiurge/serve:make-expert-app domain profile))
       ;; the same middleware around an app that shows who asks
       (who (demiurge:wrap-profile-authentication
             (lambda (env)
               (declare (ignore env))
               (say "  ~a of tenant ~a, roles ~{~a~^, ~}" demiurge:*principal*
                    (demiurge:current-tenant) demiurge:*principal-roles*)
               (let ((catalogue (demiurge:catalogue-for-request domain)))
                 (try-operation catalogue 'demiurge:lookup-symbol "car")
                 (try-operation catalogue 'demiurge:run-tests "demiurge"))
               '(200 () ("")))
             profile)))
  (heading 5 "The app of an expert under it: a login first")
  (say "GET /healthz => ~a" (first (request app "/healthz")))
  (let ((answer (request app "/mcp")))
    (say "GET /mcp => ~a ~a" (first answer) (getf (second answer) :location)))
  (let* ((login (request who "/login"))
         (query (query-of login))
         (*nonce* (field "nonce" query)))
    (say "GET /login => ~a to ~a" (first login)
         (quri:uri-host (quri:uri (getf (second login) :location))))
    (say "GET /callback with a state nobody was given => ~a"
         (first (request who "/callback" :cookie (cookie-of login)
                                         :query "code=c&state=made-up")))
    (let ((back (request who "/callback"
                         :cookie (cookie-of login)
                         :query (format nil "code=c&state=~a"
                                        (quri:url-encode (field "state" query))))))
      (say "GET /callback => ~a, a session cookie: ~:[no~;yes~]" (first back)
           (cookie-of back))
      (heading 6 "The directory gives the role, the role what may be called")
      (request who "/" :cookie (cookie-of back)))))
