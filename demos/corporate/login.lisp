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

(defvar *tenant* "acme" "The tenant the issuer says the person is of, or NIL: it says none.")

(defvar *person* "alice" "Who logs in.")

(defun id-token ()
  "The issuer says of everybody that they are a reader."
  (let ((now (cl-stack-jwt:unix-time)))
    (cl-stack-jwt:encode :hs256 *issuer-key*
                         `(("iss" . "https://idp.example") ("aud" . "app")
                           ("sub" . ,*person*)
                           ,@(when *tenant* `(("tenant" . ,*tenant*)))
                           ("roles" . #("reader"))
                           ("nonce" . ,*nonce*) ("iat" . ,now) ("exp" . ,(+ now 600)))
                         :headers '(("kid" . "k1")))))

(defun give-profiles-the-issuer ()
  "What a deployment adds in Lisp to every corporate profile: here the keys of the
made-up issuer and the directory of the people."
  (let ((make (demiurge:find-extension :profile :corporate))
        (keys (cl-stack-oauth2:make-jwks-cache)))
    (cl-stack-oauth2:jwks-cache-put keys "k1" *issuer-key*)
    (demiurge:register-extension
     :profile :corporate
     (lambda (&rest arguments)
       (unwind-protect
            (apply make
                   (append arguments
                           (list :data-dir (merge-pathnames "served/" *directory*)
                                 :force-recording t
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
         (setf log-protocol:*log-backend* nil))))))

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

(defun log-in (app)
  "The answer to the issuer's redirect back, for *PERSON* of *TENANT*."
  (let* ((login (request app "/login"))
         (query (query-of login))
         (*nonce* (field "nonce" query)))
    (request app "/callback" :cookie (cookie-of login)
                             :query (format nil "code=c&state=~a"
                                            (quri:url-encode (field "state" query))))))

(let* ((domain (progn
                 (give-profiles-the-issuer)
                 (demiurge:load-expert-config
                  (expert-toml "expert.toml" :more *ldap-section*))))
       (profile (demiurge:expert-profile domain))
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
  (capability-protocol:register-capability
   (demiurge:expert-catalogue domain)
   (capability-protocol:get-capability
    (demiurge:make-cl-dev-catalogue :grant-compute t) :lisp-dev))
  (heading 6 "An expert made from expert.toml: a login first")
  (say "=> a ~(~a~), tenant ~a, grants ~{~{~a: ~@{~a~^, ~}~}~^; ~}" (type-of profile)
       (demiurge:profile-tenant profile) (demiurge:profile-role-grants profile))
  (say "GET /healthz => ~a" (first (request app "/healthz")))
  (let ((answer (request app "/mcp")))
    (say "GET /mcp => ~a ~a" (first answer) (getf (second answer) :location)))
  (let ((login (request who "/login")))
    (say "GET /login => ~a to ~a" (first login)
         (quri:uri-host (quri:uri (getf (second login) :location))))
    (say "GET /callback with a state nobody was given => ~a"
         (first (request who "/callback" :cookie (cookie-of login)
                                         :query "code=c&state=made-up"))))
  (dolist (*tenant* '("globex" nil))
    (let ((back (log-in who)))
      (say "GET /callback, the issuer says ~:[no tenant~;~:*tenant ~a~] => ~a, a session cookie: ~:[no~;yes~]"
           *tenant* (first back) (cookie-of back))))
  (let ((back (log-in who)))
    (say "GET /callback, the issuer says tenant acme => ~a, a session cookie: ~:[no~;yes~]"
         (first back) (cookie-of back))
    (heading 7 "The directory gives the role, the role what may be called")
    (request who "/" :cookie (cookie-of back))
    (say "mallory is not in the directory; the issuer says that she is a reader:")
    (let ((*person* "mallory"))
      (request who "/" :cookie (cookie-of (log-in who))))))
