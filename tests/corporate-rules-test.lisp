(in-package #:demiurge/tests)

;;; The rules of a corporate profile (#192): one set, for a configuration that
;;; says corporate and for MAKE-CORPORATE-PROFILE called in Lisp. Issuer and
;;; directory are made up.

(defun %made-in-lisp (tmp config &rest arguments)
  "MAKE-CORPORATE-PROFILE with nothing given but CONFIG and ARGUMENTS."
  (apply #'make-corporate-profile :data-dir tmp :config config :force-recording t arguments))

(deftest-parametrize a-profile-made-in-lisp-that-lacks-something-is-refused
    ((lacks missing)
     ('(:corporate-oidc-issuer nil) '("corporate.oidc.issuer"))
     ('(:corporate-oidc-client-id nil) '("corporate.oidc.client-id"))
     ('(:corporate-role-grants nil) '("corporate.role-grants"))
     ('(:corporate-ldap-group-role-map nil) '("corporate.ldap.group-role-map"))
     ('(:corporate-oidc-issuer nil :corporate-role-grants nil)
      '("corporate.oidc.issuer" "corporate.role-grants")))
  (with-tmp-dir (tmp)
    (multiple-value-bind (condition text)
        (%refusal (lambda ()
                    (%made-in-lisp tmp (apply #'%complete-config lacks)
                                   :ldap-directory (%corporate-ldap))))
      (ok (typep condition 'corporate-configuration-error))
      (ok (equal missing (corporate-configuration-error-keys condition)))
      (ok (every (lambda (key) (search key text)) missing))
      (ng (search (%corporate-hs-key) text)))))

(deftest a-refusal-says-how-to-give-what-is-missing-in-lisp
  (with-tmp-dir (tmp)
    (ok (%refused-p 'corporate-configuration-error '(":role-grants" ":all")
                    (lambda ()
                      (%made-in-lisp tmp (%complete-config :corporate-role-grants nil)
                                     :ldap-directory (%corporate-ldap)))))
    (ok (%refused-p 'corporate-configuration-error '("corporate.ldap.url" ":ldap-directory")
                    (lambda () (%made-in-lisp tmp (%complete-config))))
        "ldap.url and no directory")))

(deftest every-tool-is-a-grant-with-a-name
  (with-tmp-dir (tmp)
    (flet ((rings (role)
             (%rings-in-expert-run tmp :grants '(("admin" . :all) ("reader" . ("lookup-symbol")))
                                       :principal "alice" :roles (list role))))
      (ok (= 1 (rings "admin")))
      (ok (zerop (rings "reader"))))))

(deftest a-config-made-in-lisp-is-completed-from-the-environment
  "As one that says corporate; what it says itself wins."
  (with-tmp-dir (tmp)
    (let ((*demiurge-config* nil)
          (*session-secret-environ* '()))
      ;; CLIENT-ID with a dash: CLIENT_ID is not read (#197)
      (with-local-envs `(("DEMIURGE_CORPORATE__OIDC__ISSUER" . "https://idp.example")
                         ("DEMIURGE_CORPORATE__OIDC__CLIENT-ID" . "app")
                         ("DEMIURGE_CORPORATE__TENANT__ID" . "globex")
                         ("DEMIURGE_CORPORATE__SESSION__SECRET" . ,(%corporate-hs-key)))
        (flet ((tenant (config)
                 (profile-tenant
                  (%made-in-lisp tmp config :role-grants '(("reader" . ("lookup-symbol")))))))
          (ok (equal "globex" (tenant nil)))
          (ok (equal "globex" (tenant (make-instance 'demiurge-config))))
          (ok (equal "acme" (tenant (make-instance 'demiurge-config
                                                   :corporate-tenant-id "acme")))))))))

;;; The database

(defclass half-a-postgres (sql-protocol:sql-backend)
  ((answers :initarg :answers :accessor answers))
  (:documentation "Stands for Postgres without pgvector: SQLite in memory, which has
no CREATE EXTENSION either. Answers ANSWERS times, then no more."))

(defmethod sql-protocol:backend-connect ((backend half-a-postgres) &key &allow-other-keys)
  (when (minusp (decf (answers backend)))
    (error "nobody answers at postgres://demiurge:hunter2@127.0.0.1/demiurge"))
  (sql-protocol:connect :driver :sqlite3 :database-name ":memory:"))

(defun call-with-half-a-postgres (answers function)
  (let ((sqlite (gethash :sqlite3 sql-protocol:*sql-driver-backends*))
        (sql-protocol:*sql-driver-backends* (make-hash-table)))
    (sql-protocol:register-sql-backend :sqlite3 sqlite)
    (sql-protocol:register-sql-backend :postgres
                                       (make-instance 'half-a-postgres :answers answers))
    (funcall function)))

(defun %with-database (tmp &rest arguments)
  (apply #'%made-in-lisp tmp
         (%complete-config :corporate-postgres-dsn
                           "postgres://demiurge:hunter2@127.0.0.1:1/demiurge")
         :ldap-directory (%corporate-ldap) arguments))

(defun %database-refusal (thunk)
  "Is THUNK refused for its database, with no SQLite file of TMP and no password?"
  (multiple-value-bind (condition text) (%refusal thunk)
    (and (typep condition 'corporate-configuration-error)
         (equal '("corporate.postgres.dsn") (corporate-configuration-error-keys condition))
         (not (search "hunter2" text))
         text)))

(deftest a-database-that-does-not-answer-is-refused-in-lisp
  (with-tmp-dir (tmp)
    (ok (%database-refusal (lambda () (%with-database tmp))))
    (ok (null (directory (merge-pathnames "*.sqlite" tmp))) "no SQLite in its place")
    (ok (%database-refusal
         (lambda ()
           (%with-database tmp
                           :journal (task:make-in-memory-journal)
                           :session-store (conv:make-in-memory-conversation-store)
                           :rag-store (rag-backend-memory:make-memory-vector-store))))
        "nor when no store would use it: leave the DSN out then")))

(deftest-parametrize a-database-that-stops-answering-is-refused
    ((answers) (0) (1) (2))
  (with-tmp-dir (tmp)
    (ok (%database-refusal
         (lambda () (call-with-half-a-postgres answers (lambda () (%with-database tmp))))))
    (ok (null (directory (merge-pathnames "*.sqlite" tmp))))))

(deftest postgres-without-pgvector-is-refused
  (with-tmp-dir (tmp)
    (let ((text (%database-refusal
                 (lambda () (call-with-half-a-postgres 10 (lambda () (%with-database tmp)))))))
      (ok (and text (search "pgvector" text)))
      (ok (and text (search ":rag-store" text)) "how to do without"))
    (ok (null (directory (merge-pathnames "*.sqlite" tmp))))
    (let ((store (rag-backend-memory:make-memory-vector-store)))
      (ok (eq store (profile-rag-store
                     (call-with-half-a-postgres
                      10 (lambda () (%with-database tmp :rag-store store)))))
          "a vector store given by name"))))

;;; Who is let in, and with which roles

(defun %session-of-login (profile &rest token)
  "Log in to an app behind PROFILE with an id token of the claims TOKEN.
→ (values status session), SESSION what the cookie says."
  (let ((app (wrap-corporate-auth (constantly '(200 () ("ok"))) profile)))
    (multiple-value-bind (state nonce cookie) (%oidc-start app)
      (destructuring-bind (status headers &rest body)
          (%oidc-finish app cookie "state" state
                        "id_token" (apply #'%corporate-id-token :nonce nonce token))
        (declare (ignore body))
        (let ((set-cookie (getf headers :set-cookie)))
          (values status
                  (and set-cookie
                       (decode-session-cookie
                        profile (subseq set-cookie (1+ (position #\= set-cookie))
                                        (position #\; set-cookie))))))))))

(defun %login-profile (tmp &rest arguments)
  (apply #'%memory-corporate tmp
         (append arguments
                 (list :oidc-key (%corporate-hs-key)
                       :oidc-discovery
                       (oauth2:parse-oidc-discovery *corporate-oidc-discovery-json*)))))

(deftest-parametrize a-named-tenant-lets-in-only-itself
    ((named-by tenant status)
     (:config "acme" 302) (:config "globex" 403) (:config nil 403)
     (:argument "acme" 302) (:argument "globex" 403) (:argument nil 403))
  (with-tmp-dir (tmp)
    (multiple-value-bind (got session)
        (%session-of-login
         (ecase named-by
           (:config (%login-profile tmp))
           (:argument (%login-profile tmp :config (%complete-config :corporate-tenant-id nil)
                                          :tenant "acme")))
         :tenant tenant)
      (ok (= status got))
      (ok (equal (and (= 302 status) "acme") (getf session :tenant))))))

(deftest-parametrize without-a-named-tenant-the-token-says-it
    ((tenant served) ("acme" "acme") ("globex" "globex") (nil "default"))
  (with-tmp-dir (tmp)
    (multiple-value-bind (status session)
        (%session-of-login
         (%login-profile tmp :config (%complete-config :corporate-tenant-id nil))
         :tenant tenant)
      (ok (= 302 status))
      (ok (equal served (getf session :tenant))))))

(defun %cookie-without-a-tenant ()
  "A session of another service with the same secret, which knows no tenants."
  (let ((now (jwt:unix-time)))
    (jwt:encode :hs256 (%corporate-hs-key)
                `(("sub" . "alice") ("roles" . #("reader"))
                  ("iat" . ,now) ("nbf" . ,now) ("exp" . ,(+ now 3600))
                  ("iss" . "demiurge") ("aud" . "demiurge-session"))
                :headers '(("kid" . "k1")))))

(deftest a-session-without-a-tenant-is-not-of-the-named-one
  (with-tmp-dir (tmp)
    (ok (null (decode-session-cookie (%login-profile tmp) (%cookie-without-a-tenant))))
    (ok (equal "default"
               (getf (decode-session-cookie
                      (%login-profile tmp :config (%complete-config :corporate-tenant-id nil))
                      (%cookie-without-a-tenant))
                     :tenant)))))

(deftest-parametrize a-directory-is-the-authority-on-roles
    ((directory sub roles)
     (t "alice" '("reader"))            ; what the token says is not added
     (t "mallory" '())                  ; nor taken when the directory has nobody
     (nil "alice" '("admin")))
  (with-tmp-dir (tmp)
    (multiple-value-bind (status session)
        (%session-of-login
         (if directory
             (%login-profile tmp)
             (%login-profile tmp :ldap-directory nil
                                 :config (%complete-config :corporate-ldap-url nil
                                                           :corporate-ldap-base-dn nil
                                                           :corporate-ldap-group-role-map nil)))
         :sub sub :roles '("admin"))
      (ok (= 302 status))
      (ok (equal roles (getf session :roles))))))
