(in-package #:demiurge/tests)

;;; What a configuration that says corporate gives: the corporate profile with
;;; everything it says, or a condition that names what is missing (#168, #169).
;;; Issuer, directory and people are made up.

(defparameter *corporate-section*
  "[profile.corporate]
tenant.id = \"acme\"

[profile.corporate.oidc]
issuer = \"https://idp.example\"
client-id = \"app\"

[profile.corporate.ldap]
url = \"ldap://127.0.0.1:389\"
base-dn = \"dc=example,dc=com\"

[profile.corporate.ldap.group-role-map]
\"cn=readers,ou=groups,dc=example,dc=com\" = \"reader\"

[profile.corporate.role-grants]
reader = [\"lookup-symbol\"]
"
  "A complete [profile.corporate].")

(defun %replaced (text old new)
  "TEXT with the one OLD in it replaced; an OLD that is not there is an error in the test."
  (let ((at (search old text)))
    (assert at () "~s is not in the configuration" old)
    (concatenate 'string (subseq text 0 at) new (subseq text (+ at (length old))))))

(defun %corporate-toml (section &key (profile "kind = \"corporate\""))
  (%write-tmp-toml (format nil "[expert]~%name = \"corp\"~%catalogue = \"cl-dev\"~%~%[profile]~%~a~%~%~a"
                           profile section)))

(defun call-with-corporate-maker (function options &key secret config)
  "Call FUNCTION where every corporate profile is made with OPTIONS too, as a
deployment would give them: stores in memory, keys of the issuer, the directory."
  (let* ((*extensions* (copy-tree *extensions*))
         (log:*log-backend* log:*log-backend*)
         (tel:*telemetry-backend* tel:*telemetry-backend*)
         (tel:*tracer-provider* tel:*tracer-provider*)
         (obs:*observability-profile* obs:*observability-profile*)
         (*session-secret-environ* '())
         (*demiurge-config* (or config
                                (make-instance 'demiurge-config
                                               :corporate-session-secret secret)))
         (make (find-extension :profile :corporate)))
    (with-tmp-dir (tmp)
      (register-extension :profile :corporate
                          (lambda (&rest arguments)
                            (apply make
                                   (append arguments options
                                           (list :data-dir tmp
                                                 :force-recording t
                                                 :oidc-key (%corporate-hs-key)
                                                 :oidc-algorithms '("HS256")
                                                 :oidc-discovery
                                                 (oauth2:parse-oidc-discovery
                                                  *corporate-oidc-discovery-json*))))))
      (with-clean-registry
        (funcall function)))))

(defmacro with-corporate-maker ((&key options (secret '(%corporate-hs-key)) config)
                                &body body)
  `(call-with-corporate-maker (lambda () ,@body) ,options :secret ,secret :config ,config))

(defun %load-corporate (section &rest keys)
  (expert-profile (load-expert-config (apply #'%corporate-toml section keys)
                                      :llm (mock-llm))))

(defun %refusal (thunk)
  "→ (values condition text) of what THUNK signals, NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (error (condition)
      (values condition (princ-to-string condition)))))

(defun %refused-p (type mentioned thunk)
  "Does THUNK signal a TYPE whose text mentions every string of MENTIONED?"
  (multiple-value-bind (condition text) (%refusal thunk)
    (and condition (typep condition type)
         (every (lambda (part) (search part text)) mentioned))))

;;; #168: every value is read

(deftest-parametrize profile-corporate-is-read
    ((reader expected)
     (#'demiurge-config-corporate-oidc-issuer "https://idp.example")
     (#'demiurge-config-corporate-oidc-client-id "app")
     (#'demiurge-config-corporate-ldap-url "ldap://127.0.0.1:389")
     (#'demiurge-config-corporate-ldap-base-dn "dc=example,dc=com")
     (#'demiurge-config-corporate-ldap-group-role-map
      '(("cn=readers,ou=groups,dc=example,dc=com" . "reader")))
     (#'demiurge-config-corporate-otlp-endpoint "http://127.0.0.1:4318")
     (#'demiurge-config-corporate-tenant-id "acme")
     (#'demiurge-config-corporate-role-grants '(("reader" . ("lookup-symbol")))))
  (with-corporate-maker (:options (list :ldap-directory (%corporate-ldap)))
    (let ((profile (%load-corporate
                    (format nil "~a~%[profile.corporate.otlp]~%endpoint = \"http://127.0.0.1:4318\"~%"
                            *corporate-section*))))
      (ok (corporate-profile-p profile))
      (ok (equal expected (funcall reader (profile-config profile)))))))

(deftest profile-corporate-reaches-the-profile
  (with-corporate-maker (:options (list :ldap-directory (%corporate-ldap)))
    (let ((profile (%load-corporate *corporate-section*)))
      (ok (equal "acme" (profile-tenant profile)))
      (ok (equal '(("reader" . ("lookup-symbol"))) (profile-role-grants profile))))))

(deftest profile-corporate-postgres-is-read
  "The DSN reaches the maker of the profile; no server is there to connect to."
  (let ((*extensions* (copy-tree *extensions*))
        (*demiurge-config* (make-instance 'demiurge-config))
        (seen nil))
    (register-extension :profile :corporate
                        (lambda (&key config &allow-other-keys)
                          (setf seen (demiurge-config-corporate-postgres-dsn config))
                          (make-instance 'personal-profile)))
    (%refusal (lambda ()
                (%load-corporate
                 (format nil "~a~%[profile.corporate.postgres]~%dsn = \"postgres://db.example/demiurge\"~%"
                         *corporate-section*))))
    (ok (equal "postgres://db.example/demiurge" seen))))

;;; #168: nothing is ignored

(deftest-parametrize profile-corporate-with-a-mistake-is-refused
    ((old new mentioned)
     ("tenant.id = \"acme\"" "tennant.id = \"acme\"" '("tennant"))
     ("issuer =" "isuer =" '("isuer"))
     ("tenant.id = \"acme\"" "tenant.id = 42" '("profile.corporate.tenant.id"))
     ("tenant.id = \"acme\"" "tenant.id = \"\"" '("profile.corporate.tenant.id"))
     ("tenant.id = \"acme\"" "tenant = \"acme\"" '("profile.corporate.tenant"))
     ("issuer = \"https://idp.example\"" "issuer = \"\"" '("profile.corporate.oidc.issuer"))
     ("reader = [\"lookup-symbol\"]" "reader = 3" '("profile.corporate.role-grants.reader"))
     ("reader = [\"lookup-symbol\"]" "reader = [1]" '("profile.corporate.role-grants.reader"))
     ("reader = [\"lookup-symbol\"]" "reader = true" '("profile.corporate.role-grants.reader"))
     ("= \"reader\"" "= 1" '("profile.corporate.ldap.group-role-map")))
  (with-corporate-maker (:options (list :ldap-directory (%corporate-ldap)))
    (ok (%refused-p 'expert-config-error mentioned
                    (lambda ()
                      (%load-corporate (%replaced *corporate-section* old new)))))))

(deftest-parametrize profile-corporate-that-lacks-something-is-refused
    ((old new missing)
     ("issuer = \"https://idp.example\"" "" "corporate.oidc.issuer")
     ("client-id = \"app\"" "" "corporate.oidc.client-id")
     ;; no grants would be the whole catalogue for everybody who can log in
     ("reader = [\"lookup-symbol\"]" "" "corporate.role-grants")
     ((format nil "[profile.corporate.role-grants]~%reader = [\"lookup-symbol\"]") ""
      "corporate.role-grants")
     ("\"cn=readers,ou=groups,dc=example,dc=com\" = \"reader\"" ""
      "corporate.ldap.group-role-map"))
  (with-corporate-maker (:options (list :ldap-directory (%corporate-ldap)))
    (let ((condition (%refusal (lambda ()
                                 (%load-corporate (%replaced *corporate-section* old new))))))
      (ok (typep condition 'corporate-configuration-error))
      (ok (equal (list missing) (corporate-configuration-error-keys condition)))
      (ok (search missing (princ-to-string condition))))))

(deftest a-corporate-profile-with-nothing-said-names-all-that-is-missing
  (with-corporate-maker ()
    (ok (%refused-p 'corporate-configuration-error
                    '("corporate.oidc.issuer" "corporate.oidc.client-id" "corporate.role-grants")
                    (lambda () (%load-corporate ""))))))

(deftest profile-corporate-with-ldap-and-no-directory-is-refused
  (with-corporate-maker ()
    (ok (%refused-p 'corporate-configuration-error '("corporate.ldap.url")
                    (lambda () (%load-corporate *corporate-section*))))))

(deftest profile-corporate-with-ldap-and-no-address-is-refused
  (with-corporate-maker ()
    (let ((condition (%refusal (lambda ()
                                 (%load-corporate
                                  (%replaced *corporate-section*
                                             "url = \"ldap://127.0.0.1:389\"" ""))))))
      (ok (typep condition 'corporate-configuration-error))
      (ok (equal '("corporate.ldap.url") (corporate-configuration-error-keys condition))))))

(deftest profile-corporate-without-its-database-is-refused
  "Not SQLite in its place, and no password in the text."
  (with-corporate-maker (:options (list :ldap-directory (%corporate-ldap)))
    (multiple-value-bind (condition text)
        (%refusal (lambda ()
                    (%load-corporate
                     (format nil "~a~%[profile.corporate.postgres]~%dsn = \"postgres://demiurge:hunter2@127.0.0.1:1/demiurge\"~%"
                             *corporate-section*))))
      (ok (typep condition 'corporate-configuration-error))
      (ok (search "corporate.postgres.dsn" text))
      (ng (search "hunter2" text)))))

(deftest-parametrize profile-corporate-under-another-kind-is-refused
    ((profile section mentioned)
     ("" *corporate-section* '("profile.corporate" "kind"))
     ("kind = \"personal\"" *corporate-section* '("profile.corporate" "kind"))
     ("kind = \"corparate\"" "" '("corparate" "corporate" "personal")))
  (with-corporate-maker (:options (list :ldap-directory (%corporate-ldap)))
    (ok (%refused-p 'expert-config-error mentioned
                    (lambda () (%load-corporate section :profile profile))))))

(deftest-parametrize a-secret-in-the-file-is-not-repeated
    ((section)
     ("[profile.corporate.postgres]~%dsn = [\"postgres://demiurge:hunter2@h/db\"]")
     ("[profile.corporate.postgres]~%dsn = {url = \"hunter2\"}")
     ("[profile.corporate]~%postgres = \"postgres://demiurge:hunter2@h/db\"")
     ("[profile.corporate.session]~%secret = \"hunter2\"")
     ("[profile.corporate.ldap]~%bind-password = \"hunter2\"")
     ("[profile.corporate.oidc]~%client-secret = \"hunter2\""))
  (with-corporate-maker ()
    (multiple-value-bind (condition text)
        (%refusal (lambda () (%load-corporate (format nil section))))
      (ok (typep condition 'expert-config-error))
      (ng (search "hunter2" text))
      (ng (search "hunter2" (format nil "~s" (expert-config-error-issues condition)))))))

;;; What the file leaves open

(deftest profile-corporate-is-completed-from-the-configuration
  "The file first, then the configuration loaded in Lisp, then the environment."
  (with-corporate-maker (:options (list :ldap-directory (%corporate-ldap))
                         :config (make-instance 'demiurge-config
                                                :corporate-session-secret (%corporate-hs-key)
                                                :corporate-session-issuer "acme-demiurge"
                                                :corporate-tenant-id "globex"
                                                :corporate-oidc-client-id "from-lisp"))
    (with-local-envs '(("DEMIURGE_CORPORATE__OIDC__CLIENT_ID" . "from-environment")
                       ("DEMIURGE_CORPORATE__OTLP__ENDPOINT" . "http://127.0.0.1:4319"))
      (let* ((profile (%load-corporate (%replaced *corporate-section* "client-id = \"app\"" "")))
             (config (profile-config profile)))
        (ok (equal "acme" (demiurge-config-corporate-tenant-id config)) "the file")
        (ok (equal "from-lisp" (demiurge-config-corporate-oidc-client-id config)))
        (ok (equal "acme-demiurge" (corporate-profile-session-issuer profile)))
        (ok (equal "http://127.0.0.1:4319" (demiurge-config-corporate-otlp-endpoint config))
            "the environment")))))

(deftest a-completed-configuration-has-every-slot
  "A slot added to the class is to be copied too."
  (let* ((slots (mapcar #'closer-mop:slot-definition-name
                        (closer-mop:class-slots (find-class 'demiurge-config))))
         (config (make-instance 'demiurge-config)))
    (dolist (slot slots)
      (setf (slot-value config slot) (string slot)))
    (let ((copy (complete-corporate-config config)))
      (ng (eq copy config))
      (ok (equal '() (remove-if (lambda (slot) (equal (string slot) (slot-value copy slot)))
                                slots))))))

;;; On the way to a server

(deftest a-role-without-an-entry-has-no-operation
  (ok (null (role-allowed-ops '("nobody") '(("reader" . ("lookup-symbol"))))))
  (ok (null (role-allowed-ops '("reader") '(("reader")))))
  (ok (equal '("lookup-symbol")
             (role-allowed-ops '("reader") '(:reader ("lookup-symbol"))))))

(deftest-parametrize cli-does-not-serve-a-corporate-file-it-cannot-honour
    ((section mentioned)
     ("" "corporate.role-grants")
     (*corporate-section* "corporate.ldap.url")
     ((%replaced *corporate-section* "issuer" "isuer") "isuer"))
  (with-corporate-maker ()
    (let* ((started nil)
           (demiurge/cli:*serve-start* t)
           (demiurge/serve:*start-http-hook*
             (lambda (&rest arguments) (declare (ignore arguments)) (setf started t)))
           (exit nil)
           (text (with-output-to-string (*error-output*)
                   (setf exit (demiurge/cli:run-cli
                               (list "serve" "--config" (namestring (%corporate-toml section))
                                     "--transport" "ag-ui"))))))
      (ok (eql 1 exit))
      (ok (search mentioned text))
      (ng started))))
