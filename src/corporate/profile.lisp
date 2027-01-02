(in-package #:demiurge/corporate)

;;; Corporate deployment profile: OIDC + LDAP authz, tenant scope, Postgres
;;; when a DSN is present, OTLP observability. Tests run without Postgres
;;; (sqlite / memory fallbacks) and without a live IdP (canned discovery).

(defvar *oidc-http-fn* nil
  "Optional (lambda (url) json) for OIDC discovery / JWKS (tests).")

(defvar *oidc-token-exchange-fn* nil
  "Optional (lambda (code profile) id-token-string) (tests).")

(defparameter +default-oidc-login-ttl+ 600
  "Seconds a started OIDC login stays pending.")

(defclass corporate-profile (deployment-profile)
  ((tenant :initarg :tenant :accessor profile-tenant :initform "default")
   (one-tenant-p :initarg :one-tenant-p
                 :reader corporate-profile-one-tenant-p
                 :initform nil
                 :documentation "True: who is of another tenant than TENANT is not let in.")
   (oidc-discovery :initarg :oidc-discovery
                   :accessor corporate-profile-oidc-discovery
                   :initform nil)
   (oidc-jwks :initarg :oidc-jwks
              :accessor corporate-profile-oidc-jwks
              :initform nil)
   (oidc-http :initarg :oidc-http
              :accessor corporate-profile-oidc-http
              :initform nil)
   (oidc-key :initarg :oidc-key
             :accessor corporate-profile-oidc-key
             :initform nil)
   (oidc-algorithms :initarg :oidc-algorithms
                    :accessor corporate-profile-oidc-algorithms
                    :initform '("RS256"))
   (token-exchange :initarg :token-exchange
                   :accessor corporate-profile-token-exchange
                   :initform nil)
   (session-secret :initarg :session-secret
                   :accessor corporate-profile-session-secret
                   :initform nil)
   (session-kid :initarg :session-kid
                :accessor corporate-profile-session-kid
                :initform "k1")
   (session-keys :initarg :session-keys
                 :accessor corporate-profile-session-keys
                 :initform nil)
   (session-issuer :initarg :session-issuer
                   :accessor corporate-profile-session-issuer
                   :initform "demiurge")
   (session-audience :initarg :session-audience
                     :accessor corporate-profile-session-audience
                     :initform "demiurge-session")
   (insecure-local-p :initarg :insecure-local-p
                     :accessor corporate-profile-insecure-local-p
                     :initform nil)
   (ldap-directory :initarg :ldap-directory
                   :accessor corporate-profile-ldap-directory
                   :initform nil)
   (group-role-map :initarg :group-role-map
                   :accessor corporate-profile-group-role-map
                   :initform nil)
   (role-grants :initarg :role-grants
                :accessor corporate-profile-role-grants
                :initform nil)
   (pending :initarg :pending
            :accessor corporate-profile-pending
            :initform (make-hash-table :test #'equal))
   (oidc-login-ttl :initarg :oidc-login-ttl
                   :accessor corporate-profile-oidc-login-ttl
                   :initform +default-oidc-login-ttl+
                   :documentation "Seconds from /login within which /callback is accepted.")
   (migrate-directory :initarg :migrate-directory
                      :accessor corporate-profile-migrate-directory
                      :initform nil)
   (claim-sql :initarg :claim-sql
              :accessor corporate-profile-claim-sql
              :initform nil))
  (:default-initargs :kind :corporate))

(defun corporate-profile-p (x)
  (typep x 'corporate-profile))

;;; ---------------------------------------------------------------------------
;;; LDAP group → role
;;; ---------------------------------------------------------------------------

(defun %ldap-attr (entry name)
  (let ((attrs (and entry (ldap:ldap-entry-attributes entry))))
    (cdr (or (assoc name attrs :test #'string-equal)
             (assoc (string-downcase (string name)) attrs :test #'string-equal)))))

(defun %cn-of-dn (dn)
  (let* ((s (string dn))
         (comma (position #\, s))
         (head (if comma (subseq s 0 comma) s))
         (eq-pos (position #\= head)))
    (if eq-pos (subseq head (1+ eq-pos)) head)))

(defun %map-get (map key)
  (cond
    ((null map) nil)
    ((hash-table-p map)
     (or (gethash key map)
         (gethash (string-downcase (string key)) map)))
    ((listp map)
     (or (cdr (assoc key map :test #'string-equal))
         (getf map (intern (string-upcase (string key)) :keyword))))))

(defun ldap-groups-for-dn (directory dn &key base-dn)
  "memberOf on the entry plus groups under BASE-DN that list DN as member."
  (let ((groups nil))
    (when (and directory dn)
      (let ((hits (ignore-errors
                    (ldap:ldap-search directory :base dn :scope :base))))
        (dolist (val (%ldap-attr (first hits) "memberOf"))
          (push val groups)))
      (when (and base-dn (plusp (length (string base-dn))))
        (dolist (hit (or (ignore-errors
                           (ldap:ldap-search
                            directory
                            :base base-dn
                            :scope :sub
                            :filter `(:or (= "member" ,dn)
                                          (= "uniqueMember" ,dn))))
                         nil))
          (push (ldap:ldap-entry-dn hit) groups))))
    (remove-duplicates groups :test #'string-equal)))

(defun map-groups-to-roles (groups group-role-map)
  (let ((roles nil))
    (dolist (g groups)
      (let ((role (or (%map-get group-role-map g)
                      (%map-get group-role-map (%cn-of-dn g)))))
        (when role
          (push (string role) roles))))
    (remove-duplicates roles :test #'string-equal)))

(defun %principal-dn (profile subject)
  (let* ((dir (corporate-profile-ldap-directory profile))
         (base (and (profile-config profile)
                    (demiurge-config-corporate-ldap-base-dn
                     (profile-config profile))))
         (hits (and dir
                    (ignore-errors
                      (ldap:ldap-search
                       dir
                       :base (or base "")
                       :scope :sub
                       :filter `(:or (= "uid" ,subject)
                                     (= "cn" ,subject)
                                     (= "mail" ,subject)))))))
    (if hits
        (ldap:ldap-entry-dn (first hits))
        (if (and base (plusp (length (string base))))
            (format nil "cn=~a,~a" subject base)
            (format nil "cn=~a" subject)))))

(defun resolve-principal-roles (profile subject &optional claims)
  "The roles of SUBJECT. A directory is the authority: whom it gives no role has
none, whatever the token claims. Without one, the roles or groups of CLAIMS."
  (let ((dir (corporate-profile-ldap-directory profile))
        (cfg (profile-config profile)))
    (if dir
        (map-groups-to-roles
         (ldap-groups-for-dn dir (%principal-dn profile subject)
                             :base-dn (and cfg (demiurge-config-corporate-ldap-base-dn cfg)))
         (or (corporate-profile-group-role-map profile)
             (and cfg (demiurge-config-corporate-ldap-group-role-map cfg))))
        (as-string-list (or (cdr (assoc "roles" claims :test #'string=))
                            (cdr (assoc "groups" claims :test #'string=)))))))

;;; ---------------------------------------------------------------------------
;;; Postgres DSN + SKIP LOCKED claim
;;; ---------------------------------------------------------------------------

(defun parse-postgres-dsn (dsn)
  "Parse postgres://user:pass@host:port/db → sql-protocol connect keys."
  (let ((s (string-trim '(#\Space) (or (and dsn (string dsn)) ""))))
    (when (plusp (length s))
      (let* ((rest (cond
                     ((and (>= (length s) 11)
                           (string-equal s "postgres://" :end1 11))
                      (subseq s 11))
                     ((and (>= (length s) 13)
                           (string-equal s "postgresql://" :end1 13))
                      (subseq s 13))
                     (t s)))
             (qpos-rest (position #\? rest))
             (rest (if qpos-rest (subseq rest 0 qpos-rest) rest))
             (at (position #\@ rest))
             (userinfo (and at (subseq rest 0 at)))
             (hostpart (if at (subseq rest (1+ at)) rest))
             (slash (position #\/ hostpart))
             (auth (if slash (subseq hostpart 0 slash) hostpart))
             (path (and slash (subseq hostpart (1+ slash))))
             (colon-h (position #\: auth :from-end t))
             (ipv6 (and (plusp (length auth)) (char= (char auth 0) #\[)))
             (host (cond
                     (ipv6
                      (let ((rb (position #\] auth)))
                        (if rb (subseq auth 1 rb) auth)))
                     (colon-h (subseq auth 0 colon-h))
                     (t auth)))
             (port (cond
                     (ipv6
                      (let ((rb (position #\] auth)))
                        (if (and rb (< (1+ rb) (length auth))
                                 (char= (char auth (1+ rb)) #\:))
                            (parse-integer (subseq auth (+ rb 2)) :junk-allowed t)
                            5432)))
                     (colon-h
                      (or (parse-integer (subseq auth (1+ colon-h))
                                         :junk-allowed t)
                          5432))
                     (t 5432)))
             (colon-u (and userinfo (position #\: userinfo))))
        (list :host (if (plusp (length host)) host "127.0.0.1")
              :port port
              :database-name (if (and path (plusp (length path))) path "postgres")
              :username (and userinfo
                             (if colon-u (subseq userinfo 0 colon-u) userinfo))
              :password (and userinfo colon-u (subseq userinfo (1+ colon-u))))))))

(defun postgres-claimable-lease-sql (&optional (lease-table "task_lease"))
  "Postgres worker-lease SELECT … FOR UPDATE SKIP LOCKED.
   task-backend-sql CLAIM-TASK stays SQLite-friendly; this is local."
  (format nil "SELECT task_id, worker_id, lease_until, heartbeat_at, status
 FROM ~a
 WHERE (lease_until IS NULL OR lease_until < ?)
   AND (status IS NULL OR status IN ('new', 'running', 'waiting'))
 ORDER BY task_id
 LIMIT 1
 FOR UPDATE SKIP LOCKED"
          lease-table))

(defun claim-task-postgres (journal worker-id &key (now (get-universal-time))
                                               (lease-seconds 30)
                                               (lease-table nil))
  "Claim one task using SKIP LOCKED. JOURNAL must have a sql-protocol connection."
  (check-type worker-id string)
  (let* ((table (or lease-table
                    (ignore-errors (tbsql:sql-journal-lease-table journal))
                    "task_lease"))
         (sql (postgres-claimable-lease-sql table))
         (conn (tbsql:sql-journal-connection journal))
         (row (sql-protocol:fetch
               (sql-protocol:execute conn sql (list now)))))
    (when row
      (let ((task-id (or (getf row :task_id) (getf row :|TASK_ID|)))
            (until (+ now lease-seconds)))
        (sql-protocol:execute
         conn
         (format nil "UPDATE ~a SET worker_id = ?, lease_until = ?, heartbeat_at = ?
 WHERE task_id = ?"
                 table)
         (list worker-id until now task-id))
        task-id))))

;;; ---------------------------------------------------------------------------
;;; Storage helpers
;;; ---------------------------------------------------------------------------

(defun %open-postgres-connection (dsn)
  (let ((keys (parse-postgres-dsn dsn)))
    (when keys
      (ignore-errors
        (apply #'sql-protocol:connect :driver :postgres keys)))))

(defun %tenant-ident (tenant)
  (let ((s (substitute #\_ #\- (string-downcase (string (or tenant "default"))))))
    (unless (and (plusp (length s))
                 (alpha-char-p (char s 0))
                 (every (lambda (c) (or (alphanumericp c) (char= c #\_))) s))
      (error 'tenant-isolation-error
             :expected tenant
             :actual s
             :reference tenant
             :message (format nil "invalid tenant identifier ~S" tenant)))
    s))

(defun %tenant-migrations (conn tenant)
  (when tenant
    (let* ((ident (%tenant-ident tenant))
           (dir (sql-migrate:make-script-directory
                 :version-table (format nil "~a_sql_migrate_version" ident))))
      (csql:make-session-revision dir)
      ;; both register a revision 0001: the second is a duplicate
      (handler-case (tbsql:make-journal-revision dir)
        (sql-migrate:migrate-error () nil))
      (when conn
        (ignore-errors
          (sql-protocol:execute
           conn (format nil "CREATE SCHEMA IF NOT EXISTS ~a" ident)))
        (ignore-errors
          (sql-protocol:execute
           conn (format nil "SET search_path TO ~a, public" ident))))
      dir)))

(defun %open-corporate-connection (cfg)
  "A Postgres connection of CFG, or NIL when it names no database. Signals
CORPORATE-CONFIGURATION-ERROR when nothing answers there."
  (let ((dsn (demiurge-config-corporate-postgres-dsn cfg)))
    (when dsn
      (or (%open-postgres-connection dsn)
          ;; The reason is left out: it may repeat the DSN, and that a password.
          (%refuse-configuration
           '("corporate.postgres.dsn")
           "no connection to the database of corporate.postgres.dsn: start it or ~
                            correct the DSN, or leave it out to keep the data in SQLite files")))))

(defun %open-corporate-session-store (conn root)
  "In the database of CONN, or without one in a SQLite file under ROOT."
  (if conn
      (csql:make-sql-session-store :connection conn)
      (open-sqlite-session-store (merge-pathnames "sessions.sqlite" root))))

(defun %open-corporate-journal (conn root)
  (if conn
      (tbsql:make-sql-task-journal :connection conn :ensure-schema t)
      (open-sqlite-journal (merge-pathnames "journal.sqlite" root))))

(defun %open-corporate-rag (conn root)
  (if conn
      (rag-backend-hybrid:make-hybrid-store
       :vector-store
       (handler-case (rag-backend-pgvector:make-pgvector-store :connection conn)
         (error ()
           (%refuse-configuration
            '("corporate.postgres.dsn")
            "no vector store in the database of corporate.postgres.dsn: it needs ~
                             the extension pgvector (CREATE EXTENSION vector) and a user who ~
                             may use it; or give a vector store to make-corporate-profile ~
                             as :rag-store"))))
      (open-sqlite-rag-store (merge-pathnames "rag.sqlite" root))))

(defconstant +min-session-secret-length+ 32
  "HS256 session secrets must be at least 256 bits (32 octets).")

(defparameter +forbidden-session-secrets+
  '("demiurge-corporate-dev" "changeme" "secret" "password")
  "Known default / placeholder secrets that must never ship.")

(defparameter +default-session-issuer+ "demiurge")
(defparameter +default-session-audience+ "demiurge-session")
(defparameter +default-session-kid+ "k1")

(defvar *session-secret-environ* :process
  "Where to read session-secret env vars.
   :PROCESS → UIOP:GETENV; an alist → those pairs; NIL → no env.")

(defun %env-lookup (name)
  (cond
    ((eq *session-secret-environ* :process)
     (uiop:getenv name))
    ((listp *session-secret-environ*)
     (cdr (assoc name *session-secret-environ* :test #'string=)))
    (t nil)))

(defun %nonempty-secret (value)
  (and value (plusp (length (string value))) (string value)))

(defun session-secret-weakness (secret)
  "Keyword classifying SECRET, or NIL when it is acceptable."
  (let ((s (and secret (string secret))))
    (cond
      ((or (null s) (zerop (length (string-trim '(#\Space #\Tab #\Newline) s))))
       :missing)
      ((find s +forbidden-session-secrets+ :test #'string=) :default)
      ((< (length s) +min-session-secret-length+) :short)
      (t nil))))

(defun strong-session-secret-p (secret)
  (null (session-secret-weakness secret)))

(defun assert-strong-session-secret (secret)
  "Signal WEAK-SESSION-SECRET unless SECRET is strong. USE-VALUE to supply one."
  (let ((why (session-secret-weakness secret)))
    (if (null why)
        (string secret)
        (restart-case
            (error 'weak-session-secret
                   :provided why
                   :message (format nil "refusing corporate startup (~A secret)" why))
          (use-value (value)
            :report "Use a supplied session secret"
            (assert-strong-session-secret value))))))

(defun resolve-session-secret (cfg &optional explicit)
  "EXPLICIT > CFG > *DEMIURGE-CONFIG* > env. Never falls back to a default."
  (or (%nonempty-secret explicit)
      (%nonempty-secret (and cfg (demiurge-config-corporate-session-secret cfg)))
      (%nonempty-secret (and *demiurge-config*
                             (not (eq cfg *demiurge-config*))
                             (demiurge-config-corporate-session-secret
                              *demiurge-config*)))
      (%nonempty-secret (%env-lookup "DEMIURGE_CORPORATE__SESSION__SECRET"))
      (%nonempty-secret (%env-lookup "DEMIURGE_SESSION_SECRET"))))

(defun %session-keys-from (kid secret prev-kid prev-secret extra)
  (let ((keys (copy-list extra)))
    (when (and prev-kid prev-secret (plusp (length (string prev-secret))))
      (push (cons (string prev-kid) (string prev-secret)) keys))
    (push (cons (or kid +default-session-kid+) secret) keys)
    (remove-duplicates keys :key #'car :test #'equal)))

(defmethod initialize-instance :after ((profile corporate-profile) &key)
  (setf (corporate-profile-session-secret profile)
        (assert-strong-session-secret (corporate-profile-session-secret profile)))
  (unless (corporate-profile-session-kid profile)
    (setf (corporate-profile-session-kid profile) +default-session-kid+))
  (unless (corporate-profile-session-issuer profile)
    (setf (corporate-profile-session-issuer profile) +default-session-issuer+))
  (unless (corporate-profile-session-audience profile)
    (setf (corporate-profile-session-audience profile) +default-session-audience+))
  (unless (corporate-profile-session-keys profile)
    (setf (corporate-profile-session-keys profile)
          (list (cons (corporate-profile-session-kid profile)
                      (corporate-profile-session-secret profile))))))

(defun %refuse-configuration (keys control &rest arguments)
  (error 'corporate-configuration-error
         :keys keys
         :message (apply #'format nil control arguments)))

(defun %check-configuration (cfg &key directory group-role-map role-grants)
  "Signal CORPORATE-CONFIGURATION-ERROR unless CFG, with what the caller gives
beside it, makes a profile that lets somebody in and restricts what they call."
  (let* ((url (demiurge-config-corporate-ldap-url cfg))
         (group-role-map (or group-role-map
                             (demiurge-config-corporate-ldap-group-role-map cfg)))
         (ldap (or url directory group-role-map
                   (demiurge-config-corporate-ldap-base-dn cfg)))
         (missing ; (key . how to give it in Lisp)
           (append
            (unless (demiurge-config-corporate-oidc-issuer cfg)
              '(("corporate.oidc.issuer")))
            (unless (demiurge-config-corporate-oidc-client-id cfg)
              '(("corporate.oidc.client-id")))
            (when (and ldap (not (or url directory)))
              '(("corporate.ldap.url" . ":ldap-directory")))
            (when (and ldap (not group-role-map))
              '(("corporate.ldap.group-role-map" . ":group-role-map")))
            ;; without grants every role could call everything
            (unless (or role-grants (demiurge-config-corporate-role-grants cfg))
              '(("corporate.role-grants"
                 . ":role-grants, role -> operations, :all for every operation"))))))
    (when missing
      (%refuse-configuration (mapcar #'car missing)
                             "~:{~a~@[ (in Lisp also ~a)~]~:^, ~} ~:[is~;are~] missing in expert.toml ~
                                  ([profile.corporate]), in the loaded configuration ~
                                  and in the environment (DEMIURGE_CORPORATE__...)"
                             (loop for (key . in-lisp) in missing collect (list key in-lisp))
                             (rest missing)))
    (when (and url (not directory))
      (%refuse-configuration
       '("corporate.ldap.url")
       "corporate.ldap.url is set, and nothing here opens an LDAP directory from it: ~
    give the directory to make-corporate-profile as :ldap-directory, or leave ~
    corporate.ldap out and take the roles from the token"))
    cfg))

(defun %make-corporate-profile (&key data-dir config journal session-store
                                  chunker rag-store llm-catalog default-model
                                  skill-store (require-hitl-p nil)
                                  tenant
                                  oidc-discovery oidc-jwks oidc-http oidc-key
                                  oidc-algorithms (oidc-login-ttl +default-oidc-login-ttl+)
                                  token-exchange session-secret
                                  session-kid session-keys session-issuer
                                  session-audience previous-secret previous-kid
                                  insecure-local-p
                                  ldap-directory group-role-map role-grants
                                  (force-recording nil))
  "Sessions, journal and pgvector in Postgres when CONFIG has a DSN; else in SQLite
   files. A store given is used instead.
   Applies corporate observability (FORCE-RECORDING for tests).
   SESSION-SECRET must be a strong external value (arg / config / env).
   What is missing in CONFIG and the arguments, or cannot be done, is a
   CORPORATE-CONFIGURATION-ERROR. With a tenant named, by TENANT or CONFIG, nobody
   of another tenant or of none is let in."
  (let* ((cfg (%check-configuration config :directory ldap-directory
                                           :group-role-map group-role-map
                                           :role-grants role-grants))
         (root (uiop:ensure-directory-pathname
                (or data-dir (default-data-dir cfg))))
         (named-tenant (or tenant (demiurge-config-corporate-tenant-id cfg)))
         (tenant (or named-tenant "default"))
         (*tenant* tenant)
         (secret (assert-strong-session-secret
                  (resolve-session-secret cfg session-secret)))
         (kid (or session-kid
                  (demiurge-config-corporate-session-kid cfg)
                  +default-session-kid+))
         (prev-secret (or previous-secret
                          (demiurge-config-corporate-session-previous-secret cfg)))
         (prev-kid (or previous-kid
                       (demiurge-config-corporate-session-previous-kid cfg)
                       "k0"))
         (keys (or session-keys
                   (%session-keys-from kid secret prev-kid prev-secret nil)))
         (issuer (or session-issuer
                     (demiurge-config-corporate-session-issuer cfg)
                     +default-session-issuer+))
         (audience (or session-audience
                       (demiurge-config-corporate-session-audience cfg)
                       +default-session-audience+))
         (insecure (or insecure-local-p
                       (demiurge-config-corporate-insecure-local cfg)))
         (connections '())
         (profile nil))
    (flet ((connect ()
             (let ((conn (%open-corporate-connection cfg)))
               (when conn (push conn connections))
               conn)))
      (unwind-protect
           (let ((conn (connect)))
             (ensure-directories-exist root)
             (obs:apply-corporate-observability
              :endpoint (demiurge-config-corporate-otlp-endpoint cfg)
              :force-recording force-recording)
             (let* ((migrate (%tenant-migrations conn tenant))
                    (sessions (or session-store
                                  (%open-corporate-session-store (connect) root)))
                    (journal (or journal (%open-corporate-journal (connect) root)))
                    (rag (or rag-store (%open-corporate-rag (connect) root))))
               (setf profile
                     (make-instance 'corporate-profile
                                    :kind :corporate
                                    :data-dir (namestring root)
                                    :config cfg
                                    :tenant tenant
                                    :one-tenant-p (and named-tenant t)
                                    :session-store sessions
                                    :journal journal
                                    :chunker (or chunker
                                                 (rag-backend-text:make-recursive-character-chunker
                                                  :size 1000 :overlap 200))
                                    :rag-store rag
                                    :llm-catalog (or llm-catalog (build-llm-catalog cfg))
                                    :default-model (or default-model
                                                       (demiurge-config-llm-default-model cfg))
                                    :skill-store skill-store
                                    :require-hitl-p require-hitl-p
                                    :oidc-discovery oidc-discovery
                                    :oidc-jwks oidc-jwks
                                    :oidc-http oidc-http
                                    :oidc-key oidc-key
                                    :oidc-algorithms (or oidc-algorithms '("RS256"))
                                    :oidc-login-ttl oidc-login-ttl
                                    :token-exchange token-exchange
                                    :session-secret secret
                                    :session-kid kid
                                    :session-keys keys
                                    :session-issuer issuer
                                    :session-audience audience
                                    :insecure-local-p (and insecure t)
                                    :ldap-directory ldap-directory
                                    :group-role-map
                                    (or group-role-map
                                        (demiurge-config-corporate-ldap-group-role-map cfg))
                                    :role-grants
                                    (or role-grants
                                        (demiurge-config-corporate-role-grants cfg))
                                    :migrate-directory migrate
                                    :claim-sql (postgres-claimable-lease-sql "task_lease")
                                    :pending (make-hash-table :test #'equal)))))
        ;; a refused profile leaves no connection behind
        (unless profile
          (dolist (conn connections)
            (ignore-errors (sql-protocol:disconnect conn))))))))

;;; ---------------------------------------------------------------------------
;;; OIDC middleware (Clack)
;;; ---------------------------------------------------------------------------

(defun %header (env name)
  (let ((headers (getf env :headers)))
    (cond
      ((hash-table-p headers)
       (or (gethash name headers)
           (gethash (string-downcase name) headers)))
      ((listp headers)
       (or (getf headers (intern (string-upcase (substitute #\- #\_ name))
                                 :keyword))
           (cdr (assoc name headers :test #'string-equal))))
      (t nil))))

(defun %url-decode (s)
  (with-output-to-string (o)
    (loop with i = 0
          while (< i (length s))
          for c = (char s i)
          do (cond
               ((char= c #\+)
                (write-char #\Space o)
                (incf i))
               ((and (char= c #\%) (>= (length s) (+ i 3)))
                (write-char (code-char
                             (parse-integer s :start (1+ i) :end (+ i 3)
                                            :radix 16))
                            o)
                (incf i 3))
               (t
                (write-char c o)
                (incf i))))))

(defun %parse-query (qs)
  (when (and qs (plusp (length qs)))
    (mapcar (lambda (pair)
              (let ((eq-pos (position #\= pair)))
                (if eq-pos
                    (cons (subseq pair 0 eq-pos)
                          (%url-decode (subseq pair (1+ eq-pos))))
                    (cons pair ""))))
            (uiop:split-string qs :separator '(#\&)))))

(defun %parse-cookies (header)
  (when (and header (plusp (length header)))
    (mapcar (lambda (pair)
              (let* ((s (string-trim '(#\Space) pair))
                     (eq-pos (position #\= s)))
                (if eq-pos
                    (cons (subseq s 0 eq-pos) (subseq s (1+ eq-pos)))
                    (cons s ""))))
            (uiop:split-string header :separator '(#\;)))))

(defun %cookie (env name)
  (or (getf (getf env :cookies) (intern (string-upcase name) :keyword))
      (cdr (assoc name (%parse-cookies (%header env "cookie"))
                  :test #'string-equal))))

(defun %request-host (env)
  (or (%header env "host")
      (let ((server (getf env :server-name))
            (port (getf env :server-port)))
        (if (and server port)
            (format nil "~a:~a" server port)
            (or server "127.0.0.1")))))

(defun %callback-uri (env)
  (let ((scheme (or (getf env :url-scheme) :http)))
    (format nil "~a://~a/callback"
            (string-downcase (string scheme))
            (%request-host env))))

(defun %ensure-oidc-discovery (profile)
  (or (corporate-profile-oidc-discovery profile)
      (let* ((cfg (profile-config profile))
             (issuer (and cfg (demiurge-config-corporate-oidc-issuer cfg)))
             (http (or (corporate-profile-oidc-http profile) *oidc-http-fn*)))
        (when issuer
          (setf (corporate-profile-oidc-discovery profile)
                (if http
                    (oauth2:fetch-oidc-discovery issuer :http http)
                    (oauth2:fetch-oidc-discovery issuer)))))))

(defun %jwt-claim (claims key)
  (or (cdr (assoc key claims :test #'string=))
      (cdr (assoc key claims :test #'equalp))))

(defun %claim-unix (claims key)
  (let ((v (%jwt-claim claims key)))
    (cond
      ((integerp v) v)
      ((and (realp v) (not (complexp v))) (truncate v))
      ((stringp v) (parse-integer v :junk-allowed t))
      (t nil))))

(defun %aud-matches-p (expected aud)
  (let ((want (string expected)))
    (cond
      ((null aud) nil)
      ((stringp aud) (string= want aud))
      ((or (vectorp aud) (listp aud))
       (some (lambda (x) (string= want (string x))) (coerce aud 'list)))
      (t nil))))

(defun %session-key-for-kid (profile kid)
  (let* ((keys (corporate-profile-session-keys profile))
         (from-keys (and kid (cdr (assoc kid keys :test #'equal)))))
    (or from-keys
        (and (or (null kid)
                 (equal kid (corporate-profile-session-kid profile)))
             (corporate-profile-session-secret profile)))))

(defun %session-claims-valid-p (profile claims &key (now (jwt:unix-time)))
  "Require exp/iat/nbf + matching iss/aud. Missing or stale → NIL."
  (let ((exp (%claim-unix claims "exp"))
        (iat (%claim-unix claims "iat"))
        (nbf (%claim-unix claims "nbf"))
        (iss (%jwt-claim claims "iss"))
        (aud (%jwt-claim claims "aud"))
        (want-iss (or (corporate-profile-session-issuer profile)
                      +default-session-issuer+))
        (want-aud (or (corporate-profile-session-audience profile)
                      +default-session-audience+)))
    (and (numberp exp) (< now exp)
         (numberp iat) (<= iat now)
         (numberp nbf) (<= nbf now)
         (stringp iss) (string= (string iss) (string want-iss))
         (%aud-matches-p want-aud aud))))

(defun encode-session-cookie (profile subject &key tenant roles
                                         (now (jwt:unix-time))
                                         (ttl 86400)
                                         exp iat nbf iss aud)
  "Compact JWT for the session cookie. Signed with the current kid."
  (let ((kid (or (corporate-profile-session-kid profile) +default-session-kid+))
        (secret (corporate-profile-session-secret profile)))
    (jwt:encode
     :hs256 secret
     `(("sub" . ,subject)
       ("tenant" . ,(or tenant (profile-tenant profile) "default"))
       ("roles" . ,(coerce (or roles #()) 'vector))
       ("iat" . ,(or iat now))
       ("nbf" . ,(or nbf now))
       ("exp" . ,(or exp (+ now ttl)))
       ("iss" . ,(or iss
                     (corporate-profile-session-issuer profile)
                     +default-session-issuer+))
       ("aud" . ,(or aud
                     (corporate-profile-session-audience profile)
                     +default-session-audience+)))
     :headers `(("kid" . ,kid)))))

(defun %tenant-of-claims (profile claims)
  "The tenant that who has CLAIMS is served in, or NIL: not let in. A profile with a
named tenant serves who claims that one; one without serves each in the tenant
claimed, and who claims none in the default one."
  (let ((claimed (%jwt-claim claims "tenant"))
        (tenant (profile-tenant profile)))
    (if (corporate-profile-one-tenant-p profile)
        (and (equal claimed tenant) tenant)
        (or claimed tenant "default"))))

(defun decode-session-cookie (profile token)
  "Verify signature (current or previous kid), claims and tenant. NIL if rejected."
  (when (and token (plusp (length (string token))))
    (handler-case
        (multiple-value-bind (unverified-claims header)
            (jwt:inspect-token token)
          (declare (ignore unverified-claims))
          (let* ((kid (%jwt-claim header "kid"))
                 (key (%session-key-for-kid profile kid)))
            (unless key
              (return-from decode-session-cookie nil))
            (multiple-value-bind (claims hdr)
                (jwt:decode :hs256 key token)
              (declare (ignore hdr))
              (let ((tenant (%tenant-of-claims profile claims)))
                (when (and tenant (%session-claims-valid-p profile claims))
                  (list :subject (%jwt-claim claims "sub")
                        :tenant tenant
                        :roles (as-string-list (%jwt-claim claims "roles"))
                        :kid kid))))))
      (error () nil))))

(defun %encode-session-cookie (profile subject tenant roles)
  (encode-session-cookie profile subject :tenant tenant :roles roles))

(defun %decode-session-cookie (profile token)
  (decode-session-cookie profile token))

(defun %session-from-request (env profile)
  (let* ((raw (%cookie env "demiurge_session"))
         (sess (and raw (%decode-session-cookie profile raw))))
    (when sess
      (assert-tenant-scope
       (format nil "tenant/~a/session/~a"
               (getf sess :tenant)
               (or (getf sess :subject) "anon"))
       (getf sess :tenant))
      sess)))

(defun session-cookie-header (token &key (secure t))
  "HttpOnly + SameSite=Lax. SECURE T (production) adds the Secure attribute."
  (format nil "demiurge_session=~a; Path=/; HttpOnly; SameSite=Lax~:[~;; Secure~]"
          token secure))

(defun %set-cookie-header (token &optional profile)
  (session-cookie-header
   token
   :secure (not (and profile (corporate-profile-insecure-local-p profile)))))

(defun %redirect (location &optional set-cookie)
  (if set-cookie
      `(302 (:location ,location
             :set-cookie ,set-cookie
             :content-type "text/plain; charset=utf-8")
            ("redirect"))
      `(302 (:location ,location :content-type "text/plain; charset=utf-8")
            ("redirect"))))

(defun %auth-challenge (profile env)
  (declare (ignore env))
  (let* ((cfg (profile-config profile))
         (issuer (and cfg (demiurge-config-corporate-oidc-issuer cfg))))
    (if issuer
        (%redirect "/login")
        '(401 (:content-type "text/plain; charset=utf-8") ("unauthorized")))))

(defvar *pending-logins-lock* (bt2:make-lock :name "demiurge-pending-logins")
  "Guards every profile's pending table: /login and /callback run on server threads.")

(defun %login-cookie-name (state)
  "The cookie that ties STATE to the browser that asked for it. One per login, so
two tabs, or a page and its favicon, do not replace each other's."
  (format nil "demiurge_login_~a" state))

(defun %login-cookie-header (profile state)
  "SameSite=Lax: the issuer's redirect back is a cross-site top-level GET."
  (format nil "~a=1; Path=/callback; Max-Age=~d; HttpOnly; SameSite=Lax~:[; Secure~;~]"
          (%login-cookie-name state)
          (corporate-profile-oidc-login-ttl profile)
          (corporate-profile-insecure-local-p profile)))

(defun %pending-login-live-p (profile pending)
  (< (jwt:unix-time)
     (+ (getf pending :created) (corporate-profile-oidc-login-ttl profile))))

(defun %add-pending-login (profile state pending)
  "Record PENDING under STATE, and drop the logins that expired."
  (let ((table (corporate-profile-pending profile)))
    (bt2:with-lock-held (*pending-logins-lock*)
      (loop for old being the hash-keys of table using (hash-value login)
            unless (%pending-login-live-p profile login)
              collect old into expired
            finally (dolist (old expired) (remhash old table)))
      (setf (gethash state table) pending))))

(defun %take-pending-login (profile env state)
  "The pending login of STATE, removed: each state works once. NIL when STATE is
missing, was never issued, was used, expired, or belongs to another browser (no
login cookie; the login then stays pending for its own browser)."
  (when (and state
             (assoc (%login-cookie-name state) (%parse-cookies (%header env "cookie"))
                    :test #'string=))
    (let* ((table (corporate-profile-pending profile))
           (pending (bt2:with-lock-held (*pending-logins-lock*)
                      (prog1 (gethash state table)
                        (remhash state table)))))
      (and pending
           (%pending-login-live-p profile pending)
           pending))))

(defun %oidc-login (profile env)
  (let* ((cfg (profile-config profile))
         (discovery (%ensure-oidc-discovery profile))
         (issuer (and cfg (demiurge-config-corporate-oidc-issuer cfg)))
         (client (and cfg (demiurge-config-corporate-oidc-client-id cfg))))
    (unless (and issuer client discovery)
      (return-from %oidc-login
        '(503 (:content-type "text/plain; charset=utf-8")
          ("oidc not configured"))))
    (let* ((auth (oauth2:make-oidc-auth
                  :client-id client
                  :redirect-uri (%callback-uri env)
                  :authorize-url (oauth2:oidc-authorization-endpoint discovery)
                  :token-url (oauth2:oidc-token-endpoint discovery))))
      (oauth2:apply-oidc-discovery! auth discovery)
      (let* ((url (oauth2:oidc-authorization-url auth :pkce t))
             (state (oauth2:oauth2-state auth)))
        (%add-pending-login profile state
                            (list :nonce (oauth2:oauth2-nonce auth)
                                  :verifier (oauth2:oauth2-code-verifier auth)
                                  :created (jwt:unix-time)
                                  :auth auth))
        (%redirect url (%login-cookie-header profile state))))))

(defun %exchange-id-token (profile code)
  (let ((fn (or (corporate-profile-token-exchange profile)
                *oidc-token-exchange-fn*)))
    (when (and fn code)
      (funcall fn code profile))))

(defun %oidc-callback (profile env)
  "The issuer's redirect back. The state comes first: unless it is a login this
browser started, 400, and neither the code nor the token is looked at (login
CSRF, #37). The token must then carry that login's nonce."
  (let* ((qs (%parse-query (or (getf env :query-string) "")))
         (pending (%take-pending-login profile env (cdr (assoc "state" qs :test #'string=)))))
    (unless pending
      (return-from %oidc-callback
        '(400 (:content-type "text/plain; charset=utf-8")
          ("no such login in progress; start again at /login"))))
    (let* ((code (cdr (assoc "code" qs :test #'string=)))
           (id-token (or (cdr (assoc "id_token" qs :test #'string=))
                         (%exchange-id-token profile code)))
           (cfg (profile-config profile))
           (issuer (and cfg (demiurge-config-corporate-oidc-issuer cfg)))
           (audience (and cfg (demiurge-config-corporate-oidc-client-id cfg))))
      (unless id-token
        (return-from %oidc-callback
          '(400 (:content-type "text/plain; charset=utf-8")
            ("missing id_token"))))
      (multiple-value-bind (claims header)
          (oauth2:validate-id-token
           id-token
           :algorithms (corporate-profile-oidc-algorithms profile)
           :jwks (corporate-profile-oidc-jwks profile)
           :key (corporate-profile-oidc-key profile)
           :issuer issuer
           :audience audience
           :nonce (getf pending :nonce)
           :http (or (corporate-profile-oidc-http profile) *oidc-http-fn*))
        (declare (ignore header))
        (let ((sub (%jwt-claim claims "sub"))
              (tenant (%tenant-of-claims profile claims)))
          (if tenant
              (%redirect "/" (%set-cookie-header
                              (%encode-session-cookie
                               profile sub tenant
                               (resolve-principal-roles profile sub claims))
                              profile))
              '(403 (:content-type "text/plain; charset=utf-8")
                ("not a member of the tenant served here"))))))))

(defun wrap-corporate-auth (app profile)
  "OIDC login middleware. /healthz and /readyz stay unauthenticated.
   Session cookie holds subject + tenant. Refuses a weak session secret."
  (assert-strong-session-secret (corporate-profile-session-secret profile))
  (lambda (env)
    (let ((path (or (getf env :path-info) "/")))
      (cond
        ((string= path "/healthz")
         (funcall app env))
        ((string= path "/readyz")
         (funcall app env))
        ((string= path "/login")
         (%oidc-login profile env))
        ((string= path "/callback")
         (%oidc-callback profile env))
        (t
         (let ((sess (%session-from-request env profile)))
           (if sess
               (let ((*tenant* (or (getf sess :tenant) (profile-tenant profile)))
                     (*principal* (getf sess :subject))
                     (*principal-roles* (getf sess :roles)))
                 (with-request-session (nil :transport :http
                                            :principal *principal*
                                            :tenant *tenant*)
                   (funcall app env)))
               (%auth-challenge profile env))))))))

(defmethod profile-role-grants ((profile corporate-profile))
  (or (corporate-profile-role-grants profile)
      (call-next-method)))

(defmethod profile-authenticates-p ((profile corporate-profile))
  (assert-strong-session-secret (corporate-profile-session-secret profile))
  t)

(defmethod wrap-profile-authentication (app (profile corporate-profile))
  (wrap-corporate-auth app profile))

(register-extension :profile :corporate '%make-corporate-profile)

(register-extension :log-backend :corporate
                    'log-backend-log4cl:make-log4cl-backend)

(register-extension :telemetry-backend :corporate
                    'telemetry-backend-otlp:make-otlp-telemetry-backend)
