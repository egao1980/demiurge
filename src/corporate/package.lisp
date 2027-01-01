(defpackage #:demiurge/corporate
  (:use #:cl #:demiurge)
  (:nicknames #:stack-demiurge.corporate)
  (:local-nicknames (#:conv #:conversation-protocol)
                    (#:csql #:conversation-backend-sql)
                    (#:tbsql #:task-backend-sql)
                    (#:jwt #:cl-stack-jwt)
                    (#:oauth2 #:cl-stack-oauth2)
                    (#:ldap #:ldap-protocol)
                    (#:obs #:demiurge/observe))
  ;; The names are symbols of #:demiurge, which exports them too: code written
  ;; before this system existed only has to load it.
  (:export
   #:make-corporate-profile
   #:corporate-profile
   #:corporate-profile-p
   #:profile-tenant
   #:corporate-profile-session-secret
   #:corporate-profile-session-kid
   #:corporate-profile-session-keys
   #:corporate-profile-session-issuer
   #:corporate-profile-session-audience
   #:corporate-profile-insecure-local-p
   #:ldap-groups-for-dn
   #:map-groups-to-roles
   #:wrap-corporate-auth
   #:+min-session-secret-length+
   #:*session-secret-environ*
   #:strong-session-secret-p
   #:assert-strong-session-secret
   #:encode-session-cookie
   #:decode-session-cookie
   #:session-cookie-header
   #:parse-postgres-dsn
   #:postgres-claimable-lease-sql
   #:claim-task-postgres)
  (:documentation
   "The corporate profile: OIDC login, LDAP roles, tenants, Postgres, OTLP."))
