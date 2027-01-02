;;;; An expert served as its expert.toml says, and the corporate profile as a
;;;; system of its own: refused while it is not loaded, then loaded. README.md.
;;;;
;;;;   cl-repo ros run --load demos/corporate/run.lisp --quit

(defpackage #:demiurge/corporate-demo
  (:use #:cl))

(in-package #:demiurge/corporate-demo)

(defmacro quietly (&body body)
  "Compiler and load messages are not part of the transcript."
  `(let ((*standard-output* (make-broadcast-stream))
         (*error-output* (make-broadcast-stream))
         (*trace-output* (make-broadcast-stream))
         (*compile-verbose* nil)
         (*load-verbose* nil))
     (handler-bind ((warning #'muffle-warning))
       ,@body)))

(quietly
  (dolist (system '("demiurge/cli" "json-backend-jzon" "crypto-backend-ironclad"))
    (asdf:load-system system)))

(defvar *port* (+ 20000 (random 20000 (make-random-state t))))
(defvar *directory*
  (uiop:ensure-directory-pathname
   (merge-pathnames (format nil "demiurge-corporate-demo-~d/" *port*)
                    (uiop:temporary-directory))))

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun without (text old new)
  (loop with start = 0
        for at = (search old text :start2 start)
        while at
        do (setf text (concatenate 'string (subseq text 0 at) new
                                   (subseq text (+ at (length old))))
                 start (+ at (length new)))
        finally (return text)))

(defun say (control &rest arguments)
  (let ((line (format nil "~?" control arguments)))
    (when (probe-file *directory*)
      (setf line (without line (namestring (truename *directory*)) "")))
    (format t "~&   ~a~%" (without line (princ-to-string *port*) "<port>"))
    (finish-output)))

(defun write-toml (name control &rest arguments)
  (let ((path (merge-pathnames name *directory*)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede)
      (apply #'format out control arguments))
    path))

(defun demiurge-command (path &rest options)
  "Run `demiurge serve` on PATH and print what it says."
  (let* ((exit nil)
         (text (with-output-to-string (*standard-output*)
                 (let ((*error-output* *standard-output*))
                   (setf exit (demiurge/cli:run-cli
                               (list* "serve" "--config" (uiop:native-namestring path)
                                      options)))))))
    (say "$ demiurge serve --config ~a~{ ~a~}" (file-namestring path) options)
    (dolist (line (uiop:split-string (string-right-trim '(#\newline) text)
                                     :separator '(#\newline)))
      (say "  ~a" line))
    (say "  exit ~a" exit)))

(defun status-of (url)
  (let* ((backend (event-backend-libuv:make-libuv-backend))
         (http-backend-async:*event-backend-maker* (lambda () backend))
         (loop (event-protocol:make-event-loop backend)))
    (unwind-protect
         (event-protocol:with-event-backend (backend)
           (event-protocol:with-event-loop-var (loop)
             (let ((http-protocol:*http-backend* (http-backend-async:make-async-backend)))
               (http-protocol:response-status (http:get url)))))
      (event-protocol:close-event-loop backend loop))))

;;; 1. [serve]

(defun serve-as-the-file-says ()
  (heading 1 "[serve] of expert.toml decides what `demiurge serve` starts")
  (let ((toml (write-toml "listener.toml" "[expert]
name = \"listener\"

[serve]
host = \"127.0.0.1\"
port = ~d
transports = [\"http\"]
" *port*)))
    (demiurge-command toml)
    (say "GET http://127.0.0.1:~d/healthz => ~a" *port*
         (status-of (format nil "http://127.0.0.1:~d/healthz" *port*)))))

(defun refuse-what-nothing-does ()
  (heading 2 "A key nobody acts on is refused, and [serve] passes the same checks as the options")
  (demiurge-command (write-toml "nightly.toml" "[expert]
name = \"nightly\"

[improve]
schedule = \"daily\"
"))
  (demiurge-command (write-toml "open.toml" "[expert]
name = \"open\"

[serve]
host = \"0.0.0.0\"
transports = [\"http\"]
")))

;;; 3. The corporate profile, before and after its system is loaded

(defvar *session-secret*
  (format nil "~(~36r~)" (random (expt 36 48) (make-random-state t)))
  "Made for this run.")

(defun corporate-config (&key (grants "reader = [\"lookup-symbol\", \"search-corpus\"]") more)
  (demiurge:load-demiurge-config
   :env nil
   :path (write-toml "corporate.toml" "[corporate]
tenant.id = \"acme\"
~@[~a~%~]
[corporate.oidc]
issuer = \"https://idp.example\"
client-id = \"app\"

[corporate.role-grants]
~a

[corporate.session]
secret = \"~a\"
" more grants *session-secret*)))

(defun ask-for-it-too-early ()
  (heading 3 "The corporate profile without its system: a condition, not a weaker profile")
  (demiurge-command (write-toml "corp.toml" "[expert]
name = \"corp\"

[profile]
kind = \"corporate\"
"))
  (say "packages of the login libraries in this image: ~:[none~;~:*~a~]"
       (remove nil (mapcar #'find-package '(#:cl-stack-oauth2 #:cl-stack-jwt
                                            #:ldap-protocol)))))

(defun make-profile (config &rest more)
  "A corporate profile without OTLP and Postgres, and its log not in the transcript."
  (unwind-protect
       (apply #'demiurge:make-corporate-profile
              :config config
              :data-dir (merge-pathnames "corporate/" *directory*)
              :force-recording t
              more)
    (setf log-protocol:*log-backend* nil)))

(defun load-it-and-retry ()
  (heading 4 "Load the system it names, and take the restart RETRY")
  (let* ((config (corporate-config))
         (profile (handler-bind
                      ((demiurge:missing-system
                         (lambda (condition)
                           (let ((system (demiurge:missing-system-name condition)))
                             (say "~a" condition)
                             (quietly (asdf:load-system system))
                             (say "loaded ~a, retry" system)
                             (demiurge:invoke-retry condition)))))
                    (make-profile config))))
    (say "=> a ~(~a~), tenant ~a" (type-of profile) (demiurge:profile-tenant profile))
    (say "a weak session secret:")
    (handler-case (make-profile config :session-secret "changeme")
      (demiurge:weak-session-secret (condition)
        (say "  ~a" condition)))))

(defun expert-toml (name &key (issuer "issuer") more
                           (grants "reader = [\"lookup-symbol\", \"search-corpus\"]"))
  "An expert that says corporate. The session secret is not in the file."
  (write-toml name "[expert]
name = \"cl-dev\"
catalogue = \"cl-dev\"

[profile]
kind = \"corporate\"

[profile.corporate]
tenant.id = \"acme\"

[profile.corporate.oidc]
~a = \"https://idp.example\"
client-id = \"app\"

[profile.corporate.role-grants]
~a
~@[~%~a~%~]" issuer grants more))

(defparameter *ldap-section* "[profile.corporate.ldap]
url = \"ldap://directory.example\"
base-dn = \"dc=example,dc=com\"

[profile.corporate.ldap.group-role-map]
\"cn=readers,ou=groups,dc=example,dc=com\" = \"reader\"")

(defun refuse-what-the-file-cannot-give ()
  (heading 5 "[profile.corporate] of expert.toml: everything it says, or a refusal")
  ;; as in a new process: nothing loaded in Lisp, the secret in the environment
  (setf demiurge:*demiurge-config* nil)
  (setf (uiop:getenv "DEMIURGE_CORPORATE__SESSION__SECRET") *session-secret*)
  (say "a key with a typing mistake; no role grants, which would be every tool for everybody;")
  (say "a directory nothing here can open; a database that does not answer:")
  (demiurge-command (expert-toml "typo.toml" :issuer "isuer"))
  (demiurge-command (expert-toml "no-grants.toml" :grants ""))
  (demiurge-command (expert-toml "ldap.toml" :more *ldap-section*))
  (demiurge-command (expert-toml "database.toml" :more "[profile.corporate.postgres]
dsn = \"postgres://demiurge:a-password@127.0.0.1:1/demiurge\""))
  (say "the keyword, where no configuration says more:")
  (handler-case (demiurge:make-expert-domain :name "keyword" :profile :corporate)
    (demiurge:corporate-configuration-error (condition)
      (say "  ~a" condition))))

(defun refuse-it-in-lisp-too ()
  (say "make-corporate-profile in Lisp has the same rules:")
  (flet ((try (what config &rest more)
           (say "  ~a" what)
           (setf demiurge:*demiurge-config* nil)
           (handler-case
               (let ((profile (apply #'make-profile config more)))
                 (say "    => a ~(~a~), grants ~{~(~s~)~^, ~}" (type-of profile)
                      (demiurge:profile-role-grants profile)))
             (demiurge:corporate-configuration-error (condition)
               (say "    ~a" condition)))))
    (try "no role grants" (corporate-config :grants ""))
    (try "every tool for the role admin, said by name"
         (corporate-config :grants "") :role-grants '(("admin" . :all)))
    (try "a directory by its address"
         (corporate-config :more "ldap.url = \"ldap://127.0.0.1:389\"
ldap.group-role-map = { readers = \"reader\" }"))
    (try "a database that does not answer"
         (corporate-config
          :more "postgres.dsn = \"postgres://demiurge:a-password@127.0.0.1:1/demiurge\""))))

(heading 0 "Loaded: demiurge/cli. Not loaded: demiurge/corporate")
(serve-as-the-file-says)
(refuse-what-nothing-does)
(ask-for-it-too-early)
(load-it-and-retry)

(refuse-what-the-file-cannot-give)

(refuse-it-in-lisp-too)

;;; login.lisp names packages of the system just loaded, so it is read only now.
(load (merge-pathnames "login.lisp" *load-truename*))

(uiop:delete-directory-tree *directory* :validate t :if-does-not-exist :ignore)
