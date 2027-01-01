(in-package #:demiurge/tests)

;;; What is optional is a system of its own (#51, #28): it registers itself
;;; with REGISTER-EXTENSION, and what needs it says which system to load.

(defparameter *corporate-only-systems*
  '("cl-stack-oauth2" "cl-stack-jwt" "ldap-protocol" "sql-backend-postgres"
    "rag-backend-pgvector" "sql-migrate"))

(defun %dependency-name (dependency)
  (cond
    ((stringp dependency) dependency)
    ((eq (first dependency) :version) (second dependency))
    ((eq (first dependency) :feature) (%dependency-name (third dependency)))
    (t (princ-to-string (second dependency)))))

(defun %own-closure (system)
  "SYSTEM, the demiurge systems it depends on, and what these name themselves."
  (let ((seen '())
        (todo (list system)))
    (loop while todo
          do (let ((name (pop todo)))
               (unless (member name seen :test #'string=)
                 (push name seen)
                 (when (or (string= name "demiurge")
                           (uiop:string-prefix-p "demiurge/" name))
                   (dolist (dependency (asdf:system-depends-on
                                        (asdf:find-system name)))
                     (push (%dependency-name dependency) todo))))))
    seen))

(deftest-parametrize no-corporate-dependency-outside-its-system
    ((system)
     ("demiurge")
     ("demiurge/serve")
     ("demiurge/bundle")
     ("demiurge/workflows")
     ("demiurge/cli")
     ("demiurge/collab-server")
     ("demiurge/console/wire"))
  (ok (null (intersection (cons "demiurge/corporate" *corporate-only-systems*)
                          (%own-closure system)
                          :test #'string=))))

(defun %missing-system-of (thunk)
  "The system the MISSING-SYSTEM condition of THUNK names, or what THUNK gave."
  (handler-case (funcall thunk)
    (missing-system (condition) (missing-system-name condition))))

(defun %missing-message (thunk)
  (handler-case (progn (funcall thunk) "")
    (missing-system (condition) (princ-to-string condition))))

(deftest corporate-profile-without-its-system-is-refused
  (let ((*extensions* '()))
    (ok (equal "demiurge/corporate"
               (%missing-system-of
                (lambda ()
                  (make-corporate-profile
                   :session-secret (make-string 40 :initial-element #\s)))))
        "made in Lisp")
    (ok (search "demiurge/corporate" (%missing-message #'make-corporate-profile))
        "the text names the system")
    (ok (equal "demiurge/corporate"
               (%missing-system-of
                (lambda ()
                  (with-clean-registry
                    (load-expert-config
                     (%write-tmp-toml "[expert]
name = \"corp\"
[profile]
kind = \"corporate\"
"))))))
        "asked for in expert.toml")
    (ok (equal "demiurge/corporate"
               (%missing-system-of
                (lambda ()
                  (make-expert-domain :name "corp" :profile :corporate))))
        "asked for by keyword")))

(deftest llm-kind-of-an-optional-system-names-it
  (let ((config (make-instance 'demiurge-config)))
    (setf (demiurge-config-llm-catalog config)
          '((:name "local" :kind "llama-cpp" :model "m.gguf")))
    (with-tmp-dir (tmp)
      (let ((*extensions* '()))
        (ok (equal "demiurge/llama-cpp"
                   (%missing-system-of
                    (lambda ()
                      (make-personal-profile :data-dir tmp :config config)))))
        (register-extension :llm-backend :llama-cpp
                            (lambda (entry)
                              (llm:make-mock-llm-backend
                               :prefix (getf entry :model))))
        (ok (deployment-profile-p
             (make-personal-profile :data-dir tmp :config config))
            "a registered kind is used")))))

(deftest corporate-observability-without-its-backends-is-refused
  (let ((*extensions* '())
        (tel:*telemetry-backend* tel:*telemetry-backend*)
        (tel:*tracer-provider* tel:*tracer-provider*)
        (tel:*redaction-policy* tel:*redaction-policy*)
        (log:*log-backend* log:*log-backend*)
        (obs:*observability-profile* obs:*observability-profile*))
    (ok (equal "demiurge/corporate"
               (%missing-system-of
                (lambda ()
                  (obs:apply-corporate-observability
                   :endpoint "http://127.0.0.1:4318"))))
        "no silent fallback to a recording tracer")))

(defun %serve-calls (argv toml)
  "→ (values exit calls): what CLI serve starts for TOML, without a socket."
  (let ((calls '()))
    (with-clean-registry
      (let* ((demiurge/cli:*serve-start* t)
             (demiurge/serve:*start-http-hook*
               (lambda (app host port)
                 (declare (ignore app))
                 (push (list :http host port) calls)))
             (demiurge/serve:*start-stdio-hook*
               (lambda (server)
                 (declare (ignore server))
                 (push '(:stdio) calls)))
             (exit (%run-cli (list* "serve" "--config"
                                    (namestring (%write-tmp-toml toml))
                                    argv))))
        (values exit (nreverse calls))))))

(defparameter *served-toml* "[expert]
name = \"listener\"
[serve]
host = \"localhost\"
port = 9123
transports = [\"http\"]
")

(deftest cli-serves-as-expert-toml-says
  (multiple-value-bind (exit calls) (%serve-calls '() *served-toml*)
    (ok (eql 0 exit))
    (ok (equal '((:http "localhost" 9123)) calls) "[serve] decides"))
  (ok (equal '((:http "127.0.0.1" 9200))
             (nth-value 1 (%serve-calls '("--host" "127.0.0.1" "--port" "9200")
                                        *served-toml*)))
      "an option of the command line wins")
  (ok (equal '((:stdio))
             (nth-value 1 (%serve-calls '("--transport" "mcp") *served-toml*))))
  (ok (equal '((:http "127.0.0.1" 8080) (:stdio))
             (nth-value 1 (%serve-calls '() "[expert]
name = \"listener\"
")))
      "without [serve], as before"))

(deftest cli-refuses-what-serve-cannot-do
  (multiple-value-bind (exit calls)
      (%serve-calls '() "[expert]
name = \"open\"
[serve]
host = \"0.0.0.0\"
transports = [\"http\"]
")
    (ok (eql 1 exit) "[serve] host goes through the same check as --host")
    (ok (null calls)))
  (multiple-value-bind (exit calls)
      (%serve-calls '() "[expert]
name = \"odd\"
[serve]
transports = [\"carrier-pigeon\"]
")
    (ok (eql 1 exit))
    (ok (null calls))))

(defun %source-files ()
  (directory (merge-pathnames "src/**/*.lisp"
                              (asdf:system-source-directory "demiurge"))))

(defparameter *soft-lookup-exceptions*
  '(;; rag-protocol has no reader for the chunks of a store
    ("pipeline" . "find-symbol"))
  "(file name . text) that may stay until the owner exports what is needed.")

(deftest-parametrize no-soft-lookups-in-the-source
    ((text)
     ("find-symbol")
     ("load-system")
     ("symbol-call")
     ("component-loaded-p"))
  (let ((files (%source-files)))
    (ok (< 50 (length files)))
    (ok (equal '()
               (loop for file in files
                     when (and (search text (uiop:read-file-string file))
                               (not (member (cons (pathname-name file) text)
                                            *soft-lookup-exceptions*
                                            :test #'equal)))
                       collect (pathname-name file))))))
