(in-package #:demiurge)

(defclass deployment-profile ()
  ((kind :initarg :kind :accessor profile-kind :initform :personal)
   (data-dir :initarg :data-dir :accessor profile-data-dir :initform nil)
   (config :initarg :config :accessor profile-config :initform nil)
   (session-store :initarg :session-store :accessor profile-session-store
                  :initform nil)
   (journal :initarg :journal :accessor profile-journal :initform nil)
   (chunker :initarg :chunker :accessor profile-chunker :initform nil)
   (rag-store :initarg :rag-store :accessor profile-rag-store :initform nil)
   (llm-catalog :initarg :llm-catalog :accessor profile-llm-catalog :initform nil)
   (default-model :initarg :default-model :accessor profile-default-model
                  :initform nil)
   (skill-store :initarg :skill-store :accessor profile-skill-store
                :initform nil)
   (require-hitl-p :initarg :require-hitl-p :accessor profile-require-hitl-p
                   :initform nil)))

(defun deployment-profile-p (x)
  (typep x 'deployment-profile))

(defclass personal-profile (deployment-profile)
  ()
  (:default-initargs :kind :personal))

(defun personal-profile-p (x)
  (typep x 'personal-profile))

(defgeneric profile-role-grants (profile)
  (:documentation "Role -> operations it may call, or NIL: no role is restricted.")
  (:method (profile)
    (declare (ignore profile))
    nil)
  (:method ((profile deployment-profile))
    (and (profile-config profile)
         (demiurge-config-corporate-role-grants (profile-config profile)))))

(defgeneric profile-authenticates-p (profile)
  (:documentation "Does an app served under PROFILE know who sends each request?
Signals when PROFILE authenticates but its secrets are not fit to serve with.")
  (:method (profile)
    (declare (ignore profile))
    nil))

(defgeneric wrap-profile-authentication (app profile)
  (:documentation "The Clack app APP behind the authentication of PROFILE, if it has one.")
  (:method (app profile)
    (declare (ignore profile))
    app))

(defun make-corporate-profile (&rest arguments)
  "The corporate profile (OIDC, LDAP, tenants, Postgres) of demiurge/corporate.
Signals MISSING-SYSTEM when that system is not loaded; there is no other
profile in its place. ARGUMENTS: see the README."
  (apply (require-extension :profile :corporate) arguments))

(defun make-configured-corporate-profile (&rest arguments &key config &allow-other-keys)
  "The corporate profile that `corporate' in a configuration stands for:
`kind = \"corporate\"' in expert.toml, or the keyword :CORPORATE. CONFIG is
completed as COMPLETE-CORPORATE-CONFIG says. Signals CORPORATE-CONFIGURATION-ERROR
when the configuration lacks what the profile needs or says what cannot be done."
  (apply (require-extension :profile :corporate)
         :config (complete-corporate-config config)
         :as-configured t
         arguments))

(defun default-data-dir (config)
  "Where a profile of CONFIG keeps its files."
  (or (and config (demiurge-config-paths-data-dir config))
      (namestring (merge-pathnames "demiurge/" (uiop:xdg-data-home)))))

(defun %nonempty (value)
  (and value (plusp (length (string value))) value))

(defun %catalog-kind (entry)
  (let ((kind (or (%nonempty (getf entry :kind))
                  (%nonempty (getf entry :type))
                  (%nonempty (getf entry :backend)))))
    (when kind
      (intern (string-upcase (string kind)) :keyword))))

(defun ensure-http-backend ()
  "Bind HTTP-PROTOCOL:*HTTP-BACKEND* if unset: http-backend-async on libuv."
  (unless http:*http-backend*
    (let ((backend (http.async:make-async-backend)))
      (setf http.async:*event-backend-maker* #'event-backend-libuv:make-libuv-backend
            http:*http-backend* backend
            http:*http-client* (http:make-http-client backend :timeout 600))))
  t)

(defun %make-openai-compat-backend (entry)
  (ensure-http-backend)
  (llm.openai:make-openai-compat-backend
   :base-url (or (%nonempty (getf entry :base-url))
                 (%nonempty (getf entry :endpoint))
                 "http://127.0.0.1:1234/v1")
   :default-model (or (%nonempty (getf entry :model))
                      (%nonempty (getf entry :default-model))
                      "local")
   :api-key (or (%nonempty (getf entry :api-key))
                (let ((env (getf entry :api-key-env)))
                  (and env (plusp (length env))
                       (uiop:getenv env))))))

(defun %make-catalog-backend (entry)
  "The name and the llm-protocol backend of a catalog entry. A live kind that
   cannot be made is an error — no silent mock fallback."
  (let ((kind (%catalog-kind entry))
        (name (string-downcase (string (or (%nonempty (getf entry :name))
                                           "default")))))
    (values
     name
     (case kind
       ((nil :mock :echo)
        (llm:make-mock-llm-backend
         :prefix (or (%nonempty (getf entry :prefix)) "echo: ")))
       ((:lmstudio :lm-studio :openai :openai-compat)
        (%make-openai-compat-backend entry))
       (t
        (let ((extension (case kind
                           ((:llamacpp :gguf) :llama-cpp)
                           (t kind))))
          (unless (or (find-extension :llm-backend extension)
                      (extension-system :llm-backend extension))
            (error 'expert-config-error
                   :message (format nil "unknown llm catalog kind ~s for ~s"
                                    kind name)))
          (funcall (require-extension :llm-backend extension) entry)))))))

(defun build-llm-catalog (config)
  (let ((cat (llm:make-in-memory-provider-catalog))
        (entries (or (and config (demiurge-config-llm-catalog config)) nil)))
    (dolist (entry entries)
      (multiple-value-bind (name backend)
          (%make-catalog-backend entry)
        (when (and name backend)
          (llm:register-provider
           cat name
           (wrap-llm-observe backend :expert name :scope "profile")
           :models (let ((m (getf entry :model)))
                     (and m (list m)))))))
    (when (zerop (length (llm:list-providers cat)))
      (llm:register-provider
       cat "mock"
       (wrap-llm-observe (llm:make-mock-llm-backend)
                         :expert "mock" :scope "profile")))
    cat))

(defun resolve-profile-llm (profile &optional llm)
  "LLM from PROFILE's [[llm.catalog]]. Supplied LLM wins.
   No catalog → NIL (caller may mock). Catalog but unresolvable → error."
  (when llm
    (return-from resolve-profile-llm llm))
  (unless (deployment-profile-p profile)
    (return-from resolve-profile-llm nil))
  (let ((cat (profile-llm-catalog profile))
        (model (profile-default-model profile)))
    (unless cat
      (return-from resolve-profile-llm nil))
    (handler-case (nth-value 0 (llm:resolve-backend cat model))
      (error (e)
        (error 'expert-config-error
               :message (format nil
                                "cannot resolve llm ~s from catalog (~{~a~^, ~}): ~a"
                                model
                                (mapcar #'llm:llm-provider-name
                                        (or (ignore-errors (llm:list-providers cat))
                                            '()))
                                e))))))

(defun profile-backend-summary (profile)
  "Plist describing the catalog backend bound from expert.toml."
  (when (deployment-profile-p profile)
    (let* ((llm (ignore-errors (resolve-profile-llm profile)))
           (bare (and llm (bare-llm-backend llm))))
      (list :model (profile-default-model profile)
            :backend-model (ignore-errors (llm:backend-model bare))
            :providers (mapcar #'llm:llm-provider-name
                               (or (ignore-errors
                                     (llm:list-providers (profile-llm-catalog profile)))
                                   '()))
            :llm-class (and bare (type-of bare))))))

(defun open-sqlite-session-store (path)
  "The conversation store in the SQLite file PATH."
  (csql:make-sql-session-store :driver :sqlite3
                               :database-name (namestring path)))

(defun open-sqlite-rag-store (path)
  "The vector store in the SQLite file PATH."
  (rag-backend-sql:make-sql-vector-store :driver :sqlite3
                                         :database-name (namestring path)))

(defun make-personal-profile (&key data-dir config journal session-store
                                chunker rag-store llm-catalog default-model
                                skill-store (require-hitl-p nil))
  "SQLite sessions + journal, file corpora (text splitter + memory/sql store),
   LLM catalog from CONFIG (llama-cpp or LM Studio). Zero external services."
  (let* ((cfg (or config (current-demiurge-config)))
         (root (uiop:ensure-directory-pathname
                (or data-dir (default-data-dir cfg)))))
    (ensure-directories-exist root)
    (make-instance 'personal-profile
                   :kind :personal
                   :data-dir (namestring root)
                   :config cfg
                   :session-store (or session-store
                                      (open-sqlite-session-store (merge-pathnames "sessions.sqlite" root)))
                   :journal (or journal
                                (open-sqlite-journal (merge-pathnames "journal.sqlite" root)))
                   :chunker (or chunker
                                (rag-backend-text:make-recursive-character-chunker
                                 :size 1000 :overlap 200))
                   :rag-store (or rag-store
                                  (open-sqlite-rag-store (merge-pathnames "rag.sqlite" root)))
                   :llm-catalog (or llm-catalog (build-llm-catalog cfg))
                   :default-model (or default-model
                                      (demiurge-config-llm-default-model cfg))
                   :skill-store skill-store
                   :require-hitl-p require-hitl-p)))
