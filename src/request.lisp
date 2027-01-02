(in-package #:demiurge)

;;; Who asks, for which tenant, and what they may call: the specials of one
;;; request, its session key and the capability grants of its roles. What
;;; authenticates a request is a system of its own (demiurge/corporate).

(defvar *tenant* nil
  "Dynamic tenant scope key bound per request (corporate profile).")

(defvar *principal* nil
  "Authenticated subject (OIDC sub) bound per request.")

(defvar *principal-roles* nil
  "Role name strings for *PRINCIPAL*.")

(defvar *principal-catalogue* nil
  "Filtered capability-catalogue for the current principal, or NIL.")

(defvar *capability-denial-audit* nil
  "Newest-first plist records of CAPABILITY-DENIED signals.")

;;; ---------------------------------------------------------------------------
;;; Tenancy
;;; ---------------------------------------------------------------------------

(defun current-tenant (&optional default)
  (or *tenant* default))

(defmacro with-tenant (tenant &body body)
  `(let ((*tenant* ,tenant))
     ,@body))

(defun tenant-scope (kind name &optional (tenant (current-tenant)))
  "KIND/NAME scoped by TENANT when bound: tenant/<tenant>/<kind>/<name>."
  (let ((kind (string-downcase (string kind)))
        (name (string name)))
    (if tenant
        (format nil "tenant/~a/~a/~a" tenant kind name)
        (format nil "~a/~a" kind name))))

(defun tenant-of-reference (id)
  "Tenant segment of a tenant/<tenant>/… id, or NIL."
  (let ((s (string id)))
    (when (and (>= (length s) 8)
               (string= s "tenant/" :end1 7))
      (let* ((rest (subseq s 7))
             (slash (position #\/ rest)))
        (if slash (subseq rest 0 slash) rest)))))

(defun assert-tenant-scope (id &optional (tenant (current-tenant)))
  "Hard error when ID names a different tenant than TENANT."
  (let ((got (tenant-of-reference id)))
    (when (and tenant got (not (string= (string tenant) (string got))))
      (error 'tenant-isolation-error
             :expected tenant
             :actual got
             :reference id
             :message (format nil "cross-tenant reference ~S" id)))
    id))

(defun tenant-session-id (name &optional (tenant (current-tenant)))
  (if tenant
      (tenant-scope "session" name tenant)
      (string name)))

;;; ---------------------------------------------------------------------------
;;; Request / serve session (principal + tenant + transport + conversation)
;;; ---------------------------------------------------------------------------

(defvar *request-session* nil
  "REQUEST-SESSION bound for the current serve/request or controller run.")

(defvar *request-transport* nil
  "Transport keyword for the current request (:http, :stdio, or :local).")

(defvar *conversation-id* nil
  "Conversation / thread / context id for the current request.")

(defclass request-session ()
  ((principal :initarg :principal :accessor request-session-principal
              :initform "anonymous")
   (tenant :initarg :tenant :accessor request-session-tenant :initform nil)
   (transport :initarg :transport :accessor request-session-transport
              :initform :local)
   (conversation-id :initarg :conversation-id
                    :accessor request-session-conversation-id
                    :initform nil)))

(defun request-session-p (x)
  (typep x 'request-session))

(defun fresh-conversation-id ()
  "Mint a per-request conversation id. Never reuse a KS name."
  (format nil "conv-~a-~a"
          (get-universal-time)
          (random (expt 36 8))))

(defun %session-token (value &optional default)
  (let ((raw (or value default)))
    (when raw
      (string-downcase (string raw)))))

(defun make-request-session (&key principal tenant transport conversation-id)
  (make-instance 'request-session
                 :principal (or (%session-token principal)
                                (%session-token *principal*)
                                "anonymous")
                 :tenant (or tenant (current-tenant))
                 :transport (or transport *request-transport* :local)
                 :conversation-id (or conversation-id
                                      *conversation-id*
                                      (fresh-conversation-id))))

(defun merge-request-session (&key session principal tenant transport
                                conversation-id)
  "Overlay explicit fields on SESSION or *REQUEST-SESSION*."
  (let ((base (or session *request-session*)))
    (make-request-session
     :principal (or principal
                    (and base (request-session-principal base))
                    *principal*)
     :tenant (or tenant
                 (and base (request-session-tenant base)))
     :transport (or transport
                    (and base (request-session-transport base))
                    *request-transport*)
     :conversation-id (or conversation-id
                          (and base (request-session-conversation-id base))
                          *conversation-id*))))

(defun request-session-key (&key principal tenant transport conversation-id
                              session)
  "Stable conversation-protocol session key.
   principal + tenant + transport + conversation-id — not the KS name."
  (let* ((sess (or session *request-session*))
         (principal (or (%session-token principal)
                        (and sess (%session-token
                                   (request-session-principal sess)))
                        (%session-token *principal*)
                        "anonymous"))
         (tenant (or tenant
                     (and sess (request-session-tenant sess))))
         (transport (or (%session-token transport)
                        (and sess (%session-token
                                   (request-session-transport sess)))
                        (%session-token *request-transport*)
                        "local"))
         (cid (or conversation-id
                  (and sess (request-session-conversation-id sess))
                  *conversation-id*)))
    (unless cid
      (error 'invalid-expert
             :message "request-session-key requires a conversation-id"))
    (let ((leaf (format nil "~a/~a/~a" principal transport cid)))
      (if tenant
          (tenant-scope "session" leaf tenant)
          (format nil "session/~a" leaf)))))

(defun current-request-session ()
  *request-session*)

(defun current-request-session-key ()
  (request-session-key :session (or *request-session*
                                    (make-request-session))))

(defun call-with-request-session (session thunk)
  (check-type session request-session)
  (let ((*request-session* session)
        (*request-transport* (request-session-transport session))
        (*conversation-id* (request-session-conversation-id session))
        (*principal* (or (request-session-principal session) *principal*))
        (*tenant* (or (request-session-tenant session) *tenant*)))
    (funcall thunk)))

(defmacro with-request-session ((&optional session &key principal tenant
                                          transport conversation-id)
                                &body body)
  `(call-with-request-session
    (merge-request-session :session ,session
                           :principal ,principal
                           :tenant ,tenant
                           :transport ,transport
                           :conversation-id ,conversation-id)
    (lambda () ,@body)))

(defun tenant-task-id (name &optional (tenant (current-tenant)))
  (if tenant
      (tenant-scope "domain" name tenant)
      (format nil "domain/~a" name)))

(defun tenant-corpus-name (name &optional (tenant (current-tenant)))
  (if tenant
      (tenant-scope "corpus" name tenant)
      (string name)))

(defun tenant-budget-scope (&rest extra)
  (list* :tenant (or (current-tenant) "default") extra))

;;; ---------------------------------------------------------------------------
;;; AuthZ — filtered catalogue (never mutate the root)
;;; ---------------------------------------------------------------------------

(defun operation-granted-p (op-name allowed-ops &optional cap-name)
  (cond
    ((or (eq allowed-ops t) (eq allowed-ops :all)) t)
    ((null allowed-ops) nil)
    (t
     (let ((op (string op-name))
           (cap (and cap-name (string cap-name))))
       (some (lambda (item)
               (cond
                 ((and (consp item) (not (keywordp (car item))))
                  (and cap
                       (string-equal cap (string (car item)))
                       (string-equal op (string (cdr item)))))
                 ((and (stringp item) (find #\/ item))
                  (let ((slash (position #\/ item)))
                    (and cap
                         (string-equal cap (subseq item 0 slash))
                         (string-equal op (subseq item (1+ slash))))))
                 (t (string-equal op (string item)))))
             allowed-ops)))))

(defun role-allowed-ops (roles grants)
  "Union of ops granted to ROLES from GRANTS alist/hash. :all short-circuits."
  (let ((roles (if (listp roles) roles (list roles)))
        (ops nil))
    (flet ((granted (role)
             (cond
               ((hash-table-p grants)
                (or (gethash role grants)
                    (gethash (string role) grants)
                    (gethash (string-downcase (string role)) grants)))
               ((keywordp (first grants))
                (getf grants (intern (string-upcase (string role)) :keyword)))
               (t
                (cdr (assoc role grants :test #'string-equal))))))
      (dolist (role roles ops)
        (let ((g (granted role)))
          (when (or (eq g t) (eq g :all))
            (return-from role-allowed-ops :all))
          (setf ops (union ops (as-string-list g) :test #'string-equal)))))))

(defun record-capability-denial (&key capability operation principal tenant)
  (let ((entry (list :capability (and capability
                                      (ignore-errors (cap:capability-name capability)))
                     :op operation
                     :principal (or principal *principal*)
                     :tenant (or tenant *tenant*)
                     :time (get-universal-time))))
    (push entry *capability-denial-audit*)
    (when log:*log-backend*
      (ignore-errors
        (log:warn "capability denied"
                  :op operation
                  :principal (or principal *principal*)
                  :tenant (or tenant *tenant*))))
    entry))

(defclass granted-capability (cap:capability)
  ((inner :initarg :inner :reader granted-capability-inner)
   (allowed-ops :initarg :allowed-ops :reader granted-capability-allowed-ops
                :initform nil)
   (principal :initarg :principal :reader granted-capability-principal
              :initform nil)
   (roles :initarg :roles :reader granted-capability-roles :initform nil)
   (tenant :initarg :tenant :reader granted-capability-tenant :initform nil)
   (audit :initarg :audit :accessor granted-capability-audit :initform nil)))

(defmethod cap:capability-operations ((cap granted-capability))
  (remove-if-not
   (lambda (op)
     (operation-granted-p (cap:capability-operation-name op)
                          (granted-capability-allowed-ops cap)
                          (cap:capability-name cap)))
   (copy-list (cap:capability-operations (granted-capability-inner cap)))))

;; :AROUND, so that the refusal is recorded: the library refuses an operation
;; missing from CAPABILITY-OPERATIONS before any primary method runs
;; (capability-protocol 0.5.0).
(defmethod cap:invoke-operation :around ((cap granted-capability) op-name &rest args)
  (declare (ignore args))
  (unless (operation-granted-p op-name
                               (granted-capability-allowed-ops cap)
                               (cap:capability-name cap))
    (record-capability-denial :capability cap
                              :operation op-name
                              :principal (granted-capability-principal cap)
                              :tenant (granted-capability-tenant cap))
    (let ((cell (granted-capability-audit cap)))
      (when (consp cell)
        (push (list :capability (cap:capability-name cap)
                    :op op-name
                    :principal (granted-capability-principal cap)
                    :tenant (granted-capability-tenant cap))
              (cdr cell))))
    (restart-case
        (error 'capability-denied
               :capability cap
               :operation op-name
               :principal (or (granted-capability-principal cap) *principal*)
               :tenant (or (granted-capability-tenant cap) *tenant*)
               :message (format nil "operation ~S is not granted" op-name))
      (use-value (value)
        :report "Use a supplied result instead"
        (return-from cap:invoke-operation value))))
  (call-next-method))

(defmethod cap:invoke-operation ((cap granted-capability) op-name &rest args)
  (apply #'cap:invoke-operation (granted-capability-inner cap) op-name args))

(defun make-principal-catalogue (source &key allowed-ops principal roles tenant)
  "Fresh catalogue copy whose ops are filtered by ALLOWED-OPS.
   Never mutates SOURCE (same gotcha as MAKE-RESTRICTED-CATALOGUE)."
  (check-type source cap:capability-catalogue)
  (let* ((copy (cap:make-capability-catalogue
                :name (cap:catalogue-name source)
                :description (cap:catalogue-description source)
                :defined-names (copy-list (cap:catalogue-defined-names source))))
         (audit (cons :denials nil)))
    (dolist (row (cap:list-capabilities source))
      (let ((inner (cap:get-capability source (getf row :name))))
        (when inner
          (cap:register-capability
           copy
           (make-instance 'granted-capability
                          :name (cap:capability-name inner)
                          :version (cap:capability-version inner)
                          :description (cap:capability-description inner)
                          :inner inner
                          :allowed-ops allowed-ops
                          :principal principal
                          :roles roles
                          :tenant (or tenant *tenant*)
                          :audit audit)))))
    copy))

(defun filter-catalogue-for-roles (source roles grants &key principal tenant)
  (make-principal-catalogue source
                            :allowed-ops (role-allowed-ops roles grants)
                            :principal principal
                            :roles roles
                            :tenant tenant))

(defun catalogue-for-request (&optional domain)
  (or *principal-catalogue*
      (and domain *principal*
           (let ((grants (and (expert-domain-p domain)
                              (profile-role-grants (expert-profile domain)))))
             (when (and grants (expert-domain-p domain))
               (filter-catalogue-for-roles (expert-catalogue domain)
                                           *principal-roles*
                                           grants
                                           :principal *principal*
                                           :tenant *tenant*))))
      (and (expert-domain-p domain) (expert-catalogue domain))))

(defclass request-capability (cap:capability)
  ((inner :initarg :inner :reader request-capability-inner)
   (domain :initarg :domain :reader request-capability-domain))
  (:documentation "A capability of DOMAIN that runs as the catalogue of the current
request grants it, for a server whose tools are made before the request."))

(defmethod cap:capability-operations ((cap request-capability))
  (cap:capability-operations (request-capability-inner cap)))

(defmethod cap:invoke-operation :around ((cap request-capability) op-name &rest args)
  (let ((granted (cap:get-capability
                  (catalogue-for-request (request-capability-domain cap))
                  (cap:capability-name cap))))
    (cond
      (granted (apply #'cap:invoke-operation granted op-name args))
      (t
       (record-capability-denial :capability cap :operation op-name
                                 :principal *principal* :tenant *tenant*)
       (error 'capability-denied
              :capability cap :operation op-name
              :principal *principal* :tenant *tenant*
              :message (format nil "operation ~S is not granted" op-name))))))

(defun make-request-catalogue (domain)
  "DOMAIN's catalogue for a server: each call is checked against
CATALOGUE-FOR-REQUEST of the request that makes it."
  (let* ((source (expert-catalogue domain))
         (copy (cap:make-capability-catalogue
                :name (cap:catalogue-name source)
                :description (cap:catalogue-description source)
                :defined-names (copy-list (cap:catalogue-defined-names source)))))
    (dolist (row (cap:list-capabilities source) copy)
      (let ((inner (cap:get-capability source (getf row :name))))
        (when inner
          (cap:register-capability
           copy (make-instance 'request-capability
                               :name (cap:capability-name inner)
                               :version (cap:capability-version inner)
                               :description (cap:capability-description inner)
                               :inner inner :domain domain)))))))
