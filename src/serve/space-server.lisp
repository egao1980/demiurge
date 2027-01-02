(in-package #:demiurge/serve)

;;; Serving spaces (docs/SPACE-S2.md): the MCP server with the tool `space` and
;;; the sections as resources, over streamable HTTP or stdio.

;;; Sections as resources: space://<space>/<key>

(defparameter *version*
  (asdf:component-version (asdf:find-system "demiurge/serve"))
  "The version clients are told, from the .asd at load time.")

(defparameter *section-mime-type* "text/x-common-lisp"
  "A section is read as the text of one S-expression, as op read gives it.")

(defun section-uri (space key)
  "The URI of the section KEY (a keyword or its name) of SPACE."
  (flet ((encoded (text safe)
           (encoding-protocol:percent-encode text :safe safe)))
    (format nil "space://~a/~a"
            (encoded (space:space-name space) "-._~")
            (encoded (string-downcase (string key)) "-._~/"))))

(defun %read-section-resource (server uri variables)
  "The text of the section URI names. A section that is not there, one the
member may not read and a space it is no member of are the same error."
  (flet ((value (name) (cdr (assoc name variables :test #'string=))))
    (let* ((member (server-member server))
           (space (find (value "space") (%admitted-spaces server member)
                        :key #'space:space-name :test #'equal))
           (key (string-downcase (or (value "key") "")))
           (section (and space
                         ;; URI names come from outside: none is interned
                         (find (value "key") (bb:list-sections (space:space-board space))
                               :test #'string-equal))))
      (or (handler-case
              (when (and space (progn (%require server space member :read key) t)
                         section)
                (%value-text (space:space-read space member key)))
            (space:space-error () nil))
          (error 'mcp:mcp-error
                 :message (format nil "no section ~a for you" uri)
                 :code rpc-protocol:+invalid-params+)))))

(defmethod mcp:list-resources ((server space-server) &key cursor)
  "The sections the member may read, of every space that admits it. What needs
an approval to be read is not listed."
  (declare (ignore cursor))
  (let ((member (server-member server)))
    (append
     (call-next-method)
     (loop for space in (%admitted-spaces server member)
           nconc (loop for key in (bb:list-sections (space:space-board space))
                       for name = (wire.mcp:section-key-name key)
                       when (and name (space:section-readable-p space member name))
                         collect name into names
                       finally (return
                                 (loop for name in (sort names #'string<)
                                       collect (mcp:make-mcp-resource
                                                (section-uri space name)
                                                :name (format nil "~a: ~a"
                                                              (space:space-name space) name)
                                                :mime-type *section-mime-type*))))))))

;;; Subscriptions. A subscription to any section URI is taken, so taking it says
;;; nothing; a notification goes out only for what the member may read.

(defun %take-changes (server)
  "Wait for changes, and take them: pairs (space . key), oldest first. NIL when
SERVER was stopped."
  (bt2:with-lock-held ((%server-lock server))
    (loop until (or (%server-changes server) (%server-stopped-p server))
          do (bt2:condition-wait (%server-changed server) (%server-lock server) :timeout 1))
    (unless (%server-stopped-p server)
      (prog1 (remove-duplicates (reverse (%server-changes server)) :test #'equal)
        (setf (%server-changes server) '())))))

(defun %notify-changes (server)
  (loop for changes = (%take-changes server)
        while changes
        do (loop for (space . key) in changes
                 for name = (wire.mcp:section-key-name key)
                 when (and name (space:space-open-p space)
                           (admitted-p space (server-member server))
                           (space:section-readable-p space (server-member server) name))
                   do (handler-case
                          (mcp:notify-resources-updated server (section-uri space name))
                        (error (condition)
                          (stack-log:warn "resource notification not sent"
                                          :condition (type-of condition)))))))

(defun make-space-server (spaces &key member (approval-timeout space:*approval-timeout*)
                                   (name "demiurge"))
  "An MCP server with the tool `space` and the sections of SPACES (open spaces)
as resources. MEMBER: the one member everybody on its wire is, for a wire that
does not authenticate. Without MEMBER the wire authenticates, and the principal
of each request is the member's name; a request that has none is refused.
APPROVAL-TIMEOUT: seconds a request waits for an approval. Add tools with
MCP-PROTOCOL:REGISTER-TOOL; STOP-SPACE-SERVER ends it."
  (check-type member (or null string))
  (let ((server (make-instance 'space-server
                               :name name
                               :version *version*
                               :spaces (copy-list spaces)
                               :member member
                               :approval-timeout approval-timeout)))
    (mcp:register-tool server (make-space-tool server))
    (mcp:register-resource-template
     server
     (mcp:make-mcp-resource-template
      "space://{space}/{+key}"
      :name "section"
      :description "A section of a space, as the text of one S-expression"
      :mime-type *section-mime-type*
      :handler (lambda (uri variables) (%read-section-resource server uri variables))))
    (when member
      (setf (%server-notifier-thread server)
            (bt2:make-thread (lambda () (%notify-changes server))
                             :name "demiurge space notifications")))
    (dolist (space spaces)
      (%hook-board server space))
    server))

(defun stop-space-server (server)
  "Take SERVER off the boards of its spaces, discard the workspaces members made
on it, and end its thread. The spaces stay open."
  (bt2:with-lock-held ((%server-lock server))
    (setf (%server-stopped-p server) t)
    (bt2:condition-broadcast (%server-changed server)))
  (%discard-forks server)
  (dolist (space (space-server-spaces server))
    (when (space:space-open-p space)
      (bb:remove-section-write-interceptor (space:space-board space) server)))
  (let ((thread (%server-notifier-thread server)))
    (when (and thread (not (eq thread (bt2:current-thread))))
      (bt2:join-thread thread)))
  nil)

;;; HTTP

(defun make-space-app (server &key tokens allowed-hosts)
  "A Clack app: SERVER over streamable HTTP at /mcp, and GET /health, which tells
only the version. TOKENS: an alist from a bearer token to a member's name.
ALLOWED-HOSTS: names besides the loopback ones a request may use as Host."
  (when (eq (server-authenticates-p server) (null tokens))
    (error 'serve-error
           :message "a server for one member takes no tokens, and a server without a member needs them"))
  (let ((mcp-app (apply #'mcp.http:make-mcp-app server
                        :path "/mcp"
                        :allowed-hosts allowed-hosts
                        (and tokens
                             (list :authenticate (mcp.http:bearer-authenticator tokens))))))
    (lambda (env)
      (if (and (eq :get (getf env :request-method))
               (equal "/health" (getf env :path-info)))
          (list 200 '(:content-type "text/plain; charset=utf-8")
                (list (format nil "demiurge ~a" *version*)))
          (funcall mcp-app env)))))

(defclass space-service ()
  ((server :initarg :server :reader space-service-server)
   (https :initarg :https :reader %service-https)
   (host :initarg :host :reader %service-host)
   (wires :initarg :wires :reader %service-wires))
  (:documentation "Spaces served over HTTP (SERVE-SPACES)."))

(defgeneric start-space-wire (wire spaces &key addresses tokens allowed-hosts)
  (:documentation
   "Serve SPACES over one more wire beside MCP; SERVE-SPACES calls it for each of its
WIRES. ADDRESSES: where to listen. TOKENS: the alist from a token to a member's name, or
NIL. ALLOWED-HOSTS: as in SERVE-SPACES. A method that signals leaves nothing running."))

(defgeneric stop-space-wire (wire)
  (:documentation "End what START-SPACE-WIRE began; nothing when WIRE does not serve."))

(defun space-service-port (service)
  (http-server-protocol:server-port (first (%service-https service))))

(defun %url-host (host)
  "HOST as a URL or a Host header names it: an IPv6 address in brackets."
  (format nil "~:[~a~;[~a]~]" (find #\: host) host))

(defun space-service-url (service)
  (format nil "http://~a:~d/mcp" (%url-host (%service-host service))
          (space-service-port service)))

(defun %check-tokens (spaces tokens)
  (loop for (token . member) in tokens
        do (unless (and (stringp token) (plusp (length token)))
             (error 'serve-error :message "a token is a string with something in it"))
           (unless (some (lambda (space) (admitted-p space member)) spaces)
             (error 'serve-error
                    :message (format nil "a token is for ~s, who is no [[member]] of the spaces"
                                     member)))))

(defun serve-spaces (spaces &key (host "127.0.0.1") hosts (port 8080) tokens allowed-hosts
                              (approval-timeout space:*approval-timeout*) (name "demiurge")
                              tools wires)
  "Serve SPACES (open spaces) over HTTP and let their experts work in the
background. Returns a SPACE-SERVICE; STOP-SERVING-SPACES ends it.

TOKENS, an alist from a bearer token to the name of a [[member]], decides who
asks. Without TOKENS everybody is the member \"local\", HOST has to be a
loopback address, and nobody can answer an approval. PORT 0 picks a free one.
HOSTS: more addresses to listen on, on the same port, as a LAN address next to
the loopback one; the rule for HOST holds for each.
TOOLS: functions from the SPACE-SERVER to a further MCP tool.
WIRES: what serves the spaces on a port of its own, at the same addresses and for
the same TOKENS, such as the apps (demiurge/console/wire). See START-SPACE-WIRE."
  (let ((spaces (if (listp spaces) spaces (list spaces)))
        (addresses (remove-duplicates (cons host hosts) :test #'string-equal :from-end t)))
    (%check-tokens spaces tokens)
    (unless (or tokens (and (every #'loopback-address-p addresses)
                            (not (eq :any allowed-hosts))))
      (error 'serve-error
             :message "without tokens spaces are served on a loopback address only"))
    (let* ((server (make-space-server spaces :member (if tokens nil "local") :name name
                                             :approval-timeout approval-timeout))
           (https '())
           (started '())
           (service nil))
      (unwind-protect
           (progn
             (dolist (tool tools)
               (mcp:register-tool server (funcall tool server)))
             (let ((app (make-space-app server :tokens tokens
                                               :allowed-hosts (if (and hosts (listp allowed-hosts))
                                                                  (append (mapcar #'%url-host addresses) allowed-hosts)
                                                                  allowed-hosts))))
               (dolist (address addresses)
                 (push (http-server-protocol:serve
                        app :host address :port port
                        :backend (or http-server-protocol:*http-server-backend*
                                     (http-server-backend-async:make-async-backend)))
                       https)
                 ;; a free port is the same one for all
                 (setf port (http-server-protocol:server-port (first https)))))
             (dolist (wire wires)
               (start-space-wire wire spaces :addresses addresses :tokens tokens
                                             :allowed-hosts allowed-hosts)
               (push wire started))
             (dolist (space spaces)
               (bb:start-scheduler (space:space-board space)))
             (setf service (make-instance 'space-service :server server :host host
                                                         :https (reverse https)
                                                         :wires started)))
        (unless service
          (mapc #'stop-space-wire started)
          (mapc #'http-server-protocol:stop https)
          (stop-space-server server)))
      service)))

(defun stop-serving-spaces (service)
  "Stop the HTTP server of SERVICE and its wires. The spaces stay open, and their
experts go on until CLOSE-SPACE."
  (mapc #'stop-space-wire (%service-wires service))
  (mapc #'http-server-protocol:stop (%service-https service))
  (stop-space-server (space-service-server service)))

(defun serve-member (space member &key (approval-timeout space:*approval-timeout*))
  "Serve the open SPACE to one more program of MEMBER, the name of a [[member]], on a free port
of the loopback interface. Returns a SPACE-SERVICE and the token that means MEMBER there: 32
random bytes, made for this and known to nobody else. STOP-SERVING-SPACES ends both. Unlike
SERVE-SPACES it does not set the experts to work."
  (let ((tokens (list (cons (secrets-protocol:token-urlsafe 32) member)))
        (server nil)
        (service nil))
    (%check-tokens (list space) tokens)
    (unwind-protect
         (progn
           (setf server (make-space-server (list space) :approval-timeout approval-timeout)
                 service (make-instance
                          'space-service
                          :server server :host "127.0.0.1" :wires '()
                          :https (list (http-server-protocol:serve
                                        (make-space-app server :tokens tokens)
                                        :host "127.0.0.1" :port 0
                                        :backend (or http-server-protocol:*http-server-backend*
                                                     (http-server-backend-async:make-async-backend))))))
           (values service (car (first tokens))))
      (when (and server (null service)) (stop-space-server server)))))

;;; Stdio

(defun serve-spaces-stdio (spaces &key (member "local")
                                    (approval-timeout space:*approval-timeout*))
  "Serve SPACES to the process on the other end of standard input and output, as
MEMBER: who starts this process says who that is. Blocks. Nobody can answer an
approval here: the wire authenticates nobody."
  (let ((server (make-space-server spaces :member member :approval-timeout approval-timeout)))
    (unwind-protect
         (progn
           (dolist (space spaces)
             (bb:start-scheduler (space:space-board space)))
           (%start-stdio server))
      (stop-space-server server))))
