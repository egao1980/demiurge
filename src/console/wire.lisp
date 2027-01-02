(defpackage #:demiurge/console/wire
  (:use #:cl)
  (:local-nicknames (#:console #:demiurge/console)
                    (#:serve #:demiurge/serve)
                    (#:space #:demiurge/space)
                    (#:ui #:ui-protocol)
                    (#:headless #:stack-ui-headless)
                    (#:wire #:ui-wire)
                    (#:ws #:ui-wire.ws)
                    (#:secrets #:secrets-protocol)
                    (#:encoding #:encoding-protocol)
                    (#:server #:http-server-protocol)
                    (#:hunchentoot #:http-server-backend-hunchentoot)
                    (#:policy #:policy-protocol)
                    (#:log #:log-protocol)
                    (#:html #:html-protocol)
                    (#:canvas #:canvas-protocol)
                    (#:webview #:ui-backend-webview)
                    (#:cross-origin #:middleware-cross-origin)
                    (#:session #:session-protocol)
                    (#:bt2 #:bordeaux-threads-2))
  (:export
   #:app-wire
   #:make-app-wire
   #:app-wire-port
   #:app-url
   #:pair-member
   #:unpair-member
   ;; conditions
   #:apps-in-clear
   #:apps-in-clear-hosts
   #:app-page-url)
  (:documentation
   "The apps of served spaces over ui-wire (docs/SPACE-S6.md, section Over the wire)."))

(in-package #:demiurge/console/wire)

;;; One program, one run and one endpoint for each app and member: a seat. The address
;;; names the seat and the token proves the member, so what a view claims of itself (the
;;; principal of its hello) decides nothing. Everybody who looks at a run sees what its
;;; member may read, and no seat has views of two members.
;;;
;;; Who has no seat gets the same answers as who has the wrong token: the door.

(define-condition apps-in-clear (serve:serve-error)
  ((hosts :initarg :hosts :reader apps-in-clear-hosts))
  (:documentation "Tokens would cross a network that others can read.")
  (:report (lambda (condition stream)
             (format stream "The apps would be served without TLS on ~{~a~^, ~}, where others can read the tokens and what is shown."
                     (apps-in-clear-hosts condition)))))

(defparameter *wire-path* "/ws"
  "What the listener of a seat is asked for, whatever the address of the seat is.")

(defparameter *loopback-names* '("127.0.0.1" "localhost" "::1"))
(defparameter *wildcards* '("0.0.0.0" "::"))

;;; The display of a run that only views look at ------------------------------------------

(defclass no-display (headless:headless-backend) ()
  (:documentation "The backend of a served run. An instance goes on for weeks: it keeps no
log of operations, and an error of the program is not the end of the process."))

(defmethod ui:backend-commit :after ((backend no-display))
  (headless:ui-ops ui:*ui* :clear t))

(defun go-on (condition)
  "Lose the message or the frame that CONDITION is about, and go on when it lets us."
  (let ((restart (some (lambda (name) (find-restart name condition))
                       '(ui:skip-message ui:use-previous-view ui:detach-view continue))))
    (log:log-error "an app over the wire" :error (princ-to-string (type-of condition))
                                          :goes-on (and restart t))
    (when restart (invoke-restart restart))))

(defmethod ui:backend-run-loop :around ((backend no-display) run)
  ;; leaving the loop ends the run, and the next view that comes gets a new one
  (block loop
    (handler-bind ((error (lambda (condition)
                            (go-on condition)
                            (return-from loop nil))))
      (call-next-method))))

;;; A seat -------------------------------------------------------------------------------

(defclass seat ()
  ((space :initarg :space :initform nil :reader seat-space)
   (app :initarg :app :reader seat-app)
   (principal :initarg :principal :initform nil :reader seat-principal
              :documentation "(:person NAME) or (:agent NAME), which every view here has.")
   (tokens :initarg :tokens :initform '() :reader seat-tokens)
   (run-options :initarg :run-options :initform '() :reader seat-run-options)
   (listener-options :initarg :listener-options :reader seat-listener-options)
   (store :initform (wire:make-credential-store) :reader seat-store
          :documentation "The credentials of paired views. They outlive a run.")
   (lock :initform (bt2:make-lock :name "app over the wire") :reader seat-lock)
   (run :initform nil :accessor seat-run)
   (close :initform nil :accessor seat-close)
   (listener :initform nil :accessor seat-listener)))

(defgeneric seat-program (seat)
  (:documentation "A new program for the run of SEAT, and what to call at its end.")
  (:method ((seat seat))
    (multiple-value-bind (program close)
        (space:make-app (seat-space seat) (seat-app seat) (second (seat-principal seat)))
      ;; whoever dials, from this machine too: an image for them is another rule's
      (when (typep program 'console:console)
        (setf (console:console-remote-p program) t))
      (values program close))))

(defgeneric start-seat-run (seat program options)
  (:documentation "A live run of PROGRAM for SEAT, on a thread of its own. OPTIONS are those of
ui-protocol:run-ui.")
  (:method ((seat seat) program options)
    (apply #'headless:start-headless-ui program :backend (make-instance 'no-display) options)))

(defun known-token-p (token tokens)
  "Every one of TOKENS is compared, each in constant time."
  (and (stringp token)
       (handler-case
           (let ((known nil))
             (dolist (candidate tokens known)
               (when (secrets:constant-time-equal token candidate)
                 (setf known t))))
         ;; text that no UTF-8 can spell
         (encoding:encoding-error () nil))))

(defun empty-seat (seat)
  "The run of SEAT, if any, and its views end. The lock of SEAT is held."
  (let ((listener (shiftf (seat-listener seat) nil))
        (run (shiftf (seat-run seat) nil))
        (close (shiftf (seat-close seat) nil)))
    (when listener (ws:stop-wire-listener listener))
    (when (and run (ui:ui-run-live-p run)) (ui:ui-stop run))
    (when close (funcall close))))

(defun take-seat (seat)
  "The listener of SEAT, in front of a live run: a person may have closed the last one."
  (bt2:with-lock-held ((seat-lock seat))
    (unless (and (seat-run seat) (ui:ui-run-live-p (seat-run seat)))
      (empty-seat seat)
      (let ((taken nil))
        (unwind-protect
             (multiple-value-bind (program close) (seat-program seat)
               (setf (seat-close seat) close
                     (seat-run seat) (start-seat-run
                                      seat program
                                      ;; what one types, the others on this run see
                                      (list* :audience-rules (ui:ui-audience-rules :echo :per-view)
                                             (seat-run-options seat)))
                     (seat-listener seat) (apply #'ws:make-wire-listener
                                                 (seat-endpoint seat)
                                                 :path *wire-path*
                                                 (seat-listener-options seat))
                     taken t))
          (unless taken (empty-seat seat)))))
    (seat-listener seat)))

(defun seat-endpoint (seat)
  (wire:make-wire-endpoint
   (seat-run seat)
   :credentials (seat-store seat)
   :authenticate (lambda (hello)
                   (and (known-token-p (getf hello :token) (seat-tokens seat))
                        (seat-principal seat)))))

;;; The door: where a dial goes that no seat is for ------------------------------------------

(defclass door (seat) ())
(defclass nothing () ())

(defmethod seat-program ((seat door)) (make-instance 'nothing))
(defmethod ui:ui-init ((program nothing)) nil)
(defmethod ui:ui-update ((program nothing) model message) (declare (ignore message)) model)
(defmethod ui:ui-view ((program nothing) model)
  (declare (ignore model))
  (ui:window '() :key "main" :title ""))

;;; The wire -----------------------------------------------------------------------------

(defclass app-wire ()
  ((asked-port :initarg :port :reader app-wire-asked-port)
   (agent-access :initarg :agent-access :reader app-wire-agent-access)
   (hosts :initarg :hosts :reader app-wire-hosts)
   (origins :initarg :origins :reader app-wire-origins)
   (away-timeout :initarg :away-timeout :reader app-wire-away-timeout)
   (web-p :initarg :web :reader app-wire-web-p)
   (page-app :initform nil :accessor app-wire-page-app
             :documentation "The Clack app of the pages, while WIRE serves them (web.lisp).")
   (session-life :initarg :session-life :reader app-wire-session-life)
   (lock :initform (bt2:make-lock :name "apps over the wire") :reader app-wire-lock)
   (spaces :initform '() :accessor app-wire-spaces)
   (tokens :initform '() :accessor app-wire-tokens)
   (listener-options :initform '() :accessor app-wire-listener-options)
   (seats :initform (make-hash-table :test 'equal) :reader app-wire-seats
          :documentation "Path -> seat.")
   (door :initform nil :accessor app-wire-door)
   (address :initform nil :accessor app-wire-address)
   (servers :initform '() :accessor app-wire-servers))
  (:documentation "The apps of the spaces of a service, over ui-wire. See MAKE-APP-WIRE."))

(defun make-app-wire (&key (port 0) (agent-access :none) (hosts '()) (origins '())
                        (away-timeout 600) web (session-life 43200))
  "Serves the [[app]] entries of spaces over ui-wire, one WebSocket address for each space,
app and member (APP-URL). Give it to DEMIURGE/SERVE:SERVE-SPACES in :WIRES.

A view says its token in its hello: one of the :TOKENS of the service that is this
member's, or the credential of a pairing (PAIR-MEMBER). Without one there is no access, on
loopback too. Each view has the principal (:person NAME) or (:agent NAME), whatever it says
of itself, and a run shows what its one member may read.

PORT: 0 is a free one, APP-WIRE-PORT has it then.
AGENT-ACCESS: what members that are no persons may do, over their own runs: :NONE, they are
not let in; :READ, :ACT, or a policy of policy-protocol, as :VIEW-ACCESS of ui-protocol.
HOSTS: more names this server is reached by, as behind a proxy, without port or brackets.
ORIGINS: the origins whose pages may dial, such as \"https://shell.example\".
AWAY-TIMEOUT: seconds after which a view whose link dropped is given up.
WEB: true serves the persons among the members a page too, at the same address in a browser
(APP-PAGE-URL). It asks for a token or a pairing code. See docs/CONSOLE-WEB.md.
SESSION-LIFE: seconds after which a browser has to sign in again."
  (check-type port (integer 0 65535))
  (check-type agent-access (or (member :none :read :act) policy:policy))
  (check-type hosts list)
  (check-type away-timeout (real (0)))
  (check-type session-life (integer 1))
  (make-instance 'app-wire :port port :agent-access agent-access :hosts hosts
                           :origins origins :away-timeout away-timeout
                           :web (and web t) :session-life session-life))

(defun app-wire-port (wire)
  "The port WIRE listens on, or NIL when it does not serve."
  (let ((server (first (app-wire-servers wire))))
    (and server (server:server-port server))))

(defun member-principal (wire space name)
  "The principal of the views of the member NAME of SPACE, and NIL when WIRE lets it not in;
the second value says why."
  (let ((member (find name (space:space-members space)
                      :key #'space:member-name :test #'equal)))
    (cond ((null member) (values nil "it is no [[member]]"))
          ;; (:person \"user\") is whoever sits at the display of a run
          ((equal name "user") (values nil "the name user is the display's own person"))
          ((string-equal "person" (space:member-kind member)) (list :person name))
          ((eq :none (app-wire-agent-access wire))
           (values nil "only persons are let in (:agent-access)"))
          (t (list :agent name)))))

(defun seat-path (space app member)
  (format nil "/apps/~a/~a/~a" (space:space-name space) app member))

(defun ensure-seat (wire space app principal)
  "The seat of PRINCIPAL, made when it is not there. The lock of WIRE is held."
  (destructuring-bind (kind name) principal
    (let* ((path (seat-path space app name))
           (there (gethash path (app-wire-seats wire)))
           (agent-access (app-wire-agent-access wire)))
      (cond ((null there)
             (setf (gethash path (app-wire-seats wire))
                   (apply
                    #'make-instance
                    (if (and (app-wire-web-p wire) (eq :person kind)) 'page-seat 'seat)
                    :space space :app app :principal principal
                    :tokens (loop for (token . member) in (app-wire-tokens wire)
                                  when (equal member name) collect token)
                    :listener-options (app-wire-listener-options wire)
                    :run-options (list :away-timeout (app-wire-away-timeout wire)
                                       ;; the events of a view
                                       :view-access (if (eq :agent kind) agent-access :act)
                                       ;; the commands of an agent, and who else in this
                                       ;; image may look: nobody at a person's run
                                       :agent-access (if (eq :agent kind) agent-access :none))
                    (when (and (app-wire-web-p wire) (eq :person kind))
                      (page-seat-options wire space app name)))))
            ((and (eq space (seat-space there)) (equal app (seat-app there))
                  (equal principal (seat-principal there)))
             there)
            ;; a slash in a name
            (t (error 'serve:serve-error
                      :message (format nil "two apps would have the address ~a" path)))))))

(defun find-seat (wire path)
  (bt2:with-lock-held ((app-wire-lock wire))
    (let ((seat (gethash path (app-wire-seats wire))))
      (if (and seat (space:space-open-p (seat-space seat)))
          seat
          (app-wire-door wire)))))

(defun upgrade-p (env)
  "Does ENV ask for a WebSocket? The listener of a seat looks at the rest."
  (let ((headers (getf env :headers)))
    (and headers (string-equal "websocket" (or (gethash "upgrade" headers) "")))))

(defun answer (wire env)
  "The Clack app of WIRE."
  (if (and (app-wire-page-app wire) (not (upgrade-p env)))
      (funcall (app-wire-page-app wire) env)
      (let* ((path (getf env :path-info))
             (seat (and (eql 0 (search "/apps/" path)) (find-seat wire path))))
        (if seat
            (funcall (ws:wire-listener-app (take-seat seat)) (list* :path-info *wire-path* env))
            '(404 (:content-type "text/plain; charset=utf-8") ("Not found."))))))

(defun listener-hosts (wire addresses allowed-hosts)
  (if (eq :any allowed-hosts)
      :any
      (remove-duplicates
       (append *loopback-names*
               (set-difference addresses *wildcards* :test #'string=)
               (mapcar (lambda (host) (string-trim "[]" host)) allowed-hosts)
               (app-wire-hosts wire))
       :test #'string-equal :from-end t)))

(defmethod serve:start-space-wire ((wire app-wire) spaces
                                   &key (addresses '("127.0.0.1")) tokens allowed-hosts)
  (when (app-wire-servers wire)
    (error 'serve:serve-error :message "this app wire serves already"))
  (let ((open (remove-if #'serve:loopback-address-p addresses))
        (started nil))
    (when open
      (cerror "Serve them in clear, as behind a proxy that has TLS."
              'apps-in-clear :hosts open))
    (unwind-protect
         (let ((seats '()))
           (setf (app-wire-spaces wire) spaces
                 (app-wire-tokens wire) tokens
                 (app-wire-listener-options wire)
                 (list :hosts (listener-hosts wire addresses allowed-hosts)
                       :origins (app-wire-origins wire))
                 (app-wire-page-app wire)
                 (and (app-wire-web-p wire)
                      (make-page-app wire (app-wire-page-hosts wire)))
                 (app-wire-door wire)
                 (make-instance 'door :run-options '(:agent-access :none)
                                      :listener-options (app-wire-listener-options wire)))
           (bt2:with-lock-held ((app-wire-lock wire))
             (dolist (space spaces)
               (dolist (app (space:space-apps space))
                 (dolist (member (remove-duplicates (mapcar #'cdr tokens) :test #'equal))
                   (let ((principal (member-principal wire space member)))
                     (when principal
                       (push (ensure-seat wire space (space:app-entry-name app) principal)
                             seats)))))))
           ;; now, so that an unknown program is told to who serves
           (mapc #'take-seat (cons (app-wire-door wire) seats))
           (let ((port (app-wire-asked-port wire)))
             (dolist (address addresses)
               (push (server:serve (lambda (env) (answer wire env))
                                   :host address :port port
                                   ;; the one that takes an upgrade to a WebSocket
                                   :backend (hunchentoot:make-hunchentoot-backend))
                     (app-wire-servers wire))
               (setf port (app-wire-port wire))))
           (setf (app-wire-address wire)
                 (if (member (first addresses) *wildcards* :test #'string=)
                     "127.0.0.1"
                     (first addresses))
                 started t))
      (unless started (serve:stop-space-wire wire))))
  wire)

(defmethod serve:stop-space-wire ((wire app-wire))
  (mapc #'server:stop (shiftf (app-wire-servers wire) '()))
  (let ((seats (bt2:with-lock-held ((app-wire-lock wire))
                 (prog1 (loop for seat being the hash-values of (app-wire-seats wire)
                              collect seat)
                   (clrhash (app-wire-seats wire)))))
        (door (shiftf (app-wire-door wire) nil)))
    (dolist (seat (if door (cons door seats) seats))
      (bt2:with-lock-held ((seat-lock seat))
        (empty-seat seat))))
  (setf (app-wire-spaces wire) '()
        (app-wire-page-app wire) nil
        (app-wire-tokens wire) '())
  wire)

;;; Addresses and pairings -----------------------------------------------------------------

(defun app-name (space app)
  "The name of the [[app]] APP of SPACE, or of its only one when APP is NIL."
  (let ((names (mapcar #'space:app-entry-name (space:space-apps space))))
    (cond ((member app names :test #'equal) app)
          ((and (null app) names (null (rest names))) (first names))
          (t (error 'space:unknown-app :space space :name app)))))

(defun app-url (wire space member &key app)
  "The address where MEMBER dials the [[app]] APP of SPACE (its only one when NIL), for
ui-wire.ws:wire-dial. It says nothing about whether MEMBER is let in, and is no secret. Do
not put a token in it: a token goes into the hello."
  (unless (app-wire-servers wire)
    (error 'serve:serve-error :message "this app wire does not serve"))
  (format nil "ws://~:[~a~;[~a]~]:~d/apps/~a/~a/~a"
          (find #\: (app-wire-address wire)) (app-wire-address wire) (app-wire-port wire)
          (quri:url-encode (space:space-name space))
          (quri:url-encode (app-name space app))
          (quri:url-encode member)))

(defun pair-member (wire space member &key app)
  "Let one more view of MEMBER in, without a token. Returns a code to type into the view
(make-wire-view :pairing CODE), the time it dies, 120 seconds on, and the address to dial.
The code works once; the view is given a credential of its own, for thirty days or until
UNPAIR-MEMBER or the end of the service. A new code takes the place of the last one."
  (let ((url (app-url wire space member :app app)))
    (unless (member space (app-wire-spaces wire))
      (error 'serve:serve-error :message "this app wire does not serve that space"))
    (multiple-value-bind (principal why) (member-principal wire space member)
      (unless principal
        (error 'serve:serve-error :message (format nil "~s is not let in: ~a" member why)))
      (let ((seat (bt2:with-lock-held ((app-wire-lock wire))
                    (ensure-seat wire space (app-name space app) principal))))
        (multiple-value-bind (code dies)
            (wire:issue-pairing-code (seat-store seat) "pairing" :principal principal)
          (values code dies url))))))

(defun unpair-member (wire space member &key app)
  "End every view that was paired as MEMBER, and a code nobody used yet. Returns how many
credentials were live. Those who have a token stay."
  (let ((seat (bt2:with-lock-held ((app-wire-lock wire))
                (gethash (seat-path space (app-name space app) member)
                         (app-wire-seats wire)))))
    (if (null seat)
        0
        (let ((store (seat-store seat)))
          (wire:revoke-pairing-code store)
          (loop for credential in (wire:list-credentials store)
                when (eq :live (wire:credential-state credential))
                  do (wire:revoke-credential store credential)
                  and count t)))))
