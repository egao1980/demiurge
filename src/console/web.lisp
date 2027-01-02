(in-package #:demiurge/console/wire)

;;; The apps of served spaces in a browser (docs/CONSOLE-WEB.md). A person's seat has a run that
;;; ui-backend-webview draws, mounted here behind a login. The address names the seat, as it does
;;; for a wire; the login proves the member; a cookie is that login for this seat and no other.
;;;
;;; Who has no login gets the sign-in page, whether there is such a seat or not.

(defparameter *page-policy*
  "default-src 'none'; script-src 'self'; style-src 'self'; img-src 'self' data:; font-src 'self'; connect-src 'self'; form-action 'self'; base-uri 'none'; frame-ancestors 'none'"
  "What a page of ours may load, run and send to: this server.")

(defparameter *page-headers*
  (list :content-security-policy *page-policy*
        ;; no-referrer would take the Origin from the form of the sign-in page
        :referrer-policy "same-origin"
        :x-content-type-options "nosniff"
        :cache-control "no-store"))

(defparameter *longest-form* 4096 "Octets of a sign-in that are looked at.")

(defun encoded (name) (encoding:percent-encode name :safe "-._~"))

(defun page-path (space-name app member)
  "The path of a page, as an address has it, with a slash at its end."
  (format nil "/apps/~a/~a/~a/" (encoded space-name) (encoded app) (encoded member)))

;;; The seat of a person --------------------------------------------------------------------

(defclass page-seat (seat)
  ((path :initarg :path :reader seat-page-path)
   (sessions :initarg :sessions :reader seat-sessions
             :documentation "The session manager of this seat. Its cookie has a name of its own, so
that one browser can be two members.")
   (hosts :initarg :hosts :reader seat-hosts)
   (epoch :initform 0 :accessor seat-epoch
          :documentation "How many runs there were. What a page of an ended run asks for has the
old number in its path, and is not taken for the new one.")
   (page :initform nil :accessor seat-page
         :documentation "The backend that draws the run."))
  (:documentation "A seat whose run pages look at too."))

(defun make-session-manager (life)
  (session:make-session-manager
   :cookie-policy (session:make-cookie-policy
                   :name (format nil "demiurge-~a" (secrets:token-urlsafe 9))
                   :same-site :strict)
   :idle-ttl life :absolute-ttl life))

(defun page-seat-options (wire space app member)
  "What a PAGE-SEAT is made from besides what a seat is."
  (list :path (page-path (space:space-name space) app member)
        :sessions (make-session-manager (app-wire-session-life wire))
        :hosts (app-wire-page-hosts wire)))

(defmethod seat-program :around ((seat page-seat))
  (multiple-value-bind (program close) (call-next-method)
    (when (typep program 'console:console)
      (setf (console:console-in-page-p program) t))
    (values program close)))

(defvar *run-count* 0)
(defvar *run-count-lock* (bt2:make-lock :name "apps in a page"))

(defun next-run-name (seat)
  (bt2:with-lock-held (*run-count-lock*)
    (format nil "~a~d" (seat-page-path seat) (incf *run-count*))))

(defmethod start-seat-run ((seat page-seat) program options)
  (let* ((name (next-run-name seat))
         (backend (webview:make-webview-backend
                   :mode :mounted
                   :prefix (format nil "~ar~d/" (seat-page-path seat) (incf (seat-epoch seat)))
                   :admit (lambda (env) (signed-in-p seat env))
                   :allowed-hosts (seat-hosts seat)))
         (failure nil)
         (thread (bt2:make-thread
                  (lambda ()
                    (block run
                      (handler-bind ((error (lambda (condition)
                                              (if (webview:webview-backend-app backend)
                                                  (go-on condition)
                                                  (setf failure condition))
                                              (return-from run))))
                        (apply #'ui:run-ui program :backend backend :name name options))))
                  :name name)))
    (setf (seat-page seat) backend)
    (loop for run = (ui:find-ui-run name)
          when failure do (error failure)
          when (and run (webview:webview-backend-app backend)) return run
          unless (bt2:thread-alive-p thread)
            do (error 'serve:serve-error :message "the run of a page ended as it began")
          do (sleep 0.005))))

;;; The login ----------------------------------------------------------------------------------

(defun signed-in-p (seat env)
  "Did who sends ENV sign in at SEAT, and does what let them in still hold?"
  (let* ((session (session:begin-session (seat-sessions seat) env))
         (by (session:session-value session "by")))
    (cond ((null by) nil)
          ((equal by "token") t)
          (t (let ((credential (find by (wire:list-credentials (seat-store seat))
                                     :key #'wire:credential-id)))
               (and credential (eq :live (wire:credential-state credential))))))))

(defgeneric let-in (seat text)
  (:documentation "What TEXT, typed into the sign-in page of SEAT, is there: \"token\", the id of
the credential that the pairing code was good for, or NIL.")
  (:method ((seat seat) text)
    ;; the door, and an agent's: a page is for persons
    (declare (ignore text))
    nil)
  (:method ((seat page-seat) text)
    (if (known-token-p text (seat-tokens seat))
        "token"
        (let ((credential (nth-value 1 (wire:redeem-pairing-code (seat-store seat) text))))
          (and credential (wire:credential-id credential))))))

(defun request-header (env name)
  (let ((headers (getf env :headers)))
    (and headers (gethash name headers))))

(defun form-secret (env)
  "What was typed, or the empty text."
  (let ((length (getf env :content-length))
        (body (getf env :raw-body)))
    (or (and body (integerp length) (<= 0 length *longest-form*)
             (let* ((octets (make-array length :element-type '(unsigned-byte 8)))
                    (end (read-sequence octets body))
                    (text (encoding:decode-utf-8-lenient (subseq octets 0 end))))
               (cdr (assoc "secret" (quri:url-decode-params text :lenient t) :test #'equal))))
        "")))

(defun see-other (path)
  (list 303 (list :location path) '()))

(defun cookie-env (env)
  "ENV for who writes the cookie. Behind a proxy the browser came over https and this server does
not see it; the Origin of the form says so."
  (if (eql 0 (search "https://" (or (request-header env "origin") "")))
      (list* :url-scheme "https" env)
      env))

(defun sign-in (seat path env)
  (let ((by (let-in seat (form-secret env))))
    (if (null by)
        (sign-in-page path :refused t)
        (let ((manager (seat-sessions seat)))
          (multiple-value-bind (session env) (session:begin-session manager (cookie-env env))
            (session:regenerate-session-id session)
            (setf (session:session-value session "by") by)
            (session:finish-session manager session env (see-other (seat-page-path seat))))))))

(defun sign-out (seat env)
  (let ((manager (seat-sessions seat)))
    (multiple-value-bind (session env) (session:begin-session manager (cookie-env env))
      (let ((by (session:session-value session "by")))
        (when (integerp by) (wire:revoke-credential (seat-store seat) by)))
      (session:end-session session)
      (session:finish-session manager session env (see-other (seat-page-path seat))))))

;;; The pages that are not the run's ----------------------------------------------------------

(defun plain-page (status title body)
  (list status '(:content-type "text/html; charset=utf-8")
        (list (format nil "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width\"><title>~a</title><link rel=\"stylesheet\" href=\"/canvas.css\"></head><body><main>~a</main></body></html>"
                      title body))))

(defun sign-in-page (path &key refused)
  "The same for every address, but for PATH."
  (plain-page (if refused 403 200)
              "Sign in"
              (format nil "<h1>Sign in</h1>~@[<p role=\"alert\">~a</p>~]<form method=\"post\" action=\"~a\"><label>Token or pairing code <input type=\"password\" name=\"secret\" autocomplete=\"off\" autofocus required></label> <button type=\"submit\">Sign in</button></form><p>Who runs this space gives you one.</p>"
                      (and refused "That was not accepted here.")
                      (html:escape-attribute (format nil "~asign-in" path)))))

(defun leave-page (path)
  (plain-page 200 "Sign out"
              (format nil "<h1>Sign out</h1><p>Every tab with this login closes. The console goes on.</p><form method=\"post\" action=\"~a\"><button type=\"submit\">Sign out</button></form>"
                      (html:escape-attribute (format nil "~aleave" path)))))

(defun plain-text (status text)
  (list status '(:content-type "text/plain; charset=utf-8") (list text)))

;;; A request ----------------------------------------------------------------------------------

(defun page-address (env)
  "What the path of ENV names, /apps/SPACE/APP/MEMBER and maybe more: the three names, and the
rest as it is written, NIL without the slash. NIL when it is no such path."
  (let* ((target (or (getf env :request-uri) ""))
         (parts (uiop:split-string (subseq target 0 (position #\? target)) :separator "/")))
    (when (and (<= 5 (length parts)) (equal '("" "apps") (subseq parts 0 2)))
      (handler-case
          (values (mapcar #'encoding:percent-decode (subseq parts 2 5))
                  (and (nthcdr 5 parts) (format nil "~{~a~^/~}" (nthcdr 5 parts))))
        (encoding:encoding-error () nil)))))

(defun run-answer (seat rest env)
  "What the run of SEAT answers to REST, what comes after the path of the page."
  ;; the document: a run that was closed begins anew. Nothing else a page asks for does that.
  (when (equal "" rest) (take-seat seat))
  (let* ((backend (seat-page seat))
         (app (and backend (webview:webview-backend-app backend)))
         (here (format nil "r~d/" (seat-epoch seat))))
    (flet ((ask (path)
             (funcall app (list* :path-info (format nil "~a~a" (seat-page-path seat) path) env))))
      (cond ((null app) (plain-text 410 "This console was closed."))
            ((equal "" rest) (ask here))
            ((eql 0 (search here rest)) (ask rest))
            (t (plain-text 410 "This page is of a console that was closed."))))))

(defun page-answer (wire env)
  "The Clack app of the pages of WIRE. Host and Origin were looked at."
  (let ((method (getf env :request-method)))
    (multiple-value-bind (names rest) (page-address env)
      (if (null names)
          (if (and (member method '(:get :head)) (equal "/canvas.css" (getf env :path-info)))
              (list 200 (list :content-type (canvas:asset-content-type "canvas.css"))
                    (canvas:asset-octets "canvas.css"))
              (plain-text 404 "Not found."))
          (let* ((path (apply #'page-path names))
                 (seat (find-seat wire (format nil "/apps/~{~a~^/~}" names)))
                 (signed-in (and (typep seat 'page-seat) (signed-in-p seat env)))
                 (reads (member method '(:get :head))))
            (cond ((and (eq :post method) (equal "sign-in" rest)) (sign-in seat path env))
                  ((not signed-in)
                   (if (and reads (member rest '(nil "" "leave") :test #'equal))
                       (sign-in-page path)
                       (plain-text 403 "Sign in first.")))
                  ((null rest) (see-other path))
                  ((equal "leave" rest)
                   (if (eq :post method) (sign-out seat env) (leave-page path)))
                  (t (run-answer seat rest env))))))))

(defun own-origin-p (env)
  "Does ENV come from a page of this server, or from no page? A page says where it is from in
Origin when it posts or dials, and when it reads from another origin."
  (let* ((origin (request-header env "origin"))
         (start (and origin (search "://" origin))))
    (or (null origin)
        (and start (string-equal (or (request-header env "host") "") origin :start2 (+ 3 start))))))

(defun with-page-headers (response)
  "RESPONSE with *PAGE-HEADERS* in place of its own of these names."
  (if (functionp response)
      (lambda (responder)
        (funcall response (lambda (head) (funcall responder (with-page-headers head)))))
      (destructuring-bind (status headers &rest body) response
        (list* status
               (append *page-headers*
                       (loop for (name value) on headers by #'cddr
                             unless (getf *page-headers* name) append (list name value)))
               body))))

(defun make-page-app (wire hosts)
  "The pages of WIRE for a browser that asks for one of HOSTS, and for no page but ours."
  (let ((guarded (cross-origin:wrap-cross-origin
                  (lambda (env)
                    (if (own-origin-p env)
                        (page-answer wire env)
                        (plain-text 403 "Another page may not ask for this.")))
                  :allowed-hosts hosts)))
    (lambda (env) (with-page-headers (funcall guarded env)))))

(defun page-hosts (hosts)
  "HOSTS, names for a wire listener, as the header Host has them."
  (if (listp hosts)
      (mapcar (lambda (host) (if (find #\: host) (format nil "[~a]" host) host)) hosts)
      hosts))

(defun app-wire-page-hosts (wire)
  (page-hosts (getf (app-wire-listener-options wire) :hosts)))

(defun app-page-url (wire space member &key app)
  "The address where MEMBER opens the [[app]] APP of SPACE (its only one when NIL) in a browser. As
APP-URL: no secret, and no place for one. The page asks for a token or a pairing code."
  (unless (app-wire-web-p wire)
    (error 'serve:serve-error :message "this app wire serves no pages (:web)"))
  (unless (app-wire-servers wire)
    (error 'serve:serve-error :message "this app wire does not serve"))
  (format nil "http://~:[~a~;[~a]~]:~d~a"
          (find #\: (app-wire-address wire)) (app-wire-address wire) (app-wire-port wire)
          (string-right-trim "/" (page-path (space:space-name space) (app-name space app) member))))
