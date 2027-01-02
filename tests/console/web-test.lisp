(in-package #:demiurge/console/tests)

;;; The console of a served space in a browser (docs/CONSOLE-WEB.md, section 1): what a
;;; stranger, another member and another site get. Real sockets on 127.0.0.1, and a client that
;;; says what a browser would say, or what none would.

(defvar *http* nil)

(defun http-backend ()
  (or *http*
      (setf http-backend-async:*event-backend-maker* #'event-backend-libuv:make-libuv-backend
            *http* (http-backend-async:make-async-backend))))

(defstruct visitor
  "A browser as far as these tests need one. COOKIE: the one it was given, name=value."
  cookie)

(defun cookie-name (visitor)
  (subseq (visitor-cookie visitor) 0 (position #\= (visitor-cookie visitor))))

(defun cookie-value (visitor)
  (subseq (visitor-cookie visitor) (1+ (position #\= (visitor-cookie visitor)))))

(defun send (visitor method url &rest keys)
  "The response. No redirect is followed."
  (let* ((response (http:send (http-backend)
                              (http:make-http-client (http-backend) :max-redirects 0
                                                                    :timeout *patience*)
                              (apply #'http:make-http-request
                                     :method method :url url
                                     :cookies (and (visitor-cookie visitor)
                                                   (list (cons (cookie-name visitor)
                                                               (cookie-value visitor))))
                                     keys)))
         (given (gethash "set-cookie" (http:response-headers response))))
    (when given
      (let ((given (if (listp given) (first given) given)))
        (setf (visitor-cookie visitor) (subseq given 0 (position #\; given)))))
    response))

(defun body-text (response)
  (let ((body (http:response-body response)))
    (etypecase body
      (null "")
      (string body)
      (vector (encoding-protocol:decode-utf-8-lenient
               (coerce body '(vector (unsigned-byte 8))))))))

(defun visit (visitor method url &rest keys)
  "The status, the body as text, and a function from the name of a header to its value."
  (let ((response (apply #'send visitor method url keys)))
    (values (http:response-status response)
            (body-text response)
            (lambda (name)
              (let ((value (gethash name (http:response-headers response))))
                (if (listp value) (first value) value))))))

(defun body-of (visitor url &rest keys)
  "What VISITOR is shown at URL. A new console first says that it reads the space."
  (soon (lambda ()
          (let ((body (nth-value 1 (apply #'visit visitor :get url keys))))
            (and (not (search "Reading the space" body)) body)))))

(defun page-url (wire space member)
  "The address of the page, without the slash at its end."
  (app-wire:app-page-url wire space member))

(defun below (url path) (format nil "~a/~a" url path))

(defun origin-of (url) (subseq url 0 (position #\/ url :start 8)))

(defun sign-in (visitor url text &rest keys)
  "Send TEXT with the form of the page at URL."
  (apply #'visit visitor :post (below url "sign-in") :form-data (list (cons "secret" text)) keys))

(defun signed-in (url text)
  "A visitor who signed in at URL with TEXT, and the body of the page."
  (let ((visitor (make-visitor)))
    (sign-in visitor url text)
    (values visitor (body-of visitor (below url "")))))

(defun attribute (body name)
  "The value of the first attribute NAME in BODY, as the browser reads it."
  (let* ((found (or (search (format nil "~a=\"" name) body) (error "no ~a" name)))
         (start (+ found (length name) 2)))
    (html:decode-character-references (subseq body start (position #\" body :start start)))))

(defun asked-by (url page name)
  "The address in the attribute NAME of PAGE, the one at URL."
  (format nil "~a~a" (origin-of url) (attribute page name)))

(defun sign-in-page-p (body)
  (and (search "Sign in" body) (not (search "You are" body)) (not (search "ui-0" body))))

(defmacro with-pages ((wire space &rest options) &body body)
  `(with-served-apps (,wire ,space :web t ,@options) ,@body))

(defun stream-of (visitor url page)
  "The stream of frames that PAGE, the one at URL, listens to."
  (http:response-body (send visitor :get (asked-by url page "sse-connect")
                                    :want-stream t :headers '(("Accept" . "text/event-stream")))))

(defun ends-p (stream)
  "Does the server end STREAM? NIL when it goes on for *PATIENCE* seconds, or the client gives up."
  (let ((end (+ (get-internal-real-time) (* *patience* internal-time-units-per-second))))
    (handler-case
        (loop (when (eq :end (read-byte stream nil :end)) (return t))
              (when (> (get-internal-real-time) end) (return nil)))
      (error () nil))))

(defun without (text part)
  "TEXT with PART taken out: what an answer says apart from the address it is for."
  (loop for at = (search part text)
        while at
        do (setf text (concatenate 'string (subseq text 0 at) (subseq text (+ at (length part))))))
  text)

(defun soon (function)
  (loop with end = (+ (get-internal-real-time) (* *patience* internal-time-units-per-second))
        do (let ((value (funcall function))) (when value (return value)))
           (when (> (get-internal-real-time) end) (return nil))
           (sleep 0.05)))

(defparameter *a-report* '(("handle" . "0") ("event" . "shortcut") ("commit" . "1")
                           ("value" . "ctrl+k"))
  "What a page sends when somebody presses a key.")

;;; Who is let in

(deftest a-member-works-in-a-page
  (with-space (s)
    (fill-board s)
    (with-pages (wire s)
      (let ((url (page-url wire s "owner")) (visitor (make-visitor)))
        (multiple-value-bind (status body header) (sign-in visitor url "owner-token")
          (declare (ignore body))
          (ok (eql 303 status))
          (ok (equal (below url "") (format nil "~a~a" (origin-of url) (funcall header "location"))))
          (let ((cookie (funcall header "set-cookie")))
            (ok (search "HttpOnly" cookie))
            (ok (search "SameSite=Strict" cookie))
            (ng (search "Secure" cookie) "a browser keeps no such cookie over http")
            (ng (search "owner-token" cookie))))
        (ok (search "You are owner." (body-of visitor (below url ""))))
        (multiple-value-bind (status body header) (visit visitor :get (below url ""))
          (ok (eql 200 status))
          (ok (search "You are owner." body))
          (ok (search "The tests run one by one." body))
          (testing "nothing that lets in is in the page"
            (ng (search "owner-token" body))
            (ng (search (cookie-value visitor) body)))
          (testing "and what the page may do is said"
            (let ((policy (funcall header "content-security-policy")))
              (dolist (part '("default-src 'none'" "script-src 'self';" "frame-ancestors 'none'"
                              "base-uri 'none'" "form-action 'self'"))
                (ok (search part policy) part))
              (ng (search "unsafe" policy)))
            (ok (equal "same-origin" (funcall header "referrer-policy")))
            (ok (equal "nosniff" (funcall header "x-content-type-options")))
            (ok (equal "no-store" (funcall header "cache-control")))))
        (testing "the address without the slash, with a login, leads to the page"
          (ok (eql 303 (visit visitor :get url))))
        (testing "over https the cookie is for https only"
          (ok (search "Secure" (funcall (nth-value 2 (sign-in (make-visitor) url "owner-token"
                                                              :headers '(("Origin" . "https://127.0.0.1")
                                                                         ("Host" . "127.0.0.1"))))
                                        "set-cookie"))))
        (testing "and terminals of the member are on the same run"
          (ok (sees (dial (app-wire:app-url wire s "owner") :token "owner-token")
                    "The tests run one by one.")))))))

(deftest no-login-no-page
  (with-space (s)
    (fill-board s)
    (with-pages (wire s)
      (let* ((url (page-url wire s "owner"))
             (page (nth-value 1 (signed-in url "owner-token"))))
        (testing "on loopback too"
          (dolist (address (list url (below url "")))
            (multiple-value-bind (status body) (visit (make-visitor) :get address)
              (ok (eql 200 status))
              (ok (sign-in-page-p body)))))
        (testing "nor anything a page asks for"
          (dolist (name '("sse-connect" "script src" "data-ui-event"))
            (ok (eql 403 (visit (make-visitor) :get (asked-by url page name))) name))
          (dolist (name '("data-ui-event" "data-ui-text"))
            (ok (eql 403 (visit (make-visitor) :post (asked-by url page name) :form-data *a-report*))
                name)))
        (testing "a token in the address is not looked at, and not said again"
          (dolist (query '("token" "secret" "canvas-token"))
            (let ((body (body-of (make-visitor) (below url (format nil "?~a=owner-token" query)))))
              (ok (sign-in-page-p body))
              (ng (search "owner-token" body)))))
        (testing "a session id somebody made up"
          (let ((name (cookie-name (signed-in url "owner-token"))))
            (dolist (value (list "" "owner-token" "x" (make-string 43 :initial-element #\a)))
              (ok (sign-in-page-p
                   (body-of (make-visitor :cookie (format nil "~a=~a" name value))
                            (below url "")))))))))))

(deftest who-is-not-let-in-is-told-the-same
  (with-space (s)
    (fill-board s)
    (with-pages (wire s :agent-access :act)
      (let* ((owner (page-url wire s "owner"))
             (name (space:space-name s))
             (base (subseq owner 0 (search name owner))))
        (flet ((answers (url text)
                 (let ((path (subseq url (length (origin-of url)))))
                   (multiple-value-bind (status body) (visit (make-visitor) :get url)
                     (multiple-value-bind (status-2 body-2 header) (sign-in (make-visitor) url text)
                       (list status (without body path)
                             status-2 (without body-2 path) (funcall header "set-cookie")))))))
          (let ((answer (answers owner "owner-tokem")))
            (ok (eql 403 (third answer)))
            (ok (sign-in-page-p (fourth answer)))
            (ok (null (fifth answer)))
            (loop for (what url text)
                    in `(("nothing" ,owner "")
                         ("the token of another member" ,owner "ada-token")
                         ("a name for a token" ,owner "owner")
                         ("no character of a token" ,owner ,(string (code-char 0)))
                         ("an agent, whom the wire lets in" ,(page-url wire s "claude") "claude-token")
                         ("the display's own person" ,(page-url wire s "user") "user-token")
                         ("no member" ,(page-url wire s "nobody") "owner-token")
                         ("no space" ,(format nil "~anone/console/owner" base) "owner-token")
                         ("no app" ,(format nil "~a~a/editor/owner" base name) "owner-token"))
                  do (ok (equal answer (answers url text)) what))))
        (testing "the wire itself does let the agent in"
          (ok (eq :connected (refusal (app-wire:app-url wire s "claude") :token "claude-token"))))))))

(deftest a-session-is-for-one-address
  (with-space (s)
    (fill-board s)
    (space:space-write s "owner" :salaries '(("ada" 4711)))
    (with-pages (wire s)
      (let* ((ada-url (below (page-url wire s "ada") ""))
             (owner-url (below (page-url wire s "owner") ""))
             (ada (signed-in (page-url wire s "ada") "ada-token"))
             (owner (signed-in (page-url wire s "owner") "owner-token")))
        (testing "who has the session id of ada is ada, at hers"
          (let ((body (body-of (make-visitor :cookie (visitor-cookie ada)) ada-url)))
            (ok (search "You are ada." body))
            (ng (search "4711" body))
            (ng (search "salaries" body))))
        (testing "and nobody at the address of the owner, whatever the cookie is called"
          (ok (sign-in-page-p (body-of ada owner-url)))
          (ok (sign-in-page-p
               (body-of (make-visitor :cookie (format nil "~a=~a" (cookie-name owner)
                                                      (cookie-value ada)))
                        owner-url))))
        (testing "the one of the owner does open it"
          (ok (search "You are owner." (body-of owner owner-url))))))))

;;; Another site in the same browser

(deftest another-site-gets-nothing
  (with-space (s)
    (fill-board s)
    (with-pages (wire s)
      (let ((url (page-url wire s "owner")))
        (multiple-value-bind (visitor page) (signed-in url "owner-token")
          (let ((gets (list url (below url "") (below url "leave")
                            (asked-by url page "sse-connect") (asked-by url page "script src")
                            (format nil "~a/canvas.css" (origin-of url)))))
            (flet ((refused (&rest headers)
                     (dolist (get gets)
                       (ok (eql 403 (visit visitor :get get :headers headers))
                           (format nil "~a ~s" (without get (origin-of url)) headers)))
                     (ok (eql 403 (visit visitor :post (asked-by url page "data-ui-event")
                                               :headers headers :form-data *a-report*)))
                     (ok (eql 403 (visit visitor :post (below url "leave") :headers headers)))
                     (ok (eql 403 (sign-in (make-visitor) url "owner-token" :headers headers)))))
              (testing "a page whose name was bound to this machine"
                (refused '("Host" . "elsewhere.example"))
                (refused '("Host" . "elsewhere.example") '("Origin" . "http://elsewhere.example")
                         '("Sec-Fetch-Site" . "same-origin")))
              (testing "a page of another origin, with the cookie"
                (refused '("Origin" . "https://elsewhere.example"))
                (refused '("Origin" . "null")))
              (testing "another port of this machine is the same site, and another origin"
                (refused '("Origin" . "http://127.0.0.1:1") '("Sec-Fetch-Site" . "same-site")
                         '("Sec-Fetch-Mode" . "cors")))))
          (testing "none of it ended the login"
            (ok (search "You are owner." (body-of visitor (below url "")))))
          (testing "the WebSocket of the same address"
            (flet ((status (&rest headers)
                     (handler-case (ui-wire.ws:wire-dial (app-wire:app-url wire s "owner")
                                                         :headers (cons (cons "Cookie" (visitor-cookie visitor))
                                                                        headers))
                       (ui-wire.ws:wire-dial-error (condition)
                         (ui-wire.ws:wire-dial-error-status condition)))))
              (ok (eql 403 (status '("Origin" . "https://elsewhere.example"))))
              (ok (eql 403 (status '("Host" . "elsewhere.example"))))))
          (testing "a login of a page is none for the wire"
            (ok (eq :token (first (refusal (app-wire:app-url wire s "owner")
                                           :token (cookie-value visitor)))))))))))

;;; When it ends

(deftest a-session-ends
  (with-space (s)
    (fill-board s)
    (testing "by signing out, for every tab"
      (with-pages (wire s)
        (let ((url (page-url wire s "owner")))
          (multiple-value-bind (visitor page) (signed-in url "owner-token")
            (let ((stream (stream-of visitor url page))
                  (stolen (make-visitor :cookie (visitor-cookie visitor))))
              (testing "which a link does not do"
                (ok (eql 200 (visit visitor :get (below url "leave"))))
                (ok (search "You are owner." (body-of visitor (below url "")))))
              (ok (eql 303 (visit visitor :post (below url "leave"))))
              (ok (ends-p stream) "an open page gets nothing more")
              (ok (sign-in-page-p (body-of visitor (below url ""))))
              (ok (sign-in-page-p (body-of stolen (below url "")))
                  "nor does who kept the session id"))))))
    (testing "by itself"
      (with-pages (wire s :session-life 1)
        (let* ((url (page-url wire s "owner"))
               (visitor (signed-in url "owner-token"))
               (kept (visitor-cookie visitor)))
          (ok (soon (lambda ()
                      (sign-in-page-p (body-of (make-visitor :cookie kept) (below url "")))))))))))

(deftest a-page-of-a-closed-console
  (with-space (s)
    (fill-board s)
    (with-pages (wire s)
      (let ((url (page-url wire s "owner")))
        (multiple-value-bind (visitor page) (signed-in url "owner-token")
          (let ((stream (stream-of visitor url page))
                (view (dial (app-wire:app-url wire s "owner") :token "owner-token")))
            (ok (sees view "You are owner."))
            (fire view '("main") :close)
            (ok (ends-p stream))
            (flet ((gone (what)
                     (testing what
                       (ok (eql 410 (visit visitor :get (asked-by url page "sse-connect"))))
                       (ok (eql 410 (visit visitor :post (asked-by url page "data-ui-event")
                                                   :form-data *a-report*))))))
              (gone "what the page asks for does not begin a new console")
              (testing "opening the address does"
                (ok (search "You are owner." (body-of visitor (below url "")))))
              (gone "and what the old page says is not taken for the new one"))))))))

(deftest a-page-is-paired
  (with-space (s)
    (fill-board s)
    (with-pages (wire s)
      (let ((code (app-wire:pair-member wire s "ada"))
            (url (page-url wire s "ada")))
        (testing "a code is for its member"
          (ok (eql 403 (sign-in (make-visitor) (page-url wire s "owner") code))))
        (multiple-value-bind (visitor page) (signed-in url (string-downcase code))
          (ok (search "You are ada." page))
          (testing "it works once"
            (ok (eql 403 (sign-in (make-visitor) url code))))
          (let ((other (signed-in url "ada-token"))
                (stream (stream-of visitor url page)))
            (ok (= 1 (app-wire:unpair-member wire s "ada")))
            (ok (ends-p stream))
            (ok (sign-in-page-p (body-of visitor (below url ""))))
            (testing "who has the token of the service stays"
              (ok (search "You are ada." (body-of other (below url "")))))))))
    (testing "without tokens it is the one way in"
      (with-pages (wire s :tokens '())
        (let ((url (page-url wire s "owner")))
          (ok (eql 403 (sign-in (make-visitor) url "")))
          (ok (search "You are owner."
                      (nth-value 1 (signed-in url (app-wire:pair-member wire s "owner"))))))))))

;;; What people, agents and models wrote

(defparameter *hostile*
  (list "<script>document.title='ran'</script>"
        "<img src=x onerror=\"document.title='ran'\">"
        "</textarea></title></style><svg onload=document.title='ran'>"
        "<a href=\"javascript:document.title='ran'\">here</a> javascript:document.title='ran'"
        "\" autofocus onfocus=\"document.title='ran'"
        "<form action=https://elsewhere.example><button>Allow</button></form>"
        ;; a line end that is not one of ours would end an event of the stream.
        ;; No NUL here: the journal loses what follows it (egao1980/sql-protocol)
        (format nil "esc~C[2Jcr~Clf~Crtl~C" (code-char 27) #\Return #\Newline (code-char #x202e)))
  "Texts that are something else when they are not taken for text.")

(defun elements (root)
  "Every element at or below ROOT."
  (let ((found '()))
    (labels ((walk (node)
               (when (html:html-element-p node) (push node found))
               (mapc #'walk (typecase node
                              (html:html-element (html:html-element-children node))
                              (html:html-document (html:html-document-children node))))))
      (walk root))
    (nreverse found)))

(defun foreign-elements (body)
  "What BODY would run, load or send elsewhere, and a page of ours has not."
  (flet ((here-p (address) (and (eql 0 (search "/" address)) (not (eql 0 (search "//" address))))))
    (loop for element in (elements (html:parse body))
          for name = (html:html-element-name element)
          for attributes = (html:html-element-attributes element)
          when (or (member name '("iframe" "object" "embed" "svg" "img" "base") :test #'equal)
                   (and (equal name "script") (null (html:element-attr element "src")))
                   (loop for (key . value) in attributes
                         thereis (or (eql 0 (search "on" key))
                                     (and (member key '("href" "src" "action") :test #'equal)
                                          (not (here-p value))))))
            collect (cons name attributes))))

(defun plain (text) (remove-if-not #'graphic-char-p (remove #\Space text)))

(deftest text-is-text
  (with-space (s)
    (fill-board s)
    (with-pages (wire s)
      (let* ((url (page-url wire s "owner"))
             (visitor (signed-in url "owner-token"))
             (view (dial (app-wire:app-url wire s "owner") :token "owner-token")))
        (ok (sees view "You are owner."))
        ;; the whole text is on the right then
        (open-over-the-wire view "cause")
        (dolist (text *hostile*)
          (space:space-write s "claude" :cause text)
          (space:space-write s "owner" :timings (list (list text 1)))
          (let ((body (soon (lambda ()
                              (let ((body (body-of visitor (below url ""))))
                                (and (find-if (lambda (element)
                                                (equal (plain text) (plain (html:element-text element))))
                                              (elements (html:parse body)))
                                     body))))))
            (ok body (format nil "~s is shown" text))
            (ok (null (foreign-elements (or body ""))) (format nil "~s runs nothing" text))))))))

(deftest a-hostile-address
  (with-space (s)
    (with-pages (wire s)
      (let* ((origin (origin-of (page-url wire s "owner")))
             (body (body-of (make-visitor)
                            (format nil "~a/apps/%22%3E%3Cscript%3Ealert(1)%3C%2Fscript%3E/console/%22%20onfocus%3Dx"
                                    origin))))
        (ok (sign-in-page-p body))
        (ok (null (foreign-elements body)))
        (testing "what is no address is answered, and not with an error of the server"
          (dolist (path '("/apps/%ff/console/owner" "/apps//elsewhere.example/console/owner"
                          "//elsewhere.example/apps/a/b/c" "/apps/a/b/%2e%2e/" "/apps/a/b/c/../../x"
                          "/apps/a%0d%0aSet-Cookie:x/b/c"))
            (multiple-value-bind (status body header) (visit (make-visitor) :get (format nil "~a~a" origin path))
              (ok (member status '(200 403 404)) path)
              (ok (null (foreign-elements body)))
              (ok (null (funcall header "set-cookie"))))))))))

;;; What is kept out, and what is written down

(deftest no-lisp-in-a-page
  (testing "whatever the policy says"
    (with-space (s)
      (let ((console (console:make-console s "owner")))
        (setf (console:console-in-page-p console) t)
        (let ((run (headless:make-headless-ui console :agent-access :read)))
          (unwind-protect
               (progn (until run "You are")
                 (press run "Lisp")
                 (ok (until run "The Lisp console is not in the browser yet. Use a terminal."))
                 (ng (shows-p run "Your own Lisp")))
            (ui:ui-stop run)
            (console:close-console console)))))
    (testing "and the run of a page is such a console"
      (with-space (s)
        (with-pages (wire s)
          (let ((view (dial (app-wire:app-url wire s "owner") :token "owner-token")))
            (ok (sees view "You are owner."))
            (fire view '("main" "commands" "lisp") :click)
            (ok (sees view "The Lisp console is not in the browser yet."))))))))

(deftest pages-do-not-go-in-clear
  (with-space (s)
    (let ((wire (app-wire:make-app-wire :web t)))
      (ok (signals (serve:start-space-wire wire (list s) :tokens *app-tokens*
                                                         :addresses '("127.0.0.1" "192.0.2.1"))
                   'app-wire:apps-in-clear))
      (ok (null (app-wire:app-wire-port wire))))))

(deftest what-lets-in-is-not-in-the-log
  (with-space (s)
    (let ((log (make-string-output-stream))
          (output *error-output*)
          (backend log-protocol:*log-backend*))
      (unwind-protect
           (progn
             ;; the threads of the server have the global values
             (setf *error-output* log
                   log-protocol:*log-backend* (log-protocol:make-stream-log-backend :stream log))
             (with-pages (wire s)
               (let* ((url (page-url wire s "owner"))
                      (visitor (signed-in url "owner-token"))
                      (code (app-wire:pair-member wire s "owner")))
                 (sign-in (make-visitor) url "owner-tokem")
                 (sign-in (make-visitor) url code)
                 (log-protocol:log-error "the log is read")
                 (let ((text (get-output-stream-string log)))
                   (ok (search "the log is read" text))
                   (ng (search "owner-toke" text))
                   (ng (search code text))
                   (ng (search (cookie-value visitor) text))))))
        (setf *error-output* output
              log-protocol:*log-backend* backend)))))

(deftest without-web-there-is-no-page
  (with-space (s)
    (with-served-apps (wire s)
      (let ((url (format nil "http~a" (subseq (app-wire:app-url wire s "owner") 2))))
        (ng (search "Sign in" (body-of (make-visitor) url)))
        (ok (<= 400 (sign-in (make-visitor) url "owner-token")))
        (ok (signals (app-wire:app-page-url wire s "owner") 'serve:serve-error))))))

;;; On this machine, without a service

(defun call-with-web-console (function space &rest options)
  "Call FUNCTION with the address that lets one browser in, and the run."
  (let* ((address nil)
         (name (format nil "web-console-~d" (incf *count*)))
         (thread (bt2:make-thread
                  (lambda ()
                    (apply #'web:run-web-console space "owner"
                           :open (lambda (url) (setf address url)) :name name options))
                  :name name)))
    (unwind-protect
         (progn (or (soon (lambda () address)) (error "no address"))
           (funcall function address (soon (lambda () (ui:find-ui-run name)))))
      (let ((run (ui:find-ui-run name))) (when run (ui:ui-stop run)))
      (bt2:join-thread thread))))

(deftest the-console-in-the-browser-of-this-machine
  (with-space (s)
    (fill-board s)
    (call-with-web-console
     (lambda (address run)
       (let* ((clean (subseq address 0 (position #\? address)))
              (token (subseq address (1+ (position #\= address))))
              (visitor (make-visitor)))
         (ok (eql 0 (search "http://127.0.0.1:" address)))
         (testing "nobody without the address"
           (ok (eql 403 (visit (make-visitor) :get clean)))
           (ok (eql 403 (visit (make-visitor) :get (format nil "~aa" address)))))
         (multiple-value-bind (status body header) (visit visitor :get address)
           (declare (ignore body))
           (ok (eql 303 status))
           (ng (search token (funcall header "location")) "the token is not in the address after that")
           (ng (search token (funcall header "set-cookie"))))
         (let ((body (body-of visitor clean)))
           (ok (search "You are owner." body))
           (ng (search token body)))
         (testing "nor a page whose name was bound to this machine, nor one of another origin"
           (ok (eql 403 (visit visitor :get clean :headers '(("Host" . "elsewhere.example")))))
           (ok (eql 403 (visit visitor :post (asked-by clean (body-of visitor clean) "data-ui-event")
                                       :form-data *a-report*
                                       :headers '(("Origin" . "https://elsewhere.example"))))))
         (testing "and the address is good once"
           (ok (eql 403 (visit (make-visitor) :get address))))
         (testing "no agent, and no Lisp"
           (ok (eq :none (ui:ui-run-agent-access run)))
           (ok (console:console-in-page-p (ui:ui-run-program run))))))
     s)
    (ok (zerop (consoles-on-board s)) "nothing of it is left on the board")))
