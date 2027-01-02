(defpackage #:demiurge/console/web
  (:use #:cl)
  (:local-nicknames (#:console #:demiurge/console)
                    (#:space #:demiurge/space)
                    (#:ui #:ui-protocol)
                    (#:webview #:ui-backend-webview))
  (:export #:run-web-console #:run-web-app)
  (:documentation "The console of a space in the browser of this machine (docs/CONSOLE-WEB.md)."))

(in-package #:demiurge/console/web)

;;; The display is ui-backend-webview's own: a server on 127.0.0.1, and an address that is good
;;; for one browser, once. Who is somewhere else comes through demiurge/console/wire.

(defun show (program close options)
  "Run PROGRAM in a page until its window is closed, then call CLOSE."
  (destructuring-bind (&key (mode :browser) (open t) (port 0) (agent-access :none)
                       &allow-other-keys)
      options
    (when (typep program 'console:console)
      (setf (console:console-in-page-p program) t))
    (unwind-protect
         (apply #'ui:run-ui program
                :backend (webview:make-webview-backend :mode mode :open open :port port)
                :agent-access agent-access
                (loop for (key value) on options by #'cddr
                      unless (member key '(:mode :open :port :agent-access))
                        append (list key value)))
      (when close (funcall close)))))

(defun run-web-console (space member &rest options)
  "DEMIURGE/CONSOLE:RUN-CONSOLE in the system's browser, for whoever sits at this machine. Blocks
until the console is closed.

OPTIONS are those of ui-protocol:run-ui, and
OPEN: true opens the browser; NIL opens nothing; a function is called once with the address
instead. The address lets one browser in, once: it is a secret.
PORT: of 127.0.0.1, 0 for a free one.
MODE: :BROWSER, or :HELPER for a window of its own, which demiurge/console/window opens.

No agent may look at it unless :AGENT-ACCESS says so, and it has no Lisp console."
  (let ((console (console:make-console space member)))
    (show console (lambda () (console:close-console console)) options)))

(defun run-web-app (space app member &rest options)
  "DEMIURGE/CONSOLE:RUN-APP in the system's browser: the [[app]] called APP of SPACE. OPTIONS as
for RUN-WEB-CONSOLE."
  (multiple-value-bind (program close) (space:make-app space app member)
    (show program close options)))
