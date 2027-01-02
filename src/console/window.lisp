(defpackage #:demiurge/console/window
  (:use #:cl)
  (:local-nicknames (#:web #:demiurge/console/web))
  (:export #:run-window-console #:run-window-app)
  (:documentation "The console of a space in a window with the web engine of the system: WebView2,
WKWebView or WebKitGTK (docs/CONSOLE-WEB.md)."))

(in-package #:demiurge/console/window)

;;; The window has a process of its own, the helper of cl-stack-webview. What is in it can fail or
;;; be closed without the instance. The one-time token reaches it on its standard input: unlike
;;; the address a browser is opened with, it is in no list of processes.

(defun run-window-console (space member &rest options)
  "DEMIURGE/CONSOLE:RUN-CONSOLE in a window of its own, for whoever sits at this machine. Blocks
until the window is closed. OPTIONS as for DEMIURGE/CONSOLE/WEB:RUN-WEB-CONSOLE.

Where no window can be opened, as without a display or a web engine,
UI-BACKEND-WEBVIEW:WEBVIEW-MODE-UNAVAILABLE is signalled; its restart USE-BROWSER goes on in the
system's browser."
  (apply #'web:run-web-console space member :mode :helper options))

(defun run-window-app (space app member &rest options)
  "DEMIURGE/CONSOLE:RUN-APP in a window of its own: the [[app]] called APP of SPACE. As
RUN-WINDOW-CONSOLE."
  (apply #'web:run-web-app space app member :mode :helper options))
