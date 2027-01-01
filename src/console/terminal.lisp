(defpackage #:demiurge/console/terminal
  (:use #:cl)
  (:export #:run-terminal-console #:run-terminal-app)
  (:documentation "The console of a space in a terminal (docs/SPACE-S6.md)."))

(in-package #:demiurge/console/terminal)

(defun run-terminal-console (space member &rest options)
  "DEMIURGE/CONSOLE:RUN-CONSOLE in this terminal. Ctrl+k has the commands."
  (apply #'demiurge/console:run-console space member
         :backend (ui-backend-tui:make-ui-tui-backend
                   :terminal (tui-backend-tty:make-tty-backend))
         options))

(defun run-terminal-app (space app member &rest options)
  "DEMIURGE/CONSOLE:RUN-APP in this terminal: the [[app]] called APP of SPACE."
  (apply #'demiurge/console:run-app space app member
         :backend (ui-backend-tui:make-ui-tui-backend
                   :terminal (tui-backend-tty:make-tty-backend))
         options))
