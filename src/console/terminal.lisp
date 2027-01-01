(defpackage #:demiurge/console/terminal
  (:use #:cl)
  (:export #:run-terminal-console)
  (:documentation "The console of a space in a terminal (docs/SPACE-S6.md)."))

(in-package #:demiurge/console/terminal)

(defun run-terminal-console (space member &rest options)
  "DEMIURGE/CONSOLE:RUN-CONSOLE in this terminal. Ctrl+k has the commands."
  (apply #'demiurge/console:run-console space member
         :backend (ui-backend-tui:make-ui-tui-backend
                   :terminal (tui-backend-tty:make-tty-backend))
         options))
