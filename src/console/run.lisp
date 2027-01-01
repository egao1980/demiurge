(in-package #:demiurge/console)

(defun run-console (space member &rest options &key (agent-access :none) &allow-other-keys)
  "Show the open SPACE to MEMBER until the window is closed. OPTIONS are those of
ui-protocol:run-ui, :BACKEND among them: a terminal, a window or a page.

An agent that may look at the run sees what MEMBER may read, so AGENT-ACCESS is :NONE
unless you say otherwise: :READ, :ACT or a policy. What an agent does is done by the
member of its name (ui-protocol:*ui-agent*), under the gate."
  (let ((console (make-console space member)))
    (unwind-protect
         (apply #'ui:run-ui console :agent-access agent-access options)
      (close-console console))))
