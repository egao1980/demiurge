(defpackage #:demiurge/acp
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:console #:demiurge/console)
                    (#:acp #:acp-protocol)
                    (#:stdio #:acp-backend-stdio)
                    (#:agent #:ai-agent-protocol)
                    (#:mcp #:mcp-protocol)
                    (#:policy #:policy-protocol)
                    (#:path #:cl-stack-pathlib)
                    (#:cli #:cli-protocol)
                    (#:bt2 #:bordeaux-threads-2))
  (:export
   #:space-agent
   #:make-space-agent
   #:serve-space-acp
   #:end-sessions
   ;; the command
   #:main
   #:toplevel)
  (:documentation
   "A space as an agent of the Agent Client Protocol: an editor as a way into it
(docs/ACP-AGENT.md)."))
