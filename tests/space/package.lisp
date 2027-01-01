;;; Contract tests of slice S1 (docs/SPACE-S1.md). Public symbols only.

(defpackage #:demiurge/space/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:policy #:policy-protocol)
                    (#:bb #:blackboard-protocol)
                    (#:cap #:capability-protocol)
                    (#:bt2 #:bordeaux-threads-2)
                    (#:llm #:llm-protocol)
                    (#:agent #:ai-agent-protocol)
                    (#:serve #:demiurge/serve)
                    (#:mcp #:mcp-protocol)
                    (#:cap #:capability-protocol)
                    (#:bt2 #:bordeaux-threads-2)))
