;;;; What record.lisp needs beside the published demiurge. It is a system of its own, so that
;;;; `cl-repo ros run` in this directory finds the packages.

(defsystem "demiurge-desk-film"
  :version "0.1.0"
  :description "The systems that film the demo of the release desk"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "demiurge" "0.29.0")
               "demiurge/space"
               "demiurge/improve"
               "demiurge/serve"
               "demiurge/collab"
               "demiurge/console"
               "demiurge/console/wire"
               "acp-protocol"
               "ai-agent-protocol"
               "blackboard-protocol"
               "capability-protocol"
               "collab-protocol"
               "http-protocol"
               "json-protocol"
               "llm-protocol"
               "log-protocol"
               "mcp-protocol"
               "mcp-backend-streamable-http"
               "bordeaux-threads"
               "ui-wire/ws"
               (:version "ui-backend-tui" "0.8.2")
               "ui-backend-tui/wire"
               (:version "tui-backend-terminal" "0.2.0")
               (:version "terminal-backend-lisp" "0.2.2")
               "acp-backend-stdio"
               "event-backend-libuv"
               "http-backend-async"
               "sql-backend-sqlite3"
               "crypto-backend-ironclad"
               "json-backend-jzon"
               "toml-backend-tomlet"
               (:version "terminal-protocol" "0.2.0")
               ;; before the browser client, whose cl+ssl then finds OpenSSL on Windows
               "cl-stack-ssl"
               (:version "browser-protocol" "0.4.4")
               "browser-protocol/launch"
               "browser-protocol/record"
               (:version "process-protocol" "0.8.0")
               (:version "process-backend-uiop" "0.7.1")
               (:version "html-protocol" "0.1.0")))
