(defsystem "demiurge/space"
  :version "0.51.0"
  :description "Spaces: manifest, persistent journaled board, members and the policy gate"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; No dependency on the core "demiurge" system: the core depends on this one.
  :depends-on ((:version "blackboard-protocol" "0.9.0")
               (:version "blackboard-journal" "0.8.2")
               (:version "task-protocol" "0.10.2")
               (:version "task-backend-sql" "0.4.0")
               "sql-protocol"
               "sql-backend-sqlite3"
               (:version "policy-protocol" "0.9.0")
               "policy-protocol/settings"
               (:version "logic-protocol" "0.11.0")
               "logic-protocol/choices"
               (:version "logic-backend-datalog" "0.8.2")
               (:version "sat-protocol" "0.9.0")
               (:version "sat-backend-cdcl" "0.5.1")
               (:version "optimize-protocol" "0.14.0")
               "optimize-protocol/acceptance"
               "optimize-protocol/logic"
               (:version "optimize-backend-simplex" "0.4.0")
               (:version "schema-protocol" "0.10.3")
               "toml-protocol"
               "toml-backend-tomlet"
               "bordeaux-threads"
               "trivial-garbage"
               (:version "datetime-protocol" "0.1.3")
               (:version "memory-protocol" "0.1.1")
               "crypto-protocol"
               "encoding-protocol")
  :serial t
  :pathname "src/space"
  :components ((:file "package")
               (:file "conditions")
               (:file "registry")
               (:file "space")
               (:file "policy")
               (:file "facts")
               (:file "manifest")
               (:file "experts")
               (:file "justification")
               (:file "repeat")
               (:file "function-expert")
               (:file "rules-expert")
               (:file "solver-expert")
               (:file "constraints")
               (:file "optimize")
               (:file "board")
               (:file "approvals")
               (:file "checkers")
               (:file "chronicle")
               (:file "reflection")
               (:file "control")
               (:file "impasses")
               (:file "learning")
               (:file "assistant-prompt")
               (:file "assistant")
               (:file "tool-calls")
               (:file "turns")
               (:file "evaluation")
               (:file "drafts")
               (:file "draft-view")
               (:file "accept"))
  :in-order-to ((test-op (test-op "demiurge/space/tests"))))

(defsystem "demiurge"
  :version "0.51.0"
  :description "Self-improving expert-system core for cl-stack (defexpert + agent-ks + controller)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge/space"
               (:version "acp-protocol" "0.1.2")
               (:version "acp-backend-stdio" "0.1.1")
               (:version "policy-protocol" "0.9.0")
               (:version "blackboard-protocol" "0.6.0")
               (:version "blackboard-journal" "0.7.0")
               (:version "capability-protocol" "0.6.0")
               (:version "ai-agent-protocol" "0.29.0")
               (:version "ai-agent-protocol/mcp" "0.5.0")
               "conversation-protocol"
               "conversation-backend-sql"
               "steer-protocol"
               "event-protocol"
               ;; the loop an agent runs in, and the transport of its model
               (:version "event-backend-libuv" "0.3.0")
               (:version "http-protocol" "0.17.0")
               (:version "http-backend-async" "0.10.2")
               (:version "json-protocol" "0.20.0")
               "log-protocol"
               "rag-protocol"
               "rag-backend-text"
               "rag-backend-sql"
               "llm-protocol"
               "llm-protocol/router"
               (:version "llm-protocol-openai" "0.13.0")
               (:version "eval-protocol" "0.2.0")
               (:version "task-protocol" "0.10.2")
               (:version "task-backend-sql" "0.1.1")
               "sql-protocol"
               "sql-backend-sqlite3"
               "telemetry-protocol"
               "cl-stack-config"
               "bordeaux-threads"
               "decision-protocol"
               (:version "memory-protocol" "0.1.1")
               (:version "datetime-protocol" "0.1.3"))
  :properties (:cl-repo
               (:provides ("demiurge"
                           "demiurge/space"
                           "demiurge/improve"
                           "demiurge/observe"
                           "demiurge/serve"
                           "demiurge/images"
                           "demiurge/client"
                           "demiurge/corporate"
                           "demiurge/llama-cpp"
                           "demiurge/render"
                           "demiurge/collab"
                           "demiurge/collab-server"
                           "demiurge/console"
                           "demiurge/console/terminal"
                           "demiurge/console/wire"
                           "demiurge/acp"
                           "demiurge/ingest"
                           "demiurge/workflows"
                           "demiurge/bundle"
                           "demiurge/cli")
                :ci (:with ("event-backend-libuv"
                            "sql-backend-sqlite3"
                            "log-backend-log4cl"
                            "telemetry-backend-otlp"
                            "crypto-backend-ironclad"
                            "json-backend-jzon"
                            "toml-backend-tomlet"
                            "cli-protocol"
                            "cli-backend-clingon"
                            "slynk"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "extensions")
               (:file "config")
               (:file "observe-hooks")
               (:file "persistence")
               (:file "profile")
               (:file "request")
               (:file "domain")
               (:file "tools")
               (:file "memory")
               (:file "agent-ks")
               (:file "decision-ks")
               (:file "controller")
               (:file "space-expert")
               (:file "harness")
               (:file "acp-harness")
               (:file "reflection")
               (:file "assistant")
               (:file "echo-expert" :pathname "../examples/echo-expert")
               (:file "decision-expert" :pathname "../examples/decision-expert")
               (:file "cl-dev-expert" :pathname "../examples/cl-dev-expert"))
  :in-order-to ((test-op (test-op "demiurge/space/tests")
                         (test-op "demiurge/collab/tests")
                         (test-op "demiurge/images/tests")
                         (test-op "demiurge/console/tests")
                         (test-op "demiurge/acp/tests")
                         (test-op "demiurge/integration/tests")
                         (test-op "demiurge/tutorial/tests")
                         (test-op "demiurge/tests"))))

(defsystem "demiurge/improve"
  :version "0.51.0"
  :description "Self-improvement cycle for demiurge (versioned-ks + eval gates)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge" "demiurge/space" "schema-protocol"
               (:version "eval-protocol" "0.2.0")
               "compute-protocol"
               "rag-protocol"
               "rag-backend-text"
               "bordeaux-threads")
  :serial t
  :pathname "src/improve"
  :components ((:file "package")
               (:file "versioned-ks")
               (:file "sandbox")
               (:file "promotion")
               (:file "cycle")
               (:file "learning")))

(defsystem "demiurge/observe"
  :version "0.51.0"
  :description "Observability subsystem: span/metric taxonomy, health, profiles"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge" "telemetry-protocol" "log-protocol"
               "llm-protocol" "rag-protocol" "task-protocol"
               "task-backend-sql" "sql-protocol")
  :serial t
  :pathname "src/observe"
  :components ((:file "package")
               (:file "taxonomy")
               (:file "logging")
               (:file "health")
               (:file "profiles")))

(defsystem "demiurge/serve"
  :version "0.51.0"
  :description "Serve an expert-domain over MCP / A2A / AG-UI"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge"
               "demiurge/space"
               "demiurge/improve"
               "demiurge/observe"
               "llm-protocol"
               (:version "blackboard-wire" "0.3.0")
               "blackboard-wire/mcp"
               "blackboard-wire/a2a"
               "blackboard-wire/ag-ui"
               (:version "mcp-protocol" "0.9.0")
               "mcp-backend-stdio"
               (:version "mcp-backend-streamable-http" "0.12.0")
               "a2a-backend-jsonrpc"
               "ag-ui-backend-sse"
               "http-server-protocol"
               "http-server-backend-async"
               (:version "secrets-protocol" "0.4.0")
               "rpc-protocol"
               "json-protocol"
               "encoding-protocol"
               "log-protocol"
               "bordeaux-threads")
  :serial t
  :pathname "src/serve"
  :components ((:file "package")
               (:file "feedback")
               (:file "mcp")
               (:file "a2a")
               (:file "ag-ui")
               (:file "tui")
               (:file "app")
               (:file "space-tool")
               (:file "space-lessons")
               (:file "space-drafts")
               (:file "space-server")))

(defsystem "demiurge/corporate"
  :version "0.51.0"
  :description "The corporate profile: OIDC login, LDAP roles, tenants, Postgres, OTLP"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge"
               "demiurge/observe"
               "cl-stack-oauth2"
               "cl-stack-jwt"
               "ldap-protocol"
               "conversation-protocol"
               "conversation-backend-sql"
               "task-backend-sql"
               "sql-protocol"
               "sql-backend-postgres"
               "sql-migrate"
               "rag-backend-text"
               "rag-backend-pgvector"
               "rag-backend-hybrid"
               "log-backend-log4cl"
               "telemetry-backend-otlp")
  :serial t
  :pathname "src/corporate"
  :components ((:file "package")
               (:file "profile")))

(defsystem "demiurge/llama-cpp"
  :version "0.51.0"
  :description "The llama-cpp kind of [[llm.catalog]]: a model file run in this process"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge" (:version "llm-backend-llama-cpp" "0.4.3"))
  :pathname "src"
  :components ((:file "llama-cpp")))

(defsystem "demiurge/collab"
  :version "0.51.0"
  :description "The collab tool of collab-mcp served for a space: calls pass the gate, the records are sections to read"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge/space"
               "demiurge/serve"
               "blackboard-protocol"
               (:version "collab-mcp" "0.8.0")
               "collab-mcp/tool"
               (:version "collab-protocol" "0.7.0")
               "json-protocol"
               "log-protocol"
               "mcp-protocol"
               "policy-protocol"
               "bordeaux-threads"
               "trivial-garbage")
  :serial t
  :pathname "src/collab"
  :components ((:file "package")
               (:file "store")
               (:file "collab")
               (:file "bids")))

(defsystem "demiurge/collab-server"
  :version "0.51.0"
  :description "One space with the collab records as its sections, served as a program: what scripts/collab.* of a workspace start"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge/collab"
               "demiurge/serve"
               "demiurge/space"
               ;; its command line: call, and the options of serve
               (:version "collab-mcp" "0.8.0")
               (:version "collab-backend-sql" "0.6.0")
               (:version "blackboard-journal" "0.7.1")
               (:version "process-protocol" "0.18.0")
               "sysinfo-protocol"
               "sql-protocol"
               "sql-backend-sqlite3"
               "toml-backend-tomlet"
               "json-backend-jzon"
               "crypto-backend-ironclad")
  :serial t
  :pathname "src/collab-server"
  :components ((:file "package")
               (:file "server")
               (:file "command")))

(defsystem "demiurge/images"
  :version "0.51.0"
  :description "Lisp images beside the instance, started for a space: a person's REPL image, a worker"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge/space"
               "demiurge/serve"
               (:version "repl-protocol" "0.20.1")
               (:version "repl-backend-slynk" "0.5.0")
               (:version "supervisor-protocol" "0.7.1")
               (:version "process-protocol" "0.20.0")
               "usocket"
               "trivial-garbage"
               "bordeaux-threads")
  :serial t
  :pathname "src/images"
  :components ((:file "package")
               (:file "launcher")
               (:file "person")
               (:file "instance")))

(defsystem "demiurge/client"
  :version "0.51.0"
  :description "A served space from another image, as one of its members: what a person types in the Lisp console"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; nothing of demiurge: this is loaded into the person's image
  :depends-on ((:version "blackboard-wire" "0.3.0")
               "blackboard-wire/mcp"
               (:version "mcp-protocol" "0.13.1")
               (:version "mcp-backend-streamable-http" "0.12.0")
               "http-protocol"
               (:version "http-backend-async" "0.10.2")
               (:version "event-backend-libuv" "0.3.0")
               "json-backend-jzon")
  :serial t
  :pathname "src/client"
  :components ((:file "package")
               (:file "client")))

(defsystem "demiurge/console"
  :version "0.51.0"
  :description "The console: a ui-protocol program over a space, for a person and the agents beside them"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge/space"
               ;; the turns of the assistant
               "demiurge"
               ;; the trial of a lesson
               "demiurge/improve"
               "demiurge/images"
               (:version "repl-protocol" "0.20.1")
               (:version "blackboard-protocol" "0.9.0")
               ;; what happened is read from the journal of the board
               "blackboard-journal"
               (:version "policy-protocol" "0.9.0")
               ;; what needs the member and what is offered on an item are rules
               (:version "logic-protocol" "0.11.0")
               "logic-backend-datalog"
               (:version "command-protocol" "0.1.2")
               (:version "ui-protocol" "0.29.1")
               "ui-protocol/commands"
               ;; what a suggested prompt changes
               (:version "diff-protocol" "0.5.2")
               "sexp-protocol"
               "serdes-protocol"
               "canvas-protocol"
               "bordeaux-threads")
  :serial t
  :pathname "src/console"
  :components ((:file "package")
               (:file "present")
               (:file "projection")
               (:file "explain")
               (:file "commands")
               (:file "attention")
               (:file "feed")
               (:file "forms")
               (:file "turn")
               (:file "program")
               (:file "screen")
               (:file "lisp")
               (:file "lessons")
               (:file "drafts")
               (:file "draft-work")
               (:file "assistant")
               (:file "run")
               (:file "conversation")))

(defsystem "demiurge/console/terminal"
  :version "0.51.0"
  :description "The console of a space in this terminal"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge/console"
               (:version "ui-backend-tui" "0.8.2")
               (:version "tui-backend-tty" "0.2.1"))
  :pathname "src/console"
  :components ((:file "terminal")))

(defsystem "demiurge/console/web"
  :version "0.51.0"
  :description "The console of a space in the browser of this machine"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge/console"
               (:version "ui-backend-webview" "0.11.0"))
  :pathname "src/console"
  :components ((:file "browser")))

(defsystem "demiurge/console/wire"
  :version "0.51.0"
  :description "The apps of served spaces over ui-wire and in a browser: one run for each member, whom the server decides"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge/console"
               "demiurge/serve"
               (:version "ui-wire" "0.17.0")
               "ui-wire/ws"
               (:version "ui-protocol" "0.29.1")
               "ui-protocol/headless"
               ;; the pages: a run mounted behind the login here
               (:version "ui-backend-webview" "0.11.0")
               (:version "session-protocol" "0.3.1")
               (:version "middleware-cross-origin" "0.2.0")
               "canvas-protocol"
               (:version "html-protocol" "0.7.1")
               (:version "secrets-protocol" "0.4.0")
               "encoding-protocol"
               "policy-protocol"
               "http-server-protocol"
               (:version "http-server-backend-hunchentoot" "0.12.1")
               "log-protocol"
               "quri"
               "bordeaux-threads")
  :serial t
  :pathname "src/console"
  :components ((:file "wire")
               (:file "web")))

(defsystem "demiurge/acp"
  :version "0.51.0"
  :description "A space as an agent of the Agent Client Protocol: an editor as a way into it"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge/console"
               "demiurge/space"
               "demiurge"
               ;; the option --expert
               "demiurge/bundle"
               (:version "acp-protocol" "0.2.0")
               (:version "acp-backend-stdio" "0.2.0")
               (:version "ai-agent-protocol" "0.29.0")
               (:version "policy-protocol" "0.9.0")
               ;; the MCP servers of the editor
               (:version "mcp-protocol" "0.11.0")
               (:version "mcp-backend-stdio" "0.5.0")
               (:version "cl-stack-pathlib" "0.27.0")
               (:version "json-protocol" "0.20.0")
               "cli-protocol"
               "cli-backend-clingon"
               ;; what an open space needs
               "event-backend-libuv"
               "sql-backend-sqlite3"
               "crypto-backend-ironclad"
               "json-backend-jzon"
               "toml-backend-tomlet"
               "bordeaux-threads")
  :serial t
  :pathname "src/acp"
  :components ((:file "package")
               (:file "session")
               (:file "tools")
               (:file "agent")
               (:file "command")))

(defsystem "demiurge/ingest"
  :version "0.51.0"
  :description "Durable corpus ingest for demiurge (file / IMAP / object-store)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge"
               "doc-extract-protocol"
               "object-store-protocol"
               "mail-protocol"
               "mime-protocol"
               "cl-stack-pathlib"
               "rag-protocol"
               "rag-backend-text")
  :serial t
  :pathname "src/ingest"
  :components ((:file "package")
               (:file "conditions")
               (:file "sources")
               (:file "pipeline")))

(defsystem "demiurge/workflows"
  :version "0.51.0"
  :description "Durable project workflows and deep-research fan-out"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge"
               "websearch-protocol"
               "browser-protocol"
               "doc-extract-protocol"
               "schema-protocol"
               (:version "eval-protocol" "0.2.0")
               "rag-protocol"
               "rag-backend-hybrid"
               "llm-protocol"
               "llm-protocol/schema"
               "llm-protocol/router"
               "task-protocol"
               "mcp-protocol"
               "a2a-protocol"
               "ag-ui-protocol"
               "blackboard-wire/a2a"
               "blackboard-wire/ag-ui"
               "cl-stack-pathlib")
  :serial t
  :pathname "src/workflows"
  :components ((:file "package")
               (:file "reporting")
               (:file "project")
               (:file "workspace")
               (:file "tree")
               (:file "index")
               (:file "deep-research")))

(defsystem "demiurge/render"
  :version "0.51.0"
  :description "Research documents through doc-extract-render, as markdown and PDF"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge" "doc-extract-render" "doc-extract-render-pdf")
  :pathname "src/workflows"
  :components ((:file "render")))

(defsystem "demiurge/bundle"
  :version "0.51.0"
  :description "Expert-bundle packaging and distribution (OCI layout + install)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge"
               "demiurge/ingest"
               "demiurge/improve"
               "cl-stack-pathlib"
               "schema-protocol"
               "closer-mop"
               "encoding-protocol"
               "toml-protocol"
               "toml-backend-tomlet"
               "steer-protocol"
               (:version "eval-protocol" "0.2.0")
               "task-protocol"
               "doc-extract-protocol"
               "llm-protocol"
               "websearch-protocol"
               "rag-protocol"
               "capability-protocol"
               "blackboard-protocol"
               "ai-agent-protocol")
  :serial t
  :pathname "src/bundle"
  :components ((:file "package")
               (:file "manifest")
               (:file "pack")
               (:file "install")
               (:file "expert-config")))

(defsystem "demiurge/cli"
  :version "0.51.0"
  :description "demiurge command-line entrypoint (cli-protocol + clingon)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge"
               "demiurge/serve"
               "demiurge/ingest"
               "demiurge/improve"
               "demiurge/workflows"
               "demiurge/bundle"
               "cli-protocol"
               "cli-backend-clingon"
               "toml-protocol"
               "toml-backend-tomlet"
               "websearch-protocol")
  :build-operation asdf:program-op
  :build-pathname "demiurge"
  :entry-point "demiurge/cli:main"
  :serial t
  :pathname "src/cli"
  :components ((:file "package")
               (:file "command")))

(defsystem "demiurge/tests"
  :depends-on ("demiurge" "demiurge/improve" "demiurge/observe"
               "demiurge/serve" "demiurge/ingest" "demiurge/workflows"
               "demiurge/bundle" "demiurge/cli"
               "demiurge/corporate" "demiurge/render"
               "cl-stack-oauth2" "cl-stack-jwt" "ldap-protocol"
               "llm-protocol" "llm-protocol/schema" "llm-protocol-openai"
               "http-backend-async"
               "event-backend-libuv"
               "sql-backend-sqlite3"
               "crypto-backend-ironclad"
               "json-backend-jzon"
               "toml-backend-tomlet"
               "rag-backend-memory"
               "rag-backend-hybrid"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "helpers")
               (:file "protocol-test")
               (:file "restarts-test")
               (:file "config-test")
               (:file "persistence-test")
               (:file "improve-test")
               (:file "observe-test")
               (:file "serve-test")
               (:file "ingest-test")
               (:file "workflows-test")
               (:file "bundle-test")
               (:file "expert-config-test")
               (:file "cli-test")
               (:file "optional-systems-test")
               (:file "corporate-test")
               (:file "corporate-config-test")
               (:file "corporate-rules-test")
               (:file "corporate-keyword-test")
               (:file "decision-ks-test")
               (:file "decision-demo-test")
               (:file "memory-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))

(defsystem "demiurge/space/tests"
  :description "Contract tests of slice S1 (docs/SPACE-S1.md): manifest, persistent board, the gate, experts in a space, tool grants, the anonymous space"
  :depends-on ("demiurge/space" "demiurge" "demiurge/bundle" "demiurge/improve"
               "demiurge/serve"
               "policy-protocol"
               "blackboard-protocol"
               "blackboard-journal"
               "task-protocol"
               "task-backend-sql"
               "sql-protocol"
               "capability-protocol"
               "llm-protocol"
               "ai-agent-protocol"
               "acp-protocol"
               "telemetry-protocol"
               "bordeaux-threads"
               "trivial-garbage"
               "memory-protocol"
               "event-backend-libuv"
               "http-backend-async"
               "sql-backend-sqlite3"
               "crypto-backend-ironclad"
               "json-backend-jzon"
               "toml-backend-tomlet"
               (:version "optimize-protocol" "0.13.0")
               "optimize-protocol/acceptance"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests/space"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "manifest-test")
               (:file "gate-test")
               (:file "board-test")
               (:file "expert-test")
               (:file "harness-test")
               (:file "write-gate-test")
               (:file "review-fixes-test")
               (:file "function-expert-test")
               (:file "reopen-test")
               (:file "justification-test")
               (:file "rules-expert-test")
               (:file "control-test")
               (:file "tool-call-test")
               (:file "checker-test")
               (:file "constraints-test")
               (:file "optimize-test")
               (:file "memory-test")
               (:file "impasse-test")
               (:file "learning-test")
               (:file "assistant-test")
               (:file "approvals-test")
               (:file "serve-space-test")
               (:file "lesson-tool-test")
               (:file "http-space-test")
               (:file "evaluation-test")
               (:file "draft-test")
               (:file "accept-test")
               (:file "draft-tool-test")
               (:file "draft-expert-test")
               (:file "draft-lesson-test")
               (:file "draft-intended-test")
               (:file "draft-tool-expert-test")
               (:file "repeat-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))

(defsystem "demiurge/collab/tests"
  :description "Tests of slice S3 (docs/SPACE-S3.md): the collab tool on a space, and the collab-protocol conformance suite on a mounted store"
  :depends-on ("demiurge/collab"
               "demiurge/collab-server"
               "collab-mcp"
               (:version "collab-backend-sql" "0.6.0")
               "collab-protocol/conformance"
               "blackboard-protocol"
               "blackboard-journal"
               "task-protocol"
               "task-backend-sql"
               "sql-protocol"
               "policy-protocol"
               "encoding-protocol"
               "http-protocol"
               "bordeaux-threads"
               "event-backend-libuv"
               "http-backend-async"
               "sql-backend-sqlite3"
               "crypto-backend-ironclad"
               "json-backend-jzon"
               "toml-backend-tomlet"
               "rove")
  :serial t
  :pathname "tests/collab"
  :components ((:file "package")
               (:file "fixture")
               (:file "collab-test")
               (:file "store-test")
               (:file "bid-test")
               (:file "server-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :demiurge/collab/tests :run-suites c)
                      (error "tests failed for ~A" (component-name c)))))

(defsystem "demiurge/images/tests"
  :description "Tests of the image launcher (docs/IMAGES.md)"
  :depends-on ("demiurge/images"
               "demiurge/client"
               "demiurge/serve"
               "demiurge/space"
               "repl-protocol"
               "supervisor-protocol"
               "process-protocol"
               "policy-protocol"
               "blackboard-protocol"
               "alexandria"
               "sql-backend-sqlite3"
               "crypto-backend-ironclad"
               "toml-backend-tomlet"
               (:version "rove" "0.15.1"))
  :serial t
  :pathname "tests/images"
  :components ((:file "package")
               (:file "launcher-test")
               (:file "client-test")
               (:file "person-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))

(defsystem "demiurge/console/tests"
  :description "Tests of slice S6 (docs/SPACE-S6.md): the console over a space, and over ui-wire"
  :depends-on ("demiurge"
               "llm-protocol"
               "ai-agent-protocol"
               "demiurge/console"
               "demiurge/console/terminal"
               "demiurge/console/wire"
               "demiurge/console/web"
               "demiurge/serve"
               "demiurge/images"
               "supervisor-protocol"
               "process-protocol"
               "ui-wire/ws"
               "ui-protocol/headless"
               "ui-backend-tui/wire"
               "tui-protocol"
               ;; a terminal in memory
               (:version "tui-backend-terminal" "0.2.0")
               (:version "terminal-backend-lisp" "0.2.2")
               "blackboard-protocol"
               "policy-protocol"
               "bordeaux-threads"
               "event-backend-libuv"
               (:version "html-protocol" "0.7.1")
               (:version "html-backend-plump" "0.2.0")
               "log-protocol"
               (:version "browser-protocol" "0.5.0")
               "browser-protocol/launch"
               "encoding-protocol"
               "http-backend-async"
               "http-protocol"
               "sql-backend-sqlite3"
               "crypto-backend-ironclad"
               "json-backend-jzon"
               "toml-backend-tomlet"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :serial t
  :pathname "tests/console"
  :components ((:file "package")
               (:file "fixture")
               (:file "console-test")
               (:file "lesson-test")
               (:file "people-test")
               (:file "wire-test")
               (:file "web-test")
               (:file "web-scenario-test")
               (:file "lisp-test")
               (:file "assistant-test")
               (:file "draft-test")
               (:file "draft-work-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))

(defsystem "demiurge/acp/tests"
  :description "Tests of a space as an ACP agent (docs/ACP-AGENT.md), from the side of the editor"
  :depends-on ("demiurge/acp"
               "demiurge/console"
               "demiurge/space"
               "demiurge"
               "acp-protocol"
               "acp-backend-stdio"
               "ai-agent-protocol"
               "llm-protocol"
               "mcp-protocol"
               "mcp-backend-stdio"
               "cl-stack-pathlib"
               "json-protocol"
               "process-protocol"
               "bordeaux-threads"
               (:version "rove" "0.15.1"))
  :serial t
  :pathname "tests/acp"
  :components ((:file "package")
               (:file "fixture")
               (:file "agent-test")
               (:file "file-test")
               (:file "process-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))

(defsystem "demiurge/console/web/tests"
  :description "Those of demiurge/console/tests that need a browser, by themselves: for a machine that has one where the others run without"
  :depends-on ("demiurge/console/tests")
  :perform (test-op (o c)
                    (dolist (name '("THE-CONSOLE-DEMO-IN-A-BROWSER"
                                    "THE-DRAFTS-DEMO-IN-A-BROWSER"
                                    "THE-ASSISTANT-DEMO-IN-A-BROWSER"
                                    "A-PERSON-SIGNS-IN-WITH-A-BROWSER"))
                      (unless (symbol-call :rove :run-test
                                           (find-symbol* name :demiurge/console/tests))
                        (error "~A failed for ~A" name (component-name c))))))

(defsystem "demiurge/integration/tests"
  :description "Every part of spaces on one space doing one job: the steps of demos/desk, and what each must leave on the board"
  :depends-on ("demiurge"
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
               (:version "rove" "0.15.1"))
  :serial t
  :components ((:file "desk" :pathname "demos/desk/desk")
               (:file "job" :pathname "demos/desk/job")
               (:file "desk-test" :pathname "tests/integration/desk-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))

(defsystem "demiurge/tutorial/tests"
  :description "Does what docs/TUTORIAL.md says with this checkout, and compares the screens. tutorial/ has a system of its own, for the published package"
  :depends-on ("demiurge"
               "demiurge/space"
               "demiurge/serve"
               "demiurge/console"
               "demiurge/console/terminal"
               "ai-agent-protocol"
               "capability-protocol"
               "http-protocol"
               "json-protocol"
               "llm-protocol"
               "llm-protocol-openai"
               "log-protocol"
               "mcp-protocol"
               "mcp-backend-streamable-http"
               "bordeaux-threads"
               "event-backend-libuv"
               "http-backend-async"
               "sql-backend-sqlite3"
               "crypto-backend-ironclad"
               "json-backend-jzon"
               "toml-backend-tomlet"
               "rove")
  :serial t
  :pathname "tutorial"
  :components ((:file "models")
               (:file "house")
               (:file "visitor")
               (:file "reader")
               (:file "steps")
               (:file "tutorial-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
