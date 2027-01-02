(defpackage #:demiurge
  (:use #:cl)
  (:nicknames #:stack-demiurge)
  (:local-nicknames (#:bb #:blackboard-protocol)
                    (#:bt2 #:bordeaux-threads-2)
                    (#:bbj #:blackboard-journal)
                    (#:cap #:capability-protocol)
                    (#:agent #:ai-agent-protocol)
                    (#:agent.mcp #:ai-agent-protocol/mcp)
                    (#:conv #:conversation-protocol)
                    (#:csql #:conversation-backend-sql)
                    (#:steer #:steer-protocol)
                    (#:eval #:eval-protocol)
                    (#:event #:event-protocol)
                    (#:log #:log-protocol)
                    (#:rag #:rag-protocol)
                    (#:llm #:llm-protocol)
                    (#:task #:task-protocol)
                    (#:tbsql #:task-backend-sql)
                    (#:tel #:telemetry-protocol)
                    (#:cfg #:cl-stack-config)
                    (#:http #:http-protocol)
                    (#:http.async #:http-backend-async)
                    (#:llm.openai #:llm-protocol-openai)
                    (#:dec #:decision-protocol)
                    (#:mem #:memory-protocol)
                    (#:dt #:datetime-protocol)
                    (#:ds #:demiurge/space)
                    (#:acp #:acp-protocol))
  (:export
   #:demiurge-error
   #:demiurge-error-message
   #:demiurge-error-cause
   #:unknown-expert
   #:unknown-expert-name
   #:invalid-expert
   #:expert-config-error
   #:expert-config-error-path
   #:expert-config-error-issues
   #:unknown-expert-config-key
   #:unknown-expert-config-key-name
   #:unknown-expert-config-valid-keys
   #:unknown-expert-config-section
   #:missing-event-backend
   #:compute-denied
   #:persistence-error
   #:capability-denied
   #:capability-denied-capability
   #:capability-denied-operation
   #:capability-denied-principal
   #:capability-denied-tenant
   #:tenant-isolation-error
   #:tenant-isolation-expected
   #:tenant-isolation-actual
   #:tenant-isolation-reference
   #:corporate-auth-error
   #:weak-session-secret
   #:weak-session-secret-provided
   #:call-with-demiurge-restarts
   #:with-demiurge-restarts
   #:invoke-retry
   #:invoke-use-value
   #:invoke-skip

   #:demiurge-config
   #:demiurge-config-p
   #:*demiurge-config*
   #:load-demiurge-config
   #:current-demiurge-config
   #:demiurge-config-agenda-max-concurrency
   #:demiurge-config-ksar-timeout-seconds
   #:demiurge-config-session-window-turns
   #:demiurge-config-llm-default-model
   #:demiurge-config-llm-catalog
   #:demiurge-config-paths-data-dir
   #:demiurge-config-workspace-root
   #:demiurge-config-workspace-seed
   #:demiurge-config-improve-enabled
   #:demiurge-config-corporate-oidc-issuer
   #:demiurge-config-corporate-oidc-client-id
   #:demiurge-config-corporate-ldap-url
   #:demiurge-config-corporate-ldap-base-dn
   #:demiurge-config-corporate-ldap-group-role-map
   #:demiurge-config-corporate-postgres-dsn
   #:demiurge-config-corporate-otlp-endpoint
   #:demiurge-config-corporate-tenant-id
   #:demiurge-config-corporate-role-grants
   #:demiurge-config-corporate-session-secret
   #:demiurge-config-corporate-session-kid
   #:demiurge-config-corporate-session-previous-secret
   #:demiurge-config-corporate-session-previous-kid
   #:demiurge-config-corporate-session-issuer
   #:demiurge-config-corporate-session-audience
   #:demiurge-config-corporate-insecure-local

   #:call-with-ksar-observe
   #:call-with-agent-observe
   #:record-agenda-depth
   #:wrap-llm-observe
   #:bare-llm-backend

   #:open-domain-journal
   #:attach-domain-journal
   #:resume-domain
   #:domain-task-id
   #:call-with-durable-ksar
   #:*current-ksar*
   #:fresh-durable-id
   #:durable-activation-id
   #:ensure-board-run-id
   #:assign-board-run-id
   #:journal-effect-receipt
   #:find-effect-receipt

   #:deployment-profile
   #:deployment-profile-p
   #:personal-profile
   #:personal-profile-p
   #:make-personal-profile
   #:corporate-profile
   #:corporate-profile-p
   #:make-corporate-profile
   #:profile-tenant
   #:profile-kind
   #:profile-data-dir
   #:profile-config
   #:profile-session-store
   #:profile-journal
   #:profile-chunker
   #:profile-rag-store
   #:profile-llm-catalog
   #:profile-default-model
   #:profile-skill-store
   #:profile-require-hitl-p
   #:resolve-profile-llm
   #:profile-backend-summary

   #:expert-domain
   #:expert-domain-p
   #:make-expert-domain
   #:instantiate-expert-domain
   #:load-expert-config
   #:expert-name
   #:expert-catalogue
   #:expert-ks-set
   #:expert-steering
   #:expert-corpora
   #:expert-eval-suites
   #:expert-profile
   #:register-expert
   #:unregister-expert
   #:find-expert
   #:require-expert
   #:list-experts
   #:clear-expert-registry
   #:defexpert

   #:agent-ks
   #:agent-ks-p
   #:make-agent-ks
   #:agent-ks-agent
   #:agent-ks-watch
   #:agent-ks-prompt-key
   #:agent-ks-result-key
   #:agent-ks-memory
   #:agent-ks-steering
   #:agent-ks-catalogue
   #:agent-ks-mcp-peer
   #:agent-ks-durability
   #:agent-ks-chronicle
   #:*chronicle-store*
   #:turn-to-memory-record
   #:chronicle-turns
   #:inject-memory-state
   #:ks-watch-keys
   #:catalogue-function-tools
   #:collect-agent-ks-tools
   #:*trial-restricted-catalogue*

   #:decision-ks
   #:decision-ks-p
   #:make-decision-ks
   #:decision-ks-backend
   #:decision-ks-watch
   #:decision-ks-questions
   #:decision-ks-questions-fn
   #:decision-ks-model
   #:decision-ks-result-key
   #:decision-ks-answer-key-fn
   #:serialize-decision-state
   #:decision-answer-section-key
   #:make-decision-record
   #:decision-record-mass
   #:decision-record-model
   #:make-decision-section-lookup

   #:expert-controller
   #:expert-controller-p
   #:make-controller
   #:controller-domain
   #:controller-blackboard
   #:controller-stop-section
   #:register-expert-ks
   #:run-controller
   #:run-expert
   #:space-expert-sections
   #:space-expert-ks
   #:try-agent-ks

   #:make-echo-expert
   #:echo-expert
   #:make-decision-expert
   #:decision-expert
   #:run-decision-demo
   #:make-cl-dev-expert
   #:make-cl-dev-catalogue
   #:cl-dev-expert
   #:lookup-symbol
   #:search-corpus
   #:run-tests

   #:*tenant*
   #:current-tenant
   #:with-tenant
   #:tenant-scope
   #:tenant-of-reference
   #:assert-tenant-scope
   #:tenant-session-id
   #:tenant-task-id
   #:tenant-corpus-name
   #:tenant-budget-scope
   #:*request-session*
   #:*request-transport*
   #:*conversation-id*
   #:request-session
   #:request-session-p
   #:request-session-principal
   #:request-session-tenant
   #:request-session-transport
   #:request-session-conversation-id
   #:make-request-session
   #:merge-request-session
   #:request-session-key
   #:current-request-session
   #:current-request-session-key
   #:fresh-conversation-id
   #:call-with-request-session
   #:with-request-session
   #:*principal*
   #:*principal-roles*
   #:*principal-catalogue*
   #:*capability-denial-audit*
   #:make-principal-catalogue
   #:filter-catalogue-for-roles
   #:role-allowed-ops
   #:operation-granted-p
   #:catalogue-for-request
   #:ldap-groups-for-dn
   #:map-groups-to-roles
   #:wrap-corporate-auth
   #:corporate-profile-session-secret
   #:corporate-profile-session-kid
   #:corporate-profile-session-keys
   #:corporate-profile-session-issuer
   #:corporate-profile-session-audience
   #:corporate-profile-insecure-local-p
   #:+min-session-secret-length+
   #:*session-secret-environ*
   #:strong-session-secret-p
   #:assert-strong-session-secret
   #:encode-session-cookie
   #:decode-session-cookie
   #:session-cookie-header
   #:parse-postgres-dsn
   #:postgres-claimable-lease-sql
   #:claim-task-postgres
   #:make-request-catalogue
   #:agent-ks-tool-grants
   #:tool-grant-matches-p
   #:run-harness-turn
   #:harness-capabilities
   #:interrupt-harness-turn
   #:native-harness
   #:acp-harness
   #:agent-ks-harness
   #:agent-ks-projection
   #:harness-turns
   ;; the assistant of a space (docs/ASSISTANT.md)
   #:assistant-ready-p
   #:run-assistant-turn
   #:try-assistant
   #:note-assistant-turn
   #:assistant-turns
   #:missing-system
   #:missing-system-name
   #:*extensions*
   #:register-extension
   #:find-extension
   #:require-extension
   #:extension-system
   #:call-extensions
   #:observe-event
   #:+span-ksar-execute+
   #:+span-agent-run+
   #:profile-role-grants
   #:profile-authenticates-p
   #:wrap-profile-authentication
   #:default-data-dir
   #:build-llm-catalog
   #:ensure-http-backend
   #:open-sqlite-session-store
   #:open-sqlite-journal
   #:open-sqlite-rag-store
   #:as-string-list
   #:corporate-configuration-error
   #:corporate-configuration-error-keys
   #:make-configured-corporate-profile
   #:complete-corporate-config)
  (:documentation
   "Expert-domain model + KSAR controller. Persistence is the task-protocol journal."))

(in-package #:demiurge)
