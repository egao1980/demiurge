;;;; What record.lisp needs to film the demo. Kept out of demiurge.asd: no user of demiurge
;;;; needs a browser.

(defsystem "demiurge-lessons-film"
  :version "0.1.0"
  :description "The systems that film the demo of lessons over MCP and in the console"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "demiurge" "0.28.0")
               "demiurge/console/terminal"
               "demiurge/serve"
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
