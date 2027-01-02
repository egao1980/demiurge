;;;; What record.lisp needs to paint the pictures of docs/TUTORIAL.md. Kept apart: no reader of
;;;; the tutorial needs a browser.

(defsystem "demiurge-tutorial-pictures"
  :version "0.1.0"
  :description "The systems that paint the pictures of the tutorial"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "demiurge" "0.46.1")
               "demiurge/console/terminal"
               "demiurge/serve"
               "llm-protocol-openai"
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
