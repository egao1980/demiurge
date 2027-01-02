;;;; What record.lisp needs to film the demo. Kept out of demiurge.asd: a film needs a browser
;;;; and ffmpeg.

(defsystem "demiurge-console-drafts-film"
  :version "0.1.0"
  :description "The systems that film the demo of drafts in the console"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "demiurge" "0.45.0")
               "demiurge/console/terminal"
               "event-backend-libuv"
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
