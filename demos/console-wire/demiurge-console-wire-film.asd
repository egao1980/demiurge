;;;; What record.lisp needs to film the demo. Kept out of demiurge.asd: neither the product
;;;; nor its tests need a browser.

(defsystem "demiurge-console-wire-film"
  :version "0.1.0"
  :description "The systems that film the demo of the console over the wire"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "demiurge" "0.29.0")
               "demiurge/console/wire"
               (:version "ui-backend-tui" "0.8.2")
               "ui-backend-tui/wire"
               (:version "tui-backend-terminal" "0.2.0")
               (:version "terminal-backend-lisp" "0.2.2")
               "event-backend-libuv"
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
