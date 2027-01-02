;;;; What the demo needs besides demiurge, and what films it. Kept out of demiurge.asd: the
;;;; product needs no browser of its own.

(defsystem "demiurge-console-web-demo"
  :version "0.1.0"
  :description "The systems of the demo of the console in a browser"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "demiurge" "0.48.0")
               "demiurge/console/wire"
               "demiurge/console/web"
               (:version "ui-backend-tui" "0.8.2")
               "ui-backend-tui/wire"
               (:version "tui-backend-terminal" "0.2.0")
               (:version "terminal-backend-lisp" "0.2.2")
               "http-backend-async"
               "event-backend-libuv"
               "crypto-backend-ironclad"
               "json-backend-jzon"
               "toml-backend-tomlet"
               (:version "terminal-protocol" "0.2.0")
               ;; before the browser client, whose cl+ssl then finds OpenSSL on Windows
               "cl-stack-ssl"
               (:version "browser-protocol" "0.5.0")
               "browser-protocol/launch"
               "encoding-protocol"
               (:version "html-protocol" "0.7.1")))

(defsystem "demiurge-console-web-demo/film"
  :version "0.1.0"
  :description "The systems that film it"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge-console-web-demo"
               "browser-protocol/record"
               (:version "process-protocol" "0.8.0")
               (:version "process-backend-uiop" "0.7.1")))
