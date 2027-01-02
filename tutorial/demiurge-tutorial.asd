;;;; What docs/TUTORIAL.md runs: a program for one small space. `demiurge` is the published
;;;; package, not the checkout around this directory.

(defsystem "demiurge-tutorial"
  :version "0.1.0"
  :description "The program of the Demiurge tutorial"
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
               "toml-backend-tomlet")
  :serial t
  :components ((:file "models")
               (:file "house")
               (:file "visitor"))
  :in-order-to ((test-op (test-op "demiurge-tutorial/tests"))))

(defsystem "demiurge-tutorial/tests"
  :version "0.1.0"
  :description "Does what docs/TUTORIAL.md says, and compares the screens"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("demiurge-tutorial" "rove")
  :serial t
  :components ((:file "reader")
               (:file "steps")
               (:file "tutorial-test"))
  :perform (test-op (o c)
             (unless (uiop:symbol-call '#:rove '#:run c)
               (error "The tutorial does not do what it says."))))
