;;;; The demo of a space in an editor: the command of demiurge/acp with a scripted model. `cl-repo
;;;; bundle` here saves it as an executable, for the film in a real editor (README.md).

(defsystem "demiurge-editor-demo"
  :version "0.1.0"
  :description "A space as an agent in an editor, with a scripted model"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "demiurge" "0.53.0")
               "demiurge/acp"
               "demiurge/space"
               "acp-protocol"
               "acp-backend-stdio"
               "rpc-backend-stdio"
               "ai-agent-protocol"
               "llm-protocol"
               "cl-stack-pathlib"
               ;; brings the SQLite library with it, for the executable
               (:version "sqlite" "0.2.1.3"))
  :build-pathname "demiurge-acp-demo"
  :entry-point "demiurge/editor-demo:toplevel"
  :components ((:file "script")))
