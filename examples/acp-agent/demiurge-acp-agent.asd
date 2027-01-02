;;;; The command that an editor starts, from the published demiurge: `cl-repo bundle` in this
;;;; directory saves it as dist/demiurge-acp/demiurge-acp (README.md). Helpers of your own that are
;;;; Lisp go in a file here, under :components.

(defsystem "demiurge-acp-agent"
  :version "0.1.0"
  :description "A demiurge space as an agent in an editor, saved as an executable"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "demiurge" "0.53.0")
               "demiurge/acp"
               ;; brings the SQLite library with it, for the executable
               (:version "sqlite" "0.2.1.3"))
  :build-pathname "demiurge-acp"
  :entry-point "demiurge/acp:toplevel")
