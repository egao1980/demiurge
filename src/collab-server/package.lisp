(defpackage #:demiurge/collab-server
  (:use #:cl)
  (:local-nicknames (#:collab #:demiurge/collab)
                    (#:serve #:demiurge/serve)
                    (#:space #:demiurge/space))
  (:export
   #:start-collab-server
   #:stop-collab-server
   #:collab-server
   #:collab-server-space
   #:collab-server-url
   #:import-collab-file
   #:compact-journal
   #:state-directory-in-use
   #:state-directory-in-use-directory
   #:main
   #:toplevel
   #:collab-server-port)
  (:documentation "A demiurge instance with one space, whose sections are the
collab records: start, stop, import, and the command line for it."))
