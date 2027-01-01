(defpackage #:demiurge/collab
  (:use #:cl)
  (:local-nicknames (#:bb #:blackboard-protocol)
                    (#:bt2 #:bordeaux-threads-2)
                    (#:collab #:collab-protocol)
                    (#:json #:json-protocol)
                    (#:mcp #:mcp-protocol)
                    (#:policy #:policy-protocol)
                    (#:serve #:demiurge/serve)
                    (#:space #:demiurge/space))
  (:export
   #:mount-collab
   #:collab-mount
   #:collab-mount-space
   #:collab-mount-store
   #:collab-tool
   #:refresh-collab-sections
   #:*collab-sections*
   #:space-store
   #:make-space-store
   #:space-store-space
   #:import-collab-records
   #:space-store-error
   #:space-store-error-space
   #:space-store-error-message
   #:collab-bids-error
   #:collab-bids-error-section
   #:collab-bids-error-entry
   #:collab-bids-error-message)
  (:documentation "The collab tool of collab-mcp for a space: each call passes the
gate of the space, and the records are on its board to read."))
