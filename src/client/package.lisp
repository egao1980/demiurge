(defpackage #:demiurge/client
  (:use #:cl)
  (:local-nicknames (#:mcp #:mcp-protocol)
                    (#:mcp.http #:mcp-backend-streamable-http)
                    (#:wire.mcp #:blackboard-wire/mcp)
                    (#:http #:http-protocol)
                    (#:http.async #:http-backend-async))
  (:export
   #:*space*
   #:*me*
   #:*item*
   #:join-space
   #:leave-space
   #:joined-space
   #:space-name
   #:space-member
   #:call-space
   #:with-space-board
   ;; as DEMIURGE/SPACE has them
   #:space-read
   #:space-write
   #:space-remove
   #:correct-entry
   ;; objects
   #:object
   #:object-name
   #:item
   #:helper
   #:request
   #:suggestion
   #:items
   #:find-item
   #:helpers
   #:requests
   #:suggestions
   ;; short
   #:read-item
   #:write-item
   #:ask-helper
   #:happened
   #:select-item
   ;; conditions
   #:client-error
   #:client-error-text
   #:no-space
   #:not-you
   #:refused
   #:refused-operation
   #:refused-item
   #:refused-reason
   #:retry)
  (:documentation
   "A space from another image, as one of its members (docs/IMAGES.md, section 3)."))

(defpackage #:demiurge-user
  (:use #:cl #:demiurge/client)
  (:documentation "Where a person types in the Lisp console."))
