(defpackage #:demiurge/images
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:serve #:demiurge/serve)
                    (#:repl #:repl-protocol)
                    (#:slynk #:repl-backend-slynk)
                    (#:sup #:supervisor-protocol)
                    (#:pp #:process-protocol)
                    (#:bt2 #:bordeaux-threads-2))
  (:export
   #:start-space-image
   #:stop-space-image
   #:space-images
   #:find-space-image
   #:*image-supervisor*
   #:image-supervisor
   #:systems-forms
   ;; an image
   #:space-image
   #:image-name
   #:image-space
   #:image-member
   #:image-resource
   #:image-unit
   #:image-connection
   #:image-channel
   #:image-alive-p
   #:image-pid
   #:image-log
   ;; conditions
   #:image-error
   #:image-error-name
   #:image-error-message
   #:image-did-not-start
   #:image-did-not-start-log
   #:image-exists
   #:image-exists-image
   #:use-existing
   #:person-image
   #:person-image-image
   #:start-person-image
   #:stop-person-image
   #:instance-link
   #:attach-instance
   #:detach-instance
   #:evaluate
   #:pick-restart
   #:interrupt
   #:select-item
   #:place-connection
   #:person-image-service)
  (:documentation
   "Lisp images beside the instance, started for a space (docs/IMAGES.md, section 2)."))
