(in-package #:demiurge/images)

;;; A REPL on the instance itself (docs/IMAGES.md, section 5). Nobody may by default: an
;;; operator rule has to name the action attach-instance. What is evaluated is written down
;;; before it runs, and the gate is asked each time.

(defclass instance-link ()
  ((space :initarg :space :reader instance-link-space)
   (member :initarg :member :reader instance-link-member)
   (resource :initarg :resource :reader instance-link-resource)
   (connection :initform nil :accessor place-connection))
  (:documentation "A REPL on this very image, for one person. See ATTACH-INSTANCE."))

(defmethod place-package ((place instance-link)) "COMMON-LISP-USER")

(defun serve-this-image ()
  "Start a Slynk server in this image on a free loopback port. Returns the port."
  (uiop:with-temporary-file (:pathname file)
    (uiop:delete-file-if-exists file)
    (let* ((forms (repl:server-loader-forms "slynk" (namestring file)
                                            :systems '("slynk" "slynk/mrepl")))
           (start (first (last forms))))
      (dolist (form (append (butlast forms)
                            ;; Slynk writes its news to the error output of the moment it was
                            ;; loaded: the terminal of a console, or a stream that is closed
                            (list "(setf slynk:*log-output* (make-broadcast-stream))" start)))
        (eval (let ((*package* (find-package :cl-user))) (read-from-string form)))))
    (loop repeat 100
          for port = (and (uiop:file-exists-p file)
                          (ignore-errors (parse-integer (uiop:read-file-string file)
                                                        :junk-allowed t)))
          when port return port
          do (sleep 0.1)
          finally (error "Slynk did not start."))))

(defun let-in (link form)
  "Ask the gate for LINK, and write down that its member is about to do FORM, a string."
  (let ((space (instance-link-space link)) (member (instance-link-member link)))
    (space:require-space-permission space member "attach-instance" (instance-link-resource link)
                                    :arguments (list :evaluate form))
    (space:record-evaluation space member form)))

(defun attach-instance (space member &key (resource "instance"))
  "A REPL on this image itself for MEMBER, the name of a person of SPACE. Returns an
INSTANCE-LINK. The gate is asked for the action attach-instance on RESOURCE, \"instance\" or
\"instance/remote\", which an operator rule has to name. That it is attached is recorded, as is
all that is done then. The server that is started takes this connection and no other."
  (unless (space:space-open-p space) (error 'space:space-not-open :space space))
  (require-slynk space "instance")
  (let ((link (make-instance 'instance-link :space space :member member :resource resource))
        (attached nil))
    (let-in link ";; attached to the instance")
    (let ((connection (repl:repl-connect (slynk:make-slynk-backend) :port (serve-this-image))))
      (unwind-protect
           (progn
             (repl:repl-close-listener connection)
             (setf (place-connection link) connection)
             (space:call-at-close space link (lambda () (detach-instance link)))
             (setf attached t))
        (unless attached (repl:repl-disconnect connection))))
    link))

(defun detach-instance (link)
  "End LINK. That is recorded too while the space is open. Ending it twice does nothing."
  (let ((connection (place-connection link)) (space (instance-link-space link)))
    (when connection
      (setf (place-connection link) nil)
      (repl:repl-disconnect connection)
      (when (space:space-open-p space)
        (space:call-at-close space link nil)
        (space:record-evaluation space (instance-link-member link) ";; left the instance")))
    link))

(defun attached (link)
  (or (place-connection link)
      (error 'image-error :space (instance-link-space link) :name "instance"
                          :message "it is not attached any more")))

(defmethod evaluate ((place instance-link) form)
  (attached place)
  (let-in place form)
  (repl:repl-eval (attached place) form :package (place-package place)
                                        :timeout *evaluation-timeout*))

(defmethod pick-restart ((place instance-link) state restart &optional value)
  (attached place)
  (let-in place (format nil ";; restart ~a~@[ with ~a~]" (repl:restart-info-name restart) value))
  (invoke-restart-info place state restart value))
