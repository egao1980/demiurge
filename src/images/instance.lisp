(in-package #:demiurge/images)

;;; A REPL on the instance itself (docs/IMAGES.md, section 5). Nobody may by default: an
;;; operator rule has to name the action attach-instance. What is evaluated is written down
;;; before it runs, and the gate is asked each time.

(defclass instance-link ()
  ((space :initarg :space :reader instance-link-space)
   (member :initarg :member :reader instance-link-member)
   (resource :initarg :resource :reader instance-link-resource)
   (connection :initform nil :accessor place-connection)
   (thread :initform nil :accessor instance-link-thread
           :documentation "Serves the connection and evaluates what comes over it."))
  (:documentation "A REPL on this very image, for one person. See ATTACH-INSTANCE."))

(defmethod place-package ((place instance-link)) "COMMON-LISP-USER")

(defun call-with-own-streams (function)
  "Call FUNCTION with a standard input that never has anything, and an output that goes
nowhere. Slynk without threads waits for its connection and for the standard input together,
and prompts on the standard output: those are the terminal the console is drawn on. It can
wait for a stream of a descriptor only, so the input is one end of a silent connection."
  (let ((listener (usocket:socket-listen "127.0.0.1" 0)) (near nil) (far nil))
    (unwind-protect
         (progn
           (setf near (usocket:socket-connect "127.0.0.1" (usocket:get-local-port listener))
                 far (usocket:socket-accept listener))
           (usocket:socket-close (shiftf listener nil))
           (let* ((*standard-input* (usocket:socket-stream near))
                  (*standard-output* (make-broadcast-stream))
                  (*error-output* *standard-output*)
                  (*trace-output* *standard-output*)
                  (*query-io* (make-two-way-stream *standard-input* *standard-output*))
                  (*debug-io* *query-io*))
             (funcall function)))
      (dolist (socket (list listener near far))
        (when socket (ignore-errors (usocket:socket-close socket)))))))

(defun serve-this-image ()
  "Start a Slynk server in this image on a free loopback port. It serves one connection, in the
thread that is the second value, and ends with it. Returns the port first.

Slynk's own way, :SPAWN, has five threads and kills them when it stops (TERMINATE-THREAD). On
macOS a thread killed inside malloc takes its lock along, and the next fork or large
allocation ends the process with signal 9: the instance (egao1980/cl-stack#464). With no
communication style it makes no thread, and has none to kill."
  (uiop:with-temporary-file (:pathname file)
    (uiop:delete-file-if-exists file)
    (flet ((evaluate-here (form)
             (eval (let ((*package* (find-package :cl-user))) (read-from-string form)))))
      (let* ((*standard-output* (make-broadcast-stream))
             (*error-output* *standard-output*)
             (*trace-output* *standard-output*))
        ;; what loading says would be written over the console
        (handler-bind ((warning #'muffle-warning))
          (mapc #'evaluate-here
                (butlast (repl:server-loader-forms "slynk" (namestring file)
                                                   :systems '("slynk" "slynk/mrepl"))))))
      ;; Slynk writes its news to the error output of the moment it was loaded: the terminal
      ;; of a console, or a stream that is closed
      (evaluate-here "(setf slynk:*log-output* (make-broadcast-stream))")
      (let* ((start (format nil "(slynk:start-server ~s :style nil :dont-close nil)"
                            (coerce (namestring file) '(simple-array character (*)))))
             (thread (bt2:make-thread
                      (lambda ()
                        (handler-bind ((warning #'muffle-warning))
                          (call-with-own-streams (lambda () (evaluate-here start)))))
                      :name "demiurge instance REPL")))
        (loop repeat 100
              for port = (and (uiop:file-exists-p file)
                              (ignore-errors (parse-integer (uiop:read-file-string file)
                                                            :junk-allowed t)))
              when port return (values port thread)
              do (sleep 0.1)
              finally (error "Slynk did not start."))))))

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
all that is done then. The server that is started serves this connection and no other."
  (unless (space:space-open-p space) (error 'space:space-not-open :space space))
  (require-slynk space "instance")
  (let ((link (make-instance 'instance-link :space space :member member :resource resource)))
    (let-in link ";; attached to the instance")
    (multiple-value-bind (port thread) (serve-this-image)
      (let ((connection (repl:repl-connect (slynk:make-slynk-backend) :port port))
            (attached nil))
        (unwind-protect
             (progn
               ;; only the first connection is answered: this says that it is ours
               (repl:repl-eval connection "nil" :timeout 30)
               (setf (place-connection link) connection
                     (instance-link-thread link) thread)
               (space:call-at-close space link (lambda () (detach-instance link)))
               (setf attached t))
          (unless attached (repl:repl-disconnect connection)))))
    link))

(defun detach-instance (link)
  "End LINK. That is recorded too while the space is open. Ending it twice does nothing. What is
still evaluated goes on to its end: no thread of the instance is killed."
  (let ((connection (place-connection link)) (space (instance-link-space link)))
    (when connection
      (setf (place-connection link) nil)
      (repl:repl-disconnect connection)
      (loop repeat 50
            while (bt2:thread-alive-p (instance-link-thread link))
            do (sleep 0.02))
      (when (space:space-open-p space)
        (space:call-at-close space link nil)
        (space:record-evaluation space (instance-link-member link) ";; left the instance")))
    link))

(defmethod interrupt ((place instance-link))
  (let ((thread (instance-link-thread place)))
    (when (bt2:thread-alive-p thread)
      ;; the one thread reads and evaluates, so the wire cannot tell it. It stops in the
      ;; debugger of the connection; whether it goes on or ends is the person's choice
      (bt2:interrupt-thread
       thread (lambda ()
                (with-simple-restart (continue "Go on.")
                  (invoke-debugger (make-condition 'simple-condition
                                                   :format-control "Interrupted."))))))
    t))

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
