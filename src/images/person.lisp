(in-package #:demiurge/images)

;;; The image of a person (docs/IMAGES.md, section 3): a REPL that is in the space as that
;;; member and as nobody else. It reaches the space through an endpoint made for it, with a
;;; token made for it, and both end with it.

(defclass person-image ()
  ((image :initarg :image :reader person-image-image :documentation "Its SPACE-IMAGE.")
   (service :initarg :service :reader person-image-service))
  (:documentation "A person's Lisp image, joined to a space. See START-PERSON-IMAGE."))

(defun without (secret text)
  "TEXT with every SECRET in it covered."
  (loop for start = (search secret text)
        while start
        do (setf text (concatenate 'string (subseq text 0 start) "..."
                                   (subseq text (+ start (length secret)))))
        finally (return text)))

(defun join (image service token)
  "Have IMAGE join the space of SERVICE. TOKEN goes over the connection that is closed to
others, and into no file, log or message."
  (flet ((quoted (string) (prin1-to-string (coerce string '(simple-array character (*))))))
    (handler-case
        (evaluate-or-fail
         image
         (format nil "(progn (demiurge/client:join-space :url ~a :token ~a :space ~a) (setf demiurge/client:*item* nil))"
                 (quoted (serve:space-service-url service)) (quoted token)
                 (quoted (space:space-name (image-space image))))
         60)
      (image-did-not-start (condition)
        (error 'image-did-not-start
               :space (image-space image) :name (image-name image)
               :message (format nil "it did not reach the space: ~a"
                                (without token (princ-to-string
                                                (image-error-message condition)))))))
    ;; a REPL remembers the last forms: not this one
    (loop repeat 3 do (evaluate-or-fail image "nil" 60))))

(defun start-person-image (space member name &rest options
                           &key (resource "repl/here") (systems '("demiurge/client"))
                           &allow-other-keys)
  "Start the Lisp image of MEMBER, the name of a person of SPACE, as START-SPACE-IMAGE does
with OPTIONS, and have it join SPACE as MEMBER: *SPACE* and *ME* of DEMIURGE/CLIENT are set in
it. Returns a PERSON-IMAGE; STOP-PERSON-IMAGE ends it with its way in, and so does CLOSE-SPACE."
  (let ((image (apply #'start-space-image space name :member member :resource resource
                                                     :talk :repl :systems systems options))
        (service nil)
        (joined nil))
    (unwind-protect
         (multiple-value-bind (new token) (serve:serve-member space member)
           (setf service new)
           (join image service token)
           (let ((person-image (make-instance 'person-image :image image :service service)))
             (space:call-at-close space (list 'person-image name)
                                  (lambda () (stop-person-image person-image)))
             (setf joined t)
             person-image))
      (unless joined
        (stop-space-image image)
        (when service (serve:stop-serving-spaces service))))))

(defun stop-person-image (person-image)
  "Stop the image, and then nobody has a way in with its token."
  (let* ((image (person-image-image person-image))
         (space (image-space image)))
    (stop-space-image image)
    (serve:stop-serving-spaces (person-image-service person-image))
    (when (space:space-open-p space)
      (space:call-at-close space (list 'person-image (image-name image)) nil))
    person-image))

;;; What a REPL is asked for, whatever image it is on

(defparameter *evaluation-timeout* (* 24 60 60)
  "Seconds an evaluation may take. A person interrupts it before that: INTERRUPT.")

(defgeneric evaluate (place form)
  (:documentation
   "Evaluate FORM, a string, at PLACE, a PERSON-IMAGE or an INSTANCE-LINK. Returns the
EVAL-RESULT or the DEBUGGER-STATE of repl-protocol."))

(defgeneric pick-restart (place state restart &optional value)
  (:documentation
   "Invoke RESTART, a RESTART-INFO of the DEBUGGER-STATE STATE at PLACE, with what the form
VALUE (a string) gives when it takes one. Returns what the evaluation gives then, as EVALUATE."))

(defgeneric place-connection (place)
  (:documentation "The repl-protocol connection to PLACE, or NIL when it is over."))

(defmethod place-connection ((place person-image))
  (image-connection (person-image-image place)))

(defun invoke-restart-info (place state restart value)
  (apply #'repl:repl-invoke-restart (place-connection place) (repl:restart-info-index restart)
         :level (repl:debugger-state-level state)
         (and value (list :arguments (list value) :package (place-package place)))))

(defgeneric place-package (place)
  (:documentation "The name of the package the forms at PLACE are read in."))

(defmethod place-package ((place person-image)) "DEMIURGE-USER")

(defmethod evaluate ((place person-image) form)
  (repl:repl-eval (place-connection place) form :package (place-package place)
                                                :timeout *evaluation-timeout*))

(defmethod pick-restart ((place person-image) state restart &optional value)
  (invoke-restart-info place state restart value))

(defgeneric interrupt (place)
  (:documentation "Interrupt what is evaluated at PLACE: it stops in the debugger.")
  (:method ((place person-image))
    (repl:repl-interrupt (place-connection place))))

(defun select-item (place name)
  "Set *ITEM* in the image PLACE to the item NAME, or to nothing."
  (repl:repl-eval (place-connection place)
                  (format nil "(demiurge/client:select-item ~:[nil~;~:*~s~])"
                          (and name (coerce name '(simple-array character (*)))))))
