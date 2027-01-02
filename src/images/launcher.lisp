(in-package #:demiurge/images)

;;; A Lisp image for a space (docs/IMAGES.md, section 2): a unit of the supervisor of this
;;; instance, in the scope of the space. Who may have one, and where, is asked at the gate
;;; first. It is told neither where the space directory is nor anything of the journal.

;;; Conditions

(define-condition image-error (space:space-error)
  ((name :initarg :name :initform nil :reader image-error-name)
   (message :initarg :message :initform nil :reader image-error-message))
  (:report (lambda (condition stream)
             (format stream "The image ~a: ~a." (image-error-name condition)
                     (image-error-message condition)))))

(define-condition image-did-not-start (image-error)
  ((log :initarg :log :initform nil :reader image-did-not-start-log
        :documentation "The end of what the image printed, or NIL."))
  (:report (lambda (condition stream)
             (format stream "The image ~a did not start: ~a.~@[~%~a~]"
                     (image-error-name condition) (image-error-message condition)
                     (image-did-not-start-log condition)))))

(define-condition image-exists (image-error)
  ((image :initarg :image :reader image-exists-image))
  (:report (lambda (condition stream)
             (format stream "There is an image ~a already." (image-error-name condition)))))

;;; The images of the instance

(defclass space-image ()
  ((name :initarg :name :reader image-name)
   (space :initarg :space :reader image-space)
   (member :initarg :member :reader image-member
           :documentation "The name of the member the gate let have it.")
   (resource :initarg :resource :reader image-resource)
   (unit :initform nil :accessor image-unit
         :documentation "Its supervisor-protocol unit.")
   (connection :initform nil :accessor image-connection
               :documentation "The repl-protocol connection of an image that talks :REPL.")
   (starting :initform t :accessor image-starting-p))
  (:documentation "A Lisp image started for a space. See START-SPACE-IMAGE."))

(defmethod print-object ((image space-image) stream)
  (print-unreadable-object (image stream :type t)
    (format stream "~a~@[ ~(~a~)~]" (image-name image)
            (and (image-unit image) (sup:unit-state (image-unit image))))))

(defun image-alive-p (image)
  (let ((unit (image-unit image)))
    (and unit (sup:unit-live-p unit) t)))

(defun image-pid (image)
  (let ((unit (image-unit image)))
    (and unit (sup:unit-pid unit))))

(defun image-log (image)
  "What IMAGE printed so far, its beginning and its end when it is long. Of an image that
talks :CALLS only the error output."
  (let ((unit (image-unit image)))
    (if unit (sup:unit-output unit) "")))

(defun image-channel (image)
  "The standard output and the standard input of IMAGE, which talks :CALLS: a stream to read
from and one to write to."
  (sup:unit-channel-streams (image-unit image)))

(defvar *images-lock* (bt2:make-recursive-lock :name "demiurge/images"))

(defvar *image-supervisor* nil
  "The supervisor of every image of this instance, made when the first one starts. Set it
before that to use one of your own.")

(defun image-supervisor ()
  "*IMAGE-SUPERVISOR*, made when it is missing or was shut down. Its unit files and logs are
under the data directory of the user, so the images of an instance that died are stopped by
the next one."
  (bt2:with-recursive-lock-held (*images-lock*)
    (if (and *image-supervisor* (not (sup:supervisor-closed-p *image-supervisor*)))
        *image-supervisor*
        (setf *image-supervisor*
              (sup:make-supervisor
               :state-directory (ensure-directories-exist
                                 (uiop:ensure-directory-pathname
                                  (uiop:xdg-data-home "demiurge/images/")))
               :kind-caps '(:image 64))))))

(defvar *shelves* (trivial-garbage:make-weak-hash-table :test 'eq :weakness :key)
  "An open space -> (SCOPE . IMAGES), the images newest first.")

(defun space-images (space)
  "The images of SPACE that run, oldest first."
  (bt2:with-recursive-lock-held (*images-lock*)
    (reverse (remove-if-not #'image-alive-p (cdr (gethash space *shelves*))))))

(defun find-space-image (space name)
  "The image NAME of SPACE that runs, or NIL."
  (find name (space-images space) :key #'image-name :test #'equal))

(defun close-images (space)
  "Every image of SPACE ends, and none starts in the scope it had."
  (let ((shelf (bt2:with-recursive-lock-held (*images-lock*)
                 (prog1 (gethash space *shelves*) (remhash space *shelves*)))))
    (when shelf
      (dolist (image (cdr shelf)) (close-connection image))
      (sup:close-scope (car shelf) :grace 0))))

(defun shelf (space)
  "The shelf of SPACE, made when it has none. *IMAGES-LOCK* is held."
  (or (gethash space *shelves*)
      (prog1 (setf (gethash space *shelves*)
                   (list (sup:make-scope (image-supervisor) :space (space:space-name space)
                                         :parent (sup:supervisor-root-scope
                                                  (image-supervisor)))))
        (space:call-at-close space 'images (lambda () (close-images space))))))

(defun put-up (image)
  "Put IMAGE, which starts, on the shelf of its space. Returns the scope of its unit; or NIL
and the image that has the name."
  (bt2:with-recursive-lock-held (*images-lock*)
    (let* ((shelf (shelf (image-space image)))
           (other (find-if (lambda (other)
                             (and (equal (image-name image) (image-name other))
                                  (or (image-starting-p other) (image-alive-p other))))
                           (cdr shelf))))
      (if other
          (values nil other)
          (progn
            (setf (cdr shelf)
                  (cons image (remove (image-name image) (cdr shelf)
                                      :key #'image-name :test #'equal)))
            (car shelf))))))

(defun take-down (image)
  (bt2:with-recursive-lock-held (*images-lock*)
    (let ((shelf (gethash (image-space image) *shelves*)))
      (when shelf (setf (cdr shelf) (remove image (cdr shelf)))))))

(defun close-connection (image)
  (let ((connection (image-connection image)))
    (when connection
      (setf (image-connection image) nil)
      (ignore-errors (repl:repl-disconnect connection)))))

(defun stop-unit (unit)
  "Stop UNIT now: an image has nothing to save."
  (handler-case (sup:stop-unit unit :grace 0)
    (sup:supervisor-error (condition)
      (warn "The unit ~a was not stopped: ~a" (sup:unit-id unit) condition))))

(defun stop-space-image (image)
  "Stop IMAGE and wait until its process is gone. One that ended is no error. Returns IMAGE."
  (close-connection image)
  (when (image-unit image) (stop-unit (image-unit image)))
  (take-down image)
  image)

;;; A unit as a process handle, for repl-protocol

(defclass unit-process ()
  ((unit :initarg :unit :reader unit-process-unit)))

(defmethod pp:process-alive-p ((handle unit-process))
  (and (sup:unit-live-p (unit-process-unit handle)) t))

(defmethod pp:process-pid ((handle unit-process))
  (sup:unit-pid (unit-process-unit handle)))

(defmethod pp:process-kill ((handle unit-process) &key &allow-other-keys)
  ;; a unit is stopped with what it started
  (stop-unit (unit-process-unit handle))
  t)

(defmethod pp:process-wait ((handle unit-process) &key timeout &allow-other-keys)
  (sup:wait-unit (unit-process-unit handle) :timeout timeout)
  (sup:unit-exit-code (unit-process-unit handle)))

;;; What the image is started with

(defparameter *secret-names*
  '("TOKEN" "SECRET" "PASSWORD" "PASSWD" "CREDENTIAL" "API_KEY" "APIKEY" "PRIVATE_KEY")
  "A variable of the environment with one of these in its name is not for an image.")

(defun secret-variable-p (name)
  (or (uiop:string-prefix-p "DEMIURGE_" (string-upcase name))
      (some (lambda (part) (search part name :test #'char-equal)) *secret-names*)))

(defun image-environment ()
  "The :ENV that takes the secrets of the instance out of what an image inherits."
  (loop for entry in (pp:environment)
        for end = (position #\= entry :start (min 1 (length entry)))
        for name = (subseq entry 0 end)
        when (secret-variable-p name) collect (cons name nil)))

(defun needed-systems (names)
  "The names of the systems NAMES, of what they need, and of every other system this image
knows by then: reading an .asd file can need one that no dependency tells of."
  (remove-duplicates
   (append (loop for name in names
                 append (mapcar #'asdf:component-name
                                (asdf:required-components name :other-systems t
                                                               :component-type 'asdf:system
                                                               :goal-operation 'asdf:load-op)))
           (asdf:registered-systems))
   :test #'string= :from-end t))

(defun system-places (names slynk)
  "A form, as a string, that makes the systems NAMES found where this image finds them, and
their compiled files where this image has them. SLYNK: the other image has Slynk, which
cl-repo gives compiled files of its own, whether this one has it or not."
  (flet ((plain (directory)
           ;; an SBCL namestring prints as a base string where that can be read back
           (coerce (namestring (uiop:pathname-directory-pathname directory))
                   '(simple-array character (*)))))
    (let* ((*features* (if slynk (adjoin :slynk *features*) (remove :slynk *features*)))
           (places (remove-duplicates
                    (loop for name in names
                          for directory = (asdf:system-source-directory name)
                          when directory
                            collect (list (plain directory)
                                          (plain (asdf:apply-output-translations directory))))
                    :test #'equal)))
      (with-standard-io-syntax
          (format nil "(progn ~a (asdf:initialize-output-translations '(:output-translations ~{~s ~}:inherit-configuration)))"
                  (repl:system-registry-form names)
                  (loop for (source compiled) in places
                        collect `((,source :**/ :*.*.*) (,compiled :**/ :*.*.*))))))))

(defun systems-forms (names &key here slynk)
  "Forms, strings, that load the systems NAMES in another image. HERE: that image is this
same Lisp and has to find them where this one does. SLYNK: it has Slynk loaded."
  (append (and here names (list (system-places (needed-systems names) slynk)))
          (loop for name in names
                collect (format nil "(asdf:load-system ~s)"
                                (coerce name '(simple-array character (*)))))))

(defun image-lisp (name space memory)
  "The command of this Lisp again, with a heap of MEMORY megabytes."
  (let ((command (repl:current-lisp-command)))
    (unless command
      (error 'image-error :space space :name name
                          :message "this Lisp does not know how to start itself: give :command"))
    (cond ((null memory) command)
          #+sbcl (t (list* (first command) "--dynamic-space-size" (princ-to-string memory)
                           (rest command)))
          #-sbcl (t (error 'image-error
                           :space space :name name
                           :message "the size of the heap is for SBCL only: give :command")))))

(defun locked-command (name space lock command)
  "COMMAND under the cl-repo.lock LOCK: what cl-repo runs in the project that has it."
  (unless (uiop:file-exists-p lock)
    (error 'image-error :space space :name name :message (format nil "there is no lock ~a" lock)))
  (let ((program (or (pp:find-program "cl-repo")
                     (error 'image-error :space space :name name
                                         :message "a lock needs cl-repo, which is not on PATH"))))
    (list* program "run" "--" command)))

(defun below-p (directory other)
  (let ((directory (uiop:ensure-directory-pathname (uiop:truename* directory)))
        (other (uiop:ensure-directory-pathname (uiop:truename* other))))
    (or (equal directory other) (uiop:subpathp directory other))))

(defun image-directory (name space directory lock)
  "The working directory: not one in the space directory, which an image is not given."
  (let ((directory (uiop:ensure-directory-pathname
                    (or directory
                        (and lock (uiop:pathname-directory-pathname (truename lock)))
                        (user-homedir-pathname)))))
    (unless (uiop:directory-exists-p directory)
      (error 'image-error :space space :name name
                          :message (format nil "there is no directory ~a" directory)))
    (when (and (space:space-directory space)
               (below-p directory (space:space-directory space)))
      (error 'image-error :space space :name name
                          :message "an image does not work in the directory of its space"))
    directory))

;;; Starting

(defun failed (image message)
  (let ((log (image-log image)))
    (error 'image-did-not-start
           :space (image-space image) :name (image-name image) :message message
           :log (and (string/= "" log) (subseq log (max 0 (- (length log) 2000)))))))

(defun evaluate-or-fail (image form timeout)
  (let ((answer (handler-case (repl:repl-eval (image-connection image) form :timeout timeout)
                  (repl:repl-error (condition)
                    (failed image (princ-to-string condition))))))
    (cond ((typep answer 'repl:debugger-state)
           (failed image (repl:debugger-state-condition answer)))
          ((repl:eval-result-aborted-p answer)
           (failed image (repl:eval-result-reason answer)))
          (t answer))))

(defun require-slynk (space name)
  "Slynk is loaded by the image that serves it and not by this one, so nothing else says that
it is missing."
  (unless (asdf:find-system "slynk" nil)
    (error 'image-did-not-start :space space :name name
                                :message "Slynk is not installed here: cl-repo install slynk")))

(defun start-repl (image start-unit backend command systems-forms timeout)
  "Start an image with a REPL. START-UNIT starts a command as the unit of IMAGE."
  (when (typep backend 'slynk:slynk-backend)
    (require-slynk (image-space image) (image-name image)))
  (handler-case
      (let ((repl:*image-launcher*
              (lambda (argv &key output directory env)
                (declare (ignore output directory))
                (make-instance 'unit-process :unit (funcall start-unit argv env :log)))))
        (setf (image-connection image)
              (repl:repl-spawn backend :command command :timeout timeout)))
    (repl:repl-error (condition)
      (failed image (if (and (typep condition 'repl:repl-connection-error)
                             (repl:repl-connection-error-cause condition))
                        (format nil "~a" (repl:repl-connection-error-cause condition))
                        (princ-to-string condition)))))
  ;; its port is open to every process of this machine until here
  (handler-case (repl:repl-close-listener (image-connection image))
    (repl:repl-error (condition) (failed image (princ-to-string condition))))
  (dolist (form systems-forms)
    (evaluate-or-fail image form timeout)))

(defun start-calls (image start-unit command forms)
  "Start an image that answers calls: it loads FORMS from a file and ends."
  (uiop:with-temporary-file (:stream stream :pathname file :type "lisp" :keep t)
    (let ((*print-pretty* nil))
      (format stream "~{~a~%~}"
              (append '("(require :asdf)"
                        "(ignore-errors (delete-file *load-truename*))"
                        "(setf *debugger-hook* (lambda (condition hook) (declare (ignore hook)) (format *error-output* \"~&~a~%\" condition) (finish-output *error-output*) (uiop:quit 1)))")
                      forms
                      '("(uiop:quit 0)"))))
    (close stream)
    (handler-case
        (funcall start-unit (append command (list "--load" (uiop:native-namestring file)))
                 '() :channel)
      (sup:supervisor-error (condition)
        (uiop:delete-file-if-exists file)
        (failed image (princ-to-string condition))))))

(defun start-space-image (space name &key member (resource name) (talk :repl) systems forms lock
                                       memory directory command
                                       (backend (slynk:make-slynk-backend)) (timeout 300))
  "Start a Lisp image for the open SPACE under NAME (a string). Returns a SPACE-IMAGE once it
can be used. STOP-SPACE-IMAGE ends it, and CLOSE-SPACE does.

MEMBER asks the gate for the action start-image on RESOURCE: \"repl/here\" or \"repl/remote\"
for a person's image, \"worker/...\" for a worker. An ask is for CALL-WITH-APPROVALS, as
with any request.

TALK: :REPL gives the image a REPL of repl-protocol's BACKEND (IMAGE-CONNECTION). It takes no
other connection. :CALLS loads SYSTEMS, evaluates FORMS (strings) and ends; what it reads and
writes is the caller's (IMAGE-CHANNEL).

SYSTEMS are loaded in it: with LOCK, a cl-repo.lock with its project, as that lock has them;
else where this image finds them. MEMORY is the size of its heap in megabytes. COMMAND runs
it in place of this same Lisp. DIRECTORY is where it works, by default the home directory; it
is never one in the directory of the space.

Signals SPACE-NOT-OPEN, SPACE-FORBIDDEN, IMAGE-ERROR, IMAGE-DID-NOT-START and IMAGE-EXISTS,
whose restart USE-EXISTING returns the other one. A start that fails leaves no process."
  (check-type name string)
  (check-type talk (member :repl :calls))
  (unless (space:space-open-p space)
    (error 'space:space-not-open :space space))
  (space:require-space-permission space member "start-image" resource)
  (let* ((directory (image-directory name space directory lock))
         (lisp (or command (image-lisp name space memory)))
         (command (if lock (locked-command name space lock lisp) lisp))
         (image (make-instance 'space-image :name name :space space :resource resource
                                            :member (if (stringp member)
                                                        member
                                                        (space:member-name member))))
         (load-forms (systems-forms systems :here (not lock)
                                            :slynk (and (eq :repl talk)
                                                        (typep backend 'slynk:slynk-backend))))
         (started nil))
    (multiple-value-bind (scope other) (put-up image)
      (unless scope
        (restart-case (error 'image-exists :space space :name name :image other)
          (use-existing ()
            :report "Use the image that is there."
            (return-from start-space-image other))))
      (flet ((start-unit (argv env stdio)
               (setf (image-unit image)
                     (sup:start-unit (sup:scope-supervisor scope) :image
                                     :command argv :owner scope :cwd directory
                                     :env (append (image-environment) env)
                                     :labels (list :name name :resource resource)
                                     :restart :never :stdio stdio))))
        (unwind-protect
             (progn
               (ecase talk
                 (:repl (start-repl image #'start-unit backend command
                                    (append load-forms forms) timeout))
                 (:calls (start-calls image #'start-unit command
                                      (append
                                       (loop for form in load-forms
                                             collect (format nil "(let ((*standard-output* *error-output*)) ~a)"
                                                             form))
                                       forms))))
               (setf (image-starting-p image) nil
                     started t)
               image)
          (unless started (stop-space-image image)))))))
