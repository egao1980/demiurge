(in-package #:demiurge/client)

;;; A served space from another image (docs/IMAGES.md, section 3): the tool `space` over MCP,
;;; with names to type. Who asks is decided by the token, and every read and write passes the
;;; gate over there. Nothing of demiurge itself is loaded here.

(define-condition client-error (error)
  ((text :initarg :text :initform nil :reader client-error-text))
  (:report (lambda (condition stream)
             (format stream "~a" (client-error-text condition)))))

(define-condition no-space (client-error) ()
  (:default-initargs :text "No space is joined here: see JOIN-SPACE."))

(define-condition not-you (client-error) ()
  (:documentation "Somebody else was named as the one who asks."))

(define-condition refused (client-error)
  ((operation :initarg :operation :reader refused-operation)
   (item :initarg :item :initform nil :reader refused-item)
   (reason :initarg :reason :initform nil :reader refused-reason
           :documentation "What the policy says, or NIL."))
  (:documentation "The gate of the space did not let it through.")
  (:report (lambda (condition stream)
             (format stream "You may not ~a~@[ ~a~].~@[~%~a~]" (refused-operation condition)
                     (refused-item condition) (refused-reason condition)))))

(defclass joined-space ()
  ((name :initarg :name :reader space-name)
   (member :initarg :member :reader space-member
           :documentation "The name of the member this image asks as.")
   (client :initarg :client :reader space-client))
  (:documentation "A space on the other end of a wire. See JOIN-SPACE."))

(defmethod print-object ((space joined-space) stream)
  (print-unreadable-object (space stream)
    (format stream "space ~a as ~a" (space-name space) (space-member space))))

(defvar *space* nil "The space this image joined, or NIL.")
(defvar *me* nil "The name of the member this image is in *SPACE*, or NIL.")
(defvar *item* nil "The ITEM that is open in the console, or NIL.")

(defparameter *timeout* 660
  "Seconds an answer may take: a write can wait for a person, and a helper for a model.")

(defun call-with-http (function)
  (let ((http:*http-backend* (or http:*http-backend* (http.async:make-async-backend)))
        (http.async:*event-backend-maker* (or http.async:*event-backend-maker*
                                              #'event-backend-libuv:make-libuv-backend)))
    (funcall function)))

(defmacro with-http (&body body) `(call-with-http (lambda () ,@body)))

(defun send (client op arguments)
  "The content of the answer to OP with ARGUMENTS, a plist of names and values, and whether it
is an error."
  (let ((table (mcp:json-object "op" op)))
    (loop for (name value) on arguments by #'cddr
          when value do (setf (gethash name table) value))
    (let* ((result (handler-case
                       (with-http (mcp:call-tool client "space" table :timeout *timeout*))
                     (mcp:mcp-error (condition)
                       (return-from send
                         (values (mcp:json-object "error" (princ-to-string condition)) t)))))
           (content (gethash "structuredContent" result)))
      (values (or content
                  (let ((texts (gethash "content" result)))
                    (mcp:json-object
                     "error" (and (plusp (length texts)) (gethash "text" (elt texts 0))))))
              (eq t (gethash "isError" result))))))

(defun the-space (space)
  (or space (error 'no-space)))

(defun call-space (space op &rest arguments)
  "One call of the tool `space` of SPACE: OP and its ARGUMENTS, strings by turns name and
value (docs/SPACE-S2.md). Returns the answer, a hash table with strings as keys. What the gate
refuses signals REFUSED, anything else that is wrong CLIENT-ERROR; RETRY asks again, and
USE-VALUE returns what it is given."
  (let ((space (the-space space)))
    (loop
      (multiple-value-bind (content error-p)
          (send (space-client space) op (list* "space" (space-name space) arguments))
        (unless error-p (return content))
        (restart-case
            (if (nth-value 1 (gethash "refused" content))
                (error 'refused :operation op
                                :item (or (getf-string arguments "key")
                                          (getf-string arguments "expert"))
                                :reason (gethash "reason" content))
                (error 'client-error
                       :text (format nil "~a" (or (gethash "error" content)
                                                  "The space did not say what is wrong."))))
          (retry ()
            :report "Try again.")
          (use-value (value)
            :report "Go on with another value."
            :interactive (lambda ()
                           (format *query-io* "Value, a form: ")
                           (finish-output *query-io*)
                           (list (eval (read *query-io*))))
            (return (mcp:json-object "instead" value))))))))

(defun getf-string (arguments name)
  (loop for (key value) on arguments by #'cddr
        when (string= key name) do (return value)))

(defun answer (content function)
  "What USE-VALUE gave in place of the answer CONTENT, else FUNCTION of it."
  (multiple-value-bind (instead instead-p) (gethash "instead" content)
    (if instead-p instead (funcall function content))))

(defun value-of (content)
  (let ((text (gethash "value" content)))
    (and (stringp text) (wire.mcp:parse-section-value text))))

(defun join-space (&key url token space)
  "Join the served space SPACE (its name; it can be left out when the token is for one only) at
URL as the member TOKEN means. Sets *SPACE* and *ME*, and returns the space."
  (let* ((client (with-http
                   (mcp:mcp-connect
                    :backend (mcp.http:make-streamable-http-mcp-backend)
                    :url url
                    :headers (and token `(("Authorization" . ,(format nil "Bearer ~a" token))))
                    :probe t)))
         (content (multiple-value-bind (content error-p)
                      (send client "manifest" (and space (list "space" space)))
                    (when error-p
                      (error 'client-error :text (format nil "~a" (gethash "error" content))))
                    content)))
    (setf *space* (make-instance 'joined-space :name (gethash "space" content)
                                               :member (gethash "member" content)
                                               :client client)
          *me* (space-member *space*)
          *item* nil)
    *space*))

(defun leave-space ()
  "Forget *SPACE*. The other end is not told: the token is what counts there."
  (setf *space* nil *me* nil *item* nil))

(defmacro with-space-board ((board &optional (space '*space*)) &body body)
  "Run BODY with BOARD bound to SPACE as a remote board of blackboard-wire: READ-SECTION,
WRITE-SECTION and the other section operations of blackboard-protocol work on it."
  `(call-with-space-board ,space (lambda (,board) ,@body)))

(defun call-with-space-board (space function)
  (let ((space (the-space space)))
    (with-http
      (funcall function
               (wire.mcp:make-remote-blackboard
                (space-client space) :tool-name "space"
                                     :arguments (list "space" (space-name space)))))))

;;; Objects. They print as #<item report>: the console shows the object of that name there.

(defclass object ()
  ((name :initarg :name :reader object-name :documentation "A string, or a number."))
  (:documentation "Something in a space, by its name."))

(defclass item (object) () (:documentation "An item: a section of the board."))
(defclass helper (object) () (:documentation "An expert."))
(defclass request (object) () (:documentation "An open approval, by its number."))
(defclass suggestion (object) () (:documentation "A lesson, by its number."))

(defmethod print-object ((object object) stream)
  (print-unreadable-object (object stream)
    (format stream "~(~a~) ~a" (type-of object) (object-name object))))

(defun named (type names)
  (map 'list (lambda (name) (make-instance type :name name)) names))

(defun name-of (item)
  (typecase item
    (null (or (and *item* (object-name *item*))
              (error 'client-error :text "No item is open: name one.")))
    (object (object-name item))
    (t (string-downcase item))))

(defun as-me (space member)
  (let ((name (if (typep member 'object) (object-name member) member)))
    (unless (equal name (space-member (the-space space)))
      (error 'not-you :text (format nil "This image asks as ~a and not as ~a."
                                    (space-member space) name)))))

;;; With the arguments of the functions of DEMIURGE/SPACE

(defun space-read (space member key &key default)
  "The value of the item KEY of SPACE; DEFAULT when it has none. MEMBER is *ME*."
  (as-me space member)
  (answer (call-space space "read" "key" (name-of key))
          (lambda (content)
            (if (nth-value 1 (gethash "value" content)) (value-of content) default))))

(defun space-write (space member key value)
  "Write VALUE to the item KEY of SPACE. MEMBER is *ME*. Returns VALUE: a section with a merge
rule can hold more after it."
  (as-me space member)
  (answer (call-space space "write" "key" (name-of key)
                                    "value" (wire.mcp:section-value-text value))
          (constantly value)))

(defun space-remove (space member key)
  "Take the value of the item KEY of SPACE off. MEMBER is *ME*."
  (as-me space member)
  (answer (call-space space "remove" "key" (name-of key)) (constantly t)))

(defun correct-entry (space member key reason &key expect)
  "Say that the item KEY of SPACE is wrong, and why. MEMBER is *ME*. EXPECT: what it should
be, a list of expectations."
  (as-me space member)
  (answer (call-space space "correct" "key" (name-of key) "reason" reason
                                      "expect" (and expect (wire.mcp:section-value-text expect)))
          (constantly t)))

;;; Short, on *SPACE*

(defun items ()
  "The items of *SPACE* you may read that have a value."
  (answer (call-space *space* "list")
          (lambda (content)
            (named 'item (remove-if (lambda (name)
                                      (or (uiop:string-prefix-p "space/" name)
                                          (uiop:string-prefix-p "approval/" name)))
                                    (gethash "keys" content))))))

(defun find-item (name)
  "The item NAME, as an object: what it is called, not what it says."
  (make-instance 'item :name (name-of name)))

(defun helpers ()
  "The helpers of *SPACE*: its experts."
  (answer (call-space *space* "manifest")
          (lambda (content) (named 'helper (getf (value-of content) :experts)))))

(defun requests ()
  "The requests that wait for an answer."
  (answer (call-space *space* "approvals")
          (lambda (content)
            (named 'request (map 'list (lambda (approval) (gethash "id" approval))
                                 (gethash "approvals" content))))))

(defun suggestions ()
  "The suggestions you may read."
  (answer (call-space *space* "lessons")
          (lambda (content)
            (named 'suggestion (map 'list (lambda (lesson) (gethash "id" lesson))
                                    (gethash "lessons" content))))))

(defun read-item (&optional item)
  "What ITEM says: an object or a name, by default the one that is open in the console."
  (space-read *space* *me* (name-of item)))

(defun write-item (value &optional item)
  "Have ITEM say VALUE: an object or a name, by default the one that is open in the console."
  (space-write *space* *me* (name-of item) value))

(defun ask-helper (helper prompt)
  "Ask HELPER, an object or a name, and wait for what it answers."
  (answer (call-space *space* "ask" "expert" (name-of helper) "prompt" prompt) #'value-of))

(defun happened (&key (limit 10) item)
  "The last LIMIT changes of *SPACE*, or of ITEM: lists (ITEM BY VALUE), the newest first."
  (answer (apply #'call-space *space* "history" "limit" limit
                 (and item (list "key" (name-of item))))
          (lambda (content)
            (reverse
             (map 'list (lambda (event)
                          (list (make-instance 'item :name (gethash "key" event))
                                (gethash "author" event)
                                (value-of event)))
                  (gethash "events" content))))))

(defun select-item (name)
  "Set *ITEM* to the item NAME, or to nothing when NAME is NIL."
  (setf *item* (and name (find-item name))))
