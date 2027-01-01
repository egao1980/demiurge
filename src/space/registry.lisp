(in-package #:demiurge/space)

;;; Section schemas and merge rules, by name. A manifest names them; a name
;;; that is not registered is a manifest error.

(defvar *names-lock* (bordeaux-threads-2:make-lock :name "demiurge/space names"))

(defvar *section-schemas* (make-hash-table :test 'equal)
  "Schema name -> schema-protocol type.")

(defvar *merge-rules* (make-hash-table :test 'equal)
  "Merge rule name -> function of the old value (NIL when none) and the new one.")

(defun register-section-schema (name type)
  "Register the schema-protocol TYPE under NAME (a string). Returns NAME.
A TYPE that names no type signals SCHEMA-PROTOCOL:SCHEMA-UNKNOWN-TYPE."
  (check-type name string)
  ;; asks schema-protocol about TYPE once, so a bad type fails here and not at
  ;; the first write
  (schema-protocol:value-valid-p type nil)
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (setf (gethash name *section-schemas*) type))
  name)

(defun find-section-schema (name)
  "The type registered under NAME; second value NIL when there is none."
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (gethash name *section-schemas*)))

(defun register-merge-rule (name function)
  "Register FUNCTION (old value or NIL, new value -> value to store) under NAME."
  (check-type name string)
  (check-type function (or function symbol))
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (setf (gethash name *merge-rules*) function))
  name)

(defun find-merge-rule (name)
  "The function registered under NAME, or NIL."
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (values (gethash name *merge-rules*))))

;;; Functions of the experts of kind function (docs/SPACE-S5A.md).

(defvar *expert-functions* (make-hash-table :test 'equal)
  "Function name -> function of the values of the watched sections.")

(defun register-expert-function (name function)
  "Register FUNCTION under NAME (a string) for experts of kind function. It is
called with the values of the watched sections, in the order of the watch key,
and returns the value of the section the expert keeps. It must be a function of
these arguments alone and must not change them. Registering a name again
replaces the function, for running experts too, from their next run on.
Returns NAME."
  (check-type name string)
  (check-type function (or function symbol))
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (setf (gethash name *expert-functions*) function))
  name)

(defun find-expert-function (name)
  "The function registered under NAME with REGISTER-EXPERT-FUNCTION, or NIL."
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (values (gethash name *expert-functions*))))

;;; Functions of the checkers (docs/SPACE-S5F.md)

(defvar *section-checkers* (make-hash-table :test #'equal)
  "Checker function name -> function of a proposed value and its inputs.")

(defun register-section-checker (name function)
  "Register FUNCTION under NAME (a string) for the [[checker]] entries of a
manifest. It is called with the value proposed for a section, then the values of
the sections the entry watches, in that order. It returns true to accept the
value; or NIL and, as the second value, a counterexample: what is wrong, as data
or text the author can act on. It is a function of its arguments and must not
change them. It runs on the author's thread with no lock held, so it may take
its time. Registering a name again replaces the function from the next check on.
Returns NAME."
  (check-type name string)
  (check-type function (or function symbol))
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (setf (gethash name *section-checkers*) function))
  name)

(defun find-section-checker (name)
  "The function registered under NAME with REGISTER-SECTION-CHECKER, or NIL."
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (values (gethash name *section-checkers*))))

(defvar *optimize-backends* (make-hash-table :test #'equal)
  "Backend name -> function of no arguments that makes an optimize-protocol
backend.")

(defun register-optimize-backend (name function)
  "Register FUNCTION under NAME (a string) for the backend key of the experts of kind
optimize. It is called with no arguments before each solve and returns a backend of
optimize-protocol, so two experts share none. Registering a name again replaces the
function. Returns NAME."
  (check-type name string)
  (check-type function (or function symbol))
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (setf (gethash name *optimize-backends*) function))
  name)

(defun find-optimize-backend (name)
  "The function registered under NAME with REGISTER-OPTIMIZE-BACKEND, or NIL."
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (values (gethash name *optimize-backends*))))

;;; Programs of the [[app]] entries (docs/SPACE-S6.md)

(defvar *app-programs* (make-hash-table :test 'equal)
  "Program name -> function of a space and a member's name that makes the program.")

(defun register-app-program (name function)
  "Register FUNCTION under NAME (a string) for the [[app]] entries whose program is NAME.
It is called with an open space and the name of a [[member]], and returns a new
ui-protocol program that shows what this member may read. Its second value, a function of
no arguments or NIL, is called once when the program is shown no more. Registering a name
again replaces the function. Returns NAME."
  (check-type name string)
  (check-type function (or function symbol))
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (setf (gethash name *app-programs*) function))
  name)

(defun find-app-program (name)
  "The function registered under NAME with REGISTER-APP-PROGRAM, or NIL."
  (bordeaux-threads-2:with-lock-held (*names-lock*)
    (values (gethash name *app-programs*))))

(defun make-app (space name member)
  "The program of the [[app]] NAME of the open SPACE for MEMBER, the name of a [[member]],
and as second value the function to call when it is shown no more, or NIL. Signals
UNKNOWN-APP, and UNKNOWN-APP-PROGRAM when the system of the program is not loaded."
  (let* ((entry (or (find name (space-apps space) :key #'app-entry-name :test #'equal)
                    (error 'unknown-app :space space :name name)))
         (program (app-entry-program entry)))
    (funcall (or (find-app-program program)
                 (error 'unknown-app-program :space space :name program))
             space member)))

(defun %merge-overwrite (old new)
  (declare (ignore old))
  new)

(defun %merge-union (old new)
  "The old elements, then the new ones that are not there yet (EQUAL)."
  (let ((result (coerce old 'list)))
    (append result
            (loop with seen = (copy-list result)
                  for item in (coerce new 'list)
                  unless (member item seen :test #'equal)
                    collect item
                    and do (push item seen)))))

(register-section-schema "any" t)
(register-section-schema "string" 'string)
(register-section-schema "markdown" 'string)
(register-merge-rule "overwrite" '%merge-overwrite)
(register-merge-rule "union" '%merge-union)
