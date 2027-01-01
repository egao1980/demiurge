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
