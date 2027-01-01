(in-package #:demiurge/space)

;;; Conditions of the space runtime (docs/SPACE-S1.md, section 6). Restarts are
;;; established where the recovery is possible: CONTINUE at the unknown manifest
;;; key, APPROVE in REQUIRE-SPACE-PERMISSION, SKIP-EXPERT in OPEN-SPACE.

(defun %space-label (space)
  "A short name of SPACE for a report; SPACE may be NIL."
  (cond ((null space) nil)
        ((space-anonymous-p space) "an anonymous space")
        (t (format nil "space ~s" (space-name space)))))

(define-condition space-error (error)
  ((space :initarg :space :initform nil :reader space-error-space))
  (:report (lambda (c s)
             (format s "Space error~@[ in ~a~]." (%space-label (space-error-space c))))))

(define-condition space-manifest-error (space-error)
  ((path :initarg :path :initform nil :reader space-manifest-error-path)
   (message :initarg :message :initform nil :reader space-manifest-error-message)
   (cause :initarg :cause :initform nil :reader space-manifest-error-cause))
  (:report (lambda (c s)
             (format s "Space manifest ~@[~a ~]is not valid~@[: ~a~]~@[ (~a)~]"
                     (space-manifest-error-path c)
                     (space-manifest-error-message c)
                     (space-manifest-error-cause c)))))

(define-condition unknown-space-manifest-key (space-manifest-error)
  ((name :initarg :name :reader unknown-space-manifest-key-name)
   (section :initarg :section :initform nil :reader unknown-space-manifest-key-section)
   (valid-keys :initarg :valid-keys :initform '()
               :reader unknown-space-manifest-key-valid-keys))
  (:report (lambda (c s)
             (format s "Space manifest ~@[~a ~]has an unknown ~:[table~;key~] ~s~@[ in [~a]~]. Valid: ~{~a~^, ~}."
                     (space-manifest-error-path c)
                     (unknown-space-manifest-key-section c)
                     (unknown-space-manifest-key-name c)
                     (unknown-space-manifest-key-section c)
                     (unknown-space-manifest-key-valid-keys c)))))

(define-condition unknown-space (space-error)
  ((name :initarg :name :reader unknown-space-name))
  (:report (lambda (c s)
             (format s "No space named ~s is loaded." (unknown-space-name c)))))

(define-condition space-not-open (space-error)
  ()
  (:report (lambda (c s)
             (format s "~@(~a~) is not open."
                     (or (%space-label (space-error-space c)) "the space")))))

(define-condition unknown-expert-kind (space-error)
  ((kind :initarg :kind :reader unknown-expert-kind-kind)
   (expert :initarg :expert :reader unknown-expert-kind-expert))
  (:report (lambda (c s)
             (format s "No START-EXPERT method for kind ~s (expert ~s~@[ of ~a~])."
                     (unknown-expert-kind-kind c)
                     (expert-entry-name (unknown-expert-kind-expert c))
                     (%space-label (space-error-space c))))))

(define-condition unknown-expert-function (space-error)
  ((name :initarg :name :reader unknown-expert-function-name))
  (:documentation "A FUNCTION-KS ran whose function nobody registered.")
  (:report (lambda (c s)
             (format s "No function is registered as ~s (REGISTER-EXPERT-FUNCTION)."
                     (unknown-expert-function-name c)))))

(define-condition space-forbidden (space-error)
  ((member :initarg :member :reader space-forbidden-member)
   (action :initarg :action :reader space-forbidden-action)
   (resource :initarg :resource :reader space-forbidden-resource)
   (decision :initarg :decision :reader space-forbidden-decision)
   (explanation :initarg :explanation :reader space-forbidden-explanation))
  (:report (lambda (c s)
             (format s "~s may not ~a ~s~@[ in ~a~].~%~a"
                     (space-forbidden-member c)
                     (space-forbidden-action c)
                     (space-forbidden-resource c)
                     (%space-label (space-error-space c))
                     (space-forbidden-explanation c)))))

(define-condition space-approval-required (space-forbidden)
  ()
  (:report (lambda (c s)
             (format s "~s needs an approval to ~a ~s~@[ in ~a~].~%~a"
                     (space-forbidden-member c)
                     (space-forbidden-action c)
                     (space-forbidden-resource c)
                     (%space-label (space-error-space c))
                     (space-forbidden-explanation c)))))

(define-condition section-schema-error (space-error)
  ((key :initarg :key :reader section-schema-error-key)
   (value :initarg :value :reader section-schema-error-value)
   (schema :initarg :schema :reader section-schema-error-schema))
  (:report (lambda (c s)
             (format s "The value for section ~s does not match its schema ~s: ~s"
                     (section-schema-error-key c)
                     (section-schema-error-schema c)
                     (section-schema-error-value c)))))
