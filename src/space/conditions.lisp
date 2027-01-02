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

(define-condition reflection-failed (space-error)
  ((expert :initarg :expert :reader reflection-failed-expert)
   (reason :initarg :reason :reader reflection-failed-reason))
  (:documentation "An expert of kind reflection has no summary to write. REASON is a
text.")
  (:report (lambda (c s)
             (format s "The expert ~s has no summary: ~a."
                     (reflection-failed-expert c) (reflection-failed-reason c)))))

(define-condition unknown-app (space-error)
  ((name :initarg :name :reader unknown-app-name))
  (:report (lambda (c s)
             (format s "No [[app]]~@[ of ~a~] is called ~s."
                     (%space-label (space-error-space c)) (unknown-app-name c)))))

(define-condition unknown-app-program (space-error)
  ((name :initarg :name :reader unknown-app-program-name))
  (:documentation "An [[app]] names a program nobody registered.")
  (:report (lambda (c s)
             (format s "No program is registered as ~s (REGISTER-APP-PROGRAM). Is the system that has it loaded?"
                     (unknown-app-program-name c)))))

(define-condition space-forbidden (space-error)
  ((member :initarg :member :reader space-forbidden-member)
   (action :initarg :action :reader space-forbidden-action)
   (resource :initarg :resource :reader space-forbidden-resource)
   (arguments :initarg :arguments :initform nil :reader space-forbidden-arguments)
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

(define-condition space-approval-denied (space-forbidden)
  ((id :initarg :id :reader space-approval-denied-id)
   (state :initarg :state :reader space-approval-denied-state)
   (note :initarg :note :initform nil :reader space-approval-denied-note))
  (:documentation "An ask that no person approved. STATE is :DENIED, :EXPIRED (no
answer by the deadline) or :WITHDRAWN (the request went away, the space closed).")
  (:report (lambda (c s)
             (format s "The request of ~s to ~a ~s~@[ in ~a~] was not approved (approval ~d: ~(~a~)).~@[ Note: ~a~]"
                     (space-forbidden-member c)
                     (space-forbidden-action c)
                     (space-forbidden-resource c)
                     (%space-label (space-error-space c))
                     (space-approval-denied-id c)
                     (space-approval-denied-state c)
                     (space-approval-denied-note c)))))

(define-condition approval-not-open (space-error)
  ((id :initarg :id :reader approval-not-open-id))
  (:report (lambda (c s)
             (format s "There is no open approval ~d~@[ in ~a~]: it was answered, its deadline passed, or there was none."
                     (approval-not-open-id c)
                     (%space-label (space-error-space c))))))

(define-condition section-schema-error (space-error)
  ((key :initarg :key :reader section-schema-error-key)
   (value :initarg :value :reader section-schema-error-value)
   (schema :initarg :schema :reader section-schema-error-schema)
   ;; of a control section: what is wrong, a text
   (reason :initarg :reason :initform nil :reader section-schema-error-reason))
  (:report (lambda (c s)
             (format s "The value for section ~s does not match its schema ~s: ~s~@[: ~a~]"
                     (section-schema-error-key c)
                     (section-schema-error-schema c)
                     (section-schema-error-value c)
                     (section-schema-error-reason c)))))

(define-condition section-check-failed (space-error)
  ((key :initarg :key :reader section-check-failed-key)
   (value :initarg :value :reader section-check-failed-value)
   (member :initarg :member :reader section-check-failed-member)
   (checker :initarg :checker :reader section-check-failed-checker)
   (counterexample :initarg :counterexample :initform nil
                   :reader section-check-failed-counterexample)
   (cause :initarg :cause :initform nil :reader section-check-failed-cause))
  (:documentation "A checker did not accept what MEMBER proposed for the section
KEY. CAUSE is the error when the checker itself failed.")
  (:report (lambda (c s)
             (format s "The checker ~s did not accept what ~s proposed for section ~s~@[: ~a~]"
                     (section-check-failed-checker c)
                     (section-check-failed-member c)
                     (section-check-failed-key c)
                     (section-check-failed-counterexample c)))))

(define-condition section-stale (space-error)
  ((key :initarg :key :reader section-stale-key)
   (seen :initarg :seen :reader section-stale-seen)
   (version :initarg :version :reader section-stale-version))
  (:documentation "A write said which version of the section it saw (SEEN), and the section has
another one, VERSION. Nothing was written.")
  (:report (lambda (c s)
             (format s "Section ~s changed since it was read: version ~a was seen, and it has ~a."
                     (section-stale-key c) (section-stale-seen c) (section-stale-version c)))))

(define-condition result-behind (section-stale)
  ((by :initarg :by :initform nil :reader result-behind-by)
   (removed-p :initarg :removed-p :initform nil :reader result-behind-removed-p))
  (:documentation "The result of an attempt would overwrite the section KEY, which changed on the
board since the attempt first wrote it: it was written, or removed (REMOVED-P), by the
member BY. SEEN is the version the attempt began with, VERSION the one the board has.
Nothing of the result is merged before this is decided. Restarts: USE-RESULT merges what
the attempt has for this section, USE-SPACE keeps what the board has.")
  (:report (lambda (c s)
             (format s "Section ~s was ~:[written~;removed~]~@[ by ~a~] on the board after the attempt ~
                        began to change it. Nothing of the result was merged. USE-RESULT takes the ~
                        change of the attempt, USE-SPACE keeps what the board has."
                     (%lower (section-stale-key c)) (result-behind-removed-p c)
                     (result-behind-by c)))))

(define-condition section-check-stale (space-error)
  ((key :initarg :key :reader section-check-stale-key))
  (:report (lambda (c s)
             (format s "What the checkers of section ~s read changed each time while they ran."
                     (section-check-stale-key c)))))

(define-condition section-check-required (space-error)
  ((key :initarg :key :reader section-check-required-key)
   (member :initarg :member :reader section-check-required-member))
  (:report (lambda (c s)
             (format s "What ~s writes to section ~s needs a check first: use SPACE-WRITE or WRITE-CHECKED-SECTION."
                     (section-check-required-member c)
                     (section-check-required-key c)))))

(define-condition impasse-error (space-error)
  ((id :initarg :id :reader impasse-error-id)
   (reason :initarg :reason :reader impasse-error-reason))
  (:report (lambda (c s)
             (format s "Impasse ~a~@[ of ~a~]: ~a"
                     (impasse-error-id c)
                     (%space-label (space-error-space c))
                     (impasse-error-reason c))))
  (:documentation "What was asked of an impasse cannot be done."))

(define-condition impasse-not-open (impasse-error) ()
  (:documentation "It was answered, it is over, or there is none."))

(define-condition impasse-attempt-repeated (impasse-error) ()
  (:documentation "An attempt with the same changes failed before. The REASON says why."))

(define-condition lesson-error (space-error)
  ((id :initarg :id :initform nil :reader lesson-error-id)
   (reason :initarg :reason :reader lesson-error-reason))
  (:report (lambda (c s)
             (format s "Lesson~@[ ~a~]~@[ of ~a~]: ~a"
                     (lesson-error-id c)
                     (%space-label (space-error-space c))
                     (lesson-error-reason c))))
  (:documentation "What was asked of a lesson or a case cannot be done."))

(define-condition lesson-not-trialled (lesson-error) ()
  (:documentation "It passed no trial, or what it was tried on changed since."))

(define-condition lesson-repeated (lesson-error) ()
  (:documentation "The same lesson was proposed before; the ID is that one's."))

(define-condition draft-error (space-error)
  ((id :initarg :id :initform nil :reader draft-error-id)
   (reason :initarg :reason :reader draft-error-reason))
  (:report (lambda (c s)
             (format s "Draft~@[ ~a~]~@[ of ~a~]: ~a"
                     (draft-error-id c)
                     (%space-label (space-error-space c))
                     (draft-error-reason c))))
  (:documentation "What was asked of a draft cannot be done."))

(define-condition draft-not-open (draft-error) ()
  (:documentation "It was closed, it is decided, it expired, or there is none."))

(define-condition draft-changed (draft-error)
  ((seen :initarg :seen :initform nil :reader draft-changed-seen)
   (now :initarg :now :initform nil :reader draft-changed-now))
  (:documentation "What was to be accepted, said to be ready or thrown away is not the state that
was shown: SEEN is the number the caller gave, NOW the one the draft has (:SEEN of
DRAFT-CHANGES). Nothing was written."))

(define-condition draft-behind (draft-error)
  ((sections :initarg :sections :initform '() :reader draft-behind-sections)
   (hidden :initarg :hidden :initform 0 :reader draft-behind-hidden))
  (:documentation "The space moved under the draft: SECTIONS, names, were written or removed in the
space since the draft began, and accepting it would undo that, or what it would write was
worked out from them. HIDDEN is how many more there are that the member may not read.
Nothing was written. Restarts: REFRESH-DRAFT brings the draft up to date, and somebody has
to look at it again; ABANDON leaves it as it is."))

(define-condition draft-conflict (draft-error)
  ((key :initarg :key :reader draft-conflict-key)
   (kind :initarg :kind :reader draft-conflict-kind)
   (value :initarg :value :initform nil :reader draft-conflict-value)
   (space-value :initarg :space-value :initform nil :reader draft-conflict-space-value)
   (by :initarg :by :initform nil :reader draft-conflict-by)
   (removed-p :initarg :removed-p :initform nil :reader draft-conflict-removed-p))
  (:documentation "A draft is brought up to date, and the section KEY changed in it and in the
space. In the draft: KIND, :WRITE or :REMOVE, and VALUE. In the space: SPACE-VALUE, or
REMOVED-P, by the member BY. Restarts: USE-DRAFT, USE-SPACE, and USE-VALUE with another
value, which is then a write of the member in the draft."))

(define-condition invalid-support (space-error)
  ((key :initarg :key :reader invalid-support-key)
   (entry :initarg :entry :reader invalid-support-entry))
  (:report (lambda (c s)
             (format s "~s cannot support ~s: ~:[it is not on the board~;an entry does not support itself~]."
                     (invalid-support-entry c) (invalid-support-key c)
                     (equal (invalid-support-entry c) (invalid-support-key c))))))

(define-condition section-projection-error (space-error)
  ((key :initarg :key :reader section-projection-error-key)
   (value :initarg :value :reader section-projection-error-value)
   (relation :initarg :relation :reader %section-projection-error-relation))
  (:documentation "A section holds what its [[section]] entry cannot make a fact of.")
  (:report (lambda (c s)
             (format s "~s in section ~s is no fact of the relation ~s."
                     (section-projection-error-value c)
                     (section-projection-error-key c)
                     (%section-projection-error-relation c)))))

(define-condition invalid-space-query (space-error)
  ((pattern :initarg :pattern :reader invalid-space-query-pattern)
   (reason :initarg :reason :reader invalid-space-query-reason))
  (:report (lambda (c s)
             (format s "The query ~s does not fit the space: ~a."
                     (invalid-space-query-pattern c)
                     (invalid-space-query-reason c)))))

(define-condition tool-call-not-recorded (space-error)
  ((tool :initarg :tool :reader tool-call-not-recorded-tool)
   (call :initarg :call :initform nil :reader tool-call-not-recorded-call))
  (:documentation "A tool with effects, or none declared, would have to run to
answer a call from the record. CALL is the record of it when there is one that
does not hold the result.")
  (:report (lambda (c s)
             (format s "The record of ~a has no ~:[call~;result for a call~] of ~a that answers this one, and the tool is not run again."
                     (%space-label (space-error-space c))
                     (tool-call-not-recorded-call c)
                     (tool-call-not-recorded-tool c)))))

(define-condition recorded-tool-error (space-error)
  ((call :initarg :call :reader recorded-tool-error-call))
  (:documentation "The record answers a call with the failure of the tool.")
  (:report (lambda (c s)
             (format s "The recorded call of ~a failed: ~a"
                     (tool-call-tool (recorded-tool-error-call c))
                     (tool-call-error (recorded-tool-error-call c))))))

(define-condition tool-request-conflict (space-error)
  ((tool :initarg :tool :reader tool-request-conflict-tool)
   (request-id :initarg :request-id :reader tool-request-conflict-request-id))
  (:documentation "A request id was used for another call, or the call it was used
for still runs.")
  (:report (lambda (c s)
             (format s "The request id ~s of a call of ~a belongs to another call or to one that is still running."
                     (tool-request-conflict-request-id c)
                     (tool-request-conflict-tool c)))))
