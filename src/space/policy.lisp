(in-package #:demiurge/space)

;;; The gate. The space builds facts about a request and asks one layered
;;; policy-protocol policy: instance, operator, then the accepted policies.
;;; Which rule wins is the policy's business; there is no precedence here.

(defparameter *instance-policy*
  (policy-protocol:parse-policy
   '(defpolicy "instance" ()
     (permit :id "manifest-readable" :action "read" :resource (:exact "space/manifest"))
     (permit :id "owner" :when (role "owner"))
     (permit :id "member-with-role" :when (has-role))
     (forbid :id "instance-namespace" :action "write"
             :when (and (namespace "space") (not (control))))
     (forbid :id "impasses-are-the-instances" :action "write" :resource (:exact "space/impasse"))
     (forbid :id "lessons-are-the-instances" :action "write" :resource (:exact "space/lesson"))
     (forbid :id "another-accepts-a-lesson" :action "accept"
             :when (and (own-lesson) (not (kind "person"))))
     ;; it names every section, the ones a member may not read too
     (forbid :id "authors-are-the-instances" :action "read" :resource (:exact "space/authors"))
     (forbid :id "approvals-are-the-instances" :action "write" :when (namespace "approval"))
     (forbid :id "approvals-are-for-persons" :action "read"
             :when (and (namespace "approval") (not (kind "person"))))
     (forbid :id "evaluations-are-for-persons" :action "read"
             :resource (:exact "space/evaluation") :when (not (kind "person")))
     (forbid :id "only-a-person-answers" :action "answer" :when (not (kind "person")))
     (forbid :id "derived-section" :action "write" :when (derived))
     (forbid :id "chronicle-of-another" :action "write"
             :when (and (chronicle-of-another) (not (kind "person"))))
     (forbid :id "undeclared-section" :action "write"
             :when (and (section) (not (declared)) (not (own-namespace))))
     (forbid :id "tool-not-granted" :action "call" :when (not (granted)))
     (forbid :id "repl-image-is-for-persons" :action "start-image" :resource "repl/*"
             :when (not (kind "person")))
     (forbid :id "remote-image-is-named" :action "start-image" :resource (:exact "repl/remote")
             :when (not (named))
             :feedback "An operator rule has to name start-image on repl/remote.")
     (forbid :id "instance-is-for-persons" :action "attach-instance" :when (not (kind "person")))
     (forbid :id "instance-is-named" :action "attach-instance" :when (not (named))
             :feedback "An operator rule has to name attach-instance on what is asked for.")
     (forbid :id "no-more-than-its-person" :when (person-forbidden)
             :feedback "An assistant may do no more than the person it works for.")
     (ask :id "asked-as-its-person" :when (person-asked))
     (forbid :id "prompt-is-for-persons" :action "write" :resource (:exact "space/assistant/prompt")
             :when (not (kind "person")))
     (forbid :id "a-person-puts-a-prompt-in-force" :action "accept"
             :when (and (assistant-lesson) (not (kind "person"))))
     (default (forbid :id "no-role"))))
  "The envelope of every space. Its forbids hold for the owner too.")

(defparameter *default-operator-policy*
  (policy-protocol:parse-policy
   '(defpolicy "operator" ()
     (permit :id "owner" :when (role "owner"))
     (permit :id "manifest-readable" :action "read" :resource (:exact "space/manifest"))
     (default (forbid :id "no-operator-rule"))))
  "The operator layer of a space with no [policy] table: the space is the owner's.")

(defun %load-operator-policy (file manifest)
  "The policy in FILE as the operator layer: named operator, with a default."
  (unless (uiop:file-exists-p file)
    (%manifest-error manifest "the operator rules file ~a does not exist" file))
  (let ((policy (handler-case (policy-protocol:load-policy file)
                  (policy-protocol:policy-error (condition)
                    (error 'space-manifest-error
                           :path manifest
                           :message (format nil "the operator rules file ~a does not load"
                                            file)
                           :cause condition)))))
    (unless (policy-protocol:policy-default policy)
      (%manifest-error manifest
                       "the operator rules file ~a has no default, so it does not fail closed"
                       file))
    (policy-protocol:make-policy :name "operator"
                                 :combining (policy-protocol:policy-combining policy)
                                 :default (policy-protocol:policy-defaults policy)
                                 :rules (policy-protocol:policy-rules policy))))

(defun space-policy (space)
  "The layered policy of SPACE: instance, operator, then the accepted policies.
A write on the board asks for it with the lock of the board held, so it has a lock of its
own, under which nothing else is locked."
  (bordeaux-threads-2:with-lock-held ((%space-policy-lock space))
    (or (%space-policy space)
        (setf (%space-policy space)
              (apply #'policy-protocol:make-layered-policy
                     *instance-policy*
                     (%space-operator-policy space)
                     (%space-accepted-policies space))))))

(defun accept-policy (space policy)
  "Add POLICY as the innermost layer of SPACE. Returns SPACE."
  (check-type policy policy-protocol:policy)
  (bordeaux-threads-2:with-lock-held ((%space-policy-lock space))
    (setf (%space-accepted-policies space)
          (append (%space-accepted-policies space) (list policy))
          (%space-policy space) nil))
  space)

;;; Facts (docs/SPACE-S1.md, section 5)

(defun %member-name (member)
  (if (typep member 'space-member) (member-name member) (string member)))

(defun %member-object (space member)
  (if (typep member 'space-member) member (find-member space member)))

(defun %own-namespace (member)
  "The namespace MEMBER writes undeclared keys in: member.<name> or expert.<name>."
  (format nil "~:[member~;expert~].~a"
          (eq :expert (member-kind member))
          (string-downcase (member-name member))))

(defun %tool-granted-p (space tool)
  "Does a [[tool]] entry name the catalogue of TOOL (<catalogue>/<operation>)
and grant its operation?"
  (let* ((slash (position #\/ tool))
         (catalogue (subseq tool 0 slash))
         (operation (and slash (subseq tool (1+ slash)))))
    (some (lambda (entry)
            (and (string-equal catalogue (tool-entry-catalogue entry))
                 (or (eq :all (tool-entry-grants entry))
                     (and operation
                          (member operation (tool-entry-grants entry)
                                  :test #'string-equal)))))
          (space-tools space))))

(defun %member-facts (space member)
  (let ((object (%member-object space member)))
    (list* (list "member" (%member-name member))
           (list "kind" (if object (%lower (member-kind object)) "unknown"))
           (append (and object (member-roles object) (list (list "has-role")))
                   (and object
                        (loop for role in (member-roles object)
                              collect (list "role" role)))))))

(defun %section-facts (space member resource)
  (let ((namespace (%key-namespace resource))
        (object (%member-object space member))
        (section (find-section space resource))
        (deriving (section-derived-by space resource))
        (chronicler (%chronicle-owner resource)))
    (append (list (list "section"))
            (and namespace (list (list "namespace" namespace)))
            (and (or (space-anonymous-p space) section
                     (and chronicler (find-section space *chronicle-key*)))
                 (list (list "declared")))
            ;; a manifest declares nothing else there
            (and section (equal "space" namespace)
                 (list (list "control")))
            ;; derived, for everybody but the expert that derives it
            (and deriving
                 (not (and object (string= deriving (member-name object))))
                 (list (list "derived")))
            (and chronicler
                 (string/= chronicler (string-downcase (%member-name member)))
                 (list (list "chronicle-of-another")))
            (and object namespace
                 (string= namespace (%own-namespace object))
                 (list (list "own-namespace"))))))

(defun %tool-facts (space resource)
  (append (list (list "tool"))
          (and (or (space-anonymous-p space) (%tool-granted-p space resource))
               (list (list "granted")))))

(defun %names-p (pattern name)
  "Is PATTERN, the action or the resource of a rule, NAME spelled out?"
  (let ((text (if (and (consp pattern) (eq :exact (first pattern))) (second pattern) pattern)))
    (and (stringp text) (string= text name))))

(defun %named-p (space action resource facts)
  "Do the operator rules that spell out ACTION and RESOURCE, by themselves, let the request
with the context FACTS through, at once or after asking? A rule with no action, or a *, lets
all the rest through and does not say this."
  (let ((rules (remove-if-not (lambda (rule)
                                (and (%names-p (policy-protocol:policy-rule-action rule) action)
                                     (%names-p (policy-protocol:policy-rule-resource rule)
                                               resource)))
                              (policy-protocol:policy-rules (%space-operator-policy space)))))
    (and rules
         (member (policy-protocol:decision-effect
                  (policy-protocol:evaluate-policy
                   (policy-protocol:make-policy :name "named" :rules rules :default :forbid)
                   (policy-protocol:make-policy-request
                    :action action :resources (list resource) :context facts)))
                 '(:permit :ask))
         t)))

(defun %request-facts (space member action resource arguments)
  "The facts the policy sees for MEMBER doing ACTION on RESOURCE (lowercase
strings) with ARGUMENTS."
  (let ((facts (%member-facts space member)))
    (append facts
            (%person-facts space member action resource arguments)
            (cond ((member action '("read" "write") :test #'string=)
                   (%section-facts space member resource))
                  ((string= action "call")
                   (%tool-facts space resource))
                  ((string= action "accept")
                   (append (%lesson-facts space member arguments)
                           (%assistant-lesson-facts space resource)))
                  ((member action '("start-image" "attach-instance") :test #'string=)
                   (and (%named-p space action resource facts) '(("named"))))))))

;;; The gate

(defun space-request (space member action resource &key arguments)
  "Decide whether MEMBER (a member or a name) may do ACTION on RESOURCE in
SPACE. Returns the policy-protocol decision and signals nothing. ARGUMENTS say
whose lesson an accept is about; no other rule looks at them."
  (let ((action (%lower action))
        (resource (%lower resource)))
    (policy-protocol:evaluate-policy
     (space-policy space)
     (policy-protocol:make-policy-request
      :action action
      :resources (list resource)
      :context (%request-facts space member action resource arguments)))))

(defun section-readable-p (space member key)
  "May MEMBER read the section KEY of SPACE without asking anybody?"
  (eq :permit (policy-protocol:decision-effect (space-request space member :read key))))

(defun require-space-permission (space member action resource &key arguments)
  "SPACE-REQUEST, enforced. A permit returns the decision. A forbid signals
SPACE-FORBIDDEN. An ask signals SPACE-APPROVAL-REQUIRED with the restart
APPROVE, which returns the ask decision; CALL-WITH-APPROVALS puts it to a
person. ARGUMENTS is what an approval is given for: the value of a write, the
arguments of a call."
  (let ((decision (space-request space member action resource :arguments arguments)))
    (flet ((refusal (type)
             (make-condition type
                             :space space
                             :member (%member-name member)
                             :action (%lower action)
                             :resource (%lower resource)
                             :arguments arguments
                             :decision decision
                             :explanation (policy-protocol:policy-explain decision))))
      (case (policy-protocol:decision-effect decision)
        (:permit decision)
        (:ask (restart-case (error (refusal 'space-approval-required))
                (approve ()
                  :report "Approve the request and go on."
                  decision)))
        (t (error (refusal 'space-forbidden)))))))
