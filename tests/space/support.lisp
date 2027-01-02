(in-package #:demiurge/space/tests)

(defvar *sink* nil
  "Receives the value of a call under SIGNALS, so the compiler keeps the call.")

(defvar *names* (make-random-state t)
  "For UNIQUE. The random state a Lisp starts with is the same in each process: two runs on one
machine had the same names, and removed each other's directories.")

(defun unique (tag)
  "A name no other test uses, nor another process."
  (format nil "s1-~a-~(~36r~)" tag (random (expt 36 8) *names*)))

(defun lines (&rest lines)
  (format nil "~{~a~%~}" lines))

(defun write-text (path text)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :external-format :utf-8)
    (write-string text out))
  path)

(defun call-with-space-root (function)
  "Call FUNCTION on a fresh directory under the system temporary directory.
Afterwards close the spaces that live in it and delete it."
  (let ((root (ensure-directories-exist
               (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "demiurge-~a/" (unique "root"))
                                 (uiop:temporary-directory))))))
    (unwind-protect (funcall function root)
      (ignore-errors
       (dolist (s (space:list-spaces))
         (let ((dir (space:space-directory s)))
           (when (and dir (uiop:subpathp dir root))
             (ignore-errors (space:close-space s))))))
      (ignore-errors
       (uiop:delete-directory-tree root :validate t
                                        :if-does-not-exist :ignore)))))

(defmacro with-space-root ((root) &body body)
  `(call-with-space-root (lambda (,root) ,@body)))

(defun make-space-dir (root name manifest &rest files)
  "Write <ROOT>/<NAME>/space.toml with the text MANIFEST, and FILES (a plist:
path relative to that directory, text). Returns the directory."
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "~a/" name) root))))
    (write-text (merge-pathnames "space.toml" dir) manifest)
    (loop for (rel text) on files by #'cddr
          do (write-text (merge-pathnames rel dir) text))
    dir))

;;; Manifest pieces

(defun header (name)
  (lines "[space]"
         (format nil "name = ~s" name)
         "description = \"S1 contract fixture\""
         ""))

(defun members ()
  "owner (role owner), claude-win (role agent), guest (no role)."
  (lines "[[member]]"
         "name = \"owner\""
         "kind = \"person\""
         "roles = [\"owner\"]"
         ""
         "[[member]]"
         "name = \"claude-win\""
         "kind = \"agent\""
         "roles = [\"agent\"]"
         ""
         "[[member]]"
         "name = \"guest\""
         "kind = \"person\""
         ""))

(defun sections ()
  "collab/tasks (s1-string-list, union), plan (markdown), prompt, result,
secrets/k, best (merge s1-longest)."
  (lines "[[section]]"
         "key = \"collab/tasks\""
         "schema = \"s1-string-list\""
         "merge = \"union\""
         ""
         "[[section]]"
         "key = \"plan\""
         "schema = \"markdown\""
         ""
         "[[section]]"
         "key = \"prompt\""
         ""
         "[[section]]"
         "key = \"result\""
         ""
         "[[section]]"
         "key = \"secrets/k\""
         ""
         "[[section]]"
         "key = \"best\""
         "schema = \"string\""
         "merge = \"s1-longest\""
         ""))

(defun tools ()
  "Every operation of collab; lookup-symbol and search-corpus of lisp-dev."
  (lines "[[tool]]"
         "catalogue = \"collab\""
         ""
         "[[tool]]"
         "catalogue = \"lisp-dev\""
         "grants = [\"lookup-symbol\", \"search-corpus\"]"
         ""))

(defun policy-key ()
  (lines "[policy]"
         "rules = \"rules/space.policy\""
         ""))

(defparameter *operator-policy*
  "(defpolicy operator ()
  (permit :id owner :when (role owner))
  (permit :id manifest :action read :resource (:exact \"space/manifest\"))
  (permit :id agents-read :action read :when (role agent))
  (permit :id agents-tasks :action write :resource \"collab/tasks\" :when (role agent))
  (permit :id experts-result :action write :resource \"result\" :when (and (kind expert) (role agent)))
  (permit :id agents-own-notes :action write :resource \"member.claude-win/*\" :when (role agent))
  (permit :id agents-other-notes :action write :resource \"member.owner/*\" :when (role agent))
  (ask :id agents-ask-plan :action write :resource \"plan\" :when (role agent)
       :feedback \"Agents ask before changing the plan.\")
  (permit :id agents-lookup :action call :resource \"lisp-dev/lookup-symbol\" :when (role agent))
  (forbid :id no-secrets :resource \"secrets/*\" :when (not (role owner))
          :feedback \"Only the owner sees secrets.\")
  (default (forbid :id no-operator-rule :feedback \"No operator rule permits this.\")))
"
  "The operator rules of the fixture space: rules/space.policy.")

(defun ensure-fixture-names ()
  "The schema and the merge rule the fixture manifest names."
  (space:register-section-schema "s1-string-list" '(list string))
  (space:register-merge-rule
   "s1-longest"
   (lambda (old new)
     (if (and (stringp old) (> (length old) (length new))) old new))))

(defun fixture-manifest (name)
  (concatenate 'string (header name) (members) (sections) (tools) (policy-key)))

(defun load-fixture (root &optional (name (unique "space")))
  "Write the fixture space under ROOT and load it. Returns the space and its
directory."
  (ensure-fixture-names)
  (let ((dir (make-space-dir root name (fixture-manifest name)
                             "rules/space.policy" *operator-policy*)))
    (values (space:load-space dir) dir)))

;;; Decisions

(defun decide (space member action resource)
  "The effect, the deciding rule's id and the deciding layer's name."
  (let* ((decision (space:space-request space member action resource))
         (rule (policy:decision-rule decision))
         (layer (policy:decision-layer decision)))
    (list (policy:decision-effect decision)
          (and rule (policy:policy-rule-id rule))
          (and layer (policy:policy-name layer)))))

(defun effect (space member action resource)
  (first (decide space member action resource)))

(defun refusal (thunk)
  "Call THUNK. The SPACE-FORBIDDEN it signals, or NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (space:space-forbidden (c) c)))

(defun call-approving (thunk)
  "Call THUNK with a handler that answers every SPACE-APPROVAL-REQUIRED with
the APPROVE restart. Returns THUNK's value and the number of approvals."
  (let ((asked 0))
    (values (handler-bind ((space:space-approval-required
                             (lambda (c)
                               (incf asked)
                               (invoke-restart (find-restart 'space:approve c)))))
              (funcall thunk))
            asked)))
