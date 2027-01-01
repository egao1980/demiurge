(in-package #:demiurge/space)

;;; Sections as facts (docs/SPACE-S5C.md). RELATION and FIELDS of a [[section]]
;;; say how its entries are facts of logic-protocol. One declaration, read both
;;; ways: %PROJECT-SECTION makes the facts of a value, %UNPROJECT the value of
;;; facts. Relations are keywords, so a relation is the same in every package.

(defun %projection-error (section value)
  (error 'section-projection-error :key (%lower (section-key section))
                                   :value value
                                   :relation (%lower (section-relation section))))

(defun %project-constant (section value)
  "VALUE, an element or a field of an entry of SECTION, as a constant."
  (let ((constant (cond ((null value) :none)
                        ((consp value) nil)
                        ((floatp value)
                         (handler-case (logic-protocol:exact-form value)
                           (logic-protocol:logic-error () nil)))
                        (t value))))
    (if (logic-protocol:logic-constant-p constant)
        constant
        (%projection-error section value))))

(defun %record-p (value)
  (or (hash-table-p value)
      (and (consp value) (keywordp (first value)))))

(defun %record-field (record field)
  "The value of FIELD in RECORD, a plist or a hash table, or NIL."
  (flet ((field-p (key)
           (and (typep key '(or string symbol)) (string-equal key field))))
    (if (hash-table-p record)
        (loop for key being the hash-keys of record using (hash-value value)
              when (field-p key)
                return value)
        (loop for (key value) on record by #'cddr
              when (field-p key)
                return value))))

(defun %entries (section value)
  "VALUE, what SECTION holds, as the list of its entries."
  (cond ((null value) '())
        ((if (section-fields section)
             (%record-p value)
             (and (atom value) (or (stringp value) (not (vectorp value)))))
         (list value))
        ((and (vectorp value) (not (stringp value))) (coerce value 'list))
        ((and (consp value) (ignore-errors (list-length value))) value)
        (t (%projection-error section value))))

(defun %project-section (section value)
  "The facts of SECTION, which has a relation, when it holds VALUE."
  (let ((relation (section-relation section))
        (fields (section-fields section)))
    (mapcar (lambda (entry)
              (cons relation
                    (cond ((null fields) (list (%project-constant section entry)))
                          ((%record-p entry)
                           (mapcar (lambda (field)
                                     (%project-constant section
                                                        (%record-field entry field)))
                                   fields))
                          (t (%projection-error section entry)))))
            (%entries section value))))

(defun %unproject (section facts)
  "The value of SECTION that is projected to FACTS, facts of its relation."
  (let ((fields (section-fields section)))
    (mapcar (lambda (fact)
              (if fields
                  (mapcan #'list fields (rest fact))
                  (second fact)))
            facts)))

(defun %board-facts (board sections)
  "The facts of SECTIONS on BOARD, all read at one moment; one that is not there
has none. Second value: references to those that are, (SECTION ENTRY EVENT)."
  (let ((read (blackboard-protocol:update-sections
               board
               (lambda (update)
                 (loop for section in sections
                       for key = (section-key section)
                       when (blackboard-protocol:section-bound-p update key)
                         collect (list section
                                       (values (blackboard-journal:section-last-event
                                                board key))
                                       (blackboard-protocol:read-section update key)))))))
    (values (loop for (section nil value) in read
                  append (%project-section section value))
            (loop for (section event) in read
                  collect (list section (%lower (section-key section)) event)))))

;;; What a rule or a pattern reads

(defun %literals (forms)
  "The atoms and built-ins in FORMS, a list of literals, those inside NOT, AND and
aggregates too."
  (loop for form in forms
        append (cond ((atom form) '())
                     ((logic-protocol:aggregate-literal-p form)
                      (%literals (logic-protocol:aggregate-body form)))
                     ((and (symbolp (first form))
                           (member (first form) '("NOT" "AND") :test #'string=))
                      (%literals (rest form)))
                     (t (list form)))))

(defun %atoms (forms)
  "The atoms in FORMS, a list of literals."
  (remove-if-not #'logic-protocol:logic-atom-p (%literals forms)))

(defun %arities (sections)
  "An alist from the relations of SECTIONS to their number of arguments."
  (loop for section in sections
        when (section-relation section)
          collect (cons (section-relation section)
                        (max 1 (length (section-fields section))))))

(defun %relation-mismatch (atoms arities)
  "Why ATOMS do not fit the relations of ARITIES, a text, or NIL. An arity is a
number, or a list of those a relation may have."
  (loop for (relation . arguments) in atoms
        for allowed = (uiop:ensure-list (cdr (assoc relation arities)))
        do (cond ((null allowed)
                  (return (format nil "nothing has the relation ~s" (%lower relation))))
                 ((not (member (length arguments) allowed))
                  (return (format nil "the relation ~s has ~{~d~^ or ~} argument~p, not ~d"
                                  (%lower relation) allowed (first (last allowed))
                                  (length arguments)))))))

;;; Retrieval by pattern

(defun space-query (space member pattern &key limit)
  "The solutions of PATTERN over the facts of the declared sections of SPACE, as
LOGIC-PROTOCOL:QUERY returns them: a list of alists from variable to value.
PATTERN is an atom such as (:RESERVATION ?SYSTEM ?VERSION \"win\") or (AND
LITERAL...). At most LIMIT of them.

MEMBER must be allowed to read each section with a relation PATTERN names:
SPACE-FORBIDDEN else. INVALID-SPACE-QUERY when no section has a relation, or it
has another number of arguments. A pattern that is malformed or unsafe signals
the LOGIC-ERROR of logic-protocol."
  (let* ((board (%require-open space))
         (sections (remove nil (space-sections space) :key #'section-relation))
         (atoms (%atoms (list pattern)))
         (reason (%relation-mismatch atoms (%arities sections)))
         (wanted (remove-if-not (lambda (section)
                                  (assoc (section-relation section) atoms))
                                sections)))
    (when reason
      (error 'invalid-space-query :space space :pattern pattern :reason reason))
    (dolist (section wanted)
      (require-space-permission space member :read (section-key section)))
    (values (logic-protocol:query
             (logic-protocol:make-program :facts (values (%board-facts board wanted)))
             pattern :limit limit))))
