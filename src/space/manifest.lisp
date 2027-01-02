(in-package #:demiurge/space)

;;; space.toml: read with toml-protocol, each value checked against a
;;; schema-protocol type, then the checks across entries. Every key is kept on
;;; the space object, the keys of later slices included.

(defparameter *manifest-tables*
  '(("space" :one
     (("name" string t :min-length 1)
      ("description" string nil)))
    ("member" :many
     (("name" string t :min-length 1)
      ("kind" (member "person" "agent" "harness" "service") t)
      ("roles" (list string) nil)
      ("harness" string nil)))
    ("section" :many
     (("key" string t :min-length 1)
      ("schema" string nil)
      ("limit" integer nil)
      ("merge" string nil)
      ("level" string nil :min-length 1)
      ("relation" string nil :min-length 1)
      ("fields" (list string) nil)
      ("checkers" (list string) nil)
      ("presentation" string nil :min-length 1)))
    ("checker" :many
     (("name" string t :min-length 1)
      ("function" string nil :min-length 1)
      ("constraints" string nil :min-length 1)
      ("problem" string nil :min-length 1)
      ("accept" string nil :min-length 1)
      ("watch" (list string) nil)))
    ("expert" :many
     (("name" string t :min-length 1)
      ("kind" string t :min-length 1)
      ("roles" (list string) nil)
      ("watch" (list string) nil)
      ("function" string nil)
      ("section" string nil)
      ("sections" (list string) nil)
      ("rules" string nil)
      ("reason" string nil :min-length 1)
      ("accept" string nil :min-length 1)
      ("backend" string nil :min-length 1)
      ("budget" integer nil)
      ("every" integer nil)
      ("on-handoff" boolean nil)
      ("on-impasse" boolean nil)
      ("bundle" string nil)
      ("harness" string nil)))
    ("harness" :many
     (("name" string t :min-length 1)
      ("kind" string t :min-length 1)
      ("command" (list string) nil)))
    ("tool" :many
     (("catalogue" string t :min-length 1)
      ("grants" (list string) nil)))
    ("app" :many
     (("name" string t :min-length 1)
      ("program" string t :min-length 1)))
    ("policy" :one
     (("rules" string nil)))
    ("drafts" :one
     (("open" integer nil)
      ("days" real nil))))
  "The tables of space.toml: name, :ONE table or :MANY (an array of tables),
and its keys as (name schema-protocol-type required-p . validation options).")

(defun %manifest-error (path control &rest arguments)
  (error 'space-manifest-error :path path
                               :message (apply #'format nil control arguments)))

(defun %drop-unknown-keys (table valid section path)
  "Signal UNKNOWN-SPACE-MANIFEST-KEY for every key of TABLE that is not in
VALID. Its CONTINUE restart drops the key."
  (dolist (key (sort (loop for key being the hash-keys of table collect key)
                     #'string<))
    (unless (member key valid :test #'string=)
      (restart-case
          (error 'unknown-space-manifest-key :path path :name key
                                             :section section :valid-keys valid)
        (continue ()
          :report (lambda (stream)
                    (format stream "Drop ~s and go on." key))
          (remhash key table))))))

(defun %plain-value (value)
  "A TOML array as a list; anything else as it is."
  (if (and (vectorp value) (not (stringp value)))
      (coerce value 'list)
      value))

(defun %read-entry (table keys section path)
  "Check TABLE against KEYS. Returns a plist: key as a keyword, value."
  (unless (hash-table-p table)
    (%manifest-error path "[~a] is not a table" section))
  (%drop-unknown-keys table (mapcar #'first keys) section path)
  (loop for (name type required . options) in keys
        for (value present) = (multiple-value-list (gethash name table))
        do (cond ((not present)
                  (when required
                    (%manifest-error path "[~a] needs the key ~s" section name)))
                 ((not (apply #'schema-protocol:value-valid-p type value options))
                  (%manifest-error path "[~a] ~a = ~s is not of type ~(~s~)"
                                   section name value type)))
        when present
          collect (intern (string-upcase name) :keyword)
          and collect (%plain-value value)))

(defun %read-tables (root path)
  "The checked tables of the decoded manifest ROOT: an alist from table name
to its plist (a :ONE table) or list of plists (a :MANY table)."
  (unless (hash-table-p root)
    (%manifest-error path "the manifest is not a table"))
  (%drop-unknown-keys root (mapcar #'first *manifest-tables*) nil path)
  (loop for (name arity keys) in *manifest-tables*
        for (value present) = (multiple-value-list (gethash name root))
        collect (cons name
                      (cond ((not present) nil)
                            ((eq arity :one) (%read-entry value keys name path))
                            ((and (typep value 'sequence) (not (stringp value)))
                             (map 'list
                                  (lambda (table) (%read-entry table keys name path))
                                  value))
                            (t (%manifest-error path "[[~a]] is not an array of tables"
                                                name))))))

(defun %keyword (string)
  (intern (string-upcase string) :keyword))

(defun %key-namespace (name)
  "The part of the section name NAME before its first /, or NIL."
  (let ((slash (position #\/ name)))
    (and slash (subseq name 0 slash))))

(defun %make-members (entries)
  (loop for entry in entries
        collect (make-instance 'space-member
                               :name (getf entry :name)
                               :kind (%keyword (getf entry :kind))
                               :roles (getf entry :roles)
                               :harness (getf entry :harness))))

(defun %make-sections (entries path)
  (loop for given in entries
        for entry = (%control-entry given path)
        for name = (string-downcase (getf entry :key))
        for schema = (getf entry :schema "any")
        for merge = (getf entry :merge "overwrite")
        for relation = (getf entry :relation)
        for limit = (getf entry :limit)
        do (when (equal "approval" (%key-namespace name))
             (%manifest-error path "section ~s: the ~a/ namespace is the instance's own"
                              name (%key-namespace name)))
           (unless (nth-value 1 (find-section-schema schema))
             (%manifest-error path "section ~s: no schema is registered as ~s" name schema))
           (unless (find-merge-rule merge)
             (%manifest-error path "section ~s: no merge rule is registered as ~s" name merge))
           (when (and limit (not (plusp limit)))
             (%manifest-error path "section ~s: the ~s is not positive" name "limit"))
        collect (make-instance 'space-section :key (%keyword name)
                                              :schema schema
                                              :limit limit
                                              :merge merge
                                              :level (getf entry :level)
                                              :relation (and relation (%keyword relation))
                                              :fields (mapcar #'%keyword (getf entry :fields))
                                              :presentation
                                              (getf entry :presentation)
                                              :checkers (getf entry :checkers))))

(defun %make-checkers (entries path)
  (loop for entry in entries
        for given = (loop for key in '(:function :constraints :problem)
                          when (getf entry key)
                            collect (%lower key))
        do (when (null given)
             (%manifest-error path "checker ~s needs one of the keys ~s, ~s and ~s"
                              (getf entry :name) "function" "constraints" "problem"))
           (when (rest given)
             (%manifest-error path "checker ~s can have only one of the keys ~{~s~^, ~}"
                              (getf entry :name) given))
           (when (and (getf entry :accept) (getf entry :function))
             (%manifest-error path "checker ~s: the key ~s goes with ~s"
                              (getf entry :name) "accept" "problem"))
        collect (make-instance 'space-checker :name (getf entry :name)
                                              :function (getf entry :function)
                                              :constraints (getf entry :constraints)
                                              :problem (getf entry :problem)
                                              :accept (getf entry :accept)
                                              :watch (mapcar #'%keyword (getf entry :watch)))))

(defun %check-relations (sections path)
  "The relation and fields keys of SECTIONS."
  (loop for (section . others) on sections
        for name = (%lower (section-key section))
        for relation = (section-relation section)
        for fields = (section-fields section)
        for other = (and relation (find relation others :key #'section-relation))
        do (cond ((and fields (null relation))
                  (%manifest-error path "section ~s has ~s and no ~s" name "fields" "relation"))
                 ((and relation (not (logic-protocol:logic-atom-p (list relation 1))))
                  (%manifest-error path "section ~s: ~s cannot be the name of a relation"
                                   name (%lower relation)))
                 ((/= (length fields) (length (remove-duplicates fields)))
                  (%manifest-error path "section ~s has one of its ~s twice" name "fields"))
                 ((and other (not (equal fields (section-fields other))))
                  (%manifest-error path "the sections ~s and ~s have the relation ~s and not the same ~s"
                                   name (%lower (section-key other)) (%lower relation)
                                   "fields")))))

(defun %reason-key (name)
  "The key of the section in which the expert NAME says why there is no answer, when the
manifest names none."
  (%keyword (format nil "expert.~a/reason" name)))

(defun %make-experts (entries)
  (loop for entry in entries
        for name = (getf entry :name)
        for kind = (%keyword (getf entry :kind))
        for section = (or (getf entry :section)
                          (and (eq kind :function) (format nil "expert.~a/result" name)))
        for reason = (getf entry :reason)
        collect (make-instance 'space-expert
                               :name name
                               :kind kind
                               :roles (getf entry :roles)
                               :watch (mapcar #'%keyword (getf entry :watch))
                               :function (getf entry :function)
                               :section (and section (%keyword section))
                               :sections (mapcar #'%keyword (getf entry :sections))
                               :rules (getf entry :rules)
                               :reason (cond (reason (%keyword reason))
                                             ((member kind '(:constraints :optimize))
                                              (%reason-key name)))
                               :accept (getf entry :accept)
                               :backend (getf entry :backend)
                               :budget (getf entry :budget)
                               :every
                               (getf entry :every)
                               :on-handoff (getf entry :on-handoff)
                               :on-impasse (getf entry :on-impasse)
                               :bundle (getf entry :bundle)
                               :harness (getf entry :harness))))

(defun %make-harnesses (entries)
  (loop for entry in entries
        collect (make-instance 'space-harness
                               :name (getf entry :name)
                               :kind (%keyword (getf entry :kind))
                               :command (getf entry :command))))

(defun %make-tools (entries)
  (loop for entry in entries
        collect (make-instance 'space-tool
                               :catalogue (getf entry :catalogue)
                               :grants (getf entry :grants :all))))

(defun %make-apps (entries)
  (loop for entry in entries
        collect (make-instance 'space-app :name (getf entry :name)
                                          :program (getf entry :program))))

(defun %make-draft-limits (entry sections path)
  "The limits of ENTRY, the table [drafts], with a default for each."
  (when (and entry (notany (lambda (section) (string= "space/draft" (%lower (section-key section))))
                           sections))
    (%manifest-error path "[drafts] is there, and the section ~s is not declared" "space/draft"))
  (loop for (name default) on '(:open 5 :days 7) by #'cddr
        for value = (getf entry name default)
        unless (plusp value)
          do (%manifest-error path "[drafts] ~a = ~a is not positive" (%lower name) value)
        collect name
        collect value))

(defun %check-unique (names what path)
  (loop for (name . rest) on names
        when (member name rest :test #'string=)
          do (%manifest-error path "~a ~s is there twice" what name)))

(defun %check-harness-references (entries harnesses path)
  "ENTRIES: (name . harness-or-nil) of the members and experts."
  (loop for (name . harness) in entries
        when (and harness
                  (not (find harness harnesses :key #'harness-entry-name :test #'string=)))
          do (%manifest-error path "~s names the harness ~s, which has no [[harness]] entry"
                              name harness)))

(defun %derivation-cycle (experts)
  "The keys of sections EXPERTS derive from each other in a circle, the first one
repeated at the end, or NIL."
  (let ((done '()))
    (labels ((walk (key path)
               (let ((seen (member key path)))
                 (when seen
                   (return-from %derivation-cycle
                     (append (reverse (ldiff path (rest seen))) (list key)))))
               (unless (member key done)
                 (let ((expert (find-if (lambda (expert)
                                          (member key (%derived-keys expert)))
                                        experts)))
                   (when expert
                     (dolist (input (expert-entry-watch expert))
                       (walk input (cons key path)))))
                 (push key done))))
      (dolist (expert experts)
        (dolist (key (%derived-keys expert))
          (walk key '()))))))

(defun %check-derivations (experts path)
  "Each derived section has one expert, and none is derived from itself."
  (%check-unique (loop for expert in experts
                       append (mapcar #'%lower (%derived-keys expert)))
                 "the derived section" path)
  (let ((cycle (%derivation-cycle experts)))
    (when cycle
      (%manifest-error path "derived sections form a cycle: ~{~s~^ from ~}"
                       (mapcar #'%lower cycle)))))

(defun %check-function-experts (experts sections path)
  "The function and section keys are for kind function, which needs a registered
function, something to watch, and a section no other expert derives."
  (dolist (expert experts)
    (let ((name (expert-entry-name expert))
          (function (expert-entry-function expert))
          (key (expert-entry-section expert)))
      (cond
        ((eq :reflection (expert-entry-kind expert))) ; %CHECK-REFLECTION-EXPERTS
        ((not (eq :function (expert-entry-kind expert)))
         (when (or function key)
           (%manifest-error path "expert ~s: the key ~s is for experts of kind ~s"
                            name (if function "function" "section") "function")))
        ((null function)
         (%manifest-error path "expert ~s of kind ~s needs the key ~s"
                          name "function" "function"))
        ((null (find-expert-function function))
         (%manifest-error path "expert ~s: no function is registered as ~s" name function))
        ((null (expert-entry-watch expert))
         (%manifest-error path "expert ~s of kind ~s needs sections to ~s"
                          name "function" "watch"))
        (t
         (let ((section (find key sections :key #'section-key)))
           (cond
             ((and section (string/= "overwrite" (section-merge section)))
              (%manifest-error path "section ~s is derived by the expert ~s and cannot have the merge rule ~s"
                               (%lower key) name (section-merge section)))
             ((and (null section)
                   (not (eq key (%keyword (format nil "expert.~a/result" name)))))
              (%manifest-error path "expert ~s derives the section ~s, which has no [[section]] entry"
                               name (%lower key))))))))))

(defun %check-checkers (checkers sections experts directory path)
  "Each checker has a registered function or a program that can be used; a section
names checkers that are there and do not read the section itself, and no derived
section has any: a function's value needs no check."
  (%check-unique (mapcar #'checker-name checkers) "the checker name" path)
  (dolist (checker checkers)
    (when (and (checker-function checker)
               (null (find-section-checker (checker-function checker))))
      (%manifest-error path "checker ~s: no checker function is registered as ~s"
                       (checker-name checker) (checker-function checker))))
  (dolist (section sections)
    (let ((key (section-key section)))
      (when (and (section-checkers section)
                 (find-if (lambda (expert)
                            (and (not (eq :reflection (expert-entry-kind expert)))
                                 (member key (%derived-keys expert))))
                          experts))
        (%manifest-error path "section ~s is derived and cannot have checkers" (%lower key)))
      (dolist (name (section-checkers section))
        (let ((checker (find name checkers :key #'checker-name :test #'string=)))
          (cond ((null checker)
                 (%manifest-error path "section ~s: there is no [[checker]] named ~s"
                                  (%lower key) name))
                ((member key (checker-watch checker))
                 (%manifest-error path "checker ~s cannot watch ~s, a section it checks"
                                  name (%lower key))))))))
  (dolist (checker checkers)
    (unless (checker-function checker)
      (%check-program-checker checker sections directory path))))

(defun %decode-manifest (file)
  (handler-case
      (let ((toml-protocol:*toml-backend*
              (or toml-protocol:*toml-backend*
                  (toml-backend-tomlet:make-tomlet-backend))))
        (toml-protocol:decode file))
    (toml-protocol:toml-error (condition)
      (error 'space-manifest-error :path file :message "it is not TOML"
                                   :cause condition))))

(defun %manifest-file (path)
  "The manifest file PATH stands for: PATH itself, or space.toml in the
directory PATH."
  (let ((path (pathname path)))
    (cond ((uiop:directory-pathname-p path) (merge-pathnames "space.toml" path))
          ((uiop:directory-exists-p path)
           (merge-pathnames "space.toml" (uiop:ensure-directory-pathname path)))
          (t path))))

(defun load-space (path)
  "Read and check the manifest of the space at PATH (its directory or its
space.toml) and register the space under its name. Writes nothing. A space of
that name loaded earlier is replaced, and closed first if it is open."
  (let* ((file (%manifest-file path))
         (directory (uiop:pathname-directory-pathname file)))
    (unless (uiop:file-exists-p file)
      (%manifest-error file "there is no such file"))
    (let* ((tables (%read-tables (%decode-manifest file) file))
           (header (cdr (assoc "space" tables :test #'string=)))
           (name (or (getf header :name)
                     (%manifest-error file "[space] needs the key ~s" "name")))
           (members (%make-members (cdr (assoc "member" tables :test #'string=))))
           (sections (%make-sections (cdr (assoc "section" tables :test #'string=)) file))
           (experts (%make-experts (cdr (assoc "expert" tables :test #'string=))))
           (sections (%with-assistant-section sections experts))
           (assistants (%make-assistants experts members))
           (checkers (%make-checkers (cdr (assoc "checker" tables :test #'string=)) file))
           (harnesses (%make-harnesses (cdr (assoc "harness" tables :test #'string=))))
           (rules (getf (cdr (assoc "policy" tables :test #'string=)) :rules)))
      (%check-unique (append (mapcar #'member-name members)
                             (mapcar #'expert-entry-name experts)
                             (mapcar #'member-name assistants))
                     "the member or expert name" file)
      (%check-unique (mapcar (lambda (section) (%lower (section-key section))) sections)
                     "the section key" file)
      (%check-unique (mapcar #'harness-entry-name harnesses) "the harness name" file)
      (%check-relations sections file)
      (%check-function-experts experts sections file)
      (%check-rules-experts experts sections directory file)
      (%check-solver-experts experts sections directory file)
      (%check-reflection-experts experts sections file)
      (%check-control-experts experts sections file)
      (%check-assistant experts harnesses file)
      (%check-derivations experts file)
      (%check-checkers checkers sections experts directory file)
      (%check-harness-references
       (append (mapcar (lambda (m) (cons (member-name m) (member-harness m))) members)
               (mapcar (lambda (e) (cons (expert-entry-name e) (expert-entry-harness e)))
                       experts))
       harnesses file)
      (%register-space
       (make-instance
        'space
        :assistants
        assistants
        :name name
        :description (getf header :description)
        :checkers
        checkers
        :directory directory
        :members members
        :sections sections
        :experts experts
        :expert-members (loop for expert in experts
                              collect (make-instance 'space-member
                                                     :name (expert-entry-name expert)
                                                     :kind :expert
                                                     :roles (expert-entry-roles expert)))
        :harnesses harnesses
        :tools (%make-tools (cdr (assoc "tool" tables :test #'string=)))
        :apps (%make-apps (cdr (assoc "app" tables :test #'string=)))
        :draft-limits
        (%make-draft-limits (cdr (assoc "drafts" tables :test #'string=))
                            sections file)
        :policy-rules rules
        :operator-policy (if rules
                             (%load-operator-policy (merge-pathnames rules directory) file)
                             *default-operator-policy*))))))
