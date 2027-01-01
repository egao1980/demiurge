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
      ("merge" string nil)))
    ("expert" :many
     (("name" string t :min-length 1)
      ("kind" string t :min-length 1)
      ("roles" (list string) nil)
      ("watch" (list string) nil)
      ("rules" string nil)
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
     (("rules" string nil))))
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
  (loop for entry in entries
        for name = (string-downcase (getf entry :key))
        for schema = (getf entry :schema "any")
        for merge = (getf entry :merge "overwrite")
        do (when (equal "space" (%key-namespace name))
             (%manifest-error path "section ~s: the space/ namespace is the instance's own"
                              name))
           (unless (nth-value 1 (find-section-schema schema))
             (%manifest-error path "section ~s: no schema is registered as ~s" name schema))
           (unless (find-merge-rule merge)
             (%manifest-error path "section ~s: no merge rule is registered as ~s" name merge))
        collect (make-instance 'space-section :key (%keyword name)
                                              :schema schema :merge merge)))

(defun %make-experts (entries)
  (loop for entry in entries
        collect (make-instance 'space-expert
                               :name (getf entry :name)
                               :kind (%keyword (getf entry :kind))
                               :roles (getf entry :roles)
                               :watch (mapcar #'%keyword (getf entry :watch))
                               :rules (getf entry :rules)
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
           (harnesses (%make-harnesses (cdr (assoc "harness" tables :test #'string=))))
           (rules (getf (cdr (assoc "policy" tables :test #'string=)) :rules)))
      (%check-unique (append (mapcar #'member-name members)
                             (mapcar #'expert-entry-name experts))
                     "the member or expert name" file)
      (%check-unique (mapcar (lambda (section) (%lower (section-key section))) sections)
                     "the section key" file)
      (%check-unique (mapcar #'harness-entry-name harnesses) "the harness name" file)
      (%check-harness-references
       (append (mapcar (lambda (m) (cons (member-name m) (member-harness m))) members)
               (mapcar (lambda (e) (cons (expert-entry-name e) (expert-entry-harness e)))
                       experts))
       harnesses file)
      (%register-space
       (make-instance
        'space
        :name name
        :description (getf header :description)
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
        :policy-rules rules
        :operator-policy (if rules
                             (%load-operator-policy (merge-pathnames rules directory) file)
                             *default-operator-policy*))))))
