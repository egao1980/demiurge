(in-package #:demiurge/console)

;;; Values as people read them (docs/CONSOLE-PEOPLE.md). The shape of a value decides how it
;;; is said, the declaration of its section names the columns, and the manifest may name the
;;; presentation. Printed Lisp is the last resort, and it is shortened by whole forms.

(defun plist-p (value)
  (and (consp value)
       (loop for rest = value then (cddr rest)
             while (consp rest)
             always (and (keywordp (first rest)) (consp (rest rest)))
             finally (return (null rest)))))

(defun proper-list-p (value)
  (and (listp value) (null (cdr (last value)))))

(defun simple-p (value)
  "Is VALUE one thing a person writes as a word or a number?"
  (typep value '(or string real symbol character)))

(defun records-p (value)
  (and (consp value) (proper-list-p value) (every #'plist-p value)))

(defun tuples-p (value)
  "Rows without names: lists of the same length of simple things."
  (and (consp value) (proper-list-p value)
       (every (lambda (row)
                (and (consp row) (proper-list-p row) (every #'simple-p row)
                     (= (length row) (length (first value)))))
              value)))

(defun mixed-rows-p (value fields)
  "Are some rows of VALUE records and the others tuples of FIELDS? Before 0.53.0 the form of an
item added a record to rows without names."
  (and fields (consp value) (proper-list-p value)
       (some #'plist-p value)
       (let ((tuples (remove-if #'plist-p value)))
         (and (tuples-p tuples) (= (length fields) (length (first tuples)))))))

(defun as-record (row fields)
  "ROW, a record or a tuple of FIELDS, as a record."
  (if (plist-p row)
      row
      (loop for field in fields
            for cell in row
            collect field collect cell)))

(defun value-shape (value &optional presentation fields)
  "How VALUE is shown: :TEXT, :ROWS, :RECORD, :LIST or :LISP. PRESENTATION, the name a
section gives in the manifest, wins where the value can be shown so. FIELDS are those the
section declares."
  (let ((named (and presentation
                    (find presentation '(:text :rows :record :list :lisp)
                          :test (lambda (name shape)
                                  (string-equal name (if (eq shape :rows) "table" shape))))))
        (rows-p (or (records-p value) (tuples-p value) (mixed-rows-p value fields))))
    (cond ((eq named :lisp) :lisp)
          ((and (eq named :text) (simple-p value)) :text)
          ((and (eq named :list) (proper-list-p value)) :list)
          ((and (eq named :record) (plist-p value)) :record)
          ((and (eq named :rows) rows-p) :rows)
          ((simple-p value) :text)
          ((plist-p value) :record)
          (rows-p :rows)
          ((and (consp value) (proper-list-p value) (every #'simple-p value)) :list)
          (t :lisp))))

;;; One line -------------------------------------------------------------------------------

(defun lisp-line (value width)
  "VALUE printed on one line of at most WIDTH characters. What does not fit is left out by
whole forms, as the printer does it: every parenthesis that opens closes."
  (flet ((printed (length level)
           (with-standard-io-syntax
             (let ((*print-readably* nil) (*print-case* :downcase) (*print-pretty* nil)
                   (*print-length* length) (*print-level* level)
                   (*package* (find-package '#:keyword)))
               (substitute #\Space #\Newline (prin1-to-string value))))))
    (or (loop for (length level) in '((200 20) (12 4) (8 3) (5 3) (3 2) (2 2) (1 2) (1 1) (0 1))
              for text = (printed length level)
              when (<= (length text) width) return text)
        (if (listp value)
            (format nil "a list of ~d" (length value))
            "a value"))))

(defun cut-at-word (text width)
  "TEXT on one line; one that is longer than WIDTH ends at a word, with an ellipsis."
  (let ((line (substitute #\Space #\Newline text)))
    (if (<= (length line) width)
        line
        (let ((space (position #\Space line :end (1- width) :from-end t)))
          (concatenate 'string
                       (string-right-trim " ,.;:" (subseq line 0 (or space (1- width))))
                       "…")))))

(defun word (value)
  "A simple VALUE as a person writes it; anything else on a short line."
  (typecase value
    (null "")
    (string value)
    (symbol (string-downcase value))
    (real (princ-to-string value))
    (t (value-line value :width 30))))

(defun field-word (key)
  (substitute #\Space #\- (string-downcase key)))

(defun field-label (key)
  (string-capitalize (field-word key)))

(defun record-keys (records &optional fields)
  "The fields of RECORDS: the declared FIELDS first, then what else the records have."
  (remove-duplicates (append fields
                             (loop for record in records
                                   append (loop for (key) on record by #'cddr collect key)))
                     :from-end t))

(defun row-words (row fields)
  (if (plist-p row)
      (loop for key in (record-keys (list row) fields)
            for cell = (getf row key)
            when cell collect (word cell))
      (mapcar #'word row)))

(defun joined (parts separator width total-text)
  "As many of PARTS as fit in WIDTH, with SEPARATOR between them; when some are left out,
an ellipsis and TOTAL-TEXT, which is made with the number of all of them."
  (let ((all (format nil (format nil "~~{~~a~~^~a~~}" separator) parts)))
    (if (<= (length all) width)
        all
        (let* ((tail (format nil "~a… (~a)" separator (funcall total-text (length parts))))
               (room (- width (length tail))))
          (loop with line = ""
                for part in parts
                for next = (if (string= line "") part (concatenate 'string line separator part))
                while (<= (length next) room)
                do (setf line next)
                finally (return (if (string= line "")
                                    (funcall total-text (length parts))
                                    (concatenate 'string line tail))))))))

(defun value-line (value &key fields presentation (width 44))
  "VALUE on one line for a person, at most WIDTH characters: a text as it is, rows one
after the other, a record by its fields, and never a form cut in the middle."
  (ecase (value-shape value presentation fields)
    (:text (cut-at-word (word value) width))
    (:rows (joined (loop for row in value collect (format nil "~{~a~^ ~}" (row-words row fields)))
                   " · " width (lambda (count) (format nil "~d rows" count))))
    (:record (joined (loop for (key cell) on value by #'cddr
                           when cell collect (format nil "~a ~a" (field-word key) (word cell)))
                     ", " width (lambda (count) (format nil "~d fields" count))))
    (:list (if (null value)
               ""
               (joined (mapcar #'word value) ", " width
                       (lambda (count) (format nil "~d in all" count)))))
    (:lisp (lisp-line value width))))

;;; A node -----------------------------------------------------------------------------------

(defparameter *most-columns* 4 "Records with more fields are shown one below the other.")

(defun rows-node (value fields key)
  (if (records-p value)
      (let ((keys (record-keys value fields)))
        (if (<= (length keys) *most-columns*)
            (ui:table (loop for record in value
                            for index from 0
                            collect (cons index record))
                      (loop for field in keys
                            collect (let ((field field))
                                      (canvas:column (field-label field)
                                                     (lambda (row) (word (getf (rest row) field))))))
                      :key key :row-key #'first)
            (ui:stack (loop for record in value
                            for index from 0
                            collect (record-node record fields index))
                      :key key)))
      (let ((width (length (first value))))
        (ui:table (loop for row in value
                        for index from 0
                        collect (cons index row))
                  (loop for index from 0 below width
                        collect (let ((index index))
                                  (canvas:column (if (= width (length fields))
                                                     (field-label (nth index fields))
                                                     "")
                                                 (lambda (row) (word (nth index (rest row)))))))
                  :key key :row-key #'first))))

(defun record-node (record fields key)
  (ui:kv-list (loop for field in (record-keys (list record) fields)
                    for cell = (getf record field)
                    when cell collect (cons (field-label field) (word cell)))
              :key key))

(defun value-node (value &key fields presentation exact (key "value") (width 46))
  "VALUE as a person reads it: a text as text, rows as a table with their fields, a record
by its fields, a list as a list. EXACT: as Lisp, all of it, broken between forms to fit
WIDTH characters."
  (flet ((lisp ()
           (ui:code-block (if (stringp value)
                              (prin1-to-string value)
                              (value-text value :right-margin width))
                          :key key)))
    (if exact
        (lisp)
        (ecase (value-shape value presentation fields)
          (:text (ui:text (word value) :key key))
          (:rows (rows-node (if (mixed-rows-p value fields)
                                (loop for row in value collect (as-record row fields))
                                value)
                            fields key))
          (:record (record-node value fields key))
          (:list (ui:item-list (loop for item in value
                                     for index from 0
                                     collect (ui:text (word item) :key index))
                               :key key))
          (:lisp (lisp))))))
