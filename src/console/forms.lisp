(in-package #:demiurge/console)

;;; Forms made from the section of an item (docs/CONSOLE-PEOPLE.md, Forms): to change it, and
;;; to say what should be there. What was filled in, a plist of the names of the fields and
;;; what was typed, becomes the arguments of the command the form is for, WRITE-ENTRY or
;;; REJECT-ENTRY. Nobody types Lisp, unless the item takes nothing else.

(defun form-kind (entry)
  "How the item ENTRY is filled in: :TEXT, one text; :ROWS, a row of fields to add; :RECORD,
its fields; :LISP, Lisp data."
  (let ((value (and (entry-present entry) (entry-value entry))))
    (cond ((entry-text entry) :text)
          ((plist-p value) :record)
          ((or (records-p value)
               (and (entry-fields entry)
                    (proper-list-p value)
                    (every (lambda (row) (and (consp row) (proper-list-p row))) value)))
           :rows)
          ((stringp value) :text)
          (t :lisp))))

(defun form-fields (entry)
  "The fields of a row or a record of ENTRY, keywords."
  (let ((value (and (entry-present entry) (entry-value entry))))
    (record-keys (cond ((plist-p value) (list value))
                       ((records-p value) value))
                 (entry-fields entry))))

(defun field-name (key)
  (string-downcase key))

;;; What was filled in -----------------------------------------------------------------------

(defun filled-text (filled name)
  (let ((text (getf filled (intern (string-upcase name) '#:keyword))))
    (and (stringp text) (string/= "" (string-trim " " text)) text)))

(defun numeric-column-p (rows key)
  (let ((cells (remove nil (mapcar (lambda (row) (getf row key)) rows))))
    (and cells (every #'realp cells))))

(defun typed (text numeric)
  "TEXT as a field holds it: a number where the field holds numbers or TEXT is a whole
number, else the text."
  (let ((number (and (or numeric (every #'digit-char-p text))
                     (ignore-errors (let ((value (read-sexp "" text))) (and (realp value) value))))))
    (or number text)))

(defun rows-there (entry)
  "The rows ENTRY has now, each as a record."
  (let ((value (and (entry-present entry) (entry-value entry))))
    (ecase (form-kind entry)
      (:record (list value))
      (:rows (loop for row in value collect (as-record row (entry-fields entry))))
      ((:text :lisp) '()))))

(defun as-the-rows-there (entry record)
  "RECORD as a row of ENTRY: a tuple where a row that is there is one, with NIL for what was
left empty and for what has no field. Of an item with no rows nobody can know; there it is a
record."
  (let ((tuple (and (eq :rows (form-kind entry)) (entry-present entry)
                    (find-if-not #'plist-p (entry-value entry)))))
    (if (and record tuple)
        (let ((cells (loop for field in (entry-fields entry) collect (getf record field))))
          (append cells (make-list (max 0 (- (length tuple) (length cells))))))
        record)))

(defun filled-row (entry filled)
  "The record of the fields of ENTRY that were filled in, or NIL when none was."
  (let ((rows (rows-there entry)))
    (loop for key in (form-fields entry)
          for text = (filled-text filled (field-name key))
          when text
            append (list key (typed text (numeric-column-p rows key))))))

(defpackage #:demiurge/console/data
  (:documentation "What a value is printed in: NIL and T are READ-SEXP's too, without a prefix. Any other
symbol that is no keyword has one and is refused there.")
  (:use)
  (:import-from #:common-lisp #:nil #:t))

(defun data-text (value)
  "VALUE as Lisp data that READ-SEXP reads back."
  (with-standard-io-syntax
      ;; not readably: a text that was typed need not be a simple string
      (let ((*package* (find-package '#:demiurge/console/data))
            (*print-readably* nil)
            (*print-case* :downcase))
        (prin1-to-string value))))

(defun filled-value (entry filled)
  "What the form to change ENTRY was filled in with, as the text WRITE-ENTRY takes: the
text of an item that is a text, Lisp data of any other."
  (let ((value (and (entry-present entry) (entry-value entry)))
        (typed (or (getf filled :value) "")))
    (ecase (form-kind entry)
      (:text (if (entry-text entry) typed (data-text typed)))
      (:lisp typed)
      (:record (let ((record (copy-list value)))
                 (loop for (key cell) on (filled-row entry filled) by #'cddr
                       do (setf (getf record key) cell))
                 (data-text record)))
      (:rows (data-text
              (append (loop for row in value
                            for index from 0
                            unless (getf filled (intern (format nil "REMOVE-~d" index) '#:keyword))
                              collect row)
                      (let ((row (as-the-rows-there entry (filled-row entry filled))))
                        (and row (list row)))))))))

(defun filled-expectations (entry filled)
  "What the form to correct ENTRY says should be there, as the text REJECT-ENTRY takes: a
list for DEMIURGE/SPACE:CORRECT-ENTRY as Lisp data, or NIL for `just not this`."
  (let* ((choice (getf filled :expect))
         (kind (and choice (find choice '(:is :has :lacks) :test #'string-equal)))
         (row (and kind (member (form-kind entry) '(:rows :record))
                   (let ((record (filled-row entry filled)))
                     ;; a tuple is compared as a whole, a record by the fields it names
                     (if (= (length record) (* 2 (length (form-fields entry))))
                         (as-the-rows-there entry record)
                         record))))
         (what (cond ((null kind) nil)
                     ((member (form-kind entry) '(:rows :record))
                      (if (and row (eq kind :is)) (list row) row))
                     ((eq :lisp (form-kind entry))
                      (and (filled-text filled "value")
                           (read-sexp (entry-name entry) (getf filled :value))))
                     (t (filled-text filled "value")))))
    (cond ((equal choice "lisp") (filled-text filled "value"))
          ((and kind what) (data-text (list (list kind what)))))))

;;; The nodes ----------------------------------------------------------------------------------

(defun row-inputs (entry &key prefill)
  (loop for key in (form-fields entry)
        for name = (field-name key)
        collect (ui:text-input name :key name :label (field-label key)
                                    :initial-value (if prefill
                                                       (word (getf (entry-value entry) key))
                                                       ""))))

(defun change-inputs (entry)
  (let ((value (and (entry-present entry) (entry-value entry))))
    (ecase (form-kind entry)
      (:text (list (ui:text-input "value" :key "value" :label "What it should say"
                                          :initial-value (if (stringp value) value ""))))
      (:lisp (list (ui:text-input "value" :key "value" :label "What it should say, as Lisp data"
                                          :description "One form, with texts in quotes."
                                          :initial-value (if (entry-present entry)
                                                             (value-text value :right-margin nil)
                                                             ""))))
      (:record (row-inputs entry :prefill t))
      (:rows (append
              (list (ui:text "A row to add (leave it empty to add none):" :key "add"))
              (row-inputs entry)
              (loop for row in value
                    for index from 0
                    for name = (format nil "remove-~d" index)
                    collect (ui:checkbox name :key name
                                              :label (format nil "Take out: ~{~a~^ ~}"
                                                             (row-words row (entry-fields entry))))))))))

(defun expectation-options (entry)
  (append
   (ecase (form-kind entry)
     ((:rows :record) '(("has" . "it should include this row")
                        ("lacks" . "it should not include this row")
                        ("is" . "it should be this row and no other")))
     (:text '(("is" . "it should say this")
              ("has" . "it should mention this")
              ("lacks" . "it should not mention this")))
     (:lisp '(("is" . "it should be this"))))
   '(("not" . "just not this")
     ("lisp" . "something else, written as Lisp data"))))

(defun correct-inputs (entry choice)
  (let ((choice (or choice (car (first (expectation-options entry))))))
    (append
     (list (ui:text-input "reason" :key "reason" :label "What is wrong with it" :required t
                                   :initial-value "")
           (ui:select-input "expect" (expectation-options entry)
                            :key "expect" :label "What should be there" :value choice
                            :on-change '(:form-choice)))
     (cond ((string= choice "not") '())
           ((string= choice "lisp")
            (list (ui:text-input "value" :key "value" :label "As Lisp data"
                                         :description "(:is value), (:has row), (:lacks row), or a list of them."
                                         :initial-value "")))
           (t (ecase (form-kind entry)
                ((:rows :record) (row-inputs entry))
                (:text (list (ui:text-input "value" :key "value" :label "The text"
                                                    :initial-value "")))
                (:lisp (list (ui:text-input "value" :key "value" :label "As Lisp data"
                                                    :description "One form, with texts in quotes."
                                                    :initial-value "")))))))))

(defun item-form (snapshot form)
  "The node of FORM, (COMMAND NAME . OPTIONS), or NIL when its item is not there to read. With
the option DRAFT, a number, it is the item as it is in that draft."
  (destructuring-bind (command name &key choice draft) form
    (let ((entry (if draft
                     (let ((drafted (snapshot-drafted snapshot)))
                       (and (eql draft (getf drafted :id))
                            (equal name (entry-name (getf drafted :entry)))
                            (getf drafted :entry)))
                     (find name (append (snapshot-entries snapshot) (snapshot-control snapshot))
                           :key #'entry-name :test #'equal))))
      (when entry
        (multiple-value-bind (title inputs submit)
            (ecase command
              (write-entry (values (format nil "Change ~a~@[ in the space~]" (shown-name name)
                                           (snapshot-takes-drafts snapshot)) (change-inputs entry) "Save"))
              (write-drafted (values (format nil "Change ~a in draft ~d" (shown-name name) draft)
                                     (change-inputs entry) "Save in the draft"))
              (reject-entry (values (format nil "~a is wrong" (shown-name name))
                                    (correct-inputs entry choice) "Say so")))
          (ui:dialog
           (list (ui:form (append inputs
                                  (list (ui:stack (list (ui:submit-button submit :key "submit")
                                                        (ui:button "Cancel" :key "cancel"
                                                                            :on-click '(:form)))
                                                  :key "buttons" :direction :horizontal)))
                          :key "form" :on-submit (if draft
                                                     (list :filled-drafted draft name)
                                                     (list :filled command name))))
           :key (format nil "item-form~@[-~d~]" draft) :title title :on-close '(:form)))))))
