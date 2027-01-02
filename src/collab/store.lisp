(in-package #:demiurge/collab)

;;; docs/SPACE-S7.md. A COLLAB-PROTOCOL store whose records are sections of a
;;; space, one section for each record. The ops and their rules are those of
;;; MEMORY-STORE, which answers from memory; what an op changed is one update of
;;; the board, and so one event of its journal.

(defclass space-store (collab:memory-store)
  ((space :initarg :space :reader space-store-space)
   ;; the board it was filled from: after a reopen the space has another one
   (board :initarg :board :reader %store-board)
   (writer :initarg :writer :reader %store-writer))
  (:documentation "A collab store on the board of a space. MAKE-SPACE-STORE."))

(define-condition space-store-error (error)
  ((space :initarg :space :reader space-store-error-space)
   (message :initarg :message :reader space-store-error-message))
  (:report (lambda (condition stream)
             (format stream "The collab records of the space ~a: ~a"
                     (space:space-name (space-store-error-space condition))
                     (space-store-error-message condition))))
  (:documentation "The collab records of a space cannot be opened or imported."))

;;; The sections: <namespace of the writer>/<kind>/<key>, each with the row
;;; (KIND KEY VALUE) of COLLAB-PROTOCOL:STORE-RECORDS.

(defun %name-part (part)
  "PART of a key, a string, number or keyword, for a section name. The name is the
same in every case, and two strings never give the same text: what would be lost
is written %hex;."
  (with-output-to-string (out)
    (loop for char across (if (keywordp part) (string-downcase part) (princ-to-string part))
          do (if (and (graphic-char-p char) (< (char-code char) 127)
                      (not (upper-case-p char)) (not (find char "%/")))
                 (write-char char out)
                 (format out "%~(~x~);" (char-code char))))))

(defun %records-namespace (writer)
  (format nil "member.~a/" writer))

(defun %record-section (writer kind key)
  "The section key of the record KEY of KIND. An item that is NIL has no part."
  (intern (string-upcase
           (format nil "~a~a~{/~a~}" (%records-namespace writer) kind
                   (loop for part in (if (listp key) key (list key))
                         when part collect (%name-part part))))
          :keyword))

(defun %row-changes (writer rows)
  "The changes of a board that store ROWS; one with no value is removed."
  (loop for (kind key value) in rows
        for section = (%record-section writer kind key)
        collect (if value
                    (list :write section (list kind key value))
                    (list :remove section))))

(defun %write-rows (space board writer rows)
  (space:with-space-member (space writer)
    (bb:update-sections board (%row-changes writer rows))))

(defun %kept-rows (board writer)
  "The rows in the sections of WRITER on BOARD."
  (let ((prefix (string-upcase (%records-namespace writer))))
    (loop for key in (bb:list-sections board)
          for name = (string key)
          when (and (> (length name) (length prefix))
                    (string= prefix name :end2 (length prefix)))
            collect (bb:read-section board key))))

(defmethod collab:commit-records ((store space-store) changes)
  ;; SPACE-NOT-OPEN when the space was closed, or opened again
  (%write-rows (space-store-space store) (%store-board store) (%store-writer store) changes))

;;; One store for a board. Two would each answer from their own memory.

(defvar *board-stores* (trivial-garbage:make-weak-hash-table :test #'eq :weakness :key))
(defvar *board-stores-lock* (bt2:make-lock :name "demiurge/collab stores"))

(defun %open-board (space)
  (or (space:space-board space) (error 'space:space-not-open :space space)))

(defun make-space-store (space &key (writer "collab") (clock #'get-universal-time) (lease 300))
  "A COLLAB-PROTOCOL store whose records are sections of SPACE, which must be
open: it starts with the ones on the board. Each op that changes records is one
update of the board, written as the member WRITER in the namespace of WRITER
(member.collab/message/12). All of it is in the journal, or the op signals and
nothing changed. CLOCK and LEASE are as for COLLAB-PROTOCOL:MAKE-MEMORY-STORE.

A board has one store: a second one is a SPACE-STORE-ERROR. Make it again after
the space was closed. The operator rules let WRITER write member.<writer>/*."
  (let* ((board (%open-board space))
         (store (make-instance 'space-store :space space :board board :writer writer
                                            :clock clock :lease lease)))
    (bt2:with-lock-held (*board-stores-lock*)
      (when (gethash board *board-stores*)
        (error 'space-store-error :space space :message "they have a store already."))
      (progn (space:keep-record-names space (%records-namespace writer))
        (collab:load-records store (%kept-rows board writer)))
      (setf (gethash board *board-stores*) store))))

(defun import-collab-records (space records &key (writer "collab"))
  "Put RECORDS into SPACE as the records of its SPACE-STORE, which is made after
this. RECORDS: another COLLAB-PROTOCOL store, or what STORE-RECORDS gave for it.
Cursors, task ids and read marks are kept. Returns the number of records.

Once, into a space without records (else a SPACE-STORE-ERROR), and as one update
of the board: all of them are there, or none."
  (let ((board (%open-board space))
        (rows (if (typep records 'collab:collab-store)
                  (collab:store-records records)
                  records)))
    ;; refuses what a store could not start with
    (collab:load-records (collab:make-memory-store) rows)
    (bt2:with-lock-held (*board-stores-lock*)
      (when (or (gethash board *board-stores*) (%kept-rows board writer))
        (error 'space-store-error
               :space space
               :message "there are some already; an import goes into a space without any."))
      (when rows
        (progn (space:keep-record-names space (%records-namespace writer))
          (%write-rows space board writer rows))))
    (length rows)))
