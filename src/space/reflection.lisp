(in-package #:demiurge/space)

;;; Experts of kind reflection (docs/SPACE-S9.md): what the journal has of the watched
;;; sections, condensed into one section by a model or a function. The summary names the
;;; versions it was made from, and goes when one of these sections goes.

(defparameter *reflection-budget* 20000
  "The characters a reflection expert reads at most when its entry does not say.")

(defgeneric condense-entries (by space expert entries previous)
  (:documentation "A text that condenses ENTRIES for the reflection expert EXPERT (its
manifest entry) of SPACE. BY says how: :FUNCTION, when the entry has that key, or
:BUNDLE. ENTRIES are versions of sections, oldest first, each a plist :ENTRY (the name)
:EVENT :AUTHOR :ORIGIN :VALUE; the value of a turn in the chronicle is a text. PREVIOUS
is the last summary when it was made from versions that are not among ENTRIES any more,
or NIL. Runs with no lock held, as EXPERT. A failure is a condition.")
  (:method ((by (eql :function)) space expert entries previous)
    (declare (ignore space))
    (let ((function (find-expert-function (expert-entry-function expert))))
      (unless function
        (error 'unknown-expert-function :name (expert-entry-function expert)))
      (values (funcall function entries previous)))))

(defclass %reflection-ks (blackboard-protocol:knowledge-source)
  ((space :initarg :space :reader %reflection-ks-space)
   (expert :initarg :expert :reader %reflection-ks-expert)
   (waited :initform 0 :accessor %reflection-ks-waited
           :documentation "The newest event when there was last not enough to read.")))

;;; What there is to read

(defun %live-entries (board sections watch)
  "The sections WATCH covers that are in SECTIONS, an update of BOARD, each as
(KEY EVENT SINCE). memory/chronicle covers the turns below it that are to be told. A
section with no event, from a journal before there were numbers, is left out until it is
written again."
  (flet ((row (key)
           (multiple-value-bind (event metadata kind since)
               (blackboard-journal:section-last-event board key)
             (declare (ignore metadata kind))
             (and event (list (list key event since))))))
    (append (loop for key in watch
                  when (blackboard-protocol:section-bound-p sections key)
                    append (row key))
            (and (member *chronicle-key* watch)
                 (loop for key in (blackboard-protocol:list-sections sections)
                       when (and (%chronicle-owner (%lower key))
                                 (%told-record-p
                                  (blackboard-protocol:read-section sections key)))
                         append (row key))))))

(defun %grounded-p (references live)
  "Is each section in REFERENCES, (ENTRY EVENT . MORE), among the entries LIVE, and was it
not removed since that event?"
  (loop for (entry event) in references
        for since = (third (find (%section-keyword entry) live :key #'first))
        always (and since (<= since event))))

(defun %require-readable (space expert live)
  "The expert may read all of LIVE, or this signals."
  (dolist (name (remove-duplicates
                 (loop for (key) in live
                       for owner = (%chronicle-owner (%lower key))
                       collect (if owner (%chronicle-place owner) (%lower key)))
                 :test #'string=))
    (require-space-permission space (expert-entry-name expert) :read name)))

(defun %versions (board live)
  "The versions of the sections LIVE that the journal has, oldest first. Those before a
section was removed are not its versions."
  (loop for change in (blackboard-journal:section-changes board :keys (mapcar #'first live))
        for (nil last since) = (assoc (getf change :key) live)
        for value = (getf change :value)
        when (and (eq :write (getf change :kind))
                  (<= (or since last) (getf change :event) last))
          collect (let ((name (%lower (getf change :key)))
                        (metadata (getf change :metadata)))
                    (list :entry name :event (getf change :event)
                          :author (getf metadata :author) :origin (getf metadata :origin)
                          :value (if (%chronicle-owner name)
                                     (format nil "~(~a~): ~a" (getf value :role)
                                             (getf value :text))
                                     value)))))

(defun %newest-within (versions budget)
  "The newest of VERSIONS that have no more than BUDGET characters together."
  (let ((kept '()))
    (dolist (version (reverse versions) kept)
      (decf budget (length (section-value-text (getf version :value))))
      (when (minusp budget)
        (return kept))
      (push version kept))))

;;; What a summary rests on: (ENTRY EVENT), or (ENTRY EVENT FIRST VERSIONS) for a
;;; section read in several versions

(defun %missing-p (reference versions)
  "Was the last summary made from a version in REFERENCE that is not among VERSIONS?"
  (destructuring-bind (entry event &optional first (count 1)) reference
    (declare (ignore first))
    (< (count-if (lambda (version)
                   (and (string= entry (getf version :entry))
                        (<= (getf version :event) event)))
                 versions)
       count)))

(defun %reflection-references (live versions carried)
  "The references of a summary made from VERSIONS, and from the last summary, which has
the references CARRIED, NIL when it was not used."
  (loop for (key) in live
        for name = (%lower key)
        for (nil last first count) = (find name carried :key #'first :test #'string=)
        for events = (loop for version in versions
                           when (and (string= name (getf version :entry))
                                     (or (null last) (< last (getf version :event))))
                             collect (getf version :event))
        for total = (+ (if last (or count 1) 0) (length events))
        for newest = (or (first (last events)) last)
        when newest
          collect (if (= 1 total)
                      (list name newest)
                      (list name newest (or first last (first events)) total))))

;;; The summary

(defun %write-summary (space expert text references)
  "Write TEXT unless something in REFERENCES is gone meanwhile; then what took it away has
activated the expert again."
  (let* ((board (%space-board space))
         (key (expert-entry-section expert))
         (name (%lower key))
         (author (expert-entry-name expert))
         (grounds (list :from references)))
    (flet ((holds (sections)
             (%grounded-p references
                          (%live-entries board sections (expert-entry-watch expert)))))
      (cond ((section-checkers (find-section space key))
             (%propose space author key text :merge nil :grounds grounds :holds #'holds))
            ((equal text (blackboard-protocol:read-section board key))
             (%justify space name author grounds))
            (t
             (let ((*grounds* (cons name grounds)))
               (blackboard-protocol:update-sections
                board (lambda (sections)
                        (when (holds sections)
                          (blackboard-protocol:write-section sections key text))))))))))

(defun %reflect (ks space expert)
  "Bring the summary of EXPERT up to date, when enough is new."
  (let* ((board (%space-board space))
         (key (expert-entry-section expert))
         (bound (blackboard-protocol:section-bound-p board key))
         (references (and bound (getf (%entry-metadata space (%lower key)) :from)))
         (live (blackboard-protocol:update-sections
                board (lambda (sections)
                        (%live-entries board sections (expert-entry-watch expert)))))
         (newest (reduce #'max live :key #'second :initial-value 0))
         (withdrawn (and bound (not (%grounded-p references live))))
         ;; events are in order: what came after the newest it read is new
         ;; a draft was given the summary with what it was made from, and not which versions
         (given (and bound (draft-parent space) (null references)
                     (%current-event space (%lower key))))
         ;; events are in order: what came after the newest it read is new
         (seen (if withdrawn 0 (reduce #'max references :key #'second :initial-value (or given 0)))))
    (flet ((fail (reason)
             (error 'reflection-failed :space space :expert (expert-entry-name expert)
                                       :reason reason)))
      (when withdrawn
        (blackboard-protocol:remove-section board key)
        (setf references '()))
      ;; each write activates it: the journal is read only when there is more than the
      ;; last time
      (when (and (< seen newest)
                 (or withdrawn (< (%reflection-ks-waited ks) newest)))
        (%require-readable space expert live)
        (let* ((all (%versions board live))
               (new (count-if (lambda (version) (< seen (getf version :event))) all)))
          (if (or withdrawn (<= (or (expert-entry-every expert) 1) new))
              (let* ((versions (or (%newest-within all (or (expert-entry-budget expert)
                                                           *reflection-budget*))
                                   (fail "the newest entry alone is over the budget")))
                     (carried (and (some (lambda (reference) (%missing-p reference versions))
                                         references)
                                   references))
                     (text (condense-entries
                            (%condenser expert) space expert versions
                            (and carried (blackboard-protocol:read-section board key)))))
                (unless (and (stringp text)
                             (string/= "" (string-trim '(#\Space #\Newline #\Tab) text)))
                  (fail "what came back is not a text"))
                (%write-summary space expert text
                                (%reflection-references live versions carried)))
              (setf (%reflection-ks-waited ks) newest)))))))

(defmethod blackboard-protocol:ks-execute ((ks %reflection-ks) board)
  (declare (ignore board))
  (let ((space (%reflection-ks-space ks))
        (expert (%reflection-ks-expert ks)))
    (call-with-space-expert space (expert-entry-name expert)
                            (lambda () (%reflect ks space expert)))))

;;; Start and stop

(defun %condenser (expert)
  (if (expert-entry-function expert) :function :bundle))

(defun %turns-interceptor (expert)
  (list :turns (expert-entry-name expert)))

(defmethod start-expert (space expert (kind (eql :reflection)))
  (let ((by (%condenser expert))
        (board (space-board space))
        (ks (make-instance '%reflection-ks :name (expert-entry-name expert)
                                           :space space :expert expert)))
    (unless (compute-applicable-methods #'condense-entries (list by space expert '() nil))
      (error 'unknown-expert-kind :space space :kind by :expert expert))
    (%start-deriver space expert ks)
    (when (member *chronicle-key* (expert-entry-watch expert))
      ;; the turns are sections nobody can name to a watcher. As in %NOTE-REMOVALS the
      ;; activation reads the board after the change
      (blackboard-protocol:add-section-write-interceptor
       board (%turns-interceptor expert)
       (lambda (written changes)
         (let ((turn (and (eq written board)
                          (find-if (lambda (change) (%chronicle-owner (%change-name change)))
                                   changes))))
           (when turn
             (%enqueue-derivation ks board
                                  (blackboard-protocol:section-change-key turn)))))))
    expert))

(defmethod stop-expert (space expert (kind (eql :reflection)))
  (%stop-deriver space expert)
  (blackboard-protocol:remove-section-write-interceptor (space-board space)
                                                        (%turns-interceptor expert)))

;;; The manifest

(defun %check-reflection-experts (experts sections path)
  (dolist (expert experts)
    (let ((name (expert-entry-name expert))
          (key (expert-entry-section expert))
          (function (expert-entry-function expert))
          (every (expert-entry-every expert))
          (budget (expert-entry-budget expert)))
      (cond
        ((not (eq :reflection (expert-entry-kind expert)))
         (when every
           (%manifest-error path "expert ~s: the key ~s is for experts of kind ~s"
                            name "every" "reflection")))
        (t
         (%need-key path expert (expert-entry-watch expert) "watch")
         (%need-key path expert key "section")
         (when (expert-entry-rules expert)
           (%manifest-error path "expert ~s: the key ~s is not for experts of kind ~s"
                            name "rules" "reflection"))
         (when (eq (null function) (null (expert-entry-bundle expert)))
           (%manifest-error path "expert ~s needs one of the keys ~s and ~s"
                            name "function" "bundle"))
         (when (and function (null (find-expert-function function)))
           (%manifest-error path "expert ~s: no function is registered as ~s" name function))
         (loop for (what value) in (list (list "every" every) (list "budget" budget))
               when (and value (not (plusp value)))
                 do (%manifest-error path "expert ~s: ~s is not positive" name what))
         (let ((section (find key sections :key #'section-key)))
           (cond ((null section)
                  (%manifest-error path "expert ~s keeps the section ~s, which has no [[section]] entry"
                                   name (%lower key)))
                 ((string/= "overwrite" (section-merge section))
                  (%manifest-error path "section ~s is kept by the expert ~s and cannot have the merge rule ~s"
                                   (%lower key) name (section-merge section))))))))))
