(in-package #:demiurge/space)

;;; Once for the same inputs (docs/SPACE-S5A.md): an expert whose function may call a tool
;;; does not run again for what it has a result of, and when it has to run again, because it
;;; failed or the process died, the calls that are in the record are answered from there.

(defgeneric %made-by (ks)
  (:documentation "A hash of what the knowledge source KS makes its result with, besides its
inputs, or NIL when it can call nothing: to work again is then only work, and is how a
change of it gets on the board.")
  (:method (ks)
    (declare (ignore ks))
    nil))

;;; What the result was made from: a plist in the metadata of its event, under :COMPUTED

(defun %hidden-p (value)
  "May the journal have hidden something of VALUE? Two values with other secrets are the same
after a reopen."
  (let ((text (section-value-text value)))
    (or (search ":SECRET-REF" text) (search "[REDACTED]" text))))

(defun %computed-mark (by board sections keys)
  "What a result is made from that is worked out now from the sections KEYS of BOARD, of which
SECTIONS is an update: :BY of %MADE-BY, :AT the numbers of their last events, 0 for one that
is not there, and :OF the hash of what they hold, NIL when a secret of it is hidden."
  (let ((inputs (loop for name in (sort (mapcar #'%lower keys) #'string<)
                      for key = (%section-keyword name)
                      for bound = (blackboard-protocol:section-bound-p sections key)
                      collect (list name
                                    (and bound (blackboard-protocol:read-section sections key))
                                    (if bound
                                        (values (blackboard-journal:section-last-event board key))
                                        0)))))
    (list :by by
          :at (mapcar #'third inputs)
          :of (and (notany #'%hidden-p (mapcar #'second inputs))
                   (%inputs-value-hash inputs)))))

(defun %computed-from (space keys mark)
  "Do the sections KEYS of SPACE, those that one expert keeps, hold what it made from MARK
(%COMPUTED-MARK)? :EVENTS when nothing was written since, :VALUES when what was written since
is the same again, NIL when they do not or when it is not known."
  (loop for key in keys
        for made = (and (blackboard-protocol:section-bound-p (%require-open space) key)
                        (getf (%entry-metadata space (%lower key)) :computed))
        when (and made (equal (getf made :by) (getf mark :by)))
          do (cond ((equal (getf made :at) (getf mark :at))
                    (return :events))
                   ((and (getf mark :of) (equal (getf made :of) (getf mark :of)))
                    (return :values)))))

(defun %note-computed (space keys mark)
  "The sections KEYS of SPACE that are there hold what is made from MARK: they rest on their
inputs as these are now."
  (dolist (key keys)
    (when (blackboard-protocol:section-bound-p (%require-open space) key)
      (let ((metadata (copy-list (%entry-metadata space (%lower key)))))
        (setf (getf metadata :computed) mark)
        (when (getf metadata :from)
          (setf (getf metadata :from)
                (loop for (name) in (getf metadata :from)
                      collect (list name (%current-event space name)))))
        (blackboard-journal:annotate-section (%space-board space) key metadata)))))

(defun %made-before-p (space expert keys)
  "Do the sections KEYS of EXPERT have a result of a version of demiurge that did not write
:COMPUTED, and was nothing that it was made from written since, as far as that is known? A
result that does not say what it was made from counts: what may be a call too many is not
made. What a draft was given is not such a result; its experts call nothing there."
  (loop for key in keys
        for (metadata event) = (and (blackboard-protocol:section-bound-p (%space-board space) key)
                                    (multiple-value-list (%entry-metadata space (%lower key))))
        for from = (getf metadata :from)
        thereis (and (blackboard-protocol:section-bound-p (%space-board space) key)
                     (not (getf metadata :computed))
                     (if from
                         (and (loop for (name read) in from
                                    always (eql read (%current-event space name)))
                              (loop for watched in (expert-entry-watch expert)
                                    for name = (%lower watched)
                                    always (or (assoc name from :test #'string=)
                                               (not (blackboard-protocol:section-bound-p
                                                     (%space-board space) watched))
                                               (<= (or (%current-event space name) 0)
                                                   (or event 0)))))
                         (or (null (draft-parent space)) (getf metadata :author))))))

(defun %settled-p (space expert)
  "The space is being opened: has EXPERT, which may call something, its result for the inputs
that are there? One of an older version is marked as such, so that it is known from now on."
  (let* ((board (%space-board space))
         (by (%made-by (blackboard-protocol:get-ks board (expert-entry-name expert))))
         (keys (%derived-keys expert)))
    (and by
         (let ((mark (blackboard-protocol:update-sections
                      board (lambda (sections)
                              (%computed-mark by board sections (expert-entry-watch expert))))))
           ;; with :VALUES it is activated, makes no call, and says what it rests on now
           (or (eq :events (%computed-from space keys mark))
               (when (%made-before-p space expert keys)
                 (%note-computed space keys mark)
                 t))))))

;;; The calls of one run

(defclass %expert-run ()
  ((space :initarg :space :reader %run-space)
   (expert :initarg :expert :reader %run-expert)
   (inputs :initarg :inputs :reader %run-inputs
           :documentation "The numbers of the events that wrote its inputs: (:AT of %COMPUTED-MARK).")
   (counts :initform (make-hash-table :test 'equal) :reader %run-counts
           :documentation "Call -> how many such calls it has made."))
  (:documentation "An expert at work for its inputs, on the thread that runs it."))

(defvar *expert-run* nil
  "The %EXPERT-RUN of this thread, or NIL.")

(defun %call-in-run (space expert mark function)
  "Call FUNCTION, in which EXPERT works for the inputs of MARK, or of NIL for one that can call
nothing. When the event of an input is not known, nothing tells this run from another."
  (let ((*expert-run* (and mark (notany #'null (getf mark :at))
                           (make-instance '%expert-run :space space :expert expert
                                                       :inputs (getf mark :at)))))
    (funcall function)))

(defun %run-call-id (call)
  "The same text for CALL, a list, each time this thread's run comes to it for the same
inputs; another one when it has made the same call already."
  (%value-hash (list (space-name (%run-space *expert-run*)) (%run-expert *expert-run*)
                     (%run-inputs *expert-run*)
                     (gethash call (%run-counts *expert-run*) 0)
                     call)))

(defun %count-call (call)
  (incf (gethash call (%run-counts *expert-run*) 0)))
