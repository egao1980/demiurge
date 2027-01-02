(in-package #:demiurge/space)

;;; Experts of kind function (docs/SPACE-S5A.md): a registered Lisp function of
;;; the watched sections keeps one section current, like a formula in a
;;; spreadsheet.

(defclass function-ks (blackboard-protocol:knowledge-source)
  ((function :initarg :function :reader function-ks-function)
   (watch :initarg :watch :reader function-ks-watch)
   (result-key :initarg :result-key :reader function-ks-result-key))
  (:documentation "A knowledge source that calls the function registered under a
name (REGISTER-EXPERT-FUNCTION) with the values of its watched sections and
writes the result to its result key."))

(defun make-function-ks (&key name function watch (result-key :result)
                           (priority 0) (version "0.1.0"))
  "A FUNCTION-KS. FUNCTION is the name it is registered under, a string."
  (check-type function string)
  (make-instance 'function-ks :name name :function function :watch watch
                              :result-key result-key
                              :priority priority :version version))

(defun %inputs (ks board)
  "The values of the watched sections of KS on BOARD, all read at one moment.
Second value: are they all there? Third: references to them, (ENTRY EVENT). Fourth: what a
result is made from now (%COMPUTED-MARK), NIL for a KS that can call nothing."
  (let ((watch (function-ks-watch ks))
        (by (%made-by ks)))
    (blackboard-protocol:update-sections
     board
     (lambda (sections)
       (if (every (lambda (key) (blackboard-protocol:section-bound-p sections key))
                  watch)
           (values (mapcar (lambda (key) (blackboard-protocol:read-section sections key))
                           watch)
                   t
                   (mapcar (lambda (key)
                             (list (%lower key)
                                   (values (blackboard-journal:section-last-event
                                            board key))))
                           watch)
                   (and by (%computed-mark by board sections watch)))
           (values '() nil '() nil))))))

(defun %compute (ks inputs)
  (let ((function (find-expert-function (function-ks-function ks))))
    (unless function
      (error 'unknown-expert-function :name (function-ks-function ks)))
    (values (apply function inputs))))

(defmethod blackboard-protocol:ks-execute ((ks function-ks) board)
  (multiple-value-bind (inputs present) (%inputs ks board)
    ;; an input may be gone again by the time the activation runs
    (when present
      (blackboard-protocol:write-section board (function-ks-result-key ks)
                                         (%compute ks inputs)))))

;;; The knowledge source of an [[expert]]: its result is a derived section, so
;;; it never stays behind its inputs. Activations on the root board run one at
;;; a time, and every change of an input is followed by an activation.

(defclass %derived-ks (function-ks)
  ((space :initarg :space :reader %derived-ks-space)))

(defmethod %made-by ((ks %derived-ks))
  (multiple-value-bind (function version effects)
      (find-expert-function (function-ks-function ks))
    (declare (ignore function))
    (unless (equal '(:pure) effects)
      (%value-hash (list :function (function-ks-function ks) version
                         (mapcar #'%lower (function-ks-watch ks)))))))

(defun %derive (ks board)
  "Bring the derived section of KS up to date. It is removed when an input is
missing and when the function or the write of its value fails: a derived
section never holds a value its inputs do not give. An EQUAL value is not
written again, so what is derived from it does not run; it is justified by the
inputs that gave it now. A function that may call something does not run when
the section has its value for these inputs."
  (let* ((key (function-ks-result-key ks))
         (name (%lower key))
         (space (%derived-ks-space ks))
         (author (blackboard-protocol:ks-name ks)))
    (flet ((withdraw ()
             (when (blackboard-protocol:section-bound-p board key)
               (blackboard-protocol:remove-section board key))))
      (multiple-value-bind (inputs present references mark) (%inputs ks board)
        (let ((computed (and mark (%computed-from space (list key) mark))))
          (cond
            ((not present)
             (withdraw))
            (computed
             (when (eq :values computed)
               (%note-computed space (list key) mark)))
            (t
             (let ((derived nil)
                   (grounds (list* :from references (and mark (list :computed mark)))))
               (unwind-protect
                    (let ((value (%call-in-run space author mark
                                               (lambda () (%compute ks inputs)))))
                      (if (and (blackboard-protocol:section-bound-p board key)
                               (equal value (blackboard-protocol:read-section board key)))
                          (%justify space name author grounds)
                          (let ((*grounds* (cons name grounds)))
                            (blackboard-protocol:write-section board key value)))
                      (setf derived t))
                 (unless derived
                   ;; an expert the policy does not let write may not remove
                   ;; either; the refusal of its write is on its way out
                   (handler-case (withdraw)
                     (space-forbidden () nil))))))))))))

(defmethod blackboard-protocol:ks-execute ((ks %derived-ks) board)
  (call-with-space-expert (%derived-ks-space ks) (blackboard-protocol:ks-name ks)
                          (lambda () (%derive ks board))))

(defun %enqueue-derivation (ks board &optional triggered-key)
  (blackboard-protocol:enqueue-ksar
   board
   (blackboard-protocol:make-ksar
    :watcher-id (blackboard-protocol:ks-name ks)
    :blackboard board
    :triggered-key triggered-key
    :priority (blackboard-protocol:ks-priority ks)
    :handler (lambda (board ksar)
               (declare (ignore ksar))
               (blackboard-protocol:ks-execute ks board)))))

(defun %note-removals (ks board watch)
  "Activate KS when a section of WATCH is removed from BOARD; a watcher fires for
writes only. The interceptor runs before the change is committed, with the
board's lock held: the activation reads the board after it."
  (blackboard-protocol:add-section-write-interceptor
   board ks
   (lambda (written changes)
     (let ((removal (and (eq written board)
                         (find-if (lambda (change)
                                    (and (eq :remove (blackboard-protocol:section-change-kind
                                                      change))
                                         (member (blackboard-protocol:section-change-key change)
                                                 watch)))
                                  changes))))
       (when removal
         (%enqueue-derivation ks board
                              (blackboard-protocol:section-change-key removal)))))))

(defmethod start-expert (space expert (kind (eql :function)))
  (let ((board (space-board space))
        (ks (make-instance '%derived-ks :space space
                                        :name (expert-entry-name expert)
                                        :function (expert-entry-function expert)
                                        :watch (expert-entry-watch expert)
                                        :result-key (expert-entry-section expert))))
    (blackboard-protocol:register-ks board ks :requires (function-ks-watch ks))
    (%note-removals ks board (function-ks-watch ks))
    expert))

(defmethod stop-expert (space expert (kind (eql :function)))
  (let* ((board (space-board space))
         (ks (blackboard-protocol:get-ks board (expert-entry-name expert))))
    (when ks
      (blackboard-protocol:unregister-ks board (blackboard-protocol:ks-name ks))
      (blackboard-protocol:remove-section-write-interceptor board ks))
    expert))

(defun %recompute-derived (space)
  "Activate the started experts of SPACE that have something to derive or to
withdraw. Opening replays sections and not activations, and a derived section
may be behind: the space was closed before its expert ran, or its function or
its rules are others now. One that waits already, as in a draft that was just given its
sections, is not activated again, nor is one that may call something and has its result
for what is there (%SETTLED-P): it would call again."
  (let* ((board (space-board space))
         (waiting (loop for ksar in (blackboard-protocol:agenda-contents board)
                        collect (%watcher-expert space ksar))))
    (flet ((bound-p (key)
             (blackboard-protocol:section-bound-p board key)))
      (dolist (expert (reverse (%space-started space)))
        (when (and (%derived-keys expert)
                   (not (member expert waiting))
                   (or (some #'bound-p (%derived-keys expert))
                       ;; a function needs all it watches, a rule may do with none
                       (not (eq :function (expert-entry-kind expert)))
                       (every #'bound-p (expert-entry-watch expert)))
                   (not (%settled-p space expert)))
          (%enqueue-derivation (blackboard-protocol:get-ks board (expert-entry-name expert))
                               board))))))
