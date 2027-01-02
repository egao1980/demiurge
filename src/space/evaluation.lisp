(in-package #:demiurge/space)

;;; What a person evaluates in the instance itself (docs/IMAGES.md, section 5). Whoever may
;;; do that can go around the gate, so what is left is the record: it is written before the
;;; form runs, and what cannot be written does not run.

(defparameter *evaluation-key* "space/evaluation")

(defun record-evaluation (space member form)
  "Write down that MEMBER (a name) is about to evaluate FORM (a string: what was typed, or
what is done instead, such as a restart) in this image. The section space/evaluation has the
last one, (:number n :who name :at universal-time :form string), and the journal has all.
Only the instance writes it, and only persons read it. Returns the number.

A closed space, or a journal that does not take it, is an error: do not evaluate then."
  (check-type form string)
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (let* ((board (%require-open space))
           (key (%section-keyword *evaluation-key*))
           (number (1+ (or (getf (blackboard-protocol:read-section board key) :number) 0))))
      (%as-instance (space)
        (blackboard-protocol:write-section
         board key (list :number number :who (%member-name member)
                         :at (get-universal-time) :form form)))
      number)))
