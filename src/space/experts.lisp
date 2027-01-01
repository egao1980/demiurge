(in-package #:demiurge/space)

;;; The space knows an expert only through these two generic functions.
;;; KIND is the kind keyword of the entry, for EQL methods.

(defgeneric start-expert (space expert kind)
  (:documentation
   "Start EXPERT (a SPACE-EXPERT entry) on the board of SPACE. OPEN-SPACE calls
it for each entry in manifest order, inside the restart SKIP-EXPERT.")
  (:method (space expert kind)
    (error 'unknown-expert-kind :space space :kind kind :expert expert)))

(defgeneric stop-expert (space expert kind)
  (:documentation
   "Stop EXPERT. CLOSE-SPACE calls it once for each expert that was started.")
  (:method (space expert kind)
    (declare (ignore space expert kind))
    nil))
