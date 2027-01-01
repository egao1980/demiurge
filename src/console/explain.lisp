(in-package #:demiurge/console)

;;; "How" and "why", in MYCIN's sense (docs/SPACES.md, section 11), answered from the
;;; justifications on the board: no model is asked. How: what an entry was made from, down
;;; to what somebody entered. Why: what it is for, up to what rests on it.

(defstruct (line (:constructor make-line (depth before &optional entry after)))
  "A line of an explanation. ENTRY names an entry, which is shown as an object to click."
  depth before entry after)

(defparameter *deepest* 12 "An explanation goes no deeper.")

(defun origin-word (origin)
  (ecase origin
    (:entered "entered") (:computed "computed") (:derived "derived") (:asserted "asserted")
    ((nil) "by the space")))

(defun origin-text (why)
  "Who made the entry with the justification WHY."
  (format nil "~a~@[ by ~a~]~:[~;, an assumption~]"
          (origin-word (getf why :origin)) (getf why :author) (getf why :assumption)))

(defun all-readable-p (space member references)
  (loop for reference in references
        always (readable-p space member (getf reference :entry))))

(defun how-lines (space member name &key (depth 0) (relation "") (current t) path)
  "Why the entry NAME holds what it holds: who made it, and the same for what it rests on."
  (unless (readable-p space member name)
    (return-from how-lines (list (make-line depth (format nil "~aan entry you may not read"
                                                          relation)))))
  (let ((why (space:entry-justification space name)))
    (append
     (list (make-line depth relation name
                      (format nil ": ~:[it is not there~;~:*~a~]~:[, changed since~;~]"
                              (and why (origin-text why)) current)))
     (cond
       ((null why) '())
       ((member name path :test #'string=) (list (make-line (1+ depth) "as above")))
       ((>= depth *deepest*) (list (make-line (1+ depth) "and so on")))
       (t
        (flet ((below (references relation)
                 (loop for reference in references
                       append (how-lines space member (getf reference :entry)
                                         :depth (1+ depth) :relation relation
                                         :current (getf reference :current)
                                         :path (cons name path)))))
          (append
           ;; a proof spells out the facts of what it was made from
           (when (all-readable-p space member (getf why :from))
             (loop for (nil fact nil rules nil facts) in (getf why :because)
                   collect (make-line (1+ depth)
                                      (format nil "~{~a~^ ~}, by the rule~p ~{~a~^, ~}"
                                              fact (length rules) rules))
                   append (loop for from in facts
                                collect (make-line (+ 2 depth)
                                                   (format nil "because ~{~a~^ ~}" from)))))
           (when (getf why :impasse)
             (list (make-line (1+ depth) (format nil "the answer to ~a" (getf why :impasse)))))
           (loop for check in (getf why :checks)
                 collect (make-line (1+ depth)
                                    (format nil "accepted by the checker ~a"
                                            (getf check :checker)))
                 append (loop for reference in (getf check :from)
                              append (how-lines space member (getf reference :entry)
                                                :depth (+ 2 depth) :relation "which read "
                                                :current (getf reference :current)
                                                :path (cons name path))))
           (below (getf why :from)
                  (if (eq :derived (getf why :origin)) "derived from " "computed from "))
           (below (getf why :support) "supported by "))))))))

(defun goal-p (space member name)
  "Does the control board, as MEMBER may read it, say the space wants NAME?"
  (and (readable-p space member "space/control/goal")
       (let ((goals (space:space-read space member :space/control/goal)))
         (and (listp goals) (member name goals :test #'equalp)))))

(defun resting-lines (space member name depth path)
  (loop for dependent in (space:entry-dependents space name)
        when (readable-p space member dependent)
          collect (make-line depth "" dependent
                             (format nil " rests on it: ~a"
                                     (origin-text (space:entry-justification space dependent))))
          and unless (or (member dependent path :test #'string=) (>= depth *deepest*))
                append (resting-lines space member dependent (1+ depth)
                                      (cons dependent path))))

(defun why-lines (space member manifest name)
  "What the entry NAME is for: who waits for it and what rests on it."
  (let ((lines
          (append
           (when (goal-p space member name)
             (list (make-line 1 "the space wants it: it is in " "space/control/goal")))
           (loop for impasse in (space:space-impasses space :state :open)
                 when (and (member name (getf impasse :about) :test #'equal)
                           (readable-p space member (getf impasse :entry)))
                   collect (make-line 1 (format nil "impasse ~d is about it: ~a"
                                                (getf impasse :id) (getf impasse :text))))
           (loop for expert in (visible-experts space manifest)
                 when (member name (space:expert-entry-watch expert)
                              :key #'section-name :test #'string=)
                   collect (make-line 1 (format nil "the expert ~a watches it"
                                                (space:expert-entry-name expert))))
           (resting-lines space member name 1 (list name)))))
    (cons (make-line 0 "" name " is there for")
          (or lines (list (make-line 1 "nothing: no expert watches it and nothing rests on it"))))))

(defun ran-lines (space member expert)
  "Why EXPERT ran when it did the last time."
  (let ((choice (and (readable-p space member "space/control/choice")
                     (space:why-ran space expert))))
    (if (null choice)
        (list (make-line 0 (format nil "No choice of ~a is recorded for you to read." expert)))
        (append
         (list (make-line 0 (format nil "~a ran because of ~a" (getf choice :expert)
                                    (getf choice :section))))
         (loop for other in (getf choice :over)
               collect (make-line 1 (format nil "before ~a" other)))
         (loop for other in (getf choice :tied)
               collect (make-line 1 (format nil "as good as ~a, and it waited longer" other)))
         (when (getf choice :by)
           (list (make-line 1 (format nil "decided by ~{~a~^, ~}" (getf choice :by)))))
         (loop for reference in (getf choice :from)
               append (how-lines space member (getf reference :entry)
                                 :depth 1 :relation "as said in "
                                 :current (getf reference :current)))))))

(defun explain (space member manifest detail)
  "The lines of DETAIL, (KIND NAME)."
  (destructuring-bind (kind name) detail
    (ecase kind
      (:show (and (readable-p space member name) '()))
      (:how (how-lines space member name))
      (:why (if (readable-p space member name)
                (why-lines space member manifest name)
                (list (make-line 0 "An entry you may not read."))))
      (:ran (ran-lines space member name))
      ;; all of it is in the snapshot
      (:lesson '()))))
