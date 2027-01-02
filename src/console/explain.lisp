(in-package #:demiurge/console)

;;; "How" and "why", in MYCIN's sense (docs/SPACES.md, section 11), answered from the
;;; justifications on the board: no model is asked. How: what an entry was made from, down
;;; to what somebody entered. Why: what it is for, up to what rests on it.

(defstruct (line (:constructor %make-line (depth parts)))
  "A line of an explanation, a sentence. PARTS are strings and (:ITEM name): an item is
shown as an object, which a click shows or takes as an argument."
  depth parts)

(defun make-line (depth &rest parts)
  "A line of PARTS: strings, the objects (:ITEM name) and (:LESSON id), and lists of those,
which are spliced; NIL is left out."
  (labels ((flat (parts)
             (loop for part in parts
                   append (cond ((null part) '())
                                ((stringp part) (list part))
                                ((keywordp (first part)) (list part))
                                (t (flat part))))))
    (%make-line depth (flat parts))))

(defun item (name)
  (list :item name))

(defun part-text (part)
  (cond ((stringp part) part)
        ((eq :lesson (first part)) (format nil "suggestion ~d" (second part)))
        ((eq :request (first part)) (format nil "request ~d" (second part)))
        ((eq :draft (first part)) (format nil "draft ~d" (second part)))
        (t (second part))))

(defun line-text (line)
  "The sentence of LINE as one string."
  (format nil "~{~a~}" (mapcar #'part-text (line-parts line))))

(defparameter *deepest* 12 "An explanation goes no deeper.")

(defun origin-word (origin)
  (ecase origin
    (:entered "entered") (:computed "computed") (:derived "derived") (:asserted "asserted")
    ((nil) "by the space")))

(defun origin-phrase (origin author)
  "Where an item comes from, in a few words."
  (ecase origin
    (:entered (format nil "written by ~a" author))
    (:computed (format nil "worked out by ~a" author))
    (:derived (format nil "from the rules of ~a" author))
    (:asserted (format nil "concluded by ~a" author))
    ((nil) "kept by the space")))

(defun and-parts (parts)
  "PARTS with commas and an `and` between them."
  (loop for (part . more) on parts
        collect part
        when more collect (if (rest more) ", " " and ")))

(defun made-parts (space member why what)
  "The sentence that says who made the item with the justification WHY and from what. WHAT
names the item in it: a part, such as the string \"it\"."
  (let* ((author (getf why :author))
         (sources (and-parts
                   (remove-duplicates
                    (loop for reference in (append (getf why :from) (getf why :support))
                          for name = (getf reference :entry)
                          collect (if (readable-p space member name)
                                      (item name)
                                      "something you may not read"))
                    :test #'equal :from-end t)))
         (from (and sources (list " from " sources))))
    (list (if (getf why :draft)
              ;; its author is who accepted it: a yes is no knowledge of its own
              (list (and-parts (getf why :written-by)) " wrote " what " in a draft" from ", and "
                    author " accepted it.")
              (ecase (getf why :origin)
                (:entered (list author " wrote " what from "."))
                (:computed (if (equal what "it")
                               (list author " worked it out" from ".")
                               (list author " worked out " what from ".")))
                (:derived (list (if (equal what "it") "It" what) " follows" from
                                " by the rules of " author "."))
                (:asserted (list author " concluded " what from "."))
                ((nil) (list "The space keeps " what "."))))
          (and (getf why :assumption) " Nobody checked it."))))

(defun all-readable-p (space member references)
  (loop for reference in references
        always (readable-p space member (getf reference :entry))))

(defun how-lines (space member name &key (depth 0) (current t) path)
  "How we know what the item NAME says: who made it and from what, and the same for what
it rests on."
  (unless (readable-p space member name)
    (return-from how-lines (list (make-line depth "It rests on something you may not read."))))
  (let ((why (space:entry-justification space name)))
    (append
     (list (if why
               (make-line depth (made-parts space member why (item name))
                          (and (not current) " It changed since."))
               (make-line depth (item name) " is not there.")))
     (cond
       ((null why) '())
       ((member name path :test #'string=) (list (make-line (1+ depth) "(as above)")))
       ((>= depth *deepest*) (list (make-line (1+ depth) "(and so on)")))
       (t
        (flet ((below (references)
                 (loop for reference in references
                       append (how-lines space member (getf reference :entry)
                                         :depth (1+ depth)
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
             (list (make-line (1+ depth)
                              (format nil "It is the answer to ~a." (getf why :impasse)))))
           (loop for check in (getf why :checks)
                 collect (make-line (1+ depth)
                                    (format nil "The check ~a accepted it."
                                            (getf check :checker)))
                 append (loop for reference in (getf check :from)
                              append (how-lines space member (getf reference :entry)
                                                :depth (+ 2 depth)
                                                :current (getf reference :current)
                                                :path (cons name path))))
           (below (getf why :from))
           (below (getf why :support)))))))))

(defun goal-p (space member name)
  "Does the control board, as MEMBER may read it, say the space wants NAME?"
  (and (readable-p space member "space/control/goal")
       (let ((goals (space:space-read space member :space/control/goal)))
         (and (listp goals) (member name goals :test #'equalp)))))

(defun resting-lines (space member name depth path)
  (loop for dependent in (space:entry-dependents space name)
        when (readable-p space member dependent)
          collect (make-line depth (item dependent) " rests on it.")
          and unless (or (member dependent path :test #'string=) (>= depth *deepest*))
                append (resting-lines space member dependent (1+ depth)
                                      (cons dependent path))))

(defun why-lines (space member manifest name)
  "What the item NAME is for: who waits for it and what rests on it."
  (let ((lines
          (append
           (when (goal-p space member name)
             (list (make-line 1 "The space was asked for it, in " (item "space/control/goal")
                              ".")))
           (loop for impasse in (space:space-impasses space :state :open)
                 when (and (member name (getf impasse :about) :test #'equal)
                           (readable-p space member (getf impasse :entry)))
                   collect (make-line 1 (format nil "The space is stuck on it: ~a"
                                                (getf impasse :text))))
           (loop for expert in (visible-experts space manifest)
                 when (member name (space:expert-entry-watch expert)
                              :key #'section-name :test #'string=)
                   collect (make-line 1 (format nil "The helper ~a reads it."
                                                (space:expert-entry-name expert))))
           (resting-lines space member name 1 (list name)))))
    (if lines
        (cons (make-line 0 (item name) " is used like this:") lines)
        (list (make-line 0 "Nothing uses " (item name)
                         " yet: no helper reads it and nothing rests on it.")))))

(defun ran-lines (space member expert)
  "Why EXPERT ran when it did the last time."
  (let ((choice (and (readable-p space member "space/control/choice")
                     (space:why-ran space expert))))
    (if (null choice)
        (list (make-line 0 (format nil "Nothing is recorded for you about why ~a ran." expert)))
        (append
         (list (if (getf choice :section)
                   (make-line 0 (format nil "~a ran because " (getf choice :expert))
                              (item (getf choice :section)) " changed.")
                   (make-line 0 (format nil "~a ran." (getf choice :expert)))))
         (loop for other in (getf choice :over)
               collect (make-line 1 (format nil "It went before ~a." other)))
         (loop for other in (getf choice :tied)
               collect (make-line 1 (format nil "It was as good as ~a, and had waited longer."
                                            other)))
         (when (getf choice :by)
           (list (make-line 1 (format nil "That was decided by ~{~a~^, ~}." (getf choice :by)))))
         (loop for reference in (getf choice :from)
               append (how-lines space member (getf reference :entry)
                                 :depth 1
                                 :current (getf reference :current)))))))

(defun explain (space member manifest detail)
  "The lines of DETAIL, (KIND NAME)."
  (destructuring-bind (kind name) detail
    (ecase kind
      (:show (and (readable-p space member name) '()))
      (:how (if (readable-p space member name)
                (how-lines space member name)
                (list (make-line 0 "Something you may not read."))))
      (:why (if (readable-p space member name)
                (why-lines space member manifest name)
                (list (make-line 0 "Something you may not read."))))
      (:ran (ran-lines space member name))
      ;; all of it is in the snapshot
      ((:lesson :draft :drafts :drafted) '()))))
