(in-package #:demiurge/console)

;;; What happened, as sentences (docs/CONSOLE-PEOPLE.md): who did what to which item and from
;;; what, read from the journal of the board and the justifications in it.

(defstruct happening
  "A change a person is told of: EVENT names it among the others (the number of its journal
event and its place in the changes read with it), its time or NIL, and the sentence."
  event time line)

(defun name-after (name prefix)
  "The part of NAME after PREFIX when that is a number, else NIL."
  (and (uiop:string-prefix-p prefix name)
       (ignore-errors (parse-integer name :start (length prefix)))))

(defun source-parts (space member metadata)
  "The parts ` from a and b` of what a change was made from; NIL for nothing."
  (let ((names (remove-duplicates
                (loop for (name) in (append (getf metadata :from) (getf metadata :support))
                      collect (if (readable-p space member name)
                                  (item name)
                                  "something you may not read"))
                :test #'equal :from-end t)))
    (and names (list " from " (and-parts names)))))

(defun says (value name space)
  "What VALUE, written to the item NAME, says, after a colon."
  (let* ((section (space:find-section space name))
         (line (value-line value :fields (and section (space:section-fields section))
                                 :presentation (and section (space:section-presentation section))
                                 :width 60)))
    (format nil ": ~a" (if (string= "" line) "nothing" line))))

(defun item-happening (space member name value metadata)
  (let ((author (getf metadata :author))
        (from (source-parts space member metadata))
        (says (says value name space)))
    (when (getf metadata :draft)
      (let ((each (find name (getf metadata :each) :key (lambda (part) (getf part :entry))
                                                   :test #'equal)))
        (return-from item-happening
          (make-line 0 (item name) " changed" says
                     (format nil " (~{~a~} wrote it in a draft, ~a accepted it)"
                             (and-parts (getf each :written-by)) author)))))
    (ecase (getf metadata :origin)
      (:entered (make-line 0 author " wrote " (item name) from says))
      (:computed (make-line 0 author " worked out " (item name) from says))
      (:derived (make-line 0 "the rules of " author " gave " (item name) from says))
      (:asserted (make-line 0 author " concluded " (item name) from says))
      ((nil) (make-line 0 (item name) " changed" says)))))

(defun approval-happening (value)
  (destructuring-bind (&key state member action resource arguments answered-by
                       &allow-other-keys)
      value
    (let ((request (request-parts action resource arguments)))
      (case state
        (:open (make-line 0 member " asked permission to " request "."))
        (:approved (make-line 0 answered-by " allowed " member " to " request "."))
        (:denied (make-line 0 answered-by " did not allow " member " to " request "."))
        (t (make-line 0 "Nobody answered " member ", who asked to " request "."))))))

(defun lesson-happening (value)
  (destructuring-bind (&key id state kind expert by decided-by note trial &allow-other-keys)
      value
    (let ((it (list :lesson id)))
      (ecase state
        (:proposed (make-line 0 by (format nil " suggested a ~(~a~) for ~a: " kind expert) it
                              "."))
        (:passed (make-line 0 (getf trial :by) " tried " it ": it passed."))
        (:failed (make-line 0 (getf trial :by) " tried " it ": it failed."))
        (:accepted (make-line 0 decided-by " put " it " in force."))
        (:rejected (make-line 0 decided-by " turned " it (format nil " down~@[: ~a~]" note)))
        (:retired (make-line 0 decided-by " withdrew " it (format nil "~@[: ~a~]" note)))))))

(defun draft-happening (id value)
  "What VALUE, the record of the draft ID, tells; NIL for VALUE: the draft went undecided."
  (destructuring-bind (&key state title by note asked-for decided-by reason &allow-other-keys) value
    (let ((it (draft-part id))
          (asked (first (last asked-for))))
      (ecase state
        (:open (if asked
                   (make-line 0 (getf asked :by) " asked for changes of " it
                              (format nil ": ~a" (getf asked :text)))
                   (make-line 0 by " opened " it (format nil ": ~a" title))))
        (:ready (make-line 0 by " says that " it (format nil " is ready: ~a" note)))
        (:accepted (make-line 0 decided-by " accepted " it (format nil ": ~a" title)))
        (:rejected (make-line 0 decided-by " turned " it (format nil " down: ~a" reason)))
        ((nil) (make-line 0 (format nil "Draft ~d was thrown away." id)))))))

(defun correction-happening (value)
  "The newest case of the corrections VALUE."
  (let ((case (first (last value))))
    (when (plist-p case)
      (make-line 0 (getf case :by) " said "
                 (let ((name (getf case :entry)))
                   ;; an answer is not on the board: there is nothing to open
                   (if (equal name *answer-item*) "an answer of the assistant" (item name)))
                 (format nil " is wrong: ~a" (getf case :reason))))))

(defun change-line (space member change)
  "The sentence for CHANGE, one of BLACKBOARD-JOURNAL:SECTION-CHANGES, or NIL: what MEMBER
may not read and the bookkeeping of the space are not told."
  (let ((name (section-name (getf change :key)))
        (value (getf change :value))
        (metadata (getf change :metadata)))
    (cond ((not (readable-p space member name)) nil)
          ((name-after name "approval/") (and (plist-p value) (approval-happening value)))
          ((name-after name "space/draft/")
           (draft-happening (name-after name "space/draft/") (and (plist-p value) value)))
          ((eq :remove (getf change :kind))
           (and (not (instance-section-p name)) (make-line 0 (item name) " was taken off.")))
          ((name-after name "space/lesson/") (and (plist-p value) (lesson-happening value)))
          ((name-after name "space/impasse/")
           (and (plist-p value) (eq :open (getf value :state))
                (eq :goal (getf value :kind))
                (make-line 0 (format nil "The space got stuck: ~a" (getf value :text)))))
          ((string= name "space/control/goal")
           (make-line 0 (getf metadata :author) " asked the space for "
                      (value-line value :width 60) "."))
          ((string= name "space/evaluation")
           (and (plist-p value)
                (make-line 0 (format nil "~a, in the instance itself: ~a" (getf value :who)
                                     (cut-at-word (getf value :form) 90)))))
          ((instance-section-p name) nil)
          ((string-equal name *rejections*) (correction-happening value))
          (t (item-happening space member name value metadata)))))

(defun happenings (space member &key (after 0))
  "What happened in SPACE after the journal event AFTER, as MEMBER may know it, oldest
first; and the number of the last event that was read. A space that is closed or keeps no
journal has none."
  (let ((last after))
    (values (loop for change in (space:space-changes space :after after)
                  for line = (change-line space member change)
                  for number from 0
                  do (setf last (max last (getf change :event)))
                  when line
                    collect (make-happening :event (format nil "~d-~d" (getf change :event) number)
                                            :time (getf change :time) :line line))
            last)))
