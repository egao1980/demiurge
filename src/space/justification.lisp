(in-package #:demiurge/space)

;;; Where an entry comes from and what it rests on (docs/SPACE-S5B.md). An
;;; entry is what a section holds. All of this is the metadata of the journal
;;; event that wrote the section: a plist
;;;   :author NAME :origin ORIGIN :from REFERENCES :support REFERENCES
;;; with references (ENTRY EVENT), the name of a section and the number of its
;;; event. blackboard-journal keeps it, through close, open and snapshots.

(defgeneric expert-kind-origin (kind)
  (:documentation "The origin of what an expert of KIND writes: :DERIVED (by
rules, or by a solver from the rules of a problem), :COMPUTED (by a function) or
:ASSERTED (by a model). A kind with no method asserts: nothing vouches for what
it writes.")
  (:method (kind)
    (declare (ignore kind))
    :asserted)
  (:method ((kind (eql :function)))
    :computed)
  (:method ((kind (eql :rules)))
    :derived)
  (:method ((kind (eql :constraints)))
    :derived)
  (:method ((kind (eql :optimize)))
    :derived))

(defun %member-origin (space name)
  "The origin of what the member NAME of SPACE writes; NIL for a name the
manifest does not have."
  (let ((member (find-member space name)))
    (when member
      (case (member-kind member)
        (:person :entered)
        (:expert (expert-kind-origin
                  (expert-entry-kind (find name (space-experts space)
                                           :key #'expert-entry-name
                                           :test #'string=))))
        (t :asserted)))))

(defvar *grounds* nil
  "(SECTION-NAME . PLIST): what the write of that section by this thread rests
on, :FROM or :SUPPORT. It counts for that section alone, so a write made on the
way does not get it. With T as the name it counts for the whole update.")

(defun %metadata (space name grounds)
  "The metadata of a write of the member NAME that rests on GROUNDS, a plist."
  (list* :author name :origin (%member-origin space name) grounds))

(defun %noted-base (written name)
  "The reference (NAME EVENT) noted when the workspace board WRITTEN first changed the
section NAME, or NIL."
  (assoc name (getf (nth-value 1 (blackboard-journal:section-last-event
                                  written (%section-keyword name)))
                    :base)
         :test #'string=))

(defun %write-base (space written changes)
  "What the sections of CHANGES had on the board of SPACE when the workspace board WRITTEN
first changed them, as references (NAME EVENT). NIL for a write to the board of SPACE."
  (unless (eq written (%space-board space))
    (loop for change in changes
          for name = (%change-name change)
          collect (or (%noted-base written name)
                      (list name (%current-event space name))))))

(defun %write-metadata (space written changes)
  "The metadata of the event of CHANGES to the board WRITTEN, for the journal of SPACE:
who this thread writes as, and the grounds it gave. The instance's own writes have
the grounds alone. A write in a workspace has its :BASE too (%WRITE-BASE), one in a draft
what the journal hides of it (:REDACTED)."
  (let* ((member (cdr (%writer space)))
         (change (first changes))
         (base (%write-base space written changes))
         (redacted (and (draft-parent space) (%redacted-names space changes)))
         (grounds (append (and *grounds*
                               (or (eq t (car *grounds*))
                                   (and (null (rest changes))
                                        (eq :write (blackboard-protocol:section-change-kind change))
                                        (string= (car *grounds*) (%change-name change))))
                               (cdr *grounds*))
                          (and redacted (list :redacted redacted))
                          (and base (list :base base)))))
    (if member
        (let ((asked (%asked-writes space member changes)))
          (%metadata space (%member-name member)
                     (if asked (list* :asked asked grounds) grounds)))
        grounds)))

(defun %current-event (space name)
  "The number of the event that wrote or removed the section NAME last, or NIL."
  (values (blackboard-journal:section-last-event (%space-board space)
                                                 (%section-keyword name))))

(defun %justify (space name member grounds)
  "The section NAME, which did not change, rests on GROUNDS now."
  (let* ((board (%space-board space))
         (key (%section-keyword name))
         (metadata (%metadata space member grounds)))
    (unless (equal metadata
                   (nth-value 1 (blackboard-journal:section-last-event board key)))
      (blackboard-journal:annotate-section board key metadata))))

(defun %check-support (space member name support)
  "SUPPORT, a list of section keys, as references for the entry NAME that MEMBER
writes. MEMBER must be allowed to read each. One that is not on the board, and
the entry itself, is INVALID-SUPPORT; its CONTINUE restart leaves it out."
  (loop for key in support
        for entry = (%lower key)
        do (require-space-permission space member :read entry)
        if (and (string/= entry name)
                (blackboard-protocol:section-bound-p (%space-board space)
                                                     (%section-keyword entry)))
          collect (list entry (%current-event space entry))
        else
          do (cerror "Write the entry without this support." 'invalid-support
                     :space space :key name :entry entry)))

;;; Reading it back

(defparameter *authors-key* :space/authors
  "The instance's section for writers the journal does not know: an alist from
section name to the metadata of its last write. An anonymous space has no
journal of its own and keeps it. In a journal from before 0.7.0 the values are
the names of the authors, for the writes of that time.")

(defun %note-metadata-aside (space name metadata)
  "Keep METADATA for the section NAME on the board of SPACE, which has no
journal. The caller holds the lock of SPACE."
  (let ((board (%space-board space)))
    (blackboard-protocol:write-section
     board *authors-key*
     (acons name metadata
            (remove name (blackboard-protocol:read-section board *authors-key*)
                    :key #'car :test #'string=)))))

(defun %own-metadata (name metadata event)
  "What METADATA, of the event number EVENT, says about the section NAME. Sections that were
written together have what differs in :EACH, a plist with :ENTRY for each; a reference to
one of the same event is (NAME :SAME) there, its number was not known yet."
  (labels ((here (references)
             (loop for reference in references
                   collect (if (eq :same (second reference))
                               (list (first reference) event)
                               reference)))
           (numbered (field value)
             (case field
               ((:from :support) (here value))
               (:checks (loop for check in value
                              collect (loop for (key datum) on check by #'cddr
                                            collect key
                                            collect (if (eq :from key) (here datum) datum))))
               (t value))))
    (let ((own (find name (getf metadata :each)
                     :key (lambda (part) (getf part :entry)) :test #'equal)))
      (append (loop for (field value) on own by #'cddr
                    unless (eq :entry field)
                      collect field and collect (numbered field value))
              (loop for (field value) on metadata by #'cddr
                    unless (eq :each field)
                      collect field and collect value)))))

(defun %entry-metadata (space name)
  "The metadata of the last write or removal of the section NAME of SPACE, NIL
when nothing is known. Second value: the number of its event."
  (let ((board (%require-open space)))
    (multiple-value-bind (event metadata)
        (blackboard-journal:section-last-event board (%section-keyword name))
      (values (or (%own-metadata name metadata event)
                  (let ((kept (cdr (assoc name (blackboard-protocol:read-section
                                                board *authors-key*)
                                          :test #'string=))))
                    (if (stringp kept)
                        (%metadata space kept '())
                        kept)))
              event))))

(defun section-author (space key)
  "The name of the member who wrote or removed the section KEY last, or NIL."
  (values (getf (%entry-metadata space (%lower key)) :author)))

(defun %shown-references (space references)
  "REFERENCES, a list of (ENTRY EVENT) or (ENTRY EVENT FIRST VERSIONS), as
ENTRY-JUSTIFICATION shows them."
  (let ((changes (and (some #'cddr references)
                      (blackboard-journal:section-changes
                       (%space-board space)
                       :keys (loop for (entry . more) in references
                                   when (rest more)
                                     collect (%section-keyword entry))))))
    (loop for (entry then first versions) in references
          collect (list* :entry entry :event then
                         :current (and then
                                       (eql then (%current-event space entry)))
                         (and versions
                              (list :first first :versions versions
                                    :kept (count-if
                                           (lambda (change)
                                             (and (eq (%section-keyword entry)
                                                      (getf change :key))
                                                  (eq :write (getf change :kind))
                                                  (<= first (getf change :event) then)))
                                           changes)))))))

(defun %shown-checks (space checks)
  "The verdicts CHECKS as ENTRY-JUSTIFICATION shows them."
  (loop for check in checks
        collect (loop for (indicator datum) on check by #'cddr
                      collect indicator
                      collect (if (eq :from indicator)
                                  (%shown-references space datum)
                                  datum))))

(defun entry-justification (space key)
  "Why the section KEY (a keyword or a string) of SPACE holds what it holds, a
plist, or NIL when there is no such section now:

  :ENTRY       the name of the section
  :EVENT       the number of the journal event that wrote it, or NIL
  :AUTHOR      the member who wrote it, NIL for the instance's own sections
  :ORIGIN      :DERIVED by rules, :COMPUTED by a function, :ASSERTED by a
               model, :ENTERED by a person, or NIL when not known
  :ASSUMPTION  true when it is asserted and nothing checked it
  :LEVEL       the level of the declared section, or NIL
  :FROM        what it was derived or computed from
  :SUPPORT     what its author named as support
  :BECAUSE     the rules and facts of each conclusion in it
  :CHECKS      the checkers that accepted it, in the order they ran

and, only when there is one:

  :PROGRAM     the rules file an expert of kind constraints or optimize solved
  :ANSWER      what its solver said, a plist with :STATUS
  :IMPASSE     the record of the impasse it came from

:FROM and :SUPPORT are lists of (:ENTRY name :EVENT number :CURRENT boolean):
the version that was read, and whether the section still has that version.
:CHECKS is a list of (:CHECKER name :VERDICT :ACCEPTED :FROM list), with what the
checker read.

Like SECTION-AUTHOR it asks no gate: a wire that serves it does."
  (let* ((board (%require-open space))
         (name (%lower key))
         (section (find-section space name)))
    (when (blackboard-protocol:section-bound-p board (%section-keyword name))
      (multiple-value-bind (metadata event) (%entry-metadata space name)
        (let ((origin (getf metadata :origin))
              (checks (getf metadata :checks)))
          (list* :entry name
                 :event event
                 :author (getf metadata :author)
                 :origin origin
                 :assumption (and (eq :asserted origin) (null checks))
                 :level (and section (section-level section))
                 :from (%shown-references space (getf metadata :from))
                 :support (%shown-references space (getf metadata :support))
                 :because (getf metadata :because)
                 :checks (%shown-checks space checks)
                 (loop for key in '(:program :answer :impasse :draft :written-by)
                                        for value = (getf metadata key)
                                        when value
                                          append (list key value))))))))

(defun entry-origin (space key)
  "Where the entry KEY of SPACE comes from: :DERIVED, :COMPUTED, :ASSERTED or
:ENTERED; NIL for the instance's own and when there is no such section now."
  (values (getf (entry-justification space key) :origin)))

(defun %rests-on (metadata)
  "The references of an entry with METADATA: what it was made from, its support,
and what the checkers that accepted it read."
  (append (getf metadata :from)
          (getf metadata :support)
          (loop for check in (getf metadata :checks)
                append (getf check :from))))

(defun entry-dependents (space key)
  "The names of the sections of SPACE whose entry was derived or computed from
the section KEY, has it as support or was accepted by a checker that read it,
sorted. Only the direct ones, whichever version of KEY they rest on
(ENTRY-JUSTIFICATION says which)."
  (let ((name (%lower key)))
    (sort (loop for section in (blackboard-protocol:list-sections (%require-open space))
                for dependent = (%lower section)
                for metadata = (%entry-metadata space dependent)
                when (assoc name (%rests-on metadata) :test #'string=)
                  collect dependent)
          #'string<)))

;;; What lost its support

(defparameter *stale-rules*
  '((logic-protocol:rule (:stale ?entry)
                         :- (:rests ?entry ?on ?event) (not (:holds ?on ?event)))
    (logic-protocol:rule (:stale ?entry)
                         :- (:rests ?entry ?on ?event) (:stale ?on)))
  "(:RESTS entry on event): ENTRY was made from, or is supported by, what the event
EVENT wrote in ON. (:HOLDS entry event): the section has that version now.")

(defun stale-entries (space &key author)
  "The names of the sections of SPACE whose entry rests, by what it was derived
from, by its support or by what its checkers read, on an entry that was written
again or is gone, or on a stale one, sorted. Those AUTHOR (a member or a name)
wrote, when given: what it has to look at again. A derived entry is stale until
its expert has run.

Like SECTION-AUTHOR it asks no gate. An anonymous space has no events and no
stale entries."
  (let ((facts '())
        (authors '()))
    (dolist (key (blackboard-protocol:list-sections (%require-open space)))
      (let ((name (%lower key)))
        (multiple-value-bind (metadata event) (%entry-metadata space name)
          (push (cons name (getf metadata :author)) authors)
          (when event
            (push (list :holds name event) facts)
            ;; the record of a choice says what was, and is not to be written again
            (unless (or (eq :space/control/choice key) (%impasse-section-p name))
              (loop for (on then) in (%rests-on metadata)
                    when then
                      do (push (list :rests name on then) facts)))))))
    (loop with program = (logic-protocol:make-program :rules *stale-rules* :facts facts)
          for (nil name) in (logic-protocol:program-facts program :relation :stale)
          when (or (null author)
                   (equal (%member-name author) (cdr (assoc name authors :test #'string=))))
            collect name)))
