(in-package #:demiurge/console)

;;; What the console shows, as plain data: a projection of the sections of a space for one
;;; member. Everything in it has passed the gate for that member; the functions of
;;; demiurge/space that ask no gate are asked about what the member may read only.

(defstruct entry
  name
  ;; the value, and whether there is one: a declared section may be empty
  value present
  ;; see SPACE:ENTRY-JUSTIFICATION
  origin author level assumption
  ;; who wrote it in the draft it came from, which AUTHOR accepted; or NIL
  written-by
  ;; it rests on something that changed since
  stale
  ;; the expert that keeps it, or NIL
  by
  ;; of its section: the fields of a row, the presentation the manifest names, and is its
  ;; schema a text
  fields presentation text
  ;; the parts of the sentence that says who made it and from what (MADE-PARTS)
  made)

(defstruct snapshot
  "The space as a member may see it."
  name description entries control members experts approvals impasses proposals choice waiting
  scheduled errors
  ;; those of DEMIURGE/SPACE:SPACE-LESSONS the member may read, and does the space take any
  lessons takes-lessons
  ;; the open drafts the member may see, DRAFT-ROWs, and does the space take any; of those
  ;; that are on the right, (id . what DRAFT-VIEW says); and the item of a draft that is
  ;; (DRAFTED-ITEM)
  drafts takes-drafts draft-views drafted
  ;; may the member open a draft: T, or the line that says why not (OPENING-OFFER)
  opening
  ;; what waits for the member (NEED), the actions offered on each item (name . actions),
  ;; and why they are offered on the item that is shown, strings (ATTEND)
  needs offers offer-notes
  ;; what happened, HAPPENINGs, newest first
  feed
  ;; who else may do what the member was refused: see REFUSAL
  ;; what was asked, see PROJECT-SPACE, and the lines that answer it
  detail lines)

(defun section-name (key)
  (string-downcase key))

(defun value-text (value &key (right-margin 72))
  "VALUE for a person: a string as it is, anything else printed."
  (if (stringp value)
      value
      (with-standard-io-syntax
          (let ((*print-readably* nil) (*print-case* :downcase) (*print-pretty* t)
                (*print-right-margin* right-margin)
                ;; the end of a circular value
                (*print-length* 200) (*print-level* 20)
                (*package* (find-package '#:keyword)))
            (prin1-to-string value)))))

(defparameter *prompt-item* "space/assistant/prompt"
  "The section with what the assistant is told.")

(defparameter *answer-item* "space/assistant/answer"
  "What a correction of the assistant is about. No item has this name.")

(defun instance-section-p (name)
  "Is NAME a section of the instance, which is not shown among the entries? What the assistant
is told is an item like any other."
  (and (string/= name *prompt-item*)
       (or (uiop:string-prefix-p "space/" name) (uiop:string-prefix-p "approval/" name))))

(defun readable-p (space member name)
  (and (space:section-readable-p space member name) t))

(defun project-entry (space member name stale)
  (let* ((why (space:entry-justification space name))
         (value (and why (space:space-read space member name)))
         (section (space:find-section space name)))
    (make-entry :name name :value value :present (and why t)
                :origin (getf why :origin) :author (getf why :author)
                :written-by (and (getf why :draft) (getf why :written-by))
                :assumption (getf why :assumption)
                :level (and section (space:section-level section))
                :stale (and (member name stale :test #'string=) t)
                :by (space:section-derived-by space name)
                :fields (and section (space:section-fields section))
                :presentation (and section (space:section-presentation section))
                :text (and section
                           (member (space:section-schema section) '("string" "markdown")
                                   :test #'equalp)
                           t)
                :made (and why (made-parts space member why "it")))))

(defun visible-experts (space manifest)
  "The [[expert]] entries MANIFEST, which is for the member who reads, tells of."
  (remove-if-not (lambda (expert)
                   (member (space:expert-entry-name expert) (getf manifest :experts)
                           :test #'equal))
                 (space:space-experts space)))

(defun readable-names (space member manifest)
  "The names of the sections of SPACE, or of a draft, that MEMBER may read: those on the board and
those that MANIFEST, its manifest as MEMBER reads it, declares."
  (remove-if-not (lambda (name) (readable-p space member name))
                 (sort (remove-duplicates
                        (append (mapcar #'section-name (bb:list-sections (space:space-board space)))
                                (copy-list (getf manifest :sections)))
                        :test #'string=)
                       #'string<)))

(defun project-space (space member detail &optional console changed)
  "The SNAPSHOT of SPACE for MEMBER, without what happened (PROJECT adds it). DETAIL is NIL
or what to explain: (:show name), (:how name), (:why name), (:ran expert), (:lesson id),
(:draft id), (:drafts (id id)) or (:drafted (id name)). CONSOLE and CHANGED are for
DRAFT-ROWS."
  (let* ((board (space:space-board space))
         (manifest (space:space-read space member :space/manifest))
         (names (readable-names space member manifest))
         (stale (space:stale-entries space))
         (takes-drafts (and (space:find-section space "space/draft") t)))
    (flet ((project (names)
             (mapcar (lambda (name) (project-entry space member name stale)) names))
           (about-readable-p (plist)
             (readable-p space member (getf plist :entry))))
      (let ((entries (project (remove-if #'instance-section-p names)))
            (approvals (space:space-approvals space member))
            (impasses (remove-if-not #'about-readable-p (space:space-impasses space :state :open)))
            (proposals (remove-if-not #'about-readable-p (space:space-proposals space)))
            (lessons (remove-if-not #'about-readable-p (space:space-lessons space)))
            (drafts (draft-rows space member console changed)))
        (multiple-value-bind (needs offers offer-notes)
            (attend space member entries approvals impasses lessons proposals drafts
                    (and (eq :show (first detail)) (second detail)))
          (make-snapshot
           :name (space:space-name space)
           :description (space:space-description space)
           :entries entries
           :control (project (remove-if-not (lambda (name)
                                              (uiop:string-prefix-p "space/control/" name))
                                            names))
           :members (getf manifest :members)
           :experts (visible-experts space manifest)
           :approvals approvals
           :impasses impasses
           :proposals proposals
           :lessons lessons
           :takes-lessons (and (member "space/lesson" names :test #'string=) t)
           :drafts drafts
           :takes-drafts takes-drafts
           :opening
           (and takes-drafts (opening-offer space member drafts console))
           :draft-views (loop for id in (case (first detail)
                                          (:draft (rest detail))
                                          (:drafts (second detail)))
                              collect (let ((view (draft-view space member id)))
                                        (cons id
                                              (if (and view (eq :draft (first detail)))
                                                  (list* :changeable (changeable-names space member id)
                                                         view)
                                                  view))))
           :drafted (and (eq :drafted (first detail))
                         (destructuring-bind (id name) (second detail)
                           (drafted-item space member id name)))
           :needs needs :offers offers :offer-notes offer-notes
           :choice (and (readable-p space member "space/control/choice") (space:why-ran space))
           :waiting (bb:agenda-size board)
           :scheduled (bb:scheduler-running-p board)
           :errors (length (bb:blackboard-errors board))
           :detail detail
           :lines (and detail (explain space member manifest detail))))))))
