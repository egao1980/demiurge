(in-package #:demiurge/console)

;;; A person begins a draft, works in it, says that it is ready, or throws it away
;;; (docs/DRAFTS.md, section 20). What a draft would do, and who decides about it, is in
;;; drafts.lisp.

;;; Who may begin one

(defun opening-now (space member rows)
  "Is MEMBER offered to open a draft, when ROWS are the DRAFT-ROWs they see: T, or a LINE that says
why not."
  (let* ((decision (space:space-request space member "open" "space/draft"))
         (own (loop for row in rows
                    for shown = (draft-row-shown row)
                    when (equal member (getf shown :by)) collect (getf shown :state)))
         (rule (policy:decision-rule decision))
         (full (and rule (equal "enough-drafts" (policy:policy-rule-id rule)))))
    (multiple-value-bind (offers stops bars)
        (draft-answers (append '((:is :tab))
                               (when full '((:is :full)))
                               (when (or (not (eq :forbid (policy:decision-effect decision)))
                                         ;; opening one throws the expired ones away first
                                         (and full (member :expired own)))
                                 '((:may :open)))))
      (declare (ignore stops))
      (cond ((member :open offers) t)
            ((member :enough bars)
             (make-line 0 (format nil "You have ~d draft~:p open, and nobody may have more here. Throw one away, or wait until one is decided."
                                  (length own))))
            (t (make-line 0 (format nil "You may not open a draft here. ~:[Nobody may.~;~:*~{~a~} may.~]"
                                    (and-parts (others-who-may space "open" "space/draft")))))))))

(defun opening-offer (space member rows &optional console)
  "As OPENING-NOW. What CONSOLE, which is MEMBER's, found out of the same ROWS is not asked again
before *DRAFT-SECONDS*."
  (destructuring-bind (&optional old-rows policies (at 0) offer)
      (and console (console-draft-opening console))
    (if (and offer
             (equal rows old-rows)
             (equal policies (space:space-accepted-policies space))
             (<= 0 (- (get-universal-time) at) *draft-seconds*))
        offer
        (let* ((policies (copy-list (space:space-accepted-policies space)))
               (offer (opening-now space member rows)))
          (when console
            (setf (console-draft-opening console)
                  (list rows policies (get-universal-time) offer)))
          offer))))

;;; What one can change in it

(defun changeable-names (space member id)
  "The items MEMBER can change in the draft ID."
  (handler-case
      (when (space:draft-workable-p space member id)
        (let ((draft (space:draft-space space id)))
          (remove-if (lambda (name)
                       (or (instance-section-p name)
                           (space:section-derived-by draft name)
                           (not (may-p draft member "write" name))))
                     (readable-names draft member
                                     (space:space-read draft member :space/manifest)))))
    (space:draft-error () nil)))

(defun changeable-part (model shown)
  "The items the member can change in the draft: each opens as it is there."
  (destructuring-bind (&key changeable bars state &allow-other-keys) shown
    (unless (or (member :not-workers bars) (eq :expired state))
      (part-of-draft
       "items" "What you can change in it"
       (if changeable
           (list (line-node model (make-line 0 (names-parts changeable) ".") "names")
                 (ui:text "What you change here changes the draft, and not the space: nothing of it is true before somebody accepts the draft."
                          :key "where"))
           (list (ui:text "There is nothing in it that you may change." :key "none")))))))

(defun own-drafts (snapshot member)
  "The numbers of the drafts MEMBER opened and can still work in."
  (loop for row in (snapshot-drafts snapshot)
        for shown = (draft-row-shown row)
        when (and (equal member (getf shown :by))
                  (not (eq :expired (getf shown :state))))
          collect (draft-row-id row)))

(defun in-drafts-node (snapshot member name)
  "On the page of the item NAME of the space, for who has a draft open: where they are, and the way
to the item there. NIL for who has none."
  (let ((own (own-drafts snapshot member)))
    (and own
         (ui:stack
          (list (ui:text "This is the space: a change here is there for everybody at once." :key "where")
                (ui:stack (loop for id in own
                                repeat 4
                                collect (ui:button (format nil "In draft ~d" id) :key id
                                                   :on-click (list 'show-drafted :draft id
                                                                                 :entry name)))
                          :key "drafts" :direction :horizontal))
          :key "in-drafts" :gap :none))))

(defun draft-on-screen (model)
  "The number of the open draft that the right side is about, or NIL."
  (destructuring-bind (&optional kind about) (model-detail model)
    (let ((id (case kind (:draft about) (:drafted (first about)))))
      (and id (model-snapshot model)
           (find id (snapshot-drafts (model-snapshot model)) :key #'draft-row-id)
           id))))

;;; Why not, and the question before it is thrown away

(defun bar-line (shown why)
  "Why the member cannot say that the draft is ready, or throw it away."
  (ecase why
    (:not-workers (make-line 0 (format nil "You may not work in it, so you do not say that it is ready and do not throw it away. ~:[Nobody may.~;~:*~{~a~} may.~]"
                                       (and-parts (getf shown :workers)))))
    (:nothing-yet (make-line 0 "When you have changed something in it, you can say that it is ready."))
    (:not-whole (make-line 0 "Before that you cannot say that it is ready."))))

(defun lost-text (shown)
  "What goes when the draft is thrown away."
  (destructuring-bind (&key changes hidden intended &allow-other-keys) shown
    (let ((names (append (sort (mapcar (lambda (change) (getf change :key)) changes) #'string<)
                         (and (plusp hidden) (list (hidden-words hidden))))))
      (if (or names intended)
          (format nil "Lost with it: ~@[what it would change, ~{~a~}~]~:[~;, and ~]~@[the note of ~d call~:p that did not run~]."
                  (and-parts names) (and names intended) (and intended (length intended)))
          "Nothing was changed in it, so nothing is lost."))))

(defun close-question (shown)
  "Throw it away? The answer is for what is shown, as with Accept."
  (let ((id (getf shown :id)))
    (ui:stack
     (list (ui:heading (format nil "Throw draft ~d away?" id) :key "title" :level 3)
           (ui:text (lost-text shown) :key "lost")
           (ui:text (format nil "~a opened it. Nobody can bring it back. The space stays as it is."
                            (getf shown :by))
                    :key "gone")
           (ui:stack (list (cmd:command-button 'close-draft
                                               :key (format nil "throw-~d" (getf shown :seen))
                                               :label "Throw it away"
                                               :arguments (list :draft id
                                                                :seen (draft-state-text shown)))
                           (ui:button "Keep it" :key "keep" :on-click '(:keep-draft)))
                     :key "answers" :direction :horizontal))
     :key "close-question")))

;;; Doing. Off the UI thread; each returns what came of it, see TAKE-RESULT

(defparameter *helper-seconds* 60
  "The helpers of a draft get so long after a change in it.")

(defun work-off (space id)
  "Let the helpers of the draft ID work, as the tool `space` does: nobody else runs them there.
Returns what is to be said of it."
  (handler-case (progn (space:run-space (space:draft-space space id) :timeout *helper-seconds*)
                       "")
    (bb:scheduler-timeout () " Its helpers are still at work.")))

(defun open-a-draft (space member title detail)
  "Open a draft for TITLE. Its page comes where DETAIL is on the screen, unless the person went on
to something else meanwhile."
  (let* ((id (space:open-draft space member :title title))
         (still (work-off space id)))
    (list :moved (format nil "~a opened draft ~d.~a" member id still) detail (list :draft id))))

(defun ready-a-draft (space member id note state)
  "Say that the draft ID is ready, as STATE says it was looked at."
  (handler-case
      (progn (space:ready-draft space member id note :seen (first state))
             (format nil "~a says that draft ~d is ready." member id))
    (space:draft-changed (condition)
      (list :refused
            (format nil "Draft ~d changed since you looked at it, so it is not said to be ready. You wrote: ~a"
                    id note)
            (princ-to-string condition)))))

(defun close-a-draft (space member id state)
  "Throw the draft ID away, as STATE says it was looked at; or ask again, as more is lost now."
  (handler-case
      (progn (space:close-draft space member id :seen (first state))
             (list :moved (format nil "~a threw draft ~d away. The space is as it was." member id)
                   (list :draft id) nil))
    (space:draft-changed ()
      (list :closing
            (format nil "Draft ~d changed since you looked at it, so it is not thrown away." id)
            id))))

(defun do-draft-work (console model name &key draft title note seen)
  "OPEN-DRAFT, READY-DRAFT and CLOSE-DRAFT. MODEL is a copy already."
  (let ((space (console-space console))
        (member (acting-member console))
        (state (read-draft-state seen))
        (detail (model-detail model)))
    (flet ((deed (doing function)
             (act console model (format nil "One moment: ~a ~a draft ~d." member doing draft) function
                  :failing (format nil "That did not work for draft ~d" draft)))
           (show (said)
             (setf (model-notice model) said
                   (model-notice-exact model) nil)
             (refresh console model)))
      (when draft
        (setf (model-detail model) (list :draft draft)))
      (ecase name
        (open-draft
         (act console model (format nil "One moment: ~a opens a draft." member)
              (lambda () (open-a-draft space member title detail))
              :failing "No draft was opened"))
        (ready-draft
         (if state
             (deed "finishes" (lambda () (ready-a-draft space member draft note state)))
             (show (format nil "Nothing is said yet. Read draft ~d, and then press Say it is ready."
                           draft))))
        (close-draft
         (cond (state
                (deed "throws away" (lambda () (close-a-draft space member draft state))))
               (t (setf (model-closing model) draft)
                  (show ""))))))))
