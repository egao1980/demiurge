(in-package #:demiurge/console)

;;; Drafts (docs/DRAFTS.md, sections 9 and 17): which there are, what one would change, two of
;;; them side by side, and accepting, turning down, sending back and bringing up to date.

(defun draft-resource (id)
  (format nil "space/draft/~d" id))

(defun read-in-draft (space id function)
  "What FUNCTION returns for the draft ID, or NIL when there is none or it ends meanwhile: nobody
holds it while it is read, and on a draft that is closed any reading may fail."
  (let ((draft (handler-case (space:draft-space space id)
                 (space:draft-error () nil))))
    (when draft
      (handler-bind ((error (lambda (condition)
                              (declare (ignore condition))
                              (unless (space:space-open-p draft)
                                (return-from read-in-draft nil)))))
        (funcall function draft)))))

;;; Which there are. The gate looks at the whole of a draft when it is asked who may accept it,
;;; so an answer is kept until the draft, its record or the policy is another one.

(defparameter *draft-seconds* 60
  "An answer about a draft is kept no longer: a draft expires without anybody doing anything.")

(defstruct draft-row
  "What is known of the draft ID for the member of a console."
  id
  ;; what it was found out from, and when
  record policies at
  ;; the plist of SPACE:DRAFT-RECORD, or NIL for one the member may not see
  shown
  ;; does the gate let the member accept it: asked of one that is ready
  acceptable)

(defun raw-drafts (space)
  "(ID RECORD) of the drafts of SPACE that are open, oldest first."
  (let ((board (space:space-board space)))
    (sort (loop for key in (bb:list-sections board)
                for id = (name-after (section-name key) "space/draft/")
                for record = (and id (bb:read-section board key))
                when (member (getf record :state) '(:open :ready))
                  collect (list id record))
          #'< :key #'first)))

(defun look-up-draft (space member id record)
  (let ((shown (and (space:draft-readable-p space member id)
                    (handler-case (space:draft-record space member id)
                      ;; decided or closed in this moment
                      (space:draft-error () nil)))))
    (make-draft-row :id id :record record :at (get-universal-time)
                    :policies (copy-list (space:space-accepted-policies space))
                    :shown shown
                    :acceptable (and (eq :ready (getf shown :state))
                                     (may-p space member "accept" (draft-resource id)
                                            (list :draft id))))))

(defun watch-draft (console space id)
  "Have the run told of what is written in the draft ID: nothing of it reaches the board of its
space."
  (read-in-draft
   space id
   (lambda (draft)
     (let ((board (space:space-board draft)))
       (unless (eq board (cdr (assoc id (console-draft-boards console))))
         (bb:add-section-write-interceptor board console
                                           (lambda (board changes)
                                             (declare (ignore board changes))
                                             (tell-changed console id)))
         (setf (console-draft-boards console)
               (acons id board (remove id (console-draft-boards console) :key #'car)))
         ;; it was closed, or never watched: what is known of it may be old
         t)))))

(defun forget-drafts (console)
  "Watch no draft any more."
  (loop for (nil . board) in (console-draft-boards console)
        do (bb:remove-section-write-interceptor board console))
  (setf (console-draft-boards console) '()))

(defun draft-rows (space member &optional console changed)
  "The DRAFT-ROWs of the open drafts MEMBER may see, oldest first. With CONSOLE, which is
MEMBER's, what is known of one is taken from there, unless its number is in CHANGED."
  (let* ((known (and console (console-draft-rows console)))
         (rows (loop for (id record) in (raw-drafts space)
                     for old = (find id known :key #'draft-row-id)
                     for new-p = (and console (watch-draft console space id))
                     collect (if (and old (not new-p) (not (member id changed))
                                      (equal record (draft-row-record old))
                                      (equal (draft-row-policies old)
                                             (space:space-accepted-policies space))
                                      (<= 0 (- (get-universal-time) (draft-row-at old))
                                          *draft-seconds*))
                                 old
                                 (look-up-draft space member id record)))))
    (when console
      (setf (console-draft-rows console) rows))
    (remove nil rows :key #'draft-row-shown)))

(defun row-state-words (row)
  "Where a draft stands, in a few words."
  (destructuring-bind (&key state by asked-for &allow-other-keys) (draft-row-shown row)
    (ecase state
      (:ready "ready to be looked at")
      (:open (if asked-for
                 (format nil "sent back by ~a" (getf (first (last asked-for)) :by))
                 (format nil "~a works in it" by)))
      (:expired "nobody worked in it for too long"))))

;;; What one would do

(defparameter *draft-rules*
  '((rule expired (:stop :expired) :- (:is :expired))
    (rule hidden (:stop :hidden) :- (:is :hidden))
    (rule empty (:stop :empty) :- (:is :empty))
    (rule lost (:stop :lost) :- (:is :lost))
    (rule behind (:stop :behind) :- (:is :behind))
    (rule not-theirs (:stop :not-theirs)
          :- (:is :draft) (not (:may :reject)) (not (:is :expired)))
    (rule unwritable (:stop :unwritable) :- (:is :unwritable))
    (rule stopped (:stopped ?it) :- (:is ?it) (:stop ?why))
    (rule accept (:offer :accept) :- (:may :accept) (not (:stopped :draft)))
    (rule reject (:offer :reject) :- (:may :reject) (not (:is :expired)))
    (rule return (:offer :return) :- (:may :return) (not (:is :expired)))
    (rule refresh (:offer :refresh)
          :- (:is :behind) (:may :work) (not (:is :lost)) (not (:is :hidden-behind))
          (not (:is :expired)))
    (rule not-workers (:bar :not-workers) :- (:is :draft) (not (:may :work)))
    (rule nothing-yet (:bar :nothing-yet) :- (:is :open) (:is :empty) (:may :work))
    (rule not-whole (:bar :not-whole) :- (:is :open) (:is :lost) (:may :work))
    (rule barred (:barred ?it) :- (:is ?it) (:bar ?why))
    (rule ready (:offer :ready) :- (:is :open) (not (:barred :draft)))
    (rule close (:offer :close) :- (:is :draft) (:may :work))
    (rule open (:offer :open) :- (:is :tab) (:may :open))
    (rule enough (:bar :enough) :- (:is :tab) (:is :full) (not (:may :open)))
    (rule not-openers (:bar :not-openers) :- (:is :tab) (not (:may :open)) (not (:is :full))))
  "As *ATTENTION-RULES*, for a draft that is not decided, and for opening one. Facts: (:is
:draft), and what else it is: :open, nobody said yet that it is ready; :expired; :hidden, it
changes what the member may not read; :empty; :lost, a secret of it is gone; :behind, and
:hidden-behind when that is for something the member may not read; :unwritable, it changes what
the member may not change. For opening one (:is :tab), and :full when the member has as many as
one may have. (:may action): what the gate lets the member do. Derived: (:stop why), a reason it
cannot be accepted; (:bar why), one that the member cannot open one, say that it is ready or
throw it away; and (:offer action).")

(defun unwritable-names (space member changes)
  "The names of CHANGES that MEMBER may not make in SPACE: accepting a draft gives no right."
  (loop for change in changes
        for name = (getf change :key)
        unless (may-p space member "write" name
                      (if (eq :remove (getf change :kind))
                          (list :remove)
                          (list :write (getf change :value))))
          collect name))

(defun draft-answers (facts)
  "What *DRAFT-RULES* say of FACTS: what is offered, why it cannot be accepted, and why the member
cannot do their part, three lists of keywords."
  (let ((program (logic:make-program :backend (datalog:make-datalog-backend)
                                     :rules (mapcar #'parse-attention-rule *draft-rules*)
                                     :facts facts)))
    (flet ((answers (goal)
             (loop for binding in (logic:query program goal)
                   collect (cdr (assoc '?it binding)))))
      (values (answers '(:offer ?it)) (answers '(:stop ?it)) (answers '(:bar ?it))))))

(defun draft-offers (space member shown unwritable)
  "What MEMBER can do with the draft that DRAFT-CHANGES says SHOWN of, as DRAFT-ANSWERS."
  (destructuring-bind (&key id state changes hidden behind hidden-behind &allow-other-keys) shown
    (let ((resource (draft-resource id)))
      (draft-answers
       (append
        '((:is :draft))
        (when (eq :open state) '((:is :open)))
        (when (eq :expired state) '((:is :expired)))
        (when (plusp hidden) '((:is :hidden)))
        (when (and (null changes) (zerop hidden)) '((:is :empty)))
        (when (some (lambda (change) (getf change :lost)) changes) '((:is :lost)))
        (when (or behind (plusp hidden-behind)) '((:is :behind)))
        (when (plusp hidden-behind) '((:is :hidden-behind)))
        (when unwritable '((:is :unwritable)))
        (loop for (action argument) in '((:accept :draft) (:reject :reject)
                                         (:return :return))
              when (may-p space member "accept" resource (list argument id))
                collect (list :may action))
        (when (space:draft-workable-p space member id) '((:may :work))))))))

(defun others-who-may (space action resource &optional arguments)
  "The names of the members of SPACE who may do ACTION on RESOURCE without asking anybody."
  (let ((draft (and (member action '("read" "work") :test #'equal)
                    (name-after resource "space/draft/"))))
    (loop for other in (space:space-members space)
          for name = (space:member-name other)
          when (if draft
                   ;; who opened it may too, and no rule says so
                   (if (equal action "work")
                       (space:draft-workable-p space name draft)
                       (space:draft-readable-p space name draft))
                   (eq :permit (policy:decision-effect
                                (space:space-request space other action resource
                                                     :arguments arguments))))
            collect name)))

(defun draft-state-text (shown)
  "The state of the draft and of its space that SHOWN is about, as ACCEPT-DRAFT takes it."
  (format nil "~d-~d" (getf shown :seen) (getf shown :space-seen)))

(defun read-draft-state (text)
  "(SEEN SPACE-SEEN) of TEXT, or NIL when it is no such state."
  (let ((parts (and text (uiop:split-string text :separator "-"))))
    (and (= 2 (length parts))
         (every (lambda (part) (and (string/= "" part) (every #'digit-char-p part))) parts)
         (mapcar #'parse-integer parts))))

(defun open-draft-view (space member draft)
  "What DRAFT-VIEW says of DRAFT, which is open."
  (let* ((id (space:draft-id draft))
         (shown (space:draft-changes space member id))
         (unwritable (unwritable-names space member (getf shown :changes))))
    (multiple-value-bind (offers stops bars) (draft-offers space member shown unwritable)
      (append
       shown
       (list :offers offers :stops stops :bars bars :unwritable unwritable
             :others (and (member :not-theirs stops)
                          (others-who-may space "accept" (draft-resource id)
                                          (list :draft id)))
             :own (and (member :not-theirs stops)
                       (own-draft-p space member id))
             :workers (and (member :not-workers bars)
                           (others-who-may space "work" (draft-resource id)))
             :checks (loop for change in (getf shown :changes)
                           for name = (getf change :key)
                           for why = (space:entry-justification draft name)
                           when (getf why :checks)
                             collect (cons name (mapcar (lambda (check)
                                                          (getf check :checker))
                                                        (getf why :checks))))
             :refused (remove-if-not
                       (lambda (proposal)
                         (and (eq :refused (getf proposal :state))
                              (readable-p space member (getf proposal :entry))))
                       (space:space-proposals draft)))))))

(defun draft-view (space member id)
  "All that the screen says of the draft ID, a plist, or NIL when there is none for MEMBER to
see: what DRAFT-CHANGES says, and for one that is open :OFFERS, :STOPS and :BARS
(DRAFT-ANSWERS), :UNWRITABLE, :OTHERS who may accept it, :WORKERS, who may work in it when MEMBER
may not, :CHECKS, the checks that accepted each change, and :REFUSED, the changes a check refused
in the draft. One that is decided has :DECIDED-BY."
  (handler-case
      (or (read-in-draft space id (lambda (draft) (open-draft-view space member draft)))
          (let ((record (space:draft-record space member id)))
            (and (getf record :decided-by) record)))
    (space:draft-error () nil)
    (space:space-forbidden () nil)))

(defun own-draft-p (space member id)
  "Is the draft ID not for MEMBER to accept because they have a part in it?"
  (let ((rule (policy:decision-rule
               (space:space-request space member "accept" (draft-resource id)
                                    :arguments (list :draft id)))))
    (and rule (equal "another-accepts-a-draft" (policy:policy-rule-id rule)))))

(defun drafted-item (space member id name)
  "The item NAME as it is in the draft ID, for MEMBER: :ID, :ENTRY, :HOW, the lines that say how
we know it, and :WRITABLE. NIL when it is not there for them to read."
  (and (space:draft-readable-p space member id)
       (read-in-draft
        space id
        (lambda (draft)
          (when (readable-p draft member name)
            (let ((entry (project-entry draft member name (space:stale-entries draft))))
              (list :id id :entry entry
                    :how (and (entry-present entry) (how-lines draft member name))
                    :writable (and (space:draft-workable-p space member id)
                                   (null (entry-by entry))
                                   (may-p draft member "write" name)))))))))

;;; In words

(defun draft-part (id) (list :draft id))

(defun names-parts (names)
  (and-parts (mapcar #'item names)))

(defun hidden-words (count)
  (format nil "~d item~:p you may not read" count))

(defun lost-parts (change)
  (list "A secret in " (item (getf change :key))
        " was not kept when the draft was closed, so what " (getf change :by)
        " wrote there is not complete any more."))

(defun stop-line (shown why)
  "Why the draft cannot be accepted, and what can be done about it."
  (destructuring-bind (&key changes hidden behind hidden-behind unwritable others own experts
                       &allow-other-keys)
      shown
    (ecase why
      (:expired (make-line 0 "Nobody worked in it for too long: it cannot be accepted any more, and is thrown away soon."))
      (:hidden (make-line 0 (format nil "You cannot accept it: it changes ~a. Somebody who may read all of it has to."
                                    (hidden-words hidden))))
      (:empty (make-line 0 "It changes nothing, so there is nothing to accept."))
      (:lost (let ((lost (remove-if-not (lambda (change) (getf change :lost)) changes)))
               (make-line 0 "It cannot be accepted as it is. Write "
                          (names-parts (mapcar (lambda (change) (getf change :key)) lost))
                          " in the draft again, with the secret, or turn the draft down.")))
      (:behind (make-line 0 "It cannot be accepted yet: "
                          (and-parts (append (mapcar #'item behind)
                                             (and (plusp hidden-behind)
                                                  (list (hidden-words hidden-behind)))))
                          " changed in the space since it began. Bring it up to date first, and look at it again."
                          (and (plusp hidden-behind)
                               " Somebody who may read that has to do it.")
                          (and experts
                               (format nil " That may ask a model again, for ~{~a~}."
                                       (and-parts experts)))))
      (:not-theirs
       (if own
           (make-line 0 "You opened it or wrote in it, so you do not accept it: somebody else does, or a person.")
           (make-line 0 (format nil "You may not accept it. ~:[Nobody may.~;~:*~{~a~} may.~]"
                                (and-parts others)))))
      (:unwritable (make-line 0 "You cannot accept it: it changes " (names-parts unwritable)
                              ", which you may not change.")))))

(defun only-in (list other)
  (remove-if (lambda (element) (member element other :test #'equalp)) list))

(defun difference-texts (value was fields)
  "What is new in the list VALUE and what is gone from WAS, as texts; NIL for no lists."
  (when (and (consp value) (consp was) (proper-list-p value) (proper-list-p was)
             (not (plist-p value)) (not (plist-p was)))
    (loop for (words elements) in (list (list "It adds" (only-in value was))
                                        (list "It takes out" (only-in was value)))
          when elements
            collect (format nil "~a: ~a" words
                            (value-line elements :fields fields :width 160)))))

(defun section-fields-of (snapshot name)
  (let ((entry (find-entry snapshot name)))
    (and entry (entry-fields entry))))

(defun change-node (model snapshot shown change index)
  "What the draft does to one item. The new value is shown whole: who accepts it has to have
seen it."
  (destructuring-bind (&key key kind value was new by asked lost &allow-other-keys) change
    (let ((fields (section-fields-of snapshot key)))
      (ui:stack
       (remove nil
               (list*
                (line-node model
                           (make-line 0 (item key)
                                      (cond ((eq :remove kind) " would be taken off, by ")
                                            (new " would be new, by ")
                                            ;; a model answered something else than before
                                            ((equalp value was) " would say the same again, by ")
                                            (t " would change, by "))
                                      by ".")
                           "what")
                (and (not new)
                     (ui:text (format nil "It said: ~a" (value-line was :fields fields :width 160))
                              :key "was"))
                (and lost (line-node model (make-line 0 (lost-parts change)) "lost"))
                (append
                 (unless (or lost (eq :remove kind))
                   (append
                    (loop for text in (difference-texts value was fields)
                          for number from 0
                          collect (ui:text text :key (format nil "difference-~d" number)))
                    (list (ui:text "It would say:" :key "would")
                          (value-node value :fields fields :exact (model-exact model)))))
                 (list
                  (and asked (ui:text (format nil "On its own ~a would have had to ask a person for this." by)
                                      :key "asked"))
                  (let ((checks (rest (assoc key (getf shown :checks) :test #'equal))))
                    (and checks
                         (ui:text (format nil "The check~p ~{~a~^, ~} accepted it."
                                          (length checks) checks)
                                  :key "checks")))))))
       :key (format nil "change-~d" index) :gap :none))))

(defun part-of-draft (key title nodes)
  "A part of the page of a draft, or NIL when there is nothing in it."
  (let ((nodes (remove nil nodes)))
    (and nodes
         (ui:stack (cons (ui:heading title :key "title" :level 3) nodes) :key key))))

(defun follow-line (snapshot change)
  "What a helper makes of the draft, beside what the space says now: that may not be what it said
when the draft began."
  (destructuring-bind (&key key kind value was new by &allow-other-keys) change
    (let* ((entry (find-entry snapshot key))
           (present (if entry (entry-present entry) (not new)))
           (now (if entry (entry-value entry) was)))
      (make-line 0 (item key)
                 (if (eq :remove kind)
                     " would be empty"
                     (format nil " would say ~a" (value-line value :width 80)))
                 (and present (format nil " (now ~a)" (value-line now :width 60)))
                 (format nil ". ~a works it out." by)))))

(defun intended-text (call)
  (destructuring-bind (&key tool by as-in-space (arguments nil arguments-p) &allow-other-keys) call
    (format nil "~a wanted to call ~a~:[, with something you may not read~;~@[, with ~a~]~]. That has not happened~:[~;, and it is not because of this draft~]."
            by tool arguments-p
            (and arguments (value-line arguments :width 120))
            as-in-space)))

(defun cost-text (cost)
  "What the models used in a draft, COST being the :COST of DRAFT-CHANGES."
  (destructuring-bind (&key (turns 0) (input 0) (output 0) (unknown 0) hidden &allow-other-keys) cost
    (if (zerop turns)
        "No model was asked in it."
        (format nil "Cost so far: ~d model turn~:p~@[, ~d tokens~].~@[ Of ~d of them the tokens are not known.~]~:[~; How many tokens is not shown: you may not read all that the model was given.~]"
                turns (and (plusp (+ input output)) (+ input output))
                (and (plusp unknown) unknown)
                hidden))))

(defun meanwhile-line (shown)
  "What changed in the space and does not stop the draft."
  (destructuring-bind (&key moved behind hidden-behind &allow-other-keys) shown
    (let ((others (set-difference moved behind :test #'string=)))
      (cond (others (make-line 0 "Meanwhile " (names-parts (sort (copy-list others) #'string<))
                               " changed in the space. That does not stop the draft."))
            ((or behind (plusp hidden-behind)) nil)
            (t (make-line 0 "Nothing else changed in the space meanwhile."))))))

(defun conflict-node (model conflict)
  "An item that changed in the draft and in the space: whose value holds?"
  (destructuring-bind (&key draft key kind value space-value removed by keep take
                       &allow-other-keys)
      conflict
    (flet ((settle (label argument names)
             (cmd:command-button 'refresh-draft
                                 :key (string-downcase argument) :label label
                                 :arguments (append
                                             (list :draft draft)
                                             (loop for (name value) on (list :keep keep :take take)
                                                     by #'cddr
                                                   for all = (if (eq name argument)
                                                                 (append value (list key))
                                                                 value)
                                                   when all
                                                     append (list name (format nil "~{~a~^ ~}" all)))))
             ))
      (ui:stack
       (list (line-node model (make-line 0 (item key) " changed in the draft and in the space. Which one holds?")
                        "what")
             (ui:text (if (eq :remove kind)
                          "In the draft it is taken off."
                          (format nil "In the draft it says: ~a" (value-line value :width 200)))
                      :key "draft")
             (ui:text (if removed
                          (format nil "In the space~@[ ~a~] took it off." by)
                          (format nil "In the space~@[ ~a wrote~]: ~a" by
                                  (value-line space-value :width 200)))
                      :key "space")
             (ui:stack (list (settle "Keep the draft's" :keep keep)
                             (settle "Take the space's" :take take))
                       :key "settle" :direction :horizontal))
       :key "conflict"))))

(defun draft-buttons (snapshot shown)
  (let* ((id (getf shown :id))
         (offers (getf shown :offers))
         (state (draft-state-text shown)))
    (flet ((row (key &rest buttons)
             (let ((buttons (remove nil buttons)))
               (and buttons (ui:stack buttons :key key :direction :horizontal))))
           (button (offer command &rest options)
             (and (member offer offers)
                  (apply #'cmd:command-button command
                         (append options (list :arguments (list :draft id)))))))
      (ui:stack
       (remove nil
               (list
                (row "refresh" (button :refresh 'refresh-draft))
                (row "decide"
                     ;; the button is for the state that is shown. Its key has it too: a click that
                     ;; was on its way when something changed finds another button, or none
                     (and (member :accept offers)
                          (cmd:command-button 'accept-draft
                                              :key (format nil "accept-~a" state)
                                              :tooltip (format nil "Accept what is shown here, state ~a" state)
                                              :arguments (list :draft id :seen state)))
                     (button :return 'return-draft)
                     (button :reject 'reject-draft))
                (row "work"
                     ;; as for Accept: it is for the draft that is shown
                     (and (member :ready offers)
                          (cmd:command-button 'ready-draft
                                              :key (format nil "ready-~d" (getf shown :seen))
                                              :arguments (list :draft id :seen state)))
                     (button :close 'close-draft))
                (apply #'row "beside"
                       (loop for row in (snapshot-drafts snapshot)
                             for other = (draft-row-id row)
                             repeat 4
                             unless (eql other id)
                               collect (cmd:command-button
                                        'compare-drafts
                                        :key (format nil "beside-~d" other)
                                        :label (format nil "Put beside draft ~d" other)
                                        :arguments (list :draft id :other other))))))
       :key "draft-buttons" :gap :none))))

(defun asked-nodes (shown)
  (loop for (asked . more) on (getf shown :asked-for)
        for index from 0
        collect (ui:text (format nil "~a asked for changes: ~a" (getf asked :by) (getf asked :text))
                         :key (format nil "asked-~d" index))))

(defun decided-nodes (shown)
  "A draft that is decided: what became of it."
  (destructuring-bind (&key title by state note reason decided-by changes hidden &allow-other-keys)
      shown
    (remove nil
            (append
             (list (ui:text title :key "draft-title")
                   (ui:text (if (eq :accepted state)
                                (format nil "~a accepted it. It is in the space now." decided-by)
                                (format nil "~a turned it down: ~a" decided-by reason))
                            :key "state")
                   (ui:text (format nil "~a opened it~@[ and said: ~a~]" by note) :key "note"))
             (asked-nodes shown)
             (list (ui:text (format nil "~:[It would have changed~;It changed~] ~{~a~}."
                                    (eq :accepted state)
                                    (and-parts (append (mapcar (lambda (change) (getf change :key))
                                                               changes)
                                                       (and (plusp hidden)
                                                            (list (hidden-words hidden))))))
                            :key "changed"))))))

(defun open-draft-nodes (model snapshot shown)
  (destructuring-bind (&key id title by state note changes follows hidden intended refused lessons
                         cost stops &allow-other-keys)
      shown
    (let ((conflict (model-conflict model)))
      (remove nil
              (append
               (list (ui:text title :key "draft-title")
                     (ui:text (ecase state
                                (:ready (format nil "~a says it is ready: ~a" by note))
                                (:open (format nil "~a has not said that it is ready." by))
                                (:expired (format nil "~a opened it." by)))
                              :key "state"))
               (asked-nodes shown)
               (list
                (part-of-draft
                 "changes" "What it would change"
                 (append
                  (loop for change in changes
                        for index from 0
                        collect (change-node model snapshot shown change index))
                  (list (and (plusp hidden)
                             (ui:text (format nil "~:[It also changes~;It changes~] ~a."
                                              (null changes) (hidden-words hidden))
                                      :key "hidden")))
                  (loop for proposal in refused
                        for index from 0
                        for check = (find :refused (getf proposal :checks)
                                          :key (lambda (check) (getf check :verdict)))
                        collect (line-node
                                 model
                                 (make-line 0 (getf proposal :author) " also wanted to change "
                                            (item (getf proposal :entry))
                                            (format nil ".~@[ The check ~a refused it~], so it is not in the draft."
                                                    (getf check :checker)))
                                 (format nil "refused-~d" index)))))
                (part-of-draft
                 "follows" "What would follow from it"
                 (when follows
                   (append (loop for change in follows
                                 for index from 0
                                 collect (line-node model (follow-line snapshot change) index))
                           (list (ui:text "The helpers work this out again in the space." :key "how")))))
                (part-of-draft
                 "intended" "What was only intended"
                 (when intended
                   (append (loop for call in intended
                                 for index from 0
                                 collect (ui:text (intended-text call) :key index))
                           (list (ui:text "Accepting the draft runs none of these calls." :key "none")))))
                (and lessons
                     (line-node model
                                (make-line 0 (and-parts (mapcar (lambda (id) (list :lesson id)) lessons))
                                           (if (rest lessons) " are" " is")
                                           " in force in it and not in the space: what follows may come out otherwise there.")
                                "lessons"))
                (let ((line (meanwhile-line shown)))
                  (and line (line-node model line "meanwhile")))
                (ui:text (cost-text cost) :key "cost"))
               (loop for why in stops
                     collect (line-node model (stop-line shown why)
                                        (format nil "stop-~(~a~)" why)))
               (loop for why in (getf shown :bars)
                                    collect (line-node model (bar-line shown why)
                                                       (format nil "bar-~(~a~)" why)))
               (list (and (model-exact model)
                          (ui:text (format nil "State ~a." (draft-state-text shown)) :key "exact"))
                     ;; where the person is who just asked for it
                     (and (eql id (getf conflict :draft)) (conflict-node model conflict))
                     (if (eql id (model-closing model))
                         (close-question shown)
                         (draft-buttons snapshot shown))
                     (changeable-part model shown)))))))

(defun draft-nodes (model snapshot id)
  (let ((known (assoc id (snapshot-draft-views snapshot)))
        (*draft-shown* id))
    (cond ((null known) (list (ui:text "One moment." :key "none")))
          ((null (cdr known))
           (list (ui:text "There is no such draft for you to see." :key "none")))
          ((getf (cdr known) :decided-by)
           (let ((*draft-shown* nil)) (decided-nodes (cdr known))))
          (t (open-draft-nodes model snapshot (cdr known))))))

(defun drafted-nodes (model snapshot id name)
  "The item NAME as it is in the draft ID."
  (let* ((drafted (snapshot-drafted snapshot))
         (entry (getf drafted :entry))
         (*draft-shown* id))
    (append
     (list (ui:text (format nil "This is draft ~d, not the space. What is here is not true yet." id)
                    :key "where"))
     (cond ((not (equal (model-detail model) (snapshot-detail snapshot)))
            (list (ui:text "One moment." :key "none")))
           ((null drafted)
            (list (ui:text (format nil "Draft ~d is not open any more, or this is not for you to read." id)
                           :key "none")))
           (t (append (entry-nodes model entry)
                      (loop for line in (getf drafted :how)
                            for index from 0
                            collect (line-node model line (format nil "how-~d" index))))))
     (list (ui:stack
            (remove nil
                    (list (and (getf drafted :writable)
                               (cmd:command-button 'write-drafted
                                                   :arguments (list :draft id :entry name)))
                          (ui:button (format nil "Back to draft ~d" id) :key "back"
                                     :on-click (list 'show-draft :draft id))))
            :key "draft-item-buttons" :direction :horizontal)))))

;;; Two side by side

(defun draft-cell (shown field name)
  "What the draft makes of the item NAME, FIELD being :CHANGES or :FOLLOWS, on one line."
  (let ((change (find name (getf shown field) :key (lambda (change) (getf change :key))
                                              :test #'string=)))
    (cond ((null change) "as it is")
          ((eq :remove (getf change :kind)) "taken off")
          ((getf change :lost) "not complete: a secret was not kept")
          (t (value-line (getf change :value) :width 34)))))

(defun comparison-table (snapshot views field key)
  (let ((names (sort (remove-duplicates
                      (loop for view in views
                            append (mapcar (lambda (change) (getf change :key)) (getf view field)))
                      :test #'string=)
                     #'string<)))
    (and names
         (ui:table names
                   (list* (canvas:column "Item" #'shown-name)
                          (canvas:column "In the space now"
                                         (lambda (name)
                                           (let ((entry (find-entry snapshot name)))
                                             (if (and entry (entry-present entry))
                                                 (value-line (entry-value entry)
                                                             :fields (entry-fields entry) :width 34)
                                                 "nothing yet"))))
                          (loop for view in views
                                collect (let ((view view))
                                          (canvas:column (format nil "Draft ~d" (getf view :id))
                                                         (lambda (name)
                                                           (draft-cell view field name))))))
                   :key key :row-key #'identity))))

(defun comparison-pane (model snapshot)
  "Two drafts beside what is there now. They are accepted from their own pages, where all of
each is to be read."
  (let* ((ids (second (model-detail model)))
         (views (loop for id in ids
                      collect (cdr (assoc id (snapshot-draft-views snapshot)))))
         (known-p (every (lambda (id) (assoc id (snapshot-draft-views snapshot))) ids)))
    (ui:scroll
     (remove nil
             (append
              (list (ui:heading (format nil "Draft ~d beside draft ~d" (first ids) (second ids))
                                :key "title"))
              (cond ((not known-p) (list (ui:text "One moment." :key "none")))
                    ((notevery (lambda (view) (and view (null (getf view :decided-by)))) views)
                     (list (ui:text "One of them is not open any more, or not for you to see."
                                    :key "none")))
                    (t
                     (append
                      (loop for view in views
                            collect (ui:text (format nil "Draft ~d, ~a, by ~a.~@[ ~a~]"
                                                     (getf view :id) (getf view :title)
                                                     (getf view :by) (getf view :note))
                                             :key (format nil "about-~d" (getf view :id))))
                      (list (part-of-draft "changes" "What they would change"
                                           (list (comparison-table snapshot views :changes "table")))
                            (part-of-draft "follows" "What would follow"
                                           (list (comparison-table snapshot views :follows "table"))))
                      (loop for view in views
                            for hidden = (getf view :hidden)
                            when (plusp hidden)
                              collect (ui:text (format nil "Draft ~d also changes ~a."
                                                       (getf view :id) (hidden-words hidden))
                                               :key (format nil "hidden-~d" (getf view :id)))))))
              (list (ui:stack
                     (append (loop for id in ids
                                   collect (cmd:command-button
                                            'show-draft :key (format nil "show-~d" id)
                                                        :label (format nil "Look at draft ~d" id)
                                                        :arguments (list :draft id)))
                             (list (ui:button "Close" :key "close" :on-click '(:close))))
                     :key "buttons" :direction :horizontal))))
     :key "body")))

(defun drafts-tab (model snapshot)
  (ui:stack
   (list (ui:text "A draft is a copy of this space that somebody works in. Nothing of it is true here before it is accepted."
                  :key "about")
         (if (eq t (snapshot-opening snapshot))
             (cmd:command-button 'open-draft)
             (line-node model (snapshot-opening snapshot) "opening" :width 60))
         (ui:table (snapshot-drafts snapshot)
                   (flet ((column (title function)
                            (canvas:column title (lambda (row)
                                                   (funcall function (draft-row-shown row))))))
                     (list (column "#" (lambda (shown) (getf shown :id)))
                           (canvas:column "Where it stands" #'row-state-words)
                           (column "By" (lambda (shown) (getf shown :by)))
                           (column "For" (lambda (shown) (cut-at-word (getf shown :title) 34)))))
                   :key "drafts" :row-key #'draft-row-id
                   :empty "Nobody works in a draft now."
                   :on-activate '(show-draft :draft)))
   :key "drafts-tab"))

;;; Doing

(defun draft-trouble (condition)
  "What went wrong with a draft, in words. Nothing was written."
  (let ((id (space:draft-error-id condition)))
    (typecase condition
      (space:draft-changed
       (format nil "Draft ~d, or the space under it, changed since you looked at it. Nothing was accepted. Here is how it is now."
               id))
      (space:draft-behind
       (format nil "Nothing was accepted: ~{~a~} changed in the space since draft ~d began. Bring it up to date, and look at it again."
               (let ((hidden (space:draft-behind-hidden condition)))
                 (and-parts (append (mapcar #'section-name (space:draft-behind-sections condition))
                                    (and (plusp hidden)
                                         (list (format nil "~d item~:p you may not read" hidden))))))
               id))
      (space:draft-not-open
       (format nil "Draft ~d is not open any more: it was decided, or thrown away." id))
      (t (format nil "That did not work~@[ for draft ~d~]: ~a." id
                 (string-right-trim "." (princ-to-string (space:draft-error-reason condition))))))))

(defun accept-a-draft (space member id state viewer)
  "Accept the draft ID as STATE says it was looked at. Returns what came of it, in words for
VIEWER, whose screen it is."
  (handler-case
      (let ((names (space:accept-draft space member id :seen (first state)
                                                       :space-seen (second state))))
        (format nil "~a accepted draft ~d: ~{~a~} changed." member id (and-parts names)))
    (space:section-check-failed (condition)
      (let ((name (section-name (space:section-check-failed-key condition))))
        (list :refused
              (format nil "Nothing was accepted: the check ~a refuses ~a as ~a wrote it. A person who wants it all the same writes it themselves, in the draft or in the space."
                      (space:section-check-failed-checker condition) name
                      (space:section-check-failed-member condition))
              (check-exactly space viewer condition))))))

(defun same-as-shown-p (conflict shown)
  (flet ((text (value) (prin1-to-string value)))
    (and (equal (first conflict) (first shown))
         (string= (text (rest conflict)) (text (rest shown))))))

(defun refresh-a-draft (space member id keep take seen)
  "Bring the draft ID up to date. KEEP and TAKE are the names of the items whose value in the
draft, and in the space, holds. That counts for what was shown: SEEN has those, each (NAME VALUE
SPACE-VALUE). Another conflict is given back to be shown, and nothing is done."
  (block nil
    (handler-bind
        ((space:draft-conflict
           (lambda (condition)
             (let* ((name (section-name (space:draft-conflict-key condition)))
                    (value (space:draft-conflict-value condition))
                    (space-value (space:draft-conflict-space-value condition))
                    (conflict (list name value space-value)))
               (when (member conflict seen :test #'same-as-shown-p)
                 (cond ((member name keep :test #'string=) (invoke-restart 'space:use-draft))
                       ((member name take :test #'string=) (invoke-restart 'space:use-space))))
               (return
                 (list :conflict
                       (format nil "~a changed in draft ~d and in the space. Say which one holds." name id)
                       (list :draft id :key name :value value :space-value space-value
                             :kind (space:draft-conflict-kind condition)
                             :removed (space:draft-conflict-removed-p condition)
                             :by (space:draft-conflict-by condition)
                             :keep (remove name keep :test #'string=)
                             :take (remove name take :test #'string=)
                             :seen (cons conflict (remove name seen :key #'first
                                                                    :test #'equal)))))))))
      (let ((refused (getf (space:refresh-draft space member id) :refused)))
        (format nil "~a brought draft ~d up to date. Nothing is accepted: look at it again.~{ The check ~a ~a ~a as it is now.~}"
                member id
                (loop for refusal in refused
                      append (list (getf refusal :checker)
                                   (if (getf refusal :failed) "could not look at" "refuses")
                                   (section-name (getf refusal :key)))))))))

(defun do-draft (console model name &key draft other seen entry value reason text keep take)
  "The commands about drafts. MODEL is a copy already."
  (let ((space (console-space console))
        (conflict (model-conflict model)))
    (setf (model-conflict model) nil)
    (flet ((show () (setf (model-detail model) (list :draft draft)))
           (deed (member doing function &optional done)
             (act console model (format nil "One moment: ~a ~a draft ~d." member doing draft)
                  function
                  :done done
                  :failing (format nil "That did not work for draft ~d" draft))))
      (ecase name
        (show-draft (explain-to console model :draft draft))
        (compare-drafts (explain-to console model :drafts (list draft other)))
        (show-drafted (explain-to console model :drafted (list draft (section-name entry))))
        (write-drafted
         (let ((item (section-name entry)))
           (setf (model-detail model) (list :drafted (list draft item)))
           (cond (value
                  (let ((member (acting-member console))
                        (seen (seen-option *proposal* (list draft item))))
                    (deed member (format nil "changes ~a in" item)
                          (lambda ()
                            (unless (space:draft-workable-p space member draft)
                              (space:require-space-permission space member :work
                                                              (draft-resource draft)))
                            (apply #'space:space-write (space:draft-space space draft) member item
                                   (read-value space item value) seen)
                            (format nil "~a changed ~a in draft ~d. The space is as it was.~a"
                                    member item draft (work-off space draft))))))
                 (t (setf (model-form model) (list 'write-drafted item :draft draft))
                    (refresh console model)))))
        (accept-draft
         (let ((state (read-draft-state seen))
               (member (acting-member console)))
           (show)
           (cond (state
                  (deed member "accepts" (lambda () (accept-a-draft space member draft state
                                                                    (console-member console)))))
                 (t
                  (setf (model-notice model)
                        (format nil "Nothing is accepted yet. Read draft ~d, and then press Accept." draft)
                        (model-notice-exact model) "accept-draft takes the state that was read, as the tip of Accept says it.")
                  (refresh console model)))))
        (reject-draft
         (let ((member (acting-member console)))
           (show)
           (deed member "turns down" (lambda () (space:reject-draft space member draft reason) nil)
                 (format nil "~a turned draft ~d down." member draft))))
        (return-draft
         (let ((member (acting-member console)))
           (show)
           (deed member "sends back" (lambda () (space:return-draft space member draft text) nil)
                 (format nil "~a asked for changes of draft ~d." member draft))))
        (refresh-draft
         (let ((member (acting-member console))
               (shown (and (eql draft (getf conflict :draft)) (getf conflict :seen))))
           (show)
           (deed member "brings up to date"
                 (lambda ()
                   (refresh-a-draft space member draft (and keep (entry-names keep))
                                    (and take (entry-names take)) shown)))))))))
