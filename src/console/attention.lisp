(in-package #:demiurge/console)

;;; What needs the member and which actions are offered on an item: rules over facts read
;;; from the space (docs/CONSOLE-PEOPLE.md, Rules). The same rules for every space; why a
;;; thing is offered, or is not, is a proof.

(defparameter *attention-rules*
  '(;; what waits for the member
    (rule approval (:needs :approval ?id) :- (:approval ?id) (:me :person))
    (rule draft (:needs :draft ?id) :- (:draft ?id :ready) (:may :accept-draft ?id))
    (rule sent-back (:needs :sent-back ?id) :- (:draft ?id :sent-back) (:mine ?id))
    (rule refused (:needs :refused ?number) :- (:proposal ?number :refused))
    (rule stuck (:needs :stuck ?id)
          :- (:impasse ?id ?kind) (/= ?kind :tie) (/= ?kind :refused))
    (rule untried (:needs :try ?id) :- (:lesson ?id :proposed) (:may :trial ?id))
    (rule passed (:needs :decide ?id) :- (:lesson ?id :passed) (:may :accept ?id))
    (rule failed (:needs :failed ?id) :- (:lesson ?id :failed) (:may :trial ?id))
    ;; what can be done with an item
    (rule how (:offer :how ?item) :- (:present ?item))
    (rule why (:offer :why ?item) :- (:item ?item))
    (rule change (:offer :change ?item)
          :- (:item ?item) (:may :write ?item) (not (:kept ?item)))
    (rule conclude (:offer :conclude ?item)
          :- (:offer :change ?item) (:present ?other) (/= ?other ?item))
    (rule wrong (:offer :wrong ?item)
          :- (:present ?item) (:me :person) (not (:kept ?item)))
    (rule wrong-kept (:offer :wrong ?item)
          :- (:kept ?item) (:me :person) (:space :keeps-corrections)))
  "(rule NAME HEAD :- LITERAL...). Facts: (:me :person); (:item name), (:present name) and
(:kept name) of an item a helper keeps; (:may action what), what the gate lets the member
do without a refusal; (:space :keeps-corrections); (:approval id), (:impasse id kind),
(:lesson id state), (:proposal number state), (:draft id state) and (:mine id) of a draft the
member opened.")

(defun parse-attention-rule (form)
  (destructuring-bind (name &rest clause) (rest form)
    (logic:parse-rule (cons 'logic:rule clause) :name (string-downcase name))))

(defun may-p (space member action resource &optional arguments)
  "Does the gate let MEMBER do ACTION on RESOURCE, at once or after asking a person?"
  (not (eq :forbid (policy:decision-effect
                    (space:space-request space member action resource :arguments arguments)))))

(defun learned-resource (lesson)
  (format nil "space/learned/~a" (getf lesson :expert)))

(defun attention-facts (space member entries approvals impasses lessons proposals drafts)
  (append
   (when (person-p (space:find-member space member)) '((:me :person)))
   (when (space:find-section space *rejections*) '((:space :keeps-corrections)))
   (loop for entry in entries
         for name = (entry-name entry)
         collect `(:item ,name)
         when (entry-present entry) collect `(:present ,name)
         when (entry-by entry) collect `(:kept ,name)
         when (may-p space member "write" name) collect `(:may :write ,name))
   (loop for approval in approvals collect `(:approval ,(getf approval :id)))
   (loop for row in drafts
            for id = (draft-row-id row)
            for shown = (draft-row-shown row)
            for state = (getf shown :state)
            collect `(:draft ,id ,(if (and (eq :open state) (getf shown :asked-for))
                                      :sent-back
                                      state))
            when (equal member (getf shown :by)) collect `(:mine ,id)
            when (draft-row-acceptable row) collect `(:may :accept-draft ,id))
   (loop for impasse in impasses collect `(:impasse ,(getf impasse :id) ,(getf impasse :kind)))
   (loop for lesson in lessons
         for id = (getf lesson :id)
         for arguments = (list :lesson id :kind (getf lesson :kind) :text (getf lesson :text)
                               :replaces (getf lesson :replaces))
         collect `(:lesson ,id ,(getf lesson :state))
         when (may-p space member "trial" (learned-resource lesson) arguments)
           collect `(:may :trial ,id)
         when (may-p space member "accept" (learned-resource lesson) arguments)
           collect `(:may :accept ,id))
   (loop for proposal in proposals
         for number from 0
         collect `(:proposal ,number ,(getf proposal :state)))))

(defstruct need
  "Something that waits for the member: KEY names it in the tree, LINE says it, COMMANDS
are what can be done about it, each (command . arguments)."
  key line commands)

(defun request-parts (action resource arguments)
  "What somebody asks to do, as the parts of a sentence that goes on after `to`."
  (let ((about (ignore-errors (read-sexp resource arguments)))
        (draft (name-after resource "space/draft/")))
    (cond (draft (list (cond ((not (equal action "accept")) (format nil "~a " action))
                             ((and (consp about) (getf about :reject)) "turn down ")
                             ((and (consp about) (getf about :return)) "ask for changes of ")
                             (t "accept "))
                       (draft-part draft)))
          ((equal action "write")
           (list "change " (item resource)
                 (and (consp about) (eq :write (first about))
                      (format nil ": ~a" (value-line (second about))))))
          ((and (consp about) (getf about :lesson))
           (list "decide about " (list :lesson (getf about :lesson))))
          (t (format nil "~a ~a" action resource)))))

(defun lesson-kind-word (lesson)
  (string-downcase (getf lesson :kind)))

(defun need-for (kind id approvals impasses lessons proposals drafts)
  (flet ((lesson () (find id lessons :key (lambda (lesson) (getf lesson :id))))
         (suggestion (lesson tail &rest commands)
           (make-need :key (format nil "lesson-~d" id)
                      :line (make-line 0 (format nil "The ~a " (lesson-kind-word lesson))
                                       (getf lesson :by) " suggests for "
                                       (getf lesson :expert) tail)
                      :commands (cons `(show-lesson :id ,id) commands))))
    (ecase kind
      (:approval
       (let ((approval (find id approvals :key (lambda (approval) (getf approval :id)))))
         (make-need :key (format nil "approval-~d" id)
                    :line (make-line 0 (getf approval :member) " asks your permission to "
                                     (request-parts (getf approval :action)
                                                    (getf approval :resource)
                                                    (getf approval :arguments)))
                    :commands `((approve-request :id ,id) (deny-request :id ,id)))))
      (:draft
       (let ((shown (draft-row-shown (find id drafts :key #'draft-row-id))))
         (make-need :key (format nil "draft-~d" id)
                    :line (make-line 0 (getf shown :by) " has " (draft-part id) " ready: "
                                     (getf shown :title) ".")
                    :commands `((show-draft :draft ,id)))))
      (:sent-back
       (let* ((shown (draft-row-shown (find id drafts :key #'draft-row-id)))
              (asked (first (last (getf shown :asked-for)))))
         (make-need :key (format nil "draft-~d" id)
                    :line (make-line 0 (getf asked :by) " asks for changes of " (draft-part id)
                                     (format nil ": ~a" (getf asked :text)))
                    :commands `((show-draft :draft ,id)))))
      (:refused
       (let* ((proposal (nth id proposals))
              (check (find :refused (getf proposal :checks)
                           :key (lambda (check) (getf check :verdict)))))
         (make-need :key (format nil "refused-~d" id)
                    :line (make-line 0 (getf proposal :author) " proposed a change to "
                                     (item (getf proposal :entry))
                                     (format nil ".~@[ The check ~a refused it.~]"
                                             (getf check :checker)))
                    :commands `((show-entry :entry ,(getf proposal :entry))))))
      (:stuck
       (let ((impasse (find id impasses :key (lambda (impasse) (getf impasse :id)))))
         (make-need :key (format nil "stuck-~d" id)
                    :line (make-line 0 (format nil "Stuck: ~a" (getf impasse :text)))
                    :commands '())))
      (:try
       (let ((lesson (lesson)))
         (make-need :key (format nil "lesson-~d" id)
                    :line (make-line 0 (getf lesson :by)
                                     (format nil " suggests a ~a for ~a. Nobody tried it yet."
                                             (lesson-kind-word lesson) (getf lesson :expert)))
                    :commands `((show-lesson :id ,id) (try-lesson :id ,id)))))
      (:decide (suggestion (lesson) " passed its trial." `(accept-lesson :id ,id)))
      (:failed (suggestion (lesson) " failed its trial." `(reject-lesson :id ,id))))))

(defparameter *offers*
  '((:how . how-entry) (:why . why-entry) (:change . write-entry) (:conclude . conclude-entry)
    (:wrong . reject-entry))
  "What can be offered on an item, in the order of the buttons, and its command.")

(defun offer-notes (program name)
  "Why each action is offered on the item NAME or is not, from the rules: strings."
  (let ((*print-pretty* nil))
    (loop for (action . command) in *offers*
            for label = (command:command-label (command:find-command command))
            for answer = (logic:explain program `(:offer ,action ,name))
            collect (if (typep answer 'logic:proof)
                        (format nil "~a is offered by the rule ~{~a~^, ~}: ~{~(~s~)~^ ~}"
                                label
                                (mapcar #'logic:rule-name (logic:proof-rules answer))
                                (logic:proof-base-facts answer))
                        (format nil "~a is not offered: ~:[no rule gives it~;~:*~{~a~^; ~}~]"
                                label
                                (loop for reason in (logic:why-not-reasons answer)
                                      collect (format nil "the rule ~a needs ~(~s~)"
                                                      (logic:rule-name (logic:reason-rule reason))
                                                      (logic:reason-literal reason))))))))

(defun attend (space member entries approvals impasses lessons proposals drafts &optional about)
  "What waits for MEMBER and what is offered on each item. Returns the NEEDs, in the order
they are shown; an alist from the name of an item to the actions offered on it (*OFFERS*);
and, for the item named ABOUT, why each action is offered or not."
  (let* ((program (logic:make-program
                   :backend (datalog:make-datalog-backend)
                   :rules (mapcar #'parse-attention-rule *attention-rules*)
                   :facts (attention-facts space member entries approvals impasses lessons
                                           proposals drafts)))
         (needs (loop for binding in (logic:query program '(:needs ?kind ?id))
                      collect (cons (cdr (assoc '?kind binding)) (cdr (assoc '?id binding)))))
         (offers (loop for binding in (logic:query program '(:offer ?action ?item))
                       collect (cons (cdr (assoc '?item binding))
                                     (cdr (assoc '?action binding))))))
    (values
     (loop for kind in '(:approval :draft :sent-back :refused :stuck :decide :try :failed)
           append (loop for (need-kind . id) in needs
                        when (eq kind need-kind)
                          collect (need-for kind id approvals impasses lessons proposals drafts)))
     (loop for entry in entries
           for name = (entry-name entry)
           collect (cons name (loop for (action) in *offers*
                                    when (find-if (lambda (offer)
                                                    (and (equal name (car offer))
                                                         (eq action (cdr offer))))
                                                  offers)
                                      collect action)))
     (and about (find about entries :key #'entry-name :test #'equal)
          (offer-notes program about)))))
