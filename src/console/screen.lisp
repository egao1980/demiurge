(in-package #:demiurge/console)

;;; The tree (docs/CONSOLE-PEOPLE.md). Each part is a function from the model and the
;;; snapshot to a node, and knows nothing of the sections of one space. Every item, helper
;;; and suggestion on it is an object: a click shows it, or fills the argument the person
;;; was asked for (CLICK-MESSAGE).

(defun proposals-for (snapshot name)
  (remove name (snapshot-proposals snapshot)
          :key (lambda (proposal) (getf proposal :entry)) :test-not #'equal))

(defun find-entry (snapshot name)
  (find name (append (snapshot-entries snapshot) (snapshot-control snapshot))
        :key #'entry-name :test #'equal))

(defun corrections-p (entry)
  (and (string-equal (entry-name entry) *rejections*) (records-p (entry-value entry))))

(defun shown-name (name &optional exact)
  "The name of the item NAME on the screen. The section that keeps the corrections is
called what the screen calls them, and so is what the assistant is told; EXACT: every item by
its own name. (DRAFT NAME) is an item in a draft."
  (cond ((consp name) (format nil "~a in draft ~d" (second name) (first name)))
        ((or exact (not (stringp name))) name)
        ((string-equal name *rejections*) "corrections")
        ((string= name *prompt-item*) "how the assistant works")
        ((string= name *answer-item*) "an answer of the assistant")
        ((name-after name "space/draft/") (format nil "draft ~d" (name-after name "space/draft/")))
        (t name)))

(defparameter *says-width* 28
  "Characters of what an item says in the table of items, and *WHERE-WIDTH* of where it
comes from: a table that is too wide for its place cuts the names of the items.")

(defun says-text (entry)
  "What the item ENTRY says, on one line."
  (cond ((not (entry-present entry)) "nothing yet")
        ((corrections-p entry)
         (let ((latest (first (last (entry-value entry)))))
           (format nil "~d, the last: ~a is wrong"
                   (length (entry-value entry)) (shown-name (getf latest :entry)))))
        (t (value-line (entry-value entry) :fields (entry-fields entry)
                                           :presentation (entry-presentation entry)
                                           :width *says-width*))))

(defparameter *where-width* 34)

(defun where-from (snapshot entry)
  "Where the item ENTRY comes from, in a few words; what a person should mind goes first:
that it is out of date, that a change to it was refused."
  (let ((origin (cond ((entry-present entry)
                       (format nil "~a~:[~;, not checked~]"
                               (if (entry-written-by entry)
                                   (format nil "~{~a~}, accepted by ~a"
                                           (and-parts (entry-written-by entry)) (entry-author entry))
                                   (origin-phrase (entry-origin entry) (entry-author entry)))
                               (and (entry-assumption entry) (not (entry-stale entry)))))
                      ((entry-by entry) (format nil "~a works it out" (entry-by entry)))))
        (refused (find :refused (proposals-for snapshot (entry-name entry))
                       :key (lambda (proposal) (getf proposal :state)))))
    (cut-at-word
     (format nil "~{~a~^; ~}"
             (remove nil (list (and (entry-stale entry) "out of date")
                               (and refused
                                    (format nil "a change by ~a was refused" (getf refused :author)))
                               origin)))
     *where-width*)))

(defvar *draft-shown* nil
  "The number of the draft whose page is drawn: an item in it opens as it is there.")

(defun entry-message (model)
  "The message of an item when it is clicked. On the page of a draft it is the item there."
  (click-message model :entry (if *draft-shown*
                                  (list 'show-drafted :draft *draft-shown* :entry)
                                  '(show-entry :entry))))

(defun entry-table (model entries key)
  "The items, a row each. In the program's terms the origin, the author and the level take
the place of the words."
  (let ((snapshot (model-snapshot model)))
    (ui:table entries
              (list* (canvas:column "Item" (lambda (entry)
                                             (shown-name (entry-name entry) (model-exact model))))
                     (canvas:column "Says" #'says-text)
                     (if (model-exact model)
                         (list (canvas:column "Origin"
                                              (lambda (entry)
                                                (if (entry-present entry)
                                                    (origin-word (entry-origin entry))
                                                    "")))
                               (canvas:column "Author" (lambda (entry) (or (entry-author entry) "")))
                               (canvas:column "Level" (lambda (entry) (or (entry-level entry) "")))
                               (canvas:column "State"
                                              (lambda (entry)
                                                (format nil "~:[~;assumption~]~:[~; stale~]"
                                                        (entry-assumption entry)
                                                        (entry-stale entry)))))
                         (list (canvas:column "Where it comes from"
                                              (lambda (entry) (where-from snapshot entry))))))
              :key key :row-key #'entry-name :empty "Nothing here for you to read."
              :on-activate (entry-message model))))

(defun part-node (model part key)
  (if (stringp part)
      (ui:text part :key key)
      (destructuring-bind (kind name) part
        (ecase kind
          (:item (ui:button (shown-name name (model-exact model))
                            :key key :on-click (append (entry-message model) (list name))))
          (:lesson (ui:button (part-text part) :key key :on-click (list 'show-lesson :id name)))
          (:draft (ui:button (part-text part) :key key :on-click (list 'show-draft :draft name)))
          (:helper (ui:button name :key key
                                   :on-click (append (click-message model :expert
                                                                    '(why-ran :expert))
                                                     (list name))))
          ;; what it asks, and the answers to it, are on Home
          (:request (ui:button (part-text part) :key key :on-click '(:tab "home")))))))

(defparameter *detail-width* 46
  "Characters of a sentence on a row of the right side; *FEED-WIDTH* of the left. A row of
texts and objects does not wrap by itself, so a long sentence is laid out in rows, for a
terminal of 132 columns or more.")

(defparameter *feed-width* 72)

(defun part-width (part)
  (if (stringp part) (length part) (+ 4 (length (part-text part)))))

(defun words (text)
  "TEXT in pieces that end after a space, so a row can end between two of them."
  (loop with start = 0
        for space = (position #\Space text :start start)
        collect (subseq text start (and space (1+ space)))
        while (and space (< (1+ space) (length text)))
        do (setf start (1+ space))))

(defun flow-rows (parts width)
  "PARTS of a sentence in rows of at most WIDTH characters: a text is broken between words,
an object is not broken."
  (let ((rows '()) (row '()) (used 0))
    (flet ((add (piece)
             (when (and row (> (+ used (part-width piece)) width))
               (push (nreverse row) rows)
               (setf row '() used 0))
             (if (and (stringp piece) (stringp (first row)))
                 (setf (first row) (concatenate 'string (first row) piece))
                 (push (if (and (stringp piece) (null row)) (string-left-trim " " piece) piece)
                       row))
             (incf used (part-width piece))))
      (dolist (part parts)
        (if (stringp part)
            (mapc #'add (words part))
            (add part))))
    (when row (push (nreverse row) rows))
    (nreverse rows)))

(defun line-node (model line key &key (before "") (width *detail-width*))
  "The sentence LINE, with the items it names as objects. BEFORE goes in front of it. The
whole sentence is the name of the node, for who reads the tree and not the screen."
  (let* ((lead (format nil "~a~a" (make-string (* 2 (line-depth line)) :initial-element #\Space)
                       before))
         (indent (make-string (length lead) :initial-element #\Space)))
    (if (every #'stringp (line-parts line))
        ;; a text wraps by itself
        (ui:text (format nil "~a~a" lead (line-text line)) :key key)
        (ui:stack
         (loop for row in (flow-rows (line-parts line) (max 20 (- width (length lead))))
               for number from 0
               collect (ui:stack
                        (append (and (string/= "" lead)
                                     (list (ui:text (if (zerop number) lead indent) :key "lead")))
                                (loop for part in row
                                      for index from 0
                                      collect (part-node model part index)))
                        :key number :direction :horizontal :gap :none))
         :key key :gap :none
         :a11y (list :label (format nil "~a~a" before (line-text line)))))))

;;; Home: what needs you, what happened, what is here -------------------------------------

(defun need-node (model need)
  (ui:stack
   (list (line-node model (need-line need) "what" :width *feed-width*)
         (ui:stack (loop for (command . arguments) in (need-commands need)
                         collect (cmd:command-button command :arguments arguments))
                   :key "do" :direction :horizontal))
   :key (need-key need)))

(defun needs-part (model snapshot)
  (let ((needs (snapshot-needs snapshot)))
    (ui:stack
     (cons (ui:heading (format nil "Needs you~@[ (~d)~]" (and needs (length needs)))
                       :key "title" :level 3)
           (if needs
               (mapcar (lambda (need) (need-node model need)) needs)
               (list (ui:text "Nothing needs you." :key "none"))))
     :key "needs")))

(defun clock-text (time)
  (multiple-value-bind (second minute hour) (decode-universal-time time)
    (declare (ignore second))
    (format nil "~2,'0d:~2,'0d  " hour minute)))

(defparameter *latest* 5 "Home shows so many of the things that happened; History has all.")

(defun feed-part (model snapshot &key (limit *latest*) times (key "feed"))
  "What happened, newest first: at most LIMIT sentences, with the time of day when TIMES."
  (let* ((feed (snapshot-feed snapshot))
         (shown (if limit (subseq feed 0 (min limit (length feed))) feed)))
    (ui:stack
     (cons (ui:heading "What happened" :key "title" :level 3)
           (or (loop for happening in shown
                     collect (line-node model (happening-line happening) (happening-event happening)
                                        :width *feed-width*
                                        :before (if (and times (happening-time happening))
                                                    (clock-text (happening-time happening))
                                                    "")))
               (list (ui:text "Nothing happened yet." :key "none"))))
     :key key)))

(defun items-part (model snapshot)
  (let ((entries (snapshot-entries snapshot)))
    (ui:stack
     (remove nil
             (list (ui:heading "What is here" :key "title" :level 3)
                   (and entries (notany #'entry-present entries)
                        (ui:text "Nothing is written yet. Pick an item below and press Change... to start."
                                 :key "first"))
                   (entry-table model entries "entries")))
     :key "items")))

(defun home-tab (model snapshot)
  (ui:stack (list (needs-part model snapshot)
                  (feed-part model snapshot)
                  (ui:heading "What is here" :key "items-title" :level 3)
                  (and (snapshot-entries snapshot)
                       (notany #'entry-present (snapshot-entries snapshot))
                       (ui:text "Nothing is written yet. Pick an item below and press Change... to start."
                                :key "first"))
                  (entry-table model (snapshot-entries snapshot) "entries"))
            :key "home"))

;;; The other tabs -------------------------------------------------------------------------

(defun kind-words (kind)
  (case kind
    (:function "a function") (:rules "rules") (:agent "an agent")
    (:assistant "your assistant")
    (:constraints "constraints") (:optimize "an optimizer")
    (t (string-downcase kind))))

(defun expert-rows (snapshot)
  "(NAME KIND WATCHES): of what a helper reads, the items that are shown."
  (let ((shown (mapcar #'entry-name (append (snapshot-entries snapshot)
                                            (snapshot-control snapshot)))))
    (loop for expert in (snapshot-experts snapshot)
          collect (list (space:expert-entry-name expert)
                        (kind-words (space:expert-entry-kind expert))
                        (format nil "~{~a~^ ~}"
                                (intersection (mapcar #'section-name
                                                      (space:expert-entry-watch expert))
                                              shown :test #'string=))))))

(defun agenda-text (snapshot)
  (format nil "~[No helper is~;1 helper is~:;~:*~d helpers are~] waiting. ~:[They work when you say so.~;They work by themselves.~]~@[ ~d went wrong so far.~]"
          (snapshot-waiting snapshot) (snapshot-scheduled snapshot)
          (and (plusp (snapshot-errors snapshot)) (snapshot-errors snapshot))))

(defun choice-text (choice)
  (if choice
      (format nil "Last to work: ~a~@[, chosen by ~{~a~^, ~}~]." (getf choice :chosen)
              (getf choice :by))
      "No helper worked yet."))

(defun control-tab (model snapshot)
  (ui:stack
   (remove nil
           (list (ui:text "Helpers work things out from the items they read. Click one to see why it ran."
                          :key "about")
                 (ui:text (agenda-text snapshot) :key "agenda")
                 (ui:text (choice-text (snapshot-choice snapshot)) :key "choice")
                 (ui:table (expert-rows snapshot)
                           (list (canvas:column "Helper" #'first)
                                 (canvas:column "What it is" #'second)
                                 (canvas:column "Reads" #'third))
                           :key "experts" :row-key #'first :empty "This space has no helpers."
                           :on-activate (click-message model :expert '(why-ran :expert)))
                 (ui:stack (loop for impasse in (snapshot-impasses snapshot)
                                 collect (ui:text (format nil "~:[Stuck~;Undecided~] (~d): ~a"
                                                          (eq :tie (getf impasse :kind))
                                                          (getf impasse :id)
                                                          (getf impasse :text))
                                                  :key (getf impasse :id)))
                           :key "impasses")
                 (and (snapshot-control snapshot)
                      (ui:text "What the space was told about how to work:" :key "control-title"))
                 (and (snapshot-control snapshot)
                      (entry-table model (snapshot-control snapshot) "control"))))
   :key "control-tab"))

(defun members-tab (model snapshot)
  (flet ((presence-text (name)
           (if (find name (model-here model) :key #'second :test #'equal)
               "looks at this console"
               "")))
    (ui:table (snapshot-members snapshot)
              (list (canvas:column "Who" #'identity) (canvas:column "" #'presence-text))
              :key "members" :row-key #'identity)))

(defun history-tab (model snapshot)
  (feed-part model snapshot :limit nil :times t :key "history"))

;;; The item on the right ------------------------------------------------------------------

(defun expectation-text (expectation)
  (destructuring-bind (kind what) expectation
    (format nil "~a ~a"
            (ecase kind
              (:is "it should be:") (:not "it should not be:")
              (:has "it should include:") (:lacks "it should not include:"))
            (value-line what :width 60))))

(defun correction-node (case index)
  (destructuring-bind (&key entry value author origin reason by expect &allow-other-keys) case
    (let ((instead (remove (list :not value) expect :test #'equal)))
      (ui:stack
       (remove nil
               (list (ui:text (format nil "~a said ~a is wrong: ~a" by (shown-name entry) reason) :key "said")
                     (ui:text (if origin
                                  (format nil "  It said: ~a (~a)" (value-line value :width 60)
                                          (origin-phrase origin author))
                                  "  Nothing was there.")
                              :key "was")
                     (and instead
                          (ui:text (format nil "  Instead, ~{~a~^; ~}"
                                           (mapcar #'expectation-text instead))
                                   :key "expect"))))
       :key index :gap :none))))

(defun entry-value-node (entry exact)
  (if (and (corrections-p entry) (not exact))
      (ui:stack (loop for case in (entry-value entry)
                      for index from 0
                      collect (correction-node case index))
                :key "value")
      (value-node (entry-value entry) :fields (entry-fields entry)
                                      :presentation (entry-presentation entry) :exact exact)))

(defun state-lines (entry)
  "Who made ENTRY and from what, and what is to be known of its state: a sentence a line."
  (let* ((made (line-parts (make-line 0 (entry-made entry))))
         (unchecked (and (equal " Nobody checked it." (first (last made))) t)))
    (remove nil
            (list (make-line 0 (if unchecked (butlast made) made))
                  (and unchecked (make-line 0 "Nobody checked it."))
                  (and (entry-stale entry)
                       (make-line 0 "It is out of date: what it rests on changed since."))
                  (and (entry-level entry)
                       (make-line 0 (format nil "It is marked as ~a ~a."
                                            (if (find (char (entry-level entry) 0) "aeiou")
                                                "an"
                                                "a")
                                            (entry-level entry))))))))

(defun proposal-lines (snapshot name)
  (loop for proposal in (proposals-for snapshot name)
        for check = (find :refused (getf proposal :checks)
                          :key (lambda (check) (getf check :verdict)))
        collect (make-line 0 (format nil "~a proposed: ~a.~@[ The check ~a refused it.~]"
                                     (getf proposal :author)
                                     (value-line (getf proposal :value) :width 60)
                                     (getf check :checker)))))

(defun action-nodes (snapshot name)
  "The commands that are offered on the item NAME, as the rules say (ATTEND): what can be
asked of it in one row, what changes it in the next."
  (let ((offered (cdr (assoc name (snapshot-offers snapshot) :test #'equal))))
    (flet ((row (key actions)
             (ui:stack
              (loop for action in actions
                    for command = (cdr (assoc action *offers*))
                    when (member action offered)
                      collect (if (eq action :conclude)
                                  (ui:button (command:command-label (command:find-command command))
                                             :key "conclude-entry"
                                             :tooltip (command:command-documentation
                                                       (command:find-command command))
                                             :on-click (list :pick command :entry name))
                                  (cmd:command-button command :arguments (list :entry name))))
              :key key :direction :horizontal)))
      (ui:stack (list (row "ask" '(:how :why)) (row "change" '(:change :conclude))
                      (row "wrong" '(:wrong)))
                :key "actions" :gap :none))))

(defun entry-nodes (model entry)
  "ENTRY, an item of the space or of a draft, or NIL."
  (let ((exact (model-exact model)))
    (cond ((null entry)
           (list (ui:text "There is nothing of that name for you to read." :key "none")))
          ((not (entry-present entry))
           (list (ui:text (format nil "Nothing here yet.~@[ ~a works this out.~]" (entry-by entry))
                          :key "state")))
          (t (remove nil
                     (list (ui:stack (loop for line in (state-lines entry)
                                           for index from 0
                                           collect (line-node model line index))
                                     :key "state" :gap :none)
                           (and exact
                                (ui:text (format nil "Origin: ~a.~@[ Level: ~a.~]~@[ Kept by the expert ~a.~]"
                                                 (origin-word (entry-origin entry))
                                                 (entry-level entry) (entry-by entry))
                                         :key "exact"))
                           (entry-value-node entry exact)))))))

(defun detail-title (kind name)
  (ecase kind
    (:show name)
    (:how (format nil "How do we know ~a?" name))
    (:why (format nil "What is ~a for?" name))
    (:ran (format nil "Why did ~a run?" name))
    (:lesson (format nil "Suggestion ~d" name))
    (:draft (format nil "Draft ~d" name))
    (:drafted name)))

(defun long-detail-p (model snapshot)
  "Is what is open longer than a screen has room for: a text of many lines, an explanation
with many steps, or a draft?"
  (destructuring-bind (&optional kind name) (model-detail model)
    (let ((text (case kind
                  (:show (let ((entry (find-entry snapshot name)))
                           (and entry (entry-value entry))))
                  (:lesson (getf (find name (snapshot-lessons snapshot)
                                       :key (lambda (lesson) (getf lesson :id)))
                                 :text)))))
      (or (member kind '(:draft :drafted))
          (and (stringp text) (< 800 (length text)))
          (< 16 (length (snapshot-lines snapshot)))))))

(defun detail-pane (model snapshot member)
  "The item or the suggestion that is open. A long one scrolls, so that it does not push the
line at the foot of the window out of sight."
  (destructuring-bind (&optional kind name) (model-detail model)
    (funcall
     (if (long-detail-p model snapshot) #'ui:scroll #'ui:stack)
     (if (null kind)
         (list (ui:text "Pick an item to read it, to ask how we know it, or to change it."
                        :key "none"))
         (append
          (list (ui:heading (detail-title kind (shown-name name (model-exact model))) :key "title"))
          (when (eq kind :show)
            (append (entry-nodes model (find-entry snapshot name))
                    (loop for line in (proposal-lines snapshot name)
                          for index from 0
                          collect (line-node model line (format nil "proposal-~d" index)))))
          (when (eq kind :lesson)
            (lesson-nodes snapshot name))
          (when (eq kind :draft)
            (draft-nodes model snapshot name))
          (when (eq kind :drafted)
            (drafted-nodes model snapshot (first name) (second name)))
          (loop for line in (and (equal (model-detail model) (snapshot-detail snapshot))
                                 (snapshot-lines snapshot))
                for index from 0
                collect (line-node model line index))
          (let ((drafts (and (eq kind :show) (find-entry snapshot name)
                             (in-drafts-node snapshot member name))))
            (and drafts (list drafts)))
          (when (member kind '(:show :how :why))
            (list (action-nodes snapshot name)))
          (when (and (eq kind :show) (model-exact model))
            (loop for note in (and (equal (model-detail model) (snapshot-detail snapshot))
                                   (snapshot-offer-notes snapshot))
                  for index from 0
                  collect (ui:text note :key (format nil "offer-~d" index))))
          (list (ui:button "Close" :key "close" :on-click '(:close)))))
     :key "detail")))

;;; The window -----------------------------------------------------------------------------

(defun command-bar (model)
  (ui:toolbar (list (cmd:command-button 'run-experts)
                    (ui:button "All commands" :key "palette" :on-click (cmd:open-palette)
                                              :tooltip "Every command, by its name")
                    (ui:button (if (model-exact model) "Plain words" "Exact terms")
                               :key "exact" :on-click '(:exact)
                               :tooltip "Show the program's own terms beside the plain words, and values as Lisp")
                    (cmd:command-button 'lisp-console :key "lisp"
                                                      :label (if (model-lisp-shown model)
                                                                 "Hide Lisp"
                                                                 "Lisp")))
              :key "commands" :label "Commands"))

(defun presented-word (type)
  (ecase type (:entry "item") (:expert "helper") (:approval "request")))

(defun picking-bar (model)
  "The invocation that waits for a click."
  (let* ((picking (model-picking model))
         (argument (next-presented picking))
         (command (command:find-command (first picking))))
    (ui:toolbar (list (ui:text (format nil "~a ~@[~a ~]- click an ~a: ~a."
                                       (string-right-trim "." (command:command-label command))
                                       (getf (rest picking) :entry)
                                       (presented-word (presented-type argument))
                                       (command:argument-documentation argument))
                               :key "asks")
                      (ui:button "Cancel" :key "cancel" :on-click '(:pick)))
                :key "picking" :label "Something is missing")))

(defun tab-content (model snapshot)
  (let ((tab (model-tab model)))
    (cond ((equal tab "control") (control-tab model snapshot))
          ((equal tab "lessons") (lessons-tab snapshot))
          ((equal tab "drafts") (drafts-tab model snapshot))
          ((equal tab "members") (members-tab model snapshot))
          ((equal tab "history") (history-tab model snapshot))
          (t (home-tab model snapshot)))))

(defun tab-strip (model snapshot)
  (flet ((counted (label count)
           (format nil "~a~@[ (~d)~]" label (and (plusp count) count))))
    (ui:tabs (append
              (list (cons "home" (counted "Home" (length (snapshot-needs snapshot)))))
              (when (snapshot-takes-lessons snapshot)
                (list (cons "lessons" (counted "Suggestions"
                                               (count-if #'lesson-waits-p
                                                         (snapshot-lessons snapshot))))))
              (when (snapshot-takes-drafts snapshot)
                (list (cons "drafts" (counted "Drafts" (length (snapshot-drafts snapshot))))))
              (list (cons "control" "Helpers") (cons "members" "People")
                    (cons "history" "History")))
             :key "tabs" :active (model-tab model) :on-select '(:tab)
             :content (tab-content model snapshot))))

(defun head-text (snapshot member)
  "What the space is for and who looks at it. The name of the space is the title of the
window, so it is said here only when the space does not say what it is for."
  (format nil "~a   You are ~a."
          (or (snapshot-description snapshot) (snapshot-name snapshot)) member))

(defmethod ui:ui-view ((console console) model)
  (let ((snapshot (model-snapshot model))
        (notice (ui:text (model-notice model) :key "notice")))
    (ui:window
     (if (null snapshot)
         (list (ui:text "Reading the space..." :key "head") notice)
         ;; what is said to the person stays in sight: above what grows
         (let ((body (if (eq :drafts (first (model-detail model)))
                         ;; two drafts and what is there now need the whole width
                         (comparison-pane model snapshot)
                         (ui:split (list (tab-strip model snapshot) (detail-pane model snapshot (console-member console)))
                                   :key "body" :position 60))))
           (remove nil
                   (list* (ui:text (head-text snapshot (console-member console))
                                   :key "head")
                          (command-bar model)
                          (if (model-picking model) (picking-bar model) notice)
                          (and (model-exact model) (model-notice-exact model)
                               (ui:text (model-notice-exact model) :key "notice-exact"))
                          (answer-pane console model)
                          (attached-sign model)
                          (if (model-lisp-shown model)
                              (ui:split (list body (lisp-pane console model snapshot))
                                        :key "work" :direction :vertical :position 50)
                              body)
                          (ask-line console model)
                          (or (and (model-form model) (item-form snapshot (model-form model))
                                   (list (item-form snapshot (model-form model))))
                              (and (answer-form model) (list (answer-form model)))
                              (cmd:command-surfaces model))))))
     :key "main" :title (format nil "Space ~a" (space:space-name (console-space console))))))
