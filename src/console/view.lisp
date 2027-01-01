(in-package #:demiurge/console)

;;; The tree. Every entry, expert and request on it is an object: a click shows it, or
;;; fills the argument the person was asked for (CLICK-MESSAGE).

(defun origin-mark (entry)
  "The four origins look different, without colour too."
  (if (entry-present entry)
      (ecase (entry-origin entry)
        (:entered "● entered") (:computed "ƒ computed") (:derived "∴ derived")
        (:asserted "? asserted") ((nil) "· the space"))
      "  (empty)"))

(defun origin-status (origin)
  (ecase origin
    (:entered :ok) (:computed :neutral) (:derived :info) (:asserted :warn) ((nil) :neutral)))

(defun one-line (value)
  (substitute #\Space #\Newline (value-text value :right-margin nil)))

(defparameter *cell-width* 24
  "Characters of a value in the table of entries: a long one would take the room of the
other columns. The right side has all of it.")

(defun short-line (value)
  (let ((line (one-line value)))
    (if (> (length line) *cell-width*)
        (concatenate 'string (subseq line 0 (1- *cell-width*)) "…")
        line)))

(defun proposals-for (snapshot name)
  (remove name (snapshot-proposals snapshot)
          :key (lambda (proposal) (getf proposal :entry)) :test-not #'equal))

(defun entry-notes (snapshot entry)
  (format nil "~{~a~^, ~}"
          (append (and (entry-stale entry) '("stale"))
                  (and (entry-assumption entry) '("assumption"))
                  (loop for proposal in (proposals-for snapshot (entry-name entry))
                        collect (format nil "proposal of ~a ~(~a~)" (getf proposal :author)
                                        (getf proposal :state))))))

(defun entry-message (model)
  (click-message model :entry '(show-entry :entry)))

(defun entry-table (model entries key)
  (let ((snapshot (model-snapshot model)))
    (ui:table entries
              (list (canvas:column "Entry" #'entry-name)
                    (canvas:column "Origin" #'origin-mark)
                    (canvas:column "By" (lambda (entry) (or (entry-author entry) "")))
                    (canvas:column "Value" (lambda (entry)
                                             (if (entry-present entry)
                                                 (short-line (entry-value entry))
                                                 "")))
                    (canvas:column "Note" (lambda (entry) (entry-notes snapshot entry))))
              :key key :row-key #'entry-name :empty "Nothing here for you to read."
              :on-activate (entry-message model))))

(defun entry-button (model name key)
  "The entry NAME where a line names it."
  (ui:button name :key key :on-click (append (entry-message model) (list name))))

;;; The tabs ---------------------------------------------------------------------------

(defun board-tab (model snapshot)
  (entry-table model (snapshot-entries snapshot) "entries"))

(defun expert-rows (snapshot)
  "(NAME KIND WATCHES): of what an expert watches, the sections that are shown."
  (let ((shown (mapcar #'entry-name (append (snapshot-entries snapshot)
                                            (snapshot-control snapshot)))))
    (loop for expert in (snapshot-experts snapshot)
          collect (list (space:expert-entry-name expert)
                        (format nil "~(~a~)" (space:expert-entry-kind expert))
                        (format nil "~{~a~^ ~}"
                                (intersection (mapcar #'section-name
                                                      (space:expert-entry-watch expert))
                                              shown :test #'string=))))))

(defun agenda-text (snapshot)
  (format nil "~d waiting. ~:[They run when you say so.~;They run by themselves.~]~@[ ~d error~:p so far.~]"
          (snapshot-waiting snapshot) (snapshot-scheduled snapshot)
          (and (plusp (snapshot-errors snapshot)) (snapshot-errors snapshot))))

(defun choice-text (choice)
  (if choice
      (format nil "Last choice: ~a~@[, by ~{~a~^, ~}~]" (getf choice :chosen) (getf choice :by))
      "No choice recorded."))

(defun control-tab (model snapshot)
  (ui:stack
   (list (ui:text (agenda-text snapshot) :key "agenda")
         (ui:text (choice-text (snapshot-choice snapshot)) :key "choice")
         (ui:table (expert-rows snapshot)
                   (list (canvas:column "Expert" #'first) (canvas:column "Kind" #'second)
                         (canvas:column "Watches" #'third))
                   :key "experts" :row-key #'first :empty "No experts."
                   :on-activate (click-message model :expert '(why-ran :expert)))
         (ui:stack (loop for impasse in (snapshot-impasses snapshot)
                         collect (ui:text (format nil "Impasse ~d: ~a" (getf impasse :id)
                                                  (getf impasse :text))
                                          :key (getf impasse :id)))
                   :key "impasses")
         (entry-table model (snapshot-control snapshot) "control"))
   :key "control-tab"))

(defun request-node (model approval)
  (let* ((id (getf approval :id))
         (message (click-message model :approval nil)))
    (ui:stack
     (list (ui:button (format nil "#~d" id) :key "pick" :enabled (and message t)
                      :on-click (and message (append message (list id))))
           (ui:text (format nil "~a asks to ~(~a~) ~a~@[: ~a~]" (getf approval :member)
                            (getf approval :action) (getf approval :resource)
                            (getf approval :arguments))
                    :key "what")
           (cmd:command-button 'approve-request :arguments (list :id id))
           (cmd:command-button 'deny-request :arguments (list :id id)))
     :key id :direction :horizontal)))

(defun requests-tab (model snapshot)
  (ui:stack (or (loop for approval in (snapshot-approvals snapshot)
                      collect (request-node model approval))
                (list (ui:text "Nobody waits for an answer." :key "none")))
            :key "requests"))

(defun members-tab (model snapshot)
  (flet ((presence-text (name)
           (if (find name (model-here model) :key #'second :test #'equal)
               "looks at this console"
               "")))
    (ui:table (snapshot-members snapshot)
              (list (canvas:column "Member" #'identity) (canvas:column "" #'presence-text))
              :key "members" :row-key #'identity)))

;;; The entry on the right -----------------------------------------------------------------

(defun plist-p (value)
  (and (consp value)
       (loop for rest = value then (cddr rest)
             while (consp rest)
             always (and (keywordp (first rest)) (consp (rest rest)))
             finally (return (null rest)))))

(defun records-p (value)
  (and (consp value)
       (loop for rest = value then (rest rest)
             while (consp rest)
             always (plist-p (first rest))
             finally (return (null rest)))))

(defun record-column (key)
  (canvas:column (string-capitalize key)
                 (lambda (row)
                   (let ((cell (getf (rest row) key)))
                     (if cell (one-line cell) "")))))

(defparameter *most-columns* 4 "Records with more fields are shown one below the other.")

(defun record-keys (records)
  (remove-duplicates (loop for record in records
                           append (loop for (key) on record by #'cddr collect key))
                     :from-end t))

(defun value-node (value)
  "Records, such as the tasks of collab, by their fields; anything else as text."
  (let ((keys (and (records-p value) (record-keys value))))
    (cond ((null keys) (ui:code-block (value-text value) :key "value"))
          ((<= (length keys) *most-columns*)
           (ui:table (loop for record in value
                           for index from 0
                           collect (cons index record))
                     (mapcar #'record-column keys) :key "value" :row-key #'first))
          (t
           (ui:stack (loop for record in value
                           for index from 0
                           collect (ui:kv-list (loop for (key cell) on record by #'cddr
                                                     when cell
                                                       collect (cons (string-capitalize key)
                                                                     (one-line cell)))
                                               :key index))
                     :key "value")))))

(defun line-node (model line index)
  (ui:stack
   (remove nil
           (list (ui:text (format nil "~a~a"
                                  (make-string (* 2 (line-depth line)) :initial-element #\Space)
                                  (line-before line))
                          :key "before")
                 (and (line-entry line) (entry-button model (line-entry line) "entry"))
                 (and (line-after line) (ui:text (line-after line) :key "after"))))
   :key index :direction :horizontal :gap :none))

(defun proposal-lines (snapshot name)
  (loop for proposal in (proposals-for snapshot name)
        for check = (find :refused (getf proposal :checks)
                          :key (lambda (check) (getf check :verdict)))
        collect (make-line 0 (format nil "~a proposes ~a~@[: the checker ~a refused it~]"
                                     (getf proposal :author) (one-line (getf proposal :value))
                                     (getf check :checker)))))

(defun entry-nodes (snapshot name)
  (let ((entry (find name (append (snapshot-entries snapshot) (snapshot-control snapshot))
                     :key #'entry-name :test #'equal)))
    (cond ((null entry) (list (ui:text "There is no such entry for you to read." :key "none")))
          ((not (entry-present entry)) (list (ui:badge "empty" :key "origin")))
          (t (list (ui:badge (origin-text (list :origin (entry-origin entry)
                                                :author (entry-author entry)
                                                :assumption (entry-assumption entry)))
                             :key "origin" :status (origin-status (entry-origin entry)))
                   (ui:text (format nil "~@[Level: ~a. ~]~:[~;What it rests on changed since.~]"
                                    (entry-level entry) (entry-stale entry))
                            :key "state")
                   (value-node (entry-value entry)))))))

(defun detail-title (kind name)
  (ecase kind
    (:show name)
    (:how (format nil "How: ~a" name))
    (:why (format nil "Why: ~a" name))
    (:ran (format nil "Why did ~a run?" name))
    (:lesson (format nil "Lesson ~d" name))))

(defun detail-pane (model snapshot)
  (destructuring-bind (&optional kind name) (model-detail model)
    (ui:stack
     (if (null kind)
         (list (ui:text "Click an entry to see it." :key "none"))
         (append
          (list (ui:heading (detail-title kind name) :key "title"))
          (when (eq kind :show)
            (append (entry-nodes snapshot name)
                    (loop for line in (proposal-lines snapshot name)
                          for index from 0
                          collect (line-node model line index))))
          (when (eq kind :lesson)
            (lesson-nodes snapshot name))
          (loop for line in (and (equal (model-detail model) (snapshot-detail snapshot))
                                 (snapshot-lines snapshot))
                for index from 0
                collect (line-node model line index))
          (list (ui:button "Close" :key "close" :on-click '(:close)))))
     :key "detail")))

;;; The window ---------------------------------------------------------------------------------

(defun object-button (model name)
  "The command NAME for the entry on the right; with none there, a button that asks for a
click on one."
  (destructuring-bind (&optional kind entry) (model-detail model)
    (if (and (member kind '(:show :how :why)) (not (eq name 'conclude-entry)))
        (cmd:command-button name :arguments (list :entry entry))
        (let ((command (command:find-command name)))
          (ui:button (command:command-label command)
                     :key (command:command-external-name command)
                     :tooltip (command:command-documentation command)
                     :on-click (list :pick name))))))

(defun command-bar (model)
  (ui:toolbar (append (mapcar (lambda (name) (object-button model name))
                              '(how-entry why-entry write-entry conclude-entry reject-entry))
                      (list (cmd:command-button 'run-experts)
                            (ui:button "Commands" :key "palette" :on-click (cmd:open-palette))))
              :key "commands" :label "Commands"))

(defun picking-bar (model)
  "The invocation that waits for a click."
  (let* ((picking (model-picking model))
         (argument (next-presented picking)))
    (ui:toolbar (list (ui:text (format nil "~a   Click an ~(~a~): ~a."
                                       (command:unparse-invocation picking)
                                       (presented-type argument)
                                       (command:argument-documentation argument))
                               :key "asks")
                      (ui:button "Cancel" :key "cancel" :on-click '(:pick)))
                :key "picking" :label "An argument is missing")))

(defun tab-content (model snapshot)
  (let ((tab (model-tab model)))
    (cond ((equal tab "control") (control-tab model snapshot))
          ((equal tab "requests") (requests-tab model snapshot))
          ((equal tab "lessons") (lessons-tab snapshot))
          ((equal tab "members") (members-tab model snapshot))
          (t (board-tab model snapshot)))))

(defun tab-strip (model snapshot)
  (flet ((counted (label count)
           (format nil "~a~@[ (~d)~]" label (and (plusp count) count))))
    (ui:tabs (append
              (list (cons "board" "Board") (cons "control" "Control")
                    (cons "requests" (counted "Requests" (length (snapshot-approvals snapshot)))))
              (when (snapshot-takes-lessons snapshot)
                (list (cons "lessons" (counted "Lessons" (count-if #'lesson-waits-p
                                                                   (snapshot-lessons snapshot))))))
              (list (cons "members" "Members")))
             :key "tabs" :active (model-tab model) :on-select '(:tab)
             :content (tab-content model snapshot))))

(defun head-text (snapshot member)
  (let ((requests (length (snapshot-approvals snapshot))))
    (format nil "~a~@[: ~a~]   You are ~a.~@[   Waiting for an answer: ~d.~]"
            (snapshot-name snapshot) (snapshot-description snapshot) member
            (and (plusp requests) requests))))

(defmethod ui:ui-view ((console console) model)
  (let ((snapshot (model-snapshot model))
        (notice (ui:text (model-notice model) :key "notice")))
    (ui:window
     (if (null snapshot)
         (list (ui:text "Reading the space..." :key "head") notice)
         (list* (ui:text (head-text snapshot (console-member console))
                         :key "head")
                (command-bar model)
                (ui:split (list (tab-strip model snapshot) (detail-pane model snapshot))
                          :key "body" :position 60)
                (if (model-picking model) (picking-bar model) notice)
                (cmd:command-surfaces model)))
     :key "main" :title (format nil "Space ~a" (space:space-name (console-space console))))))
