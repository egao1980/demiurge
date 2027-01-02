(in-package #:demiurge/console)

;;; Lessons (docs/SPACE-S11.md): those that wait and what became of the others, and one of
;;; them with its trial. Who may do what with one is for the gate of the space.

(defparameter *trial-seconds* 300
  "A trial of a skill asks a model; it takes no longer.")

(defun try-a-lesson (space member id)
  "Returns how the trial went, a sentence."
  (let* ((lesson (improve:trial-lesson space member id :wall-clock *trial-seconds*))
         (failed (mapcar (lambda (failed) (getf failed :case))
                         (getf (getf lesson :trial) :failed))))
    (cond ((eq :passed (getf lesson :state))
           (format nil "Suggestion ~d passed its trial." id))
          (failed (format nil "Suggestion ~d failed its trial at ~{~a~^, ~}." id failed))
          (t (format nil "Suggestion ~d failed its trial: it makes none of the corrections come out better."
                     id)))))

(defun lesson-waits-p (lesson)
  (member (getf lesson :state) '(:proposed :passed)))

(defun lesson-state-words (lesson &key short)
  "The state of LESSON as a person says it; who decided and why too, unless SHORT."
  (format nil "~a~@[ by ~a~]~@[: ~a~]"
          (ecase (getf lesson :state)
            (:proposed "not tried yet") (:passed "passed its trial")
            (:failed "failed its trial") (:accepted "in force")
            (:rejected "turned down") (:retired "withdrawn"))
          (and (not short) (getf lesson :decided-by))
          (and (not short) (getf lesson :note))))

(defun lessons-tab (snapshot)
  (ui:stack
   (list (ui:text "Suggestions change how a helper works. Each is tried on the corrections people made, and then a person decides."
                  :key "about")
         (ui:table (snapshot-lessons snapshot)
                   (list (canvas:column "#" (lambda (lesson) (getf lesson :id)))
                         (canvas:column "Where it stands"
                                        (lambda (lesson) (lesson-state-words lesson :short t)))
                         (canvas:column "For" (lambda (lesson) (getf lesson :expert)))
                         (canvas:column "By" (lambda (lesson) (getf lesson :by)))
                         (canvas:column "It says"
                                        (lambda (lesson) (cut-at-word (getf lesson :text) 30))))
                   :key "lessons" :row-key (lambda (lesson) (getf lesson :id))
                   :empty "Nobody suggested anything yet."
                   :on-activate '(show-lesson :id)))
   :key "lessons-tab"))

(defun lesson-buttons (lesson)
  "What can be done with LESSON in its state."
  (let ((id (getf lesson :id)))
    (ui:stack (loop for name in (ecase (getf lesson :state)
                                  (:passed '(accept-lesson try-lesson reject-lesson))
                                  ((:proposed :failed) '(try-lesson reject-lesson))
                                  (:accepted '(retire-lesson))
                                  ((:rejected :retired) '()))
                    collect (cmd:command-button name :arguments (list :id id)))
              :key "lesson-buttons" :direction :horizontal)))

(defun expected-words (expect)
  "What a correction expects, EXPECT being one expectation or a list of them, in words."
  (let ((words (format nil "~{~a~^; ~}"
                       (mapcar #'expectation-text
                               (if (keywordp (first expect)) (list expect) expect)))))
    (if (plusp (length words)) (string-upcase words :end 1) words)))

(defun trial-nodes (trial)
  (if (null trial)
      (list (ui:text "Nobody tried it yet." :key "trial"))
      (list*
       (ui:text (format nil "~a tried it on the corrections. How each comes out without it and with it (1 is right):"
                        (getf trial :by))
                :key "trial")
       (ui:table (getf trial :scores)
                 (list (canvas:column "Correction" #'first) (canvas:column "Without" #'second)
                       (canvas:column "With" #'third))
                 :key "scores" :row-key #'first)
       (loop for failed in (getf trial :failed)
             for name = (getf failed :case)
             collect (ui:text (format nil "~a: ~{~(~a~)~^, ~}.~@[ ~a~]"
                                      name (getf failed :why)
                                      ;; the case of a draft does not say here what was in it
                                      (and (getf failed :expect)
                                           (format nil "~a. It was: ~a."
                                                   (expected-words (getf failed :expect))
                                                   (value-line (getf failed :got) :width 60))))
                              :key (format nil "failed ~a" name))))))

(defun prompt-changes (snapshot lesson)
  "What LESSON, a whole new prompt that is not in force, changes of the one that is: lines of
text. NIL when the member may not read that one."
  (let ((entry (find-entry snapshot *prompt-item*)))
    (flet ((trimmed (text) (string-trim '(#\Space #\Newline #\Return) text)))
      (when (and (eq :prompt (getf lesson :kind))
                 (member (getf lesson :state) '(:proposed :passed :failed))
                 entry (stringp (entry-value entry)))
        ;; both end in a line break: else the last line counts as another one
        (loop for change in (diff:diff-changes
                             (diff:compute-diff (diff:find-diff-engine :text)
                                                (format nil "~a~%" (trimmed (entry-value entry)))
                                                (format nil "~a~%" (trimmed (getf lesson :text)))
                                                :context 0))
              append (loop for (words lines) in (list (list "It takes out" (diff:change-before change))
                                                      (list "It adds" (diff:change-after change)))
                           for said = (trimmed (format nil "~{~a~}" lines))
                           unless (string= "" said)
                             collect (format nil "~a: ~a" words said)))))))

(defun lesson-nodes (snapshot id)
  (let ((lesson (find id (snapshot-lessons snapshot) :key (lambda (lesson) (getf lesson :id)))))
    (if (null lesson)
        (list (ui:text "There is no such suggestion for you to read." :key "none"))
        (destructuring-bind (&key kind expert text replaces cases reason by trial
                             &allow-other-keys)
            lesson
          (let* ((changes (loop for change in (prompt-changes snapshot lesson)
                                for index from 0
                                collect (ui:text change :key (format nil "change-~d" index))))
                 (decision (append (trial-nodes trial) (list (lesson-buttons lesson)))))
            (append
             (list (ui:text (format nil "Where it stands: ~a" (lesson-state-words lesson)) :key "state"))
             ;; a prompt is long: what is new in it comes first, and what can be done with it
             (and (eq :prompt kind) (append changes decision))
             (list (ui:text (format nil "~a suggests this ~(~a~) for ~a~@[, in place of ~a~]:"
                                    by kind expert replaces)
                            :key "what")
                   ;; not a code block: a long line of one is cut, and who accepts it reads all of it
                   (ui:text text :key "text")
                   (ui:text (format nil "~@[~a ~]It comes from the correction~p ~{~a~^, ~}."
                                    reason (length cases) cases)
                            :key "cases"))
             (and (not (eq :prompt kind)) decision)))))))
