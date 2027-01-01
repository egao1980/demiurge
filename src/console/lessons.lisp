(in-package #:demiurge/console)

;;; Lessons (docs/SPACE-S11.md): those that wait and what became of the others, and one of
;;; them with its trial. Who may do what with one is for the gate of the space.

(defparameter *trial-seconds* 300
  "A trial of a skill asks a model; it takes no longer.")

(defun try-a-lesson (space member id)
  "Returns how the trial went, a string."
  (let* ((lesson (improve:trial-lesson space member id :wall-clock *trial-seconds*))
         (failed (mapcar (lambda (failed) (getf failed :case))
                         (getf (getf lesson :trial) :failed))))
    (cond ((eq :passed (getf lesson :state)) (format nil "lesson ~d passed its trial" id))
          (failed (format nil "lesson ~d failed its trial at ~{~a~^, ~}" id failed))
          (t (format nil "lesson ~d failed its trial: it improves none of its cases" id)))))

(defun lesson-waits-p (lesson)
  (member (getf lesson :state) '(:proposed :passed)))

(defun lesson-status (state)
  (ecase state
    (:proposed :neutral) (:passed :info) (:failed :warn) (:accepted :ok)
    ((:rejected :retired) :neutral)))

(defun lessons-tab (snapshot)
  (ui:table (snapshot-lessons snapshot)
            (list (canvas:column "#" (lambda (lesson) (getf lesson :id)))
                  (canvas:column "State" (lambda (lesson) (string-downcase (getf lesson :state))))
                  (canvas:column "For" (lambda (lesson) (getf lesson :expert)))
                  (canvas:column "By" (lambda (lesson) (getf lesson :by)))
                  (canvas:column "Lesson" (lambda (lesson) (short-line (getf lesson :text)))))
            :key "lessons" :row-key (lambda (lesson) (getf lesson :id))
            :empty "No lessons for you to read."
            :on-activate '(show-lesson :id)))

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

(defun trial-nodes (trial)
  (if (null trial)
      (list (ui:text "Not tried yet." :key "trial"))
      (list*
       (ui:text (format nil "Tried by ~a. What a case scores without the lesson and with it:"
                        (getf trial :by))
                :key "trial")
       (ui:table (getf trial :scores)
                 (list (canvas:column "Case" #'first) (canvas:column "Without" #'second)
                       (canvas:column "With" #'third))
                 :key "scores" :row-key #'first)
       (loop for failed in (getf trial :failed)
             for name = (getf failed :case)
             collect (ui:text (format nil "~a: ~{~(~a~)~^, ~}. Expected ~a, got ~a."
                                      name (getf failed :why)
                                      (one-line (getf failed :expect))
                                      (one-line (getf failed :got)))
                              :key (format nil "failed ~a" name))))))

(defun lesson-nodes (snapshot id)
  (let ((lesson (find id (snapshot-lessons snapshot) :key (lambda (lesson) (getf lesson :id)))))
    (if (null lesson)
        (list (ui:text "There is no such lesson for you to read." :key "none"))
        (destructuring-bind (&key state kind expert text replaces cases reason by trial
                               decided-by note &allow-other-keys)
            lesson
          (append
           (list (ui:badge (format nil "~(~a~)~@[ by ~a~]~@[: ~a~]" state decided-by note)
                           :key "state" :status (lesson-status state))
                 (ui:text (format nil "A ~(~a~) for ~a, proposed by ~a~@[ in place of ~a~]."
                                  kind expert by replaces)
                          :key "what")
                 ;; not a code block: a long line of one is cut, and who accepts it reads all of it
                 (ui:text text :key "text")
                 (ui:text (format nil "~@[~a ~]Made from ~{~a~^, ~}." reason cases)
                          :key "cases"))
           (trial-nodes trial)
           (list (lesson-buttons lesson)))))))
