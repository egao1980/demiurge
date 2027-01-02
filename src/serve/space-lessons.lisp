(in-package #:demiurge/serve)

;;; The ops of the tool `space` for learning through review (docs/SPACE-S11.md). Who may do
;;; what is for the gate, which DEMIURGE/SPACE asks; here the arguments are read, and what
;;; the member may not read is left out.

(defun %lesson-state (state)
  (string-downcase state))

(defun %score-json (score)
  (if (integerp score) score (float score 1d0)))

(defun %omit-null (value)
  (or value :omit))

(defun %trial-json (trial)
  (mcp:json-object
   "by" (getf trial :by)
   "cases" (%json-list (getf trial :cases))
   "scores" (%json-list (loop for (case before after) in (getf trial :scores)
                              collect (mcp:json-object "case" case
                                                       "before" (%score-json before)
                                                       "after" (%score-json after))))
   "improves" (%json-list (getf trial :improves))
   "failed" (%json-list
             (loop for failed in (getf trial :failed)
                   for expect = (getf failed :expect)
                   collect (mcp:json-object
                            "case" (getf failed :case)
                            "why" (%json-list (mapcar #'string-downcase (getf failed :why)))
                            "expect" (%omit-null (and expect (%value-text expect)))
                            "got" (%omit-null (%value-text (getf failed :got))))))))

(defun %lesson-json (space member lesson)
  "LESSON, a plist of SPACE:SPACE-LESSONS. Who may act on it and not read it gets the number
and the state."
  (if (space:section-readable-p space member (getf lesson :entry))
      (mcp:json-object
       "id" (getf lesson :id)
       "state" (%lesson-state (getf lesson :state))
       "kind" (string-downcase (getf lesson :kind))
       "expert" (getf lesson :expert)
       "text" (getf lesson :text)
       "replaces" (%omit-null (getf lesson :replaces))
       "cases" (%json-list (getf lesson :cases))
       "reason" (%omit-null (getf lesson :reason))
       "by" (getf lesson :by)
       "trial" (if (getf lesson :trial) (%trial-json (getf lesson :trial)) :omit)
       "decidedBy" (%omit-null (getf lesson :decided-by))
       "note" (%omit-null (getf lesson :note)))
      (mcp:json-object "id" (getf lesson :id)
                       "state" (%lesson-state (getf lesson :state)))))

(defun %find-lesson (space id)
  (find id (space:space-lessons space) :key (lambda (lesson) (getf lesson :id))))

(defun %lessons-op (server space member arguments)
  (declare (ignore server))
  (let* ((name (%string-argument arguments "state"))
         (state (and name
                     (or (find name '(:proposed :passed :failed :accepted :rejected :retired)
                               :test #'string-equal)
                         (%bad-request "\"state\" is proposed, passed, failed, accepted, rejected or retired")))))
    (%data-result
     (mcp:json-object
      "lessons" (%json-list
                 (loop for lesson in (space:space-lessons
                                      space :state state
                                      :expert (%string-argument arguments "expert"))
                       when (space:section-readable-p space member (getf lesson :entry))
                         collect (%lesson-json space member lesson)))))))

(defun %case-readable-p (space member case)
  "A correction is an entry of the section rejections, with what its expert was given. The
case of an impasse is in the record of the impasse, and has what the section was to be."
  (flet ((readable-p (name)
           (space:section-readable-p space member name)))
    (if (uiop:string-prefix-p "correction/" (getf case :case))
        (readable-p "rejections")
        (and (readable-p (getf case :impasse)) (readable-p (getf case :section))))))

(defun %case-json (case)
  (mcp:json-object
   "case" (getf case :case)
   "section" (getf case :section)
   "given" (if (getf case :given)
               (%json-list (loop for (name value) in (getf case :given)
                                 collect (mcp:json-object
                                          "key" name
                                          "value" (%omit-null (%value-text value)))))
               :omit)
   "text" (%omit-null (getf case :text))
   "expect" (%omit-null (%value-text (getf case :expect)))
   "reason" (%omit-null (getf case :reason))
   "by" (%omit-null (getf case :by))
   "impasse" (%omit-null (getf case :impasse))))

(defun %find-expert-entry (space name)
  (find name (space:space-experts space)
        :key #'space:expert-entry-name :test #'string-equal))

(defun %cases-op (server space member arguments)
  "An expert that is not there has no cases, so nobody learns which there are."
  (declare (ignore server))
  (let ((expert (%string-argument arguments "expert")))
    (%data-result
     (mcp:json-object
      "cases" (%json-list
               (loop for case in (and (or (null expert) (%find-expert-entry space expert))
                                      (space:learning-cases space :expert expert))
                     when (%case-readable-p space member case)
                       collect (%case-json case)))))))

(defun %correct-op (server space member arguments)
  (let ((key (%string-argument arguments "key" :required t))
        (reason (%string-argument arguments "reason" :required t))
        (expect (%string-argument arguments "expect")))
    (let ((case (call-with-server-approvals
                 server space
                 (lambda ()
                   (apply #'space:correct-entry space member key reason
                          (and expect
                               (list :expect (wire.mcp:parse-section-value expect))))))))
      (%data-result (mcp:json-object "ok" t "case" (%omit-null case))))))

(defun %learned-resource (expert)
  (format nil "space/learned/~(~a~)" expert))

(defun %propose-op (server space member arguments)
  (let* ((name (%string-argument arguments "expert" :required t))
         (text (%string-argument arguments "text" :required t))
         (reason (%string-argument arguments "reason"))
         (replaces (%string-argument arguments "replaces"))
         (cases (%string-list-argument arguments "cases"))
         (expert (%find-expert-entry space name))
         (kind (and expert (space:expert-entry-kind expert))))
    ;; before anything is said about the expert
    (when (eq :forbid (%effect space member "propose" (%learned-resource name)))
      (%require server space member "propose" (%learned-resource name)))
    (when (and replaces (member kind '(:agent :assistant)))
      (%bad-request "only a rule replaces another"))
    (let ((id (call-with-server-approvals
               server space
               (lambda ()
                 (case kind
                   (:agent (space:propose-skill space member name text
                                                :cases cases :reason reason))
                   (:assistant (space:propose-prompt space member text
                                                     :cases cases :reason reason))
                   (t (space:propose-rule space member name text
                                          :cases cases :replaces replaces :reason reason)))))))
      (%data-result (%lesson-json space member (%find-lesson space id))))))

(defun %known-lesson (server space member arguments action)
  "The lesson the argument id names. Who may not read it, nor do ACTION about it, gets the
refusal of one that is not there."
  (let* ((id (or (%integer-argument arguments "id" 1 most-positive-fixnum nil)
                 (%bad-request "\"id\" is the number of a lesson")))
         (lesson (%find-lesson space id))
         (entry (format nil "space/lesson/~d" id)))
    (unless (or (space:section-readable-p space member entry)
                (and lesson
                     (or (equal member (getf lesson :by))
                         (not (eq :forbid (%effect space member action
                                                   (%learned-resource (getf lesson :expert))))))))
      (%require server space member :read entry))
    (or lesson (%bad-request "there is no such lesson: ~d" id))))

(defun %call-on-lesson (server space member lesson function)
  "The answer with what FUNCTION, called with the space, the member and the number of
LESSON, made of it."
  (%data-result
   (%lesson-json space member
                 (call-with-server-approvals
                  server space
                  (lambda () (funcall function space member (getf lesson :id)))))))

(defun %trial-op (server space member arguments)
  (let ((lesson (%known-lesson server space member arguments "trial"))
        (trials (%integer-argument arguments "trials" 1 20 1))
        (timeout (%integer-argument arguments "timeout" 1 3600 300)))
    (handler-case
        (%call-on-lesson server space member lesson
                         (lambda (space member id)
                           (improve:trial-lesson space member id :trials trials
                                                                 :wall-clock timeout)))
      (improve:trial-timeout ()
        (%bad-request "the trial was not done in ~d seconds" timeout)))))

(defun %accept-op (server space member arguments)
  "Whoever reaches a wire without authentication is the same member, so there a person who
proposed the lesson may be an agent."
  (let ((lesson (%known-lesson server space member arguments "accept")))
    (when (and (not (server-authenticates-p server))
               (equal member (getf lesson :by)))
      (%bad-request "a lesson of your own is accepted by a person the wire has authenticated; this one authenticates nobody"))
    (%call-on-lesson server space member lesson #'space:accept-lesson)))

(defun %close-lesson (server space member arguments function)
  (let ((reason (%string-argument arguments "reason" :required t)))
    (%call-on-lesson server space member
                     (%known-lesson server space member arguments "accept")
                     (lambda (space member id)
                       (funcall function space member id reason)))))

(defun %reject-op (server space member arguments)
  (%close-lesson server space member arguments #'space:reject-lesson))

(defun %retire-op (server space member arguments)
  (%close-lesson server space member arguments #'space:retire-lesson))
