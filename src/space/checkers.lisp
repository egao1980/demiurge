(in-package #:demiurge/space)

;;; Propose and verify (docs/SPACE-S5F.md): what a member that may be a model
;;; writes to a section with checkers is a proposal, kept in a workspace of its
;;; own, and is committed when every checker accepts it. The checkers run with no
;;; lock held; the commit sees to it that what they read is still there.

(defparameter *check-rounds* 5
  "How often a proposal is checked, because what its checkers read changed
meanwhile, before SECTION-CHECK-STALE.")

(defun checker-readable-p (space member name)
  "May MEMBER be shown what the checker NAME of SPACE says of a value? It can say in its
counterexample what it read: only who may read all that it watches, without asking anybody."
  (let ((checker (find name (space-checkers space) :key #'checker-name :test #'equal)))
    (and checker
         (every (lambda (key) (section-readable-p space member key))
                (checker-watch checker)))))

(defun %needs-check-p (space member section)
  "Does a write of MEMBER (a member or a name) to SECTION wait for its checkers?
What a person enters, a function computes or rules derive does not."
  (and section
       (section-checkers section)
       (not (member (%member-origin space (%member-name member))
                    '(:entered :computed :derived)))))

(defun %require-no-check (space changes)
  "Refuse an update of the root board of SPACE that writes a value its checkers
have not seen. For the section-write interceptor: the board's lock is held, so
nothing is checked here."
  (let ((writer (%writer space)))
    (when (eq :member (car writer))
      (dolist (change changes)
        (when (and (eq :write (blackboard-protocol:section-change-kind change))
                   (%needs-check-p space (cdr writer)
                                   (find-section space (%change-name change))))
          (error 'section-check-required
                 :space space
                 :key (blackboard-protocol:section-change-key change)
                 :member (%member-name (cdr writer))))))))

;;; What the checkers read

(defun %read-versions (board keys)
  "The sections KEYS of BOARD, all read at one moment: a list of (KEY VALUE EVENT
BOUND-P)."
  (blackboard-protocol:update-sections
   board
   (lambda (sections)
     (mapcar (lambda (key)
               (list key
                     (blackboard-protocol:read-section sections key)
                     (values (blackboard-journal:section-last-event board key))
                     (and (blackboard-protocol:section-bound-p sections key) t)))
             keys))))

(defun %versions-hold-p (board sections versions)
  "Do the sections still have VERSIONS? SECTIONS is the update under way."
  (loop for (key nil event bound) in versions
        always (and (eql event (values (blackboard-journal:section-last-event board key)))
                    (eq bound (and (blackboard-protocol:section-bound-p sections key) t)))))

;;; A proposal on the board: a workspace with the value, and its state

(defparameter *proposal-key* :space/proposal
  "The instance's section of a proposal's workspace.")

(defun %proposal-name (author name)
  (format nil "proposal/~a/~a" author name))

(defun %fork-proposal (space board author name)
  "A new workspace for what AUTHOR proposes for the section NAME, in place of
the one of an earlier proposal."
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (let* ((workspace-name (%proposal-name author name))
           (earlier (blackboard-protocol:get-workspace board workspace-name)))
      (when earlier
        (blackboard-protocol:discard-workspace earlier))
      (blackboard-protocol:fork-workspace board workspace-name))))

(defun %drop-proposal (board workspace)
  (when (eq workspace (blackboard-protocol:get-workspace
                       board (blackboard-protocol:workspace-name workspace)))
    (blackboard-protocol:discard-workspace workspace)))

(defun %note-proposal (space workspace author name value state checks)
  (%as-instance (space)
    (blackboard-protocol:update-sections
     (blackboard-protocol:workspace-blackboard workspace)
     (list (list :write (%section-keyword name) value)
           (list :write *proposal-key*
                 (list :author author :entry name :state state :checks checks))))))

(defun %note-refusal (space workspace author name value checks)
  "Keep the refusal with the proposal. A counterexample the journal cannot write
down is kept as its text."
  (flet ((note (checks)
           (%note-proposal space workspace author name value :refused checks)))
    (handler-case (note checks)
      (task-protocol:task-serialization-error ()
        (let ((refusal (copy-list (first (last checks)))))
          (setf (getf refusal :counterexample)
                (princ-to-string (getf refusal :counterexample)))
          (note (append (butlast checks) (list refusal))))))))

(defun space-proposals (space)
  "What was proposed for the checked sections of SPACE and is not committed: a
list of plists, by section and author.

  :ENTRY   the name of the section
  :AUTHOR  the member who proposed it
  :VALUE   the value, merged by the section's rule
  :STATE   :PENDING, its checkers have not answered, or :REFUSED
  :CHECKS  the verdicts, as in ENTRY-JUSTIFICATION; the one that refused has its
           :COUNTEREXAMPLE

A member has one proposal for a section: the next one takes its place, and it
goes when one is accepted. Like ENTRY-JUSTIFICATION it asks no gate."
  (let ((board (%require-open space)))
    (sort
     (loop for workspace in (blackboard-protocol:list-workspaces board)
           for its-board = (blackboard-protocol:workspace-blackboard workspace)
           for note = (blackboard-protocol:read-section its-board *proposal-key*)
           for entry = (getf note :entry)
           ;; a workspace forked from a proposal sees its sections too
           when (and note
                     (equal (blackboard-protocol:workspace-name workspace)
                            (%proposal-name (getf note :author) entry)))
             collect (list :entry entry
                           :author (getf note :author)
                           :value (blackboard-protocol:read-section
                                   its-board (%section-keyword entry))
                           :state (getf note :state)
                           :checks (%shown-checks space (getf note :checks))))
     #'string<
     :key (lambda (proposal)
            (format nil "~a ~a" (getf proposal :entry) (getf proposal :author))))))

;;; Checking

(defun %ask-checker (space section checker value inputs)
  "Does CHECKER accept VALUE for SECTION, with INPUTS, the values of what it watches?
Second value: the counterexample, when it does not."
  (%in-draft (space)
             (if (checker-function checker)
                 (apply (find-section-checker (checker-function checker)) value inputs)
                 (%check-proposal space section checker value inputs))))

(defun %run-checker (space section checker value versions)
  "The verdict of CHECKER on VALUE for SECTION, as it is kept: (:CHECKER name :VERDICT
verdict :FROM references), a refusal with its :COUNTEREXAMPLE. Second value: the
error, when the checker failed. A checker that cannot answer does not accept."
  (let* ((inputs (mapcar (lambda (key) (assoc key versions)) (checker-watch checker)))
         (missing (find-if-not #'fourth inputs)))
    (labels ((verdict (verdict &rest rest)
               (list* :checker (checker-name checker)
                      :verdict verdict
                      :from (loop for (key nil event) in inputs
                                  collect (list (%lower key) event))
                      rest))
             (refuse (counterexample)
               (verdict :refused :counterexample counterexample)))
      (if missing
          (refuse (format nil "it reads ~s, which is not on the board"
                          (%lower (first missing))))
          (handler-case
              (multiple-value-bind (accepted counterexample)
                  (%ask-checker space section checker value (mapcar #'second inputs))
                (if accepted
                    (verdict :accepted)
                    (refuse counterexample)))
            (error (c)
              (values (refuse (format nil "the checker failed: ~a" c)) c)))))))

(defun %run-checkers (space section checkers value versions)
  "The verdicts of CHECKERS on VALUE for SECTION, up to the first refusal. Second
value: that refusal, or NIL. Third: the error, when that checker failed."
  (let ((checks '()))
    (dolist (checker checkers (nreverse checks))
      (multiple-value-bind (check cause) (%run-checker space section checker value versions)
        (push check checks)
        (when (eq :refused (getf check :verdict))
          (return (values (nreverse checks) check cause)))))))

(defun %commit-checked (space board member name value versions grounds
                        &optional (holds (constantly t)))
  "Write VALUE, which the checkers accepted, unless a section of VERSIONS has
changed since, or HOLDS says no of the update. Returns true when it is written."
  ;; a policy accepted while the checkers ran holds; an ask was answered
  (when (eq :forbid (policy-protocol:decision-effect
                     (space-request space member :write name)))
    (require-space-permission space member :write name))
  (bordeaux-threads-2:with-recursive-lock-held ((%space-lock space))
    (unless (eq board (%space-board space))
      (error 'space-not-open :space space))
    (let ((*grounds* (cons name grounds)))
      (%call-as space :decided member
                (lambda ()
                  (blackboard-protocol:update-sections
                   board
                   (lambda (sections)
                     (when (and (%versions-hold-p board sections versions)
                                (funcall holds sections))
                       (blackboard-protocol:write-section
                        sections (%section-keyword name) value)
                       t))))))))

(defun %check-and-commit (space board member section value references merge
                          &key grounds (holds (constantly t)))
  "One proposal: check VALUE and commit it. Returns the stored value, or signals
and leaves the proposal on the board. GROUNDS are more of its justification; HOLDS
is asked at the commit, with the update, whether they are still there."
  (let* ((key (section-key section))
         (name (%lower key))
         (author (%member-name member))
         (checkers (loop for checker in (section-checkers section)
                         collect (find checker (space-checkers space)
                                       :key #'checker-name :test #'string=)))
         (inputs (remove-duplicates (mapcan (lambda (checker)
                                              (copy-list (checker-watch checker)))
                                            checkers)))
         ;; what is there counts only when it goes into the value proposed
         (rule (and merge
                    (string/= "overwrite" (section-merge section))
                    (find-merge-rule (section-merge section))))
         (workspace nil))
    (loop repeat *check-rounds*
          do (let* ((versions (%read-versions board (if rule (cons key inputs) inputs)))
                    (proposed (if rule
                                  (funcall rule (second (first versions)) value)
                                  value)))
               (%check-section-schema space section key proposed)
               (unless workspace
                 (setf workspace (%fork-proposal space board author name)))
               (%note-proposal space workspace author name proposed :pending '())
               (multiple-value-bind (checks refusal cause)
                   (%run-checkers space section checkers proposed versions)
                 (when refusal
                   (%note-refusal space workspace author name proposed checks)
                   (error 'section-check-failed
                          :space space :key key :value proposed :member author
                          :checker (getf refusal :checker)
                          :counterexample (getf refusal :counterexample)
                          :cause cause))
                 (when (%commit-checked space board member name proposed versions
                                        (list* :checks checks
                                               (append grounds
                                                       (and references
                                                            (list :support references))))
                                        holds)
                   (%drop-proposal board workspace)
                   (return proposed))))
          finally (error 'section-check-stale :space space :key key))))

(defun %propose (space member key value
                 &key support (merge t) grounds (holds (constantly t)))
  "Write VALUE to the checked section KEY of SPACE as MEMBER when its checkers
accept it. MERGE: apply the merge rule of the section. Returns the stored value,
NIL after ABANDON."
  (let* ((name (%lower key))
         (board (%require-open space))
         (section (find-section space name)))
    (loop
      (require-space-permission space member :write name :arguments (list :write value))
      (let ((references (%check-support space member name support)))
        (restart-case
            (return (%check-and-commit space board member section value
                                       references merge :grounds grounds :holds holds))
          (revise (new-value)
            :report (lambda (stream)
                      (format stream "Propose another value for section ~s." name))
            :interactive (lambda ()
                           (format *query-io* "~&A value (not evaluated): ")
                           (finish-output *query-io*)
                           (list (read *query-io*)))
            (setf value new-value))
          (abandon ()
            :report (lambda (stream)
                      (format stream "Take the proposal for section ~s back." name))
            (let ((workspace (blackboard-protocol:get-workspace
                              board (%proposal-name (%member-name member) name))))
              (when workspace
                (blackboard-protocol:discard-workspace workspace)
                (%look-for-impasses space)))
            (return nil)))))))

(defun write-checked-section (board key value &key grounds)
  "BLACKBOARD-PROTOCOL:WRITE-SECTION for a knowledge source that may write what a
model said. On the board of a space, where the member this thread acts as
(CALL-WITH-SPACE-EXPERT) writes to a section with checkers, VALUE is proposed,
and written when they accept it: see SPACE-WRITE for the conditions. No merge
rule is applied. Any other write is a plain one, in a workspace too. GROUNDS, from
ANSWER-GROUNDS, says what VALUE was worked out from. Returns VALUE."
  (let* ((space (board-space board))
         (writer (and space (%writer space))))
    (if (and space
             (eq board (%space-board space))
             (eq :member (car writer))
             (%needs-check-p space (cdr writer) (find-section space key)))
        (%propose space (cdr writer) key value :merge nil :grounds grounds)
        (let ((*grounds* (if grounds (cons (%lower key) grounds) *grounds*)))
          (blackboard-protocol:write-section board key value)))))
