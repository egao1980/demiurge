(in-package #:demiurge)

;;; Experts of kind :AGENT in a space (demiurge/space), and the one place
;;; that decides which tools an agent knowledge source is offered.

(defvar *board-experts-lock* (bt2:make-lock :name "demiurge board experts"))

(defvar *board-experts* (make-hash-table :test 'eq)
  "Root board -> alist from a KS name to (member-name . expert-domain): the
space expert that registered the KS on that board. Shared with KSAR worker
threads: do not rebind.")

(defun %ks-owner (blackboard ks)
  "The member name and the domain of the space expert that registered KS on
BLACKBOARD, or NIL."
  (let ((row (bt2:with-lock-held (*board-experts-lock*)
               (cdr (assoc (bb:ks-name ks)
                           (gethash (bb:find-root-bb blackboard) *board-experts*)
                           :test #'equal)))))
    (values (car row) (cdr row))))

(defun %note-ks-owner (blackboard ks member domain)
  (bt2:with-lock-held (*board-experts-lock*)
    (push (cons (bb:ks-name ks) (cons member domain))
          (gethash (bb:find-root-bb blackboard) *board-experts*))))

(defun %forget-ks-owners (blackboard member)
  "Drop the rows of MEMBER on BLACKBOARD. Returns the KS names they held."
  (let ((root (bb:find-root-bb blackboard)))
    (bt2:with-lock-held (*board-experts-lock*)
      (let* ((rows (gethash root *board-experts*))
             (mine (remove member rows :key #'cadr :test-not #'equal))
             (rest (remove member rows :key #'cadr :test #'equal)))
        (if rest
            (setf (gethash root *board-experts*) rest)
            (remhash root *board-experts*))
        (mapcar #'car mine)))))

;;; What a knowledge source is offered

(defun tool-grant-matches-p (grant tool-name)
  "Does GRANT name the tool TOOL-NAME (<capability>/<operation>)? A grant
names a tool by its full name, by its capability or by its operation."
  (let ((grant (string-downcase (string grant)))
        (slash (position #\/ tool-name)))
    (or (string= grant tool-name)
        (and slash
             (or (string= grant (subseq tool-name 0 slash))
                 (string= grant (subseq tool-name (1+ slash))))))))

(defun %space-member-for (space blackboard ks)
  "The member KS acts as in SPACE: the expert that registered it; the owner
of an anonymous space; otherwise its own name, which has no role."
  (cond ((%ks-owner blackboard ks))
        ((demiurge/space:space-anonymous-p space) "owner")
        (t (%ks-name-string ks))))

(defun %tool-offered-p (ks space member tool-name)
  (let ((grants (agent-ks-tool-grants ks)))
    (and (or (eq grants :unrestricted)
             (some (lambda (grant) (tool-grant-matches-p grant tool-name)) grants))
         (or (null space)
             (eq :permit
                 (policy-protocol:decision-effect
                  (demiurge/space:space-request space member :call tool-name)))))))

(defun %offered-tools (ks blackboard tools)
  "TOOLS narrowed to what KS is offered on BLACKBOARD: what its own tool
grants name and what the gate of the board's space permits its member to call.
A tool source is wrapped, so its tools pass the same test."
  (let* ((space (demiurge/space:board-space blackboard))
         (member (and space (%space-member-for space blackboard ks))))
    (flet ((offered-p (tool)
             (%tool-offered-p ks space member (llm:llm-tool-name tool))))
      (if (and (null space) (eq :unrestricted (agent-ks-tool-grants ks)))
          tools
          (loop for tool in tools
                if (not (agent:function-tool-p tool))
                  collect (agent:make-filtered-tool-source
                           tool
                           (lambda (context tool)
                             (declare (ignore context))
                             (offered-p tool)))
                else if (offered-p tool)
                       collect tool)))))

;;; START-EXPERT / STOP-EXPERT for kind :AGENT

(defun %expert-domain-name (expert)
  "The expert-domain an [[expert]] entry names: its bundle without the
version after @, or the entry's own name."
  (let ((bundle (demiurge/space:expert-entry-bundle expert)))
    (if bundle
        (subseq bundle 0 (position #\@ bundle))
        (demiurge/space:expert-entry-name expert))))

(defmethod demiurge/space:start-expert (space expert (kind (eql :agent)))
  "Register the knowledge sources of the expert-domain EXPERT names on the
board of SPACE, owned by the member EXPERT. A domain that is not registered
signals UNKNOWN-EXPERT."
  (let ((domain (require-expert (%expert-domain-name expert)))
        (board (demiurge/space:space-board space))
        (member (demiurge/space:expert-entry-name expert)))
    (when domain
      (dolist (ks (expert-ks-set domain))
        (when (bb:get-watcher board (bb:ks-name ks))
          (error 'invalid-expert
                 :message (format nil "expert ~s: a knowledge source named ~a is already on the board of the space"
                                  member (bb:ks-name ks)))))
      (dolist (ks (expert-ks-set domain))
        (%note-ks-owner board ks member domain)
        (%register-ks-on-board board ks domain)))
    expert))

(defmethod demiurge/space:stop-expert (space expert (kind (eql :agent)))
  (let ((board (demiurge/space:space-board space)))
    (dolist (name (%forget-ks-owners board (demiurge/space:expert-entry-name expert)))
      (bb:unregister-ks board name))
    expert))
