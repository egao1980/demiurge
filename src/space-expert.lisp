(in-package #:demiurge)

;;; Experts of kind :AGENT in a space (demiurge/space), and the one place
;;; that decides which tools an agent knowledge source is offered.

(defvar *board-experts-lock* (bt2:make-lock :name "demiurge board experts"))

(defvar *board-experts* (make-hash-table :test 'eq)
  "Root board -> alist from a KS name to (member-name . expert-domain): the
space expert that registered the KS on that board. Shared with KSAR worker
threads: do not rebind.")

(defun %ks-owner (blackboard ks)
  "The member name and the domain of the space expert KS runs for on
BLACKBOARD: the expert this thread acts as (%BIND-SPACE-EXPERT), which also
covers a knowledge source run by a wrapper registered under another name;
else the expert that registered a knowledge source of its name; or NIL."
  (let* ((rows (bt2:with-lock-held (*board-experts-lock*)
                 (gethash (bb:find-root-bb blackboard) *board-experts*)))
         (space (and rows (demiurge/space:board-space blackboard)))
         (acting (and space (demiurge/space:space-acting-member space)))
         (row (or (and acting (cdr (find acting rows :key #'cadr :test #'equal)))
                  (cdr (assoc (bb:ks-name ks) rows :test #'equal)))))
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

(defun %bind-space-expert (handler)
  "Have the KSAR handler HANDLER act as the space expert that registered the
activation's knowledge source, on the worker thread: what it writes to the
board of a named space is the expert's. KSAR workers do not inherit specials,
so the binding is made here and not around the scheduler. An activation of a
knowledge source no expert registered acts as nobody."
  (and handler
       (lambda (board ksar)
         (let* ((space (demiurge/space:board-space board))
                (member (and space
                             (not (demiurge/space:space-anonymous-p space))
                             (car (cdr (assoc (bb:ksar-watcher-id ksar)
                                              (bt2:with-lock-held (*board-experts-lock*)
                                                (gethash (bb:find-root-bb board)
                                                         *board-experts*))
                                              :test #'equal))))))
           (if member
               (demiurge/space:call-with-space-expert
                space member (lambda () (funcall handler board ksar)))
               (funcall handler board ksar))))))

;;; What a knowledge source is offered

(defun tool-grant-matches-p (grant tool-name)
  "Does GRANT name the tool TOOL-NAME (<capability>/<operation>)? A grant
names a tool by its full name, by its capability or by its operation. Case
does not count, on either side."
  (let ((grant (string grant))
        (slash (position #\/ tool-name)))
    (or (string-equal grant tool-name)
        (and slash
             (or (string-equal grant (subseq tool-name 0 slash))
                 (string-equal grant (subseq tool-name (1+ slash))))))))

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

(defun %recorded-tool (space member tool)
  "The function tool TOOL with each call made by MEMBER through the named space
SPACE: asked at the gate, recorded, and replayed (docs/SPACE-S5G.md)."
  (let ((name (llm:llm-tool-name tool))
        (handler (agent:function-tool-handler tool))
        (effects (and (typep tool 'operation-tool) (%operation-tool-effects tool))))
    (agent:make-function-tool
     :name name
     :description (llm:llm-tool-description tool)
     :parameters (llm:llm-tool-parameters tool)
     :approval-required-p (agent:function-tool-approval-required-p tool)
     :permission-resources (agent:function-tool-permission-resources tool)
     :handler (lambda (arguments)
                (values (demiurge/space:space-call-tool
                         space member name arguments
                         (lambda (request-id)
                           (declare (ignore request-id))
                           (funcall handler arguments))
                         :effects effects))))))

(defun %offered-tools (ks blackboard tools)
  "TOOLS narrowed to what KS is offered on BLACKBOARD: what its own tool
grants name and what the gate of the board's space permits its member to call.
A tool source is wrapped, so its tools pass the same test. In a named space the
calls of a function tool are recorded; those of an asynchronous tool and of a
tool source are not."
  (let* ((space (demiurge/space:board-space blackboard))
         (member (and space (%space-member-for space blackboard ks)))
         (record-p (and space (not (demiurge/space:space-anonymous-p space)))))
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
                       collect (if (and record-p (not (agent:function-tool-async-p tool)))
                                   (%recorded-tool space member tool)
                                   tool))))))

;;; START-EXPERT / STOP-EXPERT for kind :AGENT

(defun %expert-domain-name (expert)
  "The expert-domain an [[expert]] entry names: its bundle without the
version after @, or the entry's own name."
  (let ((bundle (demiurge/space:expert-entry-bundle expert)))
    (if bundle
        (subseq bundle 0 (position #\@ bundle))
        (demiurge/space:expert-entry-name expert))))

(defun %drop-space-expert (board member)
  "Take the knowledge sources of the expert MEMBER off BOARD and forget that
it owned them: nothing of the expert is left in the core, so the board is
not kept alive."
  (dolist (name (%forget-ks-owners board member))
    (when (bb:get-ks board name)
      (bb:unregister-ks board name))))

(defmethod demiurge/space:start-expert (space expert (kind (eql :agent)))
  "Register the knowledge sources of the expert-domain EXPERT names on the
board of SPACE, owned by the member EXPERT. A domain that is not registered
signals UNKNOWN-EXPERT; after its SKIP restart the expert is left out of the
space (the SKIP-EXPERT restart of OPEN-SPACE). A start that fails midway
takes back what it registered."
  (let ((domain (require-expert (%expert-domain-name expert)))
        (board (demiurge/space:space-board space))
        (member (demiurge/space:expert-entry-name expert)))
    (cond
      ((null domain)
       (let ((skip (find-restart 'demiurge/space:skip-expert)))
         (when skip
           (invoke-restart skip)))
       nil)
      (t
       (dolist (ks (expert-ks-set domain))
         (when (bb:get-watcher board (bb:ks-name ks))
           (error 'invalid-expert
                  :message (format nil "expert ~s: a knowledge source named ~a is already on the board of the space"
                                   member (bb:ks-name ks)))))
       (let ((started nil))
         (unwind-protect
              (progn
                (dolist (ks (expert-ks-set domain))
                  (%note-ks-owner board ks member domain)
                  (%register-ks-on-board board ks domain))
                (setf started t))
           (unless started
             (%drop-space-expert board member))))
       expert))))

(defmethod demiurge/space:stop-expert (space expert (kind (eql :agent)))
  (%drop-space-expert (demiurge/space:space-board space)
                      (demiurge/space:expert-entry-name expert))
  expert)
