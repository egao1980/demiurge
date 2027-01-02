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

(defun %tool-offered-p (ks space members tool-name)
  (let ((grants (if ks (agent-ks-tool-grants ks) :unrestricted)))
    (and (or (eq grants :unrestricted)
             (some (lambda (grant) (tool-grant-matches-p grant tool-name)) grants))
         (or (null space)
             (every (lambda (member)
                      (ds:tool-offered-p space member tool-name))
                    members)))))

(defclass gates-itself ()
  ()
  (:documentation "Mixin of a tool or tool source that asks the gate of a space
in each call, with the arguments."))

(defclass gated-tool-source (gates-itself agent:wrapper-tool-source)
  ((space :initarg :space :reader %gated-space)
   (members :initarg :members :reader %gated-members))
  (:documentation "The tools of INNER, each call asked at the gate of a space
for the member that makes it. What the policy says may change between the
offer and the call."))

(defun %require-call (space members name arguments &optional effects)
  (ds:call-with-approvals
   space (lambda ()
           (dolist (member members)
             (ds:require-space-permission space member :call name
                                                       :arguments arguments
                                                       :effects effects)))))

(defun %call-permitted-p (space member name resources)
  "May MEMBER call the tool NAME, which no source of ours runs, without asking? In a draft
the refusal is an intended call."
  (if (ds:draft-parent space)
      (handler-case (progn (ds:require-space-permission
                            space member :call name :arguments (list :resources resources))
                      t)
        (ds:space-forbidden () nil))
      (eq :permit (policy-protocol:decision-effect
                   (ds:space-request space member :call name)))))

(defmethod agent:invoke-tool-async ((source gated-tool-source) name arguments
                                    &key context callback error-callback)
  (declare (ignore context callback))
  (flet ((authorize ()
           (%require-call (%gated-space source) (%gated-members source) name arguments)))
    (if error-callback
        (handler-case (authorize)
          (ds:space-error (condition)
            (funcall error-callback condition)
            (return-from agent:invoke-tool-async nil)))
        (authorize))
    (call-next-method)))

(defclass recorded-tool (gates-itself agent:function-tool)
  ()
  (:documentation "A function tool whose calls go through
DEMIURGE/SPACE:SPACE-CALL-TOOL."))

(defun %recorded-tool (space member tool &optional delegators)
  "The function tool TOOL with each call made by MEMBER through the named space
SPACE: asked at the gate, where an ask waits for a person, recorded, and
replayed (docs/SPACE-S5G.md)."
  (let ((name (llm:llm-tool-name tool))
        (handler (agent:function-tool-handler tool))
        (effects (and (typep tool 'operation-tool) (%operation-tool-effects tool))))
    (make-instance
     'recorded-tool
     :name name
     :description (llm:llm-tool-description tool)
     :parameters (llm:llm-tool-parameters tool)
     :approval-required-p (agent:function-tool-approval-required-p tool)
     :permission-resources (agent:function-tool-permission-resources tool)
     :handler (lambda (arguments)
                (when delegators
                  (%require-call space delegators name arguments effects))
                (values (demiurge/space:space-call-tool
                         space member name arguments
                         (lambda (request-id)
                           (declare (ignore request-id))
                           (funcall handler arguments))
                         :effects effects
                         :wait-for-approval t))))))

(defvar *gated-by-source-p* nil
  "True while the permission of a tool that GATES-ITSELF is looked up.")

(defmethod agent:agent-permission :around (agent (source gates-itself) name arguments
                                           &key context)
  (declare (ignore agent name arguments context))
  (let ((*gated-by-source-p* t))
    (call-next-method)))

(defvar *turn-tool-filter* nil
  "Predicate inherited by nested agent offers and calls in this turn.")

(defmethod agent:collect-run-tools :around ((agent agent:ai-agent) &key context extra)
  (declare (ignore context extra))
  (if *turn-tool-filter*
      (remove-if-not *turn-tool-filter* (call-next-method) :key #'llm:llm-tool-name)
      (call-next-method)))

(defun call-with-gated-agent (space members request function)
  "Constrain intrinsic and handoff tools as well as the wrapped sources."
  (if (null space)
      (funcall function)
      (let ((outer agent:*permission-policy*)
            (parent *turn-tool-filter*)
            (tools (getf request :tools))
            (ks (getf request :ks))
            (intrinsic (when (getf request :ks)
                         (agent:collect-run-tools (agent-ks-agent (getf request :ks))))))
        (labels ((offered (name)
                   (and (or (null parent) (funcall parent name))
                        (or (find name (agent:list-agent-tools tools)
                                  :key #'llm:llm-tool-name :test #'equal)
                            ;; A KS also supplies the agent's own tools. They are
                            ;; already present in COLLECT-RUN-TOOLS, never add twice.
                            (and ks
                                 (%tool-offered-p ks space members name)
                                 (find name intrinsic
                                       :key #'llm:llm-tool-name :test #'equal)))))
                 (decide (name resources effect)
                   (if (and (offered name)
                            (or *gated-by-source-p*
                                (every (lambda (member)
                                         (%call-permitted-p space member name resources))
                                       members)))
                       (agent:permission-policy-effect outer name resources effect)
                       :deny)))
          (let ((agent:*permission-policy* #'decide)
                (*turn-tool-filter* #'offered))
            (funcall function))))))

(defun %offered-tools (ks space members tools &key acp)
  "TOOLS narrowed to what KS is offered on BLACKBOARD: what its own tool
grants name and what the gate of the board's space does not forbid its member
to call. In a space each call is put to the gate again. For ACP or a named space the
calls of a function tool are also recorded; those of an asynchronous tool and of
a tool source (GATED-TOOL-SOURCE) are not."
  (let* ((member (car members))
         (parent *turn-tool-filter*)
         (record-p (and space (or acp (not (demiurge/space:space-anonymous-p space))))))
    (flet ((offered-p (tool)
             (let ((name (llm:llm-tool-name tool)))
               (and (or (null parent) (funcall parent name))
                    (%tool-offered-p ks space members name))))
           (recorded-p (tool)
             (and record-p
                  (agent:function-tool-p tool)
                  (not (agent:function-tool-async-p tool)))))
      (if (and (null space) (eq :unrestricted (agent-ks-tool-grants ks)))
          tools
          (loop for tool in tools
                if (recorded-p tool)
                  when (offered-p tool)
                    collect (%recorded-tool space member tool (cdr members))
                  end
                else
                  collect (let ((offered (agent:make-filtered-tool-source
                                          tool
                                          (lambda (context tool)
                                            (declare (ignore context))
                                            (offered-p tool)))))
                            (if space
                                (make-instance 'gated-tool-source
                                               :inner offered :space space :members members)
                                offered)))))))

;;; START-EXPERT / STOP-EXPERT for kind :AGENT

(defun %expert-domain-name (expert)
  "The expert-domain an [[expert]] entry names: its bundle without the
version after @, or the entry's own name."
  (let ((bundle (demiurge/space:expert-entry-bundle expert)))
    (if bundle
        (subseq bundle 0 (position #\@ bundle))
        (demiurge/space:expert-entry-name expert))))

(defun %require-entry-domain (expert)
  "The expert-domain the [[expert]] entry EXPERT names, or UNKNOWN-EXPERT; after its SKIP
restart the expert is left out of the space (the SKIP-EXPERT restart of OPEN-SPACE)."
  (or (require-expert (%expert-domain-name expert))
      (let ((skip (find-restart 'demiurge/space:skip-expert)))
        (when skip
          (invoke-restart skip)))))

(defun space-expert-ks (space name)
  "The first agent knowledge source of the expert NAME of kind agent in SPACE, and as
second value its expert-domain. NIL for an expert that is not running or has none."
  (let* ((expert (and (member name (demiurge/space:space-running-experts space)
                              :test #'string=)
                      (find name (demiurge/space:space-experts space)
                            :key #'demiurge/space:expert-entry-name :test #'string=)))
         (domain (and expert
                      (member (demiurge/space:expert-entry-kind expert) '(:agent :assistant))
                      (find-expert (%expert-domain-name expert))))
         (ks (and domain (find-if #'agent-ks-p (expert-ks-set domain)))))
    (and ks (values ks domain))))

(defun space-expert-sections (space name)
  "The section the expert NAME of kind agent in SPACE takes a prompt from, and the
one it writes its answer to: those of its first agent knowledge source. NIL for
an expert that is not running or takes no prompt."
  (let ((ks (space-expert-ks space name)))
    (and ks (values (agent-ks-prompt-key ks) (agent-ks-result-key ks)))))

(defmethod demiurge/space:expert-case-sections (space expert (kind (eql :agent)))
  (multiple-value-bind (prompt result)
      (space-expert-sections space (demiurge/space:expert-entry-name expert))
    (if prompt
        (values (list prompt) (list result))
        (values '() '()))))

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
  (let ((domain (%require-entry-domain expert))
        (board (demiurge/space:space-board space))
        (member (demiurge/space:expert-entry-name expert)))
    (cond
      ((null domain) nil)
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

(defun %acp-by-its-domain (expert)
  "Why EXPERT cannot run in a draft when its expert-domain brings a harness over ACP, and the
manifest puts no other in its place; else NIL."
  (let ((domain (and (null (demiurge/space:expert-entry-harness expert))
                     (find-expert (%expert-domain-name expert)))))
    (and domain
         (some (lambda (ks)
                 (and (agent-ks-p ks) (typep (agent-ks-harness ks) 'acp-harness)))
               (expert-ks-set domain))
         "brings a program that is driven over ACP, with tools of its own that a draft cannot hold back")))

(defmethod demiurge/space:expert-draft-problem (space expert (kind (eql :agent)))
  (or (call-next-method) (%acp-by-its-domain expert)))

(defmethod demiurge/space:expert-draft-problem (space expert (kind (eql :reflection)))
  (or (call-next-method)
      (and (demiurge/space:expert-entry-bundle expert) (%acp-by-its-domain expert))))
