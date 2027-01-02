(in-package #:demiurge/serve)

;;; Drafts over the tool `space` (docs/DRAFTS.md, sections 9 and 17): the argument draft of
;;; the section ops, and the op draft. A draft the member may not read is answered as a number
;;; that never was, and the gate is asked the same for both.

(defparameter *ops-in-a-draft* '("list" "read" "write" "remove" "update" "history" "ask")
  "The ops that take the argument draft. Any other one refuses it: it would be done in the
space, and who asked thinks it is not.")

(defparameter *draft-experts-timeout* 60
  "Seconds a write in a draft waits for the experts of the draft.")

(defun %known-draft (space member arguments)
  "The number of the draft ARGUMENTS name, which MEMBER may see."
  (let ((id (or (%integer-argument arguments "draft" 1 most-positive-fixnum nil)
                (%bad-request "\"draft\" is the number of a draft; op draft with do list names yours"))))
    (unless (space:draft-readable-p space member id)
      (%bad-request "there is no draft ~d for you" id))
    id))

(defun %work-off (draft)
  "Let the experts of DRAFT work: no scheduler does that in a draft. True when they are done."
  (handler-case (progn (%run-experts draft *draft-experts-timeout*) t)
    (bb:scheduler-timeout () nil)))

(defun %call-in-draft (server space member arguments function)
  "The answer of FUNCTION, one of *OPS-IN-A-DRAFT*, in the draft ARGUMENTS name. After a
write the experts of the draft have run."
  (let ((op (%argument arguments "op")))
    (unless (member op *ops-in-a-draft* :test #'string=)
      (%bad-request "op ~a takes no draft; ~{~a~^, ~} do" op *ops-in-a-draft*))
    (let ((draft (space:draft-space space (%known-draft space member arguments))))
      (when (%argument arguments "workspace")
        (%bad-request "a draft has no workspaces: leave out \"workspace\" or \"draft\""))
      (let ((result (funcall function server draft member arguments)))
        (if (or (not (member op '("write" "remove" "update") :test #'string=))
                (eq t (gethash "isError" result))
                (%work-off draft))
            result
            (%data-result (mcp:json-object "ok" t "experts" "still at work")))))))

;;; A draft as JSON

(defun %when-text (time)
  (if time (- time +unix-epoch+) :omit))

(defun %shown-value (plist field name)
  "The members of a JSON object for FIELD of PLIST, a value, when it is there. One that has no
text is said to be there."
  (if (get-properties plist (list field))
      (let ((text (%value-text (getf plist field))))
        (if text
            (list name text)
            (list (format nil "~aNotShown" name) t)))
      '()))

(defun %draft-change-json (change)
  (apply #'mcp:json-object
         "key" (getf change :key)
         "op" (string-downcase (getf change :kind))
         "by" (let ((by (getf change :by)))
                (if (listp by) (%json-list by) by))
         "new" (or (getf change :new) :omit)
         ;; the policy asks about that write: whoever accepts the draft is asked
         "asked" (or (getf change :asked) :omit)
         ;; the journal hid a secret in it: it has to be written again
         "lost" (or (getf change :lost) :omit)
         "withheld" (or (getf change :withheld) :omit)
         (append (%shown-value change :value "value")
                 (%shown-value change :was "was"))))

(defun %intended-json (call)
  (mcp:json-object "id" (getf call :id)
                   "tool" (getf call :tool)
                   "by" (getf call :by)
                   "at" (%when-text (getf call :at))
                   ;; nothing that the draft changed led to it
                   "asInSpace" (if (getf call :as-in-space) t :omit)
                   "arguments" (if (get-properties call '(:arguments))
                                   (let ((arguments (getf call :arguments)))
                                     (or (%value-text arguments)
                                         (handler-case (json:encode arguments)
                                           (error () :omit))))
                                   :omit)))

(defun %cost-json (cost)
  "What the models used in a draft. HIDDEN: who asks may not read all that they were given."
  (flet ((given (field)
           (or (getf cost field) :omit)))
    (mcp:json-object "turns" (getf cost :turns)
                     "input" (given :input)
                     "output" (given :output)
                     "unknown" (given :unknown)
                     "hidden" (given :hidden))))

(defun %seen-text (draft)
  "What DRAFT, a plist of DRAFT-CHANGES, was made from, as do accept takes it: the state of the
draft and that of the space, as one value, so that nobody can send the one without the other."
  (format nil "~d-~d" (getf draft :seen) (getf draft :space-seen)))

(defun %seen-argument (arguments)
  "The two states in the argument seen."
  (let* ((text (%argument arguments "seen"))
         (parts (and (stringp text) (uiop:split-string text :separator "-"))))
    (unless (and (= 2 (length parts))
                 (every (lambda (part) (and (string/= "" part) (every #'digit-char-p part))) parts))
      (%bad-request "\"seen\" is the text that do show answered as seen, two numbers with a - between them, sent as it is: the draft and the space as you have looked at them. Nothing was done; look with do show"))
    (values-list (mapcar #'parse-integer parts))))

(defun %draft-json (draft)
  "DRAFT, a plist of SPACE-DRAFTS, DRAFT-CHANGES or DRAFT-RECORD."
  (flet ((objects (function items)
           (%json-list (mapcar function items)))
         (given (field)
           (or (getf draft field) :omit))
         (listed (field)
           (if (getf draft field) (%json-list (getf draft field)) :omit)))
    (apply #'mcp:json-object
           "draft" (getf draft :id)
           "title" (given :title)
           "by" (getf draft :by)
           "state" (string-downcase (getf draft :state))
           "openedAt" (%when-text (getf draft :opened))
           "note" (given :note)
           "askedFor" (if (getf draft :asked-for)
                          (objects (lambda (asked)
                                     (mcp:json-object "by" (getf asked :by)
                                                      "at" (%when-text (getf asked :at))
                                                      "text" (getf asked :text)))
                                   (getf draft :asked-for))
                          :omit)
           "experts" (listed :experts)
           "lessons" (listed :lessons)
           "decidedBy" (given :decided-by)
           "decidedAt" (%when-text (getf draft :decided))
           "reason" (given :reason)
           (append
            (and (get-properties draft '(:changes))
                 (list "changes" (objects #'%draft-change-json (getf draft :changes))
                       "hidden" (getf draft :hidden)
                       "intended" (objects #'%intended-json (getf draft :intended))
                       "cost" (if (getf draft :cost) (%cost-json (getf draft :cost)) :omit)))
            ;; of one that is open, and was looked at: SPACE-DRAFTS has another :SEEN
            (and (get-properties draft '(:follows))
                 (list "seen" (%seen-text draft)
                       "follows" (objects #'%draft-change-json (getf draft :follows))
                       "moved" (%json-list (getf draft :moved))
                       "behind" (%json-list (getf draft :behind))
                       "hiddenBehind" (getf draft :hidden-behind)))))))

;;; What do is

(defun %list-drafts (server space member arguments)
  (declare (ignore server))
  (let* ((name (%string-argument arguments "state"))
         (states '(:open :ready :expired :accepted :rejected))
         (state (and name
                     (or (find name states :test #'string-equal)
                         (%bad-request "\"state\" of a draft is ~{~(~a~)~^, ~}" states)))))
    (mcp:json-object
     "drafts" (%json-list (mapcar #'%draft-json
                                  (space:space-drafts space :state state :member member))))))

(defun %named-experts (space member arguments)
  "The argument experts. Whom the policy lets name one is told what is wrong with it. Anybody
else is told the same of each name, whether the space has such an expert or not, and not which
rule says so: a rule can be for one expert."
  (let ((names (%string-list-argument arguments "experts")))
    (dolist (name names names)
      (when (eq :forbid (%effect space member "ask-model" (format nil "expert/~a" name)))
        (%bad-request "you may not have ~s asked in a draft, or there is no such expert. One that asks no model runs in every draft and is not named"
                      name)))))

(defun %named-lessons (server space member arguments)
  "The argument lessons. OPEN-DRAFT asks whether MEMBER may try each."
  (let ((ids (%argument arguments "lessons")))
    (unless (and (typep ids '(or list vector))
                 (not (stringp ids))
                 (every (lambda (id) (typep id '(integer 1))) ids))
      (%bad-request "\"lessons\" is an array of numbers of lessons"))
    (map nil (lambda (id) (%require-known-lesson server space member id "trial")) ids)
    (coerce ids 'list)))

(defun %open-draft (server space member arguments)
  (let* ((title (%string-argument arguments "title" :required t))
         (experts (%named-experts space member arguments))
         (lessons (%named-lessons server space member arguments))
         (id (space:open-draft space member :title title :experts experts :lessons lessons))
         ;; they look at what it starts with now, and not at the first write
         (done-p (%work-off (space:draft-space space id)))
         (content (%draft-json (find id (space:space-drafts space :member member)
                                     :key (lambda (draft) (getf draft :id))))))
    (unless done-p
      (setf (gethash "stillAtWork" content) t))
    content))

(defun %show-draft (space member id arguments)
  (declare (ignore arguments))
  (%draft-json (handler-case (space:draft-changes space member id)
                 (space:draft-not-open () (space:draft-record space member id)))))

(defun %ready-draft (space member id arguments)
  (%draft-json (space:ready-draft space member id (%string-argument arguments "note" :required t))))

(defun %close-draft (space member id arguments)
  (declare (ignore arguments))
  (space:close-draft space member id)
  (mcp:json-object "ok" t))

(defun %accept-draft (space member id arguments)
  (multiple-value-bind (seen space-seen) (%seen-argument arguments)
    (space:accept-draft space member id :seen seen :space-seen space-seen)
    (%draft-json (space:draft-record space member id))))

(defun %reject-draft (space member id arguments)
  (%draft-json (space:reject-draft space member id (%string-argument arguments "reason" :required t))))

(defun %return-draft (space member id arguments)
  (%draft-json (space:return-draft space member id (%string-argument arguments "reason" :required t))))

(defun %choices (arguments)
  "The argument choices, as (KEY-NAME RESTART . ARGUMENTS) for each section."
  (let ((choices (%argument arguments "choices")))
    (unless (or (null choices) (hash-table-p choices))
      (%bad-request "\"choices\" is an object: a section key to \"draft\", \"space\" or {\"value\": ...}"))
    (loop for key being the hash-keys of (or choices (make-hash-table)) using (hash-value choice)
          for value = (and (hash-table-p choice) (gethash "value" choice))
          collect (cons key
                        (cond ((equal choice "draft") (list 'space:use-draft))
                              ((equal choice "space") (list 'space:use-space))
                              ((stringp value)
                               (list 'use-value (wire.mcp:parse-section-value value)))
                              (t (%bad-request "the choice for ~s is \"draft\", \"space\" or {\"value\": the text of a value}"
                                               key)))))))

(defun %conflict-result (conflict experts)
  "MEMBER may read its section: a conflict in another one is a DRAFT-ERROR with their number.
EXPERTS are those the refresh may ask when it is done."
  (%data-result
   (mcp:json-object
    "error" (format nil "~a was changed in the draft and in the space; nothing was done. Say in \"choices\" which holds"
                    (space:draft-conflict-key conflict))
    "mayAsk" (if experts (%json-list experts) :omit)
    "conflict" (apply #'mcp:json-object
                      "key" (space:draft-conflict-key conflict)
                      "by" (or (space:draft-conflict-by conflict) :omit)
                      "removedInDraft" (or (eq :remove (space:draft-conflict-kind conflict)) :omit)
                      "removedInSpace" (or (space:draft-conflict-removed-p conflict) :omit)
                      (append
                       (and (eq :write (space:draft-conflict-kind conflict))
                            (%shown-value (list :value (space:draft-conflict-value conflict))
                                          :value "draftValue"))
                       (and (not (space:draft-conflict-removed-p conflict))
                            (%shown-value (list :value (space:draft-conflict-space-value conflict))
                                          :value "spaceValue")))))
   :is-error t))

(defun %counterexample-text (space member checker counterexample failed-p)
  "What MEMBER is told of what CHECKER found. It can have in it what the checker read."
  (cond ((not (space:checker-readable-p space member checker))
         "it reads a section that you may not read, so what it found is not shown")
        ;; what went wrong inside a checker is not for the client
        (failed-p "the checker failed")
        (t (and counterexample (princ-to-string counterexample)))))

(defun %refresh-draft (space member id arguments)
  "All choices are made before anything is done: a conflict without one is the answer. It says
which experts a refresh may ask, whether it was done or not."
  (let* ((choices (%choices arguments))
         (unused (mapcar #'first choices))
         (experts (getf (space:draft-record space member id) :experts))
         (after (handler-bind
                    ((space:draft-conflict
                       (lambda (conflict)
                         (let* ((key (space:draft-conflict-key conflict))
                                (choice (rest (assoc key choices :test #'string=))))
                           (unless choice
                             (throw 'draft-answer (%conflict-result conflict experts)))
                           (setf unused (remove key unused :test #'string=))
                           (apply #'invoke-restart (find-restart (first choice) conflict)
                                  (rest choice))))))
                  (space:refresh-draft space member id)))
         (content (%draft-json after)))
    (setf (gethash "refused" content)
          (%json-list
           (loop for refusal in (getf after :refused)
                 for checker = (getf refusal :checker)
                 collect (mcp:json-object
                          "key" (getf refusal :key)
                          "checker" checker
                          "found" (or (%counterexample-text space member checker
                                                            (getf refusal :counterexample)
                                                            (getf refusal :failed))
                                      :omit)))))
    (when experts
      (setf (gethash "mayAsk" content) (%json-list experts)))
    (when unused
      (setf (gethash "unused" content) (%json-list unused)))
    content))

;;; The op draft

(defparameter *draft-acts*
  '(("open" %open-draft) ("list" %list-drafts)
    ("show" %show-draft) ("ready" %ready-draft) ("refresh" %refresh-draft) ("close" %close-draft)
    ("accept" %accept-draft :decides) ("reject" %reject-draft :decides)
    ("return" %return-draft :decides))
  "What the argument do can be, and its function: of (server space member arguments) for open
and list, of (space member id arguments) for what is about one draft. :DECIDES, only for a
member the wire authenticated.")

(defun %call-draft-act (server space member arguments act)
  (destructuring-bind (name function &optional decides) act
    ;; before anything else: everybody on that wire is the same member, its authors too
    (when (and decides (not (server-authenticates-p server)))
      (%bad-request "a draft is decided by a member the wire has authenticated; this one authenticates nobody"))
    (when (and (string/= name "open")
               (or (%argument arguments "experts") (%argument arguments "lessons")))
      (%bad-request "experts and lessons are named when a draft is opened; do ~a takes none" name))
    (if (member name '("open" "list") :test #'string=)
        (call-with-server-approvals server space
                                    (lambda () (funcall function server space member arguments)))
        (let ((id (%known-draft space member arguments)))
          (call-with-server-approvals server space
                                      (lambda () (funcall function space member id arguments)))))))

(defun %draft-op (server space member arguments)
  (let* ((name (%string-argument arguments "do" :required t))
         (act (or (assoc name *draft-acts* :test #'string=)
                  (%bad-request "\"do\" is one of ~{~a~^, ~}" (mapcar #'first *draft-acts*)))))
    (flet ((readable (key)
             (%name-if-readable space member (%key-text key))))
      (catch 'draft-answer
        (handler-case (%data-result (%call-draft-act server space member arguments act))
          ;; the number it is at now is not told: with it one would accept without a look
          (space:draft-changed ()
            (%error-result "the draft, or what it is about in the space, is not what you have looked at; nothing was done. Show it again"))
          (space:draft-behind (condition)
            (%data-result
             (mcp:json-object
              "error" "the space moved since the draft was begun; nothing was accepted. Use do refresh, and look at it again"
              "behind" (%json-list (space:draft-behind-sections condition))
              "hiddenBehind" (space:draft-behind-hidden condition))
             :is-error t))
          ((or space:section-check-failed space:section-check-stale space:section-check-required)
              (condition)
            (%check-error-result space member condition (readable (%checked-key condition))))
          (space:section-schema-error (condition)
            (%error-result (format nil "the value~@[ for ~s~] does not fit its schema; nothing was done"
                                   (readable (space:section-schema-error-key condition)))))
          (space:space-forbidden (refusal)
            (let* ((write-p (string= "write" (space:space-forbidden-action refusal)))
                   (key (and write-p (%name-if-readable space member
                                                        (space:space-forbidden-resource refusal)))))
              (%refused-result (list (list "draft" key))
                               (if (or key (not write-p))
                                   (princ-to-string refusal)
                                   "a section of the draft may not be written")))))))))
