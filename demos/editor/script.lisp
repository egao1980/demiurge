(defpackage #:demiurge/editor-demo
  (:use #:cl)
  (:local-nicknames (#:llm #:llm-protocol)
                    (#:agent #:ai-agent-protocol))
  (:export #:register-model #:toplevel)
  (:documentation "The model of the demo: a script. What surrounds it is real."))

(in-package #:demiurge/editor-demo)

(defun use-tool (name &rest arguments)
  (let ((table (make-hash-table :test #'equal)))
    (loop for (key value) on arguments by #'cddr do (setf (gethash key table) value))
    (llm:make-llm-response
     :finish-reason :tool-calls
     :parts (list (llm:make-llm-tool-call-part :id name :name name :arguments table)))))

(defun tool-results (turn)
  (loop for part in (llm:llm-turn-parts turn)
        when (typep part 'llm:llm-tool-result-part)
          collect (princ-to-string (llm:llm-tool-result-part-content part))))

(defparameter *script*
  '(("why"
     . "ci-6 timed out and ci-7 ran out of memory, see #<item incidents>. The rules of the helper triage give one a retry and the other more memory: #<item verdicts>.")
    ("plan"
     . "I would write it down for everybody.
> write-entry plan \"Retry ci-6 once. Give ci-7 more memory, and then look at its heap.\"")
    ("release" . "> write-entry release \"1.4 goes out when ci-7 is green.\"")
    ("allow" . "> approve-request 1")
    ("notes" :read "notes.txt" "The notes say that ci-7 has failed since Monday. That is not in the space.")
    ("changelog" :write "CHANGELOG.md" "1.4: not released, ci-7 is red." "The changelog is done.")
    ("secret" :read "../secret.txt" "I may not read that one.")
    ("what did we" . "We wrote #<item plan> together, and looked at why two builds failed."))
  "What the person asks about, and what the model does then: an answer, or a file and then an
answer.")

(defun last-question (turns)
  "What the person asked: the end of what the model is shown."
  (let* ((text (or (llm:turn-text (find-if #'llm:turn-text turns :from-end t)) ""))
         (start (search " asks ==" text :from-end t)))
    (string-downcase (if start (subseq text start) text))))

(defun answer (turns)
  (let* ((results (tool-results (first (last turns))))
         (entry (find-if (lambda (entry) (search (first entry) (last-question turns))) *script*))
         (does (rest entry)))
    (cond ((null entry) "I have nothing on that. Ask why the builds failed, or for a plan.")
          ((stringp does) does)
          (results (first (last does)))
          ((eq :read (first does)) (use-tool "editor/read-file" "path" (second does)))
          (t (use-tool "editor/write-file" "path" (second does) "content" (third does))))))

(defun register-model ()
  "The expert-domain `house-model` that builds/space.toml names."
  (demiurge:register-expert
   (demiurge:make-expert-domain
    :name "house-model"
    :ks-set (list (demiurge:make-agent-ks
                   :name :house-model
                   :agent (agent:make-ai-agent
                           :name "house-model"
                           :backend (llm:make-mock-llm-backend
                                     :handler (lambda (backend turns &key &allow-other-keys)
                                                (declare (ignore backend))
                                                (let ((answer (answer turns)))
                                                  (if (stringp answer)
                                                      (llm:make-llm-response
                                                       :parts (list (llm:make-llm-text-part
                                                                     :text answer)))
                                                      answer))))))))))

(defun toplevel ()
  (register-model)
  (demiurge/acp:toplevel))
