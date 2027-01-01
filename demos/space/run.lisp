;;;; The space runtime at work: a person, an agent and an expert on one board.
;;;; How to run it: demos/space/README.md. No network, no real model.

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge"))

(defpackage #:demiurge/space/demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:policy #:policy-protocol)
                    (#:bb #:blackboard-protocol)
                    (#:llm #:llm-protocol)
                    (#:agent #:ai-agent-protocol)))

(in-package #:demiurge/space/demo)

(defparameter *source* (merge-pathnames "cl-stack/" (uiop:pathname-directory-pathname *load-truename*))
  "The space directory of the demo. It is copied, never opened.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun say-indented (text &optional (first "       ") (rest first))
  "Print the lines of TEXT, the first after FIRST and the others after REST."
  (loop for line in (uiop:split-string (string-right-trim '(#\Newline) text)
                                       :separator '(#\Newline))
        for prefix = first then rest
        do (format t "~&~a~a~%" prefix (string-right-trim '(#\Return) line))))

(defun printed (object)
  (let ((*print-case* :downcase) (*print-pretty* t) (*print-right-margin* 90)
        (*package* (find-package '#:demiurge/space/demo)))
    (prin1-to-string object)))

(defun attempt (form thunk)
  "Print FORM, call THUNK and print its value or the refusal it signals."
  (say-indented (printed form) "   ")
  (handler-case (say-indented (printed (funcall thunk)) "     => " "        ")
    (space:space-forbidden (c)
      (say "  => ~(~a~): ~a, ~a ~a" (type-of c)
           (space:space-forbidden-member c)
           (space:space-forbidden-action c)
           (space:space-forbidden-resource c))
      (say-indented (space:space-forbidden-explanation c) "        "))
    (space:section-schema-error (c)
      (say "  => ~(~a~): ~s is not a ~a" (type-of c)
           (space:section-schema-error-value c)
           (space:section-schema-error-schema c)))))

(defmacro try (form)
  "Print FORM, then what it returns or how it is refused."
  `(attempt ',form (lambda () ,form)))

;;; The librarian expert: a scripted model that reports the tools it is offered

(defvar *offered* '() "The tool names of each model call, newest first.")

(defun make-librarian ()
  (demiurge:make-expert-domain
   :name "librarian"
   :catalogue (demiurge:make-cl-dev-catalogue)
   :ks-set (list (demiurge:make-agent-ks
                  :name 'librarian
                  :agent (agent:make-ai-agent
                          :name "librarian"
                          :backend (llm:make-mock-llm-backend
                                    :handler (lambda (backend turns &key tools &allow-other-keys)
                                               (declare (ignore backend turns))
                                               (push (sort (mapcar #'llm:llm-tool-name tools) #'string<)
                                                     *offered*)
                                               (llm:make-llm-response
                                                :parts (list (llm:make-llm-text-part
                                                              :text "OPEN-SPACE is in demiurge/space."))))))))))

;;; The space directory

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-space-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

;;; The work

(defun read-as-guest (s)
  (heading 1 "The guest has no role: the manifest, and nothing else")
  (try (space:space-read s "guest" :space/manifest))
  (try (space:space-read s "guest" :plan)))

(defun plan-and-tasks (s)
  (heading 2 "The owner plans, the agent adds tasks (merge rule: union)")
  (try (space:space-write s "owner" :plan "Ship slice S1."))
  (try (space:space-write s "owner" :collab/tasks '("review")))
  (try (space:space-read s "claude-win" :plan))
  (try (space:space-write s "claude-win" :collab/tasks '("review" "write the demo")))
  (try (space:section-author s :plan))
  (try (space:section-author s :collab/tasks)))

(defun refused-by-rule (s)
  (heading 3 "An operator rule stops the agent, and says which rule it was")
  (try (space:space-write s "claude-win" :plan "Rewrite everything."))
  (try (space:space-read s "owner" :plan)))

(defun call-with-person (function)
  "Call FUNCTION; a handler that stands for a person approves what it asks."
  (handler-bind ((space:space-approval-required
                   (lambda (c)
                     (say "  [person] ~a asks to ~a ~a: approved"
                          (space:space-forbidden-member c)
                          (space:space-forbidden-action c)
                          (space:space-forbidden-resource c))
                     (invoke-restart (find-restart 'space:approve c)))))
    (funcall function)))

(defun ask-and-approve (s)
  (heading 4 "A rule that asks: nobody answers, then a person approves")
  (try (space:space-write s "claude-win" :release "0.5.0"))
  (try (space:space-read s "owner" :release))
  (try (call-with-person
        (lambda () (space:space-write s "claude-win" :release "0.5.0"))))
  (try (space:space-read s "owner" :release)))

(defun refused-by-schema (s)
  (heading 5 "A value that does not fit the schema of its section")
  (try (space:space-write s "claude-win" :collab/tasks '(42)))
  (try (space:space-read s "owner" :collab/tasks)))

(defun raw-board-writes (s board)
  (heading 6 "Writes made straight on the board pass the same gate")
  (try (space:with-space-member (s "claude-win")
         (bb:write-section board :member.claude-win/notes "Demo drafted.")))
  (try (space:section-author s :member.claude-win/notes))
  (try (space:with-space-member (s "claude-win")
         (bb:write-section board :plan "Rewrite everything.")))
  (say "And with no acting member:")
  (try (bb:write-section board :plan "Who wrote this?")))

(defun reopened (s)
  (heading 7 "Closed, loaded and opened again: sections and authors are back")
  (dolist (key '(:plan :collab/tasks :release :member.claude-win/notes))
    (say "~(~a~) = ~s, by ~a" key
         (space:space-read s "owner" key) (space:section-author s key))))

(defun expert-at-work (s)
  (heading 8 "An expert on the board gets only what the gate permits")
  (try (space:space-running-experts s))
  (dolist (tool '("lisp-dev/lookup-symbol" "lisp-dev/search-corpus" "lisp-dev/run-tests"))
    (let ((decision (space:space-request s "librarian" :call tool)))
      (say "~a: ~(~a~), rule ~a" tool (policy:decision-effect decision)
           (policy:policy-rule-id (policy:decision-rule decision)))))
  (try (space:space-write s "owner" :prompt "Where is OPEN-SPACE?"))
  (space:run-space s :timeout 30)
  (say "offered to the model: ~{~a~^, ~}" (first *offered*))
  (try (space:space-read s "owner" :result))
  (try (space:section-author s :result))
  (say "What the expert writes is asked at the gate too:")
  (try (space:call-with-space-expert
        s "librarian"
        (lambda () (bb:write-section (space:space-board s) :prompt "Ask me more.")))))

(defun run ()
  (log-protocol:set-level :warn)
  (space:register-section-schema "task-list" '(list string))
  (demiurge:register-expert (make-librarian))
  (let ((root (copy-space-directory))
        (s nil))
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (say "Space ~a: ~a" (space:space-name s) (space:space-description s))
           (read-as-guest s)
           (plan-and-tasks s)
           (refused-by-rule s)
           (ask-and-approve s)
           (refused-by-schema s)
           (raw-board-writes s (space:space-board s))
           (space:close-space s)
           (setf s (space:open-space (space:load-space root)))
           (reopened s)
           (expert-at-work s))
      (when s (space:close-space s))
      (demiurge:unregister-expert "librarian")
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
