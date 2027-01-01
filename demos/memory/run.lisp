;;;; What a space remembers, and what it forgets (docs/SPACE-S9.md).
;;;; Run from the repository root:  cl-repo ros run --load demos/memory/run.lisp --quit

(require :asdf)

;;; Compiler and load messages are not part of the transcript.
(let* ((*standard-output* (make-broadcast-stream))
       (*error-output* *standard-output*))
  (asdf:load-system "demiurge"))

(defpackage #:demiurge/space/memory-demo
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:bb #:blackboard-protocol)
                    (#:bbj #:blackboard-journal)
                    (#:mem #:memory-protocol)
                    (#:agent #:ai-agent-protocol)
                    (#:llm #:llm-protocol)))

(in-package #:demiurge/space/memory-demo)

(defparameter *source* (merge-pathnames "ci/" (or *load-truename* *default-pathname-defaults*))
  "The space directory of the demo. It is copied, never opened.")

;;; Printing

(defun heading (number text)
  (format t "~&~%~d. ~a~%" number text))

(defun say (control &rest arguments)
  (format t "~&   ~?~%" control arguments))

(defun show (s key)
  (let ((value (bb:read-section (space:space-board s) key :default :none)))
    (if (eq value :none)
        (say "~(~a~) is not on the board" key)
        (say "~(~a~): ~a" key value))))

(defun show-why (s key)
  (let ((why (space:entry-justification s key)))
    (say "~a: ~(~a~) by ~a~:[~;, an assumption~], from" (getf why :entry) (getf why :origin)
         (getf why :author) (getf why :assumption))
    (dolist (reference (getf why :from))
      (destructuring-bind (&key entry event current versions kept &allow-other-keys) reference
        (say "   ~a, event ~d~:[ (not current)~;~]~@[, read in ~d versions~]~@[, ~d still in the journal~]"
             entry event current versions kept)))))

(defun show-stale (s)
  (say "stale: ~:[nothing~;~:*~{~a~^, ~}~]" (space:stale-entries s)))

;;; The models: scripts, no provider

(defvar *answers* '()
  "What the scribe's model says, in this order.")

(defvar *asked* 0
  "How often the scribe's model was asked.")

(defun reply (text)
  (llm:make-llm-response :parts (list (llm:make-llm-text-part :text text))))

(defun scribe-model (backend turns &key &allow-other-keys)
  (declare (ignore backend))
  (incf *asked*)
  (say "| the scribe's model is asked:")
  (with-input-from-string (prompt (llm:turn-text (first (last turns))))
    (loop for line = (read-line prompt nil)
          for first = t then nil
          while line
          unless (or first (string= "" line))    ; the instructions
            do (say "|   ~a" line)))
  (reply (pop *answers*)))

(defun helper-model (backend turns &key &allow-other-keys)
  "Repeats what it was told of the past."
  (declare (ignore backend))
  (let ((state (find :system turns :key #'llm:llm-turn-role)))
    (reply (if (and state (search "freeze the toolchain" (llm:turn-text state)))
               "We said: freeze the toolchain."
               "Noted."))))

(defun register-domain (name function)
  (demiurge:register-expert
   (demiurge:make-expert-domain
    :name name
    :ks-set (list (demiurge:make-agent-ks
                   :name name
                   :agent (agent:make-ai-agent
                           :name name
                           :backend (llm:make-mock-llm-backend :handler function)))))))

;;; The work

(defun a-block (s)
  (heading 1 "An agent keeps a block, and the block has a limit")
  (space:space-write s "claude-win" :memory/project "Linux first. Windows runs at night.")
  (show s :memory/project)
  (handler-case
      (space:space-write s "claude-win" :memory/project
                         "Linux first, and then there is a long story about the Windows machine.")
    (space:section-schema-error (condition)
      (say "=> section-schema-error: ~a" (space:section-schema-error-reason condition))))
  (show s :memory/project))

(defun the-chronicle (s)
  (heading 2 "The turns of an agent expert are sections")
  (space:space-write s "owner" :prompt "freeze the toolchain until Friday")
  (space:run-space s)
  (show s :result)
  (dolist (key '(:memory/chronicle/helper/1 :memory/chronicle/helper/2))
    (let ((record (bb:read-section (space:space-board s) key)))
      (say "~(~a~) by ~a: ~(~a~), ~s" key (space:section-author s key)
           (getf record :role) (getf record :text)))))

(defun condense (s)
  (heading 3 "A reflection expert condenses the journal")
  (space:space-write s "claude-win" :finding "CI takes 75 minutes")
  (space:space-write s "claude-win" :finding "CI takes 75 minutes, 40 of them compile")
  (space:space-write s "claude-win" :cause "The cache key has the date in it")
  (setf *answers* (list "CI: 75 min, 40 of them compile. Cause: a date in the cache key."))
  (space:run-space s)
  (show s :memory/summary)
  (show-why s :memory/summary)
  (space:run-space s)
  (say "nothing is new, so nobody is asked again: ~d question" *asked*))

(defun a-premise-goes (s)
  (heading 4 "The cause was wrong, and its author takes it off")
  (space:space-write s "claude-win" :memory/project "Fix the cache key."
                                    :support '(:memory/summary))
  (space:with-space-member (s "claude-win")
    (bb:remove-section (space:space-board s) :cause))
  (show-stale s)
  (setf *answers* (list "CI: 75 min, 40 of them compile. Cause not known."))
  (space:run-space s)
  (say "The summary that knew it is gone. The new one was made without it:")
  (show s :memory/summary)
  (show-stale s))

(defun support-that-is-gone (s)
  (heading 5 "The agent looks at its block again")
  (handler-bind ((space:invalid-support
                   (lambda (condition)
                     (say "=> invalid-support: ~a" condition)
                     (say "restart continue: written without it")
                     (continue condition))))
    (space:space-write s "claude-win" :memory/project "Measure the compile step."
                                      :support '(:finding :cause)))
  (show-stale s))

(defun compact (s)
  (heading 6 "The journal is compacted")
  (say "~d events removed"
       (nth-value 1 (bbj:snapshot-blackboard (space:space-board s) :compact t)))
  (show-why s :memory/summary)
  (show-stale s))

(defun reopen (root s)
  (heading 7 "Closed, and opened the next day")
  (space:close-space s)
  (let ((s (space:open-space (space:load-space root)))
        (before *asked*))
    (space:run-space s)
    (say "questions asked by opening: ~d" (- *asked* before))
    (space:space-write s "owner" :prompt "what did we decide?")
    (space:run-space s)
    (show s :result)
    (let ((found (mem:query-memory (space:make-space-memory-store s "helper")
                                   (mem:make-memory-query :text "toolchain until"
                                                          :identity "helper"))))
      (say "memory-protocol finds ~{~a~^, ~}"
           (mapcar (lambda (hit) (mem:memory-record-id (mem:memory-hit-record hit)))
                   (mem:memory-result-hits found))))
    (say "Two findings later the scribe works again. The last summary stands in for the")
    (say "versions that are gone from the journal:")
    (setf *answers* (list "CI: from 75 to 30 min with a compiler cache."))
    (space:space-write s "claude-win" :finding "CI takes 50 minutes with a compiler cache")
    (space:space-write s "claude-win" :finding "CI takes 30 minutes with a warm cache")
    (space:run-space s)
    (show s :memory/summary)
    (show-why s :memory/summary)
    s))

(defun copy-space-directory ()
  "Copy the space directory to a fresh temporary directory and return that."
  (let ((root (merge-pathnames (format nil "demiurge-memory-demo-~36r/"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory))))
    (dolist (file '("space.toml" "rules/space.policy") root)
      (let ((target (merge-pathnames file root)))
        (ensure-directories-exist target)
        (uiop:copy-file (merge-pathnames file *source*) target)))))

(defun run ()
  (let ((root (copy-space-directory))
        (s nil)
        (*print-pretty* nil))
    (log-protocol:set-level :error)
    (register-domain "helper" #'helper-model)
    (register-domain "scribe" #'scribe-model)
    (unwind-protect
         (progn
           (setf s (space:open-space (space:load-space root)))
           (say "Space ~a: ~a" (space:space-name s) (space:space-description s))
           (a-block s)
           (the-chronicle s)
           (condense s)
           (a-premise-goes s)
           (support-that-is-gone s)
           (compact s)
           (setf s (reopen root s)))
      (when s (space:close-space s))
      (demiurge:unregister-expert "helper")
      (demiurge:unregister-expert "scribe")
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~%Done.~%")))

(run)
