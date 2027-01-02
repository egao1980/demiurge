(defpackage #:demiurge/console
  (:use #:cl)
  (:local-nicknames (#:space #:demiurge/space)
                    (#:improve #:demiurge/improve)
                    (#:images #:demiurge/images)
                    (#:repl #:repl-protocol)
                    (#:bb #:blackboard-protocol)
                    (#:journal #:blackboard-journal)
                    (#:policy #:policy-protocol)
                    (#:logic #:logic-protocol)
                    (#:datalog #:logic-backend-datalog)
                    (#:command #:command-protocol)
                    (#:diff #:diff-protocol)
                    (#:sexp #:sexp-protocol)
                    (#:canvas #:canvas-protocol)
                    (#:ui #:ui-protocol)
                    (#:cmd #:ui-protocol/commands)
                    (#:bt2 #:bordeaux-threads-2))
  (:import-from #:policy-protocol #:permit #:forbid)
  (:export
   ;; the program
   #:console
   #:make-console
   #:console-space
   #:console-member
   #:run-console
   #:close-console
   ;; its commands
   #:space-console
   #:show-entry
   #:how-entry
   #:why-entry
   #:why-ran
   #:write-entry
   #:conclude-entry
   #:reject-entry
   #:approve-request
   #:deny-request
   #:run-experts
   #:show-lesson
   #:try-lesson
   #:accept-lesson
   #:reject-lesson
   #:retire-lesson
   #:show-draft
   #:compare-drafts
   #:show-drafted
   #:write-drafted
   #:accept-draft
   #:reject-draft
   #:return-draft
   #:refresh-draft
   ;; conditions
   #:console-error
   #:cannot-reject
   #:cannot-reject-entry
   #:cannot-reject-reason
   #:unreadable-value
   #:unreadable-value-text
   #:unreadable-value-entry
   #:not-a-member
   #:not-a-member-name
   #:not-a-member-space
   #:run-app
   #:lisp-console
   #:evaluate-form
   #:restart-lisp
   #:use-instance
   #:leave-instance
   ;; the assistant (docs/ASSISTANT.md)
   #:ask-assistant
   #:do-proposal
   #:cancel-proposal
   #:correct-answer
   #:suggest-prompt
   #:console-remote-p
   #:make-conversation
   #:not-a-person
   #:not-waiting
   #:conversation-id
   #:conversation-space
   #:conversation-person
   #:conversation-assistant
   #:conversation-record
   #:conversation-commands
   #:conversation-needs
   #:converse
   #:give-up
   #:confirm-proposal
   #:drop-proposal
   #:turn-state
   #:turn-outcome
   #:turn-refusal
   #:turn-texts
   #:turn-looks-p
   #:look-texts
   #:proposal-words
   #:proposal-texts
   #:proposal-change
   #:console-in-page-p)
  (:documentation
   "The console of a space: a ui-protocol program over its sections (docs/SPACE-S6.md)."))
