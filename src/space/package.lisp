;;; demiurge/space: a space is a named, journaled blackboard plus a manifest.
;;; Contract: docs/SPACE-S1.md. This file is the export list only.

(defpackage #:demiurge/space
  (:use #:cl)
  ;; SPACE the class is not CL:SPACE the optimize quality.
  (:shadow #:space)
  (:export
   ;; conditions
   #:space-error
   #:space-error-space
   #:space-manifest-error
   #:space-manifest-error-path
   #:unknown-space-manifest-key
   #:unknown-space-manifest-key-name
   #:unknown-space-manifest-key-section
   #:unknown-space-manifest-key-valid-keys
   #:unknown-space
   #:unknown-space-name
   #:space-not-open
   #:unknown-expert-kind
   #:unknown-expert-kind-kind
   #:unknown-expert-kind-expert
   #:unknown-expert-function
   #:unknown-expert-function-name
   #:space-forbidden
   #:space-forbidden-member
   #:space-forbidden-action
   #:space-forbidden-resource
   #:space-forbidden-decision
   #:space-forbidden-explanation
   #:space-approval-required
   #:space-forbidden-arguments
   #:space-approval-denied
   #:space-approval-denied-id
   #:space-approval-denied-state
   #:space-approval-denied-note
   #:approval-not-open
   #:approval-not-open-id
   #:section-schema-error
   #:section-schema-error-key
   #:section-schema-error-value
   #:section-schema-error-schema
   ;; restarts (CONTINUE and USE-VALUE are CL's)
   #:approve
   #:skip-expert

   ;; the instance's spaces
   #:space
   #:load-space
   #:open-space
   #:close-space
   #:run-space
   #:space-changes
   #:find-space
   #:list-spaces
   #:make-anonymous-space
   #:keep-record-names
   #:make-space-journal
   #:board-space

   ;; a space
   #:space-name
   #:space-description
   #:space-directory
   #:space-members
   #:space-sections
   #:space-experts
   #:space-harnesses
   #:space-tools
   #:space-apps
   #:space-policy-rules
   #:space-policy
   #:space-accepted-policies
   #:space-open-p
   #:space-anonymous-p
   #:space-board
   #:space-running-experts
   #:find-member
   #:find-section

   ;; manifest entries
   #:space-member
   #:member-name
   #:member-kind
   #:member-roles
   #:member-harness
   #:space-section
   #:section-key
   #:section-schema
   #:section-merge
   #:space-expert
   #:expert-entry-name
   #:expert-entry-kind
   #:expert-entry-roles
   #:expert-entry-watch
   #:expert-entry-sections
   #:expert-entry-function
   #:expert-entry-section
   #:expert-entry-rules
   #:expert-entry-bundle
   #:expert-entry-harness
   #:space-harness
   #:harness-entry-name
   #:harness-entry-kind
   #:harness-entry-command
   #:space-tool
   #:tool-entry-catalogue
   #:tool-entry-grants
   #:space-app
   #:app-entry-name
   #:app-entry-program

   ;; sections: schemas and merge rules by name
   #:register-section-schema
   #:register-merge-rule

   ;; the gate and the entry points that enforce it
   #:space-request
   #:require-space-permission
   #:accept-policy
   #:space-read
   #:space-write
   #:section-author
   ;; where an entry comes from (docs/SPACE-S5B.md)
   #:entry-origin
   #:entry-justification
   #:entry-dependents
   #:expert-kind-origin
   #:invalid-support
   #:invalid-support-key
   #:invalid-support-entry
   ;; sections as facts, retraction, queries (docs/SPACE-S5C.md)
   #:section-relation
   #:section-fields
   #:section-projection-error
   #:section-projection-error-key
   #:section-projection-error-value
   #:stale-entries
   #:space-query
   #:invalid-space-query
   #:invalid-space-query-pattern
   #:invalid-space-query-reason
   #:section-level
   ;; acting as a member: raw board writes go through the gate too
   #:with-space-member
   #:call-with-space-member
   #:call-with-space-expert
   #:space-acting-member
   #:call-with-approvals
   #:*approval-timeout*
   #:space-approvals
   #:answer-approval

   ;; experts
   #:start-expert
   #:stop-expert
   ;; kind function: named functions, derived sections (docs/SPACE-S5A.md)
   #:register-expert-function
   #:find-expert-function
   #:function-ks
   #:make-function-ks
   #:function-ks-function
   #:function-ks-watch
   #:function-ks-result-key
   #:section-derived-by
   ;; recorded tool calls and their replay (docs/SPACE-S5G.md)
   #:space-call-tool
   #:space-tool-calls
   #:with-tool-replay
   #:call-with-tool-replay
   #:tool-effects
   #:tool-call
   #:tool-call-request-id
   #:tool-call-author
   #:tool-call-tool
   #:tool-call-arguments
   #:tool-call-effects
   #:tool-call-result
   #:tool-call-result-hash
   #:tool-call-result-kept-p
   #:tool-call-error
   #:tool-call-time
   #:tool-call-not-recorded
   #:tool-call-not-recorded-tool
   #:tool-call-not-recorded-call
   #:recorded-tool-error
   #:recorded-tool-error-call
   #:tool-request-conflict
   #:tool-request-conflict-tool
   #:tool-request-conflict-request-id
   #:run-tool
   ;; checkers: a model's write to a checked section is a proposal
   ;; (docs/SPACE-S5F.md)
   #:space-checker
   #:space-checkers
   #:checker-name
   #:checker-function
   #:checker-watch
   #:section-checkers
   #:register-section-checker
   #:find-section-checker
   #:space-proposals
   #:write-checked-section
   #:section-check-failed
   #:section-check-failed-key
   #:section-check-failed-value
   #:section-check-failed-member
   #:section-check-failed-checker
   #:section-check-failed-counterexample
   #:section-check-failed-cause
   #:section-check-stale
   #:section-check-stale-key
   #:section-check-required
   #:section-check-required-key
   #:section-check-required-member
   #:revise
   #:abandon
   #:manifest-for-member
   #:section-readable-p
   #:section-value-text
   #:why-ran
   #:section-schema-error-reason
   #:expert-entry-on-handoff
   #:space-impasses
   #:impasse-board
   #:resolve-impasse
   #:fail-impasse
   #:impasse-error
   #:impasse-error-id
   #:impasse-error-reason
   #:impasse-not-open
   #:impasse-attempt-repeated
   #:expert-entry-on-impasse
   #:register-optimize-backend
   #:find-optimize-backend
   #:checker-constraints
   #:checker-problem
   #:checker-accept
   #:expert-entry-reason
   #:expert-entry-accept
   #:expert-entry-backend
   #:expert-entry-budget
   ;; learning through review (docs/SPACE-S11.md)
   #:correct-entry
   #:learning-cases
   #:unmet-expectation
   #:expert-case-sections
   #:expert-conclusions
   #:propose-rule
   #:propose-skill
   #:space-lessons
   #:try-lesson
   #:accept-lesson
   #:reject-lesson
   #:retire-lesson
   #:learned-skills
   #:lesson-error
   #:lesson-error-id
   #:lesson-error-reason
   #:lesson-not-trialled
   #:lesson-repeated
   ;; apps
   #:register-app-program
   #:find-app-program
   #:make-app
   #:unknown-app
   #:unknown-app-name
   #:unknown-app-program
   #:unknown-app-program-name
   #:section-limit
   #:make-space-memory-store
   #:space-memory-store
   #:condense-entries
   #:reflection-failed
   #:reflection-failed-expert
   #:reflection-failed-reason
   #:expert-entry-every
   #:section-presentation
   #:find-section-schema
   #:call-at-close
   #:record-evaluation
   ;; the assistant (docs/ASSISTANT.md)
   #:find-assistant
   #:assistant-member
   #:assistant-for
   #:assistant-prompt
   #:assistant-budget
   #:*default-assistant-prompt*
   #:correct-answer
   #:propose-prompt
   ;; a write that says what it saw
   #:section-version
   #:section-stale
   #:section-stale-key
   #:section-stale-seen
   #:section-stale-version
   ;; drafts (docs/DRAFTS.md)
   #:open-draft
   #:draft-space
   #:space-drafts
   #:draft-changes
   #:ready-draft
   #:close-draft
   #:draft-parent
   #:draft-id
   #:draft-workable-p
   #:draft-error
   #:draft-error-id
   #:draft-error-reason
   #:draft-not-open
   #:tool-offered-p
   #:result-behind
   #:result-behind-by
   #:result-behind-removed-p
   #:use-result
   #:use-space
   #:accept-draft
   #:reject-draft
   #:return-draft
   #:refresh-draft
   #:draft-record
   #:draft-changed
   #:draft-changed-seen
   #:draft-changed-now
   #:draft-behind
   #:draft-behind-sections
   #:draft-behind-hidden
   #:draft-conflict
   #:draft-conflict-key
   #:draft-conflict-kind
   #:draft-conflict-value
   #:draft-conflict-space-value
   #:draft-conflict-by
   #:draft-conflict-removed-p
   #:use-draft
   #:draft-readable-p
   #:checker-readable-p
   #:case-readable-p
   #:expert-draft-problem
   #:answered-p
   #:answer-grounds
   #:note-turn
   #:space-turns)
  (:documentation
   "Spaces: manifest, persistent board, members and the gate (slice S1)."))

(defpackage #:demiurge/space/rules
  (:use)
  (:import-from #:cl #:t #:nil)
  (:documentation "The package a rules file is read in (docs/SPACE-S5C.md)."))
