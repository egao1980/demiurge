# Impasses and subgoal workspaces, slice S5e

Since demiurge 0.15.0. Queue item: egao1980/demiurge#63. Design: [SPACES.md](SPACES.md), sections 5
and 11. Built on [SPACE-S5D.md](SPACE-S5D.md) and [SPACE-S5F.md](SPACE-S5F.md).

When the experts cannot go on by themselves, the instance writes an **impasse**:
what was wanted, what was tried, and why nothing applies. It is worked in a
workspace of its own, and what comes out of it returns to the board through the
gate, the merge rules and the checkers.

```toml
[[section]]
key = "space/impasse"          # the space records impasses

[[section]]
key = "space/control/goal"     # the sections it wants to have
```

```lisp
(space:space-write s "owner" :space/control/goal '("cause"))
(space:run-space s)
(space:space-impasses s :state :open)
;; => ((:entry "space/impasse/1" :id 1 :kind :goal :about ("cause") :member nil
;;      :text "Nothing gives \"cause\". No expert keeps it." :tried ()
;;      :state :open :workspace "impasse/1/1" :asked () :failed () :by nil :result ()))

(space:with-space-member (s "claude-win")
  (bb:write-section (space:impasse-board s 1) :cause "The tests run one by one."))
(space:resolve-impasse s "claude-win" 1)          ; => ("cause")
```

Without `space/impasse` in the manifest everything is as before.

## Kinds

| `:kind` | When | `:about` | `:tried` |
|---|---|---|---|
| `:tie` | no rule of the control board prefers one of the waiting activations, or its rules go in a circle | the activations | |
| `:goal` | a section named in `space/control/goal` is not on the board and nothing waits | the section | the experts that keep it: `(:expert name :missing sections)`. Nothing missing: it ran and gave nothing |
| `:refused` | a checker refused a proposal, and nobody revised it or took it back. `:member` is its author | the section | the verdicts of the checkers |

- Which of them there are is decided by rules over facts of the board. They are in
  the justification.
- A tie is seen when it is chosen. The other two are looked for when nothing else
  waits, by an activation of the instance that comes last.
- A goal whose proposal was refused is a `:refused` impasse, not two.
- Nothing stops. At a tie the agenda order decides, as in S5d, and the answer
  counts from the next choice on.

## The record

`space/impasse/<n>` is the record, and `space/impasse` the list of the names of the
open ones, for an expert or a person to watch. It is gone when none is open. Only
the instance writes them. Who reads them is for the operator rules: they name
sections, and a refusal shows the counterexample.

`entry-justification` of `space/impasse/<n>` has the entries (`:from`), the rules and
the facts (`:because`). `(space-impasses space &key state)` lists the records, oldest
first. It asks no gate.

| `:state` | |
|---|---|
| `:open` | nobody has answered it |
| `:answered` | a result was merged. The next `run-space` looks whether that was it |
| `:resolved` | it was: what it was about is settled. `:by` and `:result` say who and which sections |
| `:dissolved` | it went away without an answer: the section was written, the proposal taken back, the control board changed |

- **One impasse, not a loop.** As long as it is open, the same one is not written
  again. A tie among some of the activations of an open one is the same tie, until
  an entry of the control board changes. So an answer that puts one of three
  first leaves the other two tied, and that is a new impasse.
- An answer that was merged and settled nothing opens the same impasse again. That
  attempt is in `:failed`.

## The workspace

Each attempt has a workspace, `impasse/<n>/<attempt>`.

- `(impasse-board space id)` is its board. It reads the board of the space under what
  is written in it. A member writes in it with `with-space-member`, and each write
  passes the gate. Checkers do not run there.
- `(resolve-impasse space member id)` merges it, as one update, and returns the names of
  the sections. For each section: the gate for MEMBER, the merge rule, the schema,
  and the checkers when MEMBER is one who is checked ([S5f](SPACE-S5F.md)). A checker sees
  the other sections of the same result. MEMBER is the author of what is merged,
  whoever wrote it in the workspace. Its justification has `:impasse`, the name of the
  record.
- **What changed on the board meanwhile is not overwritten without a word** (since 0.36.0,
  #160): see below.
- `(fail-impasse space member id reason)` gives the attempt up. The next one starts
  with a fresh workspace.
- Both need the action `work` on `space/impasse/<n>`. The owner has it. For others:
  `(permit :action work :resource "space/impasse/*" :when (role solver))`.

### When the board moved meanwhile

The journal notes, with the first write or removal of a section in the workspace, which
version of it the board had (`section-version`). `resolve-impasse` compares:

| The section on the board since | |
|---|---|
| did not change, or has what the attempt has | merged |
| changed, and the attempt writes it under a merge rule that joins (`union`) | merged; the rule joins them |
| was written or removed, and the attempt would overwrite or remove it | `result-behind` |
| changed, and the attempt only read it | merged; what an attempt read is not known |

`result-behind` is a `section-stale`. It comes for one section at a time, after the gate
and before the checkers, and nothing of the result is merged until each is decided:

| Restart | |
|---|---|
| `use-result` | merge what the attempt has for this section |
| `use-space` | keep what the board has; the other sections are merged |

```lisp
(handler-bind ((space:result-behind
                 (lambda (c)
                   (invoke-restart (if (eq :plan (space:section-stale-key c))
                                       'space:use-space
                                       'space:use-result)))))
  (space:resolve-impasse s "claude-win" 1))
```

- Nobody handles it: the board and the workspace stay as they were, and the impasse open.
- A section that changes again while it is decided is asked again.
- Nothing left to merge: `resolve-impasse` returns `NIL` and the impasse stays open.
- The attempt of an expert with `on-impasse` fails with it, as with any refusal. The same
  changes may be tried again: they are on another board then.
- For a section that an attempt begun before 0.36.0 wrote, no version is noted. It counts as
  changed.

## A failed attempt

`:failed` of the record has one entry for each: `:changes` (what it assumed),
`:by`, `:reason`, `:from`.

- An attempt fails when it is given up, when a checker refuses it, when the expert
  that worked on it fails, and when it settled nothing.
- **It is not tried again**: a result with the same changes is an
  `impasse-attempt-repeated` with the reason, as long as what it failed on is the same:
  what the checker read, or the entries the impasse rests on.

## Experts that are asked at an impasse

`on-impasse = true` on an `[[expert]]`, for a kind that may run a model: it runs only
at an impasse, once for each.

- It works on the board of the impasse. The text of the impasse is there in the
  sections its knowledge source waits for (`:prompt` of an agent).
- What it writes is merged in its name when it is done. So it needs `work`, and the
  right to write its result.
- It goes before the activations that wait.
- It needs `space/impasse` in the manifest and does not go with `on-handoff`. An
  expert of kind `function` or `rules` cannot have it.

Other experts run as before, on what they watch.

## Conditions

| Condition | Readers | When |
|---|---|---|
| `impasse-error` | `impasse-error-id`, `impasse-error-reason` | nothing was written in the workspace |
| `impasse-not-open` | the same | it is answered or over, or there is none |
| `impasse-attempt-repeated` | the same | the same changes failed before |
| `result-behind` | `section-stale-key`, `-seen`, `-version`; `result-behind-by`, `result-behind-removed-p` | the result would undo what was written or removed on the board meanwhile |

The refusals of a result are those of a write: `space-forbidden`,
`space-approval-required`, `section-schema-error`, `section-check-failed` and
`section-check-stale`. After any but `section-check-failed` the workspace is as it was.

All of it is in the journal: records, workspaces and failed attempts survive close
and open.

## Not here

- Experts of kind `function` and `rules` run on the root board only: a workspace
  shows derived sections as they are on the board, not what would follow from the
  attempt. What is merged is not derived, so it is right without it, and the
  derived sections follow after the merge.
- Working an impasse over the wire: the tool `space` has no op for it. An
  impasse can be read there.
- Asking an agent again with the counterexample: #92.
- A goal that is there and stale ([S5c](SPACE-S5C.md)) counts as reached.
- A rule or a skill proposed from a resolved impasse: [S11](SPACE-S11.md).

Demo: [demos/impasse](../demos/impasse/README.md).
