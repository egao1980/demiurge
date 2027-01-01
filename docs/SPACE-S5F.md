# Propose and verify: checkers on sections, slice S5f

Queue item: egao1980/demiurge#64. Design: [SPACES.md](SPACES.md), sections 5
and 11. Built on [SPACE-S1.md](SPACE-S1.md) and [SPACE-S5B.md](SPACE-S5B.md).
Since demiurge 0.13.0.

What a model writes to a section with **checkers** is a **proposal**. It becomes
an entry of the board when every checker accepts it. Until then it stays beside
the board, in a workspace of its author.

```toml
[[section]]
key = "schedule"
schema = "schedule"
checkers = ["order", "budget"]     # asked in this order, up to the first refusal

[[checker]]
name = "budget"
function = "in-budget"             # registered before load-space
watch = ["budget"]                 # its further arguments, in this order
```

```lisp
(space:register-section-checker
 "in-budget" (lambda (schedule budget)
               (let ((minutes (total schedule)))
                 (if (<= minutes budget) t (values nil (list :minutes minutes))))))

(space:space-write s "claude-win" :schedule '("tests 75"))
;; signals section-check-failed; counterexample (:minutes 75)
```

Demo with its transcript: [demos/checked](../demos/checked/README.md).

## A checker

- A `[[checker]]` names a registered function, as here, or a constraint program or an
  optimization problem in a rules file ([S12](SPACE-S12.md)).
- A function of the value and of the sections it watches. True accepts. `NIL`
  refuses, and the second value is the **counterexample**, for the author.
- It is deterministic code: a rule set (`policy-protocol`, `logic-protocol`), a
  constraint or SAT check, a test run, a parser. Not a model call.
- It gets the values and not the board. It runs with no lock held, on the
  thread of the writer, and it may run more than once for one write.
- The schema of the section is checked first, as on every write
  (`section-schema-error`).
- A checker that cannot answer refuses: an error in it (the condition is
  `section-check-failed-cause`), or a watched section that is not on the board.
- Results of an inexact solver: judge them with
  `optimize-protocol/acceptance:judge`, which states "good enough" as rules over
  intervals, and return its explanation as the counterexample. Not a tolerance
  written into the checker. Example: `tests/space/checker-test.lisp`.

Checked at load, as a `space-manifest-error`: the function is registered, each
name in `checkers` has one `[[checker]]`, a checker does not watch the section it
checks, and a derived section has no checkers.

## Who is checked

| Origin of the writer ([S5b](SPACE-S5B.md)) | Checked |
|---|---|
| `:asserted`: agent, harness, service, expert of another kind | yes |
| `:entered`: a person | no |
| `:computed`, `:derived`: an expert of kind `function` or `rules` | no |

The gate comes first: who may not write the section may not propose for it.

| Write of a checked member | What happens |
|---|---|
| `space-write`, and `write` of the tool `space` | proposed, with the merge rule |
| the result of an agent expert | proposed, no merge rule |
| `write-section` or `update-sections` on the board, a merge into it | `section-check-required`, nothing is written |
| a write in a workspace | not checked |
| a removal | not checked, only the gate |

`(write-checked-section board key value)` is for a knowledge source that may
write what a model said: it proposes where a check is needed and is
`write-section` elsewhere.

## The commit

1. The value, merged with what is there, goes to the workspace as `:pending`.
2. The checkers run on it.
3. All accepted: the value is written to the board and the proposal is gone. This
   happens only when the watched sections, and the section itself if its merge
   rule used it, are still the versions that were read. Otherwise the check
   starts over.
4. After 5 rounds that did not settle: `section-check-stale`. The proposal stays
   as `:pending`.

A policy accepted while the checkers ran counts: its forbid refuses the commit.

## Refused

`section-check-failed`, with the restarts

- `revise`, with the new value: `(invoke-restart 'space:revise value)`;
- `abandon`: take the proposal back, `space-write` returns
  nil.

With neither, the proposal stays on the board as `:refused`:

```lisp
(space:space-proposals s)
;; => ((:entry "schedule" :author "claude-win" :value ("tests 75") :state :refused
;;      :checks ((:checker "order" :verdict :accepted :from ())
;;               (:checker "budget" :verdict :refused :counterexample (:minutes 75)
;;                :from ((:entry "budget" :event 3 :current t))))))
```

- An author has one proposal for a section. The next one takes its place.
- Over the wire the refusal is a tool error that names the checker and its
  counterexample. So a counterexample is no place for what the author may not
  read.

## The verdict

- It is in the journal event of the write, with the author and the origin:
  `:checks` in `entry-justification`, a list of `(:checker :verdict :from)`. It
  survives close and open. So do the proposals.
- A checked entry is not an assumption: `:assumption` is nil. Its origin stays
  `:asserted`.
- `:from` is what the checker read, and `:current` says whether that is still
  there. `entry-dependents` lists the entries a checker accepted because of a
  section, and `stale-entries` ([S5c](SPACE-S5C.md)) those where it changed since.
- The checkers of each section are in `:space/manifest`, key `:checkers`.
- A counterexample that the journal cannot write down is kept as its text. The
  condition has the object.

## Conditions

| Condition | Readers | Restarts |
|---|---|---|
| `section-check-failed` | `-key -value -member -checker -counterexample -cause` | `revise`, `abandon` |
| `section-check-stale` | `-key` | `revise`, `abandon` |
| `section-check-required` | `-key -member` | |

All are `space-error`. Readers of the manifest: `space-checkers`,
`section-checkers`, `checker-name`, `checker-function`, `checker-watch`.

## Not here

- An entry is not checked again when what its checker read changes. It shows
  `:current nil` and is in `stale-entries`.
- An agent expert whose result is refused is not asked again with the
  counterexample: its activation ends, the error is in
  `blackboard-protocol:blackboard-errors`, the proposal stays.
- A member cannot read proposals over the wire.
