# Function experts and derived sections, slice S5a

Queue item: egao1980/demiurge#59. Design: [SPACES.md](SPACES.md), sections 5
and 11. Built on the space runtime of [SPACE-S1.md](SPACE-S1.md).

An expert of kind `function` runs a registered Lisp function over the sections
it watches and keeps one section current, like a formula in a spreadsheet. The
section it keeps is a **derived section**. No model is involved.

```toml
[[section]]
key = "progress"
schema = "string"

[[expert]]
name = "progress-of-checklist"
kind = "function"
roles = ["formula"]          # the operator rules must let it write progress
function = "progress"        # the registered name
watch = ["checklist"]        # the arguments, in this order
section = "progress"         # the section it derives
```

```lisp
(space:register-expert-function "progress" (lambda (checklist) ...))  ; before load-space
(let ((s (space:open-space (space:load-space #p"release/"))))
  (space:space-write s "owner" :checklist '("[x] tests" "[ ] docs"))
  (space:run-space s)
  (space:space-read s "owner" :progress)          ; => "1 of 2"
  (space:section-derived-by s :progress)          ; => "progress-of-checklist"
  (space:space-write s "owner" :progress "done")) ; signals space:space-forbidden
```

## The function

- `(register-expert-function name function)`: as with schemas and merge rules,
  the manifest names it and the instance's code supplies it. The manifest never
  names a Lisp symbol.
- It is called with the values of the watched sections, all read at one moment.
  Its value is a function of these alone, and it must not change them.
- The name is looked up at each run: registering it again takes effect at the
  next run.

## The derived section

- It is recomputed on the agenda after an input is written with a new value.
  It follows through: a section derived from a derived one is recomputed too.
  While the agenda runs, a section with several derived inputs may be computed
  from a mix of old and new ones; it is right when the agenda is empty.
- A value `equal` to the one there is not written again, and nothing that
  depends on it runs.
- It never holds a value its inputs do not give. It is removed when an input is
  missing or removed, when the function fails, and when the value does not fit
  the schema. The error is in `blackboard-protocol:blackboard-errors`.
- Opening a space brings its derived sections up to date on the next `run-space`: the
  space may have been closed before an expert ran. What is computed again when nothing
  changed is in the next section.
- Without `section` the result goes to `expert.<name>/result`, which is derived
  in the same way.
- Shown as derived: `section-derived-by`, and `:derived` in `:space/manifest`,
  a list of `(:section key :by expert :from inputs)` with the sections the reader
  may read.

## Once for the same inputs

Since 0.47.0 (#215). A function may call a tool ([S5g](SPACE-S5G.md)), such as one that posts
each note. Before, each opening of its space posted the last note again.

- **An expert that has its result does not run again**, for the inputs as they are: not when
  the space is opened, not when an input was written and is again what it was, and not a second
  time for two writes it has not seen yet.
- **What is due runs** after an opening: an input changed while nobody ran the experts, the
  function never ran, a call of it failed, its value did not fit, or its section was withdrawn.
- The metadata of the derived section has what it was made from (`:computed`): the numbers of
  the events of its inputs, the hash of their values, and the hash of the function's name, its
  version and the watched keys.

**When the function is another one.** The instance cannot see that, so its author says it:

```lisp
(space:register-expert-function "announce" 'announce :version "2")
(space:register-expert-function "progress" 'progress :effects :pure)
```

- Another `:version`, another `function` or `watch` in the manifest: it runs at the next
  opening. Its calls with the same arguments are answered from the record; other ones are made.
- `:effects :pure` says that it calls nothing. Such a function is computed at every opening, as
  all were before 0.47.0, so a change of it shows without a version. Without the key nothing is
  declared, and nothing declared may be an effect, as for a tool.

**When it has to run again**, because something failed after a call or the process died, a call
of it has the request id it had the first time, when its inputs were written by the same events.
So what is in the record is not done again, and a function with ten posts that was killed after
five makes the other five. This is for calls with `space-call-tool`, without a `request-id` of
their own, on the thread of the function. A call that failed is made again, and so is one that
declares `:reads` and neither `:writes` nor `:runs`.
A result the journal cannot keep, a token say, is no answer from the record: the second run gets
`tool-call-not-recorded` with its restarts, and the tool is not called.

**What nobody can promise.** The record is written when the tool has come back. When the process
dies between the effect and the record, the call is made again: **at least once**, and not at
most once. What an author can do:

- pass the request id on to the service as its idempotency key. It is the same the second time;
- make the call one that can be repeated: "set the topic" and not "add a line";
- where twice is worse than never, write down first that it is about to be done, in a section,
  and have the function that calls look there.

What a function does without `space-call-tool` is not in the record. Only the first rule holds
for it: it does not run again when it has its result. Arguments that differ each time, such as the
time of day, make each call another one.

**A space of an older version** sends nothing again when it is opened. Its entries say by `:from`
what they were made from, and what changed since is due. An entry from before 0.8.0 does not say
it, and is taken for the result of what is there: if the space was closed by 0.7.0 before the
expert saw the last write, that write is missed. From then on it is known. A `:version` given
together with the upgrade counts as the one that made the entry.

**In a draft** nothing is called, and `space/intended` has one row for each call that was refused,
also when the draft is closed and opened and the function runs again.

**The other kinds**

| | |
|---|---|
| `rules`, `constraints`, `optimize` with the exact solver | can call nothing; worked out at each opening |
| `optimize` with a registered backend | as a function. Its rules files and `budget` count too, and `register-optimize-backend` has `:version` |
| `reflection` | goes by the entries it has read ([S9](SPACE-S9.md)). When the process dies while it condenses, it is asked again |
| `agent` | is not started by an opening |
| a checker | runs when something is proposed; an opening proposes nothing |

## Who writes it

Only its expert. The instance layer has the rule `derived-section`: a write or a
removal is forbidden when the fact `(derived)` holds. The fact is there for a
derived section and every member but the expert that derives it, the owner
included. The expert itself needs what every member needs: a role, and an
operator rule that permits the write.

## Checked at load

Each is a `space-manifest-error`: no `function`, one that is not registered, no
`watch`, a `section` with no `[[section]]` entry or with a merge rule, two
experts for one section, `function` or `section` on an expert of another kind,
and sections derived from each other in a circle (the message names them).

## The kind of a knowledge source in expert.toml

`kind` of a `[[ks]]` was read and ignored: every knowledge source became an
`agent-ks`. Now it counts.

- `agent-ks` (the default; `agent` is the same).
- `function`: a `function-ks`, with the keys `function`, `watch` and
  `result-key`. It survives packing and installing; the function must be
  registered where the bundle is installed. It is a plain knowledge source and
  writes like one: derived sections come from the `[[expert]]` of a space.
- Anything else is `demiurge:invalid-expert`, and so is a key the kind does not
  read (`instructions`, `skill`, `tool-grants`, `mcp-url`, `split-ratio` on a
  function, `function` on an agent).

A `decision-ks` packs as kind `ks`, as before. Installing such a bundle used to
make an agent of it and is now an error.

## Not here

- What a derived entry was computed from: [S5b](SPACE-S5B.md). Retraction and
  Datalog experts: [S5c](SPACE-S5C.md).
- Recomputing in a forked workspace: an expert runs on the root board only.
