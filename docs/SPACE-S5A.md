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
  It is a function of these alone and must not change them.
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
- Opening a space computes its derived sections again on the next `run-space`:
  the space may have been closed before an expert ran, or the function changed.
- Without `section` the result goes to `expert.<name>/result`, which is derived
  in the same way.
- Shown as derived: `section-derived-by`, and `:derived` in `:space/manifest`,
  a list of `(:section key :by expert :from inputs)` with the sections the reader
  may read.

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
