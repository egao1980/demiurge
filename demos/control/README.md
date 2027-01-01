# Demo: what runs next, and why

Three experts, `tests`, `docs` and `lint`, wait for the same plan. Sections of the
board decide which one runs first, and the board says why. The space is
[release/space.toml](release/space.toml), the work is in [run.lisp](run.lisp).
What is shown is described in [docs/SPACE-S5D.md](../../docs/SPACE-S5D.md). No
model is configured.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/control/run.lisp --quit
```

[demo-output.txt](demo-output.txt) is a captured run, and every run prints the
same. The space directory is copied to a temporary directory first.

What to look for:

1. Nothing prefers one of them: the agenda order decides, and the record says
   that they were equal.
2. The owner writes `docs` to the focus: `docs` runs first. "Why" names the entry
   of the control board, the rules and the facts.
3. Another focus, another order. No code and no manifest changed.
4. A handoff names `lint`. It goes before the focus.
5. The space gets a criterion of its own, `cheap`, and a strategy that puts it
   first. The focus decides between the other two.
6. The operator rules let no agent steer. A rating rule over facts that are not
   there is refused with the reason, and the old rules stay.
7. Closed and opened again: the board still steers, and the earlier choice is in
   the journal.
