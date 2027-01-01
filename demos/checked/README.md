# Demo: an agent proposes, checkers decide

A person sets a budget, an agent proposes a schedule. Two checkers, plain Lisp
functions, decide whether it becomes an entry of the board. The space is
[release/space.toml](release/space.toml), the work is in [run.lisp](run.lisp).
What is shown is described in [docs/SPACE-S5F.md](../../docs/SPACE-S5F.md). No
model is configured: the script writes the agent's proposals.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/checked/run.lisp --quit
```

[demo-output.txt](demo-output.txt) is a captured run, and every run prints the
same. The space directory is copied to a temporary directory first.

What to look for:

1. The accepted entry names its checkers and what they read, and is no longer an
   assumption.
2. The refused one signals `section-check-failed`. The board keeps the earlier
   schedule; the proposal stays beside it with the reason.
3. `revise` proposes another value, as often as it takes.
4. `abandon` takes the proposal back.
5. A raw board write of the agent is refused.
6. A new budget does not withdraw the schedule: the verdict shows that what it
   was based on changed since.
7. Verdicts and refused proposals are there after the space is opened again.
