# Demo: a memory that forgets what was wrong

A team looks for the reason its CI is slow. An agent keeps a small block of notes, the
turns of an agent expert are on the board, and a reflection expert condenses the
findings. Then one of them turns out to be wrong. The space is
[ci/space.toml](ci/space.toml), its policy
[ci/rules/space.policy](ci/rules/space.policy), the work is in [run.lisp](run.lisp).
What is shown is described in [docs/SPACE-S9.md](../../docs/SPACE-S9.md). The models are
scripts: no provider is configured.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`:

```sh
cl-repo ros run --load demos/memory/run.lisp --quit
```

[demo-output.txt](demo-output.txt) is a captured run, and every run prints the
same. The space directory is copied to a temporary directory first.

What to look for:

1. A block has a limit. A text that is too long is refused and not cut.
2. Each turn is a section, `memory/chronicle/helper/<n>`, written by the expert
   under the gate.
3. The model gets the versions of the findings, with their authors. The summary
   names what it was made from. With nothing new the model is not asked.
4. The cause is withdrawn: the summary that rested on it goes, and the model that
   makes the next one is not shown the last. What the agent built on it is stale.
5. Support that is gone signals `invalid-support`; the `continue` restart writes
   without it.
6. After a compaction the justification still says that two versions of `finding`
   were read, and that the journal has one of them.
7. Opening the space asks no model. The agent knows what was said the day before.
   Then the last summary stands in for the version that is not in the journal.
