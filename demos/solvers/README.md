# Demo: a schedule from constraints, machines from an optimizer

Two experts that solve, declared in the manifest. `planner` (kind
`constraints`) keeps a schedule that breaks no rule of
[schedule.dl](release/rules/schedule.dl). `buyer` (kind `optimize`) rents the
cheapest machines that run all tests, [machines.dl](release/rules/machines.dl), on
[HiGHS](https://github.com/egao1980/optimize-backend-highs), a native solver that
computes in floats; [good-enough.dl](release/rules/good-enough.dl) decides whether
its answer is accepted. The space is [release/space.toml](release/space.toml), the
work is in [run.lisp](run.lisp). What is shown is described in
[docs/SPACE-S12.md](../../docs/SPACE-S12.md). No model is configured: the script
writes the agent's proposals.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`. The native solver is not a dependency of demiurge, so it is installed
first:

```powershell
cl-repo.cmd install optimize-backend-highs
cl-repo.cmd ros run --load demos/solvers/run.lisp --quit
```

[demo-output.txt](demo-output.txt) is a captured run. The space directory is copied
to a temporary directory first.

What to look for:

1. The schedule names its program, and each entry the rule and facts that allow it.
2. An agent's schedule is checked by the same rules. The refusal names the violated
   constraint and its facts; the restart `revise` takes another value.
3. With too few slots there is no schedule: it is withdrawn, and a section says
   which constraints cannot hold together. One more slot, and it is back.
4. The machines: HiGHS gives floats, and the answer says by what rules it was
   accepted.
5. A lower budget: the answer is still the best there is, and it is not good
   enough. It is withdrawn, with the limit it misses.
6. More tests than the machines can run: the rows that clash, with their facts.
7. Answers, reasons and justifications are there after the space is opened again.
