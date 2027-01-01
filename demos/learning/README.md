# Demo: learning through review

An expert has rules for failed builds and misses one. The owner corrects it, an agent
proposes a rule, the rule is tried on the corrections, and then somebody accepts it. The
same for an agent that writes release notes, with a skill. The space is
[builds/space.toml](builds/space.toml), the work is in [run.lisp](run.lisp). What is shown
is described in [docs/SPACE-S11.md](../../docs/SPACE-S11.md). No model is configured: the
one of the agent is scripted.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/learning/run.lisp --quit
```

[demo-output.txt](demo-output.txt) is a captured run, and every run prints the
same. The space directory is copied to a temporary directory first.

What to look for:

1. A correction is a case: what the expert was given, and what it should conclude.
2. A rule is not accepted untried. This one breaks the case that was right, so it fails
   and stays on the board with that case. The same rule is not proposed again.
3. The narrower rule passes. The verdicts are as before: a trial changes nothing.
4. The author may not accept it. The agent `scribe` has to ask, and a person answers.
   Then the rule is in force, and the conclusion names it.
5. The skill is put before what the agent is asked. The trial runs the agent twice each
   way and offers it no tool that changes something.
6. Opened again the rule is still there, until it is taken back.
