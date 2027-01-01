# Demo: the space runtime

A person, an agent, a visitor and an expert share one journaled board. The
space is [cl-stack/space.toml](cl-stack/space.toml), its operator rules are
[cl-stack/rules/space.policy](cl-stack/rules/space.policy), the work is
[run.lisp](run.lisp). No network and no real model: the expert's model is
scripted.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`. It loads the whole of `demiurge` first and prints nothing while it
does, which takes a few minutes.

```powershell
cl-repo.cmd ros run --load demos/space/run.lisp --quit
```

The transcript goes to standard output; [demo-output.txt](demo-output.txt) is
a captured run, and every run prints the same. The space directory is copied to
a temporary directory first, so no journal file is left here.

What to look for:

1. The guest has no role: it reads `space/manifest`, without the
   sections it may not read, and nothing else.
2. The owner plans, the agent adds tasks, the `union` merge rule keeps both, and
   the board knows who wrote what.
3. The refusal names the operator rule that decided (`plan-is-the-owners`).
4. A rule that asks: unanswered it is a refusal and nothing is written; with the
   `approve` restart the same write goes through.
5. A value that does not fit the schema of its section is not written.
6. A write straight on the board passes the same gate, and is refused when the
   thread acts as no member.
7. After close, load and open the sections and their authors are back.
8. The expert's model is offered one tool of the three in its catalogue: one is
   not permitted by the operator rules, one is not granted by `[[tool]]`. Its
   answer is written because `experts-answer` permits an expert `result`; its
   write to `prompt`, which no rule permits, is refused.
