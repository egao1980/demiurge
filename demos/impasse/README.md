# Demo: what the experts cannot settle

Two experts, `tests` and `docs`, wait for the same plan and nothing prefers one of
them. There is also a goal that no expert keeps. Both are written down as an
impasse. The space is [release/space.toml](release/space.toml), the work is in
[run.lisp](run.lisp). What is shown is described in
[docs/SPACE-S5E.md](../../docs/SPACE-S5E.md). No model is configured: the script
writes what the agent would.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/impasse/run.lisp --quit
```

[demo-output.txt](demo-output.txt) is a captured run, and every run prints the
same. The space directory is copied to a temporary directory first.

What to look for:

1. The tie is an impasse with its reason, the rules and the facts. The work goes
   on in the agenda order.
2. The same tie again is the same impasse.
3. The agent writes a focus in the workspace. The board does not have it.
4. The result merges back. The entry names the agent and the impasse, the next
   plan runs in the new order, and the impasse is resolved.
5. Nothing gives the goal `cause`, and no expert keeps it: a second impasse.
6. The checker refuses the agent's guess. The same guess again is refused without
   asking the checker, with the reason it failed.
7. Closed and opened again: the second impasse is still open, with the attempt
   that failed.