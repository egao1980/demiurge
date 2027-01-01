# Demo: a warning that goes when its reason does

Lanes reserve versions. An expert of kind `rules` warns when two hold the same
one, an agent gives advice that rests on the warning, and then a lane releases.
The space is [releases/space.toml](releases/space.toml), the rules are in
[releases/rules/clashes.dl](releases/rules/clashes.dl), the work is in
[run.lisp](run.lisp). What is shown is described in
[docs/SPACE-S5C.md](../../docs/SPACE-S5C.md). No model is configured: the script
writes the agent's words.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/rules/run.lisp --quit
```

[demo-output.txt](demo-output.txt) is a captured run, and every run prints the
same. The space directory is copied to a temporary directory first.

What to look for:

1. The entries of `reservations` are facts, because the manifest says which
   relation and fields they have. The rules give the clash.
2. "Why" names the rule and the facts.
3. A query by pattern over the same facts.
4. One lane releases: the warning is retracted. The agent's advice stays, and is
   on the agent's list of stale entries.
5. Support that is gone signals `invalid-support`; the `continue` restart writes
   the entry without it, and nothing is stale any more.
6. An entry that is no fact: the expert keeps no conclusion it cannot prove, and
   it recovers.
7. Closed before the expert ran and opened again: the next run catches up.
