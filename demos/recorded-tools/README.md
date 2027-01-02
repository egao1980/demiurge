# Demo: recorded tool calls, no model

An owner and a worker call three stub tools through a space: a pure one, one
that runs a program and one that changes the world. Each stub prints a line in
brackets when it really runs. The space is [space.toml](space.toml), the work is
in [run.lisp](run.lisp). What is shown is described in
[docs/SPACE-S5G.md](../../docs/SPACE-S5G.md).

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/recorded-tools/run.lisp --quit
```

[demo-output.txt](demo-output.txt) is a captured run, and every run prints the
same. The space directory is copied to a temporary directory first.

What to look for:

1. Each call is on the record with its author, arguments, declared effects and
   the hash of its result.
2. After closing and opening, a replay of the same work runs nothing. The pure
   tool answers whoever asks; the two test runs answer in their order.
3. A pure tool with new arguments runs. A tool with effects does not: it
   signals `tool-call-not-recorded`, with restarts.
4. A request id has its effect once, replay or not.
5. A failed call is on the record and is not tried again behind your back.
6. The gate is asked before the record is.
7. The audit: the calls of one tool by one author.
8. An expert of kind `function` posts each note. Opening the space again posts
   nothing; a note written just before closing is posted after opening
   ([docs/SPACE-S5A.md](../../docs/SPACE-S5A.md), "Once for the same inputs").
