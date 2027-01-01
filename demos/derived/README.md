# Demo: derived sections, no model

A person and an agent keep a checklist; two experts of kind `function` keep the
sections `progress` and `headline` current, like formulas in a spreadsheet. The
space is [release/space.toml](release/space.toml), the two functions and the
work are in [run.lisp](run.lisp). What is shown is described in
[docs/SPACE-S5A.md](../../docs/SPACE-S5A.md).

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/derived/run.lisp --quit
```

[demo-output.txt](demo-output.txt) is a captured run, and every run prints the
same. The space directory is copied to a temporary directory first.

What to look for:

1. One change of the checklist reaches `headline` through `progress`.
2. The owner may write everything else, but not a derived section.
3. An item the function cannot read: both sections go instead of showing an old
   answer, the error is on the board's log, and the next good checklist brings
   them back.
4. A write made just before the space closed is caught up with after opening.
5. An expert of a kind nobody supplies signals `unknown-expert-kind`; the
   `skip-expert` restart opens the space without it.
6. A circle of derived sections is refused when the space is loaded.
