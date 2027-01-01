# Demo: why does the board say that?

A person reports a slow build and enters timings, an expert of kind `function`
computes the slowest step, and an agent concludes a cause. Every entry says
where it came from and what it rests on. The space is
[incident/space.toml](incident/space.toml), the work is in [run.lisp](run.lisp).
What is shown is described in [docs/SPACE-S5B.md](../../docs/SPACE-S5B.md). No
model is configured: the script writes the agent's words.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/why/run.lisp --quit
```

[demo-output.txt](demo-output.txt) is a captured run, and every run prints the
same. The space directory is copied to a temporary directory first.

What to look for:

1. Three origins: entered, computed, asserted. What the agent says is marked an
   assumption: nothing checked it.
2. "Why" is a walk from an entry to what it rests on; "what would fall with it"
   is the walk back.
3. New timings with the same slowest step: the section is not written again, and
   its reason is the new timings.
4. The slowest step changes: the agent's entry stays and shows that its support
   changed since. Withdrawing it is slice S5c.
5. Support that is not on the board signals `invalid-support`; the `continue`
   restart writes the entry with the rest.
6. All of it is there after the space is closed and opened again.
