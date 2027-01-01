# Demo: two lanes and the person who watches them

Two agents coordinate with the tool `collab`, as they do with a `collab-mcp`
server, and a person sees the same records as sections of the space. The agents
use the command line of `collab-mcp`, which is not changed for this. The space is
[lanes/space.toml](lanes/space.toml), its rules are
[lanes/rules/space.policy](lanes/rules/space.policy), the work is
[run.lisp](run.lisp).

Everything runs on 127.0.0.1 on a free port, with a database in a temporary
directory. A `collab-mcp` server that runs on the machine is not touched.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`. It loads the whole of `demiurge` first and prints nothing while it
does, which takes a few minutes.

```sh
cl-repo ros run --load demos/collab/run.lisp --quit
```

The transcript goes to standard output; [demo-output.txt](demo-output.txt) is a
captured run, and every run prints the same. What is shown is described in
[docs/SPACE-S3.md](../../docs/SPACE-S3.md).

What to look for:

1. `/health`, and two lanes that announce themselves.
2. The owner's view: the sections, read with the tool `space`. It is a plain
   text view made for this demo, and not the console app.
3. A version that is already reserved is refused by collab, with its own error.
4. A question, its answer, and the line a shell prompt shows, read with one bare
   `tools/call`.
5. A task goes from one lane to the other.
6. The failure path: an op that a rule forbids, one that waits for the owner and
   is denied, and the owner who cannot write the records by hand.
7. After a restart the records are there.
