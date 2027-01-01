# Demo: work goes to the best bid

A task asks for bids. Two agents and an expert of the space offer to do it, and a
rule awards it: not the first who takes it, and not who asks for the award. The space
is [studio/space.toml](studio/space.toml), the expert's rule is
[studio/rules/bids.dl](studio/rules/bids.dl), the work is [run.lisp](run.lisp).

The agents use the command line of `collab-mcp`, as they do with a shared server. No
model is configured, and nothing is rendered: the records say who does what.
Everything runs on 127.0.0.1 on a free port, in a temporary directory. A collab
server that runs on the machine is not touched.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`. It loads the whole of `demiurge` first, which takes some minutes the first
time.

```sh
cl-repo ros run --load demos/bids/run.lisp --quit
```

The transcript goes to standard output; [demo-output.txt](demo-output.txt) is a
captured run, and every run prints the same. What is shown is described in
[docs/SPACE-S10.md](../../docs/SPACE-S10.md).

What to look for:

1. The task asks for bids, by cost and then by time. A lane that takes what it can get
   does not get it.
2. Three bids. The farm is an expert: its bid is an entry that its rule derives from
   the task and a price list.
3. The award. The cheapest bid does not fit the needs, and the collab op `task-why`
   says so.
4. The price list changes, and so does the farm's bid. A price that is gone takes the
   bid back.
5. The failure path: an agent asks for an award before the deadline and is refused
   (`bids-open`); in Lisp, a lane that wants a task for bids takes the next open one
   with the restart `take-next-task`.
6. The winner gives the task back. Its bid goes and the next one gets it.
7. The space is closed and opened: the bids are in its journal, and a task without
   bids goes to the first taker, as ever.
