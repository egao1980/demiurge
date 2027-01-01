# Demo: the collab server as a space

The records of an old `collab-mcp` server move into a space. A server in a process
of its own serves them, is killed while a lane works, and goes on with everything it
had answered. The work is [run.lisp](run.lisp).

Everything is made up and in a temporary directory, on 127.0.0.1 and a free port. A
collab server that runs on the machine is not touched.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`. It needs SBCL, and loads the systems first, which takes some minutes the
first time.

```sh
cl-repo ros run --load demos/collab-server/run.lisp --quit
```

The transcript goes to standard output; [demo-output.txt](demo-output.txt) is a
captured run, and every run prints the same. What is shown is described in
[docs/SPACE-S7.md](../../docs/SPACE-S7.md).

What to look for:

1. An SQLite file of `collab-mcp`, with a message one lane has read.
2. The import, and the second one, which is refused.
3. Clients with a URL only. What was read there is not news here, numbers go on, a
   published version stays published, and the restart `take-next-version`.
4. A second server on the same records is refused.
5. `kill -9` in the middle of work: each answered call is kept, and none is half
   there.
6. The sections one op writes, in one update, and their author.
