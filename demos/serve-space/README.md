# Demo: a space served to people and agents

A person and an agent work on one board over HTTP with the MCP tool `space`. The
space is [cl-stack/space.toml](cl-stack/space.toml), its operator rules are
[cl-stack/rules/space.policy](cl-stack/rules/space.policy), the work is
[run.lisp](run.lisp). Everything runs on 127.0.0.1 on a free port. No real
model: the expert's model is scripted.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with
`cl-repo`. It loads the whole of `demiurge` first and prints nothing while it
does, which takes a few minutes.

```sh
cl-repo ros run --load demos/serve-space/run.lisp --quit
```

The transcript goes to standard output; [demo-output.txt](demo-output.txt) is a
captured run, and every run prints the same. A line with a
member and a JSON object is a call, the `=>` line under it its answer. The space directory is copied to a temporary
directory first. What is shown is described in
[docs/SPACE-S2.md](../../docs/SPACE-S2.md).

What to look for:

1. The bearer token decides who asks. `watch` answers with the other member's
   change.
2. Refusals name the rule. An argument `member` changes nothing. The list of the
   agent has no `accounts`.
3. A write that a rule asks about waits. The agent cannot answer it, with the op
   `answer` or by writing `approval/1`; the owner can.
4. An approval is for one value: another one asks again, and is denied here.
5. No answer by the deadline is a refusal, and nothing was written.
6. A draft shows in the space when somebody else has looked at it and accepted it.
7. The expert's answer is a section. The tool it looks things up with is granted
   in `space.toml`.
8. The same space as a board in the agent's own image, with the same refusals
   as conditions.
9. Sections as MCP resources.
10. The failure path: without tokens a space is not served on `0.0.0.0`. The
    condition is `serve-error`.
