# Demo: drafts of a space, over the tool `space`

Two agents each work in a draft, a copy of the board, over HTTP with the MCP tool
`space`. Somebody else looks at what a draft would change and accepts it as one update, or
turns it down. The space is [builds/space.toml](builds/space.toml), its operator rules are
[builds/rules/space.policy](builds/rules/space.policy), the work is [run.lisp](run.lisp).
Everything runs on 127.0.0.1 on a free port. No model: the agents are scripted, the experts are
functions, and the one that asks a model (step 8) has a scripted one.

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with `cl-repo`. It
loads the whole of `demiurge` first and prints nothing while it does, which takes a few
minutes.

```sh
cl-repo ros run --load demos/drafts/run.lisp --quit
```

[demo-output.txt](demo-output.txt) is a captured run, and every run prints the same. A line
with a member and a JSON object is a call, the `=>` line under it its answer, without its
times. The space directory is copied to a temporary directory first. What is shown is
described in [docs/DRAFTS.md](../../docs/DRAFTS.md), sections 15 to 18, 20 and 22.

What to look for:

1. Two drafts side by side. The derived section `load` follows each plan, and the space
   stays as it is.
2. An expert wants to post to the chat. In the draft the call is refused and kept under
   `intended`; nothing is posted.
3. The refusals: one's own draft, no `seen`, an old `seen`, a checker that read what the agent
   may not read, a draft one may not read, and an op that takes no draft.
4. Another agent accepts. Both sections change in one event. The intended call is not run:
   the expert of the space makes its own.
5. The other draft is behind: both changed `plan`. A refresh asks which value holds.
   It brings the note of draft 1 along, and the announcer looks at it: its call is refused, and is
   not under `intended`, because the space has made it and draft 2 never changed the note.
6. Sent back with a question, then turned down with a reason. The plan is as before.
7. Somebody adds to the same list while codex looks at a draft. A merge rule joins the two, so
   the draft is not behind, and it is refused all the same: `seen` is for the draft and for the
   space. A client that sends only the number of the draft, as before 0.44.0, is told what to
   send.
8. An expert that asks a model is asked in the draft only. Who may not have one asked is told the
   same of an expert that is there and of one that is not. The cost is in the draft and in its
   record. After accepting, the space has the answer and asks nobody: one turn in all.
9. A call marked `asInSpace`: the space could not make it, the expert tries again in the draft,
   and nothing the draft changed is the reason.
10. The failure path in Lisp: `draft-behind`, its restart `refresh-draft`, and in it
   `draft-conflict` with `use-draft`. Then it is looked at again and accepted.
11. Without tokens everybody is the same member, so nobody accepts.
