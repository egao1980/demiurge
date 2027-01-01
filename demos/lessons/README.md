# Demo: lessons over MCP and in the console

An expert of a space has no rule for a build that ran out of memory. An agent teaches it
over the MCP tool `space`, and the owner decides in the console. The space is
[builds/space.toml](builds/space.toml), the script is [script.lisp](script.lisp). What is
shown is described in [docs/SPACE-S11.md](../../docs/SPACE-S11.md). No model is
configured: the script has the agents' words.

- [lessons.mp4](lessons.mp4) is the film (about a minute). Amber captions are steps of the
  owner, blue ones calls of an agent, with what it was told.
- [demo-output.txt](demo-output.txt) has the same screens as text, from
  [run.lisp](run.lisp).

The calls go over HTTP to a free port on loopback, each with the token of its member. The
terminal is in memory: no window opens, and nobody's mouse or keyboard is used. Run it
from the repository root, on Windows with `cl-repo.cmd`, elsewhere with `cl-repo`:

```powershell
cl-repo.cmd ros run --load demos/lessons/run.lisp --quit
```

Film it again, which needs Chrome or Chromium, and ffmpeg. The browser opens no window.
Here `demiurge` is the published one, 0.28.0 or later:

```powershell
cd demos/lessons
cl-repo.cmd ros run --load record.lisp --quit
```

What to look for:

1. The owner rejects what is *not* there, and says what should be. That is a case.
2. The first rule the agent proposes fails its trial: it answers the new case and breaks
   the old one. The console shows both scores and the reason.
3. The agent may try lessons and may not accept its own. The rule of the space says so,
   and the refusal names it. The console and the tool have no such check.
4. The owner accepts the second rule. "How?" names it as the reason of the new verdict.
5. Where the policy asks, the call of an agent waits until the owner answers under
   Requests. Here the answer is no, and the lesson stays in force.
6. The owner takes the lesson back.
