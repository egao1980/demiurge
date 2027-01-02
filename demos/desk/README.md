# Demo: a release on one space

The release desk of a small library. Version 1.4.0 of textkit has to get out of the door,
and its tests fail on two machines. An owner, two agents and eight experts do the job on one
space, [release/space.toml](release/space.toml), with one journal: they find out what broke,
share the work, plan it, write the notes and publish. Every part of
[docs/SPACES.md](../../docs/SPACES.md) takes part. No network, and no model: the models have
scripts.

- [demo-output.txt](demo-output.txt) is the story, from [run.lisp](run.lisp). Each step says
  which part did it.
- [desk.mp4](desk.mp4) is the film: the owner's console during the same job.
- [job.lisp](job.lisp) has the steps, [desk.lisp](desk.lisp) the desk they are done at. The
  integration suite, `demiurge/integration/tests`, does the same steps and checks what each
  leaves on the board ([tests/integration](../../tests/integration/desk-test.lisp)).

Run it from the repository root, on Windows with `cl-repo.cmd`, elsewhere with `cl-repo`. It
takes about half a minute once the systems are there:

```powershell
cl-repo.cmd ros run --load demos/desk/run.lisp --quit
```

It listens on loopback only, and starts one more Lisp, the child that stands for an ACP
agent, with `ros`. The terminal is in memory: no window opens.

Film it again, which needs Chrome or Chromium, and ffmpeg. The browser opens no window. Here
`demiurge` is the published one, 0.31.0 or later:

```powershell
cd demos/desk
cl-repo.cmd ros run --load record.lisp --quit
```

## Who does what

| Part | In this job |
|---|---|
| Manifest, members, gate (S1) | the desk; a visitor without a role may read nothing; an agent may not write the calendar |
| MCP tool `space`, approvals (S2) | the agents report, propose, ask to release; the owner answers |
| Tool `collab` on the space (S3, S7) | the fix is a task there |
| Harness turns (S4) | the writer runs in this process, the detective is an ACP child |
| `function` expert (S5a) | `counter`: how many jobs passed |
| Why and how (S5b) | the owner asks the console how the verdicts came about |
| `rules` expert (S5c) | `triage`: retry, fix, or more memory; withdrawn when the job passes |
| Control board (S5d) | a strategy settles who goes first; a handoff starts the writer |
| Impasses (S5e) | nobody knows the cause; solved in the workspace of the impasse |
| Checkers (S5f) | a cause must be in the log; the notes must say the cause |
| Recorded tool calls (S5g) | what the writer looked up is answered from the record in a replay |
| Console (S6, #105) | over `ui-wire`, and once more in this process |
| Memory (S9) | a block of notes, the chronicle, and the scribe that condenses |
| Bids (S10) | two agents and the build farm bid, the rule awards |
| Learning (S11, #116) | the owner's correction is a case, an agent's rule is tried on it, the owner accepts |
| `constraints`, `optimize` (S12) | `planner` gives jobs their days or says why not, `buyer` rents machines |

In the middle the desk is closed and opened again from its journal. Everything is as it was,
and nothing is run twice.

## What does not fit yet

The suite has the first three as `not-yet`: it tells when one of them is done.

- Enter in a form of the console does nothing over the wire, so the owner clicks the button
  ([ui-backend-tui#37](https://github.com/egao1980/ui-backend-tui/issues/37)).
- The impasse of the writer's refused draft stays open although claude-mac wrote the notes
  ([#131](https://github.com/egao1980/demiurge/issues/131)).
- The detective is asked at every impasse, also when it is about something else
  ([#133](https://github.com/egao1980/demiurge/issues/133)). "models asked" at the end of the
  story shows it.
- An impasse cannot be worked over the tool `space`: claude-win does it from Lisp
  ([#101](https://github.com/egao1980/demiurge/issues/101)).
- The writer is not asked again when its draft is refused; claude-mac writes the notes
  ([#92](https://github.com/egao1980/demiurge/issues/92)).
- The manifest needs the absolute path of the child's program
  ([#135](https://github.com/egao1980/demiurge/issues/135)).
- The console does not say which rule refused a write
  ([#136](https://github.com/egao1980/demiurge/issues/136)).
