# Images beside the instance, and the Lisp console

Queue items: egao1980/demiurge#137 (the launcher) and #129 (the Lisp console).
Related: [WORKERS.md](WORKERS.md) section 10 (who else starts images),
[CONSOLE-PEOPLE.md](CONSOLE-PEOPLE.md) (where the pane is on the screen),
[SPACE-S2.md](SPACE-S2.md) (the tool `space`, members, tokens).

Some people want Lisp at hand beside the plain console. What they type is code,
so the limits are the feature:

1. It runs in an image of their own. Never in the instance.
2. That image is the person, and nothing more. It reaches the space through the
   gate, as any client does.
3. Where images may run, and who may attach to the instance, is a rule of the
   operator's policy.

---

## 1. Refused, first

Each line is a test.

| # | What | Answer |
|---|---|---|
| 1 | a policy that forbids `start-image` | `space-forbidden`, no process |
| 2 | an agent or an expert asks for a REPL image | `space-forbidden`, whatever its roles |
| 3 | a console over ui-wire, and no operator rule names the remote image | `space-forbidden`, the owner too |
| 4 | the command does not start, or a system does not load | `image-did-not-start` with the end of its log; no process is left |
| 5 | a second image under one name in a space | `image-exists`; restart `use-existing` |
| 6 | the space directory as the image's working directory | `image-error`, no process |
| 7 | a closed space | `space-not-open`, no process |
| 8 | a write the gate refuses, from the person's image | `refused` in that image, with the policy's words; restarts `retry`, `use-value` |
| 9 | the image asks as somebody else | `not-you`, before anything is sent |
| 10 | the image's credential after the image was stopped | nothing listens there |
| 11 | attaching to the instance, and no operator rule names it | `space-forbidden`, the owner too |
| 12 | attaching as an agent | `space-forbidden`, also when a rule names it |
| 13 | an evaluation in the instance that cannot be recorded | it does not run |
| 14 | an agent runs a command of the pane | not available to it |
| 15 | an agent, or anybody else, can look at the window | the pane does not open, and closes when they come |
| 16 | a second connection to the image's port | refused by the system: nothing listens |

---

## 2. The launcher (#137)

System `demiurge/images`.

```lisp
(images:start-space-image space "repl/ada"
                          :member "ada"            ; who asks at the gate
                          :resource "repl/here"    ; what for, and where
                          :systems '("demiurge/client")
                          :memory 1024)            ; megabytes of heap
```

→ a `space-image`. An image runs once: one that ended is started again by who
asked for it. `stop-space-image`, `space-images`, `find-space-image`;
readers `image-name`, `image-space`, `image-member`, `image-unit`,
`image-connection`, `image-channel`, `image-alive-p`, `image-pid`, `image-log`.

- **A unit of a supervisor.** One supervisor for the instance
  (`images:*image-supervisor*`, made at the first image) and in it a scope for
  each space. What an image prints goes to the log of its unit. When the
  instance dies, its images are found by their unit files and stopped at the
  next start.
- **Two ways to talk.** `:talk :repl` (the default) starts the image through
  `repl-spawn` of a `repl-protocol` backend: the supervisor is the
  `repl-protocol:*image-launcher*`. `:talk :calls` gives the standard input and
  output of the image to the caller (`image-channel`), for the workers of #139.
- **The command** is this Lisp again, without init files
  (`repl-protocol:current-lisp-command`), or `:command`.
- **Its systems.** With `:lock`, the `cl-repo.lock` of a project, the image runs
  under `cl-repo run` in the directory of that project. That is not one in the
  space directory (line 6 above). Without one, the image finds the
  systems, and what they need, where the instance finds them.
- **The first start is slow.** What the image loads is compiled once, where
  cl-repo keeps compiled files for images that have Slynk: a minute or so for
  `demiurge/client`. After that a start takes a few seconds.
- **Its environment** is the instance's without what looks like a secret:
  `DEMIURGE_*`, and names with `TOKEN`, `SECRET`, `PASSWORD`, `CREDENTIAL`,
  `API_KEY` or `PRIVATE_KEY` in them.
- **Slynk** is what a REPL image serves. It is loaded there and not here, so it
  is installed by itself: `cl-repo install slynk`. Without it the image does not
  start, and the condition says so.
- **It ends with its space.** `close-space` stops it. A REPL image is not
  started again by itself: its state would be gone, and the person should know.
- **Nobody else talks to it.** Its port is on the loopback interface, and is
  closed as soon as the instance is connected (`repl-close-listener`).

An image is not told where the space directory or the journal is. It runs as the
same user of the operating system as the instance, so the file system is no
limit for it: see section 6.

### Where images may run

A request at the gate: action `start-image`, on one of

| Resource | |
|---|---|
| `repl/here` | a person's image, for a console on this machine |
| `repl/remote` | a person's image, for a console over ui-wire. It runs on the machine of the instance, not of the person |
| `worker/<name>` | a worker image (#139) |

Two rules of the instance, which no operator rule loosens:

- `repl/*` is for persons.
- `repl/remote` has to be **named**: an operator rule that permits it says so in
  its action. `(permit :id owner :when (role owner))` permits everything else to
  the owner, and not this.

```lisp
(permit :id ada-far-away :action start-image :resource "repl/remote" :when (member ada))
```

`named` is a fact about the request: the rule of the operator layer that decides
it has the action and the resource spelled out, with no `*` standing for them.
An `ask` counts too; then a person answers first.

---

## 3. The person's image (#129)

**One for each person in a space**, started at the first evaluation, kept
while the pane is hidden, and gone with the console. "Start it again" gives a
new one. What was loaded or defined in it is the person's and is kept nowhere. A
second console of the same person is told that the other one has it.

### How it reaches the space

The console opens an endpoint of its own for the image: the tool `space` over
MCP, on a free loopback port, with one token that means this person. Nothing
else is served there, and it ends with the image.

- The token is made for the image (32 random bytes). It is not the token the
  person came in with, and it is worth nothing after the image is stopped.
- It reaches the image over the connection the console evaluates on. It is not
  on a command line, in the environment, in a file, in a log, in the pane, or in
  the journal. The name for it in the image prints as `#<space builds as ada>`.
- Every read and write passes the gate as that member. There is no new
  authority, and the record says `ada`.

### What is there to type

System `demiurge/client`, package `demiurge/client`, used by the package
`demiurge-user` the prompt is in:

| | |
|---|---|
| `*space*`, `*me*` | the open space, and the member's name |
| `*item*` | the item that is open in the console, or `nil` |
| `(space-read *space* *me* "report")` | as `demiurge/space:space-read` |
| `(space-write *space* *me* "report" "…")` | as `space-write` |
| `(space-remove …)`, `(correct-entry …)`, `(ask-expert …)` | |
| `(read-item)`, `(write-item value)` | the same, short: `*item*`, or the item named |
| `(items)`, `(find-item "report")` | items as objects |
| `(helpers)`, `(requests)`, `(suggestions)` | the same for these |
| `(happened)` | the last changes |
| `(space-board *space*)` | the remote board of `blackboard-wire` |

It is a library for anybody: `(join-space :url … :token … :space …)` works in
any Lisp with the token of a member.

A refusal is the condition `refused`, with the operation, the item and the words
of the policy. Restarts: `retry` (the policy may have changed, or somebody
approved), `use-value`.

---

## 4. The pane

"Lisp" in the line of commands, and Ctrl+L, show and hide it. It is below the
body, in a split with it. Hidden, it is not in the tree. The prompt line of #150
goes under it.

```
─── 50% ─────────────────────────────────────────────────────────────────────
Your own Lisp, as ada. Nothing typed here runs in the instance.
[ Put timings in the prompt ] [ Start it again ] [ Use the instance... ]
Lisp:
> [ (write-item "All is well." "report") ]
  You may not write report.
  ...
[ Try again ] [ Go on with another value (the value in the prompt) ] [ Stop ]
> [ (items) ] [ Look inside ]
  => ([ report ] [ timings ])
```

- The newest is on top, under the prompt: it is in sight in a small window.
- **Objects.** Items, helpers, requests and suggestions print as
  `#<item report>`. Where the pane finds one of these, and the person can see
  that object, it is the button it is everywhere else: a click opens it, or
  fills the argument a command waits for. A text that looks like one is no more
  than that: a click shows what the person may see anyway.
- "Put timings in the prompt" is the way back: the item that is open on the
  right, as `(find-item "timings")`. `*item*` is that item, too.
- A click on a form that was typed puts it in the prompt again.
- "Look inside" walks a value with the inspector of `repl-protocol`. Not on the
  instance, where only what is typed is recorded.
- **A stop** shows what went wrong and the restarts as buttons. No backtrace;
  with "Exact terms" the type of the condition and the first frames.
- An evaluation that runs has a button to interrupt it. The console goes on. One
  form at a time. A new form while another is stopped leaves that one.

### Who sees it

The pane belongs to the person of the console. Its commands are for people
(`for-people`), and for this person only. It shows only while nobody else can
look at the window: no agent may read the run (`:agent-access`), and no other
member has a view of it. Otherwise it stays closed and says why. A policy of
ui-protocol that hides a part of a tree from an agent does not hold for who reads
the whole of it (egao1980/ui-protocol#144), so this is the strict answer. These
conditions are rules too: `*lisp-rules*` in `src/console/lisp.lisp`.

---

## 5. The instance itself

"Use the instance..." is offered when the policy says so: action
`attach-instance` on `instance`. The instance's own rules:

- it is for persons;
- it has to be named by an operator rule, like `repl/remote`. By default nobody
  may, the owner included;

and it is never offered over ui-wire unless a rule names
`instance/remote` as well.

```lisp
(permit :id owner-attaches :action attach-instance :resource "instance" :when (member ada))
```

While it is on, the pane says so, in the place of "Your own
Lisp": **"THE INSTANCE ITSELF. What you type runs in Demiurge and is
recorded as ada's."** Every prompt of the transcript says `instance>`. With the
pane hidden, a line under the commands says that the instance is still attached,
with the button to leave it.

- **Recorded before it runs.** Each form, each restart, attaching and leaving is
  an event in the journal: section `space/evaluation`, `(:number 3 :who "ada"
  :at … :form "…")`. The instance writes it. No member does. When it cannot be
  written, nothing is evaluated. "What happened" shows it.
- The gate is asked again at each evaluation. A rule that changed in between
  decides.
- It goes through `repl-protocol` too: a Slynk server in this process on a
  loopback port, which serves one connection and ends with it. It runs in one
  thread of the instance and starts no other (0.32.1). Slynk's usual way kills
  its threads when it stops, and on macOS a killed thread can take the whole
  process with it (egao1980/cl-stack#464). Leaving kills nothing either: what is
  still evaluated goes on to its end.
- While somebody is attached, an interrupt signal (Ctrl+C in a terminal that is
  not drawn on) stops what is evaluated there, and not the instance.
- It is the whole instance: whoever may do this can go around the gate. The
  record is what is left. That is why nobody may by default.

---

## 6. What this does not do

- **No confinement.** A person's image is a process of the same user as the
  instance. Code in it can read the files that user can, the space directory
  too if it goes looking. On a person's own machine they can do that anyway.
  Over ui-wire it is a shell on the server: that is why `repl/remote` has to be
  named. Running it confined (`supervisor-protocol` takes a
  `compute-protocol` confinement) is a follow-up.
- While the image starts, for the time between its first listening and the
  console's connection, another process of the machine could connect. It would
  find an image with no credential in it: the token is sent after the port is
  closed.
- The same for attaching to the instance: whoever connects first, in the moment
  before the console does, is served in its place. The console notices that
  nobody answers it and does not attach.
- An agent gets no image. That is another design.

Demo with a film: [demos/lisp-console](../demos/lisp-console/README.md).
