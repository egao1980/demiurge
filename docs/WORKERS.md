# Workers: the kernel stays whole, expert code may run in worker images

**Status:** design, 2027-01-01. Issue [#132](https://github.com/egao1980/demiurge/issues/132). Nothing here is built. Part of [SPACES.md](SPACES.md); the slices are in its section 9.

The owner asked whether the Demiurge service should be separated from the blackboard image, and decided: **the kernel stays whole, expert code may run in worker images.**

- **The kernel** is the service process: the board, the journal, the gate, the control board, the agenda and the endpoints. It is not split.
- **A worker** is a second Lisp image that the service starts for a space. It runs code that is not rules: functions, checkers, solver runs, tool implementations, model turns.
- **One rule for everything: only the kernel touches the journal.**

This document was checked against the code of demiurge 0.28.1 (`7a8b2aa`). Section 1 says what was found, and where the issue was wrong.

---

## 1. What runs where today

Each finding names the definition it comes from.

**A write.** `space-write` (`src/space/board.lisp`) takes the lock of the space, asks the gate, applies the merge rule, checks the schema and calls `write-section`. Inside `blackboard-protocol:update-sections` the board's lock is held while the section-write interceptors run and the changes are committed; the gate on raw writes (`%gate-changes`) is such an interceptor, and the journal appends inside the same lock (B2). Watchers fire after the lock is released.

**Code that runs inside a write.** Merge rules (`find-merge-rule`, under the lock of the space) and schema checks (`%check-value`, under the lock of the board) are registered Lisp code. The issue's table does not have them. They stay in the kernel and must be short and pure.

**Experts do not run inside a write.** The issue says "in the service a function expert runs inside the update, so derived sections are current when the write returns". That is not so.

- An expert is a knowledge source. A write makes a KSAR; `spawn-ksar-worker` (`blackboard-protocol`) runs it on a thread of its own when the scheduler runs. `serve-spaces` starts the scheduler; without it `run-space` does.
- A `function` expert (`%derive`, `src/space/function-expert.lisp`) reads its inputs at one moment in one `update-sections`, calls the function with no lock held, and writes the value with its grounds (the inputs and their events).
- `rules` (`%conclude`), `constraints` and `optimize` (`%keep-answer`: "the solver runs with no lock held") and `reflection` do the same.
- So a derived section **already follows** the write, in the service too. Measured: by 7 to 8 ms (section 8).
- Nothing on the board marks a derived section as out of date. `stale-entries` computes it on request from the justifications.

**Checkers** (`%propose`, `%check-and-commit`, `src/space/checkers.lisp`) run on the thread of the writer, with no lock held, inside the writer's call. The proposal is kept in a workspace of its own while they run. The commit (`%commit-checked`) happens only if what the checkers read is unchanged, else the check is repeated (`*check-rounds*`). A checker that signals refuses (`%run-checker`). So "a proposal until the answer" and "fail closed" are already the rule.

**Model turns and tools.** An `agent` expert runs its harness turn on the KSAR thread (`run-harness-turn`, `src/harness.lisp`). The native harness runs the model loop in the service process. A function tool runs inside `space-call-tool` (`src/space/tool-calls.lisp`), which asks the gate and appends the record to the journal around it.

**The remote paths that exist.**

- The tool `space` and `blackboard-wire/mcp:make-remote-blackboard`: section reads and writes, one call each, values as text. "A read and a later write are two calls: another process may write in between." No event numbers, no grounds: `%section-op` calls `space-write` without `support`.
- **A wire admits only a `[[member]]`.** `admitted-p` (`src/serve/space-tool.lisp`): "an `[[expert]]` works inside the instance". A `[[member]]` of kind `service` writes as `:asserted` (`%member-origin`), cannot write a section an expert derives (the rule `derived-section`), and its writes to a checked section are proposals. So the issue's "a worker reaches the board as the expert's member" cannot be done today, and doing it would need a new authority on the wire: write as an expert, with grounds the client supplies.
- The `acp` harness (`src/acp-harness.lisp`) starts a child over standard input and output. The child's permission requests go to the gate and its file and terminal requests to the space's tools.
- The collab server holds one lock for a state directory (`%lock`, `src/collab-server/server.lisp`); a space served another way has none yet (#82).

---

## 2. What stays and what may move

The issue's table, corrected.

| Stays in the service (the kernel) | May run in a worker |
|---|---|
| board, journal, replay, snapshots | the function of a `function` or `reflection` expert |
| the gate (`space-request`, policies), approvals | the function of a checker |
| schema checks and merge rules (they run inside a write) | a solver run of a `constraints` or `optimize` expert, or of a program checker |
| the knowledge source of every expert: read the inputs at one moment, write the value with its grounds, withdraw on failure | the implementation of a tool written in Lisp |
| the agenda, the control board, impasse detection | a native harness turn (the model loop) |
| the record of tool calls and of turns | |
| what is data, and its evaluation: Datalog rules, policies, schemas, manifests | |
| the endpoints (MCP, collab, ui-wire) | |

The line is not "which experts" but "which part of an expert". The part that reads and writes the board stays. The part that computes may move.

---

## 3. Where an expert runs: declared, and decided by rules

```toml
[[worker]]
name = "compute"
systems = ["my-space-functions"]   # what the image loads
memory = "1g"                      # its heap
timeout = 30                       # seconds for one call

[[expert]]
name = "summarize"   kind = "function"   function = "summary"
watch = ["tasks"]    section = "summary"
runs = "compute"                   # or "service"; may be left out
effects = ["pure"]                 # the vocabulary of tools

[policy]
rules = "rules/space.policy"
placement = "rules/placement.dl"   # replaces the instance's default rules
```

- **The manifest declares.** `runs` names `service` or a `[[worker]]`. `[[checker]]` and `[[tool]]` entries take the same key.
- **With no `runs`, rules choose.** Datalog (`logic-protocol`) derives the place from facts about the expert: its kind, its effects, whether it calls a model, whether it is registered Lisp code. The instance has a default rule set. The first one is: everything runs in the service. A space's `placement` file replaces it.
- **The policy restricts.** A place is a request at the gate: action `run`, resource `place/service` or `place/worker/<name>`, with the same facts. The operator layer can forbid, for instance code that is not pure in the service, or a model turn in the service. Inner layers only tighten, as everywhere.
- **A forbidden place fails closed.** The expert is not started (`expert-place-forbidden`; restarts `skip-expert`, `use-place`). It is never moved silently to another place.
- **Who may change it.** The place is part of the manifest. Changing it is changing the manifest, under the rule for that. No expert moves while its space is open.
- `(expert-place space name)` gives the place and the rule that gave it, so the console and `why` can show it.

---

## 4. The worker: called by the kernel, not a member

The issue asked for "a worker is a member: it reaches the board over the endpoint, as the expert's member". Against the code this is the wrong shape for functions, checkers and solvers, for four reasons.

1. They take values and return values. None of them needs the board (`%compute`, `%ask-checker`: "it gets the values and not the board").
2. Reading the inputs at one moment, their event numbers, the grounds of the result and the check that the inputs still hold need the board's lock. They are the kernel's work and cannot be done in two wire calls.
3. A worker that writes as the expert needs a new authority on the wire. The issue itself rules that out: no new authority, no second way in.
4. It costs three or more round trips and a `watch` (section 8) where one call does.

So:

- **The kernel calls the worker.** The knowledge source stays in the service. Where it would call the function, it sends the name and the input values and gets a value or a failure back. It writes the result itself, as the expert, with the grounds it has.
- **The worker gets no credentials and no way into the space.** It is a child process that talks on its standard input and output (MCP over stdio: `hello` and `call`). It never sees the space directory. If it asks the instance's endpoint, it is nobody there.
- **Values cross as the text of one S-expression**, as on `blackboard-wire`: numbers, characters, strings, keywords, lists, vectors. An expert whose inputs or result are other objects cannot run in a worker.
- **A model turn is the one case that needs the space while it runs.** It uses the path that exists for that: the worker runs the agent behind ACP, and the service drives it with the `acp` harness. What the turn may do is what the turn was granted, asked at the gate call by call. That is the only sense in which a worker acts as a member.

"Only the kernel touches the journal" holds without exception.

---

## 5. Life cycle

- **Who starts it.** The service, when the space opens, in the background, and only for a `[[worker]]` that an expert is placed on. A space with no worker starts no second process.
- **How.** One `supervisor-protocol` unit for each worker, in a scope of the space, through `process-protocol`. The image loads the `systems` of its entry, resolved under the `cl-repo.lock` of the space.
- **One for each space.** Workers are not shared between spaces: other code, other policies, and a worker ends with its space. A space may have several (`compute`, `models`).
- **One call at a time** for each worker in the first slices.
- **A crash:** the unit restarts with backoff, three times by default; after that it is `down` until the space is reopened. A call under way fails.
- **A hang:** each call has a deadline (`timeout`). When it passes the call fails and the unit is killed and restarted; a Lisp function that computes cannot be asked to stop. An answer that comes late is dropped.
- **Memory:** the heap size of the image (`memory`). A worker that runs out dies; the kernel does not. Limits of the operating system come through `compute-protocol` where its backend has them (not on macOS; Windows is planned there as R4e).
- **What the board shows.** The instance's section `space/workers`: each worker with its state (`starting`, `ready`, `busy`, `restarting`, `down`), since when, and the last failure.
- **Close and reopen do not depend on it.** Closing stops the scope and does not wait for an answer. Opening replays the journal, which has every value; then the derived sections are brought up to date as today (`%recompute-derived`), by whichever place their expert has now.

---

## 6. Code in the worker

- The manifest names the systems (`systems`). The worker loads them; they register their functions as they do in the service today (`register-expert-function`, `register-section-checker`).
- At `hello` the worker says which names it has and its **code identity**: the systems with their versions, and the digest of the lock it ran under; `unpinned` for a system from a local checkout.
- An expert whose function the worker does not have is not started. The service need not have the code loaded at all.
- The grounds of a value computed in a worker name the function and the code identity. `entry-justification` shows them.
- **When the code differs from what the journal recorded,** nothing is refused. Replay does not run code. On open the derived sections are recomputed, and the new entries name the new identity, so the change is visible in the history.

---

## 7. Timing, and checkers

**Derived sections.** The rule does not change, because it is already the rule (section 1):

- A write returns when it is committed. It does not wait for what is derived from it, in the service or in a worker.
- Until the expert has run, the derived section holds its older value, and `stale-entries` names it.
- When the computation fails, the derived section is withdrawn: "a derived section never holds a value its inputs do not give" (`%derive`). For a worker, a failure is also: no answer in time, a worker that is down, a value that does not cross.
- If a goal needs the withdrawn section, the impasse of S5e for a goal nothing gives opens. There is no new kind of impasse; `space/workers` says why.
- A caller that wants to wait has what exists: the op `ask`, and `wait-until-idle`. A call to a worker that is under way counts as work under way.

"The write may wait up to a bound" is turned down: no write waits for experts today, and a write that sometimes waits is harder to reason about than one that never does.

**Checkers.** The writer's request waits for its checkers, as today.

- Only an answer that accepts lets the value through.
- No answer in time, a worker that is down, a failure, a malformed answer: a refusal. The proposal stays in its workspace with the verdict, where `space-proposals` shows it.
- **Never accepted by default.** A late answer changes nothing.

---

## 8. What it costs

Measured on the Windows workstation, SBCL 2.6.11, demiurge 0.28.1, in one live image (`demiurge-workers-design-win-a91e`). The store (SQLite journal) was in the worktree on `D:`, not under `%TEMP%`.

- **The job:** a section `tasks` with 200 records (20.6 KB as text) and with 2000 (210 KB). The function counts by status, sums effort by owner and picks the top ten. Alone it takes 0.05 ms and 0.5 ms.
- **In the service:** a `function` expert, the scheduler running as `serve-spaces` starts it. 100 and 50 rounds.
- **Over the wire:** the same function in a member of kind `service`, in the same image, over MCP streamable HTTP on loopback: `make-remote-blackboard` on the tool `space`, told of the write by the op `watch`. 20 rounds each, 50 ms apart.

| Median, ms | 200 records | 2000 records |
|---|---|---|
| the write itself returns | 19.8 | 79.9 |
| **in the service: the derived section follows the write by** | **7.1** | **8.3** |
| over the wire: woken by `watch` after the write | 9.3 | 96.7 |
| over the wire: read the inputs | 6.9 | 57.5 |
| over the wire: write the result | 9.5 | 10.5 |
| **over the wire: the result follows the write by** | **27.0** | **163.8** |
| the smallest round trip (read a small section) | 2.1 | 2.5 |

What the numbers say:

- The function is a hundredth of the cost. The journaled write of the input is most of it.
- Through the existing wire as a member, the result comes 4 to 20 times later than in the service, and the cost grows with the size of the inputs (about 0.3 ms for each KB, each way it crosses).
- A call from the kernel (section 4) pays the inputs once and needs no `watch`: expect 2 ms and 0.3 ms for each KB of input. To be measured when it exists (W2).
- **`watch` reads the whole journal on each call.** With 140 events a `watch` with nothing new took 131 to 267 ms, and a loop of write and watch went from 42 ms a round to about 1.1 s after 280 rounds. In one run with about 600 events the image, with a heap of 1 GB, stopped answering. Filed as #146. It is one more reason not to build workers on `watch`.
- **A second process:** an idle image with `demiurge/space` and the wire loaded takes 126 MB (working set) and 22 s to load from compiled files.

Limits of the measurement: one machine, both ends in one image, HTTP and not stdio, few rounds.

**Defaults that follow.**

- Everything runs in the service unless the manifest or a rule says otherwise. A personal space with three small pure functions needs no second process.
- A worker pays off when the code runs long (a model turn, a solver with a large budget), when it may hang or exhaust memory, or when the operator does not want it in the kernel's image. Below about 10 ms of computing a worker only adds delay.

---

## 9. Same result either way

An expert gives the same board whether it computes in the service or in a worker. Because the knowledge source, the gate, the journal and the grounds are the same code in both cases, only the call differs.

- The existing suites run for both places, with `deftest-parametrize` over the place: function experts and derived sections (S5a), origins and justifications (S5b), checkers (S5f), recorded tool calls and replay (S5g), solvers (S12), harness turns (S4).
- Compared: the sections, the journal events without their times, `entry-justification`, `entry-origin`, `space-tool-calls`. The code identity is the one permitted difference.
- Replay never needs the worker: a test replays a journal written with a worker in a process that has none.
- The integration scenario (#124) later runs both ways.

---

## 10. Shared with the user's REPL image (#129)

The Lisp console's image for the user follows the same pattern: a separate image, so that a mistake there cannot damage the instance.

- **Shared:** how an image is started for a space (the command, the systems and their lock, the heap, the `supervisor-protocol` scope, and the policy rule that says where images may run). One launcher, built once (#137): `demiurge/images`, [IMAGES.md](IMAGES.md) section 2.
- **Not shared:** the REPL image talks through `repl-protocol` and reaches the space from outside as the person, a member, through the tool `space`. That is right there: it is a person's own code, not an expert's. A worker talks calls and is no member.

---

## 11. The full split, turned down

Considered: the board in an image of its own, the service as its client.

Turned down, because a write is one step under one lock. The gate decides inside `update-sections` against the state the write will change, the journal appends inside the same lock, a checked value commits only if what was checked still holds, and `take-task` is exactly-once because one process owns the board. With the board elsewhere every one of these is a round trip (2 ms at best, measured, against microseconds) or a distributed transaction.

Not to be proposed again without a new fact, such as a board that must live on another machine than its gate.

Workers on other machines are not in this design. Nothing here prevents them: a worker needs only a channel for calls.

---

## 12. Refusal cases

Each is a test, written before the code.

1. A place the policy forbids: the expert is not started, the space opens without it.
2. `runs` names a worker the manifest does not have: a manifest error.
3. The worker does not have the function: the expert is not started.
4. No answer in time: a derived section is withdrawn; a checked value is refused. Never accepted.
5. The worker dies in a call: the same; it restarts, and is `down` after its restarts.
6. An answer after the deadline: dropped.
7. A value that does not cross, or a malformed answer: a failure of the function.
8. A result that fails the schema of its section: refused by the kernel, as today.
9. A worker that asks the instance's endpoint: nobody, no rights.
10. A second process that opens the space directory: refused (#82).
11. Closing a space with a call under way: the close does not wait, and nothing of that call is written.

---

## 13. Build

Each slice is a queue item; the queue ranks them.

| Item | What | Needs |
|---|---|---|
| #137 | the image launcher, shared with #129 | |
| #138 | W1: `[[worker]]`, `runs`, `effects`, placement rules, the gate action; no process | |
| #139 | W2: the worker image; function experts computed in it; `space/workers`; both-ways suite for S5a and S5b; the measurement repeated | #137, #138 |
| #140 | W3: checkers in a worker, fail closed | #139 |
| #141 | W4: the code identity, recorded and shown | #139 |
| #142 | W5: Lisp tool implementations in a worker | #139 |
| #143 | W6: solver runs in a worker, through a boundary of values | #139, #140 |
| #144 | W7: a native harness turn in a worker, as an ACP child | #139 |
| #145 | W8: the integration scenario both ways; defaults decided | #124, #139, #140 |
| #146 | `watch` and `history` read the whole journal on each call (a defect found here) | |

Found on the way, on another repo: `repl-spawn` on Windows in a cl-repo project (egao1980/lisp-mcp#230).

---

## 14. Left to the owner

1. **The worker is called by the kernel and is no member** (section 4), where the issue said "a worker is a member". Recommended: as designed here. A model turn keeps the member-like path through ACP.
2. **Model turns in a worker by default?** Recommended: yes, as the instance's default placement rule, once W7 is built and the integration scenario passes both ways (#145). Until then everything defaults to the service.
3. **A pure tool's recorded answer under another code identity:** reuse it (as today) or run the tool again? Recommended: run it again, since "the same arguments give the same result" holds only for the same code.
4. **A worker that is `down` after its restarts:** wait for a reopen, or let a person restart it from the console? Recommended: a console command, under the gate, in W2.
