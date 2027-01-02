# Demiurge spaces: design

**Demiurge is a convenient, automated environment for solving problems.** A person says what is wrong or wanted; the repeatable work is done for them, and what needs a decision comes to them.

**Status:** design of record, 2027-01-01. Architecture review of [#27](https://github.com/egao1980/demiurge/issues/27). Nothing in this document is built unless a section says so.

Demiurge becomes a **personal blackboard expert system**. One Demiurge instance runs on a person's machine and holds their **spaces**. A space is a blackboard that the person and their agents work on together. Experts watch it and act, deterministic tools do the repeatable work, AI harnesses plug in as members, and UIs show the same state to everyone. `collab` becomes a client of such an instance.

The terms used below:

- **Instance**: one running Demiurge process. It owns the boards of its spaces. Nothing else writes them.
- **Space**: a named, journaled blackboard plus a manifest.
- **Member**: a principal that may act in a space: a person, an agent, a harness, or a service.
- **Expert**: a knowledge source installed in a space. It watches sections and acts.
- **Harness**: the loop that drives an LLM agent (native `ai-agent-protocol`, or an external one such as Claude Code or Codex).
- **Tool**: a capability operation with declared effects. Deterministic unless it says otherwise.
- **App**: a `ui-protocol` program whose model is a projection of sections.

---

## 1. Review of 0.4.5

What the review of the code and of the stack found. Each defect has an issue (section 9).

**Keep**

- The KSAR loop on `blackboard-protocol`, `agent-ks`, `decision-ks`, per-activation durable steps, effect receipts.
- `expert.toml` → manifest → domain, and the hash-verified bundle.
- Request session keys and the chronicle.
- `demiurge/ingest`, `/improve`, `/workflows`, `/observe` as they are. They become things a space can use, not the product's shape.

**Wrong for a shared space**

| Finding | Where | Consequence |
|---|---|---|
| No persistent board when serving. `ask-expert`, the AG-UI runner and the A2A handler make a fresh board per call. | `src/serve/` | There is nothing to share. This is the central change. |
| The agent loop is one hardwired call to `run-ai-agent`. | `src/agent-ks.lisp` | No other harness can take part. |
| Authorization fails open: no role grants configured means the full catalogue. | `catalogue-for-request` | A space must fail closed. |
| `tool-grants` are validated, then the KS gets the whole catalogue. | `%ks-from-definition` | Grants must restrict. |
| Checks cover capability operations only. Sections, `ask_expert`, feedback and workspace tools are unchecked. | serve, corporate profile | One gate for every request (section 4). |
| `[serve]` and `improve.schedule` are parsed and dropped. KS `kind` is ignored. | `expert-config.lisp`, `install.lisp` | A manifest key with no reader is a defect. |
| About 50 `find-symbol` sites and 12 runtime `asdf:load-system` calls. | all subsystems | Against the public-interface rule. Each becomes a declared dependency or an optional system. |
| No use of `policy-protocol` or `logic-protocol`. Rules are bespoke code. | corporate profile, capability interceptors | Rules move to the logic family. |
| Human approval is a restart inside a workflow, not board state. No remote way to answer. | `await-approval` | Approvals become sections any member's UI can answer. |
| Sections are flat keywords with no convention. | everywhere | Namespaced keys (section 3). |

**Out of the personal product.** The corporate profile (OIDC, LDAP, tenants, Postgres; 1315 lines, a third of the core) moves to its own system, `demiurge/corporate`, unchanged. It stays tested and published. The core no longer depends on `cl-stack-oauth2`, `cl-stack-jwt` or `ldap-protocol`. Its tenant and role code is replaced in the core by members and policies.

**What the stack has now that 0.4.5 predates**

| Need | Use | State |
|---|---|---|
| Allow / ask / forbid with layers | `policy-protocol` 0.9 (`make-layered-policy`: inner layers only tighten) | published |
| Facts and rules | `logic-protocol` 0.10 + Datalog backend | published |
| UI with agents as participants | `ui-protocol` 0.29: an agent is a view with an agent principal; `:agent-access`, `ui-act`, approvals only a person can answer | published |
| Commands | `command-protocol` 0.1.2: effects, `:enabled-when` policies | published; the tool adapter (K1) is not |
| Remote UI | `ui-wire` 0.16: WebSocket, pairing, credentials | published |
| External harness | `acp-protocol` + `acp-backend-stdio`: `connect-acp-stdio` starts an agent child | published |
| Tool effects | `agent-tools` permission resources, `lisp-mcp` `form-resources` | published |
| Running and confining | `compute-protocol`, `supervisor-protocol` scopes, `repl-protocol` | published; Windows confinement is later work |
| Diff and history | `diff-protocol` three-way; `revision-protocol` refs, merge base, composite commits | published |
| Decision points as conditions | agent-policy brief, P0–P4 | **not built** |

---

## 2. A space, as data

A space is a level above `expert-domain`. A domain is one expert package; a space holds any number of them next to members, tools and apps.

```toml
[space]
name = "cl-stack"
description = "Work on the cl-stack repositories"

[[member]]                      # who may act
name = "owner"      kind = "person"   roles = ["owner"]
[[member]]
name = "claude-win" kind = "harness"  roles = ["agent"]  harness = "claude-code"

[[section]]                     # declared shared state
key = "collab/tasks"   schema = "collab-task-table"   merge = "union"
[[section]]
key = "plan"           schema = "markdown"            merge = "three-way"

[[expert]]                      # who reacts
name = "triage"   kind = "rules"   rules = "rules/triage.dl"   watch = ["collab/tasks"]
[[expert]]
name = "cl-dev"   kind = "agent"   bundle = "cl-dev-expert@0.4"  harness = "native"

[[harness]]                     # how agents are driven
name = "native"       kind = "native"
[[harness]]
name = "claude-code"  kind = "acp"   command = ["claude", "--acp"]

[[tool]]                        # what may be called
catalogue = "collab"
[[tool]]
catalogue = "lisp"    grants = ["read", "compile"]

[[app]]
name = "console"   program = "demiurge/console"

[policy]
rules = "rules/space.dl"        # operator rules, Datalog
```

- The manifest is plain data (`schema-protocol` checked, TOML or sexp). Every key has a reader; an unknown key is an error, as today.
- `(load-space path)` → a `space`; `(open-space name)` replays its journal and starts its experts; `(close-space space)` stops them. `(find-space name)`, `(list-spaces)`.
- A space lives in `<data-dir>/spaces/<name>/`: `space.toml`, `rules/`, the journal, snapshots.
- An `expert-domain` installs into a space as one `[[expert]]` of kind `agent` with its bundle. `run-expert` on a bare domain keeps working: it makes an anonymous one-member space. That is the compatibility path for the existing tests and demos.

---

## 3. The board

**One process owns a board.** The board is in memory in the instance; the journal makes it durable. Every other party is a client over a wire (section 7). Two processes never open one journal.

**Keys.** Keywords with a namespace before the first `/`: `:collab/tasks`, `:expert.cl-dev/result`, `:member.owner/inbox`, `:approval/17`. `:space/*` is the instance's own (manifest, members, agenda, errors). A section not declared in the manifest can be written only inside an expert's own namespace.

**Sections are typed.** A declared section has a schema and a merge rule (`overwrite`, `union`, `three-way` through `diff-protocol`, or a named function). A write that fails the schema is refused with `section-schema-error`.

**Every write has an author.** The journal event carries the member, the request id and, for a tool result, the tool, its arguments and a content hash. Provenance is read from the journal, not stored twice.

**Needed in `blackboard-protocol` and `blackboard-journal` first** (they are the owners; Demiurge does not work around them):

1. `update-sections`: read-modify-write of several sections under the board lock, watchers fired once after it. Today `write-section` is atomic for one section and `merge-workspace` writes key by key.
2. The journal appends inside that lock and records one ordered event per update. Today the append happens after the lock is released, so two writers can journal in another order than memory, and a crash between the two loses a write.
3. Snapshots: replay from the newest snapshot plus the tail. Today every append counts the whole history.
4. A write hook on the board (`section-write` interceptor), so the gate of section 4 sees section writes. Today interceptors see `invoke-operation` only.

**History.** The journal is the linear history. A `fork-workspace` is a branch; merging it is one `update-sections`. Mapping a space to `revision-protocol` (named refs, `commit-composite` over sections, files and conversation) is a later slice: nothing in the first slices needs more than the journal and workspaces.

**Several people editing one section.** Section-level: a write carries the version it was based on; a stale write is merged by the section's rule or refused (`section-stale`, restarts `merge`, `overwrite`, `abandon`). No CRDT. `ui-protocol` already has the same three stale rules for views.

---

## 4. Members and the gate

A request is anything a member asks of a space: read a section, write one, call a tool, start an expert, answer an approval, change the manifest.

```lisp
(space-request space member action resource &key arguments)   ; → permit, ask or forbid, with the reason
```

- One function decides, for every wire and for in-process experts alike. It evaluates a `layered-policy`: instance defaults, then the space's operator rules, then policies the space has accepted from agents. Inner layers only tighten.
- **Fail closed.** No rule permits: forbidden. A member with no role can read `:space/manifest` and nothing else.
- **Ask** writes an `:approval/<n>` section (who, what, why, the rule that asked) and the request waits. A person answers it from any app, or from MCP with `space.answer`; an agent cannot answer for a person. An unanswered ask is a denial after its deadline.
- Facts the rules see: member, kind, roles, the action, the resource and its permission resources (`tool-permission-resources`, `form-resources`), the section's namespace, the expert on whose behalf a harness acts.
- `policy-explain` gives the reason shown to the member. A refusal is the condition `space-forbidden` with the explanation.
- Names are claims until a wire authenticates them. Loopback with no token gives the member `local`; the LAN needs a token or a `ui-wire` pairing. The manifest says which members a wire may admit.

The agent-policy brief (decision points as conditions with a `use-decision` restart, milestone P4) fits on top: a run inside a space has the space's policies and then its members as the handlers. It is not built and the first slices do not wait for it.

---

## 5. Experts and deterministic tools

The rule of the design: **what can be decided or done without a model is, and the board shows which was which.**

**Expert kinds**

| Kind | What runs | Deterministic |
|---|---|---|
| `rules` | Datalog over section facts (`logic-protocol`). Derived facts are written to its result sections. | yes |
| `function` | A named Lisp function over the watched sections. | yes |
| `constraints` | A constraint program over section facts, solved by SAT ([SPACE-S12.md](SPACE-S12.md)). One solution, or why there is none. | yes |
| `optimize` | An optimization problem that rules derive from section facts; rules decide whether the answer is good enough. | with an exact backend |
| `decision` | Today's `decision-ks`. | given its inputs |
| `agent` | Today's `agent-ks`, through a harness (section 6). | no |
| `reflection` | Condenses the journal of the watched sections into one ([SPACE-S9.md](SPACE-S9.md)). | with a function |
| `member` | A person or an external harness that takes work the board offers it. | no |

Section 11 extends this section: control moves to a control board (`:space/control/*` in place of the single `:space/agenda`), entries carry justifications and are retracted when their support goes, and a model is asked at an impasse.

**Control.** Today an expert fires when its watched keys are present. That stays as the mechanism. On top, a space may have a `rules` expert as its controller: it reads the board's facts and writes `:space/agenda` entries naming which expert should act next and why. An agent expert can require such an entry as its precondition. Selection is then declared, explained (`explain`) and replayable, and a model is asked only when the rules say so.

**Tools**

- A tool is a capability operation. Its definition declares its effects (`:pure`, `:reads`, `:writes`, `:network`, `:runs`) and its permission resources. A `[[tool]]` entry with `grants` restricts an expert or member to those.
- One definition serves agents, MCP clients and UIs: the same operation is a `command-protocol` command in an app (adapter K1 in `command-protocol`, to be built there).
- A tool call through a space is recorded: request, author, arguments, result hash. A `:pure` tool with the same arguments is answered from the record on replay.
- The first catalogues: `collab` (section 8), `lisp` (lisp-mcp's tools), `files` and `shell` (`agent-tools`, confined through `compute-protocol`), `queue` (the GitHub queue scripts as operations).

---

## 6. Harnesses as plugins

The cut is today's single call site. A harness is an object; `agent-ks` holds one.

```lisp
(defgeneric run-harness-turn (harness space expert request &key on-event))
;; REQUEST: prompt, session key, tools (already granted), budget.
;; → a turn result: text, tool calls made, usage. Events go to ON-EVENT as they happen.
(defgeneric harness-capabilities (harness))   ; steering, interrupt, resume, approvals
(defgeneric interrupt-harness-turn (harness turn))
```

| Harness | Over | Notes |
|---|---|---|
| `native` | `ai-agent-protocol:run-ai-agent` | today's behaviour, moved behind the function |
| `acp` | `acp-protocol` client, `connect-acp-stdio` | starts any agent that speaks ACP as a child. Its permission requests go to the gate; its file and terminal requests go to the space's tools. |
| `code` | `cl-stack-code` SDK (`make-client`, `client-turn`) | plan and preview modes map to approvals |

Two of these exist in the stack today, so the generic function has its second user from the start.

An external harness that nobody started (a Claude Code session that connects to the instance's MCP endpoint) is not a harness object. It is a **member** of kind `harness`: it reads and writes sections and calls tools through the gate like any client, and it can take work offered to it. That is how this workspace's coding agents take part.

Every turn is a span (`demiurge.harness.turn`) and a journal event, whichever harness ran it.

---

## 7. Wires and apps

The instance serves one endpoint per wire for all its spaces. Every request goes through the gate.

**MCP** (streamable HTTP and stdio). Section tools are new; `blackboard-wire` projects capability operations only.

| Tool | Does |
|---|---|
| `space` | one tool, argument `op`, like `collab`: `list`, `manifest`, `read`, `write`, `update`, `watch` (long poll from a cursor), `history`, `draft`, `approvals`, `answer`, `ask` (post a request for an expert) |
| each granted catalogue | as today, one tool per operation, or one tool per catalogue with `op` where the catalogue says so (`collab`) |

Sections are also MCP resources (`space://<space>/<key>`) with subscriptions. The section tools and the board proxy belong in `blackboard-wire` (its owner), used by Demiurge.

**ACP, A2A, AG-UI.** ACP for harness children (section 6). A2A: a space is an agent to other spaces and tools; that is the interconnection model, with section subscriptions over it later. AG-UI stays for existing web clients.

**Apps.** An app is a `ui-protocol` program. Its model is a projection of sections; a section change arrives as a subscription message; its commands are the space's tools. An agent is one more view of the same program, with its own principal and `:agent-access` level, so an agent can be shown what the person sees and act where the policy lets it.

The first app is the **console**: sections with their authors, the agenda, members and presence, open approvals, the collab board and queue. It runs in the terminal (`ui-backend-tui`) and in a window or browser (`ui-backend-webview`), and remotely over `ui-wire`. Needs one new piece in Demiurge: the section-to-subscription binding.

---

## 8. collab as a client of an instance

Step A is built: [SPACE-S3.md](SPACE-S3.md). Step B is built: [SPACE-S7.md](SPACE-S7.md).

Today `collab-mcp` is its own server with its own SQLite file. The target: the instance serves the `collab` tool for a space, the records are sections of that space, and `collab-mcp call`, `scripts/collab.*` and the nudge are clients that need only a URL.

`collab-protocol` stays the contract. Its generic functions take a store; its conformance suite (100 shared cases) is the test of any store. That is the seam.

**Step A: the instance serves the tool, SQL stays.**

- `collab-mcp` exports `make-collab-tool (store)` and moves the tool and the text renderings (`inbox-text` and the others) to a system without the HTTP server, SQL and CLI dependencies. `start-server` uses it. No behaviour change.
- Demiurge mounts that tool for a space, over the existing `sql-store` and the existing file. The tool name, arguments, results and texts are the same, so every agent and script keeps working with `COLLAB_URL` pointed at the instance.
- The instance projects the records onto the board read-only (`:collab/hosts`, `:collab/lanes`, `:collab/reservations`, `:collab/board`, `:collab/tasks`), refreshed after each write. Experts and the console can watch them.
- The instance answers what the launchers check: `GET /health`, and a bare `tools/call` without `initialize` (the nudge does that).
- Writes go through the gate. That gives collab the write policy its brief lists as next.

**Step B: the records are sections.** After `update-sections`, ordered journaling and snapshots exist.

- `space-store`, a `collab-store` in `demiurge/collab`. Each op is one `update-sections`, so `mark-published` (reservation, mark, message, counter), `report-result`, `release-lane` and a non-peek `read-inbox` stay atomic, and `take-task` is exactly-once because one process owns the board.
- It passes the conformance suite, plus cases for replay after a restart, concurrent take and reserve, and a crash in the middle of an op.
- `wait-messages` waits on a condition variable outside the agenda; a long poll must not hold a KSAR slot.
- A one-time import from `collab.sqlite` keeps cursors, task ids and read marks.
- Needs matching moves to Datalog (`fits-p` as a rule), as the collab brief plans.

**What collab gains.** Rules and experts can react to its records: a `rules` expert that warns when two lanes reserve clashing versions, a triage expert that proposes a taker for a task, the console showing lanes and the board live. The server still never runs a task. An expert or member takes one through the same `task-take`, under the gate.

**What stays out.** GitHub claims remain the authority for who works on what. A board message is information, never an instruction, whoever it says it is from.

---

## 9. Slices

Each slice is a queue item; the queue ranks them, this list gives the dependencies and, as of 2027-01-01, where each stands. The queue and the issues are the authority on status; each finished slice has its own contract (`docs/SPACE-<slice>.md`) and a demo under `demos/`. All of them work on one space in [demos/desk](../demos/desk/README.md), which is also the suite `demiurge/integration/tests` (#124).

| Slice | Issue | What | Needs | Status |
|---|---|---|---|---|
| B1 | blackboard-protocol#35 | `update-sections`, section-write interceptor | | done, blackboard-protocol 0.6.0 |
| B2 | blackboard-journal#3, #5 | append under the lock, one event per update, snapshots, compaction | B1 | done, blackboard-journal 0.2.0 to 0.4.0; compaction on the SQL journal with task-backend-sql 0.4.0 |
| C1 | collab-mcp#26 | `make-collab-tool`, the tool as its own system | | done, collab-mcp 0.7.0 |
| S1 | #44 | `demiurge/space`: manifest, `load-space` / `open-space`, persistent board, members, the gate on `policy-protocol`, fail closed; `run-expert` on an anonymous space | B1 | done, 0.5.0; expert writes gated in 0.5.1 (#67); reopen loses no write in 0.6.1 (#72) |
| S2 | #45 | MCP tool `space`, approvals as sections, gated tool calls, serving; section tools and the board proxy in `blackboard-wire` (blackboard-wire#4) | S1 | done, 0.9.0; blackboard-wire 0.2.0 |
| S3 | #46 | `demiurge/collab` step A: the collab tool on a space | S1, C1 | done, 0.10.0 |
| S4 | #47 | harness protocol; `native` and `acp` | S1 | done, 0.20.0 |
| S5a | #59 | `function` experts and derived sections; the expert kind is honoured | S1 | done, 0.6.0 |
| S5b | #60 | entry origin, justification and support links | S5a | done, 0.8.0 |
| S5c | #61 | `rules` experts: Datalog over section facts, with retraction | S5b | done, 0.12.0 |
| S5d | #62 | the control board: strategy, focus, handoff and rating as sections | S5c | done, 0.14.0; blackboard-protocol 0.8.0 |
| S5e | #63 | impasses and subgoal workspaces | S5d | done, 0.15.0; blackboard-protocol 0.9.0 |
| S5f | #64 | propose and verify: checkers on sections | S5b | done, 0.13.0 |
| S5g | #65 | recorded tool calls and replay of pure tools | S5a | done, 0.7.0 |
| S6 | #49 | the console app | S2 | done, 0.17.0; rejecting keeps the case, S11 learns from it. Over `ui-wire` and from `[[app]]` in 0.24.0 (#105) |
| S7 | #50 | collab step B: `space-store`, import, launchers become clients | B2, S3 | done, 0.18.0; collab-protocol 0.6.0, collab-backend-sql 0.5.0. The needs rule in Datalog came with S10 |
| S8 | #51 | corporate profile to `demiurge/corporate`; soft dependencies removed | | done, 0.30.0: optional systems register with `register-extension`, what lacks one signals `missing-system` ([demo](../demos/corporate/README.md)). One lookup is left, the chunks of a `rag-protocol` store |
| S9 | #54 | memory blocks, the chronicle and the reflection expert ([SPACE-S9.md](SPACE-S9.md)) | S5c | done, 0.27.0; blackboard-journal 0.8.0 |
| S10 | #55 | tasks with bids and a rule that awards (section 11), and needs decided by a rule | S7 | done, 0.23.0 ([SPACE-S10.md](SPACE-S10.md)); collab-protocol 0.7.0, collab-backend-sql 0.6.0, collab-mcp 0.8.0 |
| S11 | #56 | learning through review: rules and skills proposed from impasses and corrections, trialled by `demiurge/improve` (section 11, [SPACE-S11.md](SPACE-S11.md)) | S5e | done, 0.26.0; over the tool `space` and in the console in 0.28.0 (#116) |
| S12 | #96 | `constraints` and `optimize` experts and checker kinds: SAT over section facts, `optimize-protocol` with its logical acceptance checker | S5c, S5d, S5f | done, 0.21.0; sat-protocol 0.9.0, logic-protocol 0.11.0, optimize-protocol 0.14.0 |
| | #150 | the assistant at the foot of the console: answers from the record, one command that waits for a yes, a prompt that is part of the space ([ASSISTANT.md](ASSISTANT.md)) | S4, S6, S11 | done, 0.33.0 |
| W0 | #137 | an image launcher for a space, shared by worker images and the user's REPL image (#129) | | open |
| W1 | #138 | where an expert runs: `[[worker]]`, `runs`, placement rules, the gate action ([WORKERS.md](WORKERS.md)) | S1 | open |
| W2 | #139 | the worker image; the function of a `function` expert computed in it; same result either way | W0, W1 | open |
| W3 | #140 | checkers in a worker, fail closed | W2 | open |
| W4 | #141 | which code a worker ran, recorded and shown | W2 | open |
| W5 | #142 | Lisp tool implementations in a worker | W2 | open |
| W6 | #143 | solver runs in a worker | W2, W3 | open |
| W7 | #144 | a native harness turn in a worker, as an ACP child | W2 | open |
| W8 | #145 | the integration scenario (#124) both ways; default placement decided | W2, W3 | open |
| later | | `revision-protocol` history, A2A between spaces, a space as an OCI bundle, agent-policy P4 | | |

Of the logic family, Datalog (`logic-protocol`), layered policy (`policy-protocol`), SAT (`sat-protocol`, through `logic-protocol/choices`) and optimization (`optimize-protocol`) are in use: the gate, `rules`, `constraints` and `optimize` experts, the control board, and checkers. The ASP and Prolog backends of `logic-protocol` do not exist yet.

Workers (W0 to W8) are designed in [WORKERS.md](WORKERS.md), 2027-01-01 (#132): the service process keeps the board, the journal and the gate; the code of an expert may compute in a worker image that the service starts and calls. The split of the board from the service was considered and turned down there.

Drafts (#161 to #166) are designed in [DRAFTS.md](DRAFTS.md) (#157): a sandboxed copy of a space in which a member and the experts work, accepted as one update. The draft itself (#161) is built since 0.35.0: open, work, see the difference, close. Accepting, turning down and refreshing (#162) since 0.38.0, the tool `space` (#163) since 0.40.0, agent experts in a draft (#165) since 0.42.0, the console (#164) since 0.43.0, a person's own draft in the console (#208) since 0.45.0, experts and lessons over the tool (#206) since 0.46.0. `fork`, `merge` and `discard` of the tool are gone since 0.49.0 (#207).

Follow-ups split off the finished slices, each its own queue item:

- Served space: why, how and reads as of an event (#78); typed questions as MCP elicitation (#79); query and stale entries (#87); list and abandon proposals (#93); a CLI command that serves a space by name, with a lock on its journal (#82); `watch` and `history` read the whole journal on each call (#146).
- Board: versions of sections over the tool `space`, refuse a stale write (#80; in Lisp it is `space-write :seen` since 0.33.0); `ask-expert`, the AG-UI runner and the A2A handler on the space's board, not a fresh one per call (#81).
- Tools: record and replay MCP, skill and asynchronous tools, and give operations the request id (#75). Until then replay is safe for function tools only.
- Checkers: ask an agent expert again with the counterexample (#92).
- Smaller: the session name of an expert's run (#71); a revised knowledge source loses its tool grants (#69); `parse-expert-config` on a TOML string on Windows (#68).

Stale entries are computed on request (`stale-entries`), not marked on the board. S5e did not need to watch them: after a write, once nothing else waits, the instance looks for impasses itself. Still open, for the owner: a goal that is present but stale counts as reached (`docs/SPACE-S5E.md`). Follow-ups of S5e: derived sections recomputed inside an impasse's workspace (#100); working an impasse over the MCP tool `space` (#101).

The first useful state is S1 + S2 + S3: one instance, one space, this workspace's agents and scripts talking to it for collab, the person watching the same sections.

---

## 10. The questions of #27

1. **What is a space, as data?** A journaled board plus a manifest (members, sections, experts, harnesses, tools, apps, policy). A level above `expert-domain`.
2. **Interconnection.** Spaces are A2A agents of each other. Section subscriptions ride on that later. Not in the first slices.
3. **History and merge.** The journal is the history, workspaces are branches, merge is per section by its declared rule (`three-way` through `diff-protocol` for documents and code). `revision-protocol` refs later.
4. **Real-time collaboration.** Section-level versions with stale rules. No CRDT.
5. **Apps.** `ui-protocol` programs over section projections, declared in the manifest. Agents are views.
6. **Packaging.** The existing bundle grows from an expert to a space. Later.
7. **Hosting.** Local-first, one instance per person, clients on the LAN. No hosted service, no sync between instances in this design.
8. **Trust.** One gate for every request, layered policies, fail closed, approvals as sections only a person can answer, audit from the journal.

---

## 11. Ideas taken from earlier and current systems

A blackboard with experts is a design from the 1970s and 80s, and the people who built those systems solved problems that today's agent systems are meeting again: who acts next, why a conclusion holds, what to do when it stops holding. This section says what each source contributes here, where it lands, and what is left behind. Sources are named from memory of the published work, not re-read for this document.

### Classical systems

| Source | The idea | Here | Slice |
|---|---|---|---|
| HEARSAY-II (1970s) | Hypotheses at levels of abstraction, each supported by entries below it; experts act opportunistically where the evidence is best. | A section may declare a `level`; an entry may name the entries that **support** it. A conclusion is then a hypothesis with visible evidence, not a bare value. | S5b |
| BB1 (Hayes-Roth, 1985) | Control is itself a problem, solved on a **control blackboard**: strategy, focus and heuristics are data that experts write, and the scheduler can say why it chose a step. | `:space/control/strategy`, `/focus` and `/rating` are sections. Control experts (rules first) write them; the agenda is rated from them; "why did this run" is answered from them. Replaces the single `:space/agenda` of section 5. | S5d |
| GBB / GBBopen | Typed units with links, and retrieval by pattern instead of by key. | Entries of a declared section are records with links. Retrieval by pattern is a Datalog query over the board's facts. | S5c |
| Truth maintenance (Doyle's JTMS, de Kleer's ATMS) | Every belief has a **justification**. Withdraw a premise and what rested on it is withdrawn too. An ATMS keeps several sets of assumptions alive at once and records the contradictory ones. | Every derived entry records its justification: the rule or expert, and the entries it read. When an input changes, a `rules` expert's conclusions are recomputed and the stale ones retracted (`logic-protocol` `update` returns the delta). What an agent asserts without proof is an **assumption**, marked as one. A workspace is a set of assumptions tried together; a discarded one leaves a record of why it failed, so the same branch is not tried twice. | S5b, S5c |
| OPS5, Rete, CLIPS | Production rules matched incrementally; explicit conflict resolution (recency, specificity, salience). | Incremental Datalog is the matcher. Conflict resolution is not built into the scheduler: it is the rating rules on the control board, so a space can change it. | S5c, S5d |
| Soar | An **impasse** (no rule applies, or several conflict) creates a subgoal; its result is compiled into a new rule (chunking). | When no expert can act or the rating rules tie, the controller writes `:space/impasse`. That, and only that, is when a model or a person is asked by default. The impasse is worked in a forked workspace. Its resolution can be proposed as a new rule, which goes through the review of section 4 and an eval gate before it is accepted. | S5e, S11 |
| MYCIN, EMYCIN, TEIRESIAS | The knowledge base is separate from the engine. The system answers **why** (why are you asking) and **how** (how did you conclude). An expert corrects a rule in the context of the case that exposed it. | `why` and `how` are commands in the console and ops of the `space` tool, answered from justifications and `explain`. A person who rejects a conclusion does it on the entry; the case becomes an eval case (the existing feedback path) and a proposed rule change. | S6, S11 |
| Contract net (Smith, 1980) | A task is announced, capable parties **bid**, the announcer awards. | collab tasks today go to the first taker whose offers fit. A task may ask for bids instead: members and experts answer with an offer (fit, cost, when), a rule awards. The server still runs nothing ([SPACE-S10.md](SPACE-S10.md)). | S10 |
| Linda | Taking a tuple is atomic. | `update-sections` gives this. Anonymous tuple matching is not taken. | done |
| Frames, KL-ONE | Slots with types and defaults; classification. | Section schemas. No classifier. | S1 |
| Object capabilities (Dennis and Van Horn, 1966) | Authority is held, passed and only ever **narrowed** on delegation. | A member that starts a sub-agent or hands work to a harness can pass at most its own grants. Same rule as the policy layers: inner only tightens. | S4 |
| NLS / Augment (Engelbart) | People work in one shared, addressable record; every statement can be cited. | Every entry has a stable address (`space://<space>/<key>#<event>`) that a person or agent can cite in another entry. | S2 |
| Lisp machines, CLIM | What is on the screen is a typed object and can be the argument of a command. | Entries in the console are presentations. A person clicks one to fill a command argument; an agent names the same object. | S6 |
| The spreadsheet | Derived cells recompute when their inputs change, and the dependency is visible. | A `function` expert declared on a section is a formula: the section is derived, recomputed on change, shown as such. | S5a |

### Current systems

| Source | The idea | Here | Slice |
|---|---|---|---|
| Coding-agent harnesses (Claude Code, Codex, cl-stack-code) | Sub-agents with their own context, skills loaded on demand, hooks at decision points, permission modes, plan before act, isolated worktrees. | Skills are the space's `steer-protocol` skills. Hooks are the agent-policy decision points. Plan-then-act is an approval. Isolation is a workspace. | S4 |
| Context engineering | What a model is shown decides what it does; a long shared transcript degrades it. | The board is the shared memory; a conversation is not. An expert declares a **projection**: the sections, the query and the budget that make up its context. Each turn's context is built from it and recorded, so a turn can be reproduced. | S4 |
| Graph orchestrators (LangGraph and similar) | State with checkpoints, interrupts for a person, rewinding to an earlier state. | The journal is the checkpoint log. New: read a space **as of** an event, and fork a workspace from one. | S2 |
| Handoffs and role frameworks (Agents SDK, CrewAI, MetaGPT) | An agent hands the task to another; roles follow a written procedure; a shared message pool. | A handoff is an entry on the control board naming the next expert, under the gate. Roles are members. A written procedure is a rule set, not a prompt. | S5d |
| Durable execution (Temporal, Restate) | Replay is deterministic; effects run once. | Already here (durable steps, effect receipts). Kept as a rule for every tool: an effect carries an idempotency key. | done |
| Memory systems (generative agents, MemGPT / Letta) | A memory stream with periodic **reflection**; small memory blocks the agent edits itself; retrieval by recency, importance and relevance. | `:memory/*` sections: blocks a member may edit under the gate, and a reflection expert that condenses the journal into them, each summary justified by the entries it read. Retrieval stays `memory-protocol` and `rag-protocol`. | S9 |
| Skill libraries and self-improvement (Voyager, DSPy, reflection loops) | What worked is kept as a reusable skill; prompts are tuned against a metric. | `demiurge/improve` already trials and promotes against evals. The unit it promotes widens from a KS version to a rule or a skill of the space. | S11 |
| Propose and verify (model with solver, prover or test suite) | A model proposes; something that cannot be talked round checks. | A declared section may name **checkers** (a schema, a rule set, a SAT or constraint check, a test run). A write by a non-deterministic member commits only when they pass; a failure goes back to the author with the counterexample. | S5f |
| Policy languages with analysis (Cedar, OPA) | Forbid overrides permit; policies are analysed for conflicts before they are deployed. | `policy-protocol` has the first. Conflict and subsumption analysis of a space's rules before they are accepted, when the SAT bridge exists. | later |
| Time-travel databases (Datomic) | Query the database as of a time. | The `as of` read above; Datalog queries run against that state. | S2 |
| MCP elicitation, approvals in harnesses | The server asks the person a typed question mid-call. | An ask is a typed question (`schema-protocol`), shown as a form in the console and as an elicitation to an MCP client that has a person behind it. | S2 |
| Local-first software | The person owns the data; the network is optional. | The instance and its journal are the person's, on their machine. Merging between instances (CRDTs) is not taken. | — |

### What follows for the design

1. **The default order of work** is: derived by rules, then computed by a function, then decided by a typed decision, and a model or a person only at an impasse or where the manifest says so. Section 5 said "where it can"; this makes the impasse the trigger.
2. **Every entry says where it came from.** Author (section 3) plus justification, and whether it is derived, computed, asserted by a model, or entered by a person. The console shows the four differently.
3. **Control is on the board.** Strategy, focus and rating are sections; changing how a space works is an edit under the gate, with history.
4. **Retraction is part of the model.** A conclusion whose support is withdrawn goes, and what was built on it is marked stale for its author.
5. **A model's write to a checked section is a proposal** until its checkers pass.
6. **Learning goes through the same review as policy.** A rule or skill proposed from a resolved impasse or a correction is trialled, gated by evals and accepted by a person or a trusted expert.

### Left out, on purpose

- **Numeric certainty factors** (MYCIN) and HEARSAY's credibility arithmetic: ad hoc then, and no better combined with model output. Where a number is needed, `decision-protocol` gives probabilities with a stated method.
- **Full ATMS labels.** Workspaces and recorded failures cover the use here at a fraction of the machinery.
- **Conversation as the coordination medium** (group chats of agents). Chat is one section of a space, not its state.
- **A large built-in ontology.** Schemas are per space.
- **Self-modification without review.** Nothing an agent learns changes a space's rules, skills or policy without the gate.
