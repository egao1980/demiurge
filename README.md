# demiurge

**Demiurge is a convenient, automated environment for solving problems.** You say what is wrong or wanted; rules, solvers and models work on it, and you decide what counts.

**New here?** Start with the [tutorial](docs/TUTORIAL.md): from nothing to a space you use, with no Lisp to read and no key. It also says how a space compares with an agent harness.

Product core for [cl-stack](https://github.com/egao1980/cl-stack) expert systems ([#197](https://github.com/egao1980/cl-stack/issues/197)): an `expert-domain` is a catalogue + KS set + steering skills + RAG corpora + eval suites. `defexpert` is thin sugar over `make-instance`. Control stays on the `blackboard-protocol` KSAR agenda.

**Direction:** Demiurge is becoming a personal blackboard expert system built on spaces: shared, journaled boards for a person and their agents. Design: [docs/SPACES.md](docs/SPACES.md). The table below describes what is built today.

All systems have one version, 0.52.0.

| System | Role |
|--------|------|
| `demiurge/space` | Spaces: manifest, journaled board, members, the gate, the kinds of experts |
| `demiurge` (`stack-demiurge`) | `expert-domain`, `defexpert`, `agent-ks`, controller, harnesses, the personal profile |
| `demiurge/improve` | Versioned-KS improvement cycle, trials of lessons |
| `demiurge/observe` | Span/metric taxonomy, `/healthz` + `/readyz`, profiles |
| `demiurge/serve` | MCP / A2A / AG-UI Clack app + feedback; spaces over HTTP and stdio |
| `demiurge/collab`, `demiurge/collab-server` | The tool `collab` on a space, and the program that serves it |
| `demiurge/images` | Lisp images beside the instance, started for a space: a person's REPL, a worker ([docs/IMAGES.md](docs/IMAGES.md)) |
| `demiurge/client` | A served space from another image, as one of its members. Loads nothing else of demiurge |
| `demiurge/console`, `/console/terminal`, `/console/web`, `/console/window`, `/console/wire` | The console of a space, in this terminal, in a browser, in a window and over `ui-wire`, with a Lisp of one's own ([demo](demos/lisp-console/README.md)) |
| `demiurge/ingest` | Durable file / IMAP / object-store ingest |
| `demiurge/workflows` | Durable project workflows + deep-research fan-out |
| `demiurge/bundle` | Expert-bundle pack / hash-verified install / rollback (local OCI layout), `expert.toml` |
| `demiurge/cli` | `demiurge` command (`cli-protocol` + clingon) over those GFs |
| **Optional**, load them yourself | |
| `demiurge/corporate` | The corporate profile: OIDC login, LDAP roles, tenants, Postgres, OTLP |
| `demiurge/llama-cpp` | The kind `llama-cpp` of `[[llm.catalog]]` |
| `demiurge/render` | Research documents through `doc-extract-render`, PDF too |

**Optional systems.** Nothing is looked for or loaded at run time. An optional
system registers what it adds with `register-extension` when you load it. What needs
one that is not there signals `missing-system`, and `missing-system-name` is the
system to load; the restart `retry` (`invoke-retry`) looks again.

```lisp
(asdf:load-system "demiurge")

(let ((board (stack-demiurge:run-expert
              (stack-demiurge:make-echo-expert
               :backend (stack-llm:make-mock-llm-backend))
              :trigger '(:prompt "hi"))))
  (blackboard-protocol:read-section board :result))
;; ⇒ "echo: hi"
```

**Config** (`cl-stack-config`, TOML + `DEMIURGE_*` env): `agenda.max-concurrency`, `ksar.timeout-seconds`, `session.window-turns`, `llm.default-model`, `llm.catalog`, `paths.data-dir`, `improve.enabled`, plus `[corporate]` (`oidc.issuer` / `oidc.client-id`, `ldap.url` / `ldap.base-dn` / `ldap.group-role-map`, `postgres.dsn`, `otlp.endpoint`, `tenant.id`, `role-grants`, `session.secret` / `session.kid` / previous kid, `insecure-local`). `(load-demiurge-config &key path)`.

**Persistence:** `task-protocol` journal (SQLite via `task-backend-sql` in the personal profile) + `blackboard-journal`. `(resume-domain name profile)` replays the board and re-arms timers. KSAR execute is a `with-durable-step`.

**Observe:** spans `demiurge.ksar.execute` / `demiurge.agent.run`. Logs use `log-protocol` `with-context` `:trace-id` / `:span-id`. Never emit spans through the logger.

**Personal profile:** `(make-personal-profile &key data-dir)` — SQLite sessions + journal, `rag-backend-text` + memory/sql store, LLM catalog from config: LM Studio and other OpenAI-compatible servers, or a model file in this process with `demiurge/llama-cpp` loaded.

**Corporate profile** (`demiurge/corporate`, since 0.30.0 a system of its own):

```lisp
(asdf:load-system "demiurge/corporate")
(stack-demiurge:make-corporate-profile :data-dir "/srv/demiurge/"
                                       :role-grants '(("reader" . ("lookup-symbol"))))
;; issuer, client id, session secret: from the configuration, see below
```

Code that used it before only has to load the system: the names are still those of
`demiurge`. Asked for without it, by `make-corporate-profile`, `:profile :corporate` or
`kind = "corporate"` in `expert.toml`, it is a `missing-system`, never another
profile. For the command line, load it first: `sbcl --eval '(asdf:load-system
"demiurge/corporate")' --load scripts/demiurge.lisp -- serve …`. Demo:
[demos/corporate](demos/corporate/README.md).

**A configuration that says corporate** (`kind = "corporate"` in `expert.toml`, the keyword `:corporate` in `make-expert-domain` / `defexpert` / `load-expert-config` / `install-expert` / `rollback-expert`, a bundle packed from a corporate expert) gives the corporate profile with everything it says, or is refused with a condition that names the key:

```toml
[profile]
kind = "corporate"

[profile.corporate]
tenant.id = "acme"                       # only who has the claim tenant = "acme" is let in; left out: see Tenant

[profile.corporate.oidc]                 # needed
issuer = "https://idp.example"
client-id = "app"

[profile.corporate.role-grants]          # needed: role -> operations, [] for none
reader = ["lookup-symbol", "search-corpus"]

[profile.corporate.otlp]
endpoint = "http://127.0.0.1:4318"
```

| Also read | |
|---|---|
| `ldap.url`, `ldap.base-dn`, `ldap.group-role-map` | Need a directory given in Lisp (`:ldap-directory` of `make-corporate-profile`): `ldap-protocol` has no client that opens one yet, so `url` without it is refused. Without a directory the roles are those of the token (`roles`, or else `groups`) |
| `postgres.dsn` | Refused when there is no connection, or no pgvector and no `:rag-store`; never replaced by SQLite. Without a DSN: SQLite files in the data directory |

- **Refused:** an unknown key, a value of the wrong type, an empty string, an unknown `kind`, `[profile.corporate]` under another `kind` (`expert-config-error`); no issuer, client id or role grants, and what cannot be done (`corporate-configuration-error`, `corporate-configuration-error-keys`). The text never repeats a value of `[profile.corporate]`.
- **Secrets stay out of the file.** There is no key for the session secret, and a DSN with a password belongs in the environment: `DEMIURGE_CORPORATE__SESSION__SECRET`, `DEMIURGE_CORPORATE__POSTGRES__DSN`. What `expert.toml` leaves open is taken from `*demiurge-config*` (`load-demiurge-config`), then from the environment and the file `DEMIURGE_CONFIG` names.
- **Served:** an expert that says corporate is not served without a login on any address, loopback and `--insecure-local` included, nor under a profile with other role grants than its own (`serve-error`).
- **In Lisp:** `make-corporate-profile` has the same rules (since 0.37.0). A `:config` is completed in the same way, and arguments count as said: `:role-grants`, `:ldap-directory`, `:group-role-map`, `:tenant`, `:session-secret`, and the stores `:session-store`, `:journal`, `:rag-store`. `make-configured-corporate-profile` is the same function under its older name.
- **Tenant:** a tenant with a name (`tenant.id` or `:tenant`) lets in only who has that name in the claim `tenant` of the token. Another tenant, or a token without the claim, is answered 403 and gets no session. With no tenant named, everybody the issuer logs in is let in: each is served in the scope of the tenant in the token, and who has no claim in the scope `default`. Name the tenant when the issuer knows people who are not yours.
- **Roles:** a directory is the authority. Whom it gives no role has none, whatever `roles` or `groups` the token claims; the same when it does not answer.

**Broken on purpose in 0.37.0** ([#192](https://github.com/egao1980/demiurge/issues/192)). Up to 0.36.0 all of this held for `make-corporate-profile` called in Lisp. Three points held for a configuration that says corporate too: no pgvector, a token without a tenant, and the roles when the directory gives none. Sessions from before the update keep the roles they have for up to 24 hours; a new session secret ends them.

| Before, without a word | Now | Write |
|---|---|---|
| No role grants: every tool for whoever logs in | `corporate-configuration-error` | `:role-grants '(("admin" . :all))` for every tool, and give people that role; or the operations by name |
| No issuer or client id: a profile nobody can log in to | `corporate-configuration-error` | Both in the configuration: `[corporate.oidc]`, or `:corporate-oidc-issuer` and `:corporate-oidc-client-id` of `demiurge-config` |
| A DSN nobody answers: SQLite. Postgres without pgvector: vectors in SQLite | `corporate-configuration-error` | No DSN for SQLite. `CREATE EXTENSION vector`, or a store as `:rag-store`. In a test, no DSN and the stores as arguments |
| `ldap.url` without a directory: the roles of the token | `corporate-configuration-error` | `:ldap-directory` with a directory object, which also needs a group-role map; or no `ldap` at all for the roles of the token |
| A named tenant was the default: in Lisp others were let in too, and a token without the claim was taken for it everywhere | 403 | Let the issuer send the claim `tenant`; or name no tenant, and the scope is `default` |
| The directory gives no role: the roles of the token | No role | Put the person in a group of the map; or no directory |

There is no argument that turns the rules off.

**Changed in 0.34.0: who was affected.**

- The keyword `:corporate` ([#169](https://github.com/egao1980/demiurge/issues/169)), 0.3.4 (2026-09-14) to 0.33.0: it made no corporate profile, and in `install-expert` a personal one that called itself corporate. Such an expert was served on a loopback address **without a login** (up to 0.3.7 on every address), with all its tools. Treat what it could do as open to every local user of that machine.
- `[profile.corporate]` in `expert.toml` ([#168](https://github.com/egao1980/demiurge/issues/168)), 0.3.6 (2026-09-14) to 0.33.0: read and dropped without a word. The tenant was `default`, the DSN gave SQLite, and no role was restricted. There was no issuer either, so nobody could log in over HTTP; a session cookie of another service with the same session secret was let in, with the whole catalogue.
- A bundle packed from a corporate expert was installed with the personal profile.

All three now need a complete configuration, or are refused. To install such a bundle as a personal expert, say `:profile :personal`.

`make-corporate-profile` refuses to start without a strong external session secret/keyset (`corporate.session.secret` / `DEMIURGE_CORPORATE__SESSION__SECRET`; default `"demiurge-corporate-dev"`, empty, and short secrets signal `weak-session-secret`). OIDC login (`cl-stack-oauth2` + `cl-stack-jwt`) on the Clack app (session cookie = subject + tenant, `exp`/`iat`/`nbf`/`iss`/`aud` validated, kid rotation accepts the previous key; `Secure` cookie unless `insecure-local`; `/callback` answers 400 unless its `state` is a login the same browser started at `/login` in the last 10 minutes (`:oidc-login-ttl`) and has not used yet, checked before the token is read; `/healthz` and `/readyz` stay open); LDAP group → role → filtered capability catalogue (`capability-denied` on invoke, never mutate the root); `*tenant*` threaded into session / journal / corpus / budget ids (`tenant-isolation-error` on a cross-tenant reference); Postgres when `corporate.postgres.dsn` is set (sessions, journal, pgvector + hybrid), otherwise SQLite; local `SELECT … FOR UPDATE SKIP LOCKED` claim helper; `sql-migrate` revisions per tenant schema; `apply-corporate-observability` with `otlp.endpoint`. Compose: `ops/docker-compose.corporate.yml` (pgvector, optional LDAP/Keycloak; reuse `ops/docker-compose.observability.yml` — loopback binds, Grafana admin password required, no anonymous Admin).

**Serve** (`demiurge/serve`): `(make-expert-app domain profile)` is a Clack dispatcher (AG-UI POST→SSE, `/feedback`, `/healthz`, `/readyz`). `/readyz` probes the stores of the profile (`demiurge/observe`); a domain without them answers by `*readyz-fn*` / `domain-ready-p`. `(serve-expert domain &key transports)` starts stdio-MCP and/or HTTP; `serve-session-server` is the running HTTP server. Non-loopback HTTP requires a corporate profile or explicit `--insecure-local`. Request bodies are capped (`*max-request-bytes*`); `/feedback` requires `application/json` + schema and returns 4xx on malformed input with no dataset mutation. MCP `record_feedback` rejects unknown/missing fields. When `[workspace] root` (or `DEMIURGE_WORKSPACE` / `CL_WORKSPACE`) is set, the MCP server also mounts `workspace://` plus `search_workspace` / `read_workspace` (pathlib jail). Feedback (`demiurge.feedback` / MCP `record_feedback`) calls `eval-protocol:add-case` with `:source :human-feedback`.

**Flagship — point an IDE at this checkout:**

```bash
# from the demiurge checkout (or demiurge-plan-vectors worktree)
sbcl --load scripts/demiurge.lisp -- serve --config examples/cl-dev-expert.toml --transport mcp
```

Cursor / Claude snippet: `examples/cursor-mcp.json`. Tools: `ask_expert`, `search_workspace`, `read_workspace`, `record_feedback`. Resources: `workspace://` and `workspace://<relpath>`. The cl-dev expert.toml `[workspace] root = "../../"` is the dogfood path from this nested worktree; set `DEMIURGE_WORKSPACE` when the checkout sits elsewhere.

**Ingest** (`demiurge/ingest`): `(run-ingest domain source &key store)` is a durable task. `file-source` (pathlib glob), `imap-source`, `s3-source` enumerate items with a content-hash idempotency key; extract → `chunk-extracted-document` / `block-tree-chunker` → embed/upsert; mark-and-sweep drops hashes the source no longer lists.

**Workflows** (`demiurge/workflows`): `(start-project domain spec)` is a named `task-protocol` tree bound to one board. Milestones are `milestone-reached` journal checkpoints plus durable `wait-input` (`await-approval`). `(run-deep-research domain question &key max-rounds budget)` plans (schema-typed) → `spawn-child-task` per sub-question (local `workspace://` tree + search + `fetch-page` onto a blackboard research workspace) → RAG retrieve / MCP `research://source/<id>` and `workspace://<relpath>` → short cited child answers → `join-children :policy :all` → bounded gap rounds → C3d `extracted-document` with citation annotations → A1 eval gate → C3e markdown (PDF with `demiurge/render` and a browser). `[workspace] root` in expert.toml (or `DEMIURGE_WORKSPACE` / `CL_WORKSPACE`) jails the checkout with cl-stack-pathlib (`under` / `relative-to-p`; `absolute`, not `resolve`). Each LLM step (`:plan` / `:child` / `:gap` / `:synthesize`) and the attached expert get an initial system prompt (`*default-research-instructions*`, overridable via `:instructions`). Progress writes a board section, A2A task state and AG-UI `STATE_DELTA`.

**Bundle** (`demiurge/bundle`): `(pack-expert domain &key registry version)` writes a local OCI layout (`oci-layout` + `index.json` + `blobs/sha256/…`) with checksum annotations (cosign slot reserved). `(install-expert ref &key profile)` is a durable task: pull → verify every content hash (`bundle-verification-error` on mismatch; no `skip-verification` restart) → register domain → `run-ingest` as child durable steps with unique `ingest-item/<hash>` names. `(rollback-expert name version)` re-registers the prior manifest and `rollback-skill` on the A4/`steer-protocol` file skill store.

**CLI** (`demiurge/cli`): `serve` / `ask` / `research` / `ingest` / `improve` / `install` / `demo` parse flags, `(load-expert-config path :register t)`, and call the matching GF. `serve` takes `host`, `port` and `transports` from `[serve]` in `expert.toml`; `--host`, `--port` and `--transport` win over it. `improve.schedule` is refused unless empty: nothing runs a schedule, run `improve` yourself. `demo <dir>` reads `demo.toml` (`expert`/`config`, `queries`, `command`, `llm`/`websearch` = `auto|live|mock`, `narration`, optional `websearch-fixtures`) and `queries.md` (`ask:` / `research:` / `improve:` / `ingest:` prefixes, `#` comments). Binary: `(asdf:make "demiurge/cli")` (`program-op` → `./demiurge`). Fallback without a dumped image: `ros -l scripts/demiurge.lisp -- ask --config examples/cl-dev-expert.toml "question"` (or `sbcl --load scripts/demiurge.lisp`).

**Reference experts:** `make-echo-expert` (minimal), `make-decision-expert` (typed question batch → full-mass `:decision/<id>` sections via `decision-ks`; no `run-ai-agent`), and `make-cl-dev-expert` (lookup-symbol / search-corpus / `:compute`-gated run-tests, steering skills, docs corpus, ~20 eval cases). Golden config: `examples/cl-dev-expert.toml`.

**Chronicle:** optional `memory-protocol` store on `agent-ks` (`:chronicle` / `*chronicle-store*` / `memory-protocol:*memory-store*`). Appends verbatim turns keyed by expert name + request session + tenant and prepends `render-state` as a `:system` turn. `conversation-protocol` remains the prompt window. In a space with a section `memory/chronicle` the turns are sections of its board instead ([docs/SPACE-S9.md](docs/SPACE-S9.md)).

**Decision-plane demos** (mock / fixture, no sidecar): `sbcl --load scripts/run-decision-demos.lisp`. Live: `DECISION_LIVE=1` plus a sidecar on `http://127.0.0.1:8009`.

## Spaces

A space is a named place where people, agents and experts work on one board
(`demiurge/space`, 0.52.0). A directory with a `space.toml` names the members,
the sections of the board, the experts, the tools and the policy. The board is
journaled in that directory, so sections and their authors survive a restart.
Every read, write and tool call is decided by one gate, a layered
`policy-protocol` policy that fails closed. A write made straight on the board
goes through the same gate, an expert's too: the operator rules say which
sections an expert may write.

```lisp
(let ((s (space:open-space (space:load-space #p"spaces/cl-stack/"))))
  (space:space-write s "owner" :plan "Ship S1.")          ; gate, schema, merge, author
  (space:space-read s "claude-win" :plan)                  ; => "Ship S1."
  (space:section-author s :plan)                           ; => "owner"
  (policy:decision-effect
   (space:space-request s "guest" :read :plan))            ; => :forbid
  (space:space-read s "guest" :plan)                       ; signals space:space-forbidden
  (space:with-space-member (s "claude-win")                ; a write straight on the board
    (bb:write-section (space:space-board s) :collab/tasks '("review")))  ; same gate, as claude-win
  (space:run-space s)                                      ; experts work until nothing is left
  (space:close-space s))
```

`space`, `policy` and `bb` stand for `demiurge/space`, `policy-protocol` and
`blackboard-protocol`. Design: [docs/SPACES.md](docs/SPACES.md). What is built
(slice S1) and what is not yet: [docs/SPACE-S1.md](docs/SPACE-S1.md).
Runnable demo with its transcript: [demos/space](demos/space/README.md).
All parts below on one space, doing one job, as a story and a film:
[demos/desk](demos/desk/README.md).

An expert can run through a native agent or an ACP child process.
Each turn records its projected context in the space journal. See the
[harness API](docs/SPACE-S4.md) and [offline demo](demos/harness/README.md)
for the same expert running both ways.

An expert of kind `function` keeps a **derived section** current: a registered
Lisp function of the sections it watches, like a formula in a spreadsheet. Only
that expert writes the section, and it goes when its inputs go or the function
fails. No model is involved. Slice S5a: [docs/SPACE-S5A.md](docs/SPACE-S5A.md),
demo: [demos/derived](demos/derived/README.md).

Every entry says **where it came from**: entered by a person, computed by a
function, or asserted by an agent, which makes it an assumption. It also says
what it rests on: the inputs it was computed from, and the entries its author
named as support. `space:entry-justification` reads that, and
`space:entry-dependents` what rests on an entry. Slice S5b:
[docs/SPACE-S5B.md](docs/SPACE-S5B.md), demo: [demos/why](demos/why/README.md).
An expert of kind `rules` runs a Datalog program over the **facts** of the
sections it watches. Its conclusions are there as long as the facts give them,
name the rule and the facts, and are retracted after that; `space:stale-entries`
lists what rested on them. `space:space-query` asks the same facts by pattern.
Slice S5c: [docs/SPACE-S5C.md](docs/SPACE-S5C.md), demo:
[demos/rules](demos/rules/README.md).
Experts of the kinds `constraints` and `optimize` **solve**: a schedule, an
assignment or the cheapest mix, from a rules file over the facts of sections. Their
sections hold one answer, which names the rules and facts it rests on, or the reasons
there is none. Whether an inexact solver's answer is good enough is decided by rules.
A checker can name the same file, and an agent's proposal is refused with the
constraint it breaks. Slice S12: [docs/SPACE-S12.md](docs/SPACE-S12.md), demo:
[demos/solvers](demos/solvers/README.md).
A space **learns through review**: a correction and a resolved impasse are cases, and a
rule or a skill made from them is tried on all the cases by `demiurge/improve` before
somebody the policy trusts accepts it. Slice S11: [docs/SPACE-S11.md](docs/SPACE-S11.md),
demo: [demos/learning](demos/learning/README.md). Agents do it over the tool `space`, and
a person tries, accepts and rejects lessons in the console; demo with a film:
[demos/lessons](demos/lessons/README.md).
A member can work in a **draft** of a space: a space of its own with the same sections,
members and rules, in which its experts of the kinds `function`, `rules`, `constraints`
and `optimize` run. Nothing in it changes the space, and no tool runs there that has an
effect or does not say that it has none. `space:draft-changes` is the difference, with the
calls that did not run, without those the space has already made. Somebody else, or a person, accepts what they saw of it, as one
update, or turns it down with a reason. When the space moved meanwhile it is refused, and
`space:refresh-draft` brings it up to date, and `space:return-draft` sends it back with a
sentence on what should be different. An expert that asks a model runs in a draft only when
`open-draft` names it (`:experts`), and what it answered there is not asked again. Agents do
all of it over the tool `space`, and see there what it cost; demo with two agents: [demos/drafts](demos/drafts/README.md).
A person looks at a draft in the console, and accepts it, sends it back or turns it down. They open
one there too, work in it, say that it is ready, or throw it away; demo with a film: [demos/console-drafts](demos/console-drafts/README.md). Design and what is built:
[docs/DRAFTS.md](docs/DRAFTS.md).

```lisp
(let ((n (space:open-draft s "claude-win" :title "Two more builds a day")))
  (space:space-write (space:draft-space s n) "claude-win" :plan "Ship S2 too.")
  (space:run-space (space:draft-space s n))
  (space:ready-draft s "claude-win" n "Fits the budget.")
  (let ((shown (space:draft-changes s "owner" n)))  ; => (:id 1 ... :changes ((:key "plan" ...)) ...)
    (space:accept-draft s "owner" n :seen (getf shown :seen))))               ; => ("plan")
```

`demiurge/serve` **serves** open spaces over HTTP or stdio: the MCP tool `space`
(read, write, update, watch, history, drafts, approvals, answer, ask, lessons) and
the sections as MCP resources. A bearer token decides which member asks; without
tokens only loopback is served. A request the policy asks about waits for a
person. Slice S2: [docs/SPACE-S2.md](docs/SPACE-S2.md), demo:
[demos/serve-space](demos/serve-space/README.md).

```lisp
(serve:serve-spaces s :port 8080 :tokens '(("<token>" . "owner")))
```

`demiurge/collab` puts the tool `collab` of `collab-mcp` on a served space. Lanes
call it as before; the gate decides each op, and the hosts, lanes, reservations,
messages and tasks are sections that members can read and experts can watch.
Slice S3: [docs/SPACE-S3.md](docs/SPACE-S3.md), demo:
[demos/collab](demos/collab/README.md). With `collab:make-space-store` the records
**are** sections, one journal event for each op, and `demiurge/collab-server` is a
program that serves such a space and takes over the file of a `collab-mcp` server.
Slice S7: [docs/SPACE-S7.md](docs/SPACE-S7.md), demo:
[demos/collab-server](demos/collab-server/README.md).
A task can ask for **bids** instead of going to the first taker: members bid with the
tool, experts by deriving a section, and a Datalog rule awards it. Slice S10:
[docs/SPACE-S10.md](docs/SPACE-S10.md), demo: [demos/bids](demos/bids/README.md).

A tool call made through a space is **recorded**: request id, author, tool,
arguments, declared effects, result and its hash (`space-tool-calls`). Inside
`with-tool-replay` a `:pure` tool is answered from the record and a tool with
effects is not run again. Slice S5g: [docs/SPACE-S5G.md](docs/SPACE-S5G.md),
demo: [demos/recorded-tools](demos/recorded-tools/README.md).

A section may name **checkers**: registered functions such as a rule set, a
constraint check or a test run. What an agent or another model writes there is a
proposal until every checker accepts it. A refusal goes back to the author with
the counterexample (`section-check-failed`, restarts `revise` and `abandon`), and
an accepted entry says what checked it. Slice S5f:
[docs/SPACE-S5F.md](docs/SPACE-S5F.md), demo: [demos/checked](demos/checked/README.md).

When several experts wait, the **control board** decides which one is next:
rules over the sections `space/control/strategy`, `focus`, `handoff` and
`rating`, which a person or an expert writes under the gate. `space:why-ran`
says why an expert ran when it did. An agent expert can wait for a handoff
(`on-handoff`). Slice S5d: [docs/SPACE-S5D.md](docs/SPACE-S5D.md), demo:
[demos/control](demos/control/README.md).

What the experts cannot settle is an **impasse**: a tie, a goal nothing gives, or a
refused proposal nobody revised. With a section `space/impasse` in the manifest the
space writes down what was wanted, what was tried and why nothing applies. It is
worked in a workspace of its own (`space:impasse-board`), and
`space:resolve-impasse` merges the result through the gate and the checkers. What
changed on the board meanwhile is asked about first (`result-behind`). An
expert with `on-impasse` runs only then. Slice S5e:
[docs/SPACE-S5E.md](docs/SPACE-S5E.md), demo:
[demos/impasse](demos/impasse/README.md).

What a space **remembers** is on its board too, in sections `memory/*`: small blocks
that members edit under the gate, each with a `limit`, and the turns of the agent
experts. An expert of kind `reflection` condenses the journal of the sections it watches
into such a block, with a model or a function. The summary names the versions it was
made from, also after the journal is compacted, and is retracted when one of these
sections is taken off the board. Recall is that of `memory-protocol`
(`space:make-space-memory-store`). Slice S9: [docs/SPACE-S9.md](docs/SPACE-S9.md), demo:
[demos/memory](demos/memory/README.md).

The **console** is a space on the screen, for a person who has not read the code.
Home says what needs you (with the one or two things to do about it), what
happened (who did what, as sentences) and what is here (each item, what it says
and where it comes from). Values are shown as people read them, from the fields
of the section; "Change..." and "This is wrong..." open a form made from them,
so nobody types Lisp. "How do we know?" and "What is it for?" answer in
sentences whose items can be clicked. An action is offered only when the gate
would allow it, a refusal says who may, and "Exact terms" shows the program's
words and the rule behind each offer. It is a `ui-protocol` program, so it runs
in a terminal and on the other backends, and an agent runs the same commands as
its own member. Design: [docs/CONSOLE-PEOPLE.md](docs/CONSOLE-PEOPLE.md), slice
S6: [docs/SPACE-S6.md](docs/SPACE-S6.md), demo with a film:
[demos/console](demos/console/README.md).

At its foot is a line for the **assistant**: a person types what they want in their own
words. It answers from what is on record and names the items behind the answer, or it names
one command, which is shown in words and runs after "Do it". It works as a member of its own
for each person, can never do more than that person may, and reads nothing they may not. Its
prompt is a section of the space: corrected, tried and put in force like any other
suggestion, and only by a person. Without an `[[expert]]` of kind `assistant` the line finds
commands. Design: [docs/ASSISTANT.md](docs/ASSISTANT.md), demo with a film:
[demos/assistant](demos/assistant/README.md).

```lisp
(asdf:load-system "demiurge/console/terminal")
(demiurge/console/terminal:run-terminal-console s "owner")

(asdf:load-system "demiurge/console/web")          ; the same in your browser
(demiurge/console/web:run-web-console s "owner")
```

With `demiurge/console/wire` a served space shows its console to terminals and agents on
other machines, over `ui-wire`. The token or a pairing decides who somebody is, and each
member has a run of its own. See
[Over the wire](docs/SPACE-S6.md#over-the-wire), demo with a film:
[demos/console-wire](demos/console-wire/README.md). With `:web t` the persons among them open it
in a browser too, behind a sign-in: [docs/CONSOLE-WEB.md](docs/CONSOLE-WEB.md), with the line on
which view to pick, demo with a film: [demos/console-web](demos/console-web/README.md).

## License

MIT — see [LICENSE](LICENSE).
