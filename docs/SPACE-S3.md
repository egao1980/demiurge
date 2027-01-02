# Spaces, slice S3: collab on a space

Issue [#46](https://github.com/egao1980/demiurge/issues/46), design
[SPACES.md](SPACES.md) section 8, step A, base [SPACE-S2.md](SPACE-S2.md). Since
demiurge 0.10.0. System and package `demiurge/collab`, optional: nothing else in
demiurge loads it.

A served space offers the tool `collab` of `collab-mcp` next to the tool `space`,
and shows its records as sections. The records stay in a `collab-protocol` store.

```lisp
(let* ((space (space:open-space (space:load-space #p"spaces/lanes/")))
       (store (collab-backend-sql:make-sql-store :database-name "collab.sqlite"))
       (mount (collab:mount-collab space store)))
  (serve:serve-spaces space :port 8080 :tokens '(("<token>" . "claude-win"))
                            :tools (list (collab:collab-tool mount))))
```

Demo with its transcript: [demos/collab](../demos/collab/README.md).

## 1. The tool

- It is the tool `collab-mcp/tool:make-collab-tool` makes: same name, arguments,
  results, errors and texts. Nothing is copied.
- `collab-mcp call … --url http://host:port/mcp --token-file F` works unchanged.
  So does a bare `tools/call` without `initialize`.
- `GET /health` answers `demiurge <version>`, where a `collab-mcp` server answers
  `collab-mcp <version>`.
- A server has one tool `collab`, so it mounts one store.

## 2. The gate

- Each op asks the gate of the space: may this member `call` `collab/<op>`. The
  manifest grants the catalogue `collab`, the operator rules decide per op.
- The member is the one the wire authenticated. The `lane`, `host` and `author`
  in the arguments are what the caller says about itself, as in `collab-mcp`.
  They give no right.
- A refusal is a tool error `{"error": "forbidden", "message": …, "op": …}`. The
  store is not touched.
- A rule that asks makes an approval section and the call waits, as for the tool
  `space` ([S2](SPACE-S2.md)).
- An error while the gate decides refuses, with `"error": "failed"`.

## 3. The sections

| Section | Entries |
|---|---|
| `:collab/hosts` | the hosts that said hello |
| `:collab/lanes` | the live announcements |
| `:collab/reservations` | the live version reservations |
| `:collab/board` | the newest 50 messages, oldest first |
| `:collab/tasks` | every open or taken task, and the newest 50 finished ones |

- An entry is a plist. Times are universal times.
- After each op that can write, the sections that changed are written in one
  `update-sections`, as the member `collab` (argument `:writer`).
- **Read only.** A policy that `mount-collab` adds forbids everybody else to
  write them: the owner, an expert, another image. In a workspace of the board the write is
  refused too, so a merge has nothing of them. Records change through the tool.
- Who reads them is up to the operator rules. A message to one lane is in
  `:collab/board` like every other, so a member that may read the section reads
  them all.
- A record that expires goes at the next op that writes, or when
  `refresh-collab-sections` is called. Nothing runs on a timer.
- The store is the truth. A refresh that fails is logged, and the call still
  answers what the store did. The next refresh brings the sections up to date.
- Something else that writes to the same database is seen at the next refresh.

## 4. What the manifest needs

- The five `[[section]]`s, without a `merge`.
- A `[[member]]` named `collab`, `kind = "service"`, with a role that may write
  `collab/*`.
- `[[tool]] catalogue = "collab"`.
- Rules for `call` on `collab/*`.

A missing piece refuses with `space-forbidden`, which names the rule.
[demos/collab/lanes](../demos/collab/lanes/space.toml) is a complete one.

## 5. API

- `(mount-collab space store &key writer)` → a `collab-mount`. The space is open.
  Mount again after it was closed.
- `(collab-tool mount)` → an entry for the argument `:tools` of `serve-spaces`.
- `(refresh-collab-sections mount)`, `collab-mount-space`, `collab-mount-store`.
- `*collab-sections*`: the section keys and how each is read from a store.
- `demiurge/serve:call-with-server-approvals`: what a tool in `:tools` wraps its
  gate request in, so that a rule that asks waits for a person.

## 6. Not in S3

- Records as the sections themselves, without SQL (step B), and the import: S7.
- Moving a running `collab-mcp` server over to an instance: #50.
- A store case by case under the gate inside one process: whoever holds the store
  object bypasses the tool.

## 7. Tests

`demiurge/collab/tests`: the `collab-protocol` conformance suite (100 cases) on
a store that a space shows, and 12 tests of this slice against a served space,
with the command line of `collab-mcp` as the client.
