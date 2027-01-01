# Memory blocks, the chronicle and a reflection expert, slice S9

Queue item: egao1980/demiurge#54. Design: [SPACES.md](SPACES.md), section 11.
Built on [SPACE-S5B.md](SPACE-S5B.md), [SPACE-S5C.md](SPACE-S5C.md) (stale
entries) and [SPACE-S5F.md](SPACE-S5F.md) (checkers). Since demiurge 0.27.0.

What a space remembers is on its board, in sections `memory/*`, under the gate and
with a justification, like everything else there.

```toml
[[section]]
key = "memory/project"            # a block: members edit it
limit = 2000                      # characters

[[section]]
key = "memory/chronicle"          # the turns of the agent experts, one section each

[[section]]
key = "memory/summary"            # kept by the reflection expert
limit = 1000

[[expert]]
name = "scribe"
kind = "reflection"
roles = ["scribe"]                # the operator rules must let it read and write
watch = ["findings", "plan", "memory/chronicle"]
section = "memory/summary"
bundle = "scribe-expert"          # a model; or function = "condense"
every = 5                         # new entries before it runs; default 1
budget = 20000                    # characters it reads at most; the default
```

```lisp
(space:space-write s "claude-win" :memory/project "Tests run in parallel.")
(space:run-space s)
(space:entry-justification s :memory/summary)
;; => (:entry "memory/summary" :event 12 :author "scribe" :origin :asserted :assumption t ...
;;     :from ((:entry "findings" :event 9 :current t :first 4 :versions 3 :kept 3)
;;            (:entry "plan" :event 2 :current t)))
```

Demo with its transcript: [demos/memory](../demos/memory/README.md).

## Blocks

- A block is a declared section. Who may write it is for the operator rules:
  `(permit :action write :resource "memory/project" :when (role agent))`. An agent
  edits it with `space-write`, or with `write` of the tool `space`, and can name its
  `:support`.
- `limit`, on any `[[section]]`: its value is a text of at most so many characters.
  Anything else is a `section-schema-error`, with the reason. It is not cut: the
  author decides what goes. `section-limit`, and `:limits` in `:space/manifest`.
- A model sees a block when the projection of its knowledge source names it
  ([S4](SPACE-S4.md)).

## The chronicle

With a section `memory/chronicle` in the manifest the chronicle of an `agent-ks` is on
the board, and not in `*chronicle-store*` or `memory-protocol:*memory-store*`. A
knowledge source made with its own `:chronicle` keeps that.

- Each turn is a section, `memory/chronicle/<member>/<n>`, and so one journal event. It
  survives a reopen and a compaction. Nobody writes `memory/chronicle` itself.
- `(make-space-memory-store space member)` is that store: a
  `memory-protocol:memory-store` of the records of MEMBER. `query-memory`,
  `current-state` and the rest are those of `memory-protocol`, over what is on the
  board at that moment. The id of a record is the name of its section. An agent expert
  keeps its turns with its member name as `:identity`.
- **The gate.** It writes as MEMBER, and reading asks once, for
  `memory/chronicle/<member>`. So the operator rules need
  `(permit :action write :resource "memory/chronicle/*" :when (role agent))`, and the
  same for `read`. A refusal is `space-forbidden`, and the turn fails.
- Only the member itself, or a person, writes in `memory/chronicle/<member>/`. This is a
  rule of the instance layer. What is written there must be a record.
- `forget-records` takes the text out of the section. The journal has it until it is
  compacted, and the receipts of [turns](SPACE-S4.md) keep their prompts.

## The reflection expert

It condenses entries of the journal into one section, which only it writes (a derived
section, S5a). It reads the versions of the sections it watches, not only what they hold
now: how a finding changed is part of the story. `memory/chronicle` in `watch` means all
records below it, without the forgotten ones and those of a dead branch.

- `bundle`: an expert-domain. The agent of its first agent knowledge source is asked, in
  a turn of its harness, or of `harness`. It gets the entries as text and no tools.
  Each turn has a session of its own, so the agent does not recall what was withdrawn.
- `function`: a function registered with `register-expert-function`, called with the
  entries and the last summary or NIL. It returns the text. An entry is a plist `:entry`,
  `:event`, `:author`, `:origin`, `:value`.
- Another way to condense is a method on `condense-entries`.
- No lock is held while it runs. It acts as the expert: a watched section it may not read
  is `space-forbidden`, and nothing is written.
- It runs when `every` versions are there that the summary has not seen. **With nothing
  new it does not run**, so opening a space asks no model again.
- It reads the newest entries that fit in `budget`. The last summary stands in for the
  ones that do not. One that it never read is not in the summary, and not in `:from`.
- The origin is `:asserted`, whatever condensed it: it is an assumption, unless the section
  has `checkers`. It may have them, other than sections that are computed or derived.
- When it fails, or the text is over the `limit`, the last summary stays and is stale. The
  error is in `blackboard-protocol:blackboard-errors`; the next change tries again.

## When an entry it read goes

`:from` has every section the summary rests on, and the last version it read.

| What happens | The summary |
|---|---|
| a section gets a new version | is in `stale-entries` until the expert ran, which with `every` can take a while |
| a section is removed, also when it is written again after that; a record is forgotten | is **retracted** when the expert runs, which is next. A new one is made at once, without `every`, from what is left and **without the last summary**: that knew what was withdrawn. With nothing left there is none |
| it happens while the model works | the answer is not written |

What is removed is gone with all its versions: a new summary does not read those before
the removal.

## After a compaction

`compact-journal` of S7, or `snapshot-blackboard :compact t`, takes the versions a summary
was made from out of the journal. The justification stays right, because it needs nothing
that is gone:

- it is in the metadata of the summary, which a snapshot keeps;
- it names versions by event number, and the numbers never change. `:current` and
  `stale-entries` compare numbers;
- a section read in several versions has `:first`, the first of them, `:versions`, how many,
  and `:kept`, how many of them the journal still has. `:kept` less than `:versions` says:
  this was read, and can not be looked up any more;
- whether a section was removed since is asked of the board, which knows since when each
  section is there (blackboard-journal 0.8.0), and not of the events.

The next summary reads what the journal has. When versions are gone that the last summary
had read, it gets that summary too, and its `:from` has those versions as well. If
something was withdrawn since, it does not, and what only the last summary knew is lost.

## Checked at load

Each is a `space-manifest-error`: a `limit` that is not positive; `kind = "reflection"`
without `watch` or `section`, with both or none of `function` and `bundle`, with a function
that is not registered, a section that is not declared or has a merge rule, or that it
watches itself; `every` or `budget` not positive; `every` on another kind. `on-handoff` and
`on-impasse` are not for it.

A `bundle` that is not registered is an `unknown-expert` at `open-space`, with the restart
`skip-expert`. Without the system `demiurge` there is nothing that runs one:
`unknown-expert-kind`.

## Conditions

`reflection-failed` (`reflection-failed-expert`, `reflection-failed-reason`), a
`space-error`: what came back is not a text, or the newest entry alone is over the
`budget`.

## Measured

Mac (M-series, SBCL 2.6.10): a turn added to a chronicle of 1000 in 1.5 ms, a query over
them in 2 ms.

## Not here

- Retrieval by meaning over blocks: index them with `rag-protocol`.
- Search by time and text is `memory-protocol`, for the chronicle.
- A tool with which a native agent expert edits a block during its turn. Its result key can
  be a block.
- Taking back a summary that the checkers refused: it stays in `space-proposals` until the
  next one takes its place, also when an entry it was made from goes.
- Turns of ACP harnesses in the chronicle: only those of the native harness are, as before.
- One summary in several sections, each with its own support: use several experts.
- Importance of an entry, as in generative agents: a rules expert can write the section that
  the reflection watches.
