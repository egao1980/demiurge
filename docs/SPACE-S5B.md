# Origin, justification and support, slice S5b

Queue item: egao1980/demiurge#60. Design: [SPACES.md](SPACES.md), sections 5
and 11. Built on [SPACE-S1.md](SPACE-S1.md) and [SPACE-S5A.md](SPACE-S5A.md).

An **entry** is what a section holds. Every entry says where it came from and
what it rests on.

```lisp
(space:space-write s "owner" :timings '("compile 40" "tests 75"))
(space:run-space s)                                 ; an expert computes slowest
(space:space-write s "claude-win" :cause "The tests run one by one."
                   :support '(:slowest))

(space:entry-origin s :slowest)                     ; => :computed
(space:entry-justification s :cause)
;; => (:entry "cause" :event 9 :author "claude-win" :origin :asserted
;;     :assumption t :level "hypothesis" :from ()
;;     :support ((:entry "slowest" :event 7 :current t)))
(space:entry-dependents s :timings)                 ; => ("slowest")
```

## Origin

| Origin | Who wrote it |
|---|---|
| `:entered` | a member of kind `person` |
| `:computed` | an expert of kind `function` |
| `:derived` | an expert of kind `rules` (S5c) |
| `:asserted` | an agent, a harness, a service, an expert of any other kind |
| nil | the instance itself (`:space/*`) |

- An asserted entry is an **assumption** (`:assumption`) unless checkers accepted
  it ([S5f](SPACE-S5F.md)).
- `(expert-kind-origin kind)` is a generic function: who supplies a
  `start-expert` method for a new kind says what its experts' writes are. With
  no method they are asserted.

## Justification

`(entry-justification space key)` → a plist, or nil when the section is not
there:

| Key | Value |
|---|---|
| `:entry` | the name of the section |
| `:event` | the number of the journal event that wrote it |
| `:author`, `:origin`, `:assumption` | above |
| `:level` | the `level` of the declared section, or nil |
| `:from` | the entries it was computed or derived from; the expert is the author |
| `:support` | the entries its author named |
| `:because` | of an entry derived by rules: the rules and facts of each conclusion ([S5c](SPACE-S5C.md)) |
| `:checks` | the verdicts of its checkers ([S5f](SPACE-S5F.md)) |
| `:impasse` | only of an entry that came from one: the record of the impasse ([S5e](SPACE-S5E.md)) |
| `:draft`, `:written-by` | only of an entry that came from a [draft](DRAFTS.md): the record of it, and who wrote the value there. The author is who accepted it |

`:from` and `:support` are lists of `(:entry name :event number :current
boolean)`: the version that was read, and whether the section still has it.

- The inputs of a derived section and their events are read at one moment.
- When new inputs give the value that is there, the section is not written
  again (S5a), and its justification becomes the new inputs.
- `(entry-dependents space key)` → the names of the entries that rest on `key`,
  computed from it, supported by it, or accepted by a checker that read it. Only
  the direct ones.
- The readers ask no gate, like `section-author`. A wire that serves them does.

## Support

- `(space-write space member key value :support keys)`. The member must be
  allowed to read each. The next write of the entry replaces the support with
  its own, or with none.
- An entry that is not on the board, and the entry itself, signal
  `invalid-support` (`invalid-support-key`, `invalid-support-entry`); the
  `continue` restart writes without it.

## Level

`level` of a `[[section]]` is a name such as `"observation"` or `"hypothesis"`:
`section-level`, and `:levels` in `:space/manifest`, a list of
`(:section key :level level)` for those the reader may read. Nothing orders the levels.

## Where it is kept

In the journal event of the write, and nowhere else: `:metadata` of
blackboard-journal 0.7.0, a plist `:author :origin :from :support :checks`. So a write
and its author are one event, and both survive close, open, a snapshot and a
compaction.

- The origin is stored with the author. The journal does not have the kind of a
  member, and a member may leave the manifest or change its kind later.
- The `:space/authors` section of earlier versions is not written any more. Its
  authors count for the writes of that time; their origin is taken from today's
  manifest. A derived section gets its justification when its expert runs next.
- An anonymous space has no journal. It keeps the same plist in
  `:space/authors`, its entries have no event, and `:current` is nil.

## Not here

- Retraction when support goes, and what was built on it: [S5c](SPACE-S5C.md).
- `:support` on a write made straight on the board: such an entry has an author
  and an origin.
- The sections an agent expert read before it wrote: S4 records its context.
- The history of an entry's justifications: S2 reads the journal.
- The tool calls an entry came from: [S5g](SPACE-S5G.md) records the calls, and
  nothing links them to a section yet.
- The ops `why` and `how`: #78, and the console: #49.
