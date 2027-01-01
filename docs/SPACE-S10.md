# Spaces, slice S10: tasks with bids

Issue [#55](https://github.com/egao1980/demiurge/issues/55), design
[SPACES.md](SPACES.md) section 11 (contract net), base [SPACE-S3.md](SPACE-S3.md) and
[SPACE-S7.md](SPACE-S7.md). Since demiurge 0.23.0, with collab-protocol 0.7.0,
collab-backend-sql 0.6.0 and collab-mcp 0.8.0.

A collab task can ask for bids. Members and experts answer with an offer, and a rule
awards the task. A task that does not ask goes to the first taker, as before. **The
server still runs nothing**: it does not award by itself when a deadline passes.

```sh
collab-mcp call task-call what=film asker=editor 'needs:={"cores":{"at-least":8}}' 'by:=["cost","ready"]' within:=600
collab-mcp call task-bid id:=1 lane=studio-mac host=mac cost:=4 within:=900
collab-mcp call task-award id:=1 lane=editor
collab-mcp call task-why id:=1 lane=laptop
```

Demo with its transcript: [demos/bids](../demos/bids/README.md).

## 1. The records

The ops, the rule and the needs are those of `collab-protocol` (its README, 0.7.0):

- A task that asks is `:bidding`. It has the order of what counts (`:fit`, `:cost`,
  `:ready`), maybe a deadline, and its bids, one for a lane.
- The award is a Datalog rule: the bids whose offers meet the needs; of these the best
  by each criterion in order; then the earlier bid; then the lane's name. The same
  bids give the same award, whoever asks for it.
- The asker may ask for the award at any time, every lane from the deadline on.
- The winner that gives the task back loses its bid, and the task asks again.
- What a task needs is decided by a rule too, in place of plain equality: a value, a
  range, one of several, a list that has to be there. This was left out of S7.

A bid is part of the record of its task. So it is in the section
`member.collab/task/7` of a `space-store` and in the journal, a bid with its notice is
one event, and there is no new kind of section. In `:collab/tasks` the entry of such a
task also has `:by`, `:until` and `:bids`.

## 2. Members

They use the tool `collab`: ops `task-call`, `task-bid`, `task-unbid`, `task-award`,
`task-why`. Each asks the gate, `call` on `collab/<op>`, like every other op. A space
whose rules permit `collab/*` permits them. A rule can forbid one, such as
`collab/task-award` for everybody but the owner.

## 3. Experts

An expert bids by **deriving a section**, one entry for each task it offers to do:

```toml
[[section]]
key = "collab/tasks"
relation = "task"
fields = ["id", "state", "what"]

[[section]]
key = "farm/bids"
relation = "bid"
fields = ["task", "cost", "within", "host"]

[[expert]]
name = "farm"
kind = "rules"
roles = ["bidder"]
rules = "rules/bids.dl"
watch = ["collab/tasks", "farm/prices"]
sections = ["farm/bids"]
```

```lisp
;; rules/bids.dl
(rule priced (:bid ?task ?cost ?seconds "farm-1")
      :- (:task ?task :bidding ?what) (:price ?what ?cost ?seconds))
```

```lisp
(collab:mount-collab space store :bids '(:farm/bids))
```

- An entry is `(:task id)` with any of `:host :offers :fit :cost :within`, the
  arguments of `collab-protocol:place-bid`. Without `:offers` those of the registered
  host `:host` count.
- The lane of the bid is the name of the expert. So an expert cannot bid as another.
- The bids follow the section: another value is another bid, no entry takes the bid
  back. An entry that says what the bid says changes nothing.
- The expert that derives the section, of any kind that derives one, must be allowed
  to `call` `collab/task-bid`. Otherwise it has the section and no bid.
- It sees that it won in `:collab/tasks`: the entry is `:taken` and `:taker` is its
  name. Nothing starts the work.
- A task that it gives back asks for bids again. When its rules still give the entry,
  it bids again: a reason not to is a fact for its rules.
- The bids are brought on the agenda (`run-space`), also after the space was opened.
- The section is outside `collab/`, which only the member `collab` may write.
- `collab-bids-error`: a section that no expert derives (from `mount-collab`), or an
  entry that is no bid. The other entries stand, and the error is in
  `blackboard-protocol:blackboard-errors`.

## 4. Existing servers and files

- A file of `collab-mcp` 0.7.1 or older opens, and `demiurge-collab import` reads it as
  it is. Its tasks are tasks without bids. Once `collab-mcp` 0.8.0 has opened a file it
  has schema 5, and an older `collab-mcp` refuses it: keep a copy to go back.
- A client of an older version works against a new server. It never gets a task that
  asks for bids from `task-take`, and by id it gets the error `task-wants-bids`.

## 5. Not in S10

- An award when the deadline passes: somebody asks for it.
- Experts that ask for bids.
- Limits on a need under a name that `collab-mcp` does not know: such names are
  compared as they are.

## 6. Tests

`demiurge/collab/tests`: `bid-test` (members over the wire, the journal, experts), the
crash test with an award, and the conformance suite of `collab-protocol` 0.7.0 on both
kinds of store.
