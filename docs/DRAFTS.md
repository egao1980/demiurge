# Drafts: a sandboxed copy of a space, accepted as one update

**Status:** design, 2027-01-01. Issue [#157](https://github.com/egao1980/demiurge/issues/157), part of [#156](https://github.com/egao1980/demiurge/issues/156). Built: the draft itself (#161, 0.35.0), sections 3 to 5, accepting, turning down and refreshing (#162, 0.38.0), sections 6 and 7, the tool `space` (#163, 0.40.0) and the console (#164, 0.43.0), section 9, and agent experts, lessons and cases (#165, 0.42.0), sections 5, 6 and 10; what came out otherwise is in sections 15 to 20. Part of [SPACES.md](SPACES.md).

A **draft** is a copy of a space in which a member works freely. Its experts run on it, so the consequences are seen. Nothing reaches the space until somebody else, or a person, looks at the difference and accepts it. Then it is one update through the gate.

```lisp
(space:open-draft s "claude-win" :title "Two more builds a day")        ; => 3
(space:space-write (space:draft-space s 3) "claude-win" :plan '("…"))   ; the draft is a space
(space:run-space (space:draft-space s 3))                               ; its experts run there
(space:ready-draft s "claude-win" 3 "Fits the budget. Moves the docs.")
(space:draft-changes s "owner" 3)                 ; what it would change, and what its checkers say
(space:accept-draft s "owner" 3 :seen 41)         ; => ("plan" "slots")
```

Checked against demiurge `501e2ed`, blackboard-protocol `48014e0` and cl-stack-code `9aa12ba`. Each claim about what exists names its definition. Three were tried in a live image (section 2).

---

## 1. Refused, before anything else

Each is a test, written before the code. Conditions are `space-error`s.

| | Attempt | What happens |
|---|---|---|
| 1 | In a draft, a tool that declares `:writes`, `:network` or `:runs`, or declares nothing | It does not run. `space-forbidden`, with a text that says what to do instead. The call is kept as *intended* (section 5) |
| 2 | In a draft, a write the policy of the space forbids that member | `space-forbidden`, as outside |
| 3 | An agent, expert, harness or service accepts a draft it opened or wrote in | `space-forbidden`, by a rule of the instance that no operator rule lifts |
| 4 | Accepting when a section the draft changes has changed in the space since | `draft-behind` with the sections. Nothing is written |
| 5 | Accepting when something the draft's values rest on has changed in the space | the same |
| 6 | Accepting another state than the one that was shown | `draft-changed`. Nothing is written |
| 7 | Accepting when a checker refuses, whoever accepts | `section-check-failed`. Nothing is written |
| 8 | Accepting a change to a section the accepting member may not write, or may not read | `space-forbidden`, all or nothing. Of an unreadable one only the number is told, not the name |
| 9 | Accepting a draft that is turned down, closed, expired or accepted already | `draft-not-open` |
| 10 | Opening one more than the limit, a draft of a draft, or one on a space that is anonymous or does not declare `space/draft` | `space-forbidden` for the limit, else `draft-error` |
| 11 | Running an expert that asks a model, when the draft was not opened for it | It is not started in the draft |
| 12 | The process dies while a draft is accepted | Either all of it is on the board and the draft is accepted, or nothing is |

---

## 2. What is there today

**Plan mode in `cl-stack-code` is two things, and the draft is the second.**

- `plan` (`src/plan-docs.lisp`): the agent explores and writes a *document*. Its copy of the project is thrown away at approval (`approve-plan-document`), and the work is then done for real in a turn of its own.
- `preview`, which was called plan mode up to 0.14 (`src/plans.lisp`): the agent's edits land in a copy bound to a **base**. `plan-changes` is the difference from the base. `approve-plan` applies it. When the project moved at the same paths it signals `plan-drift` with the restarts `rebase-plan` (bring the copy up to date, apply nothing), `overwrite-plan` and `abort-approval`.

"Explore and prepare without effect, then one approval, then it happens" is `preview` for sections instead of files.

**A workspace of `blackboard-protocol` is not a sandbox.** It is a layer of writes over the living board (`cow-blackboard`, `read-section`).

| Found | Where |
|---|---|
| It shows the parent as it is now, not as it was at the fork. Tried: the owner's write appeared inside an impasse's workspace | `read-section` on `cow-blackboard` |
| It has no base. `:fail-on-conflict` compares with the parent's present value, so it signals also when the parent never moved. Tried | `%resolve-merge-conflicts` |
| **A merge can lose a write.** An impasse's result overwrote a line the owner had written meanwhile, with no word about it. Tried. `%resolve` looks at versions only for sections with a merge rule that reads, or with checkers. Filed as [#160](https://github.com/egao1980/demiurge/issues/160), fixed in 0.36.0 | `%resolve`, `%commit-result`, `src/space/impasses.lisp` |
| Its experts do not run: they are registered on the root board, and what they note (`%justify`, `%current-event`) is noted for the root | `start-expert`, `src/space/justification.lisp` |
| Its agenda, interceptors and journal are the root's | `find-root-bb`, `fork-workspace` |

**A space is already the right shape.** `%open` makes a board, starts the experts of the manifest on it, puts the gate on it and attaches a journal. Everything below it takes the space as an argument. Tried: a second space object with the same manifest, seeded with the sections of the first.

- Its `function` expert ran on the candidate (`summary` went from 2 to 4), with its justification. The first space did not change.
- A write of the owner in the first space did not show in the second.
- The gate refused the agent what it refuses it in the first.
- Closed and opened again, it held its candidate.

Cost on a Mac, one run, with a section of 2000 records: open 6 ms, seed with its journal 45 ms, reopen 14 ms. The values are shared, not copied; seeding memory alone is not measurable.

---

## 3. What a draft is

**A draft is a space of its own**: a `space` object made from the manifest entries of its parent, with its own board and its own journal in `<space>/drafts/<n>/`. Not a workspace.

- So experts, checkers, proposals, impasses, justifications, recorded calls and the tool `space` work in it with the code they have. Nothing gets a second version for drafts.
- It is not in the registry (`find-space`, `list-spaces`): it is reached through its parent.
- It is open while somebody works in it, and reopened from its journal when needed. An idle draft holds no threads.

**What it gets, in one update, read at one moment** (`%read-versions` does this for several sections):

| Copied as values | Shared as objects | Not there |
|---|---|---|
| the sections members write, with the control board and the memory blocks | members, sections, experts, checkers, harnesses, the policies | `approval/*`, `space/impasse*`, `space/lesson*`, `space/draft*`, `space/authors` |
| what is in force of what was learned (`space/learned/*`) | registered functions, schemas, merge rules | the parent's recorded calls and turns, chronicles |
| derived sections, recomputed when one of their inputs changes | | |

- **The base** is that first update: for each section the value, and the number of the parent's event that wrote it (`section-last-event`). The draft can always say what it started from and whether the parent moved.
- **What it changes** is the difference from the base of the sections that are neither derived nor the instance's nor a chronicle. A section put back to its base value is no change.
- **The record** is `space/draft/<n>` in the parent, with `space/draft` the list of the open ones. Declaring `space/draft` turns drafts on, as with impasses and lessons. Only the instance writes them.

| State | | Then |
|---|---|---|
| `:open` | somebody works in it | |
| `:ready` | its author says it can be looked at, with a sentence on what and why | a write in it makes it `:open` again |
| `:accepted` | merged: the sections, who wrote them, who accepted, the intended calls | the directory goes, the record stays |
| `:rejected` | turned down with a reason, with its changes: a case | the same |
| `:closed`, `:expired` | thrown away | both go; the history has a line |

**No draft of a draft.** An impasse inside a draft still has its workspace, and several candidates are several drafts of the same space. Nothing that was asked for needs depth.

---

## 4. Who may, and how long

Rules of `policy-protocol`, with facts the gate builds (`%request-facts`), as for lessons.

| Action | Resource | For |
|---|---|---|
| `open` | `space/draft` | open one |
| `work` | `space/draft/<n>` | write and run experts in it, say it is ready, bring it up to date, close it. Its opener has it; for others a rule |
| `read` | `space/draft/<n>` | see it. Each section in it also needs `read` on that section |
| `accept` | `space/draft/<n>` | accept it, or turn it down |

In the policy of the instance, which the owner's rules cannot lift:

```lisp
(forbid :id "drafts-are-the-instances" :action "write" :resource (:exact "space/draft"))
(forbid :id "another-accepts-a-draft" :action "accept" :when (and (own-draft) (not (kind "person"))))
(forbid :id "draft-expired" :action "accept" :when (draft-expired))
(forbid :id "enough-drafts" :action "open" :when (drafts-full))
```

In the space's own, what its owner decides:

```lisp
(permit :id agents-draft :action open :resource "space/draft" :when (role agent))
(permit :id reviewers-accept :action accept :resource "space/draft/*" :when (role reviewer))
(ask :id agents-ask :action accept :resource "space/draft/*" :when (role agent))
```

- **`own-draft`** holds for who opened it and for everyone who wrote in it, experts too. Not only the opener: two agents could otherwise swap seats.
- **With no rule** only the owner opens and accepts, as everywhere.
- **Limits** are data in the manifest, and the rules above read them as facts: `[drafts]` with `open = 5` (for each member) and `days = 7` (since the last write). An expired draft cannot be accepted. It is thrown away the next time the space opens or a draft is opened; no timer.
- **Accepting a draft gives no right.** Each section passes the gate for the accepting member, as in `%resolve`.

**An `ask` on a write waits until the end.** Inside a draft nobody is asked: the write goes ahead (the restart `approve` of `require-space-permission`) and is marked. The question is put when the draft is accepted, for what is really written. So an agent asks once, at the end. A `forbid` stays a `forbid`: a draft is no way round one. Who should be able to *suggest* a change to a section gets an `ask` on it.

---

## 5. What runs in it

**Tools.** One more layer, innermost, which can only tighten (`make-layered-policy`):

```lisp
(defpolicy "draft" ()
  (forbid :id "no-effects-in-a-draft" :action "call" :when (not (without-effects))
          :feedback "This is a draft: nothing outside it may change. The call is noted for whoever accepts the draft. Go on without its result."))
```

- `without-effects` holds when the tool declares `:pure` or only `:reads`. The gate does not know the effects today (`%tool-facts` has only `tool` and `granted`), so `space-call-tool` has to pass them.
- **Nothing declared is an effect.** That leaves out the tools of an MCP peer, skills and asynchronous tools, which declare none (`%offered-tools`).
- `:network` is refused even for a read: what is asked for leaves the machine.
- **The intended call**, with its tool, arguments and author, is a row in the draft's `space/intended`, and is shown with the difference. It gets no invented result. **Accepting does not run it.** Whoever wants it makes the call, at the gate, like any other. The draft was accepted for what it changes on the board. A call that an expert makes for what the draft started from, and that the space has made, is not among them (section 20).

`demiurge/improve` has a second way to say that an operation has effects: a list of names and tags (`*side-effecting-operations*`, `src/improve/sandbox.lisp`). Drafts use the declared effects.

**Experts.**

| Kind | In a draft |
|---|---|
| `function`, `rules`, `constraints`, `optimize` | run |
| `agent`, `decision`, `reflection` | only those named when it was opened (`:experts '("triage")`): they cost |
| `agent` over the `acp` harness | not started. The child's own tools are out of our reach: the harness answers only the requests the child chooses to make (`acp-request-permission`). S11 leaves it out of its trials for the same reason |
| `on-impasse` | as its kind |

**An external agent** (a Claude Code session on the tool `space`) works in a draft like any member. The draft holds what it does *through the space*. It cannot hold what that agent does with its own tools, and the console does not claim it does.

**Files** are not in a draft. Editing a project is `preview` of `cl-stack-code`.

**Worker images** ([WORKERS.md](WORKERS.md)). The issue calls a draft "a natural unit to give a worker". Not as a whole: a draft has a gate and a journal, and those are the kernel's. What its experts compute goes where the manifest puts it, in the workers of the parent. A draft should not keep a worker from the space it belongs to, so the placement rules get the fact that the work is for a draft.

---

## 6. Accepting

One function does the last step, for a draft and for an impasse: `%resolve` with its helpers, made general. It has what is needed: gate for each section, merge rules, schemas, checkers that see each other's changes, and a commit only while what was read still holds (`%versions-hold-p`).

1. **The state that was shown.** `draft-changes` gives the number of the draft's last event, and `accept-draft` takes it as `:seen`.
2. **The gate**: `accept` on the draft, then `write` on each section, for the accepting member. Waiting asks are put now.
3. **The parent** is compared with the base (section 7).
4. **Merge rules and schemas**, on the values of the parent now.
5. **Checkers, for whoever accepts.** What is checked depends on who *wrote* it in the draft, not on who accepts. `%result-checkers` looks at the accepting member and would let a person's click carry a model's value past its checkers. A person who wants the value anyway writes it in the draft, or on the board: what a person enters is not checked (S5f).
6. **One update**: the changes and the record in one event, so that there is no state in between (case 12).

**What is written down.** The author is the accepting member, as for an impasse. The justification gets `:draft` and, for each section, who wrote it there, so the console can say "claude wrote it, owner accepted it".

**Afterwards** the experts of the space run as after any write, and derived sections are computed by the space itself. One thing needs care: an `agent` expert whose result is part of the accepted draft would be started again by its accepted input, pay for the same turn and replace the accepted answer with another. So it does not run when its inputs and its result were last written by the same event. Sections of one update have one event number (tried).

---

## 7. When the space moved meanwhile

The draft never changes by itself. Whether it is behind is computed when it is shown and when it is accepted, by comparing event numbers with the base.

| In the space since | |
|---|---|
| nothing that concerns the draft | accept. The other changes are named to whoever looks |
| a section the draft changes, and both have the same value now | accept |
| a section the draft changes, with a merge rule that joins (`union`) | accept; the rule joins them, as on every write |
| a section the draft changes, with the rule `overwrite` | `draft-behind`. Nobody's write is lost silently |
| a section that a value in the draft, or the verdict of a checker, rests on (`:from`, `:support`, `:checks` of its justification) | `draft-behind`: it has to be worked out again |

The restarts of `draft-behind`:

- `refresh-draft`: take a new base from the space, put the changes on it, run the experts and the checkers again. Nothing is accepted: somebody has to look again. For a section both changed it asks which value holds (`use-draft`, `use-space`, `use-value`).
- `abandon`: leave it as it is.

`approve-plan` also has "overwrite". It is left out here: to refresh, keep the draft's value and accept says the same in two steps, and the second look is the point.

What an author read and did not name as support is not known. So the sections that moved are always shown by name, also when nothing stops the draft.

---

## 8. Several drafts

They know nothing of each other. Each shows its difference to the space and the results of its own experts, so they can be laid side by side: the same derived sections, one column for each draft.

When one is accepted the others are compared with the space like with any write: those that touch or rest on the same sections are behind, the others are not. No draft is closed automatically, and there is no ranking. A rule or an `optimize` expert may say which is best in a section of the space; that needs nothing new.

---

## 9. In the console and over the tool

**Console**, in the words of `CONSOLE-PEOPLE.md` (#127). Under "Needs you", by a rule like the others:

```
(rule draft (:needs ?me :draft ?n) :- (:draft ?n :ready) (:may ?me :accept ?n))
```

```
 claude has a draft ready: Two more builds a day.                     [ Look at it ]

 Draft 3, by claude. Fits the budget. Moves the docs.
   It would change plan: adds "build 4", "build 5".
   Then summary would say 4 (now 2).                    worked out by count
   It wanted to call github/create-issue "…". That has not happened.
   budget allows it. Nobody else changed plan meanwhile.
   Cost so far: 6 model turns.
   [ Accept ] [ Turn down... ] [ Ask for changes... ]
```

- "Ask for changes" puts a sentence in the record and makes it `:open` again.
- The item view works on a draft as on the space, with a line that says which is on the screen.
- The cost is the number of turns. Tokens are not in the turn's receipt today (`run-harness-turn`, `:around`: expert, prompt, context, outcome); they come when the receipt has the usage.

**Tool `space`.** An argument `draft`, a number, on `list`, `read`, `write`, `remove`, `update`, `history` and `ask`. One op `draft` with `do`: `open`, `list`, `show`, `ready`, `refresh`, `accept`, `reject`, `close`. As with answering, nobody accepts over a wire that does not authenticate: everyone there would be the same person.

---

## 10. What becomes a draft and what stays

| Today | | Why |
|---|---|---|
| proposals on checked sections (S5f, `%propose`) | **stays** | One section, one author, and no second look: it commits by itself when the checkers accept. In a draft it works as it is |
| the workspace of an impasse (S5e, `impasse-board`) | **becomes a draft** | The place changes, so the derived sections follow the attempt: that is #100. The ending stays: `resolve-impasse` by the one who worked on it, under `work`, and failed attempts are remembered |
| the trial of a lesson (S11, `trial-lesson`) | **stays** | It answers another question: many cases, each with its own inputs, with and without the lesson, and no board (`expert-conclusions`, `try-agent-ks`). A draft can *in addition* be opened with a lesson in force (below) |
| a write the assistant shows before it runs (#150) | **stays** for one command; **a draft** for more than one | One command with its arguments shown is its own difference. Several that belong together are a draft by the assistant, which it cannot accept |
| `fork`, `merge`, `discard` of the tool `space` (S2), not in the issue's table | **gone** since 0.49.0 (#207) | It gathered a member's own writes into one update, without experts and without a second look. Two ways to work aside were one too many: see section 13 |

**A lesson tried in a draft.** `open-draft` with `:lessons '(3)` has them in force in the draft only, for who may `trial` them. Its experts then run on the real board with the candidate. Accepting such a draft does not accept the lesson: `space/learned/*` is the instance's and is never merged. `accept-lesson` keeps its own conditions.

**A draft turned down is a case.** Each section an expert can be tried on gives one, as `learning-cases` does for an impasse (`%impasse-cases`): what the draft worked from, `(:not value)` and the reason. A draft no expert can learn from stays as a record.

**A whole job in a draft** needs nothing more: an agent opens one, works, says it is ready, and the person is asked once.

---

## 11. Shared with `cl-stack-code`

There is no approval flow to share, and a draft does not build a second one: it uses the gate, the approvals and the commit the space has.

| | Where it lives | |
|---|---|---|
| the order of things: base, difference, drift, refresh, accept once | here and in `src/plans.lisp` | The same idea over different things: files with a git store, sections with a journal. What they have in common is a few lines. Nothing is moved |
| refusing by policy with a text that says what to do instead | `policy-protocol`, used by both (`plan-mode-tools`, `no-effects-in-a-draft`) | shared already |
| what an effect is | `tool-effects` in `demiurge/space`, over `capability-protocol`'s `:effect-class`. `plan-mode-tools` goes by tool names (`write`, `edit`, `multi_edit`) | When a second user wants the words for effects they belong in `capability-protocol`. Not before |
| joining two texts over a base | `diff-protocol` `merge-texts`, which `%merge-path` uses | For sections: a merge rule `three-way`. [SPACES.md](SPACES.md) names it, the registry has only `overwrite` and `union`, and a merge rule gets no base. An item of its own |
| files in a draft | `open-plan` and `approve-plan`, exported | Later, with the `code` harness, if somebody needs it |

---

## 12. Left out

Drafts of drafts. Files. Running the intended calls at acceptance. Accepting part of a draft (close it or ask for changes). Following the space live. Ranking. Sharing a draft between instances. Drafts of an anonymous space. Changing the manifest or the policy in a draft: #156 keeps the gate out of reach.

Turned down:

- **A workspace with a base, and experts on it.** `blackboard-protocol` lets watchers be set on a workspace, so it can be made to run experts. But the gate's facts, justifications, event numbers, recorded calls, impasses and the agenda all go by the root, and each would need to know in which of the two it is. A space has all of them.
- **A frozen view of the parent's journal instead of a copy.** It saves the 45 ms of the seed, needs reads as of an event (#78), and ends when the parent's journal is compacted.

---

## 13. Left to the owner

Each has a recommendation, and the build does not wait.

1. **May a person accept over a checker's refusal?** Recommended: no, not with the same click (section 6). Entering the value as their own is the way, and the record then says so.
2. **Do `fork`, `merge` and `discard` go** once drafts are on the tool? Recommended: yes, after a release in which both exist. Done in 0.49.0 (#207).
3. **May a draft read from the network** with tools the owner lists? Recommended: not in the first version.
4. **Agent experts in a draft, off unless named.** Recommended: as designed. The other way round is convenient and spends money nobody asked for.

---

## 14. Build

Each is a queue item; the queue ranks them.

| Item | What | Needs |
|---|---|---|
| #160, done in 0.36.0 | a result of an impasse does not overwrite what changed meanwhile (a defect found here). For #162: `%behind-p`, `%settle-behind`, `result-behind` in `src/space/impasses.lisp` ([S5e](SPACE-S5E.md)) | |
| #161, done in 0.35.0 | the draft as a space: open, work, difference, close, limits; deterministic experts; effects refused and noted | |
| #162, done in 0.38.0 | accepting, turning down, refreshing; the shared commit | #160, #161 |
| #163, done in 0.40.0 | over the tool `space`, with a [demo](../demos/drafts/README.md) | #162 |
| #164, done in 0.43.0 | in the console, with a [film](../demos/console-drafts/README.md) | #162, #127 |
| #100 | an impasse is worked in a draft | #162 |
| #165, done in 0.42.0 | agent experts in a draft; a lesson in force in one; a draft turned down as a case; what a draft cost | #162 |
| #166 | the merge rule `three-way` for texts | #162 |

---

## 15. As built (#161, 0.35.0)

`src/space/drafts.lisp`. Tests: `tests/space/draft-test.lisp`.

```toml
[[section]]
key = "space/draft"      # turns drafts on

[drafts]                 # both have a default
open = 5                 # for each member
days = 7                 # since the last work in it; 0.5 is half a day
```

| | |
|---|---|
| `(open-draft space member :title text)` | the number of the new draft |
| `(draft-space space n)` | the draft, a space, open. `draft-parent` and `draft-id` say what it is |
| `(space-drafts space :state s)` | `:id :title :by :state :opened :note :seen` of each |
| `(draft-changes space member n)` | the difference, as the member may see it: `:changes`, `:follows` (derived sections), `:hidden` (a number), `:moved`, `:intended`, and `:seen`, the state that is shown |
| `(ready-draft space member n note)`, `(close-draft space member n)` | |
| `draft-error`, `draft-not-open` | `draft-error-id`, `draft-error-reason` |

**The limits**

- The layer `draft` has three rules. `no-effects-in-a-draft` is as in section 5.
  `not-in-a-draft` refuses each action but `read`, `write`, `call` and `work`: starting an
  image or attaching to the instance is an effect too, and so may an action be that does not
  exist yet. `out-of-reach-of-a-draft` refuses who may not read or work in this draft.
- **They hold for the thread too.** While a thread works in a draft (an expert, a checker, a
  merge rule, `with-space-member`), the same layer is on every other space, and there only
  reading is in reach. An expert whose code names its space by `find-space` gets
  `space-forbidden` for a call, a write, `run-space` and `open-draft`. That holds what goes
  through the space. A registered function is Lisp of the instance: what it does past the
  space, or on a thread it makes, nothing holds.
- The refusal is noted where it is made, at the gate (`require-space-permission`), so also for
  the calls that do not go through `space-call-tool`: a peer's tools, asynchronous ones, the
  tool `collab`. What the space itself forbids is no intended call.
- `require-space-permission` and `space-request` take `:effects`.
- An `ask` about anything but a write is a refusal in a draft. An asked write has `:asked t`
  in the difference, and `:asked` in the metadata of its event.
- In a model's turn a draft offers the tools its space would (`tool-offered-p`). A call is
  refused with the text and noted. Over ACP no turn starts in a draft: `draft-error`.

**Who sees what**

- Its opener may read and work in it, the experts of the space too, and the person whose
  assistant opened it. The others need the rule. An assistant gets no more than its person.
- `space/base` is read by nobody: it names every section. `space/intended` is for persons
  the rules let read it; for the others `draft-changes` gives the calls of others without
  the arguments.

**Otherwise than above**

- "A write makes it `:open` again" is not written down. The record of a ready draft has the
  number of the draft's last event (`:seen`), and `space-drafts` and `draft-changes` compare.
  A write in a draft would otherwise have to write in the space, with the draft's lock held.
  So the section `space/draft/<n>` says `:ready` until somebody says otherwise; go by
  `space-drafts`.
- `:expired` is computed in the same way.
- The prompt of the assistant is copied. There are no workspaces of proposals in a new draft.
- A draft closes with its space, first. Locks are taken from the space to the draft, never
  the other way: the gate of a draft asks its space for the policy only.

**On disk**

- On opening a space, and before a draft is opened: expired drafts, records whose journal is
  gone, and directories under `drafts/` whose name is a number with no open draft.
- What is removed is the journal and its side files, and then the directory when it is empty:
  never a tree. With a link on the way, as `drafts/`, `drafts/<n>/` or in between, nothing is
  removed and no draft opens there. A file nobody knows stays, with its directory.
- A number is not used twice.

---

## 16. As built (#162, 0.38.0)

`src/space/draft-view.lisp` (what a draft is at one moment), `src/space/accept.lisp`, and the
shared commit `%commit-changes` in `src/space/impasses.lisp`. Tests:
`tests/space/accept-test.lisp`.

| | |
|---|---|
| `(accept-draft space member n :seen seen :space-seen state)` | the names of the sections. `seen` is the `:seen` of `draft-changes`; without it nothing is accepted |
| `(reject-draft space member n reason)` | the record |
| `(return-draft space member n text)` | since 0.39.0 (#164): asks for changes. `TEXT` goes to `:asked-for` of its record, and it is `:open` again |
| `(refresh-draft space member n)` | as `draft-changes`, and `:refused`: what the checkers do not accept as things are now |
| `(draft-record space member n)` | what was decided, as the member may see it: `:decided-by :decided :reason :changes :hidden :intended` |
| `draft-changes` | has also `:behind`, `:hidden-behind`, and `:lost` in a change |

| Condition | Readers | Restarts |
|---|---|---|
| `draft-changed` | `draft-changed-seen`, `draft-changed-now` | |
| `draft-behind` | `draft-behind-sections`, `draft-behind-hidden` (a number) | `refresh-draft`, `abandon`; both return `NIL` |
| `draft-conflict`, from `refresh-draft` | `draft-conflict-key`, `-kind`, `-value`, `-space-value`, `-by`, `-removed-p` | `use-draft`, `use-space`, `use-value` |

All are `draft-error`s. The other refusals are those of a write: `space-forbidden`,
`space-approval-required`, `section-schema-error`, `section-check-failed` (its member is who
wrote the value) and `section-check-stale`.

**Who**

- `another-accepts-a-draft`: `own-draft` holds for the opener and for every author in the
  draft's journal, also of what was written over since. An assistant and its person are one:
  the assistant cannot accept what the person wrote. The person may accept what the assistant
  wrote, as a person may accept their own.
- `accepts-what-it-reads`: nobody accepts a draft that changes a section they may not read.
  They are told how many, by `space-forbidden` and by `:hidden` of `draft-changes`.
- Turning down needs `accept` too, but not that all can be read. The same holds for asking for
  changes (`return-draft`): whoever could end a draft may send it back, and nobody else. An
  agent does not send back its own.
- What was asked for is in `space/draft/<n>`, like the note: who may read the draft reads it,
  also who may not read every section. Name no secret there. It stays through the next
  `ready-draft`, so that who looks again sees what they asked for.
- A section in a member's own namespace (`member.<name>/`) is written by that member only. A
  draft that changes one can be accepted by nobody else: leave notes to the space.
- The gate is asked again at the commit. A policy accepted while the checkers ran holds.

**What is accepted**

- The value the draft shows. A merge rule is applied only when the section moved in the space,
  and only when the draft did nothing but add to it (`rule(was, value) = value`). A list from
  which the draft took something out is `draft-behind` then: `union` would bring it back.
- A section a value rests on counts through derived ones: support by `count` is behind when
  `collab/tasks` moved, also before the space derived `count` again.
- A section that was not there when the draft began, and is not there now, has not moved.
- A checker sees the derived sections as the draft shows them.
- With a merge rule that joins, a value is of everybody who wrote in it. One model among them,
  and it is checked.

**One event**

- The changes, the record and the list of drafts are one update. What differs for each section
  is in `:each` of its metadata: `:written-by`, `:support`, `:from`, `:checks`. A reference to
  a section of the same update is `(NAME :SAME)`; `%own-metadata` gives it the number. An
  impasse writes its verdicts the same way now, and no second event for them.
- The directory goes afterwards. When the process dies in between, opening the space removes it.
- `space/draft/<n>` names no section. What was changed is in `space/drafted/<n>`, which nobody
  reads; `draft-record` shows of it what the member may read. Of a draft turned down it has
  the values, but for secrets.

**Secrets**

The journal hides them: after a reopen the draft has `(:secret-ref …)` in place of what was
written, or `[REDACTED]` inside a text. Tried: a changed password inside a value was no change
any more after a reopen, because the hidden old one is equal to the hidden new one; with
another change beside it the reference would have been accepted.

- Each write in a draft has in its metadata the names of what the journal hid (`:redacted`).
  Read back from the journal, such a change is shown as `:lost`, and `accept-draft` and
  `refresh-draft` are `draft-error` until the section is written again or the draft is closed.
- While the draft stays open nothing is lost. A section with a sensitive name, written alone,
  is kept by the journal and is not lost ([S2](SPACE-S2.md), section 10).
- Of a draft begun before 0.38.0 it is not known: after a reopen each change has to be written
  again.
- In the space the accepted value is on the board as it was written. Its journal hides it like
  any value that is written together with others.

**Refreshing**

- It is one update in the draft. What the draft did not change gets the value of the space; the
  base in `space/base` is the new one, with `:values` for what the draft has otherwise.
- It counts as work: `:seen` is another number, a ready draft is open again, and the days of
  the limit start anew. It makes nobody an author.
- `use-value` is a write of the member in the draft, with the gate and the checkers, and makes
  them an author.
- A conflict in a section the member may not read is a `draft-error` with the number.

**Locks.** The space first, then the draft. Checkers and merge rules run with no lock held. Two
who accept at once: one wins, the other gets `draft-not-open`.

---

## 17. As built (#163, 0.40.0)

`src/serve/space-drafts.lisp`. Tests, over HTTP: `tests/space/draft-tool-test.lisp`. Demo, also of
#161 and #162: [demos/drafts](../demos/drafts/README.md).

`list`, `read`, `write`, `remove`, `update`, `history` and `ask` take `draft`, a number. The op
`draft` has `do`:

| `do` | Arguments | Answer |
|---|---|---|
| `open` | `title`, `experts`, `lessons` | the draft: `draft` (its number), `title`, `by`, `state`, and the `experts` and `lessons` that were named (section 22) |
| `list` | `state` | `drafts`: those you may see |
| `show` | `draft` | what it would change: `changes`, `follows`, `hidden`, `moved`, `behind`, `hiddenBehind`, `intended`, `cost`, and `seen`. Of a decided one the record |
| `ready` | `draft`, `note` | the draft |
| `refresh` | `draft`, `choices` | as `show`, and `refused`: what the checkers do not accept as things are now |
| `accept` | `draft`, `seen` | the record |
| `reject` | `draft`, `reason` | the record |
| `return` | `draft`, `reason` | the draft: open again, with `askedFor` |
| `close` | `draft` | `ok` |

```json
{"op": "write", "draft": 3, "key": "plan", "value": "\"Ship S2 too.\""}
{"op": "draft", "do": "refresh", "draft": 3, "choices": {"plan": "draft", "note": {"value": "\"Both.\""}}}
{"op": "draft", "do": "accept", "draft": 3, "seen": "41-131894175053383"}
```

**Who**

- The member is who the token says. Without tokens, and over stdio, nobody accepts, turns down or
  sends back: that is said before anything is looked up.
- A draft is there for who opened it and for whom the policy permits `read` on
  `space/draft/<n>`, without asking. For everybody else each op, and the argument `draft`,
  answers as for a number that never was, decided and closed drafts too, and the gate is asked
  the same questions.
- The section `space/draft` is the list of the open numbers, and a section like others. Who should
  not know that there are drafts gets no `read` on it either: `:resource "space/draft*"`.
- `draft-readable-p` and `(space-drafts space :member m)` are the same question in Lisp.

**What is told**

- `seen` is needed to accept. Since 0.44.0 (#209) it is a text of two numbers, such as
  `41-131894175053383`: the state of the draft, and the state of the space as far as the draft is
  about it (`:seen` and `:space-seen` of `draft-changes`, as in section 19). Before, it was the
  first number alone, and a list that a merge rule joins was accepted as something nobody had
  been shown. It is one value and not two arguments so that a client which sends back what it got
  has both, and none can leave one out. The number alone is refused, and the answer says what to
  send.
- When either is another one the answer says so, and not what it is now: with that one could
  accept without a look.
- A checker can say in its counterexample what it read. It is told to who may read all that the
  checker watches (`checker-readable-p`); the others are told which checker it was. So also on a
  write in the space. A checker that reads something it does not declare is not covered.
- A value with no text as an S-expression is `valueNotShown`, or `wasNotShown`.

**What is done**

- An op that takes no `draft` refuses it. Done in the space instead, it would be the opposite of
  what was asked.
- A draft has no scheduler. Its experts run when it is opened and after each write, before that is
  answered, for at most a minute; then the answer has `"experts": "still at work"`.
- `ask` in a draft is for an expert that was named for it, since 0.46.0 (section 22). Any other is
  refused by `not-in-a-draft`.
- A refresh is all or nothing in its choices: a conflict without a choice is the answer
  (`conflict`, with both values), and nothing is done. For this `refresh-draft` writes what
  `use-value` gives only after every conflict is decided; in 0.38.0 it wrote each at once. A
  choice for a section with no conflict is in `unused`.
- A draft can be the board of another image: `make-remote-blackboard` with `"draft"` among its
  arguments.

**Open questions of section 13**: as recommended. `fork`, `merge` and `discard` stayed beside drafts
until 0.49.0 (#207). Since then a draft is the only way to work aside over the tool, and a call with
the argument `workspace` is refused: done in the space instead, it would be the opposite of what was
asked.

---

## 18. As built (#165, 0.42.0)

`src/space/drafts.lisp` and `accept.lisp`, `src/space/turns.lisp` (the turns of the models and
what they answer), `%draft-cases` in `src/space/learning.lisp`. Tests:
`tests/space/draft-expert-test.lisp` and `draft-lesson-test.lisp`.

```lisp
(space:open-draft s "owner" :title "Ask it here" :experts '("triage") :lessons '(3))
```

```lisp
(permit :id agents-spend :action ask-model :resource "expert/triage" :when (role agent))
```

| | |
|---|---|
| `open-draft` `:experts` | the names of the experts that may ask their model there |
| `open-draft` `:lessons` | the numbers of the lessons in force there only |
| `draft-changes`, `draft-record` | have also `:experts`, `:lessons` and `:cost` `(:turns 2 :input 20 :output 10 :unknown 0)` |
| `(learning-cases space)` | has also `draft/<n>/<i>`, with `:draft` |
| `(case-readable-p space member case)` | who shows a case asks it |
| `(answered-p space expert keys result)` | need the model be asked? |
| `expert-draft-problem` | a generic function, for other kinds of experts: why one cannot run in a draft |

**Who asks a model**

- Naming one needs `ask-model` on `expert/<name>`. With no rule only the owner may. An `ask`
  is put when the draft is opened. Whoever may work in the draft has it asked from then on.
- Kinds `agent` and `reflection` can be named, and any kind that is not one of those that run
  anyhow. An assistant cannot, nor an expert over ACP, by the manifest or by its bundle. When
  the harness is another one later, its turn in the draft is refused.
- A harness that a plugin brings is code of the instance. What it does past the space nothing
  holds, as with a registered function.
- A turn in a draft starts with an empty memory and leaves none: not in the agent, not in a
  chronicle outside the draft, not in the journal of the agent's own steps.

**Asked once**

- Each answer has the hash of what it answers in the metadata of its event (`:answers`), also
  in the space. Event numbers alone were not enough: a question an expert derives gets a later
  number than its accepted answer, and an answer to an older wording was accepted together with
  the new one.
- An answer that came by accepting, or with the sections a draft was given, is not asked for
  again while what it answers is the same. An accepted result nobody gave a hash, a person's,
  counts when all it would answer was accepted with it. A later handoff to the expert asks
  again.
- In the space too: when nothing it answers was written since the answer, an expert is not
  asked. Two writes of a question before it runs are one question.
- A model that gives the same answer to another question: the answer is among the changes
  though the value is the same. Without that the space would ask.
- In a draft an answer rests on its question: when that moved in the space, the draft is
  behind.
- **`refresh-draft` runs the named experts.** They were named to answer in this draft, and an
  answer to a question that is gone is worth nothing. It asks only when what an expert
  answers changed and the space has no answer.

**Lessons**

- For who may `trial` them, as long as nobody has decided them. A lesson for an expert that
  asks a model needs the expert named. One for the assistant is refused.
- They are in `space/learned/<expert>` of the draft with `:draft`, after those of the space.
  A refresh takes the ones of the space again and keeps these, each once. One that was accepted
  in the space is then there as an accepted one, one that was rejected or retired is gone.
- A checker whose verdict rests on a section such a lesson may have changed does not count:
  `accept-draft` is `draft-error`. Accept the lesson first and refresh.

**Cases**

- A section gives a case when an expert of kind `agent` answers there and what it had to work
  from is known: nothing of it was written after the answer, and the journal hides none of it.
  It is kept in `space/drafted/<n>` when the draft is turned down.
- The name of the case tells no section, and the trial of a lesson keeps neither what was
  expected nor what came instead: who reads a lesson may not read the draft.
- Derived sections give none. A wrong conclusion of a rule is corrected with `correct-entry`.

**Cost**

- The receipt of a turn has `:usage`, the sum over all the times the model was asked in it, also
  of a turn that failed. Of the turns of a harness that does not say, the number is in
  `:unknown`.
- It is counted from the journal of the draft, so a reopen and a refresh do not change what was
  spent. When the draft is decided the sum goes to its record. Who may not read all that the models
  were given gets the number of the turns only, since 0.46.0 (section 22).

---

## 19. As built (#164, 0.43.0)

`src/console/drafts.lisp`. Tests: `tests/console/draft-test.lisp`, on the terminal backend and over
ui-wire. Demo with a film: [demos/console-drafts](../demos/console-drafts/README.md).

**The commands**, for a person and for an agent, which gets what the gate gives it as its own member:

| | |
|---|---|
| `show-draft DRAFT` | the page of a draft |
| `compare-drafts DRAFT OTHER` | two side by side, with what is in the space now |
| `accept-draft DRAFT [SEEN]` | accept it as it was in the state `SEEN` |
| `return-draft DRAFT TEXT` | "Ask for changes..." (`space:return-draft`, 0.39.0) |
| `reject-draft DRAFT REASON` | "Turn down..." |
| `refresh-draft DRAFT [KEEP] [TAKE]` | "Bring up to date" |
| `show-drafted DRAFT ENTRY`, `write-drafted DRAFT ENTRY [VALUE]` | an item as it is in the draft, and a change of it there |

**The click is for what was on the screen**

- The state of a page is two numbers, such as `41-131894175053383`: `:seen` of `draft-changes`, and
  `:space-seen`, which is another number when a section of the space changed that the draft
  changes, that its changes rest on, or that what follows is made from. `accept-draft` takes both
  (`:space-seen` is optional there) and is `draft-changed` for another one, asked again at the
  commit. Without the second a list that a merge rule joins was accepted as something nobody had
  seen.
- Since 0.44.0 (#209) `:space-seen` is for the member who asks: it counts the sections they may
  read. Before, it was the number of the last event in any of them, the same for everybody, and
  told a member that something changed which they may not read. Now such a change gives another
  number only when a section they may read comes out otherwise by it. It is a hash and not the
  number of an event, which would tell how many other events there were.
- What a change rests on and the member may not read is `draft-behind` when it moved, with the
  number (`:hidden-behind`); a draft that changes what they may not read is refused by
  `accepts-what-it-reads`. What only follows, from a section they may not read, and comes out the
  same in the space, no longer stops them.
- The button has the state in its arguments and in its key. A click that was on its way while
  something changed is for a button that is gone, or for the old state: nothing is written, and the
  draft is shown as it is now.
- `accept-draft` without a state accepts nothing and shows the draft, whoever asks.

**What is offered**

- Rules (`*draft-rules*`), from the facts of the draft and what the gate says. Accept is there only
  when it would work, as far as that is known before the checkers run: not when the draft is
  behind, expired or changes nothing, when a secret of it is gone, or when it changes what the
  member may not read or not write. Each of these is a sentence, with what to do. Of what they may
  not read a member is told how many items it is.
- One that is `:open` can be accepted too. The page says that its author has not said that it is
  ready. After "Bring up to date" it is always open, and who did that may go on.
- Nothing can be accepted from two drafts side by side: the values are cut there. On the page of a
  draft every new value is whole, and the buttons are below all of it.
- A conflict of a refresh is asked about one item at a time, beside the button. An answer counts for
  the two values that were shown; when one of them changed, it is asked again. Another value than
  the two is entered in the draft.

**Who is told**

- "Needs you" has a draft that is ready, for who may accept it, and one that was sent back, for who
  opened it.
- What a checker said is under "Exact terms" for who may read what it watches
  (`checker-readable-p`), here and for every change in the console.
- An item that came by a draft says who wrote it and who accepted it.
- What the models used in a draft (`:cost`) is on its page, and which suggestions are in force in
  it only. Where experts were named for it, the page says before "Bring up to date" that this may
  ask a model again.

**What the gate is asked**

- Who may accept a draft is asked once, and again when somebody worked in it, its record changed or
  a policy was accepted, and after a minute. The console hears of writes in a draft from the board
  of the draft. For a draft that is on the screen it is asked whenever the space or the draft
  changed. Drawing asks nothing.

**The assistant** is told of the drafts it may see, with the state of those that are ready, and
proposes the commands like any other write. It is stopped before its person is asked: for a draft
that it or its person opened or wrote in, for one that could not be accepted, and for a state it did
not name or that is not the one the draft is in. The person presses Accept themselves.

Opening a draft, saying that it is ready and throwing it away came with #208: section 21.

---

## 20. Which calls come from the draft (#203, 0.43.1)

`%note-intended` in `src/space/drafts.lisp`, `%as-in-base-p` and `%calls-not-made` in
`draft-view.lisp`. Tests: `tests/space/draft-intended-test.lisp`.

An expert looks at what a draft starts from, when it is opened and after a refresh, and makes the
calls that it made in the space. They were told as intended, as if the draft wanted them and they
had not happened. Each is refused and noted in `space/intended` as before. What is told has changed:

| The expert was given | The space has made the same call | `:intended` of `draft-changes` and of the record |
|---|---|---|
| something the draft changed | either way | the call |
| only what is as the draft started from | yes | left out |
| only what is as the draft started from | no, or it failed | the call, with `:as-in-space t` |

- **Left out only when both hold.** The same call alone is not enough: when one of two inputs was
  changed, accepting the draft makes the call once more. The same inputs alone are not enough
  either: another call for them comes from something the expert does not declare. Such a call, and
  one the space has still to make, is marked and not hidden.
- **Left out and not marked**, because there is nothing to decide about it, and every reader of
  `:intended` says that the call has not happened. Who may read `space/intended` finds all of them
  there.
- What an expert was given is what its watchers wait for, a handoff too, and what it has learned. A
  derived section counts as unchanged when its value is the same, or when nothing that it is made
  from was changed: the space may not have derived it yet.
- The same call has the same expert, tool and arguments, in the recorded calls of the space
  ([S5g](SPACE-S5G.md)). That is looked up when the draft is shown, so a call the space makes later
  is left out from then on, and once more when the draft is decided.
- A call somebody makes by hand is always intended, and so is one of an expert that works at an
  impasse. A call at the gate that the space does not record, as of a tool of a peer, can only be
  marked.
- `:seen` counts a call that is left out, as before: something happened in the draft.
- What was intended stays so when the value is put back later, as before.

---

## 21. As built (#208, 0.45.0)

`src/console/draft-work.lisp`. Tests: `tests/console/draft-work-test.lisp`, on the terminal backend
and over ui-wire. Demo: the second half of [demos/console-drafts](../demos/console-drafts/README.md).

| | |
|---|---|
| `open-draft TITLE` | "Open a draft..." on the tab Drafts. Its page opens |
| `ready-draft DRAFT NOTE [SEEN]` | "Say it is ready..." |
| `close-draft DRAFT [SEEN]` | "Throw away...". Without `SEEN` it asks |

In Lisp `ready-draft` and `close-draft` take `:seen`, the `:seen` of `draft-changes`: at another state
they are `draft-changed`, and nothing is done. Who may not work in the draft is refused before that.

**Who may not sees why**

- Rules again (`*draft-rules*`, `:bar` and `:offer`). The tab says why one cannot open a draft: the
  gate does not let them, and who may; or they have as many open as one may have. The page of a draft
  says who may work in it. Where there is no reason there is the button.
- A draft in which nothing changed is not said to be ready, nor one that lost a secret.

**For what was on the screen**

- "Say it is ready..." is for the state the page had when it was pressed. When somebody writes in the
  draft while the sentence is typed, nothing is said, the draft is shown again, and the sentence is in
  what the console says. What moved in the space does not count here: that is for who accepts.
- "Throw away..." asks once. It says which items are lost, how many that one may not read, and how
  many calls were noted. The answer is for that: when more is in the draft by then, it stays, and the
  question is there again with what would be lost now.

**The draft or the space**

- The page of a draft has the items one can change in it. Each opens as it is there, with "This is
  draft 3, not the space".
- The form says which: "Change note in draft 3", "Change note in the space". They are two nodes of the
  tree, `item-form-3` and `item-form`, so what was sent from the one never arrives in the other.
- When the draft is decided or thrown away while its form is open, the form closes and the console
  says that nothing was saved.
- Who has a draft open sees on an item of the space that it is the space, with a button to the item in
  the draft.
- After a change the helpers of the draft work, for at most a minute, as over the tool `space`. "Let
  the helpers work" is for the space, and says so on the page of a draft.

**The assistant** may open a draft of its own, change items in it and say that it is ready, where the
rules let it, which is never more than its person. Each is one command and waits for a yes. It never
accepts the draft, and it does not throw one away: its person does both. Several changes with one yes:
#217.

---

## 22. As built (#206 and #214, 0.46.0)

`src/serve/space-drafts.lisp`, and `%shown-cost` in `src/space/turns.lisp`. Tests, over HTTP:
`tests/space/draft-tool-expert-test.lisp`. Demo: steps 8 and 9 of
[demos/drafts](../demos/drafts/README.md).

```json
{"op": "draft", "do": "open", "title": "Which build next?", "experts": ["advisor"], "lessons": [3]}
{"op": "ask", "draft": 3, "expert": "advisor", "prompt": "Which build next?"}
```

| | |
|---|---|
| `open` | `experts`, the names of those that may ask their model there, and `lessons`, the numbers of those in force there only. Every other `do` refuses both. `stillAtWork` when the experts did not finish within a minute |
| `show`, the record | `experts`, `lessons`, and `cost`: `{"turns": 2, "input": 20, "output": 10, "unknown": 0}` |
| `refresh` | `mayAsk`, the experts it may have asked, also in the answer to a conflict, when nothing was done yet |
| `intended` | `asInSpace` of a call that nothing in the draft led to (section 20) |

**Who names one**

- An expert: whom the policy lets `ask-model` on `expert/<name>`, the member being who the token
  says. Whom it forbids is told one and the same of every name: of an expert that is there, of one
  that is not, of one that asks no model, and without the rule that decided, which can be for one
  expert. So over the tool even an expert that asks nobody is not named without that permission;
  in Lisp naming it does nothing.
- Whom the policy permits, or asks about, is told what is wrong: there is no such expert, it is an
  assistant, it is driven over ACP.
- A lesson: who may `trial` it. Who may not read it either is told of it as of one that never was,
  as for the op `trial`.

**`ask` works in a draft for an expert that was named for it.** It is a write of the question, a run
and a read of the answer, and whoever may work in the draft can do each of these there. To refuse
the three in one did not save a turn. What it costs was decided when the draft was opened.

- The policy is asked for `ask` on the expert as in the space, and for the write and the read. Where
  it would ask a person, the answer is no: nobody is asked in a draft.
- The question and the answer are in the draft, and so are its turns. The space has them when
  the draft is accepted, and asks nobody then.
- The same question again is asked again, as in the space, and is in the cost. An answer that
  came with a draft, or that a draft was given, is given back without a turn; before, `ask` said
  that there was no answer.
- An expert that was not named is refused like one that is not there.
- The answer is a change like any other: who may not write its section does not accept the draft, and
  is told so. Before 0.46.0 the tool said only "the request failed" to that.

**What the cost tells**

- It is for who may read the draft. The number of tokens says how long a text was: who may not read
  all that the turns were given and answered in gets `{"turns": 2, "hidden": true}`. This is so in
  the console too, and after a reopen.
- The number of turns is told to all of them. That something happened in a draft `seen` says too.
- The receipt of a turn has `:sections` for this: the question, what the expert watches, its
  projection, what it learned, and the answer. What a tool of the expert read is not among them. Of
  a harness turn that somebody starts without `:sections` it is not known, and the tokens are for
  nobody.
- The record `space/draft/<n>` is a section one can read as it is, so it has the turns only. The
  tokens are in `space/drafted/<n>`. Of a draft decided before 0.46.0 all of it is in the record.

**In the console** a call with `:as-in-space` is "That has not happened, and it is not because of this
draft."
