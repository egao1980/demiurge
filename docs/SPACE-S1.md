# Space runtime, slice S1 (contract)

Queue item: egao1980/demiurge#44. Design: [SPACES.md](SPACES.md), sections 2 to 4.
This file is the contract of slice S1. The tests in `tests/space/` are the
specification; where this text and a test disagree, the test wins and this text
is a defect to report.

A **space** is a named place where people, agents and experts work on one board.
S1 builds the runtime: the manifest, the board of the space, the gate every
request goes through, and the experts of a space.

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

## 1. Systems

- `demiurge/space`: new ASDF system in `demiurge.asd`, sources in `src/space/`,
  package `demiurge/space`. It does **not** depend on the core `demiurge`.
- The core `demiurge` depends on `demiurge/space`.
- `demiurge/space/tests`: the tests of this slice (`tests/space/`). It carries
  the verdict: `cl-repo test --system demiurge/space`.
- `src/space/package.lisp` is committed with the contract as a stub: the
  `defpackage` and its exports only. The export list is the API of S1. Adding an
  export is allowed; removing or renaming one is not. The package shadows
  `space` (the class is not `cl:space`).

## 2. Manifest

`space.toml` in the space directory. Read with `toml-protocol`, checked with
`schema-protocol`. Every key has a reader. A key of a later slice is read,
checked and kept on the space object; nothing is parsed and dropped.

| Table | Key | Reader | Value | What S1 does with it |
|---|---|---|---|---|
| `[space]` | `name` (required) | `space-name` | string | registry name, journal task |
| | `description` | `space-description` | string or nil | kept, shown in `:space/manifest` |
| `[[member]]` | `name` (required) | `member-name` | string | identity at the gate |
| | `kind` (required) | `member-kind` | `:person :agent :harness :service` | fact `(kind K)` |
| | `roles` | `member-roles` | list of strings | facts `(role R)` |
| | `harness` | `member-harness` | name of a `[[harness]]` | checked, kept (S4) |
| `[[section]]` | `key` (required) | `section-key` | keyword, e.g. `:collab/tasks` | declared section |
| | `schema` | `section-schema` | registered name, default `"any"` | checked on every write |
| | `merge` | `section-merge` | registered name, default `"overwrite"` | applied on every write |
| | `level` | `section-level` | string or nil | shown in `:space/manifest` and the justification ([S5b](SPACE-S5B.md)) |
| | `relation` | `section-relation` | keyword or nil | its entries are facts of it ([S5c](SPACE-S5C.md)) |
| | `fields` | `section-fields` | list of keywords | the arguments of a fact ([S5c](SPACE-S5C.md)) |
| | `checkers` | `section-checkers` | names of `[[checker]]` entries | what a model writes is checked ([S5f](SPACE-S5F.md)) |
| `[[checker]]` | `name` (required) | `checker-name` | string | [S5f](SPACE-S5F.md) |
| | `function` (required) | `checker-function` | registered name | called with the value and the watched sections |
| | `watch` | `checker-watch` | list of keywords | its further arguments |
| `[[expert]]` | `name` (required) | `expert-entry-name` | string | member name of the expert |
| | `kind` (required) | `expert-entry-kind` | keyword | picks the `start-expert` method |
| | `roles` | `expert-entry-roles` | list of strings | roles of the expert as a member |
| | `watch` | `expert-entry-watch` | list of keywords | kind `function`: its arguments ([S5a](SPACE-S5A.md)); kind `rules`: its facts ([S5c](SPACE-S5C.md)); else kept (S5) |
| | `function` | `expert-entry-function` | registered name | kind `function` ([S5a](SPACE-S5A.md)) |
| | `section` | `expert-entry-section` | key of a `[[section]]` | kind `function`: the section it derives ([S5a](SPACE-S5A.md)) |
| | `rules` | `expert-entry-rules` | path relative to the space directory | kind `rules`: its rules file ([S5c](SPACE-S5C.md)) |
| | `sections` | `expert-entry-sections` | keys of `[[section]]`s | kind `rules`: the sections it derives ([S5c](SPACE-S5C.md)) |
| | `bundle` | `expert-entry-bundle` | string `"name@version"` | kind `agent`: the name finds the expert-domain |
| | `on-handoff` | `expert-entry-on-handoff` | boolean | it runs only on a handoff ([S5d](SPACE-S5D.md)) |
| | `on-impasse` | `expert-entry-on-impasse` | boolean | it runs only at an impasse ([S5e](SPACE-S5E.md)) |
| | `harness` | `expert-entry-harness` | name of a `[[harness]]` | checked, kept (S4) |
| `[[harness]]` | `name` (required) | `harness-entry-name` | string | kept (S4) |
| | `kind` (required) | `harness-entry-kind` | keyword | kept (S4) |
| | `command` | `harness-entry-command` | list of strings | kept (S4); nothing is started |
| `[[tool]]` | `catalogue` (required) | `tool-entry-catalogue` | string | first segment of a tool name |
| | `grants` | `tool-entry-grants` | list of operation names, `:all` when the key is absent | the `(granted)` fact |
| `[[app]]` | `name` (required) | `app-entry-name` | string | kept (S6) |
| | `program` (required) | `app-entry-program` | string | kept; [SPACE-S6.md](SPACE-S6.md) runs it |
| `[policy]` | `rules` | `space-policy-rules` | path relative to the space directory | operator layer |

Space readers: `space-name space-description space-directory space-members
space-sections space-checkers space-experts space-harnesses space-tools space-apps
space-policy-rules space-policy space-accepted-policies space-open-p
space-anonymous-p space-board space-running-experts`. Lists keep manifest order.

- `(find-member space name)` → member or nil. An `[[expert]]` is also a member,
  of kind `:expert`, with the roles of its `roles` key. `space-members` lists
  only the `[[member]]` entries.
- `(find-section space key)` → section or nil. `key` is a keyword or a string.

Checks (each failure is a `space-manifest-error` with the path of the manifest):
required keys present and of the right type; member kind is one of the four;
`roles` is a list of strings; member and expert names are unique together; a
`harness` reference names a `[[harness]]` entry; a schema name and a merge rule
name are registered; a section key is not in the `space/` namespace, except the
control sections ([S5d](SPACE-S5D.md)); the
operator rules file exists and has a default (section 5); `[space] name` is
present; the directory has a `space.toml`.

An unknown key or table signals `unknown-space-manifest-key` (name, section,
valid keys) with a `continue` restart that drops the key. For a top-level table
the section is nil.

Schemas and merge rules are named and registered:

- `(register-section-schema name type)`: `type` is a `schema-protocol` type.
  Built in: `"any"`, `"string"`, `"markdown"` (a string).
- `(register-merge-rule name function)`: `function` takes the old value (nil
  when there is none) and the new one and returns the value to store. Built in:
  `"overwrite"`, `"union"` (old elements, then the new ones not there, `equal`).

## 3. Spaces

- `(load-space path)` → space. `path` is the space directory or the manifest
  file. Reads and checks the manifest, registers the space under its name.
  Writes nothing. A space of that name loaded earlier is replaced (closed first
  if open).
- `(find-space name)` → space or nil. `(list-spaces)` → the registered spaces.
- `(open-space space-or-name)` → the space, open. On a new board, in this
  order: the experts are started in manifest order, the sections and the
  workspaces of the journal are replayed, the journal is enabled, `:space/manifest` is written. Experts
  come first because a knowledge source registered on a board that already
  holds its sections is activated at once, and opening must not run an expert
  again. So every open appends one `:space/manifest` write to the journal.
  Opening an open space does nothing. An unknown name signals `unknown-space`.
  If an expert fails to start, the space is left closed and the condition goes
  on.
- `(close-space space)` → the space, closed. Stops each running expert once,
  releases the journal file. Closing a closed space does nothing.
- `(run-space space &key timeout)` → the space. Runs the agenda of the board
  until nothing is left. S1 has no background scheduler.
- `(space-changes space &key after)` → what changed on the board after the journal
  event `after`, oldest first (0.31.0); nil when the space is closed or keeps no
  journal. It is safe while another thread closes the space. No gate decides here:
  who shows it to a member leaves out what the member may not read.
- `(space-board space)` → the board, nil when closed. `(board-space board)` →
  the space that owns the board, or nil.
- `(make-anonymous-space &key board)` → an open space with no directory, no
  journal of its own and no registry entry, on `board` or a new board. One
  member `"owner"` with role `"owner"`. Every section counts as declared and
  every tool as granted, so the owner may do everything. `space-anonymous-p` is
  true.

### The board

One board per space, owned by the instance, journaled with `blackboard-journal`
on a SQL task journal (`task-backend-sql`, SQLite) in a file in the space
directory. Sections and their authors survive close and open, and a fresh
`load-space` of the same directory.

Opening replays **sections** and the workspaces, not activations: an expert does
not run again for a section that was already there. However a section was
written (`write-section`, an `update-sections` of several, the commit of
`merge-workspace`), it is there, and so it is from a journal with a
`snapshot-blackboard` step or compacted by one. This is
`blackboard-journal:replay-blackboard` with `:agenda nil` (0.6.0).

The board of a closed space refuses every write with `space-not-open`, also
when the space is open again: nothing journals that board any more.

Section keys are keywords with a namespace before the first `/`:

| Namespace | Who writes |
|---|---|
| `space/` | the instance only (`:space/manifest`); declared control sections: who the policy permits ([S5d](SPACE-S5D.md)) |
| a declared key (`:plan`, `:collab/tasks`) | who the policy permits |
| `member.<name>/` | that member, undeclared keys allowed |
| `expert.<name>/` | that expert, undeclared keys allowed |

`:space/manifest` is a plist with `:name :description :members :experts
:sections :levels :relations :checkers :derived` (names as strings, sections as lowercase key names,
manifest order). Every member reads it, and gets it **without the sections it may
not read** (since 0.12.1, #84):

- Those names are left out of `:sections`, `:levels`, `:relations`, `:checkers`, `:derived` and the `:from`
  of a derived section. A section the policy asks about is left out too.
- An expert all of whose derived sections are left out is not in `:experts` either.
- Who may read every section gets all of it. The names of the members, of the
  other experts and the description are for everybody.
- `space-read` gives that version. The board itself has the whole one, for code
  of the instance that reads it with `read-section`.
  `(manifest-for-member space member manifest)` makes the one from the other.

- `(space-read space member key &key default)` → the value. Goes through the gate.
- `(space-write space member key value &key support seen)` → the stored value. Goes through the
  gate, applies the merge rule of the section, checks the schema on the merged
  value, writes, records the author. A value that fails the schema signals
  `section-schema-error` (key, value, schema name) and nothing is written. `seen` (0.33.0) is
  the version the member saw, from `(section-version space key)`: a section that changed since
  signals `section-stale` and is not written.
- `(section-author space key)` → name of the member who wrote or removed the
  section last, or nil. Where the entry came from and what it rests on:
  `entry-justification`, [S5b](SPACE-S5B.md).

`member` is a member object or a name. `key` is a keyword or a string. A closed
space signals `space-not-open`.

### Writes made straight on the board

On the board of a named space every section write and removal goes through the
same gate, whoever makes it: `blackboard-protocol:write-section`,
`remove-section`, `update-sections`, the commit of `merge-workspace`, on the
board or on one of its workspaces. The space installs a section-write
interceptor (`blackboard-protocol` 0.6.0) when it opens. An anonymous space has
none: its board is as open as a bare board.

The write is decided for the member the writing thread acts as:

```lisp
(with-space-member (space member) &body body)      ; BODY acts as MEMBER in SPACE
(call-with-space-member space member function)     ; the same, as a function
(space-acting-member space)                        ; => the member's name, or nil

(space:with-space-member (s "claude-win")
  (bb:write-section (space:space-board s) :collab/tasks '("review")))
```

- The decision is `(space-request space member :write key)`, for a removal
  too. A refusal is `space-forbidden`, an ask is `space-approval-required` with
  `approve`, and nothing of the update is written. One `update-sections` is
  refused as a whole.
- A thread that acts as no member writes as a member with no role: refused.
- A value for a declared section is checked against its schema
  (`section-schema-error`). The merge rule is **not** applied: the interceptor
  sees a write and cannot change it, so a raw write stores what it is given
  (or what the `:merge-fn` of `write-section` makes of it). The merge rule of
  the manifest is `space-write`'s.
- The member is recorded as the author, in the journal event of the write.
- The instance's own writes pass: `:space/manifest` and the replay on open.
  `space-write` asks once, itself: its board write is not a second question.
- The binding is the thread's, and is per space. A knowledge source runs on a
  worker thread and does not see a binding made around `run-space`: bind
  inside it.
- The interceptor runs with the board's lock held. A handler of
  `space-approval-required` for a raw write must not touch the board.

An expert acts through `(call-with-space-expert space expert-name function)`,
which a `start-expert` method calls on the worker thread (the core does, for
kind `:agent`). An expert is a member: what its knowledge source writes is asked
at the gate like any member's write, schema-checked, and the expert is its
author. So the operator rules must permit the sections an expert writes
(`:result` for an agent expert), its own `expert.<name>/` namespace included; an
ask is refused, since nobody on a worker thread answers it. A write refused while
the agenda runs ends that activation and is not written; `run-space` goes on, and
the refusal with its explanation is in `blackboard-protocol:blackboard-errors` of
the board.

## 4. The gate

```lisp
(space-request space member action resource &key arguments) ; => policy-protocol decision
```

The one function that decides. It returns the decision and signals nothing.

- `member`: member object or name. A name the manifest does not know is a
  member with no role.
- `action`: keyword or string. S1 knows `read`, `write` (resource: a section
  key) and `call` (resource: a tool name `"<catalogue>/<operation>"`). Other
  actions are passed to the policy as they are.
- The policy sees action and resource as lowercase strings.
- `arguments` is accepted. No S1 rule looks at it.

`(require-space-permission space member action resource &key arguments)` is the
enforcing form: permit returns the decision; forbid signals `space-forbidden`;
ask signals `space-approval-required` with an `approve` restart. `space-read`,
`space-write` and the gate on raw board writes use it. The tools of an expert
are decided with `space-request` when they are offered (section 7), not again
when they are called.

`(accept-policy space policy)` → the space. Adds `policy` as the innermost layer.
`space-accepted-policies` lists them, oldest first.

## 5. Policy: facts and layers

Rules go through `policy-protocol` (rule `rules-and-logic`). There is no
hand-written rule table and no precedence code in the space runtime: the space
builds facts and asks the layered policy.

Facts in the request context:

| Fact | When |
|---|---|
| `(member N)` | always |
| `(kind K)` | always: `person agent harness service expert`, `unknown` for a name not in the manifest |
| `(role R)` | one per role |
| `(has-role)` | the member has at least one role |
| `(section)` | read, write |
| `(namespace NS)` | read, write, when the key has a namespace |
| `(declared)` | the section is declared (always, in an anonymous space) |
| `(derived)` | the section is derived and the requester is not the expert that derives it ([S5a](SPACE-S5A.md)) |
| `(control)` | the section is a declared control section ([S5d](SPACE-S5D.md)) |
| `(own-namespace)` | the key is in `member.<name>/` or `expert.<name>/` of the requester |
| `(tool)` | call |
| `(granted)` | a `[[tool]]` entry names the catalogue and grants the operation (always, in an anonymous space) |
| `(drafts-full)` | open on `space/draft` ([DRAFTS.md](DRAFTS.md)) |
| `(draft-expired)`, `(own-draft)`, `(unreadable-changes)` | accept on `space/draft/<n>`: the requester, or who is one with it (an assistant and its person), opened the draft or wrote in it; it changes sections the requester may not read |

Layers, outer first. An inner layer only tightens.

1. **`instance`**: the envelope. Rules, by id:
   - `manifest-readable`: permit read of `space/manifest`.
   - `owner`: permit when `(role owner)`.
   - `member-with-role`: permit when `(has-role)`.
   - `instance-namespace`: forbid a write when `(namespace space)`.
   - `undeclared-section`: forbid a write to an undeclared section outside the
     requester's own namespace.
   - `tool-not-granted`: forbid a call when not `(granted)`.
   - default `no-role`: forbid.
   The forbids hold for the owner too.
2. **`operator`**: who gets what. The policy file of `[policy] rules`, loaded
   with `policy-protocol:load-policy` (sexp, JSON or TOML). It must have a
   default, so it fails closed; a file without one is a `space-manifest-error`.
   The layer is named `operator` whatever the file calls its policy.
   With no `[policy]` table the built-in operator policy applies: `owner`
   (permit when `(role owner)`), `manifest-readable`, default `no-operator-rule`
   (forbid). So a space with no rules is the owner's, and a member with a role
   and no rule gets nothing but the manifest, without sections.
3. **accepted policies**, in the order accepted, each under its own name.

`(space-policy space)` is the layered policy; its first two layers are named
`"instance"` and `"operator"`.

Fail closed: a member with no role reads `:space/manifest`, without sections, and
nothing else. In
a named space a member with no role and no grant gets no tools.

## 6. Conditions and restarts

| Condition | Parent | Readers | Restarts |
|---|---|---|---|
| `space-error` | `error` | `space-error-space` | |
| `space-manifest-error` | `space-error` | `space-manifest-error-path` | |
| `unknown-space-manifest-key` | `space-manifest-error` | `-name -section -valid-keys` | `continue`: drop the key |
| `unknown-space` | `space-error` | `unknown-space-name` | |
| `space-not-open` | `space-error` | | |
| `unknown-expert-kind` | `space-error` | `-kind -expert` | `skip-expert`: open without it |
| `space-forbidden` | `space-error` | `-member -action -resource -decision -explanation` | |
| `space-approval-required` | `space-forbidden` | the same | `approve`: go on; returns the ask decision |
| `section-schema-error` | `space-error` | `-key -value -schema`, `-reason` for a control section ([S5d](SPACE-S5D.md)) | |
| `section-check-failed`, `section-check-stale` | `space-error` | [S5f](SPACE-S5F.md) | `revise`, `abandon` |
| `section-check-required` | `space-error` | [S5f](SPACE-S5F.md) | |
| `impasse-error`, `impasse-not-open`, `impasse-attempt-repeated` | `space-error` | [S5e](SPACE-S5E.md) | |

`space-forbidden-member` is the name, action and resource are the lowercase
strings the policy saw, `-explanation` is the `policy-protocol:policy-explain`
text of the decision. The report contains it, so it names the deciding rule.

Approvals as board sections are S2. In S1 an ask at an enforcing entry point
signals `space-approval-required`; a handler in the same process invokes
`approve` to let it through. Nobody answering means denied: it is an error like
any refusal.

## 7. Experts

```lisp
(defgeneric start-expert (space expert kind))
(defgeneric stop-expert (space expert kind))
```

`expert` is the `space-expert` entry, `kind` its kind keyword, for `eql`
methods. `open-space` calls `start-expert` for each entry in manifest order;
`close-space` calls `stop-expert` once for each started one.
`space-running-experts` lists their names. A kind with no method signals
`unknown-expert-kind`, with the `skip-expert` restart.

The core supplies kind `:agent`: it finds the registered expert-domain named by
`bundle` (the part before `@`; the entry name when there is no bundle) and
registers its knowledge sources on the board of the space. A domain that is not
registered signals `demiurge:unknown-expert` and the space stays closed; after
its `skip` restart the space opens without the expert, which is not listed in
`space-running-experts`. A start that fails midway takes back what it
registered. The version after `@` is kept and not checked.

A knowledge source of the expert runs as that expert: its activations are
bound with `call-with-space-expert` on the worker thread. This also holds for a
knowledge source that wraps another under a name of its own (the versioned
wrapper of `demiurge/improve`): the wrapped one gets the tools of the expert.

Tools of an expert in a named space: the expert is a member, and it is offered
only the tools for which `(space-request space expert :call tool)` is permit.
So a role, an operator rule and a `[[tool]]` grant are all needed. No role, or
no `[[tool]]` entry, means no tools.

`run-expert` on a bare domain runs in an anonymous one-member space: the board
of the run answers `board-space` with an anonymous space, and a board passed
with `:board` is kept. Nothing changes for existing callers, tests or demos.

`tool-grants` of an expert.toml knowledge source restrict (today they are
checked and then ignored): with the key, the knowledge source is offered only
the tools its grants name; a grant matches a tool name, a capability name or an
operation name, as the existing check of declared names does; case does not
count. Without the key it keeps the catalogue of its expert, as before. An
empty list, `tool-grants = []`, means no tools. A grant that names nothing
declared is still `demiurge:invalid-expert`.

No role grants configured no longer means the full catalogue **in a named
space**. The corporate profile (`src/profile-corporate.lisp`,
`catalogue-for-request`) is not moved, renamed or restructured (issue #51).

## 8. Locked decisions

1. `demiurge/space` is its own system; the core depends on it, not the reverse.
   The space knows experts only through `start-expert` / `stop-expert`.
2. `space-request` is the one gate and returns the decision. Layered
   `policy-protocol` policy: instance, operator, accepted; inner layers only
   tighten; fail closed. Enforcing entry points signal `space-forbidden` with
   the `policy-explain` text. An ask is a refusal with an `approve` restart.
3. Rules go through `policy-protocol` / `logic-protocol`. Agents are members
   from the start.
4. Public interface only, in tests too. What another system lacks is listed as
   a need on that system, not worked around.
5. Raw board writes are gated through the section-write interceptor of
   `blackboard-protocol` 0.6.0, for the member the thread acts as; no member
   is a member with no role.
6. Tool grants restrict: `[[tool]] grants` and expert.toml `tool-grants`.
7. The corporate profile stays as it is. S2, S4 and S5 are not started; their
   manifest keys are read, checked and kept.
8. Errors are conditions with restarts. Manifest: TOML, checked with
   `schema-protocol`.

## 9. Not in S1

Done since, in [S2](SPACE-S2.md): members on a wire, approvals as sections, the
gate at each tool call of an expert, ask on a tool call.

- Stale writes (`section-stale`, versions): needs a version on each section (#80).
- `three-way` merge: needs `diff-protocol` and a base version.
- A lock against two processes opening one journal: #82.
- The merge rule on raw writes: the interceptor cannot change a value.
- Provenance past the author, origin and support of [S5b](SPACE-S5B.md)
  (request id, tool, arguments, hash): a tool call has it, [S5g](SPACE-S5G.md).
- Rules over `arguments`, permission resources of tools: no S1 rule needs them.
- "On whose behalf a harness acts" fact: S4.
- Finding a space in `<data-dir>/spaces/<name>/` by name: `open-space` takes a
  loaded space or its name; #82.
- A sexp manifest: TOML is enough for S1.
- Restoring the agenda on open: only sections and workspaces are replayed.
- Persisting accepted policies: they live as long as the space object.
- Starting harnesses: S4. Impasses: [S5e](SPACE-S5E.md). Running apps: S6.
- Checking the bundle version: kept, not compared.
- A background scheduler: `run-space` drains the agenda.
- Operator rules as a raw Datalog `.dl` file: see Departures.

## 10. Departures from SPACES.md

- The operator rules file is a `policy-protocol` policy (sexp, JSON, TOML), not
  a `.dl` file: the layering, the explanation and the fail-closed default are
  the policy's, and a Datalog file would need precedence code of our own.
- The operator layer must have a default: inner layers only tighten, so the
  instance layer is an envelope and the operator layer is where "who gets what"
  is decided. Without a default a missing rule would fall through to the
  envelope's permit.
- An `[[expert]]` has a `roles` key and is a member of kind `:expert`: the gate
  needs an identity and roles for it, and agents are members from the start.
- `[[tool]] catalogue` is matched against the first segment of the tool name
  (`lisp-dev/lookup-symbol`), and `grants` are operation names: that is what a
  tool name carries today.
- A member has an own namespace too (`member.<name>/`), not only an expert.
- One `approve` restart instead of approval sections; not approving is denying.
- An anonymous space treats every section as declared and every tool as
  granted, so a bare domain behaves as before. Its board has no gate on raw
  writes.
- The merge rule of a section applies to `space-write` only, not to a raw
  board write.
