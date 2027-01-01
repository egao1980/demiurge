# The console, slice S6

Queue item: egao1980/demiurge#49. Design: [SPACES.md](SPACES.md), sections 7
and 11. Since demiurge 0.17.0. Systems `demiurge/console` and
`demiurge/console/terminal`.

The console is the first app: a `ui-protocol` program whose model is a
projection of the sections of a space. A person works in it, and an agent is one
more participant of the same run.

```lisp
(demiurge/console/terminal:run-terminal-console space "owner")      ; this terminal; Ctrl+c ends it
(demiurge/console:run-console space "owner" :backend backend)       ; any ui-protocol backend
```

Demo with its film: [demos/console](../demos/console/README.md).

## What it shows

It shows what the **member** of the console may read, and nothing else. An entry
that rests on one the member may not read says so, without the name.

| Tab | |
|---|---|
| Board | every entry: origin, author, value, and whether it is an assumption, stale or has a proposal. A declared section with no value is there, empty |
| Control | what waits, the last choice, the experts, the open impasses, the control sections |
| Requests | the open approvals, with Approve and Deny |
| Members | the members, and whose view is connected to this console |

The four origins look different, without colour too: `● entered`, `ƒ computed`,
`∴ derived`, `? asserted`. The right side has the entry that was clicked, or an
explanation. Records, such as the tasks of `collab`, are shown by their fields.

A change on the board or in a workspace, by anybody, is one message to the run.
The space is then read again on another thread, one reading at a time. So many
writes in a row are a few readings.

## Commands

Declared once with `command-protocol`: they are the buttons, the palette
(Ctrl+k), the forms, and what an agent runs.

| Command | |
|---|---|
| `show-entry entry` | the entry |
| `how-entry entry` | how it was concluded: origin, rules and facts, checkers, what it was made from and its support, down to what was entered |
| `why-entry entry` | what it is for: a goal, an impasse about it, the experts that watch it, what rests on it |
| `why-ran expert` | why the control board chose the expert |
| `write-entry entry value` | |
| `conclude-entry entry support value` | writes, and names the entries it rests on, with spaces between them |
| `reject-entry entry reason` | below |
| `approve-request id`, `deny-request id [note]` | |
| `run-experts` | `run-space`. Not available while the scheduler of the board runs |

The last four are for a person. "How" and "why" are MYCIN's questions. They are
answered from the justifications on the board; no model is asked.

A value is text for a section with the schema `string` or `markdown`, and one
S-expression for any other. It is read as data, never evaluated.

## Entries are objects

An entry, an expert and a request on the screen can be the argument of a
command. Press "How?" with nothing chosen: the command waits, and the next click
on an entry fills it in. The names of entries in an explanation are the same
objects. A click that completes an invocation goes through the gate of
`ui-protocol/commands`, like a form or a line of the palette.

An argument says what fits it in its declaration:
`:annotations (:console (:presents :entry))`, or `:expert`, `:approval`. This is
a small part of what `command-protocol` has planned as K4 and uses only what it
exports.

## Who acts

The gate of the space decides every write and answer, for the member the event
comes from:

| Principal of the event | Member |
|---|---|
| the display's own person, `(:person "user")` | the member of the console |
| another view with `(:person NAME)` | `NAME`, when it is a member of kind `person` |
| an agent, `(:agent NAME)` | `NAME`, when it is a member of another kind |
| anybody else | none: refused, `:not-a-member` |

- The host gives a view its principal when it attaches it. Do not give one the
  name `user`.
- **Everybody who looks at the run sees what its member may read.** So
  `run-console` lets no agent in (`:agent-access :none`) until you say `:read`,
  `:act` or a policy.
- An agent runs `(ui-run-command "write-entry \"cause\" \"...\"")`. It is told
  `:ran` when the command was started. What the space said is in the line at the
  foot of the window, `("main" "notice")`, and a write the policy asks about
  waits under Requests.

## Rejecting a conclusion

- An entry that somebody wrote leaves the board, under the gate. What rested on
  it is stale.
- An entry that an expert derives or computes follows from its inputs, so it
  stays.
- With a section `rejections` in the manifest the case is appended to it, in the
  same update: `:entry :event :value :author :origin :from :support :reason :by`.
  Without it a derived entry cannot be rejected (`cannot-reject`).

What is left for S11 (#56): an eval case and a proposed rule change made from
these cases, and their trial by `demiurge/improve`.

## Conditions

`console-error`, and below it `not-a-member` (restart `use-value`: another name),
`cannot-reject` and `unreadable-value`.

## Not here

- The queue: no catalogue of its operations exists yet. The records of `collab`
  are shown as the entries they are.
- Opening the console from `[[app]]` or from the command line: #82.
- A second terminal or a page over `ui-wire`: the program needs nothing for it,
  the instance does not serve it yet.
- Working an impasse: #101 has the operations. Typed questions as forms: #79.
- Refusing a stale write: #80.
- The notice of a closed space comes with the next command, not by itself.
