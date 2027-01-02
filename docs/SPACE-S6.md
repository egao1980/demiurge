# The console, slice S6

Queue item: egao1980/demiurge#49. Design: [SPACES.md](SPACES.md), sections 7
and 11. Since demiurge 0.17.0. Systems `demiurge/console` and
`demiurge/console/terminal`, and since 0.24.0 `demiurge/console/wire`
([Over the wire](#over-the-wire), egao1980/demiurge#105).

The console is the first app: a `ui-protocol` program whose model is a
projection of the sections of a space. A person works in it, and an agent is one
more participant of the same run.

```lisp
(demiurge/console/terminal:run-terminal-console space "owner")      ; this terminal; Ctrl+c ends it
(demiurge/console/web:run-web-console space "owner")                ; the browser of this machine
(demiurge/console/window:run-window-console space "owner")          ; a window of its own
(demiurge/console:run-console space "owner" :backend backend)       ; any ui-protocol backend
```

Demo with its film: [demos/console](../demos/console/README.md).

## What it shows

It shows what the **member** of the console may read, and nothing else. An entry
that rests on one the member may not read says so, without the name.

Since 0.31.0 the screen is written for people: [CONSOLE-PEOPLE.md](CONSOLE-PEOPLE.md)
has the parts, the words, the forms and the rules. The commands below keep their names.

| Tab | |
|---|---|
| Home | what needs this member (requests, suggestions, what is stuck, refused changes), each with its one or two actions; the latest of what happened; every item with what it says and where it comes from. A declared section with no value is there: "nothing yet" |
| Suggestions | the lessons with their trials, and Try it, Put in force, Turn down and Withdraw. Only with a section `space/lesson` that the member may read ([S11](SPACE-S11.md#in-the-console)) |
| Helpers | the experts: what waits, the last choice, what is stuck, the control sections |
| People | the members, and whose view is connected to this console |
| History | all of what happened, with the time |

Where an item comes from is said in words: "written by owner", "worked out by
slowest-step", "from the rules of budget", "concluded by claude, not checked",
with "out of date" first when what it rests on changed. "Exact terms" shows the
origin, author, level and state as the program has them, and values as Lisp. The
right side has the item that was clicked, with the actions the gate would allow,
or an explanation. Values are shown by the fields of their section.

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
| `write-entry entry [value]` | without a value the form of the item opens |
| `conclude-entry entry support value` | writes, and names the entries it rests on, with spaces between them |
| `reject-entry entry [reason] [expect]` | below; without a reason the form opens |
| `approve-request id`, `deny-request id [note]` | |
| `run-experts` | `run-space`. Not available while the scheduler of the board runs |
| `show-lesson id`, `try-lesson id` | the lesson; its trial |
| `accept-lesson id`, `reject-lesson id reason`, `retire-lesson id reason` | |
| `ask-assistant text`, `do-proposal number`, `cancel-proposal number`, `correct-answer number [reason] [expect]`, `suggest-prompt number` | the [assistant](ASSISTANT.md); for persons only |

Rejecting an entry and answering a request are for a person. "How" and "why" are MYCIN's questions. They are
answered from the justifications on the board; no model is asked.

A value is text for a section with the schema `string` or `markdown`, and one
S-expression for any other. It is read as data, never evaluated.

## Entries are objects

An entry, an expert and a request on the screen can be the argument of a
command. Run `how-entry` from the palette with nothing chosen: the command waits, and the next click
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
  name `user`. Over the wire this is done for you, below.
- **Everybody who looks at the run sees what its member may read.** So
  `run-console` lets no agent in (`:agent-access :none`) until you say `:read`,
  `:act` or a policy.
- An agent runs `(ui-run-command "write-entry \"cause\" \"...\"")`. It is told
  `:ran` when the command was started. What the space said is in the line at the
  line under the commands, `("main" "notice")`, and a write the policy asks about
  waits on Home, under Needs you.

## The `[[app]]` entry

```toml
[[app]]
name = "console"              # what it is called here
program = "demiurge/console"  # what it runs
```

```lisp
(demiurge/console:run-app space "console" "owner" :backend backend)
(demiurge/console/terminal:run-terminal-app space "console" "owner")
```

- `program` is a name somebody registered, as the functions of experts and checkers
  are: `(space:register-app-program NAME FUNCTION)`. FUNCTION gets the open space and
  the name of a member, and returns a `ui-protocol` program that shows what this
  member may read, and a function to call when it is shown no more, or NIL.
  `demiurge/console` registers itself when it is loaded. Nothing is loaded because a
  manifest names it.
- `space:make-app` makes the program. No such entry is `unknown-app`, a program nobody
  registered is `unknown-app-program`.

## Over the wire

`demiurge/console/wire` serves the apps of a space to terminals, pages and agents on
other machines, over [ui-wire](https://github.com/egao1980/ui-wire) on a WebSocket.

```lisp
(asdf:load-system "demiurge/console/wire")
(defvar *apps* (demiurge/console/wire:make-app-wire :port 8081))
(demiurge/serve:serve-spaces space :port 8080 :tokens '(("<token 1>" . "owner")) :wires (list *apps*))
(demiurge/console/wire:app-url *apps* space "owner")
;; => "ws://127.0.0.1:8081/apps/incident/console/owner"
```

A second terminal, in another Lisp (systems `demiurge/console`, `ui-backend-tui/wire`,
`ui-wire/ws`, `tui-backend-tty`, and the backends for JSON and crypto). It opens no space.
It loads `demiurge/console` because the messages of the buttons name its commands: without
that system the terminal stays empty, without an error (egao1980/ui-wire#50). For another
app load the system of its program. Ctrl+q leaves, the run goes on:

```lisp
(ui-backend-tui/wire:run-ui-tui-view
 (ui-backend-tui/wire:make-ui-tui-view
  (ui-wire:make-wire-view :class :text :reports t :token "<token 1>")
  (ui-wire.ws:wire-dial "ws://127.0.0.1:8081/apps/incident/console/owner")
  :backend (ui-backend-tui:make-ui-tui-backend :terminal (tui-backend-tty:make-tty-backend))))
```

Demo with its film: [demos/console-wire](../demos/console-wire/README.md).

With `:web t` the same address in a browser is a page, behind a sign-in:
[CONSOLE-WEB.md](CONSOLE-WEB.md).

### Who is let in

- **The address names a member, the token proves it.** A view says its token in its
  hello: a token of `serve-spaces` that is this member's, or the credential of a
  pairing. Anything else a view says about itself is not looked at.
- **No token, no access**, on loopback too. Without `:tokens` MCP has the member
  `local`; an app has nobody but who is paired.
- A view has the principal `(:person NAME)` or `(:agent NAME)`, by the kind of the
  member. A member called `user` is not let in: that is the name of the display's own
  person.
- **One run for each member and app.** All views of a member share it, with its tab and
  its open entry. No view of another member is ever on it, so nobody is sent what
  their member may not read.
- **Agents are kept out** until `:agent-access` says `:read`, `:act` or a policy. Then
  an agent has a run of its own. It types its commands into the palette
  (`write-entry "cause" "..."`), since no form opens for an agent. What is for a
  person stays so.
- Who is not let in is told the same, whether the token is wrong, the member has no
  access, or there is no such member, app or space.
- An `[[expert]]` works inside the instance. It is no `[[member]]`, so it is not let in.

### Pairing

```lisp
(demiurge/console/wire:pair-member *apps* space "ada")
;; => "K7QX-2M9D", the time it dies, and the address to dial
(ui-wire:make-wire-view :class :text :reports t :pairing "K7QX-2M9D")   ; at the other end
(demiurge/console/wire:unpair-member *apps* space "ada")                ; => how many it ended
```

The code works once, for 120 seconds. The view is given a credential of its own, which
ends after thirty days, with `unpair-member`, or with the service. Views with a token of
`serve-spaces` are not touched by `unpair-member`.

### The server

- It has a port of its own, `:port` (0, a free one), at the addresses of `serve-spaces`:
  the server of `/mcp` takes no upgrade to a WebSocket.
- **It speaks cleartext.** With an address that is not loopback `apps-in-clear` is
  signalled before anything is bound. The restart `continue` serves all the same, for a
  network you trust or a proxy with TLS in front. Name the proxy in `:hosts`.
- A request that names another host, or that comes from a page of another origin, gets
  a 403. `:origins` lets pages in.
- A view whose link dropped may come back for `:away-timeout` seconds (600).
- Closing the window (`:close`) ends the run of this member. The next view gets a new
  one. An error of the program costs the message it came from.
- `stop-serving-spaces` ends the apps too.
- Another wire is a class with methods on `serve:start-space-wire` and
  `serve:stop-space-wire`.

## Rejecting a conclusion

- An entry that somebody wrote leaves the board, under the gate. What rested on
  it is stale.
- An entry that an expert derives or computes follows from its inputs, so it
  stays.
- With a section `rejections` in the manifest the case is appended to it, in the
  same update: `:entry :event :value :author :origin :from :support :reason :by`, and
  what [S11](SPACE-S11.md) adds to it.
  Without it a derived entry cannot be rejected (`cannot-reject`).

The rules and skills proposed from these cases, and their trial by
`demiurge/improve`, are [S11](SPACE-S11.md).

`expect` says what should be there: `(:is value)`, `(:not value)`, `(:has entry)`,
`(:lacks entry)`, or a list of them. With it an entry that is missing can be corrected too.
Left out, it means "not this".

`demiurge/console` loads `demiurge/improve` for the trials, also in the Lisp of a remote
terminal.

## Conditions

`console-error`, and below it `not-a-member` (restart `use-value`: another name),
`cannot-reject` and `unreadable-value`. Of the wire: `apps-in-clear`, a `serve-error`
(restart `continue`).

## Not here

- The queue: no catalogue of its operations exists yet. The records of `collab`
  are shown as the entries they are.
- Opening a space by its name from the command line: #82.
- Working an impasse: #101 has the operations. Typed questions as forms: #79.
- Refusing a stale write: #80.
- The notice of a closed space comes with the next command, not by itself.
