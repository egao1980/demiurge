# Spaces, slice S2: a space served to people and agents

Issue [#45](https://github.com/egao1980/demiurge/issues/45), design
[SPACES.md](SPACES.md), base [SPACE-S1.md](SPACE-S1.md). Since demiurge 0.9.0.

- `demiurge/space`: approvals. A request the policy asks about waits for a person.
- `demiurge`: a tool call of an expert passes the gate when it is made.
- `demiurge/serve`: the MCP tool `space`, sections as resources, serving over
  HTTP and stdio.

```lisp
(defvar *service*
  (serve:serve-spaces (space:open-space (space:load-space #p"spaces/cl-stack/"))
                      :port 8080
                      :tokens '(("<token 1>" . "owner") ("<token 2>" . "claude-win"))))
(serve:stop-serving-spaces *service*)
```

Demo with its transcript: [demos/serve-space](../demos/serve-space/README.md).

## 1. Who asks

- **With tokens.** `:tokens` is an alist from a bearer token to the name of a
  `[[member]]`. The token decides the member. Nothing in a request names one: an
  argument `member` is ignored.
- **Without tokens** everybody is the member `local`, which the manifest has to
  declare to give it any right. The host has to be a loopback address, otherwise
  `serve-error`. Nobody can answer an approval there: whoever reaches the port
  would be that person.
- **stdio**: `(serve:serve-spaces-stdio spaces :member "claude-mac")`. One
  client, one member, chosen by who starts the server. No answers there either.
- Only a `[[member]]` of the manifest is admitted. An expert is a member of its
  space and not of a wire. A space you are not in and a space that does not exist
  get the same answer.

## 2. The tool `space`

One tool, argument `op`. `space` names the space and can be left out when you are
in one only. Values are the text of one S-expression. Keys are in lower case.

| op | Arguments | Answer |
|---|---|---|
| `list` | `space` | without `space` your spaces, with it the keys you may read |
| `manifest` | | members, the declared sections you may read, experts |
| `read` | `key`, `workspace` | `value` |
| `write` | `key`, `value`, `workspace` | `ok` |
| `remove` | `key`, `workspace` | `ok` |
| `update` | `changes`, `workspace` | `ok`: all of them or none |
| `history` | `key` or `keys`, `limit` | the newest `events`, oldest first |
| `watch` | `after`, `key` or `keys`, `timeout` | `events` and the next `cursor`; waits until there is one |
| `fork` | | the name of a new `workspace` |
| `merge` | `workspace`, `strategy` | `ok`; the workspace is gone |
| `discard` | `workspace` | `ok` |
| `approvals` | | the open approvals you may read |
| `answer` | `id`, `answer`, `note` | the answered approval |
| `ask` | `expert`, `prompt`, `timeout` | `key` and `value` of the expert's answer |
| `correct` | `key`, `reason`, `expect` | `ok` |
| `cases` | `expert` | the `cases` of the expert; without it all you may read |
| `lessons` | `state`, `expert` | the `lessons` you may read, oldest first |
| `propose` | `expert`, `text`, `cases`, `replaces`, `reason` | the lesson |
| `trial` | `id`, `trials`, `timeout` | the lesson, with its `trial` |
| `accept` | `id` | the lesson |
| `reject`, `retire` | `id`, `reason` | the lesson |

- `list`, `read`, `write`, `remove` and `update` are `blackboard-wire` 0.3.0. So
  another image can use a space as its board:
  `(wire-mcp:make-remote-blackboard client :tool-name "space" :arguments …)`.
- A refusal is a tool error with `refused`, the operations, and `reason`, the
  text of `policy-explain`. That text names the rule that decided, so a rule name
  or its feedback is no place for a secret.
- A workspace belongs to who made it. It ends with its server, with `merge`, or
  with `discard`. `merge` passes the gate for every section it changes.
- `ask` writes the prompt as you, lets the experts work and reads the answer as
  you. All three pass the gate. One question at a time.
- The ops from `correct` on are [learning through review](SPACE-S11.md#over-the-tool-space),
  since 0.28.0.
- `serve-spaces` starts the scheduler of each board: an expert reacts to a write
  without an `ask`.

## 3. Approvals

A rule with the effect `ask` stops the request and puts a section
`approval/<n>` on the board: who, what, which section or tool, the arguments, the
rule and the state.

- It waits until a person answers, or `:approval-timeout` seconds
  (`space:*approval-timeout*`, 300). No answer is a denial. So are a closed space
  and a client that gave up.
- `answer` is for a member of `kind = "person"` whom the wire authenticated. An
  agent or expert never answers, also not by writing, updating or merging a
  section `approval/…`: nobody writes those but the instance. These rules are in
  the instance layer, and no operator rule loosens them. A person may answer a
  request of their own.
- An approval is for one request: the same member, operation, section or tool, and
  the same arguments. It is used once. Another value asks again.
- The arguments are in the section for the person to see. Whoever may read
  `approval/*` sees them.
- States: `open`, `approved`, `denied`, `expired`, `withdrawn`.
- After a reopen the sections are there and nothing else: the one that was open is
  `withdrawn`, none can be answered, none lets a request through, and the next
  one gets a new number.

From Lisp: `space:call-with-approvals`, `space:space-approvals`,
`space:answer-approval`. The conditions are `space-approval-denied` (readers for
id, state and note) and `approval-not-open`.

## 4. Tool calls of an expert

- An expert is offered the tools the policy permits or asks about.
- Each call passes the gate again with its arguments, at the time it is made. A
  rule that changed in between decides. An ask waits for a person, as above.

| Tool | Asked at the call | An ask | Recorded |
|---|---|---|---|
| function tool of the catalogue | `space-call-tool` ([S5g](SPACE-S5G.md)) | waits | yes |
| asynchronous tool, MCP server, skills | the source is wrapped | waits | no (#75) |
| what the agent brings itself, or an agent it hands over to | the agent's permission policy | is a refusal: the arguments are not known there | no |

`(space-call-tool … :wait-for-approval t)` does the same for a call made from
Lisp. Without it an ask is a refusal. The approval is for the call, not for what
the tool asks the gate itself.

## 5. Sections as resources

- `space://<space>/<key>`, and a resource template for it. `resources/list` shows
  what you may read. A section that is not there and one you may not read give the
  same error.
- Subscriptions notify over stdio. The HTTP server has no stream for them yet
  (egao1980/mcp-backend-streamable-http#54): use `watch`.

## 6. Serving

- `(serve-spaces spaces &key host hosts port tokens allowed-hosts approval-timeout name tools wires)`
  → a `space-service`; `space-service-url`, `space-service-port`,
  `space-service-server`. `stop-serving-spaces` ends it. The spaces stay open.
- `POST /mcp`, and `GET /health` without a token: `demiurge <version>`.
- `:tools` are functions from the server to one more MCP tool. `server-member` is
  the member who makes the request.
- `:wires` serve the spaces beside MCP, for the same tokens: the apps
  ([SPACE-S6.md](SPACE-S6.md#over-the-wire)). `start-space-wire`, `stop-space-wire`.
- Lower level: `make-space-server`, `make-space-app` (a Clack app),
  `stop-space-server`, `make-space-tool`, `call-space-tool`.

## 7. What a member can find out

- `list`, `history`, `watch`, `resources/list`, the notifications and the open
  approvals leave out what the member may not read.
- The refusal of a section does not say whether it exists. A merge that is refused
  names only sections the member may read.
- `space/authors` names every section that was written, so no member reads it.
- The manifest is for every member, without the sections the member may not read
  ([SPACE-S1.md](SPACE-S1.md), section 3). The same holds on every way to it:
  `manifest`, `read`, a workspace, the resource, a remote board, and the old
  manifests in `history` and `watch`, which go by the rules of today.
- The description of the space and the names of members and agent experts are for
  every member. Do not put a secret in them.

## 8. Tests

`demiurge/space/tests`: `approvals-test`, `serve-space-test`, and `http-space-test`
with real HTTP on a free loopback port.

## 9. Not in S2

- `why`, `how`, reads as of an event, entry addresses: #78. Typed questions: #79.
- Refusing a stale write: #80.
- The A2A and AG-UI runners and `ask-expert` on the board of a space: #81.
- A command that serves a space by name, and a lock on its journal: #82. Until
  then do not open one space directory in two processes.
- `history` and `watch` read the whole journal: egao1980/blackboard-journal#15.
- A list that holds a string with the word "secret" loses its next element in
  the journal: egao1980/task-protocol#40.
