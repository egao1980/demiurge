# Recorded tool calls and replay, slice S5g

Queue item: egao1980/demiurge#65. Design: [SPACES.md](SPACES.md), sections 5
and 11. Built on the space runtime of [SPACE-S1.md](SPACE-S1.md).

A tool call made through a space is recorded in the journal of the space. A
replay answers from that record: a pure tool does not run again for the same
arguments, and a tool with an effect does not run at all.

```lisp
(space:space-call-tool s "worker" "text/word-count" '(:text "to be")
                       (lambda (request-id) ...)      ; runs the tool
                       :effects :pure)                ; => 2, the tool-call, nil
(space:space-tool-calls s :author "worker" :since yesterday)
(space:with-tool-replay (s)
  (space:space-call-tool s "owner" "text/word-count" '(:text "to be") ...
                         :effects :pure))             ; => 2, the tool-call, t
```

## The record

Each call is one `tool-call`, kept as an effect receipt of `task-protocol`
(name `"tool-call"`) in the journal of the space, under the task
`space/<name>/tool-calls`. The sections of the board have a task of their own
and do not see these. The record survives closing and opening.

| Reader | |
|---|---|
| `tool-call-request-id` | the idempotency key of the receipt |
| `tool-call-author` | the name of the member |
| `tool-call-tool` | the tool name, `<catalogue>/<operation>` |
| `tool-call-arguments` | as the journal keeps them |
| `tool-call-effects` | the effects declared, NIL when none were |
| `tool-call-result`, `tool-call-result-hash` | the result and its SHA-256 in hex |
| `tool-call-error` | the text of the error when the tool failed |
| `tool-call-time` | a universal time |
| `tool-call-result-kept-p` | is the recorded result the one the tool gave? |

`(space-tool-calls space &key author tool since)` lists them, oldest first.
`since` is a universal time (from then on) or a `tool-call` (what came after).

The journal redacts secrets. The hash is taken before that, so a result that
held a secret does not match its hash any more: `tool-call-result-kept-p` is
false and the record never answers with it. The same holds for a result the
journal cannot write down. Equal arguments are equal whatever the order of the
members of a JSON object.

JSON arrays are redacted like lists: in `["login", "--password", "p1"]` the last
one is hidden (since 0.30.1). `tool-call-arguments` still has a vector.

An anonymous space keeps its record in memory.

## What a tool declares

`:pure`, `:reads`, `:writes`, `:network`, `:runs` (the type `tool-effects`).
`:pure` means that the result follows from the arguments alone and nothing
changes; it goes with no other. A tool that declares nothing is not pure.

An operation of a capability declares them with `:effect-class` of
`capability-protocol`, one keyword or a list:

```lisp
(:operation square ((n t)) :effect-class :pure)
(:operation fetch ((url t)) :effect-class '(:reads :network))
```

Another effect class counts as nothing declared.

## The call

`(space-call-tool space member tool arguments function &key effects request-id wait-for-approval)`

1. The gate decides `(call tool)` for the member, in a replay too. A refusal is
   `space-forbidden` and is not recorded. With `:wait-for-approval` an ask
   waits for a person ([S2](SPACE-S2.md)).
2. The record is asked, when there is a replay or the request id was seen.
3. Else `function` runs with the request id, which a tool with an effect passes
   on as its idempotency key. The outcome is recorded, a failure too; the
   tool's own error goes on to the caller.

It returns the result, the `tool-call`, and true when the record answered.

A `request-id` runs once. The same call with the same id gets the recorded
outcome, replay or not, after a restart too. The id for another author, tool or
arguments, or while the first call still runs, is `tool-request-conflict`.
Without an id the call gets a new one.

In the function of an expert a call without an id has the one it had when the expert ran for
the same inputs before, so that a run that has to be done again does not repeat what is in the
record: [S5a](SPACE-S5A.md), "Once for the same inputs" (0.50.0).

## Replay

`(with-tool-replay (space &key since) body...)` is a state of the space, so the
worker threads of its experts are in it too.

| Tool | In a replay |
|---|---|
| `:pure` | the newest recorded result for the same arguments, whoever asked. None: it runs and is recorded |
| any other | the results recorded for this member, tool and arguments, oldest first, each once, from `since` on. None left: `tool-call-not-recorded` |

A recorded failure is signalled as `recorded-tool-error`. A pure tool that
failed runs again instead. Both conditions have the restarts `run-tool` (run it
now and record it) and `use-value`.

## Experts

The function tools of an agent expert in a named space are called this way, with
the expert as the author. So the gate is asked again when the model calls the
tool, not only when it is offered: a policy accepted in between holds.

## Not here

- The tools of a tool source (MCP, skills) and asynchronous function tools are
  asked at the gate when called ([S2](SPACE-S2.md)), and are neither recorded
  nor replayed.
- The operation an expert calls does not get the request id: a capability
  operation has no place for it.
- A call that was under way when the process died left no record. The same
  request id runs again then, which is why the tool gets it as a key.
- Removing old calls: the record grows with the journal.

Demo: [demos/recorded-tools](../demos/recorded-tools/README.md).
