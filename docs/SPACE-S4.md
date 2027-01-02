# S4. Harnesses as plugins

[Issue 47](https://github.com/egao1980/demiurge/issues/47) implements
[Spaces](SPACES.md) sections 6 and 11. These decisions are locked for S4.

## One turn

Export the following from `demiurge`. The three generic functions have
these lambda lists.

```lisp
(run-harness-turn harness space expert request &key on-event)
(harness-capabilities harness)
(interrupt-harness-turn harness turn)
```

The expert is the acting expert or member name. The request is a plist with
`:prompt` (string), optional `:session`, `:tools` (granted agent tools),
`:budget`, `:projection`, `:agent` (required for native) and `:durability`.
The turn boundary adds `:context` before dispatch. A plugin can specialize
on its own object, including an EQL specializer. Return a plist with
`:text`, `:tool-calls` and `:usage` (NIL for unavailable data). Native also
returns `:run`, the original AI agent run. Send updates to the one-argument
callback as they arrive. Include a turn identifier so a caller can interrupt
an active turn. Capabilities are a list of supported keywords drawn from
`:steering :interrupt :resume :approvals`. Interrupt returns true when it
requests cancellation, NIL for an unsupported or absent turn. ACP supports
interrupt through session cancellation.

`make-agent-ks` accepts `:harness` and `:projection`. Its
`agent-ks-harness` reader defaults to an instance of `native-harness`.
Move the existing agent call behind this method. Support a direct turn
without an ambient event loop. Keep session, memory, agent observation,
durability and the KS result section working. A plugin can supply text
without an agent run. Resolve a named expert's manifest harness when present,
without changing a shared domain for other spaces. A member of kind
`harness` connecting over MCP has ordinary member rights and starts nothing.

## Reproducible context and authority

The expert can declare a projection on its KS. The plist names `:sections`
in order, an optional literal substring `:query`, and an optional nonnegative
character `:budget`. Read only bound sections visible to the acting expert
and delegator. Use strings verbatim and a stable textual rendering for
other values. Keep matches, join with LF and take at most the budget from
the beginning. Without a projection, add no context. Pass the selected
context with the prompt to the model or child. Never substitute a shared
conversation transcript.

Wrap each turn, including third-party methods, in a
`demiurge.harness.turn` telemetry span. Journal one completion or failure
per turn on a journaled space. `(harness-turns space)` returns chronological
plists including `:expert`, `:prompt`, `:context` (the exact string used),
outcome and, since 0.42.0, `:usage` (`:input` and `:output` tokens of the whole turn) and, since 0.46.0, `:sections` (what it was given and answered in, each `(name)`), surviving close and reopen. Keep private records out of
ungated client views. Anonymous spaces need no persistent store.

Use the existing gate. Effective authority is bounded by the expert, KS
grants, supplied tools and any delegating member (`space-acting-member`).
Apply those limits both to offers and calls, including sub-agent and
child requests. A missing grant cannot be acquired by naming a more
privileged expert. Use the existing approval path for asks. Propagate
typed space denials and their applicable restarts at Lisp boundaries.

## ACP

`(make-instance 'acp-harness :command argv)` uses the published ACP client
and `connect-acp-stdio`. The manifest supplies this command for kind
`acp`. Initialize, open a session, prompt, forward updates in order,
collect text, and close owned resources on all exits. The alternative
`:agent` initarg connects an ACP agent via `make-acp-loopback` for local
use and tests, through the same client. Keep transport errors typed.

Check permission requests against the granted tool and gate. For the
test peer the title names the exact operation. Never authorize a different
operation by trusting a title. Select a one-shot grant or rejection, or
cancel when no safe option exists. Route file and terminal requests to
the corresponding granted space tools named by ACP method, with JSON
object arguments. A read can return the text directly and terminal creation
can return its ID. Refuse unavailable operations. Never open a file or
spawn a shell on the client's own authority. Preserve tool recording.

The runnable demo uses the same expert with a mock native model and
a real cl-stack-code/acp child. The separate code SDK harness is out of scope.
