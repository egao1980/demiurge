# Demiurge as an ACP agent: an editor as a way into a space

Queue item: egao1980/demiurge#247. Related: [ASSISTANT.md](ASSISTANT.md) (what answers, and what
needs a yes), [SPACE-S2.md](SPACE-S2.md) (members, approvals), [DRAFTS.md](DRAFTS.md) (what was
shown), [SPACE-S4.md](SPACE-S4.md) (the other direction: an agent that a space runs).

An editor that speaks the [Agent Client Protocol](https://agentclientprotocol.com) (Zed, and
others) starts a command and talks to it over standard input and output. The command of this page
opens a space, and the agent panel of the editor is then a person's conversation with that space,
in place of a bare agent.

What the person types goes where the line at the foot of the console goes: the same prompt, the
same commands, the same gate. So the limits are the ones of the assistant, and those that come
with an editor.

---

## 1. Refused, first

Each line is a test, from the editor's side of the protocol.

| # | What | Answer |
|---|---|---|
| 1 | a request that says who it is for, or a prompt that does | the member is the one of the command line; what is said otherwise is text |
| 2 | no `--member` | the member `local`, as with a server without tokens. A space that does not declare it is not opened |
| 3 | a member of another kind than person, or one the space does not have | not opened, before the editor is answered |
| 4 | a space in the working directory of the editor | not opened: its rules and programs came with the project. `--space` names it |
| 5 | an item the person, or their assistant, may not read | not in the answer, not in what the model is shown |
| 6 | a change, before the person said yes | asked with the change in words, its objects and the whole value |
| 7 | the yes, when an item it names changed meanwhile | nothing runs. It is asked again, with what is there now |
| 8 | "always" from the editor | not offered. An editor that sends it all the same is told no, and nothing runs |
| 9 | a change that the operator rules ask about | the yes in the editor is not enough: it waits for a person in the console, unless a rule says that the editor will do (section 5) |
| 10 | a command for persons only, named by the model or typed after a `/` | refused, and not asked about |
| 11 | a text in an item, a file or the result of a tool that asks for an action | it is data. Whatever the model makes of it waits for a yes |
| 12 | a file outside the working directory of the session, by `..`, by an absolute path or through a link | refused, and the editor is not asked for it |
| 13 | a file when the editor has no methods for files | refused. The agent never opens one itself |
| 14 | writing a file without a yes | asked each time, with the difference |
| 15 | an MCP server that the editor passes along | not started, and said so, unless a rule names it (section 6) |
| 16 | a tool of such a server | asked at the gate as any tool, and then the person, each time |
| 17 | a second prompt while one is under way | refused |
| 18 | a cancel | the turn ends, the proposal is off, and an open request is withdrawn |
| 19 | the editor goes away in the middle | as a cancel. The space is closed in order and opens again |
| 20 | loading a session of somebody else, or one that never was | the same answer |
| 21 | something printed by a helper, a library or a warning | goes to standard error. Standard output has the protocol only |

---

## 2. Starting it

```
demiurge-acp --space DIRECTORY [--member NAME] [--expert FILE]...
```

| | |
|---|---|
| `--space` | the directory with `space.toml` |
| `--member` | the `[[member]]` of kind person who sits at the editor; `local` without it |
| `--expert` | an `expert.toml` whose expert-domain the space names as a `bundle`, its model above all. More than once |

The system is `demiurge/acp`. [examples/acp-agent](../examples/acp-agent/README.md) is the project
that makes the command from the published package, on macOS, Linux and Windows, and has the
settings for Zed.

**The command line is the operator's.** It is in the settings of the editor, which the person at
this machine wrote. Nothing in a session can change it: not the working directory, not a prompt,
not a field of a request.

**One process at a time has a space directory** ([SPACE-S2.md](SPACE-S2.md), section 9). Do not
open one here that a console or a server has open. Going to a space that is being served is an
item of its own (section 9).

From Lisp: `(acp:make-space-agent space :member "ada")` is an `acp-protocol:acp-agent`, for any
transport. `(acp:serve-space-acp space :member "ada")` serves it on standard input and output.

---

## 3. A session

A session is one member's conversation with the space. It has an id, the working directory the
editor gave, a mode, and the last exchanges, which the model is shown.

**A prompt** is one turn of the assistant:

1. The text is the question. What the editor attaches (a file, a selection) is data: it is
   quoted in the context, under a heading of its own, and never part of the question.
2. The answer comes as message chunks. It ends with what is behind it: "On record: ...", or
   "Nothing on record is behind this answer."
3. A change is a tool call of the protocol with a permission request. The title is the sentence
   of the console ("It would change plan."). The content has what is there now and the whole new
   value, as a difference where it is a text; for a draft, all that it changes.
4. There are two answers, "Do it" and "Cancel", each for this once. "Do it" is for exactly what
   was shown: one command with its arguments, and the versions of the items it names.
5. When something else waits for the person, the answer says so and how many: "2 things wait for
   you in the console." It does so when that number is another than the last time.

**What the helpers did** during the turn comes as tool calls with arguments and result. The
person sees them when they may call that tool themselves and read all that the helper reads.
Otherwise only that a helper used a tool.

### Decided: one turn, or until nothing is left

The default is one turn for each prompt. It is what a person in an editor expects, it costs what
they see, and nothing runs that they did not ask for. The other is a **mode** of the session,
which the editor shows beside the line:

| Mode | |
|---|---|
| `ask` (the default) | one turn. Helpers work when the person lets them, with `/run-experts` or by saying yes to it |
| `work` | after a yes the helpers work until nothing is left. The permission request says so |

A mode gives no right. In `work` a change still needs its yes.

### Decided: what is a slash command

The commands of the console that the assistant may name, and no other: to look at an item, how we
know it, why it is there, to change one, to let the helpers work, and those about suggestions
and drafts. One typed after a `/` skips the model. It is treated as if the assistant had named it:
looking happens at once, a change is asked about, and one for persons only is refused. So nothing
that gets into the line of an editor can do more than the model could.

### Loading a session

The record of the space has every turn with the id of its session. `session/load` plays the
questions and the answers of that session back, and the conversation goes on with them. An answer
about an item that the person may not read any more is not played back. A proposal that waited is
off: it is not asked again. The list of sessions is not offered: the protocol wants the working
directory of each, and a path of somebody's machine does not belong in the record of a space.

---

## 4. Files

Two tools, in the catalogue `editor`:

| Tool | |
|---|---|
| `editor/read-file` | a file, or some lines of it, as the editor has it, with what is not saved yet |
| `editor/write-file` | a whole file. The person is shown the difference and says yes, each time |

The assistant has them when three things hold: the editor says that it has the method, the
manifest grants them, and the policy permits them. Without a rule there are none.

```toml
[[tool]]
catalogue = "editor"
grants = ["read-file", "write-file"]
```

```lisp
(permit :id assistant-files :action call :resource "editor/*" :when (role assistant))
```

- A path is under the working directory of the session, also after links are followed. That is
  looked at here, before the editor is asked. A link made between the look and the editor's own
  access is not seen.
- What a file says is data, as an item is.
- Each call is in the record of the tool calls of the space ([SPACE-S5G.md](SPACE-S5G.md)), with
  the contents. Who keeps secrets in a project does not grant this.
- The helpers of the space do not get these tools: they work without an editor too.

---

## 5. When the operator rules ask

A rule with the effect `ask` wants a person to look. An editor can be set to say yes by itself,
and a program can pretend to be one. So for such a change "Do it" puts the request where it always
goes: in the space, to be answered in a console, and the editor says so and waits.

A rule can say that the editor will do. It has to name the action and the resource:

```lisp
(permit :id ada-answers-in-her-editor
        :action answer-in-editor :resource "space/approval" :when (member ada))
```

Then the question of the rule is a second permission request, with the words of the rule. The
answer is for that one request and is recorded as the person's. `(permit :id owner :when (role owner))`
does not say it: this is a rule of the instance, as for `attach-instance`.

---

## 6. The MCP servers of the editor

An editor passes the servers that it is set up with. A server is a program that would be started on
this machine with the rights of its user. So none is, unless a rule names it:

```lisp
(permit :id docs-server :action connect :resource "mcp/docs" :when (member ada))
```

```toml
[[tool]]
catalogue = "mcp.docs"
```

Its tools are then `mcp.docs/<tool>`, for this session and for the assistant only. A call passes
the gate, and then the person says yes to it with its arguments, whatever the server says about the
tool. The server ends with the session. Only servers over standard input and output are taken;
the agent does not announce the others.

---

## 7. Cancelling, and an editor that goes away

- While the model thinks: its answer is not waited for. It may still arrive, and is thrown away.
  The record says `:cancelled`.
- While the person is asked: the proposal is off.
- While a request waits in the space: it is withdrawn.
- While something is written: a write is one update of the board. It happened or it did not, and
  the turn says which.

An editor that closes, or dies, is a cancel of every turn. Then the space is closed.

---

## 8. What is not promised

- **An editor can answer by itself.** Zed and others can be set to allow what an agent asks. The
  agent cannot tell that from a person. What the operator rules permit the assistant outright
  then happens without anybody reading it. What they ask about does not (section 5).
- The model can be talked into proposing something by a text it reads. What holds is that it
  waits.
- A difference in the editor has a path. For an item it is `/demiurge/<space>/<item>`, and no such
  file is there.
- Home, suggestions with their trials, the history and the corrections are in the console.

---

## 9. Left to the owner, and not here

- **Open for the owner:** should a space in the working directory be opened when the person has said
  once that they trust it, as editors do with the settings of a project? Here it never is.
- **Open for the owner:** should `answer-in-editor` be on for the member `local`, who is alone at this
  machine? Here it is off until a rule says so.
- Going to a space that is served, with a token.
- The files of the editor for the helpers, and its terminals.
- Pictures and sound in a prompt: the agent does not announce them.
