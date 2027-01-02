# The assistant: a prompt in the console

Queue item: egao1980/demiurge#150. Related: [CONSOLE-PEOPLE.md](CONSOLE-PEOPLE.md)
(the screen), [SPACE-S4.md](SPACE-S4.md) (turns of a model),
[SPACE-S11.md](SPACE-S11.md) (corrections, suggestions, trials),
[DRAFTS.md](DRAFTS.md) (more than one change at a time).

A line at the foot of the console where a person types what they want in their own
words. A model words the answer, or names one command of the console. It has no other
way to the space, and the limits below are the feature.

---

## 1. Refused, first

Each line is a test.

| # | What | Answer |
|---|---|---|
| 1 | a write the assistant names, before the person said "Do it" | shown in words, not run |
| 2 | a command its person may not run | refused, with who may; not shown as something to confirm |
| 3 | a command its person may run and the assistant may not | the same |
| 4 | a command for persons only: allow, refuse, this is wrong, everything of the Lisp console, the commands of this page | not in what the model is told, and refused when it names one |
| 5 | an item whose text asks for an action | the text is data in the context; whatever the model makes of it waits for the person |
| 6 | "Do it" by anybody but the person it was shown to | refused |
| 7 | "Do it" for a proposal that was cancelled, done, or followed by another | refused |
| 8 | "Do it" after an item it names changed | not run; shown again with what is there now |
| 9 | more than one command in an answer | none is taken, and it says so |
| 10 | an item the person, or the assistant, may not read | not in the context; its name neither |
| 11 | an answer that names nothing from the record | shown with "Nothing on record is behind this answer." |
| 12 | no model in the space | the line is the list of commands, and says so |
| 13 | a token or a view for the assistant's member | refused: no wire admits it |
| 14 | an agent, an expert or the assistant writes the prompt | `space-forbidden` |
| 15 | an agent, or the assistant, puts a change of the prompt in force | `space-forbidden`, whatever the operator rules say |
| 16 | a change of the prompt in force that was not tried, or tried on another prompt | `lesson-not-trialled` |
| 17 | withdrawing a prompt that was changed by hand since | `lesson-error` |
| 18 | accepting a [draft](DRAFTS.md) that it or its person opened or wrote in | refused before the person is asked; the person accepts it themselves |
| 19 | accepting a draft without the state it read, or in another state | refused; nothing is accepted |

---

## 2. In the manifest

```toml
[[expert]]
name = "assistant"
kind = "assistant"
bundle = "house-model"       # an expert-domain: its first agent gives the model
roles = ["assistant"]        # for the operator rules
budget = 12000               # characters of context; the default
```

One for a space. Without it there is no model, and the line finds commands.

- Of the bundle only the model and its settings are used. Its instructions, tools,
  handoffs and memory are left out: what the assistant is told is in the space.
- `harness` may name one of kind `native`. Kind `acp` is refused at load: nothing
  restricts what the tools of an ACP agent do.
- The section `space/assistant/prompt` comes with it. A `[[section]]` entry for it is
  only needed to give it a `limit`.

### Who it is

For each `[[member]]` of kind person there is a member **"assistant for ada"**, of kind
agent, with the roles of the entry. It is not in `space-members`, so no token, pairing or
view can be it. History says "ada wrote plan" and "assistant for ada wrote plan".

**The narrower of the two** is a rule of the instance, which no operator rule loosens. The
gate asks the same question for the person and gives the answer as a fact:

```lisp
(forbid :id "no-more-than-its-person" :when (person-forbidden))
(ask :id "asked-as-its-person" :when (person-asked))
```

The operator says what it may do in itself. With no rule it reads nothing and can say
nothing:

```lisp
(permit :id assistant-reads :action read :when (role assistant))
(permit :id assistant-plans :action write :resource "plan" :when (role assistant))
(permit :id assistant-decides :action accept :resource "space/learned/*" :when (role assistant))
(permit :id assistant-suggests :action propose :resource "space/learned/*" :when (role assistant))
```

---

## 3. A turn

1. **The context** is made from the snapshot of the space as "assistant for ada" may read
   it. So both gates have decided, and the model is not an agent that looks at the run
   (`:agent-access` stays as it is). It has what the space is for, the words of the screen
   and their exact terms, the commands that may be named, what is on the screen, what
   waits, the items with what they say and how we know, the suggestions, what happened, and
   the last exchanges. What the space holds ends at `budget`, and it says when something was
   left out. An open request about something the assistant may not read is only counted.
2. **What the space says is data.** It is printed as one quoted line for each thing, so no
   text can look like a heading or an instruction of ours. The head of the part says so.
3. **One turn of the harness** ([S4](SPACE-S4.md)) with no tools. The prompt of the space
   comes first, then the context, then what was asked. The receipt has all three.
4. **The answer** is text. `#<item verdicts>`, `#<suggestion 2>`, `#<helper triage>` and
   `#<request 1>` in it become objects to click. A line that starts with `> ` is a command,
   as one types it in the list of commands.

The prompt is given to the model whoever asks. Do not keep a secret in it.

### What backs an answer

The console decides, not the model. An object counts when it was in the context of this
turn. With one or more, the answer ends with "On record: ...", and a click leads there.
With none, it says that nothing on record is behind it. That says where to look. It does
not say that the model read it right.

### What needs a yes

Rules over facts about the command (`*assistant-rules*` in `src/console/assistant.lisp`):

```
(rule several    (:stop ?c :several)    :- (:named ?c) (:several))
(rule unknown    (:stop ?c :unknown)    :- (:named ?c) (:unknown ?c))
(rule persons    (:stop ?c :persons)    :- (:named ?c) (not (:unknown ?c)) (not (:offered ?c)))
(rule unfinished (:stop ?c :unfinished) :- (:named ?c) (:unfinished ?c))
(rule unseen     (:stop ?c :unseen)     :- (:named ?c) (:unseen ?c))
(rule gate       (:stop ?c :gate)       :- (:named ?c) (:forbidden ?c))
(rule looks      (:run ?c)     :- (:named ?c) (:effect ?c :read) (not (:stopped ?c)))
(rule changes    (:confirm ?c) :- (:named ?c) (not (:effect ?c :read)) (not (:stopped ?c)))
(rule record     (:backed ?kind ?name) :- (:cites ?kind ?name) (:given ?kind ?name))
```

`unfinished`: a value is missing, for which the console would open a form, and a form is the
person's. `unseen`: it is about something that was not in the context.

Looking at something (`show-entry`, `how-entry`, `why-entry`, `why-ran`, `show-lesson`) runs
at once. It changes only what is on the screen of the person who asked.

### Do it

- The proposal is shown in words with its objects, and with the whole value of a write.
- It is for **one command with its arguments**, kept in the console. The button carries its
  number, never the command.
- It remembers the version of each item it names. At "Do it" they are compared, and for a
  write again inside the update that writes (`space-write :seen`, `section-stale`). Another
  version: nothing runs, and the proposal is shown again with what is there now.
- It runs as "assistant for ada", through the gate. Where the operator asks, the request
  then waits on Home like any other.
- Several changes that belong together are a [draft](DRAFTS.md). Where the rules let it, the
  assistant may open one of its own, change items in it and say that it is ready, each with a yes of
  its own (since 0.45.0). It is told the state of the drafts it may work in, and has to name it. It
  never accepts that draft and throws none away. It may decide about one of somebody else.

### The record

`(demiurge:assistant-turns space)` has, for each step, `:turn :person :state` and what goes
with it: `:question` and `:answer`, the command as a line, and what came of it. States:
`:answered`, `:proposed`, `:refused`, `:changed`, `:cancelled`, `:ran`, `:failed`. The receipt
of the turn itself is in `harness-turns`. Neither asks the gate, so no wire serves them.

---

## 4. Its prompt is part of the space

`space/assistant/prompt` is a text on the board: written from the default
(`src/space/assistant-prompt.lisp`) when the space is first opened, and journaled like the
rest. In the console it is the item "how the assistant works".

- A person whom the operator rules let write it may change it in a form. That is one step,
  like any write of a person. Nobody else writes it.
- **A correction.** "That is not right..." under an answer asks what was wrong and what
  should have come: a text it should have, a text it should not have, or just not this. The
  case goes to `rejections` with the question, the context and the answer. So who may read
  `rejections` sees what the assistant was shown.
- **A suggestion** is a whole new prompt: `(propose-prompt space member text :cases ...)`, the
  op `propose` of the tool `space`, or "Suggest a better way" in the console, which has the
  assistant write one from the correction. It waits under Suggestions.
- **The trial** asks the model every case twice: with the prompt as it is and with the new
  one, each with the question and the context of the case. No board, no tools.
- **In force** only by a person. It replaces the text of the section, in one update with the
  record. The trial counts for the prompt it was made with.
- **Withdrawn**, the prompt before it is back. The newest goes first.

A person may put their own suggestion in force, as with other lessons
([S11](SPACE-S11.md)): they could write the text anyway.

---

## 5. On the screen

- The line is the last thing in the window, under the Lisp pane. Ctrl+G goes there.
- A long text on the right side, such as the prompt, scrolls in place, so the line stays in
  sight. A suggested prompt first says what it adds and takes out, then the whole text.
- The answer is where the console speaks to the person, under the commands: what was
  asked, the answer, what is behind it, and a proposal with "Do it" and "Cancel".
- One question at a time. An answer that takes longer than two minutes is given up.
- An answer stays until the next question or "Close".
- Only the person of the console can ask, confirm, cancel and correct. Another view sees
  what they see, as with the rest of the run.

---

## 6. What is not promised

- A model that an item talked into something can still *propose* it. What holds is that
  nothing happens before the person has read it and said yes.
- "On record" says that the objects were in front of the model, not that it is right about
  them.
- The comparison at "Do it" covers the items the command names. What else the person had in
  mind is theirs to check.

## Not here

Each is an item of its own:

- an ACP harness (#185);
- choosing in the manifest which commands it may name, its language, and limits in turns and
  tokens; stopping an answer under way (#186);
- its memory of how a person likes to work (#187);
- its vocabulary and examples as sections, and more ways to correct it (#188);
- how well real models work with it: all of them are scripted so far (#189);
- the foot on the screen in a small terminal, also under an answer (#190);
- what was typed, in the list of commands, when there is no model: it opens empty
  (egao1980/ui-protocol#145).
