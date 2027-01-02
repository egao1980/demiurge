# The console for people

Queue item: egao1980/demiurge#127. It changes what the console of
[S6](SPACE-S6.md) puts on the screen. The commands, who may act and the wire stay
as they are.

A person who has never seen the code should be able to tell from the screen
**what the space is for, what happened, and what they can do**.

## What was wrong

From `demos/lessons`, before:

```
Space builds
builds: What to do with a failed build.   You are owner.
[ How? ] [ Why? ] [ Write... ] [ Conclude... ] [ Reject... ] [ Run experts ] [ Commands ]
 Board   Control   Requests   Lessons (1)   Members          │verdicts
 Entry       Origin     By     Value                     Note│(empty)
 incidents   ● entered  owner  ((:build "ci-7" :kind "…      │[ Close ]
 rejections  ● entered  owner  ((:entry "verdicts" :ev…      │
 verdicts      (empty)                                       │
    ┌─Reject...───────────────────────────────────────────────────────────┐
    │Reason: It ran out of memory.                                        │
    │Expect: (:has (:build "ci-7" :action "more-memory"))                 │
    │What it should be: (:is value), (:has entry), (:lacks entry), or ... │
    └─────────────────────────────────────────────────────────────────────┘
```

1. Values are printed Lisp, cut in the middle.
2. A person types Lisp to say what should be there.
3. The words are the program's: entry, origin, expert, case, lesson.
4. Nothing says what needs the person. Most of the window is empty.
5. "How?" and "Why?" need an entry first, and answer in records.
6. Seven buttons at the top, whether they apply or not.

## After

The same moment:

```
builds: What to do with a failed build.                You are owner.
[ Let the helpers work ] [ All commands ] [ Exact terms ]
 Home (1)   Suggestions (1)   Helpers   People   History │verdicts
Needs you                                              │Nothing here yet.
 claude suggests a rule for triage. Nobody tried it.   │triage works this out from incidents.
   [ Look at it ] [ Try it ]                           │[ How do we know? ] [ What is it for? ]
What happened                                          │[ This is wrong... ]
 claude suggested a rule for triage.                   │
 owner said verdicts is wrong: It ran out of memory.   │
 owner wrote incidents: ci-7 oom                       │
What is here                                           │
 Item        Says                 Where it comes from  │
 incidents   ci-7 oom             written by owner     │
 verdicts    nothing yet          triage works it out  │
```

And saying what is wrong, with the row that should be there:

```
 ┌─verdicts is wrong─────────────────────────────────────┐
 │What is wrong with it: It ran out of memory.           │
 │What should be there: ‹ it should include this row ›   │
 │Build:  ci-7                                           │
 │Action: more-memory                                    │
 │[ Say so ] [ Cancel ]                                  │
 └───────────────────────────────────────────────────────┘
```

Frames of the films, as the terminal backend draws it:

| | |
|---|---|
| Home | ![Home](console-people/home.png) |
| How do we know? | ![How do we know](console-people/how-do-we-know.png) |
| Change..., a form from the fields | ![The form](console-people/change-form.png) |
| Needs you | ![Needs you](console-people/needs-you.png) |
| A suggestion waits | ![A suggestion](console-people/suggestion.png) |
| Two terminals over the wire | ![Two terminals](console-people/two-terminals.png) |

## The parts

Each is a function from the snapshot to a node. None knows a demo's sections.
They work alone, on every backend the console runs on, and over ui-wire.

| Part | Shows |
|---|---|
| Needs you | what waits for this member, each with the one or two things to do about it |
| What happened | the latest changes as sentences: who did what, to which item, from what |
| What is here | the items, with what they say and where they come from |
| The item (right side) | the value as people read it, its state in a sentence, and the actions that apply |
| A form | the fields of an item, to write it or to say what should be there |
| History | all of "what happened" |

**Home** is the three first parts, one below the other. It is the first tab.
The tabs Requests and Board are gone: their content is on Home. A space that takes
[drafts](DRAFTS.md) has a tab for them (section 19 there). The other tabs
stay, under plain names.

## Words

One word for one thing, everywhere on the screen. The precise term is shown on
demand: "Exact terms" adds it beside the plain word, and shows values as Lisp.

| On the screen | Precise term |
|---|---|
| item | entry, section |
| written by ada | origin `entered` |
| worked out by slowest-step | origin `computed`, by a function |
| from the rules of budget | origin `derived` |
| claude concluded it | origin `asserted` |
| not checked | assumption |
| out of date | stale |
| helper | expert |
| asks your permission | approval |
| stuck | impasse |
| correction | a case in `rejections` |
| suggestion, suggested rule | lesson |
| tried on the corrections | trial |
| in force / withdrawn | accepted / retired |
| draft | a draft of the space, `space/draft/<n>` |
| it would say, what would follow, only intended | `:changes`, `:follows`, `:intended` of `draft-changes` |
| sent back | open again, with `:asked-for` |
| bring up to date | `refresh-draft` |
| open a draft, say it is ready, throw it away | `open-draft`, `ready-draft`, `close-draft` |
| in the space, in draft 3 | which one a form or a page is about |
| Let the helpers work | `run-experts` |

Buttons: "How do we know?" (`how-entry`), "What is it for?" (`why-entry`),
"Change..." (`write-entry`), "Conclude..." (`conclude-entry`), "This is
wrong..." (`reject-entry`), "Allow" and "Refuse" (`approve-request`,
`deny-request`), "Try it", "Put in force", "Turn down...", "Withdraw..." (the
lesson commands). The names of the commands do not change: an agent, the
palette and a script use them as before.

## Values as people read them

The shape of a value decides, and the declaration of its section names the
columns (`fields`) and the type (`schema`):

| Value | In a table cell | On the right |
|---|---|---|
| text | the text, cut at a word | the text |
| rows with fields | `compile 40 · link 5 · tests 75`, cut between rows, with the count | a table with the fields as columns |
| one record | `build ci-7, action more-memory` | labelled fields |
| a list of texts or numbers | `a, b, c` | a list |
| anything else | Lisp, shortened by whole forms: `((1 2) ...)` | Lisp, in full |

A section may say `presentation = "text"`, `"table"`, `"record"`, `"list"` or
`"lisp"` in the manifest. That wins over the shape.

## Forms

"Change..." and "This is wrong..." open a form made from the section:

- `schema = "string"` or `"markdown"`: one text field.
- `fields = [...]`: one field for each, to add a row. The rows that are there
  can be ticked off to remove them.
  The row gets the shape of those that are there: a record, or without names
  where they have none, `("Friday" 2)`, with NIL for a field left empty (since
  0.48.0, #216). An item with no rows gets a record. A list that an older
  version left with both shapes is shown as a table, and the odd row can be
  ticked off.
- anything else: one field that takes Lisp data, with what is there now in it.

A column whose values are all numbers takes a number; the rest is text. A form
from the slots of a registered `schema-protocol` class (descriptions, choices,
required marks) is not built yet: it waits for a form part in `ui-protocol`
(see Not here).

"This is wrong..." asks what is wrong, then what should be there as a choice:
*it should say this*, *it should include this row*, *it should not include a
row*, *just not this*, and last *something else, written as Lisp data*. The
fields follow the choice. Nobody has to type `(:has ...)`.

A form ends in the same command as before, run as the member who filled it in,
with the same gate. The console writes the command's arguments from the fields.
`write-entry` without a value and `reject-entry` without a reason open the
form; with them they run as before, for the palette, scripts and agents.

## Sentences

Where an item comes from, how we know it and what it is for are sentences made
from its justification. The items named in them are objects: a click shows one,
or fills the argument a command waits for.

```
How do we know cause?
 claude concluded it, from [ slowest ] and [ report ]. Nobody checked it.
  [ slowest ] was worked out by slowest-step from [ timings ].
   owner wrote [ timings ].
  owner wrote [ report ].
```

A refusal says who may: "claude may not change report. owner may." The decision
of the policy, as it was printed before, is under "Exact terms".

## Rules, not conditions

What needs the person and which actions are offered are Datalog rules
(`logic-protocol`) over facts read from the space: the items and their origins,
what the gate says each member may do (`space-request`), the open approvals,
the impasses, the lessons and the refused proposals. So "why is this offered"
and "why not" have a proof, and a space with other sections gets the same
rules.

```
(rule approval  (:needs ?me :approval ?id)   :- (:approval ?id ?who) (:person ?me))
(rule untried   (:needs ?me :try ?id)        :- (:lesson ?id :proposed) (:may ?me :trial ?id))
(rule stuck     (:needs ?me :stuck ?id)      :- (:impasse ?id) (:person ?me))
(rule change    (:offer ?me :change ?item)   :- (:item ?item) (:may ?me :write ?item) (not (:kept ?item)))
(rule wrong     (:offer ?me :wrong ?item)    :- (:item ?item) (:person ?me) (:correctable ?item))
```

These are a sketch: the rules as they run are `*attention-rules*` in
`src/console/attention.lisp` (approval, refused, stuck, untried, passed, failed,
how, why, change, conclude, wrong, wrong-kept). With "Exact terms" on, the item
on the right says by which rule each action is offered, or which fact is
missing for it.

## Layout

From the top: what the space is for and who you are; the commands that need no
item (Let the helpers work, All commands, Exact terms, Lisp); what the console
last said to you; then the tabs on the left and the chosen item on the right.

"Lisp" (Ctrl+L) opens the [Lisp console](IMAGES.md) under them: a pane with a
REPL on an image of the person's own. With it on, the tabs and the item
(`"body"`) and the pane (`"lisp"`) are the two halves of a vertical split
(`"work"`); off, `"body"` is a child of the window again and nothing of the pane
is in the tree. The line where a person writes to the [assistant](ASSISTANT.md)
in their own words (`"ask"`, Ctrl+G) is below everything, the pane included: the
last child of `"main"` before the forms and the palette. What the assistant
answers is under what the console last said (`"answer"`), while there is one.

## Agents

An agent is a participant as before. What a person sees is text in the tree an
agent reads, the objects have the same names, and every action is a command it
can run. Where a command is for a person only, the agent is told so in words.

## Empty and first run

- No item has a value: "Nothing is written yet. Pick an item below and press
  Change... to start."
- Nothing needs the person: "Nothing needs you."
- Nothing chosen on the right: "Pick an item to read it, to ask how we know it,
  or to change it."

## Not here

Split off as queue items: a form part made from a `schema-protocol` class in
`ui-protocol` (the console makes its own from exported parts until then); a
line of text and objects that wraps, in `ui-protocol` (the console breaks its
sentences at a fixed width until then); plain words in what the space itself
says about an impasse or a refusal; working an impasse
from the console (#101); typed questions as forms (#79).
