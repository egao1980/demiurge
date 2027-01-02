# Tutorial: from nothing to a space you use

**Demiurge is a convenient, automated environment for solving problems.** You say what is wrong or
wanted. It works out what follows, does the work it may do, and comes to you for the rest.

This tutorial is for you if you have never seen it and do not read Lisp. In eight steps you
solve a small problem with it: things in a house are broken, and somebody has to be called.

A **space** is a shared board. It holds items, such as "repairs" and "calls". People,
helpers and agents read and change them. The space keeps who did what, and decides who may.

No model key is needed. The models here are scripts that know the questions of this tutorial and no others.

- [Why this and not an agent harness](#why-this-and-not-an-agent-harness)
- [1. Install and start](#1-install-and-start)
- [2. A space of your own](#2-a-space-of-your-own)
- [3. Work in the console](#3-work-in-the-console)
- [4. Ask in your own words](#4-ask-in-your-own-words)
- [5. Let the helpers work](#5-let-the-helpers-work)
- [6. Say that something is wrong](#6-say-that-something-is-wrong)
- [7. Try a change in a draft](#7-try-a-change-in-a-draft)
- [8. An agent from outside](#8-an-agent-from-outside)
- [Before you use it for real](#before-you-use-it-for-real)
- [Where to go next](#where-to-go-next)

## Why this and not an agent harness

The goal is a convenient, automated environment for solving problems. A chat is a part of that,
and not the whole: in a chat you keep the facts together, repeat what you said last time, and
check what came out. A space does that for you.

An agent harness is a chat with a model that has tools, asks your permission, and keeps a
transcript. If you use one, read this first. If not, go to step 1.

**A space is meant to replace the harness, and has one inside it.** You ask for work in your
own words, a model does it with tools, you allow what has an effect, and you read what came
of it. That is steps 4 and 5. Around it is the rest:

| | In a harness | In a space |
|---|---|---|
| What is kept | a transcript of one session | items on a board, each with who wrote it and from what |
| Who works there | you and a model | several people, helpers and agents, on the same items |
| What answers | the model | a rule or a solver where there is one, the model where there is none |
| Who may do what | a prompt for each tool | one set of rules, for every read, write and call of everybody |
| What was learned | notes you put in the next prompt | corrections, and suggestions that are tried on them before they are in force |
| A risky change | made, and then looked at | made in a draft, looked at, then accepted or not |

**What that gives you.** An answer says what is behind it. Work is still there after you
close the window. Where a rule answers, no model is asked, and the same facts give the same
answer. You see all of this below.

**What it costs.**

- You set a space up before it is useful: a manifest, rules, and today some Lisp.
- There is more to learn: items, helpers, suggestions, drafts.
- For a task you do once, a harness is quicker. For an open question, a model alone often is.
- It is young. This tutorial found eight faults and gaps on its way.

**What a harness still does better.** These are gaps to close, each with an issue:

| Gap | Issue |
|---|---|
| It has tools for files and commands, and takes more from a file. Here every tool is Lisp code | [#233](https://github.com/egao1980/demiurge/issues/233) |
| You choose the model in the settings. Here that is Lisp code too | [#234](https://github.com/egao1980/demiurge/issues/234) |
| One command starts it. A space needs a small program | [#82](https://github.com/egao1980/demiurge/issues/82) |
| It shows what you are about to allow. The console names the tool, and not what it is given | [#229](https://github.com/egao1980/demiurge/issues/229) |
| It shows each tool call. The console shows those that had to ask | [#232](https://github.com/egao1980/demiurge/issues/232) |
| It shows the answer while the model writes | [#235](https://github.com/egao1980/demiurge/issues/235) |
| It fits a small terminal | [#190](https://github.com/egao1980/demiurge/issues/190), [#231](https://github.com/egao1980/demiurge/issues/231) |
| It is used with real models every day. The assistant here was tried with scripts only | [#189](https://github.com/egao1980/demiurge/issues/189) |

**Moving over.** You can bring your harness along at first: as a helper inside the space (over
ACP, [demo](../demos/harness/README.md)), or as an agent that comes from outside (over MCP,
step 8). That is a step on the way.

## 1. Install and start

One command, and the place to work is there. You keep no server and no database by hand.

You need a terminal window of 120 columns and 40 rows or more, and a few gigabytes of disk.

macOS and Linux, with [Homebrew](https://brew.sh):

```sh
brew install git roswell oras python3
ros install sbcl-bin
curl -fsSL https://raw.githubusercontent.com/egao1980/cl-repository/main/install.sh | bash
export PATH="$HOME/.local/bin:$PATH"
```

Windows, in PowerShell, with [Scoop](https://scoop.sh):

```powershell
scoop install git
scoop bucket add extras
scoop install roswell oras python
ros install sbcl-bin
& "$(scoop prefix git)\bin\bash.exe" -lc "curl -fsSL https://raw.githubusercontent.com/egao1980/cl-repository/main/install.sh | bash"
$env:PATH = "$HOME\.local\bin;$env:PATH"
```

This installs Lisp, and `cl-repo`, which fetches packages. Now get the files of the tutorial:

```
git clone --depth 1 https://github.com/egao1980/demiurge
cd demiurge/tutorial
```

And start. This line is the same everywhere:

```start
cl-repo ros start.ros house
```

The first time it fetches the published Demiurge and compiles it. Many lines go by, and it
takes some minutes. Then the **console** is on the screen:

```screen
Space house
What is broken in the house, and who to call.   You are owner.
[ Let the helpers work ] [ All commands ] [ Exact terms ] [ Lisp ]
 Home   Suggestions   Drafts   Helpers   People   History
Needs you
Nothing needs you.
What happened
What is here
 Item                    Says                       Where it comes fr…
 answer                  nothing yet
 calls                   nothing yet                caller works it o…
 errand                  nothing yet
 corrections             nothing yet
 repairs                 nothing yet
Ask: Ask, or say what you want done (Ctrl+G)
```

**Home** has three parts: what waits for you, what happened, and what is here. What is in
`[ ]` can be clicked. Tab and Enter work too. `[ Exact terms ]` adds the program's own words
to the plain ones.

**Ctrl+C ends it.** The space stays in its directory. Nothing else keeps running.

`start.ros` is a small Lisp program. It is here because no command opens a space yet
([#82](https://github.com/egao1980/demiurge/issues/82)). You need not read it.

## 2. A space of your own

You say once what you keep track of and what follows from what. After that nobody has to
remember it.

A space is a directory. Copy this one. In a macOS or Linux shell, and in PowerShell:

```copy
cp -r house my-house
```

The **manifest** `my-house/space.toml` says who is here, what the items are, and who helps.
Open it in an editor. An item is a `[[section]]`:

```text house/space.toml
[[section]]
key = "repairs"
relation = "repair"
fields = ["place", "problem"]
```

A helper is an `[[expert]]`. This one reads `repairs` and works out `calls`:

```text house/space.toml
[[expert]]
name = "caller"
kind = "rules"
roles = ["worker"]
rules = "rules/calls.dl"
watch = ["repairs"]
sections = ["calls"]
```

Its rule is in a file of its own. Read it from right to left: for a place with a leak, the
call is the plumber.

```text house/rules/calls.dl
(rule leak (:call ?place "plumber") :- (:repair ?place "leak"))
```

Who may do what is in `rules/space.policy`. What no line there permits is refused. This line
makes the helper `writer` ask you before it saves a paper:

```text house/rules/space.policy
  (ask :id writer-asks :action call :resource "papers/save" :when (role writer)
```

Now add an item of your own. Put this at the end of `my-house/space.toml`:

```toml add
[[section]]
key = "shopping"
schema = "string"
```

Save, and start your space:

```start
cl-repo ros start.ros my-house
```

Your item is there:

```screen
 repairs                 nothing yet
 shopping                nothing yet
```

Items and rules need no Lisp program. A new tool, or another model, still does
([#233](https://github.com/egao1980/demiurge/issues/233),
[#234](https://github.com/egao1980/demiurge/issues/234)).

## 3. Work in the console

You write down what is broken. Who to call is worked out for you, with the reason.

The kitchen pipe leaks. Click `repairs`, then `[ Change... ]`. Type `kitchen`, press Tab, and
type `leak`:

```screen
┌─Change repairs in the space
│A row to add (leave it empty to add none):
│Place: kitchen
│Problem: leak
│[ Save ] [ Cancel ]
```

Click `[ Save ]`. Then click `[ Let the helpers work ]`:

```screen
The helpers worked.
What happened
the rules of caller gave [ calls ] from [ repairs ]: kitchen plumber
owner wrote [ repairs ]: kitchen leak
What is here
 calls                  kitchen plumber          from the rules of ca…
 repairs                kitchen leak             written by owner
```

Nobody wrote `calls`. How do we know it is right? Click `calls`, then `[ How do we know? ]`:

```screen
How do we know calls?
[ calls ] follows from [ repairs ] by the
rules of caller.
  call kitchen plumber, by the rule leak
    because repair kitchen leak
  owner wrote [ repairs ].
```

![The same screen in the terminal](tutorial/how-do-we-know.png)

No model was asked. Now the lift. Click `repairs` and `[ Change... ]` again, type `lift`,
press Tab, type `stuck`, and click `[ Save ]`:

```screen
owner wrote [ repairs ]: kitchen leak · lift stuck
What is here
 calls               kitchen plumber        out of date; from the rul…
```

`calls` is out of date: it was worked out before you wrote this. The helpers bring it up to
date when they work next.

## 4. Ask in your own words

You need not look for the answer, nor for the button.

The line at the foot is for you. Press Ctrl+G, type `who mends the kitchen, and why?` and
press Enter:

```screen
You asked: who mends the kitchen, and why?
The plumber. [ caller ] has that in [ calls ], because [ repairs ] has
a leak in the kitchen.
On record: [ caller ], [ calls ] and [ repairs ].
```

This is the **assistant**. "On record" names the items it was shown and speaks of. When there
are none, it says so. Click one to check.

Now ask for work. Press Ctrl+G, type `write a note for the neighbours about the leak` and
press Enter:

```screen
You asked: write a note for the neighbours about the leak
The helper writer can do that.
It would change [ errand ].
It says now: nothing yet
It would say: Write a note for the neighbours about the leak in the kitchen.
[ Do it ] [ Cancel ]
```

![A change that waits for your yes](tutorial/do-it.png)

Nothing has changed yet. Click `[ Do it ]`. The errand is written, in the name of "assistant
for owner". It can never do more than you may.

## 5. Let the helpers work

The note for the neighbours gets written. Your part is one yes.

Click `[ Let the helpers work ]`. The helper `writer` has a model and two tools. It reads a
paper about the neighbours, which the rules permit. Then it wants to save one, and has to ask:

```screen
Needs you (1)
writer asks your permission to call papers/save
[ Allow ] [ Refuse ]
What happened
writer asked permission to call papers/save.
```

It waits for you, for five minutes. Two things are not good yet:

- The line does not say what would be saved ([#229](https://github.com/egao1980/demiurge/issues/229)).
- After half a minute the console says that the helpers could not finish. They can: they wait
  for you ([#230](https://github.com/egao1980/demiurge/issues/230)).

Click `[ Allow ]`:

```screen
What happened
writer concluded [ answer ]: The note is in papers/door.txt, for the
front door.
owner allowed writer to call papers/save.
writer asked permission to call papers/save.
assistant for owner concluded [ errand ]: Write a note for the
What is here
 answer              The note is in…       concluded by writer, not c…
```

The file is there. `my-house/papers/door.txt` says:

```
Dear neighbours, the kitchen pipe leaks. The plumber is called. The water is off until it is mended.
```

"Not checked" is there because a model said it. Click `[ Close the answer ]`.

That was the everyday job of a harness: asked in your words, done by a model with tools,
allowed by you, and on record.

## 6. Say that something is wrong

You say it once. You do not repeat it in every chat: it is kept, and what is made from it is
tried before it counts.

Press Ctrl+G, type `who mends the lift?` and press Enter:

```screen
Nobody yet. [ calls ] says nothing about the lift.
On record: [ calls ].
[ That is not right... ] [ Close the answer ]
```

True, and no help. Click `[ That is not right... ]`. Type `Say what I can do about it.` Press
Tab twice, and type `This is wrong`, which is the name of a button the answer should point to:

```screen
What was wrong with it: Say what I can do about it.
This is wrong
[ Say so ]
```

Click `[ Say so ]`. That is a **correction**, and it is kept. Click `[ Suggest a better way ]`,
then `[ Close the answer ]`. The assistant suggests a change to its own instructions:

```screen
Needs you (1)
assistant for owner suggests a prompt for assistant. Nobody tried it
yet.
[ Look at it ] [ Try it ]
```

A suggestion changes nothing. Click `[ Look at it ]`:

```screen
Suggestion 1
Where it stands: not tried yet
It adds: When nobody is named for something,
say what the person can do about it.
```

Click `[ Try it ]`. The **trial** asks the model again, with the old instructions and with the
new ones, and compares both with your correction. It passes. Click `[ Put in force ]`. Only a
person can. Now ask again: Ctrl+G, `who mends the lift?`, Enter.

```screen
Nobody yet. [ calls ] says nothing about the lift. Open [ calls ] and
press "This is wrong..." to say who it should be.
```

Do what it says. Click `[ Close the answer ]`, then `calls`, then `[ This is wrong... ]`. Type
`Nobody comes for the lift.` Press Tab twice and type `lift`. Press Tab and type `lift company`:

```screen
┌─calls is wrong
│What is wrong with it: Nobody comes for the lift.
│What should be there: ‹ it should include this row ›
│Place: lift
│Who: lift company
│[ Say so ] [ Cancel ]
```

Click `[ Say so ]`:

```screen
owner said calls is wrong. caller keeps working it out; the correction is kept for it to learn from.
```

The helper needs a new rule. You cannot suggest one in the console yet
([#122](https://github.com/egao1980/demiurge/issues/122)). An agent can, in step 8.

## 7. Try a change in a draft

You see what would follow before you decide. Nobody has to work it out, and there is nothing to
undo.

What if the bathroom leaks too? Try it without changing the space. Click `Drafts`, then
`[ Open a draft... ]`. Type `If the bathroom leaks too` and press Enter.

A **draft** is a copy of the space to work in. On the right it lists what you can change. Click
`[ repairs ]`, then `[ Change it in the draft... ]`. Type `bathroom`, press Tab, and type `leak`:

```screen
┌─Change repairs in draft 1
│Place: bathroom
│Problem: leak
│[ ] Take out: kitchen leak
│[ ] Take out: lift stuck
│[ Save in the draft ] [ Cancel ]
```

Click `[ Save in the draft ]`, then `Back to draft 1`:

```screen
What it would change
[ repairs ] would change, by owner.
It adds: bathroom leak
What would follow from it
[ calls ] would say bathroom plumber ·
kitchen plumber (now kitchen plumber). caller
works it out.
```

![What the draft would change, and what would follow](tutorial/draft.png)

The helper worked in the draft. The space is as it was. Turn the mouse wheel over the right
side to see the rest, and click `[ Say it is ready... ]`. Type `One visit for both.` and press
Enter. Now you can accept it, turn it down, or ask for changes. Click `[ Accept ]`:

```screen
owner accepted it. It is in the space now.
It changed repairs.
```

Here you accept your own. An agent cannot accept its own draft. Click `Home`.

## 8. An agent from outside

The lift is still not solved. An agent finds the rule that is missing, and from then on the
space knows who to call.

While `start.ros` runs, the space also listens for one agent, called `visitor`. It is another
program, and knows the space only through a tool over MCP, the protocol by which agents call
tools. Ours is a script too. Leave the console open. In a **second terminal**, go to
`demiurge/tutorial` and type:

```start
cl-repo ros visit.ros my-house
```

Look at the console:

```screen
Needs you (2)
visitor asks your permission to change [ repairs ]: kitchen leak · lift
[ Allow ] [ Refuse ]
visitor suggests a rule for caller. Nobody tried it yet.
[ Look at it ] [ Try it ]
```

It read your correction and suggests a rule. It also wants to add a repair, and for that it has
to ask: the rules of your space say so, whatever the agent thinks. Click `[ Allow ]`. The second
terminal says:

```text visitor
I read repairs: 3 of them.
I read what is wrong with calls: Nobody comes for the lift.
I suggest a rule for that. It is proposed.
I ask to add a repair: the door does not close. Now I wait for the owner.
The owner said yes.
```

Now the rule. Click `[ Try it ]`, then `[ Look at it ]`:

```screen
Suggestion 2
Where it stands: passed its trial
visitor suggests this rule for caller:
(rule lift (:call ?place "lift company") :-
(:repair ?place "stuck"))
```

With this rule your correction comes out right. Click `[ Put in force ]`, then `[ Let the helpers work ]`, then `calls`:

```screen
It follows from [ repairs ] by the rules of
 Place     Who
 bathroom  plumber
 kitchen   plumber
 lift      lift company
```

The helper has learned it, and no model is asked. Click `History` for who did what:

```screen
owner put [ suggestion 2 ] in force.
owner tried [ suggestion 2 ]: it passed.
visitor concluded [ repairs ]: kitchen leak · lift stuck ·
owner allowed visitor to change [ repairs ]: kitchen leak · lift
visitor asked permission to change [ repairs ]: kitchen leak ·
visitor suggested a rule for caller: [ suggestion 2 ].
owner accepted [ draft 1 ]: If the bathroom leaks too
```

**Your own agent.** While the space is open, the file `my-house/visitor.json` has the address
and a token, in the form many MCP clients read. Give both to your agent, and it is `visitor`.
Its tool is called `space`. Both are new at each start.

## Before you use it for real

- **The token is a key.** Whoever has it is `visitor` in your space. Do not commit or send
  `visitor.json`. It goes when you end the console.
- **Only this machine.** The space listens on 127.0.0.1. The wire is not encrypted, so do not
  open it to a network ([#118](https://github.com/egao1980/demiurge/issues/118)).
- **No secrets in a space.** Everybody who may read an item sees it, models too, and the journal
  keeps what you take out.
- **One program for a space.** Do not open one directory twice at the same time. Nothing stops
  you yet ([#82](https://github.com/egao1980/demiurge/issues/82)).

**A real model.** The program asks any server that speaks the OpenAI API. It is set in the
environment, never in the manifest, and the key too:

```sh
export TUTORIAL_MODEL="the name of your model"
export OPENAI_BASE_URL="http://127.0.0.1:1234/v1"
```

```powershell
$env:TUTORIAL_MODEL = "the name of your model"
$env:OPENAI_BASE_URL = "http://127.0.0.1:1234/v1"
```

Put the key in `OPENAI_API_KEY` if your server wants one. It is sent to this machine and to
OpenAI, and to no other address. With a real model the words differ from those above, and what
your items say goes to that server. How well one does here has not been measured
([#189](https://github.com/egao1980/demiurge/issues/189)).

## Where to go next

- **[The demos](../demos)**, each with its output as text. Start with
  [the release desk](../demos/desk/README.md), where all parts do one job.
- **[The console](CONSOLE-PEOPLE.md)**: its words, and the exact term for each.
- **[The design](SPACES.md)**: what a space is, and why.
- **[The Lisp console](../demos/lisp-console/README.md)**, behind `[ Lisp ]`, when you want it.

What needs Lisp today: opening a space, a new tool, the choice of a model. What does not: items,
rules, who may do what, and all you did above.

If a step does not do what it says here, that is a fault:
[tell us](https://github.com/egao1980/demiurge/issues). The steps and the screens are run by a
test ([tutorial/](../tutorial)).
