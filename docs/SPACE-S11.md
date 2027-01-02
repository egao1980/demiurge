# Learning through review, slice S11

Queue item: egao1980/demiurge#56. Design: [SPACES.md](SPACES.md), section 11.
Built on [SPACE-S5C.md](SPACE-S5C.md), [SPACE-S5E.md](SPACE-S5E.md),
[SPACE-S4.md](SPACE-S4.md) and [SPACE-S6.md](SPACE-S6.md).

What a person corrects and what an impasse was resolved with are **cases**. A
member turns cases into a **lesson**: a rule for an expert of kind `rules`, or a
skill for one of kind `agent`. A lesson changes nothing until it was tried on the
cases and somebody the policy trusts accepted it.

```toml
[[section]]
key = "rejections"        # keeps the corrections

[[section]]
key = "space/lesson"      # turns lessons on: the names of those that wait
```

```lisp
;; triage has no rule for it, so there is no verdict on the build
(space:correct-entry s "owner" :verdicts "It ran out of memory: give it more."
                     :expect '((:has (:build "ci-7" :action "more-memory"))))
(space:propose-rule s "claude-win" "triage"
                    "(rule memory (:verdict ?build \"more-memory\") :- (:incident ?build \"oom\"))"
                    :cases '("correction/1"))                     ; => 1
(demiurge/improve:trial-lesson s "claude-win" 1)                  ; => (... :state :passed ...)
(space:accept-lesson s "owner" 1)
(space:run-space s)                                               ; triage uses the rule
```

Demo with its transcript: [demos/learning](../demos/learning/README.md).

## Cases

`(learning-cases space &key expert)` → a list of plists, oldest first; with
`expert` those it can be tried on.

| Key | |
|---|---|
| `:case` | its name: `correction/<n>`, `impasse/<n>/<section>`, or `draft/<n>/<i>` |
| `:section` | the section it is about |
| `:given` | the sections the expert worked from, `((name value)...)` |
| `:text` | of an impasse: what was asked |
| `:expect` | what the section must hold |
| `:reason`, `:by` | why, and who said so |

**A correction.** `(correct-entry space member key reason &key expect)` is what the
console's "reject" does, as a function. An entry that somebody wrote leaves the
board; a derived one stays, because it follows from its inputs. It also takes a
section that is *not* there but should be, and then needs `expect`.

- `:given` is captured at the correction: later the inputs are others. It is left
  out, and the case can be tried on no expert, when an input changed since the
  entry was made or when MEMBER may not read one. Who may read `rejections` sees the
  inputs in it.
- It is a write of `rejections`, under the gate. So the operator rules say whose
  corrections count.

**A resolved impasse** gives one case for each section that was merged, with the text
of the impasse as the question and the value as the answer. Nobody may write a derived
section, so an impasse about one is settled by a correction and a rule. The correction
names the open impasse (`:impasse`).

**A draft that was turned down** (since 0.42.0) gives one for each section where an `agent` expert
answers and it is known what it had to work from, with `(:not value)` and the reason
([DRAFTS.md](DRAFTS.md), section 18). `case-readable-p` says who may see a case.

**Expectations**, all of which must hold: `(:is value)`, `(:not value)`,
`(:has entry)`, `(:lacks entry)`. A record in `:has` needs only the fields that matter. In a
text, `:has` looks for a part of it. Without `expect` a correction means `(:not value)`.

## A lesson

| Function | Needs the action | |
|---|---|---|
| `(propose-rule space member expert text &key cases replaces reason)` | `propose` | → its number. `replaces` is the name of a rule it takes the place of |
| `(propose-skill space member expert text &key cases reason)` | `propose` | → its number |
| `(propose-prompt space member text &key cases reason)` | `propose` | → its number. The whole prompt of the [assistant](ASSISTANT.md); only a person puts one in force |
| `(demiurge/improve:trial-lesson space member id &key trials wall-clock)` | `trial` | → the lesson |
| `(accept-lesson space member id)` | `accept` | → the lesson |
| `(reject-lesson space member id reason)` | `accept`; the author `propose` | |
| `(retire-lesson space member id reason)` | `accept` | an accepted one is taken back |

The resource of all of them is `space/learned/<expert>`. The owner may; for others:

```lisp
(permit :id agents-propose :action propose :resource "space/learned/*" :when (role agent))
(permit :id agents-try :action trial :resource "space/learned/*" :when (role agent))
(ask :id agents-ask :action accept :resource "space/learned/*" :when (role agent))
```

With `ask` the acceptance waits under Requests in the console like any other.

- **Nobody but a person accepts a lesson of their own.** That is a rule of the
  instance: an operator rule cannot lift it.
- Each lesson cites at least one case its expert can be tried on.
- A rule is checked as at load: it may use what its expert watches and derive what it
  keeps, its name is free, and the program stays safe and stratified. Else
  `lesson-error`, and nothing is recorded.
- The same lesson is not proposed twice: `lesson-repeated`, with what became of it.

`(space-lessons space &key state expert)` lists them, oldest first: `:entry :id :kind
:expert :text :replaces :cases :reason :by :state :trial :decided-by :note`. Each is the
section `space/lesson/<n>`. Only the instance writes there, and in
`space/learned/<expert>`, what is in force.

| `:state` | |
|---|---|
| `:proposed` | not tried |
| `:passed` | it may be accepted |
| `:failed` | `:failed` in `:trial` has the cases, each with `:why`, `:expect` and `:got`. It stays on the board |
| `:accepted` | in force |
| `:rejected`, `:retired` | `:decided-by` and `:note` say who and why |

## The trial

`demiurge/improve` runs the expert twice on **every** case it can be tried on, not
only on those the lesson cites: as it is, and with the lesson. `eval-protocol` scores
the answers. The board is not touched.

- A rule: both programs over `:given`. Deterministic.
- A skill: the model and the instructions of the agent, `trials` times, on no board and
  with no memory (`demiurge:try-agent-ks`). It is offered the tools of its catalogue that
  have no side effects, and none of its own, of an MCP peer or of a handoff.

Rules over the scores give the verdict. The lesson fails when

- `:refuted`: a case it cites does not come out as expected, in any of the trials;
- `:regression`: another case comes out worse than without it;
- it improves none of the cases it cites.

A trial is for the cases and the lessons in force at that time. After another
correction, or when another lesson was accepted, `accept-lesson` signals
`lesson-not-trialled` and the lesson has to be tried again.

`(try-lesson space member id function)` is the part of it in `demiurge/space`: the
gate, the cases, the verdict and the record. `function` gets the lesson and the cases and
returns the scores, `((:case name :before score :after score :got value)...)`.

## In force

- **A rule** joins those of the rules file, which is not changed. `:because` of a
  conclusion names it. Names say which rule is replaced; when the replacing lesson is
  retired, the replaced rule is back.
- **A skill** is put before the context of each turn of its expert, whatever
  harness runs it, so it is in the receipt of the turn (`harness-turns`).
- All of it is in the journal and survives close and open. When a learned rule does
  not fit a manifest or a rules file that was changed by hand, the expert concludes
  nothing and the error is in `blackboard-protocol:blackboard-errors`, until the lesson is
  retired.

**In a draft only.** `(open-draft … :lessons '(3))` puts a lesson that is not decided in force in
a draft, for who may `trial` it. That is no trial and accepts nothing.

## Over the tool `space`

Since 0.28.0 (#116) a member does all of it over MCP: the ops `correct`, `cases`, `propose`,
`trial`, `accept`, `reject`, `retire` and `lessons`
([SPACE-S2.md](SPACE-S2.md#2-the-tool-space)). Each calls the function of this page as the
member the token names, so the gate decides, and an `ask` waits for a person like any other.

- `propose` makes a rule for an expert of kind `rules`, a skill for one of kind `agent` and a
  prompt for the assistant.
  `cases` is a list of names, as the op `cases` gives them. `expect` of `correct` is the
  text of a list of expectations.
- `trial` answers with the verdict: `passed`, the scores of each case without and with the
  lesson, and in `failed` what went wrong, what was expected and what came instead.
  `trials` is for a skill, from 1 to 20; `timeout` is in seconds, 300 when it is left out.
- A lesson that does not fit, was not tried or was proposed before is a tool error with the
  text of the condition.
- Who may not read a lesson is answered as if there were none. Who may act on it and not
  read it is told its number and state.
- Without tokens nobody accepts a lesson of their own: whoever reaches the port would be
  that person.

## In the console

A space with the section `space/lesson` has the tab **Lessons**, with the number of those
that wait. A lesson shows its text, its cases, the scores of its trial and why a case
failed, and the buttons of its state: Try, Accept, Reject, Retire. The commands are in
[SPACE-S6.md](SPACE-S6.md#commands). `reject-entry` takes `expect`, so a correction made
there says what should be on the board, also when nothing is there.

Demo with its film: [demos/lessons](../demos/lessons/README.md).

## Conditions

`lesson-error` (`lesson-error-id`, `lesson-error-reason`), a `space-error`, and below it
`lesson-not-trialled` and `lesson-repeated`.

## Not here

- Writing the rule from the case without a model (Soar's chunking), and rating rules for the
  control board learned from ties.
- Proposing a lesson in the console, and a list of the cases there: an agent does it over
  the tool, a person with `propose-rule`.
- Lessons for experts of other kinds, for checkers and for operator policies.
  `accept-policy` is as it was.
- A skill trial over another harness: it always asks the model in this process, since
  nothing restricts what an ACP agent does.
