# Constraints and optimize: experts and checkers that solve, slice S12

Queue item: egao1980/demiurge#96. Design: [SPACES.md](SPACES.md), section 5.
Built on [SPACE-S5C.md](SPACE-S5C.md) (sections as facts) and
[SPACE-S5F.md](SPACE-S5F.md) (checkers). Since demiurge 0.21.0.

A schedule, an assignment or a cheapest mix is found by a solver from rules in a
file. The space's author writes no Lisp. The same rules check what an agent
proposes.

```toml
[[section]]
key = "schedule"
relation = "at"
fields = ["task", "slot"]

[[expert]]
name = "planner"
kind = "constraints"
roles = ["solver"]                     # the operator rules must let it write
rules = "rules/schedule.dl"
watch = ["tasks", "slots", "order"]
sections = ["schedule"]
reason = "schedule/conflict"           # why there is none; default expert.planner/reason

[[checker]]
name = "fits"                          # for a section with the relation "at"
constraints = "rules/schedule.dl"
watch = ["tasks", "slots", "order"]
```

```lisp
;; rules/schedule.dl
(rule one-slot (choice 1 1 (each (:at ?task ?slot) (:slot ?slot))) :- (:task ?task ?who))
(rule one-at-a-time :- (:at ?a ?slot) (:at ?b ?slot) (:task ?a ?who) (:task ?b ?who) (< ?a ?b))
(rule in-order :- (:before ?a ?b) (:at ?a ?s) (:at ?b ?r) (>= ?s ?r))
```

Demo with its transcript: [demos/solvers](../demos/solvers/README.md).

## Kind `constraints`

The file has three kinds of rules, in the syntax of `logic-protocol`:

| Rule | Says |
|---|---|
| `(rule [NAME] HEAD :- LITERAL...)` | a fact that follows, as in S5c |
| `(rule [NAME] (choice LOW HIGH ELEMENT...) :- LITERAL...)` | at least `LOW` and at most `HIGH` of the elements are chosen; NIL is no bound. An element is an atom or `(each ATOM LITERAL...)`, the atom for each way the literals hold |
| `(rule NAME :- LITERAL...)` | a constraint: these do not hold together. It needs a name, for the reasons |

- A section of `sections` has a relation that a choice chooses, or one that follows
  from what was chosen.
- A choice reads no chosen relation, and neither a choice nor a constraint reads what
  follows from one. Weights are for `optimize`.
- **Solver:** `logic-protocol/choices` with the Datalog backend for what follows and
  `sat-backend-cdcl` for the choice. SAT and not ASP: there is no ASP backend of
  `logic-protocol` yet, and this part of ASP needs none. Its answers are those ASP
  gives, so the files stay valid when there is one.

## Kind `optimize`

The rules of the file derive a problem, in the vocabulary of
`optimize-protocol/logic`, and read its answer:

| Relation | Is |
|---|---|
| `(:variable N K [KIND])` | a variable, named by two constants; `:real`, `:integer` or `:boolean`. It has no bounds of its own |
| `(:row F K REL RHS [LEVEL [WEIGHT]])` | a row: its terms `:<=`, `:>=` or `:=` a number; with a level it is a wish |
| `(:term F K N J C)` | `C` times the variable `N J` in the row `F K`; terms add |
| `(:minimize N K C)` or `(:maximize N K C)` | `C` times the variable `N K` in the objective; with neither, any answer that holds |
| `(:value N K V)`, `(:total V)` | the answer: read by the rules for `sections`, derived by none |

```lisp
(rule hours (:variable "hours" ?m) :- (:machine ?m ?price ?speed ?free))
(rule price (:minimize "hours" ?m ?price) :- (:machine ?m ?price ?speed ?free))
(rule rent (:rent ?m ?h) :- (:value "hours" ?m ?h) (> ?h 0))
```

There is no arithmetic in rules: a coefficient is a field of a section or a constant.

- `backend = "highs"`: a backend of `optimize-protocol`, registered by the instance with
  `(space:register-optimize-backend "highs" function)`, a function of no arguments.
  Without the key it is the exact simplex, which also takes integer variables.
- **Good enough is decided by rules**, `optimize-protocol/acceptance`, for every
  backend and never by a tolerance here. Without `accept` they are its default
  criteria: there is an answer and it contradicts no row, within what it is accurate
  to. `accept = "rules/good.dl"` adds rules to them, `(rule HEAD)` for a fact of theirs
  such as `(:strict :row)`, and at most one `(goal G)` in place of their goal. They may
  read the watched sections, and the names of variables and rows as
  `(:variable-name X N K)` and `(:row-name X F K)`:

```lisp
(rule (:at-most :objective 0 ?limit) :- (:budget ?limit))    ; what it is for
```

- A best answer that is not good enough is no answer.

## What both keep

- One answer, in `sections`, all written as one update; or none there and the reasons in
  the section `reason`. Never both. With nothing to solve there is neither.
- All are derived sections (S5a): only the expert writes them, and its role must permit
  it, the reason too.
- It runs when a watched section is written or removed, as an expert of kind `rules`. A
  missing section has no facts.
- **No lock is held** while it solves. When an input changed meanwhile the answer is not
  written, and the expert runs again. Until then the board has the answer to the earlier
  facts, and `stale-entries` names it, as for every derived entry.
- `budget = 100000` bounds each search: decisions of the SAT solver, steps of the
  optimizer. Not a time: the same facts end the same way.
- When the facts cannot be read or a rule fails, all its sections are removed, and the
  error is in `blackboard-protocol:blackboard-errors`.
- After a reopen the next `run-space` solves again. An answer that did not change is not
  written again. With a registered `backend` it solves only when the facts, the rules or the
  `:version` of the backend are others than for the answer that is there
  ([S5a](SPACE-S5A.md), since 0.47.0).

## The reasons

A list of plists with `:reason`:

| `:reason` | More |
|---|---|
| `"conflict"` | `:constraint`, `:because`: one entry for each rule instance or row of a core, which cannot hold together and would without any of them |
| `"not-accepted"` | `:constraint` with `:limit` and `:got`, one for each row, value or objective outside a limit; else the criterion that failed, with the explanation as lines in `:because` |
| `"unbounded"` | |
| `"out-of-budget"` | `:budget` |

`:constraint` is the name of a rule; of a row or variable its two names, `"free mac"`.
`:because` has facts as texts, `("task" "ship" "bob")`; `("not" ...)` is one that is not
there. Under a `budget` a core may have more than is needed, or there is only the word.

A section `reason` declared with a relation and fields `["reason", "constraint"]` is
facts, so a `rules` expert can act on it.

## Justification

`entry-justification` has the origin `:derived`, in `:from` the sections the program reads,
and in `:because` each entry with the rule that allowed it and its facts. And, new:

- `:program`, the rules file;
- `:answer`, what the solver said: `:status`, and `:constraints`, the names of those that
  hold; or `:objective`, `:accuracy`, `:backend` and `:accepted-by`, the criteria.

## Checkers

A `[[checker]]` has one of `function` (S5f), `constraints` and `problem`. `watch` is its
input; its sections, and those that name the checker, need a `relation`.

- `constraints`: the proposal is taken as what was chosen. When no choice of the file has
  its relation, it is given facts, and the constraints alone decide.
- `problem`, with or without `accept`: the rules derive `:value` from the proposal. It is
  judged as an inexact answer, so a number may miss a row by the default accuracy. It need
  not be the best.

The counterexample is a list of reasons, as above, and:

| `:reason` | Means |
|---|---|
| `"violated"` | the constraint is broken by the facts in `:because` |
| `"not-allowed"` | no choice has these entries; or they are values of no variable, or two of one |
| `"incomplete"` | these variables have no value |

Of several broken constraints one is named.

## Determinism

The same facts give the same answer, whatever was on the board before and in whatever
order they were written: facts are sorted, every solve starts anew, the exact backends use
neither chance nor time. It may be another of several solutions after an update of a
solver. A registered backend answers for itself: HiGHS gives the same answer on one
machine, and may differ in the last digits on another.

## Checked at load

Each is a `space-manifest-error`: what S5c checks of a rules file; a file with no choice, a
constraint with no name, a chosen relation that is watched; no rule for `:variable`, both
senses of an objective, a problem that reads its answer, a rule that derives the answer
(a checker's must derive `:value`); acceptance rules that cannot be used; a backend that
is not registered; `reason` with no `[[section]]`; a key of another kind;
`on-handoff` and `on-impasse`; a checker with none or two of its three keys.

## Needed in the libraries

| Library | New |
|---|---|
| sat-protocol 0.9.0 | `unsat-core :budget` (sat-protocol#30) |
| logic-protocol 0.11.0 | `logic-protocol/choices`, and `(each ATOM LITERAL...)` in a choice (logic-protocol#42) |
| optimize-protocol 0.14.0 | `:budget` for the core of a session (optimize-protocol#42) |

## Not here

- An objective in a constraint program (weak constraints), and sums in a constraint: use
  `optimize` with Boolean variables.
- Keeping as much as possible of the last answer.
- Solving again only for what changed: each solve starts from the facts.
- No answer as an impasse ([S5e](SPACE-S5E.md)): declare the wanted section as a goal.
