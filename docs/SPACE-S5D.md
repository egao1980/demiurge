# The control board, slice S5d

Queue item: egao1980/demiurge#62. Design: [SPACES.md](SPACES.md), sections 5
and 11. Built on [SPACE-S5B.md](SPACE-S5B.md) and [SPACE-S5C.md](SPACE-S5C.md).
Since demiurge 0.14.0.

Several experts may have something to do. Which one is next is decided by rules
over sections of the board, and the board says why. A person changes how a space
works by writing a section.

```toml
[[section]]
key = "space/control/strategy"

[[section]]
key = "space/control/focus"
```

```lisp
;; "tests" and "docs" both wait
(space:space-write s "owner" :space/control/focus '("docs"))
(space:run-space s)                     ; docs runs first
(space:why-ran s "docs")
;; => (:chosen "docs on plan" :expert "docs" :section "plan"
;;     :over ("tests on plan") :by ("focus") :tied () :event 12
;;     :from ((:entry "space/control/focus" :event 9 :current t))
;;     :because ((:fact ("beats" "docs on plan" "tests on plan" "focus")
;;                :rules ("first-difference" "focus" "in-focus")
;;                :facts (("about" "docs on plan" "docs") ("focus" "docs") ...))))
```

## The sections

A space has those of the four that its manifest declares. With none of them
everything is as before: the agenda order, and no record.

| Section | Entries | Says |
|---|---|---|
| `space/control/strategy` | `(:rank 1 :by "focus")`, ... | which criteria count, the lowest rank first |
| `space/control/focus` | `"docs"`, ... | what matters now: an expert, a section, or a level |
| `space/control/handoff` | `(:to "worker")`, ... | which expert is next. Other fields, such as `:why`, are kept |
| `space/control/rating` | a text in the syntax of a rules file | criteria of the space's own |

- They are ordinary sections: the gate, an author, a history, a justification,
  support, queries. The operator rules must permit a write, the owner has it. The
  rest of `space/` stays the instance's.
- The first three have the relations `strategy` (`rank`, `by`), `focus` and
  `handoff` (`to`), so an expert of kind `rules` can keep them: a **control
  expert**. Then nobody else writes them.
- They may have `checkers` ([S5f](SPACE-S5F.md)) and a `level`. The instance sets
  `schema`, `merge`, `relation` and `fields`.
- A **proposal** that is not accepted yet steers nothing: the choice reads the
  board, and a proposal is beside it. It counts from the moment it is accepted.
- A value that is no such entry, and rating rules that do not read or cannot be
  used, are a `section-schema-error`, with the reason in
  `section-schema-error-reason`. Nothing is written.

## The choice

Each time the scheduler can start an activation and more than one waits, the
rules are asked. Candidate A goes before B when a criterion of the strategy
prefers A to B and no criterion of the same or a lower rank prefers B to A.

| Criterion | Prefers |
|---|---|
| `control` | an expert that keeps a control section |
| `handoff` | an expert that a handoff names |
| `focus` | an expert in focus: its name, the section that woke it, a section it keeps, or the level of one of these |
| `priority` | the higher priority of its knowledge source |
| `recency` | the section that woke it was written later |
| `specificity` | it watches more sections |

- With no strategy on the board it is `control`, `handoff`, `focus`, `priority`.
- Candidates that no other one beats are equal: the agenda order decides.
- Nothing is interrupted. A change of focus counts from the next choice on.

Rating rules derive `(:better CRITERION ?a ?b)`, and the strategy names the
criterion:

```lisp
(rule cheap-first (:better "cheap" ?a ?b)
      :- (:expert ?a "lint") (:expert ?b ?other) (/= ?other "lint"))
```

They may read `:pending id`, `:expert id name`, `:trigger id section`,
`:about id name`, `:controls id`, `:priority id n`, `:recency id event`,
`:specificity id n`, the relations of the three sections, and what they derive
themselves.

## Handoff

`on-handoff = true` on an `[[expert]]`: it runs only while a handoff names it.
So a model runs only when the control board says so.

- It needs `space/control/handoff` in the manifest. An expert of kind `function`
  or `rules` cannot have it: a derived section follows its inputs.
- It runs when what it watches is there and the handoff names it, whichever is
  written last. The handoff stays until somebody writes another or removes it.

## Why

The instance writes each choice to `space/control/choice` before the activation
starts. Nobody else writes it and no expert watches it. An expert with
`on-handoff` that runs without a choice, because nothing else waited, is recorded
there too.

- `(why-ran space)`: the last one. `(why-ran space "docs")`: the last one of that
  expert. `(why-ran space 12)`: the one of that journal event. NIL: there was no
  choice, the activation was the only one that waited.
- `entry-justification` of `space/control/choice` has the same reasons.
- All of it is in the journal: strategy, focus and choices survive close and open.
- Who may read it is for the operator rules. It names the experts and the
  sections that woke them.

## Not here

- A tie as an impasse, for a model or a person: [S5e](SPACE-S5E.md). So is the
  section `space/control/goal`.
- Facts of other sections in the rating rules: a control expert turns them into a
  focus or a handoff.
- Bounding the agenda: each choice looks at all that waits.
- `why-ran` in the MCP tool `space`: #78.

Demo: [demos/control](../demos/control/README.md).
