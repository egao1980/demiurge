# Rules experts, facts and retraction, slice S5c

Queue item: egao1980/demiurge#61. Design: [SPACES.md](SPACES.md), sections 5
and 11. Built on [SPACE-S5A.md](SPACE-S5A.md) and [SPACE-S5B.md](SPACE-S5B.md).

An expert of kind `rules` runs a Datalog program (`logic-protocol`) over the
facts of the sections it watches and keeps its result sections current. A
conclusion is there as long as the facts give it, and is retracted when they do
not. No model is involved.

```toml
[[section]]
key = "collab/reservations"
relation = "reservation"                 # its entries are facts of this relation
fields = ["system", "version", "lane"]   # the arguments, in this order

[[section]]
key = "clashes"
relation = "clash"
fields = ["system", "version", "first", "second"]

[[expert]]
name = "clash-finder"
kind = "rules"
roles = ["deriver"]                      # the operator rules must let it write clashes
rules = "rules/clashes.dl"
watch = ["collab/reservations"]
sections = ["clashes"]
```

```lisp
;; rules/clashes.dl
(rule one-lane-per-version (:clash ?system ?version ?a ?b)
      :- (:reservation ?system ?version ?a) (:reservation ?system ?version ?b) (< ?a ?b))
```

```lisp
(space:space-write s "owner" :collab/reservations
                   '((:system "demiurge" :version "0.9.0" :lane "mac")
                     (:system "demiurge" :version "0.9.0" :lane "win")))
(space:run-space s)
(space:space-read s "owner" :clashes)
;; => ((:system "demiurge" :version "0.9.0" :first "mac" :second "win"))
(getf (space:entry-justification s :clashes) :because)
;; => ((:fact ("clash" "demiurge" "0.9.0" "mac" "win") :rules ("one-lane-per-version")
;;      :facts (("reservation" "demiurge" "0.9.0" "mac") ("reservation" "demiurge" "0.9.0" "win"))))
(space:space-query s "owner" '(:reservation ?system ?version "win"))
;; => (((?system . "demiurge") (?version . "0.9.0")))
```

## Sections as facts

`relation` and `fields` of a `[[section]]` say how its entries are facts. The
same declaration is read both ways: a section is projected to facts, and the
facts an expert derives are written as entries.

| Section | Value | Facts |
|---|---|---|
| with `fields` | a record, or a list of them | one per record, an argument per field |
| without | a constant, or a list of them | one per constant |

- A record is a plist or a hash table. Field names match without regard to case.
  Other fields are not seen. A missing field, and NIL, is the constant `:none`.
- A constant is a string, a real number or a symbol. A float is read exactly, as
  a rational.
- Anything else in a field is a `section-projection-error`.
- A section that is not on the board has no facts.
- Two sections may have one relation, with the same fields.
- `section-relation`, `section-fields`, and `:relations` in `:space/manifest`, a
  list of `(:section key :relation name :fields names)` for the sections the
  reader may read.

Relations are keywords in Lisp and in a rules file. So a relation is the same one
in every package.

## The rules file

`(rule NAME HEAD :- LITERAL...)`: a rule of `logic-protocol` with an optional
name, a symbol or a string. Without one it has the name of the relation it
derives. Negation, comparisons and aggregates are those of `logic-protocol`.
Strings and keywords are constants; another symbol is an error.

The file is read with the Lisp reader and `*read-eval*` off.

## What the expert keeps

- Each section of `sections` holds the facts of its relation, sorted: a list of
  plists, or of constants when it has no `fields`. It is a derived section
  (S5a): only its expert writes it.
- No such fact: the section is removed. So an expert that watches it, and a
  reader, sees a conclusion or nothing.
- The expert runs when a watched section is written or removed. A watched section
  may be missing: a rule can say `not`.
- The program is kept between the runs and gets what changed (`update`).
- When a watched section cannot be projected, the rules run out of their budget
  or a write is refused, all its sections are removed. The error is in
  `blackboard-protocol:blackboard-errors`.
- The sections are written one after the other, not as one update.
- After opening a space the next `run-space` brings them up to date. What did not
  change is not written again.

## Why

The origin is `:derived`. `:from` has the watched entries that the rules used
read, those read by a `not` or an aggregate too. `:because` has for each
conclusion one proof, as texts: `:fact`, `:rules` (the one that gave the fact is
the first) and `:facts`, the facts it starts from. It is in the journal event
like the rest, so it says why the entry was written, also when the rules file is
another one now.

## What rested on it

`(stale-entries space &key author)` → the names of the entries that rest, by
`:from`, by `:support` or by what a checker of theirs read ([S5f](SPACE-S5F.md)),
on an entry that was written again or is gone, or on a stale one. With `author` only those a member wrote: its work list.

- This is computed, not written: nothing on the board changes, and it is right
  after a reopen. What an agent or a person wrote is theirs to withdraw.
- The author writes the entry again, with its support, and it is not stale.
- A derived entry is stale from the change until its expert ran.
- The unit is the entry. When one conclusion of a section goes and another stays,
  what rests on that section is stale.

## Queries

`(space-query space member pattern &key limit)` → the solutions, a list of alists
from variable to value, as `logic-protocol:query` gives them. The pattern is an
atom, or `(and LITERAL...)`, over the relations of all declared sections, derived
ones too.

- The member must be allowed to read every section with a relation the pattern
  names: else `space-forbidden`. Leaving a section out would make `not` lie.
- A relation no section has, or a wrong number of arguments, is an
  `invalid-space-query`.

## Checked at load

Each is a `space-manifest-error`: `fields` without `relation`, a reserved
relation name, two sections with one relation and other fields; no `rules`, no
`watch` or no `sections`; a file that does not exist or read, an unsafe or
unstratifiable rule, a rule that derives a watched relation; a relation in a rule
that is neither watched nor derived, or has the wrong number of arguments; a
watched or derived section that is not declared or has no relation; a derived
section with a merge rule or with no rule for it, or that another expert derives;
`sections` on an expert of another kind; and sections derived from each other in
a circle, through experts of any kind.

## Not here

- Operations of the MCP tool `space` for a query and for stale entries.
- Sections as the facts of the operator policy: the gate has its own.
- Marking a stale entry on the board, so that an expert can watch for it.
- A justification per conclusion that other entries can cite: the unit is the
  section.
- Sharing one set of facts between the experts of a space: each keeps its own.
- Choosing what runs next from the rules: [S5d](SPACE-S5D.md).

Demo: [demos/rules](../demos/rules/README.md).
