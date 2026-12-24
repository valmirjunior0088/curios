# Declarations of two kinds that read each other are one group

**Not refined yet, and not designed.** An `induct`, a `struct` and a `concept`, any two of which hold each other, are refused as a cycle: Core holds a declaration to one kind. Every program met so far can be written another way, so this is a capability. It may be worth having, and it is not a priority (the types were added on 2026-12-17, under what the user decided on 2026-12-01 of a definition and its witness). How such declarations are found with nothing written, the report of a cycle that names a way out no program can take, and a definition beside the witness it reads are [Only a declaration recurses, and the compiler finds which](../surface/101-only-a-declaration-recurses-and-the-compiler-finds-which.md)'s. What follows is what the tree shows, and no part of a design.

**Its next step is a bounded investigation.** Which pairs of types are one group, and what does Core hold of one? It ends in a theory decision with its stages, or in the reason each refusal stays. Its delivery waits on that specification's first stage, by which the compiler finds what recurses.

## What is missing

[The reference](../../language.md#recursive-groups) says "Declarations that name one another are one group, joined by `and`", and its table gives each of `induct`, `struct` and `concept` a group of its own. Two types of two kinds that name each other cannot be one.

Over the code of `c7c19590d`, as is everything said below, each pair is refused as a declaration cycle, and its control, the pair written as one kind and joined by `and`, is accepted:

| Pair | Refused | Control |
| --- | --- | --- |
| `induct` and `struct` | `induct Tree: Type \| leaf(Nat) \| node(Branch) end` beside `struct Branch: Type { children: List(Tree), }` | `Branch` an `induct` of one case |
| `struct` and `concept` | `struct Widget: Type { below: List({A: Type, d: Draw(A), x: A}), }` beside `concept Draw(A: Type): Type { draw(A) -> Widget, }` | `Draw` a `struct` of one field |
| `induct` and `concept` | `induct Prog: Type \| done() \| more(A: Type, run: Run(A), x: A) end` beside `concept Run(A: Type): Type { step(A) -> Prog, }` | `Run` an `induct` of one case |

## What is written in its place

- **Both are written as one kind**, as the controls are. A structure written as a family of one case gives up its projections and its literal, and a concept written as a structure or a family is no concept, so nothing resolves its witnesses.
- **The structure takes the family as a parameter**: `struct BranchOf(T: Type): Type { label: Nat, children: List(T), }`, then `node(BranchOf(Tree))`, is accepted, and the two are no cycle. It does not serve a concept: over `struct WidgetOf(Draws: (Type) -> Type): Type { below: List({A: Type, d: Draws(A), x: A}), }`, a `Draw` whose method answers `WidgetOf(Draw)` is refused as `not strictly positive`.

So for a type and a concept that name each other, nothing is known that keeps the concept.

## What is known

- **Core refuses a declaration of two kinds, and no reason is stated.** `Nominals` holds its entries to one kind by an assertion (`Nominals::held`, `curios-core/src/definitions.rs`), beside the one that they share a scheme. [A nominal declaration is held as its entries](../../../curios-core/README.md#a-nominal-declaration-is-held-as-its-entries) argues for the scheme and says nothing of the kind.

- **Curios/Core's text keeps the kinds apart.** `CoreNominals` is a list of one kind, with a test that holds a group of two kinds to be no production (`a_group_of_two_kinds_is_no_production`, `curios-surface/src/parse/tests/core_text.rs`).

- **The elaborator reads each entry by its own kind.** `elaborate_module_nominal` (`curios-elab/src/elaborate/module.rs`) puts every member in scope at its signature, elaborates each entry, and matches each on whether it is a family or a record; its cycle, its refusal of a family indexed by its group and its universe levels are read over all the entries together. This is read, and not run, since no text reaches it with entries of two kinds. Whether positivity and variance hold over such a declaration in both checkers is not read.

- **Lean mixes the two and Rocq does not.** Lean's `mutual` takes `inductive` and `structure` in one block since 4.15, and refuses mutually recursive classes ([its release notes](https://lean-lang.org/doc/reference/latest/releases/v4.15.0/)). Rocq takes mutually recursive records "provided that all of the types in the block are records" ([its reference](https://rocq-prover.org/doc/v9.1/refman/language/core/inductive.html)).

- **A family and a function its constructors read are another question.** `induct Code` with a case `pi(a: Code, b: (El(a)) -> Code)`, beside `let El(c: Code) -> Type`, is refused as a cycle too. That is induction-recursion, which would change what the theory admits and not only how a group is written, and it is no part of this specification.

## Cases

The pairs above are probes, and no program that needs one has been met. Each case is added as it is met: the program, and what was written in its place.

## Retirement

This file is deleted once a decision groups each pair of types and the groups have landed, or states why a refusal stays.
