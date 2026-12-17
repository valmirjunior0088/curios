# Declarations of two kinds that read each other are one group

**Not refined yet, and not designed.** `and` joins declarations of one kind, so two that name each other and are of two kinds are refused as a cycle: a function that uses its own type's operator, beside the witness that gives the operator that function; and an `induct`, a `struct` and a `concept`, any two of which hold each other. Every program met so far can be written another way, so this is a capability. It may be worth having, and it is not a priority (decided by the user on 2026-12-01 of the definition and the witness; the types were added on 2026-12-17). One thing is wrong today, the way out [the refusal of two types](#two-types) names. What follows is what the tree shows, and no part of a design.

**Its next step is a bounded investigation.** Which pairs of two kinds are one group, and who forms it? It ends in a theory decision with its stages, or in the reason each refusal stays. It waits on no other specification.

## What is missing

[The reference](../../language.md#recursive-groups) says "Declarations that name one another are one group, joined by `and`", and its table gives each kind a group of its own: definitions with definitions, witnesses with witnesses, and each of `induct`, `struct` and `concept` with its own. Two of two kinds that name each other cannot be one.

### A definition and a witness

Over `induct Num: Type | zero() | succ(Num) end`, `let add(a: Num, b: Num) -> Num` whose `succ(n)` arm is `Num/succ(n + b)`, beside `satisfy Add(Num) { add = add }`, is refused as a declaration cycle (`curios-elab/src/elaborate/module/demand.rs`). So is an `add` that calls a helper whose body is `a + b`. Each is checked on standard input over the code of `de57b319a`, as is everything said below of a definition and a witness to be accepted or refused.

### Two types

Over the code of `c7c19590d`, as is everything said below of two types, each pair is refused as a declaration cycle, and its control, the pair written as one kind and joined by `and`, is accepted:

| Pair | Refused | Control |
| --- | --- | --- |
| `induct` and `struct` | `induct Tree: Type \| leaf(Nat) \| node(Branch) end` beside `struct Branch: Type { children: List(Tree), }` | `Branch` an `induct` of one case |
| `struct` and `concept` | `struct Widget: Type { below: List({A: Type, d: Draw(A), x: A}), }` beside `concept Draw(A: Type): Type { draw(A) -> Widget, }` | `Draw` a `struct` of one field |
| `induct` and `concept` | `induct Prog: Type \| done() \| more(A: Type, run: Run(A), x: A) end` beside `concept Run(A: Type): Type { step(A) -> Prog, }` | `Run` an `induct` of one case |

**The refusal names a way out no program can take.** It says to "declare types and concepts that name one another as one group, `struct ... and ...` or `concept ... and ...`" (`Error::DeclarationCycle`, `curios-elab/src/error/display.rs`), whatever the kinds in the cycle are. Written for `Tree` and `Branch`, `and struct Branch` after the family and `and induct Tree` after the structure are each a syntax error. The arm knows each member as a former or a concept (`CycleMember`) and not which of `induct` and `struct` a former is. A report true today names the group only where the cycle is of one kind, and otherwise the ways below.

## What is written in its place

### For a definition and a witness

The refusal names two ways, and each is accepted for `add`:

- **The function is called by its name**, `add(n, b)` for `n + b`.
- **Its body is written in the witness**, which may read its own methods.

The second serves where the first cannot be written. Over `induct Rose: Type | node(List(Rose)) end`, a function that measures a tree measures its children through the list's witness, which asks for the tree's own. Apart from the witness, it is refused as a cycle. Written in the witness, with a definition after it that calls the method, it is accepted, and that definition is `total`. Where its argument does not descend, it is `partial`.

`/std/Nat`'s, `/std/Int`'s and `/std/Byte`'s `ord` call `lt` by its name. `<` is `Cmp`'s, which holds `lt` and `le` alone, and `ord` is `Ord`'s, so `<` in an `ord` names no witness that names it; and the laws that state their types by name are a witness of `Ord/Lawful`, which no operator resolves to.

### For two types

- **Both are written as one kind**, as the controls are. A structure written as a family of one case gives up its projections and its literal, and a concept written as a structure or a family is no concept, so nothing resolves its witnesses.
- **The structure takes the family as a parameter**: `struct BranchOf(T: Type): Type { label: Nat, children: List(T), }`, then `node(BranchOf(Tree))`, is accepted, and the two are no cycle. It does not serve a concept: over `struct WidgetOf(Draws: (Type) -> Type): Type { below: List({A: Type, d: Draws(A), x: A}), }`, a `Draw` whose method answers `WidgetOf(Draw)` is refused as `not strictly positive`.

So for a type and a concept that name each other, nothing is known that keeps the concept.

## What is known

### Of a definition and a witness

- **An operator is stored as a field of its witness.** `a + a` is the witness's field 0 applied to both, `(/witness~/std/ops/Add(/Num).0)(a, a)` in Curios/Core, so the cycle is in what is stored and not in how a name is found. Stored apart, the pair is refused by the certifier, as `no declaration registered for` the witness.

- **A unit can hold the pair as one group, and the certifier judges it.** Written in Curios/Core, a `let` and a witness joined by `and` are the recursive group that two definitions or two witnesses are. Asked by `wonder --name /add --core -`:

  | The group of `add` and its witness | `add` | A type that `add` computes |
  | --- | --- | --- |
  | `add` calls the witness's field at a smaller argument | total | accepted |
  | `add` calls it at the same argument | unfounded | refused |

- **The elaborator's group asks nothing of its members' kind.** `elaborate_members` (`curios-elab/src/elaborate/module.rs`) elaborates each signature, registers each member that is a witness, and then elaborates each body. This is read, and not run, since no text reaches it with members of both kinds.

- **The surface keeps the kinds apart.** A parsed item is `TopItem::Let` or `TopItem::Witness`, each a list of its own kind (`curios-surface/src/module.rs`), and each lowers to a `rec` item of the same `FlatLet`s (`curios-module/src/into_core/declaration.rs`). After `and`, `satisfy` is read as a definition's name, so `and satisfy Add(Num) { add = add }` is a syntax error.

- **[Concepts resolve with global coherence](../../design/surface/concepts-resolve-with-global-coherence.md)** decides that a declaration and a witness that each need the other "are refused together, by name". A group would leave resolution as it is, and scope no witness.

- **Haskell admits the pair ungrouped**: a module's top-level bindings and its instances' methods are one scope, checked after every signature is known ([Haskell 2010](https://www.haskell.org/onlinereport/haskell2010/), §4.5 and §4.3.2).

### Of two types

- **Core refuses a declaration of two kinds, and no reason is stated.** `Nominals` holds its entries to one kind by an assertion (`Nominals::held`, `curios-core/src/definitions.rs`), beside the one that they share a scheme. [A nominal declaration is held as its entries](../../../curios-core/README.md#a-nominal-declaration-is-held-as-its-entries) argues for the scheme and says nothing of the kind.

- **Each syntax keeps the kinds apart.** A parsed item is `TopItem::Induct`, `TopItem::Struct` or `TopItem::Concept`, each a list of its own kind, and Curios/Core's `CoreNominals` is the same, with a test that holds a group of two kinds to be no production (`a_group_of_two_kinds_is_no_production`, `curios-surface/src/parse/tests/core_text.rs`). An `induct` group closes with one `end` and a `struct`'s with its last `}`, so how a group of both is written is open.

- **The elaborator reads each entry by its own kind.** `elaborate_module_nominal` (`curios-elab/src/elaborate/module.rs`) puts every member in scope at its signature, elaborates each entry, and matches each on whether it is a family or a record; its cycle, its refusal of a family indexed by its group and its universe levels are read over all the entries together. This is read, and not run, since no text reaches it with entries of two kinds. Whether positivity and variance hold over such a declaration in both checkers is not read.

- **Lean mixes the two and Rocq does not.** Lean's `mutual` takes `inductive` and `structure` in one block since 4.15, and refuses mutually recursive classes ([its release notes](https://lean-lang.org/doc/reference/latest/releases/v4.15.0/)). Rocq takes mutually recursive records "provided that all of the types in the block are records" ([its reference](https://rocq-prover.org/doc/v9.1/refman/language/core/inductive.html)).

- **A family and a function its constructors read are another question.** `induct Code` with a case `pi(a: Code, b: (El(a)) -> Code)`, beside `let El(c: Code) -> Type`, is refused as a cycle too. That is induction-recursion, which would change what the theory admits and not only how a group is written, and it is no part of this specification.

## Cases

None is known of a definition and a witness that neither way above can write. One not tried is a helper that is no method of the concept, is used elsewhere by its name, and reaches the witness through a container. Of two types, the pairs above are probes, and no program that needs one has been met. Each case is added as it is met: the program, and what was written in its place.

## Retirement

This file is deleted once a decision groups each pair and the groups have landed, or states why a refusal stays, and the report of a cycle names no group that cannot be written.
