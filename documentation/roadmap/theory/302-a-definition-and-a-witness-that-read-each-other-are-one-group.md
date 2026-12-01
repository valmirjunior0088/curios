# A definition and a witness that read each other are one group

**Not refined yet, and not designed.** A function that uses its own type's operator, beside the witness that gives the operator that function, is refused as a cycle. Every program met so far can be written another way, so this is a capability and nothing that breaks today. It may be worth having, and it is not a priority (decided by the user on 2026-12-01). What follows is what the tree shows, and no part of a design.

**Its next step is a bounded investigation.** Is such a pair one group, and if it is, who forms it? It ends in a theory decision with its stages, or in the reason the refusal stays. It waits on no other specification.

## What is missing

Definitions are grouped with definitions, and witnesses with witnesses, and neither with the other. [The reference](../../language.md#recursive-groups) says "Declarations that name one another are one group, joined by `and`", and a definition and a witness that name each other cannot be.

Over `induct Num: Type | zero() | succ(Num) end`, `let add(a: Num, b: Num) -> Num` whose `succ(n)` arm is `Num/succ(n + b)`, beside `satisfy Add(Num) { add = add }`, is refused as a declaration cycle (`curios-elab/src/elaborate/module/demand.rs`). So is an `add` that calls a helper whose body is `a + b`. Each is checked on standard input over the code of `de57b319a`, as is everything below that is said to be accepted or refused.

## What is written in its place

The refusal names two ways, and each is accepted for `add`:

- **The function is called by its name**, `add(n, b)` for `n + b`.
- **Its body is written in the witness**, which may read its own methods.

The second serves where the first cannot be written. Over `induct Rose: Type | node(List(Rose)) end`, a function that measures a tree measures its children through the list's witness, which asks for the tree's own. Apart from the witness, it is refused as a cycle. Written in the witness, with a definition after it that calls the method, it is accepted, and that definition is `total`. Where its argument does not descend, it is `partial`.

`/std/Nat`'s, `/std/Int`'s and `/std/Byte`'s `ord` call `lt` by its name, where `<` would read as the witness's own. [A concept holds its operations](../prelude/100-a-concept-holds-its-operations-and-its-laws-are-a-concept-over-it.md) gives `<` to `Cmp`, which holds `lt` and `le` alone, and keeps `ord` in `Ord`, so there `<` in an `ord` names no witness that names it. It also has the lemmas, which state their types by name today, named by a witness of the laws' own concept, which no operator resolves to.

## What is known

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

## Cases

None is known that neither way above can write. One not tried is a helper that is no method of the concept, is used elsewhere by its name, and reaches the witness through a container. Each case is added as it is met: the program, and what was written in its place.

## Retirement

This file is deleted once a decision groups the pair and the group has landed, or once one states why the refusal stays.
