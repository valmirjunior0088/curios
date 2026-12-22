# A group is whole declarations joined by `and`

**Adopted.** A group is written as its members, each a whole declaration as it would stand alone, with `and` where the declaration before it would close: after a definition's body in place of its `;`, and after a type's `end` or a type's or a witness's `}`. The last member closes as it would alone. What it buys: one spelling where [the reference](../../language.md#recursive-groups) has five; a later member that carries its own `pub`, its own keyword and its own documentation as every declaration does; a member that begins where an item begins, so parsing resumes at it; a group of two kinds that can be written; and, of those, a definition and the witness it reads admitted as one group (decided by the user on 2026-12-18). Two types of two kinds stay [Declarations of two kinds that read each other are one group](../theory/302-declarations-of-two-kinds-that-read-each-other-are-one-group.md)'s, which this gives a spelling.

**Its next step is a delivery**: stage 1.

## What is wrong today

- **One rule has five spellings.** A later member is `and name: T = …` in a local group, `pub and name …` at the top level, a head and its cases under one shared `end` in an `induct`, a whole declaration less its keyword in a `struct` or a `concept`, and a whole witness less `satisfy`. What closes the group differs with them: one `;`, one `end`, or the last member's `}`.
- **A later member is not a declaration.** It has no keyword, its `pub` stands before `and`, and an `induct`'s member has no `end` of its own, so nothing that reads an item reads one: after a first member the parser could not read, `pub and b: /std/Nat = 2;` is no place to resume at (`begins_item`, `curios-surface/src/resume.rs`), so `b` is lost with that member, and a declaration that reads it is told that `b` is not in scope.
- **A group of two kinds cannot be written.** After `and`, a keyword is read as a name, so `and struct Branch` after a family and `and satisfy Add(Num) { add = add }` after a definition are syntax errors. A parsed group is a list of one kind (`TopItem::Let`, `Induct`, `Struct`, `Concept`, `Witness`, `curios-surface/src/module.rs`), and a definition's and a witness's each lower to a `rec` item of the same `FlatLet`s (`curios-module/src/into_core/declaration.rs`).
- **The refusal of a cycle names a way out no program can take.** It says to "declare types and concepts that name one another as one group, `struct ... and ...` or `concept ... and ...`" (`Error::DeclarationCycle`, `curios-elab/src/error/display.rs`), whatever the kinds in the cycle are. The arm knows each member as a former or a concept (`CycleMember`) and not which of `induct` and `struct` a former is.
- **A definition and the witness it reads are refused as a cycle.** Over `induct Num: Type | zero() | succ(Num) end`, `let add(a: Num, b: Num) -> Num` whose `succ(n)` arm is `Num/succ(n + b)`, beside `satisfy Add(Num) { add = add }`, is refused as a declaration cycle (`curios-elab/src/elaborate/module/demand.rs`). So is an `add` that calls a helper whose body is `a + b`. Each is checked on standard input over the code of `de57b319a`, as is everything said below of a definition and a witness to be accepted or refused.

## What is written in its place today

The refusal of a definition and a witness names two ways, and each is accepted for `add`:

- **The function is called by its name**, `add(n, b)` for `n + b`.
- **Its body is written in the witness**, which may read its own methods.

The second serves where the first cannot be written. Over `induct Rose: Type | node(List(Rose)) end`, a function that measures a tree measures its children through the list's witness, which asks for the tree's own. Apart from the witness, it is refused as a cycle. Written in the witness, with a definition after it that calls the method, it is accepted, and that definition is `total`. Where its argument does not descend, it is `partial`.

`/std/Nat`'s, `/std/Int`'s and `/std/Byte`'s `ord` call `lt` by its name. `<` is `Cmp`'s, which holds `lt` and `le` alone, and `ord` is `Ord`'s, so `<` in an `ord` names no witness that names it; and the laws that state their types by name are a witness of `Ord/Lawful`, which no operator resolves to.

## What is known

- **The parser reads `and` at a member's end already.** `pub let even(…) => … end and`, with `pub let odd(…) => … end;` on the line below, is refused at that line's `pub`, "`pub` is a reserved keyword, so it cannot be a name"; the control, `pub and odd(…)` on the second line, checks. No word that opens a member can be a name, so a whole item after `and` is read with no second reading. Seen with the compiler built from `7c9899e88`.

- **An operator is stored as a field of its witness.** `a + a` is the witness's field 0 applied to both, `(/witness~/std/ops/Add(/Num).0)(a, a)` in Curios/Core, so the cycle is in what is stored and not in how a name is found. Stored apart, the pair is refused by the certifier, as `no declaration registered for` the witness.

- **A unit can hold a definition and a witness as one group, and the certifier judges it.** Written in Curios/Core, a `let` and a witness joined by `and` are the recursive group that two definitions or two witnesses are. Asked by `wonder --name /add --core -`:

  | The group of `add` and its witness | `add` | A type that `add` computes |
  | --- | --- | --- |
  | `add` calls the witness's field at a smaller argument | total | accepted |
  | `add` calls it at the same argument | unfounded | refused |

- **The elaborator's group asks nothing of its members' kind.** `elaborate_members` (`curios-elab/src/elaborate/module.rs`) elaborates each signature, registers each member that is a witness, and then elaborates each body. This is read, and not run, since no text reaches it with members of both kinds.

- **[Concepts resolve with global coherence](../../design/surface/concepts-resolve-with-global-coherence.md)** decides that a declaration and a witness that each need the other "are refused together, by name". A group leaves resolution as it is, and scopes no witness; stage 4 restates that sentence.

## How peers answer it

- **OCaml, F# and Standard ML** write `and` at the head of a later member, which drops its keyword, as Curios does today; **Rocq** writes `with` the same way ([its reference](https://rocq-prover.org/doc/v9.1/refman/language/core/inductive.html)).
- **Lean 4** keeps each member a whole declaration, with its own keyword and modifiers, between `mutual` and `end` ([its release notes](https://lean-lang.org/doc/reference/latest/releases/v4.15.0/) on the kinds one block takes).
- **Haskell** marks nothing, and admits a definition and an instance that read each other ungrouped: a module's top-level bindings and its instances' methods are one scope, checked after every signature is known ([Haskell 2010](https://www.haskell.org/onlinereport/haskell2010/), §4.5 and §4.3.2).
- **Agda** finds the group where each signature is written before the definitions, "the span of the mutual block will be automatically inferred" ([its reference](https://agda.readthedocs.io/en/latest/language/mutual-recursion.html)).
- **To adopt:** Lean's whole declarations. **To avoid:** a bracket around them, which fences a group whose members are long; `and` between two whole declarations says the same with one word.

## Settled

By the user on 2026-12-22:

- **A group is written, at the top level and in a block alike.** One rule holds throughout, so the compiler does not find a top-level group for itself, though it finds the cycle.
- **`and` stands at the end of the member before**, as `;` stands at the end of a `let`.

## The design

```crs
use /std/{Bool, Nat}

pub let even(n: Nat) -> Bool => match n | 0 => true | p + 1 => odd(p) end and
pub let odd(n: Nat) -> Bool => match n | 0 => false | p + 1 => even(p) end;

pub induct Tree: Type
| leaf(Nat)
| node(Forest)
end and
--- The trees beneath a node.
pub induct Forest: Type
| none()
| more(Tree, Forest)
end
```

- **A member is a declaration.** `let`, `induct`, `struct`, `concept` and `satisfy` are members; `mod`, `use`, `foreign` and `test` are not.
- **`and` stands where the member would close.** In place of a definition's `;`, and after an `end` or a `}`. The last member closes as it would alone, so a group of definitions ends in one `;` and a group of types in the last member's `end` or `}`.
- **A local group is written the same way**, each later member opening with `let`.
- **A later member stands as any declaration does**, its `---` block between the `and` and its head, and a blank line before it where the source has one.
- **The text of Curios/Core keeps its own spelling** (`CoreNominals`, `rec`).
- **The parser reads members of any kinds, and the tree holds them as written.** A group of a definition and a witness is one recursive group. Any other group of two kinds is refused by naming the kinds and the ways theory/302 lists, until that specification admits one.
- **The spelling of today is refused**, with a report that says where `and` goes.

**Rejected.** A top-level group found by the compiler, as Haskell and Agda find one: `and` would then mean something in a block and be nothing at the top level, where one rule serves both; and a loop made by accident, a witness and the function it calls each showing a value through the other, would be accepted. `and` at the head of the later member, which parts the word from what it closes.

## Stages

1. **Both spellings are read and the new one is written.** The parser reads a member as a whole item after `and`, the printer and the formatter write it so, and `curios format` rewrites `/std` and the corpus; the fixtures in Rust tests are rewritten by hand. The tree-sitter grammar, with its committed `src/`, reads both, since it is held to parse `/std` and the corpus. A group of two kinds is refused by naming them. Check: every source reads back as it is printed, and no verdict moves.
2. **One spelling.** The spelling of today is refused with its report; the reference's table of five rows becomes one rule; the tree-sitter grammar with its committed `src/` drops the old spelling, and the Zed and TextMate grammars follow. Check: the parser's tests of a group, and a member after a broken one read as an item.
3. **The refusal of a cycle names a group that can be written**, or the ways theory/302 lists where the kinds differ. Check: the three pairs of theory/302's table, each told a way that is accepted.
4. **A definition and a witness are one group.** The tree and the lowering hold the two as members of one `rec` item, the elaborator's group elaborates it, and the decision's sentence that the two "are refused together, by name" is restated: ungrouped they are refused, naming the group. Check: `add` beside its witness accepted and `total` where it calls the operator at a smaller argument, and refused as unfounded where it calls it at the same one, each kept as a test put to both checkers; the helper whose body is `a + b`, grouped with both, accepted.

## Verification and retirement

Verified by the reference stating one spelling, every group of `/std` and the corpus written in it, a definition and its witness checked as one group by both checkers, and the three pairs of theory/302 refused by a report that names no syntax error as a way out. Retired with `documentation/language.md` owning the spelling and [Concepts resolve with global coherence](../../design/surface/concepts-resolve-with-global-coherence.md) the group of a definition and a witness.
