# One witness covers every tuple

**Not refined yet.** A program compares, orders, hashes and spells a tuple only at the shapes `/std` writes a witness for, the unlabeled ones of up to eight fields. One declaration a concept, whose witness the compiler derives at each shape a program asks it at, covers every shape and replaces those. It is one undertaking, which waits on the design stage 2 holds and no one has drawn: stage 1 lets a derivation take a tuple, and no program has a witness at a shape it lacks until stage 3 declares one a concept.

## What is missing today

- **A shape `/std` writes no witness for has none.** `==` at `{x: Nat, y: Nat}` and at a tuple of nine `Nat`s is refused as `no witness`. A label is part of a tuple's type ([Concepts resolve with global coherence](../../design/surface/concepts-resolve-with-global-coherence.md)), so the shapes have no end and no list of declarations reaches them all. A program cannot declare the missing one: no module owns a shape, so its witnesses are declared where the concept is, and the report at a labeled shape says so: "name a struct for the labeled product".
- **The shapes that have witnesses are written out.** `curios-prelude-build/std/tuple.crs` writes a witness of each of `Show`, `Spell`, `Eql`, `Eql/Lawful`, `Cmp`, `Ord`, `Ord/Lawful`, `Hash` and `Hash/Key` at `{}` and at one to eight fields, 81 in all, and with `Program`'s at `{}` 2,577 of its 3,047 lines, beside the helpers their laws share. `same1` to `same8` are congruences written over field variables, which matching each field's equation no longer needs. Each takes a field at a time what a derivation writes for a struct. Derived one a shape, the eight concepts that derive would still hold 64 declarations, most of each its parameters.

## Context

- **A witness stands at a concept and a key** (`curios_core::HeadKey::TupleType`, the labels a shape has), one a program, and is named by its module, its concept and that key ([A witness is named by what it witnesses](../../design/compilation/a-witness-is-named-by-what-it-witnesses.md)). It is known by its key before it elaborates, and its premises are smaller than its head by Paterson's conditions (`register_witness`, `curios-elab/src/resolve.rs`).
- **A derivation reads a struct by its fields and by a projection of each.** `subject` (`curios-elab/src/derive.rs`) takes a declared `induct` or `struct` alone. A struct's fields at its parameters and a tuple type's are one type, `Telescope<()>`, and the struct's path reads them by `Term::proj_struct` at nine places, builds no value of the struct, and names it in two ways: `Spell` writes the name, and a missing witness is reported against it. `CalleeId::Witness` names a witness by its concept and key, which a tuple has; `CalleeId::Anonymous` is reported as `<function>`.
- **`Eql`'s law is a struct's own at a tuple.** A field's equation is solved as a variable's is, and eta holds two tuples one by their projections ([An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)), so the derived proof, written by hand at a tuple of one, two and eight type variables, is accepted by both checkers, and refused where one field's equation is left unmatched. `Ord`'s other laws, `Hash/Key`'s `mono` and the derivation itself are not tried at one.
- **A derived `Ord` computes an answer only where every one before it is `eq`**, as `/std/tuple`'s written one does ([A witness body may be written by the compiler](../../design/surface/a-witness-body-may-be-written-by-the-compiler.md)), so deriving a tuple's order slows no comparison.
- **A derived `Hash/Key` proves its law of the derived `Ord` and `Hash`**, so a shape's order, encoding and their laws are derived together or written together. Neither they nor `Eql` read a name.
- **`Spell` writes a tuple as its literal**, `(a, b)`, `(a,)` at one field and `()` at none, through a `parens` the module's `Show` shares. A labeled tuple's literal writes its labels, `(x = 1, y = 2)`, and nothing in `/std` spells one.
- **`Show` is not derived**, by decision: it is the display a type chooses.

## Decided

- **One declaration a concept, and a witness derived at each shape.** It stands where the concept is declared, the one place the orphan rule takes a shape's witness, and each derived witness is elaborated and certified as any derived witness is, so the trusted base gains nothing. The decision that rejects one arity-blind `Tuple` head rejects one *term* ranging over every arity; here each shape has a term of its own, and that rejection is restated with the stage that lands this.
- **No nested pairs.** A tuple is flat, its labels are part of its type and a field's type may name the fields before it: nested, `{A, {B, C}}` and `{A, B, C}` would be one type, `{A}` would be no pair, a label would have no place and a dependent tuple would need a type of its own.
- **No `Tuple` type.** No term ranges over a tuple of unknown arity, and a nominal type would be another type than the `{A, B}` the witnesses are of, declared for a name's sake.
- **`/std/tuple` holds every tuple witness that is still written**, `Program`'s at `{}` first, whatever it imports for them.

## Peers

| Approach | Who | Every size | Labels |
| --- | --- | --- | --- |
| A witness a size | Rust, by macro ([source](https://doc.rust-lang.org/src/core/tuple.rs.html)), to twelve ([update](https://blog.rust-lang.org/inside-rust/2025/09/11/program-management-update-2025-08/)); Scala 2.13's `Ordering`, two to nine ([source](https://github.com/scala/scala/blob/2.13.x/src/library/scala/math/Ordering.scala)); Haskell, to fifteen ([GHC #13072](https://gitlab.haskell.org/ghc/ghc/-/issues/13072)) | no | no |
| Nested pairs | Lean ([reference](https://lean-lang.org/doc/reference/4.36.0/Basic-Types/Tuples/)), Idris 2 ([source](https://github.com/idris-lang/Idris2/blob/main/libs/prelude/Prelude/EqOrd.idr)) | by one witness of a pair | no |
| Packs of types | C++'s `std::tuple`, whose comparisons stop at the first difference ([reference](https://tcs.rwth-aachen.de/docs/cpp/reference/en.cppreference.com/w/cpp/utility/tuple/operator_cmp.html)); Swift's pitch ([thread](https://forums.swift.org/t/pitch-user-defined-tuple-conformances/67154)) | yes | Swift: "not something that parameter packs can abstract over" |
| Recursion over the fields | Scala 3's `*:` ([article](https://scala-lang.org/2021/02/26/tuples-bring-generic-programming-to-scala-3.html)); PureScript's records, by `RowToList` ([source](https://github.com/purescript/purescript-prelude/blob/master/src/Data/Eq.purs)); Ur/Web ([paper](https://adam.chlipala.net/papers/UrPLDI10/)) | yes | PureScript and Ur/Web |

- **To adopt.** Swift's pitch has the concept's owner declare the conformance once and no one else, which is the orphan rule, and asks of it what a derivation is: an implementation that "generalizes to all combinations of element types in an inductive manner". PureScript shows that reading a product's own fields covers labels, which packs do not.
- **To avoid.** Swift built three conformances into its compiler first, and that proposal was returned for revision and its implementation reverted ([SE-0283](https://github.com/swiftlang/swift-evolution/blob/main/proposals/0283-tuples-are-equatable-comparable-hashable.md)): a concept opts in by declaring its witness, and the compiler names none. The pitch was still behind an experimental flag in Swift 6.1.3's tests ([source](https://sources.debian.org/src/swiftlang/6.1.3-1/swift/test/Generics/tuple-conformances.swift)); what became of it since is not known.
- **Where Curios stands alone.** None of these covers labels, dependent fields and proved laws at once. A derivation reads the first two off the type in the key and writes the third.

## Open

1. **Where a derived witness lives, and its name.** It is first wanted in a unit that declares neither the concept nor the shape. Named in that unit, two units hold two witnesses at one key, which coherence refuses when both are in scope; named where the declaration stands, a unit declares an item under another's mount; written into each term that asks for it, a goal names none, and each use elaborates and certifies the laws again. A type may hold a witness, as a map's does, so two units' have to be one to conversion.
2. **What a declaration says.** Its form, the premise each field owes the concept, and what it asks of a field that is a type, a proof or of a type that names the fields before it.
3. **What it meets.** A witness written at one shape of the same concept, `/std`'s or the concept owner's, and a goal whose shape is still a metavariable.
4. **What it costs.** A wide shape's `Ord/Lawful` and `Hash/Key` laws are long, so the count of derived witnesses a program asks for, and what each takes to elaborate and certify, decide between the places question 1 names.
5. **`Show`.** It derives nowhere, so it is written one a shape until it has another answer, and a labeled tuple has none.

## Stages

1. **A derivation takes a tuple.** `Subject`'s struct becomes a record: a telescope, a projection of each field and, for a struct, its name. A key that is a tuple type is one, held to no sealing. A missing witness is reported against the tuple's own witness, and a payload that is a type against the tuple; `Spell` writes a tuple as its literal, its labels written where it has them, through a renderer beside `/std/Spell`'s `call` and `record` that the written `Show`s share. Check: a `tests` module of `/std/tuple`'s own, which it has none of yet, rostered in `curios-prelude/tests/std.rs`, whose tests derive `Spell`, `Eql`, `Eql/Lawful`, `Cmp`, `Ord`, `Ord/Lawful`, `Hash` and `Hash/Key` at a shape of nine fields and at a labeled one, and key a `Map` by the labeled one; a test of each refusal, in the smallest harness that compiles a library declaring its own; and [the language reference](../../language.md#derived-witnesses) and the derivation decision say what derives.
2. **The design.** It answers *Open*, question 1 first, as a decision, or settles that each shape is still declared. Question 4 is answered by a count, over a program that asks for witnesses of several shapes and widths, of what each place elaborates and certifies, taken before the place is chosen. It ends with stage 3 stated as a delivery.
3. **One declaration a concept.** For `Spell`, `Eql`, `Eql/Lawful`, `Cmp`, `Ord`, `Ord/Lawful`, `Hash` and `Hash/Key`. Check: each of the two refusals under *What is missing today* is accepted by both checkers; two units asking at one shape hold one witness to conversion, and a `Map` one builds is read by the other; and a field with no witness is reported by its place in the shape.
4. **The written witnesses go.** Those the declarations replace leave `/std/tuple` with their helpers, and `Show`'s and `Program`'s stay. Check: `/std` builds and its own tests pass.

Where stage 2 settles that each shape is still declared, stage 3 is dropped, stage 4 declares each shape's witnesses derived in place of writing them, and a labeled shape keeps having none, which is then stated as the rule.

## Verification and retirement

Each stage's check, with the checks between steps and `/std`'s own tests. A derived witness of a concept the runtime reads is held to the order and the encoding the written one has, by the tests of `Map` and of the tuples (`curios/src/tests/concepts/tuple.rs`), which pass unedited but for a name that moved. Retired once stage 4 lands, the coherence and derivation decisions stating what the stages decided.
