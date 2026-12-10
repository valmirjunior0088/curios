# The compiler names the language, and no theorem

**Adopted, and not refined yet.** The elaborator reaches every law it cites through the witness that dispatches the form the law is of, so `SyntaxRegistry` (`curios-common/src/syntax.rs`) names the language — each syntax form's concept and method, the form's `Lawful` face and its fields, and the logic's own constants — and never a carrier's theorem. A law then has the one public name `/std`'s layout gives it, that of the concept that holds it (`curios-prelude-build/README.md`), and a carrier opts into what the prover cites by `satisfy` alone, with no attribute and no tactic. The user adopted it on 2026-12-09, from the prover's step writer of [The trusted base computes, and the library proves](102-the-trusted-base-computes-and-the-library-proves.md).

**Its next step is refinement**, which needs nothing of `arithmetic/102`: each question under *Open* settled. Its first stage re-points the citations the prover's step writer landed with.

## The rule

Each fact the elaborator uses of the library comes from one of four places, by its kind:

- **A syntax form reaches `/std` through its concept**, as [Syntax forms are closed, semantics extend by witness](../../design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md) already has it.
- **A law of a form reaches the elaborator through the form's `Lawful` face**, by the witness that dispatches the form. `==` is so already: the prover crosses a decided equality by `Eql/Lawful`'s `eq` (`crossed`, `curios-elab/src/entailment.rs`), which [A bound that follows from the facts in scope is proved by the elaborator](../../design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md) chose over an order lemma at each carrier.
- **What a function decides reaches it through the function's definition**: the elaborator splits on what the definition is stuck on, and each case holds by computation. `min`, `max`, `sign` and `in_range` are read so, and `arithmetic/102`'s stage 7 reads `abs` so, through `Int`'s view.
- **The logic is named**: `Eq` and its combinators, `Holds`, `True`, `False` and the rules of `&&` and `||`, and the elaborator's door `prove`, what [the language](../../language.md) teaches as its own.

## What was measured

At `4c13894d7`. The prover's vocabulary, `EntailmentSyntax::targets`, is 48 names it writes into its proofs. 8 are the logic's: `Eq` and its symmetry, the rules of `&&` and `||`, and `prove`. 20 are cases of a definition: `min` and `max` at `Nat` and `Int`, `abs` and `sign`, and the range check; `arithmetic/102` has taken 16 of them out since, and its stage 7 takes the 4 of `abs`. 20 are laws of the operators, `OrderSyntax` at each carrier and the `natural` and `integer` groups, each a lemma's path at one carrier; the prover's step writer has added `Eq`'s combinators, `Int`'s laws as a ring and `of_not` beside them since, 53 names in all.

## Settled

- **Numerals become a form.** A face is stated over any carrier, where a numeral names none: no law can say `0`, `1` or `-1` of the carrier it is about, and the units, the identities that cancel and the order's laws by a constant each need one. Every numeral is realized today by its expected type through one table ([A literal is realized by its expected type](../../design/surface/a-literal-is-realized-by-its-expected-type.md)), the one syntax form whose meaning does not extend by witness. A numeral at a carrier the table does not realize is realized through that carrier's witness: an unsigned numeral through an embedding of `Nat`, a signed one through an embedding of `Int`, and the built-in carriers keep their one spelling. The unsigned numeral's face holds the units, and the signed numeral's the laws of negation, which `Nat`, holding no signed numeral, is never asked for — the split Lean's `grind` makes between a semiring's `natCast` and a ring's `intCast`.
- **What computes needs no face.** `Int`'s definitions compute `of_nat(a) + of_nat(b)` to `of_nat(a + b)`, so a fact over naturals widens to integers by computation, and a failed comparison's successor bound is `Ord/Lawful`'s totality read through `<`'s definition as `a + 1 <= b`.
- **The prover still reads `Nat` and `Int`.** Its search reads their intrinsics, and reading a form's projection at any carrier that satisfies the faces is a capability of its own, not this specification's.

## Open

- **The numeral concepts**: their names under `/std/ops`, what a numeral at a carrier outside the table elaborates to, how a report spells one back ([A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md)), and the literal decision restated.
- **The faces and their fields**, from the laws the prover cites at `Nat` and `Int`. A law relating two forms — distributivity, the residuation `a - b <= c` exactly where `a <= c + b`, Euclid's identity — stands in the face of the form it characterizes, taking the forms it relates as its `use`s, as `Ord/Lawful` takes `Eql/Lawful`. The order's agreement with `+` and `*` characterizes neither alone, the place Mathlib gives a mixin of its own, `IsOrderedRing`: its home is to be settled.
- **`arithmetic/102`'s stage-3 lemmas**: which become a face's fields, proved privately by the witnesses at `Nat` and `Int`, which stay theorems over a face, and how each use in `/std` is spelled through the face.
- **The registry's shape**: each operator's group holding its concept, its method and its face's fields, the logic's groups beside them, and whether a slot's type can make a theorem's path unrepresentable.
- **What it costs**: a witness resolved at each law cited, read in elaborating `/std` before and after.

## What it simplifies

The laws the prover names by path, each re-pointed to a face's field:

- `OrderSyntax`, at `Nat` and at `Int`: `add`, `scale`, `mul`, `of_eq`, `of_not` and `of_le_ne`.
- `NaturalSyntax`: `below`, `above`, `shift`, `difference`, `residual` and `of_lt`; `IntegerSyntax`: `below`, `above` and `shift`.
- `RingSyntax`, `Int`'s laws as a ring, by which the prover's step writer takes a sum's two sides to one spelling: `add_assoc`, `add_left_comm`, `add_zero`, `add_zero_l`, `mul_assoc`, `mul_comm`, `mul_left_comm`, `mul_one`, `mul_zero`, `distrib_l`, `distrib_r`, `interchange` and `minus_one`; `sub_nonneg`, which carries a bound across its difference's equation; and `nonneg_nonneg`, which carries a bound at `Nat` to the bound between its sides widened.

## Weighed against it

- **The laws named by path, a carrier at a time**, as Lean's `omega` cites its own lemmas over `Int` and `Nat`: each carrier is a column of the table, and no other carrier can join one.
- **A structure per carrier for the procedure**, as Rocq's `Add Ring` registers a `ring_theory` record and Agda instantiates its solver per carrier: one record per procedure beside the forms' concepts would be a second public name for each law.
- **A law found by its statement**, as Lean's `simp` and `grind` find a lemma among those an attribute marks: the registry would name no field, at a search for each step, and Curios has no attribute; a witness is what marks a carrier here.
- **A procedure in `/std` with one name for its soundness**, a reflective checker: `arithmetic/102` weighed it and keeps the elaborator writing the steps.

## Peers

Lean's `grind` works over any type with instances of `Lean.Grind.Semiring`, `Ring`, `CommRing` or `Field`, self-configuring by which instances exist, and its classes carry `ofNat`, `natCast` and `intCast` beside their laws ([algebraic solver](https://lean-lang.org/doc/reference/latest/The--grind--tactic/Algebraic-Solver-_LPAR_Commutative-Rings___-Fields_RPAR_/), [`Init.Grind.Ring.Basic`](https://lean-lang.org/doc/api/Init/Grind/Ring/Basic.html)); its linear arithmetic reads `IntModule`, `NatModule`, `OrderedAdd` and `OrderedRing` ([linarith](https://lean-lang.org/doc/reference/4.32.0/The--grind--tactic/Linear-Arithmetic-Solver/)). Mathlib deprecated its bundled ordered semirings on 2025-04-10 for `Prop`-valued mixins, `IsOrderedRing` over `[Semiring] [PartialOrder]` ([`Mathlib.Algebra.Order.Ring.Defs`](https://leanprover-community.github.io/mathlib4_docs/Mathlib/Algebra/Order/Ring/Defs)), the shape `C/Lawful` has, and Lean's `LawfulBEq` ties `==` to `=` as `Eql/Lawful` does ([basic classes](https://lean-lang.org/doc/reference/4.28.0/Type-Classes/Basic-Classes/)). `omega` reads `Int` and `Nat` alone and splits `min`, `max`, `natAbs` and a natural subtraction by its own options ([frontend](https://lean-lang.org/doc/api/Lean/Elab/Tactic/Omega/Frontend.html)). Rocq's `ring` takes a `ring_theory` record per carrier, its units among the record's arguments ([ring](https://rocq-prover.org/doc/v9.3/refman/addendum/ring.html)); Agda's standard library ships a solver per carrier ([`Tactic.RingSolver`](https://agda.github.io/agda-stdlib/master/README.Tactic.RingSolver.html)); Isabelle's `linarith` asks a type's sort of `linordered_idom` and registers its case splits by the `linarith_split` attribute ([`lin_arith.ML`](https://isabelle.in.tum.de/repos/isabelle/file/3883f536d84d/src/HOL/Tools/lin_arith.ML)).

## Stages

1. **A numeral is a form**: the numeral concepts, `Nat` and `Int` their witnesses, a numeral at any other carrier realized through its own. Check: `/std`, the tests and the programs check, and each report that spells a numeral reads back.
2. **The faces**: each operator's `Lawful` face and the numerals', `Nat` and `Int` satisfying them, the stage-3 lemmas their proofs. The same check.
3. **The prover cites through the faces**, as it crosses `==` through `Eql/Lawful`, and the registry's names for the laws leave. The same check, with the registry's slots counted before and after and the elaboration of `/std` read before and after.

## Verification and retirement

Each stage's check, then: no slot of `SyntaxRegistry` names a carrier's theorem, and `/std`, its tests and the corpus check. [Syntax forms are closed, semantics extend by witness](../../design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md) is restated for the laws that extend by witness beside the operations, [A literal is realized by its expected type](../../design/surface/a-literal-is-realized-by-its-expected-type.md) for a numeral at a carrier through its witness, `curios-prelude-build/README.md`'s layout rule for a face relating forms, and `curios-common/src/syntax.rs`'s module documentation for what a slot may name; this file is deleted.
