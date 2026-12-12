# An integer is a family declared over the naturals

**Adopted, and not refined yet.** `Int` leaves Curios/Core: `/std` declares it as a family of two constructors over `Nat`, a natural or the negative of a successor, its sum, difference, product, order and equality definitions by cases over `Nat`'s, and every law of it a lemma. So the trusted base loses a carrier whole: `Int`'s type, its literal, its 14 operations and its conversions, the integer's normal form in the reducer, its rows of the law table, and what both checkers read of each. The type theory gives `Int` no claim to being primitive that `Nat` has, and the user adopted its leaving on 2026-12-12, on the readings below. This file holds `Int`'s laws whole: [The trusted base computes, and the library proves](104-the-trusted-base-computes-and-the-library-proves.md) takes the order and the ring at `Nat` alone, and the folds and rows [A law outside a ring's and the order's is its author's citation](103-a-law-outside-a-rings-and-the-orders-is-its-authors-citation.md) leaves standing at `Int` leave with the carrier.

**Its next step is blocked** on the step writer of [The trusted base computes, and the library proves](104-the-trusted-base-computes-and-the-library-proves.md), which has the prover reach a carrier's sum, product and order through its witness of a structure concept. Released, its next step is refinement: each question under *Open* settled, the first by a design.

## What is wrong today

- **`Int` is an intrinsic of Core, where a family of two constructors over `Nat` states it.** Core holds `Int` as a carrier with its literal and 14 operations of its own, beside its conversions with `Nat` and `Flt` (`curios-core/src/intrinsic.rs`), each folded by the reducer in both checkers, and its laws decided by both conversions. A unary natural is unusable, so `Nat`'s literal and closed arithmetic are built in; an integer is a natural or the negative of a successor over that, each operation a definition by cases whose closed computation ends in `Nat`'s.
- **What holds the difference is outside the type theory**: the machine's number, which erasure reaches by `Int`'s nodes; the prover, which reads a goal and a fact by those nodes; and what closed computation costs.

## What was read

Counts at `27f806bd6`; the timings by a compiler built of the branch that took `arithmetic/103`'s first stages over it.

- **The family checks.** A family `Z` of `of_nat(n)` and `neg_succ(n)`, with its sum, negation, difference, product, order and equality by cases over `Nat`'s, checks: the four-case equations of each hold by `Eq/refl()`, the sum commutes by cases through `Semiring/add_comm` at `Nat`, and a closed product folds.
- **`/std/Int` is written against the two forms already.** `Int/view` takes an integer apart as `Sign/nonneg(n)` or `Sign/neg(n)`; the four-case lemmas of `Int/add`, `Int/sub`, `Int/mul` and `Int/le` hold by `Eq/refl()` and are stated as each operation's definition; and the laws of `Int/semiring.crs` and what follows it go through `Int/sub/by_nats`, a difference of two widened naturals.
- **The prover reads `Int`'s nodes at 63 sites**, counted by `Intrinsic::Int*`, `NatToInt` and `IntToNat` outside tests in `curios-elab/src/entailment/` and `curios-elab/src/convert/linear.rs`: `facts.rs` 38, `identity.rs` 17, `report.rs` 3, `proof.rs` 3, `linear.rs` 2; by node, the literal 12, `NatToInt` 10, `IntLe` 10, `IntType`, `IntSub`, `IntMul` and `IntAdd` 6 each, `IntEql` 3, `IntAbs` 3, `IntRem` 1. Each is a goal or a fact recognised by its node. Declared, `a <= b` at `Int` is a call of a definition that reduces to a match stuck on two variables, which the prover reads before it unfolds by no path it has.
- **Erasure maps `Int` by 19 arms** (`curios-erase/src/eraser/intrinsic.rs`): the type, the literal, 14 operations, `NatToInt`, `IntAbs`, `IntToNat`, `IntToFlt` and `FltToInt`. It reads one name of the registry, the wire's option.
- **A declared family is a tagged row at run time.** [A variant collapses when nothing needs to distinguish it](../../design/compilation/a-variant-collapses-when-nothing-needs-to-distinguish-it.md) rides one unary constructor bare; two constructors each over a `Nat` are not covered.
- **Below Core the two carriers are one already.** Both are an `i31ref` read signed or a `$big` of a sign and limbs ([`Nat` and `Int` are an i31 until they outgrow it](../../design/arithmetic/nat-and-int-are-an-i31-until-they-outgrow-it.md)), the conversions between them the identity on the reference, the comparisons, the sum, the product, the bitwise operations, the shifts, `min` and `max` one arm of the emitter each for both (`curios-emit/src/code_emitter.rs`), and ANF's roster a transcription of Core's (`curios-anf/src/operation.rs`). What a `Nat` operation's name carries there is that its value is not negative, which lets the representation analysis bound a result and hold it as a word (`result_bound`, `curios-cps/src/intrinsic.rs`).
- **A signed numeral and an `Int` pattern are Core's today.** A signed numeral is an integer's literal, and an `Int` column's pattern a key of a dispatch whose keys are an integer's ([A literal is realized by its expected type](../../design/surface/a-literal-is-realized-by-its-expected-type.md)). Declared, `+3` is the constructor over `3`, `-3` the other over `2`, and an integer's dispatch a match on the family and then a natural's.
- **Reach.** 22 sites outside tests name the host wire's `Int` (`WireType::Int`, `WireLeaf::Int`); 62 files of `/std` mention `Int`, and 55 files of `/std` and `programs/` import it.
- **Closed computation costs about 3.2 times.** A recursion on `i` that takes `acc` to `acc * -1 + of_nat(k)`, stated twice under two names and the two results compared by a decided `Holds` proved by `True/qed()`, once over the family `Z` and once over `Int`, each checked on standard input and the time read off the compiler's own line, three rounds interleaved: at 2000 steps 0.7 s declared against 0.2 to 0.3 s; at 20000 steps 7.2 to 7.3 s against 2.2 to 2.3 s. The machine was not quiet, its load average between 8 and 12.

## Settled

- **`Int` is declared in `/std`**, a family of `of_nat(n)` and `neg_succ(n)`, each operation a definition by cases over `Nat`'s and each law a lemma, as `/std/Int` proves them today.
- **It follows the step writer.** The prover reads a declared carrier through its witness of a structure concept and by no node, so `Int` leaves once that path stands, and until then its folds and its rows of the law table stand as they are.
- **`Int` leaves both checkers at once**, so conversion stays one relation ([Conversion is one relation in both checkers](../../design/soundness/conversion-is-one-relation-in-both-checkers.md)).

## Open

- **What makes the family the machine's number.** Erasure takes the family to the signed number either by a rule of representation read off its shape, two constructors each over a `Nat`, a constructor the identity or a subtraction from `-1` and a match a test of the sign, with each operation compiled from its definition by cases; or by a definition bound to the machine's operation, as Lean's `@[extern]` and Agda's `BUILTIN` bind one. Neither stands in the tree, and what the first costs a running program is not read.
- **What holds a definition and the operation that runs to one answer.** `curios_num::scalar` is one folder under Core, ANF and CPS today. Declared, the checkers compute by the definition and the program by the machine's operation, held together by a test and by nothing a checker reads.
- **The numerals and the patterns.** How a signed numeral and an `Int` pattern are written and lowered, and what [A literal is realized by its expected type](../../design/surface/a-literal-is-realized-by-its-expected-type.md) is restated to.
- **The conversions with `Flt` and the host's wire**, each typed at `Int` today.
- **Whether what closed computation costs is paid as read**, or a subject of `/std` that computes with integers shows it past what [The trusted base computes, and the library proves](104-the-trusted-base-computes-and-the-library-proves.md) weighs a cost by.

## Peers

Lean's `Int` is an inductive type of two constructors, a natural and the negative of a successor, its kernel accelerating `Nat` alone and the compiled program calling the machine's operation by `@[extern]` ([reference](https://lean-lang.org/doc/reference/4.28.0/Basic-Types/Integers/)). Agda's built-in integers bind `pos` and `negsuc` ([built-ins](https://agda.readthedocs.io/en/latest/language/built-ins.html)). Rocq's `Z` is declared over its binary positives.

## Verification and retirement

Not stated until refined. What it must show: Curios/Core holds no node of `Int`, the reducer, the law table and both checkers read nothing of it, `/std`, its tests and the corpus check, a program that computes with integers runs as it did, and each checker's time over `/std` is read.
