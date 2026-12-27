# `Bool`'s operators are definitions of the library

`&&`, `||`, `xor` and `==` at `Bool` are four operations of Curios/Core, and all either checker holds of one is a match on its first operand: `true && b` is `b`, `false && b` is `false`, and what one is equal to past that is a `/std` lemma ([A law is decided where it neither respells nor invents](../../design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md)). Written in `/std` as that match, as `min` and `max` are, the four leave Core and every stage below it. The user adopted it on 2026-12-14.

**Its next step is stage 2**, the first having landed ([Conversion recurrence](../../design/soundness/conversion-recurrence.md): a call past an arm is what the chain computed to). The design below was tried over `3804ece62c`: `/std` is elaborated and certified whole with the four written as matches and no other source of it changed.

## What is wrong today

- **The trusted base states what a match says.** Outside test files, 166 lines of 29 files name the four, from `curios-core` to `curios-emit`: the node, its signature, its step, its declaration to the algebra, and its arm wherever an analysis reads an operation. `curios-algebra` declares the laws each step is, and `/std` states the same equations again as lemmas. Six of the bounds Core's own operations state are written with two of them, the divisions' and the remainders' `divisor != 0` with `xor` and two of `Flt`'s ranges with `&&`, and so is the step of `Bytes`'s `==` over two values that each start with a byte.
- **An operator and its own definition are two functions.** Over `let both(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end;`, `Eq()(both(x, y), x && y)` is refused by `Eq/refl()`, and so is the same equation of `||`, each needing a case on `x`.
- **A written `Eql` has its laws derived only where it is the term a derivation writes.** Over `struct Pair: pub Type { one: Nat, other: Nat }`, `satisfy Eql/Lawful(Pair) { .. }` is accepted beside the `Eql` a derivation writes and refused beside the same with its fields swapped, with `&& true` at its end, or with an early exit in a match. Each computes the same answers, and [A witness body may be written by the compiler](../../design/surface/a-witness-body-may-be-written-by-the-compiler.md) says that what is asked is what the operation computes. Cause: `eql_lawful_body` (`curios-elab/src/derive.rs`) proves the laws of the comparison it would write itself, and takes the resolved `Eql` for that one where conversion does not tell the two apart (`computes_otherwise`).

## The design

- **The laws are derived over the `Eql` written.** The derivation keeps the proof it writes today, of its own comparison, and asks the prover twice: for that comparison from the hypothesis, and, in `refl`, for the written one from it. Where the two are one term the first fact in scope states the question. Every derived `Eql/Lawful` is written so, and no `Eql` is refused for being told apart. The arm of two constructors is the empty match a reader writes, which asks the prover where the hypothesis is not plainly `false`. What the prover does not reach refuses the derivation in the derivation's words: the field whose equality does not follow, or the two constructors the `Eql` holds equal. `Ord/Lawful` and `Hash/Key` keep their comparison, since another order of the fields is another order and another encoding.
- **A recursion is closed by a monoid where a function's answers are one's.** The rebase (`curios-anf/src/optimize/rebase.rs`) asks what a function of two truth values answers at the four pairs, by the evaluator ANF already holds, and takes it for a monoid where the four are associative, commute and have an identity. So `q(i) && go(i + 1)` stays the loop it is, and a program's own `both` becomes one. A recursion known to end needs none of it: its second operand is placed in the arm that reads it.
- **A bound states its decision as Core writes it.** `Intrinsic::signature` spells `divisor != 0` and a range as the match each is, so there is one crossing between a bound and `Holds`.
- **The prover reads one form.** A conjunction, a disjunction and a negation are the match each is, wherever they stand; a guard's halves are taken off the match, since a guard stated again is answered by its own arm.

## Settled

- **`a != b` is elaborated to a call of `/std`'s `Bool/not`** (decided by the user on 2026-12-13), which is what the reference says it is, by one slot of `SyntaxRegistry` filled in `curios-module/src/registry.rs`. A report folds that call back to `a != b` where `a == b` is written by the operator, as it folds the operation.
- **`Bool/not` is declared by its own match**, and `xor` and `==` by theirs over it.
- **What stays.** `Bool`, its two literals and its match are Core's, and [the findings beside this file](000-findings.md) hold whether they need to be. A proposition apart by a law of `Bool`'s stays [its author's to carry](307-a-proposition-apart-by-bools-laws-is-proved-by-the-elaborator.md).

## Weighed against it

- **A question to the prover for each payload**, in the place of one for the whole: it is asked again under every equation already matched, and a structure of six numbers costs four times what it does today.
- **The operations kept below erasure**, found again in the branch by the optimizer: a pass to write an instruction no measurement asked for.
- **A match written in the place of `a != b`.** It needs no slot, and a report has then to fold a match back to an operator.

## Peers

Lean 4, Rocq, Agda, Idris 2 and GHC define the four by a match on the first operand, and none has one in its kernel or its core language: Lean's kernel computes `Nat`'s operations itself and none of `Bool`'s (`src/kernel/type_checker.cpp`), and Rocq writes `&&` and `||` back only where it extracts to OCaml.

## Stages

2. **The laws of a written `Eql` are derived over the `Eql` written.** Check: `laws_derive_beside_a_written_equality_that_is_the_term_a_derivation_writes` (`curios/src/tests/derive/laws.rs`), its refused half accepted; an enumeration compared by its codes accepted, and a comparison that reads the constructors after the payloads; one that leaves a field out refused by that field's name, and codes that two constructors share by those two, neither report naming `prove` or an arm; `/std`'s fifty-seven derived laws certified, and the library's cost read beside the one before.
3. **A recursion closed by a function's answers is a loop.** Check: a recursion not known to end, closed by a program's own conjunction and by its own exclusive disjunction, runs in the count the operator's runs in; a function of two truth values that is no monoid leaves its recursion as written.
4. **The four are definitions of `/std`.** `and`, `or`, `xor`, `eql` and `not` are written as their matches, `a != b` is a call of `not`, the nodes leave Core with their laws in `curios-algebra`, the bounds and the step of `Bytes`'s `==` state the match, and the prover's arms for the nodes go. Check: no crate down to `curios-erase` names the four; each lemma of `/std/Bool` that holds by `Eq/refl()` still does; `Eq()(both(x, y), x && y)` holds by `Eq/refl()`; the prover's grid (`curios/src/tests/bounds.rs`) whole; `/std`, its tests and the corpus check; the library's cost read beside the one before.
5. **The stages below lose them.** The operations leave `curios-anf`, `curios-cps` and `curios-emit` where nothing else makes them, and so does the fold of a negation with the three comparisons it alone writes. Check: the corpus's results and fuel read beside the ones before, a loop that grows named and argued.

## Verification and retirement

It retires when no crate names the four, in Core or below, a written `Eql` has its laws, and each stage's check holds. It restates [A witness body may be written by the compiler](../../design/surface/a-witness-body-may-be-written-by-the-compiler.md), [A law is decided where it neither respells nor invents](../../design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md), [The carriers' algebra stays in conversion](../../design/arithmetic/the-carriers-algebra-stays-in-conversion.md), and what the READMEs of `curios-algebra`, `curios-anf` and `curios-cps` say of the four.
