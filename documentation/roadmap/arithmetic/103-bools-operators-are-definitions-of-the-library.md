# `Bool`'s operators are definitions of the library

`&&`, `||`, `xor` and `==` at `Bool` are definitions of `/std`, each a match on its first operand, and what one is equal to past that is a `/std` lemma ([A law is decided where it neither respells nor invents](../../design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md)). The stages below erasure still hold an operation for each. The user adopted it on 2026-12-14.

**Its next step is stage 5.** What the first four came to is in [Conversion recurrence](../../design/soundness/conversion-recurrence.md), in [A witness body may be written by the compiler](../../design/surface/a-witness-body-may-be-written-by-the-compiler.md), in [The carriers' algebra stays in conversion](../../design/arithmetic/the-carriers-algebra-stays-in-conversion.md) and in [`curios-anf`'s README](../../../curios-anf/README.md).

## What is wrong today

- **Four operations nothing makes.** `curios-anf` holds the four, `curios-cps` a conjunction and a disjunction, and `curios-emit` an instruction for each, where erasure writes none of them since each is a call. So do the fold of a comparison's negation, which reads a `NatXor` nothing writes, and the three comparisons it alone wrote, `NatNeq`, `IntNeq` and `FltNeq`.
- **A recursion on one peel closed by `&&` runs every level.** Over `let same(n: Nat, a: Nat) -> Bool => match n | 0 => true | m + 1 => m == a && same(m, a) end;`, a call at 100 million levels whose first comparison fails runs them all, 5.3 G instructions where the same written with a `match` in the place of the `&&` takes 0.003 G. Cause: the inversion (`Demand`, `curios-anf/src/optimize/invert.rs`) asks whether every run of an arm reads the recursion's answer, and knows of the operation alone that its first operand may decide it, where `&&` reaches it as a call.

## The design

- **A call reads the arguments every run of its function reads**, as a dispatch reads what every one of its arms reads. So the inversion leaves a recursion a conjunction closes as written, `/std`'s or a program's own, and placement runs it only where the first operand does not decide.

## Settled

- **What stays.** `Bool`, its two literals and its match are Core's, and [the findings beside this file](000-findings.md) hold whether they need to be. A proposition apart by a law of `Bool`'s stays [its author's to carry](307-a-proposition-apart-by-bools-laws-is-proved-by-the-elaborator.md).

## Weighed against it

- **The operations kept below erasure**, found again in the branch by the optimizer: a pass to write an instruction no measurement asked for.

## Peers

Lean 4, Rocq, Agda, Idris 2 and GHC define the four by a match on the first operand, and none has one in its kernel or its core language: Lean's kernel computes `Nat`'s operations itself and none of `Bool`'s (`src/kernel/type_checker.cpp`), and Rocq writes `&&` and `||` back only where it extracts to OCaml.

## Stages

5. **The stages below lose them.** The operations leave `curios-anf`, `curios-cps` and `curios-emit` where nothing else makes them, and so does the fold of a negation with the three comparisons it alone writes. A call reads what every run of its function reads. Check: the corpus's results and its instructions read beside the ones before, a loop that grows named and argued; a recursion on one peel closed by `&&`, by `||` or by a program's own conjunction stops at the level that decides it, and one closed by a function that reads both runs every level.

## Verification and retirement

It retires when no crate names the four, in Core or below, and the stage's check holds. It restates what the READMEs of `curios-anf` and `curios-cps` say of the four.
