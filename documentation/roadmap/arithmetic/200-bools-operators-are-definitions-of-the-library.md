# `Bool`'s operators are definitions of the library

**Not refined yet.** `&&`, `||`, `xor` and `==` at `Bool` are four operations of Curios/Core, and all either checker holds of one is a match on its first operand: `true && b` is `b`, `false && b` is `false`, and what one is equal to past that is a `/std` lemma ([A law is decided where it neither respells nor invents](../../design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md)). Written in `/std` as that match, as `min` and `max` are, the four leave Core and every stage below it, and no proof is lost with them. The user agreed to this file on 2026-12-13, out of a reading of what else the trusted base could be rid of.

**Its next step is refinement**: each question under *Open* settled, the first by a design.

## What is wrong today

- **The trusted base states what a match says.** At `b4551503e`, outside test files, 52 lines in 8 files of `curios-core` and `curios-analysis` name the four: the node, its signature, its step, its declaration to the algebra, and its arm where positivity and a case equation read an operation. `curios-algebra` declares the laws each step is, and `/std` states the same equations again as lemmas. Past the checkers, 64 lines in 11 files of `curios-erase`, `curios-anf`, `curios-cps` and `curios-emit` carry them to the module.
- **An operator and its own definition are two functions.** Over `let both(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end;`, `Eq()(both(x, y), x && y)` is refused by `Eq/refl()`, and so is the same equation of `||`, each needing a case on `x`.
- **The prover reads an operator by its node.** `prove()` proves `Holds(i < n && n < m)` from its halves and refuses `Holds(both(i < n, n < m))` from them; proves `Holds(n <= m || m <= n)` and refuses the same match written out; and reads `Holds(Bool/not(m <= n))` as `n < m` where it reads `match m <= n | true => false | false => true end` as nothing, in a goal and in a hypothesis alike. A conjunction written out is read as a hypothesis already.

## Known

- **The program compiled is the same but for one instruction.** Read off `wonder --stage cps-optm`, each spelling compiled alone: a recursion that ends in `x < 10 && all(rest)` is one loop, and so is one that ends in `both(x < 10, all(rest))`; a match on either keeps its second operand in the arm that needs it. They part where both operands are values already, which the operation joins in one instruction and the match takes a branch for.
- **The elaborator writes one of them.** `a != b` is elaborated to the exclusive disjunction of `a == b` and `true` (`curios-elab/src/elaborate/binding.rs`), and `Bool/not` is declared as it, so a program that names no operator of `Bool`'s holds one.
- **A call that steps to nothing stays the call it was written as.** A refusal prints `both(x, y)` where `x` is a variable, so a reduct over a definition holds a name and no match in its place.
- **What stays.** `Bool`, its two literals and its match are Core's, and [the findings beside this file](000-findings.md) hold whether they need to be. A proposition apart by a law of `Bool`'s stays [its author's to carry](307-a-proposition-apart-by-bools-laws-is-proved-by-the-elaborator.md).

## Open

- **How the prover tells a conjunction, a disjunction and a negation.** By the shape of the match a call unfolds to, which reads every definition of that shape as the operator is read and has the compiler name nothing; or by the definition's name, a slot each in `SyntaxRegistry`. [An integer is a family declared over the naturals](107-an-integer-is-a-family-declared-over-the-naturals.md) asks the same of every definition by cases, and whichever is refined first settles it for both.
- **What `a != b` is elaborated to**, a match written in its place or a call of `/std`'s `Bool/not`, and whether a report that folds one back to the operator still can.
- **Whether two values are still joined in one instruction**, by the optimizer reading it off the branch, or whether the branch is paid as it is.

## Verification and retirement

It retires when no crate names the four, in Core or below; when each lemma of `/std/Bool` that holds by `Eq/refl()` today still does; and when each program under *What is wrong today* is accepted, kept as a test put to both checkers. It restates [A law is decided where it neither respells nor invents](../../design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md), [The carriers' algebra stays in conversion](../../design/arithmetic/the-carriers-algebra-stays-in-conversion.md), and what the READMEs of `curios-algebra` and `curios-cps` say of `&&` and `||`.
