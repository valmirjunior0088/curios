# `Bool`'s operators are definitions of the library

`&&`, `||`, `xor` and `==` at `Bool` are four operations of Curios/Core, and all either checker holds of one is a match on its first operand: `true && b` is `b`, `false && b` is `false`, and what one is equal to past that is a `/std` lemma ([A law is decided where it neither respells nor invents](../../design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md)). Written in `/std` as that match, as `min` and `max` are, the four leave Core and every stage below it, and no proof is lost with them. The user adopted it on 2026-12-14.

**Its next step is blocked** on [A decided fact is an equation, and a primitive asks no proof](101-a-decided-fact-is-an-equation-and-a-primitive-asks-no-proof.md), which the user put before the rest of the area's adopted work and whose second stage takes the four out of the bounds Core's own operations state. Released, its next step is a delivery, stage 1.

## What is wrong today

- **The trusted base states what a match says.** At `b4551503e`, outside test files, 52 lines in 8 files of `curios-core` and `curios-analysis` name the four: the node, its signature, its step, its declaration to the algebra, and its arm where positivity and a case equation read an operation. `curios-algebra` declares the laws each step is, and `/std` states the same equations again as lemmas. Past the checkers, 64 lines in 11 files of `curios-erase`, `curios-anf`, `curios-cps` and `curios-emit` carry them to the module. Eight of the bounds Core's own operations state are written with two of them, the divisions' and the remainders' `divisor != 0` with `xor` and four of `Flt`'s ranges with `&&`; typed by their decisions those operations write a negation as the arms exchanged and a conjunction as two matches, and name none.
- **An operator and its own definition are two functions.** Over `let both(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end;`, `Eq()(both(x, y), x && y)` is refused by `Eq/refl()`, and so is the same equation of `||`, each needing a case on `x`.
- **The prover reads one function and not the other.** It opens a decision until an operator of Core's shows (`open_until`, `curios-elab/src/entailment/facts.rs`), so a definition over `&&` is read as the conjunction it is, whatever it is named, and one that opens to the match is read as a conjunction in a hypothesis alone (`Reader::decision`): `prove()` proves `Holds(i < n && n < m)` from its halves and refuses `Holds(both(i < n, n < m))` from them, proves `Holds(n <= m || m <= n)` and refuses the same match written out, and reads `Holds(Bool/not(m <= n))` as `n < m` where it reads `match m <= n | true => false | false => true end` as nothing, in a goal and in a hypothesis alike.

## Known

- **A conjunction and a disjunction compile to what they compile to today.** Read off `wonder --stage cps-optm`, each spelling compiled alone: a recursion that ends in `x < 10 && all(rest)` is one loop, and so is one that ends in `both(x < 10, all(rest))`; a match on either keeps its second operand in the arm that needs it. They part where both operands are values already, which the operation joins in one instruction and the match takes a branch for.
- **A negation compiles to a branch more.** A guard on `a != b` is today one comparison, `xor` with `true` folded into the comparison that negates it (`fold_negated_comparisons`, `curios-cps/src/optimize/negated.rs`). Written as a match it is the comparison, a jump handing `0` or `1` to a join, and the join's own switch on it, and so are `xor` and `Bool`'s `==`: the shape [a finding](../compilation/000-findings.md) holds of every two-valued answer a program matches on. No time was found in it: 900 million turns of a loop on `a != b` take 2.37 to 2.43 s as it stands and 2.33 to 2.49 s as a match, and one on two conjuncts 1.75 to 1.89 s and 1.70 to 1.75 s, three runs of each interleaved at `b4551503e` on a machine that was not quiet.
- **The elaborator writes one of the four.** `a != b` is elaborated to the exclusive disjunction of `a == b` and `true` (`curios-elab/src/elaborate/binding.rs`), and `Bool/not` is declared as it, so a program that names no operator of `Bool`'s holds one. [The syntax reference](../../language.md) defines `a != b` as `Bool/not(a == b)`.
- **A call that steps to nothing stays the call it was written as.** A refusal prints `both(x, y)` where `x` is a variable, so a reduct over a definition holds a name and no match in its place. A guard written as a call of such a definition, or as a match in place, knows itself in its arms as a guard on an operator does, and one with its operands exchanged does not, in either form.
- **What stays.** `Bool`, its two literals and its match are Core's, and [the findings beside this file](000-findings.md) hold whether they need to be. A proposition apart by a law of `Bool`'s stays [its author's to carry](307-a-proposition-apart-by-bools-laws-is-proved-by-the-elaborator.md).

## Settled

- **The prover tells an operator by the shape its call opens to** (decided by the user on 2026-12-13). Opening stops at three matches where it stops at three nodes today: `match a | true => b | false => false end` is a conjunction, `match a | true => true | false => b end` a disjunction, and `match a | true => false | false => true end` a negation, in a goal as in a hypothesis. Every definition of one of the shapes is read as the operator is, and the compiler names none of them. What a proof it writes is stated over is the decision as it stands, so the term is a match where it is an operation today.
- **`a != b` is elaborated to a call of `/std`'s `Bool/not`** (decided by the user on 2026-12-13), which is what the reference says it is, by one slot of `SyntaxRegistry` filled in `curios-module/src/registry.rs`. A report folds that call back to `a != b` where `a == b` is written by the operator (`negated_written_equality`, `curios-surface/src/from_core.rs`; `negated_equality`, `curios-surface/src/spelling.rs`), as it folds the operation.
- **`Bool/not` is declared by its own match**, and `xor` and `==` by theirs over it, since a negation that is `xor` at `true` opens to no shape the prover reads.

## Weighed against it

- **Three slots naming `/std`'s `and`, `or` and `not` to the prover.** A name read once is cheaper to look for than a shape, and an author's own `both` stays unread.
- **A match written in the place of `a != b`.** It needs no slot, and leaves a report to fold a match back to an operator and two spellings of one negation that the checkers tell apart until they reach a case.
- **The operations kept below erasure**, found again in the branch by the optimizer: a pass to write an instruction no measurement asked for.

## Stages

1. **The prover reads the three shapes**, beside the operators. Check: each program under *What is wrong today* the prover refuses is accepted and kept as a test put to both checkers, with the control that a match of another shape, `match a | true => b | false => true end`, is read as none.
2. **The four are definitions of `/std`.** `and`, `or`, `xor`, `eql` and `not` are written as their matches, `a != b` is a call of `not`, the nodes leave Core with their laws in `curios-algebra`, and the prover's arms for them go. Check: no crate down to `curios-erase` names the four; each lemma of `/std/Bool` that holds by `Eq/refl()` today still does; `Eq()(both(x, y), x && y)` is accepted by `Eq/refl()`, two definitions of one match being one to both checkers; and `/std`, its tests and the corpus check.
3. **The stages below lose them.** The operations leave `curios-anf`, `curios-cps` and `curios-emit` where nothing else makes them, and so does the negation's fold with the three comparisons it alone writes. Check: the corpus's results and its modules' fuel are read beside the ones before it, and a loop that grows is named and argued.

## Open

- **Whether the jump that carries a literal is resolved first.** [The finding](../compilation/000-findings.md) that holds it, settled before stage 2, leaves a guard on `a != b` the one branch it is today. The stages stand without it, at the branch no measurement saw.

## Verification and retirement

It retires when no crate names the four, in Core or below, and each stage's check holds. It restates [A law is decided where it neither respells nor invents](../../design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md), [The carriers' algebra stays in conversion](../../design/arithmetic/the-carriers-algebra-stays-in-conversion.md), and what `curios-cps`'s README says of `&&` and `||`, and `curios-algebra`'s of the laws its table declares at `Bool`.
