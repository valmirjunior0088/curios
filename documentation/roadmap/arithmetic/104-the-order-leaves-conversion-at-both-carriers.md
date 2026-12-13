# The order leaves conversion at both carriers

**Adopted.** A comparison of `Nat`'s or `Int`'s reduces by closed computation and by its defining equations, and every other fact of the order is a lemma of `/std` a proof cites, so both checkers compute a bound and neither decides one: the oracle of bounds, the cancellation of a common summand, the reading of a negation as its dual and the linear views leave the certifier's dependency closure. It is one part of a commitment the user adopted on 2026-12-01, that the trusted base computes and the library proves: the laws of `Nat`'s other operations have left, each a lemma its author cites ([A law is decided where it neither respells nor invents](../../design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md)), [An integer is a family declared over the naturals](107-an-integer-is-a-family-declared-over-the-naturals.md) takes `Int` out of Core once the order has left, and [The ring's equations and the theory leave the trusted base](108-the-rings-equations-and-the-theory-leave-the-trusted-base.md) holds what is then left. The user cut it so, and settled the points under *Settled*, on 2026-12-13.

**Its next step is a delivery**, stage 3, and nothing holds it back.

## What is wrong today

- **Both checkers decide the order.** A comparison the reducer cannot compute asks an oracle (`nat_bound`, `nat_least` and `through_minuend`, in `curios-core/src/reduce/intrinsic/`), two comparisons are one where their linear views agree (`curios-core/src/linear.rs`, read by `align_comparisons` and `one_proposition`), and a guard answers its dual in both reducers. So `x - y <= x` holds by `True/qed()`, a law no term states.
- **A wrong law is a route to `False` in both checkers**, which share every one, so nothing checks one a second time. None of the 21 tickets of [the soundness board](../../../xboard/README.md) is a law's, so what this answers is the size and the kind of what is trusted, and no incident.

## What was read

By a scratch build of this compiler at `c63d65473` with the order's laws off in what both checkers share, each refusal asked again with them on and recorded, over `/std` with its tests and the 32 programs of the corpus.

- **The order cannot leave `Nat` alone.** Off at `Nat` and standing at `Int`, with the four defining equations of `Int/le` kept, `x + z <= y + z` is `x <= y` at integers and is not at widened naturals, and three equations that each hold by `Eq/refl()` chain to `(a + c <= b + c) = (a <= b)`, which does not. Off at both, the links and the chain agree.
- **206 of the 3,739 declarations of `/std` use a law of the order**, at 371 sites, all but 13 of them directly under `Holds`. No program of the corpus uses one, and no test.
- **A proof written by hand uses one in 116**: `True/qed()` at `n <= n` or in a guard's false arm, a hidden bound that is reflexive, `0 < n` handed where `n != 0` is asked, a match with no arm on a bound a law refutes, and, in 22 of them, the proofs of the order's own laws.
- **`prove()` decides each shape a program meets**: `n <= n`, `n == n`, each reading of `n != 0`, `a + c <= b + c` from `a <= b`, `x - y <= x`, a guard's dual, and a bound the facts refute. Its proofs cite every law they use.
- **The certifier asks no more than the elaborator**: with the order off it meets a law in no declaration the elaborator did not report.

## Settled

- **Both carriers at once**, in both checkers, so conversion stays one relation ([Conversion is one relation in both checkers](../../design/soundness/conversion-is-one-relation-in-both-checkers.md)). `Int`'s comparisons keep as their definition the four cases over `Nat`'s that `/std/Int/le` and `/std/Int/eql` state.
- **A proposition conversion does not compute is proved by its author, and the elaborator writes no step unasked.** `True/qed()` is the proof of what computes and `prove()` the proof of what follows from the facts in scope, and a term whose type is another proposition is a mismatch, as any other is. A hidden bound is filled by the prover as today. A step written at every mismatch is a coercion no reader sees, for uses no program of the corpus has.
- **That every integer is one of its two forms comes from `Int/abs`**, until the carrier leaves and a family's match says it. `Int` has no eliminator, and no equation of its operations gives the fact: `Int/view` takes it today from a failed `+0 <= i` read as `+0 <= -1 - i`, a law of the order. A magnitude widened back is `x` where `+0 <= x` reduces to `true` and `+0 - x` where it reduces to `false`, in an arm of a match on it too, as `min`, `max` and `Nat/shr` compute; the rule stands in both checkers already, on the order's oracle, and `Int/view` proves its second arm from it by a lemma.
- **What the bitwise operations hold at `Int` stands until the carrier leaves.**
- **What the terms cost gates nothing out of all proportion**: each checker's time over `/std` is read at the retirement, and an increase is filed as an uncertain finding of [compilation](../compilation/000-findings.md)'s.

## Weighed against it

- **The order out at `Nat` alone, `Int`'s standing until the carrier leaves**: conversion is then transitive only where `Int`'s comparison of two widened naturals is not `Nat`'s, and 268 declarations lean on its being so.
- **The elaborator writing the step where conversion refuses**, for the user's programs to check unchanged: a mechanism at every mismatch for uses the corpus does not have, and `True/qed()` then states what computes in one place and what follows in another.

## Peers

Lean's `omega` records a truncated difference as the two cases its subtrahend makes and builds the proof the kernel checks from lemmas it names ([frontend](https://lean-lang.org/doc/api/Lean/Elab/Tactic/Omega/Frontend.html)). Mathlib derives every bound of a truncated subtraction from one law, `a - b ≤ c ↔ a ≤ c + b` ([`OrderedSub`](https://florisvandoorn.com/carleson/docs/Mathlib/Algebra/Order/Sub/Defs.html)), which `sub_le` follows. Coq Modulo Theory keeps the decision in conversion and the extracted hypotheses out of reduction ([Jouannaud and Strub](https://hal.archives-ouvertes.fr/hal-01664457v1)), which is what leaves here.

## Stages

Each stage's check, beside what it names: `/std`, its tests and the corpus check, and each verdict that moves is named and argued.

3. **`/std` proves what it took from conversion.** A widened magnitude is read by its operand's sign test, and `Int/view` rests on it. The order's laws go by induction, at `Int` through its two forms, and the rest by `prove()` or the lemma. Check: with the order off in a scratch build, no site is left.
4. **The order leaves both conversions.** A comparison steps by its equations; the oracle, the cancellation, the dual and the readers of the linear views go from both checkers; `linear.rs` moves to the elaborator, where the prover and `convert/linear.rs` read it; and the order's rows leave the law table and the grid under `curios/src/tests/laws/`. Check: a test put to both checkers holds that neither takes two comparisons for one by more than a congruence, closed computation and their defining equations, and the certifier's dependency closure holds no linear view.

## Verification and retirement

Each stage's check, then: `/std`, its tests and the corpus check, and each checker's time over `/std` is read. The documents that state the order as conversion's are restated: [The carriers' algebra stays in conversion](../../design/arithmetic/the-carriers-algebra-stays-in-conversion.md) to the ring alone, [A bound is stated in a decided proposition and discharged by reduction](../../design/arithmetic/a-bound-is-stated-in-a-decided-proposition-and-discharged-by-reduction.md), [A bound that follows from the facts in scope is proved by the elaborator](../../design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md), [A law is decided where it neither respells nor invents](../../design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md), [Case equations and their key](../../design/soundness/case-equations-and-their-key.md), `documentation/language.md` where it states the bounds reduction decides, and the READMEs of the crates each stage changes. What links to this file is restated to the owner each rule went to, and this file is deleted.
