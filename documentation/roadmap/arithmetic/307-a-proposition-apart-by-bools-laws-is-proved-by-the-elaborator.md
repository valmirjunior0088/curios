# A proposition apart by `Bool`'s laws is proved by the elaborator

**Not refined yet.** This specification keeps the step the elaborator would write where a term's type and the type expected are apart by a law of `Bool`'s alone — a unit or an absorber on the right operand, double negation, De Morgan, absorption, distribution — from `/std`'s `Bool` lemmas, as it writes `Int`'s, so that its author writes nothing for it. It waits for a consumer: [The trusted base computes, and the library proves](102-the-trusted-base-computes-and-the-library-proves.md) takes `Bool`'s laws out of both conversions with no step written for them, the few uses `/std` makes of them written by hand (decided by the user on 2026-12-10).

## What is missing

With `Bool`'s laws out of both conversions, as `arithmetic/102`'s stage 5 takes them, a proposition apart by one is refused, and its author carries it by `/std`'s lemmas: `Holds(b && a)` where `Holds(a && b)` is asked, or a hypothesis `Holds(Bool/not(a || b))` read as `Holds(Bool/not(a) && Bool/not(b))`.

## What is known

- **What is read of them today.** `/std` leans on `Bool`'s laws at six sites in five declarations, its tests and the 32 programs at none, and De Morgan, absorption and distribution at none but the law grid's own rows, as `arithmetic/102` counts them under *What was measured*.
- **A procedure that decides them.** Conversion decided an identity of two `Bool` formulas by a decision diagram over their atoms, from `e2c8a7ecc` until `arithmetic/102`'s stage 5 removes it: agreement at every assignment of the atoms, taken as independent, is equality, and anything else is undecided. On the elaborator's side the same decision would say which identity holds, and the step writer of `arithmetic/102` would write it as steps of `/std`'s lemmas from a normal form of `Bool`'s, as it writes a ring's.

## Refinement

- Which laws it writes, the census's right units, absorbers and double negation first, and De Morgan and absorption once a consumer meets them.
- Where it meets the prover, which reads a negated comparison as its dual and splits a goal on a comparison.
- What the steps cost, read as `arithmetic/102` reads its own.

It retires when a proposition apart by the laws refinement names is accepted with its step written by the elaborator, and the certifier checks that step.
