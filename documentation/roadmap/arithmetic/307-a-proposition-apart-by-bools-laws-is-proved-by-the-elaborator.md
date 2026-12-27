# A proposition apart by `Bool`'s laws is proved by the elaborator

**Not refined yet.** This specification keeps the step the elaborator would write where a term's type and the type expected are apart by a law of `Bool`'s alone — a unit or an absorber on the right operand, double negation, De Morgan, absorption, distribution — from `/std`'s `Bool` lemmas, as it writes `Int`'s, so that its author writes nothing for it. It waits for a consumer: `Bool`'s laws are out of both conversions ([A law is decided where it neither respells nor invents](../../design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md)), the few uses `/std` made of them written by hand, and the elaborator writes no step that cites one: the prover reads a negated guard's false arm, and a decision negated twice, as the decision by a split on a decision, each case by `not`'s own steps (decided by the user on 2026-12-10), where what is negated is a comparison of `Nat` or `Int`.

## What is missing

With `Bool`'s laws out of both conversions, a proposition apart by one is refused, and its author carries it by `/std`'s lemmas: `Holds(b && a)` where `Holds(a && b)` is asked, or a hypothesis `Holds(Bool/not(a || b))` read as `Holds(Bool/not(a) && Bool/not(b))`.

## What is known

- **What was read of them.** Where they left conversion, `/std` leant on them at nine sites in seven declarations and the 32 programs at none: a proposition or a bound apart by `||`'s right absorber or unit, six, now written by hand (`Ordering/chains`'s `then` and `List/ord`'s `chains` two each, `Set/has`'s `either`, `http/Response`'s `empty`), and a proof the prover writes of an `!=` goal, three (`Map/internal/Node`'s `across`, `all_miss` and `two_keys`), which it now splits on the goal's comparison. The tests leant on them where they stated a law of `Bool`'s as conversion's, rows now on the refused side, and where the prover read a negated guard's false arm, which it now proves by a split. De Morgan, absorption and distribution were read nowhere but the law suite's own rows.
- **A negation undone is a comparison's alone.** The prover reads the false arm of `match a != b | true => … | false => … end`, and a hypothesis `Holds(Bool/not(a != b))`, as `a == b` where the two are numbers, whose comparison it takes into its linear view (`Reader::decision` and `guard`, `curios-elab/src/entailment/facts.rs`). At `Str`, and over a variable `p: Bool` in `match Bool/not(p)`, `prove()` refuses the same claim, "nothing discharged `Holds(a == b)`", and the true arm's is accepted. `/std` and the programs check without it.
- **A procedure that decides them.** Conversion decided an identity of two `Bool` formulas over their atoms, by a truth table from `e2c8a7ecc` and a decision diagram from `91c339a5a`, until `Bool`'s laws left conversion (`ecfb06b2f`): agreement at every assignment of the atoms, taken as independent, is equality, and anything else is undecided. On the elaborator's side the same decision would say which identity holds, and the prover would write it as a certificate a theorem of `/std` checks by computing a normal form of `Bool`'s, as it writes a bound's.

## Refinement

- Which laws it writes, the right units and absorbers `/std` met first, and De Morgan and absorption once a consumer meets them.
- Where it meets the prover, which reads a negated comparison as its dual, splits a goal on a comparison and reads a negation undone by a split.
- What the steps cost: `growth_slopes`, and each checker's time over `/std` in `prelude_build_measurements`.

It retires when a proposition apart by the laws refinement names is accepted with its step written by the elaborator, and the certifier checks that step.
