# Nothing tells two equivalent propositions apart

**Decision.** Two propositions that imply one another may be taken as equal, and nothing in Curios refutes it. The principle is propositional extensionality, `(A: Prop, B: Prop, (A) -> B, (B) -> A) -> Eq()(A, B)`. Curios does not prove it. A program may assume it, as a parameter, and from that assumption alone no program proves `False`. A rule by which one does is a fault of soundness, whichever checker holds the rule and though it needs the assumption, and is mended ahead of what refuses a correct program.

**Rationale.**

- **It is what a proposition means where proofs are irrelevant.** Any two proofs of a proposition are one value ([`Prop` is strict, proof-irrelevant, and definitionally K](prop-is-strict-proof-irrelevant-and-definitionally-k.md)), so a proposition holds one value or none, and two that imply one another hold the same. The set-theoretic model of such a theory reads a proposition so, and the principle is true in it ([Carneiro, *The Type Theory of Lean*](https://github.com/digama0/lean-type-theory/releases/download/v1.0/main.pdf)). That model does not show Curios consistent: it also holds a function that decides every proposition, and Curios proves that there is none where the answer is data ([Strict positivity, modulo polarity](strict-positivity-modulo-polarity.md)). What is held to here is the principle, which that refutation does not reach.
- **What refutes it is one equation away from `False`.** Each rule that did so needed an equation between a proposition and one that wraps it, and nothing more. No program states one today. Any later rule that let one be proved would have proved `False` with it, far from the rule at fault.
- **A rule that reads what a proof is made of is where it breaks.** A proof has no make of its own: what holds it may be equal to it. So a clash, a size and a polarity are read off a proof only as far as they hold of every proposition equal to the one it proves. A declaration that names a family in its own index is refused for this reason already ([Strict positivity, modulo polarity](strict-positivity-modulo-polarity.md)).
- **It is held by tests and proved by nobody.** Each such rule is given a test, a program that assumes the principle and proves `False` by it, and is to be refused.

**Rejected.**

- **Saying nothing of it**, as [Agda does](https://agda.readthedocs.io/en/latest/language/without-k.html) outside its `--without-K`: it accepts more recursions, and leaves a program that assumes the principle to find out what else it assumed. Rocq had such a recursion, and [tightened its guard in 8.5](https://rocq-prover.org/doc/v8.20/refman/changes.html), which "restores compatibility of Coq's logic with the propositional extensionality axiom".
- **The principle as an axiom of the language**, as Lean has it: a new constant for both checkers to trust, for proofs that no program has asked for. What it would need first is this decision, which leaves it open.
