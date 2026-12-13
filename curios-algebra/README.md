# curios-algebra

The carriers' algebra over abstract atoms: what conversion decides about the carriers — the arithmetic of `Nat` and `Int`, where a window or a literal falls among a concatenation's operands, the round trips between carriers, and the strength of what a comparison concludes — stated without the terms it is decided over. Both checkers reach it through `curios-core`, which decides which terms are one atom and rebuilds results from the terms it was given, and through `curios-analysis`'s conversion chain; the elaborator's packed-literal view and its procedure proving a bound from the facts in scope read its forms directly. Which crate owns which part of the algebra, and why its laws are decided in conversion, is [The carriers' algebra stays in conversion](../documentation/design/arithmetic/the-carriers-algebra-stays-in-conversion.md); the algorithms and their contracts belong to the crate rustdoc.

## Design

### The mathematics has one owner, and it names no term

**Decision.** This crate depends directly on `curios-num` alone, and its source names no `Term`, `Intrinsic`, elaborator context or certifier type. It reasons over an `Atom`, a handle its caller hands out, and a summand carries an origin of the caller's choosing, handed back untouched so the caller rebuilds a result from the terms it came from.

**Rationale.** Over bare atoms a rule is stated once, tested against concrete values without a checker, and reached by every carrier from one implementation — where a rule interleaved with term reading can drift between carriers — `x + 1 <= y` meeting `x < y` at `Int` and not at `Nat`. An atom's identity is settled before its handle is handed over, so nothing here asks for conversion or reduction and the crate cannot acquire the rest of the compiler through callbacks.

**Rejected.** A crate that named `Term`, which could not be tested over independent atoms; a host trait exposing conversion and reduction, which would let the caller make a mathematical decision on this crate's behalf.

### A conclusion carries its strength, and inversion's type cannot carry sufficiency

**Decision.** A comparison concludes a `Deduction` — equal, impossible, an equivalent residual, or undecided — or a `Conclusion`, which adds a residual that is merely sufficient. Inversion is handed `Deduction`s only.

**Rationale.** `x · f = x · g` holds when `f = g` and, at `x = 0`, whatever `f` and `g` are, so conversion may check `f = g` to establish the equation and inversion may never deduce it. Enforced by leaving a rule out of inversion's entry, the restriction would be one nothing in the result says; a type with no sufficient variant makes it one a caller cannot forget.

### Atom identity is the caller's, and a collision never merges

**Decision.** Two handles are two atoms. What makes two terms one atom — one term as written, and at `Bool` two comparisons that state one proposition — is the caller's, stated once in `curios-core`'s `atoms` module. So is the rank an atom is ordered by (`Rank`): a key this crate compares and hashes, and a tie it asks of the caller's where two keys are one (`Tie`), read as nothing else. `curios-core` states a term's shape as the key and, as the tie, its identities by age, each by the positions it holds, so the order reads no count of what its caller minted.

**Rationale.** Identity is a fact about a carrier's terms, and the carriers disagree on it: two comparisons that state one proposition are one atom of a truth value, while every other atom is matched as written, a list's element as a number is; what conversion holds one besides is the classing's to find. Keeping it out lets one algorithm serve both, and makes a hash collision in the caller's keys cost a probe rather than a false equation. A comparison here is transitive over handles, and over a caller's terms only where the caller hands one handle to every two terms that convert: `curios-analysis`'s chain has each checker class a pair's opaque atoms by its own conversion, and the readers its operations, before the pair is read ([A term is one where conversion says so](../documentation/design/arithmetic/a-term-is-one-where-conversion-says-so.md)).

### An operation's meaning is stated once, and its mapping is Core's

**Decision.** `Operation` names each operation this crate gives a meaning to — sum, truncated or group difference, product, the two halves of a division, the bitwise operations, the shifts, a power, the comparisons and the conversions between carriers — and states its meaning once: which operands bound its result (`bound_reads`, `upper_bound`), what it is at least (`lower_bound`), which operation it is the residual of (`residual_of`), which identities it satisfies at `Int` (`bitwise_identity`, `shift_identity`), and which conversion undoes which (`undoes`, over `round_trip`). A power, a quotient, a remainder and a right shift at either carrier, and a natural's bitwise operations, state no bound and no identity here but that a shift by no bits is its value: each is its defining equations', which `/std` states and a reducer steps, and a bound of one is a lemma of its subject. Which concrete operation is which is `curios-core`'s `Intrinsic::algebra`, an exhaustive match. An intrinsic is declared an operation only where an implemented rule reads it at its carrier.

**Rationale.** Stated per operation, the bound criterion — an operand is read where the result is not antitone in it — is a fact checked arm by arm without reading term plumbing, and an intrinsic joins a law by being declared an operation of that kind; declaring only what a rule reads keeps membership from enabling an identity nothing implements.

### An `abs` reads its operand as a scale over what is left

**Decision.** `Scale` reads a combination's coefficients as the greatest literal that divides them all and whether the one that leads is below zero, and the combination is that scale's divisor times what is left: a combination that shares no literal factor and leads above zero. An `abs` is the factor times what is left's.

**Rationale.** Dividing by the signed scale is what no substitution undoes: a literal factor of every coefficient divides every instance, and a combination and its negation leave one thing, so `abs(a - b)` and `abs(b - a)` are one term with no rule that pairs two nodes. Which coefficient leads is the caller's to say, as atom identity is: Core orders the monomials by their atoms.

**Rejected.** Negating only a combination whose every coefficient is below zero, which leaves `abs(a - b)` and `abs(b - a)` two terms, for a rule pairing opposite operands to join; and a homomorphism of the product, `abs(a * b) = abs(a) * abs(b)`, which is decided where the product still stands and refused where a fold has distributed it, so a verdict would follow a spelling.

### A power is its recursion on the exponent, and nothing more is read of it

**Decision.** `Family::Exponent` states a power by the two equations a recursion on its exponent has: `pow(x, 0)` is one, and `pow(x, y + 1)` is `pow(x, y) · x`. Core's fold takes the second once for each successor the exponent's floor holds, one literal where the base is one and so many factors where it is not, and leaves what is under the floor one atom, `pow(x, m)`, whatever `m` is. `Operation::Power` has no bound: that a power of a positive base is positive is a lemma by induction, as a power of a sum, of a product, of a power and of one are, `/std/Nat/pow`'s. A left shift is its value times that power at base two, at `Nat` and, widened, at `Int`, so `shl(1, k)` and `pow(2, k)` are one atom at every count.

**Rationale.** The two steps are what a definition by `match` would have, so a proof about a power recurses on its exponent's successor as a proof about any `Nat` does, and what both checkers decide of one is what either would of the same definition written in Curios. A law past them is a theorem, which its author states and cites where it is read, and no checker need hold.

**Rejected.** The exponent a morphism from `(ℕ, +, 0)` into `(ℕ, ·, 1)` in conversion, the normal form Mathlib's `ring` keeps: it is closed under substitution, and it is a theorem the trusted base would hold beside the recursion that proves it. The high-school identities whole, a power of a power and a power of a product of bases: beside `pow(x, 2) = x · x` the first gives the second, which at two literals is `pow(6, a)` against `pow(2, a) · pow(3, a)`, a base to factor, and no finite set of identities is complete for exponentiation over the naturals (Wilkie 1980, Gurevič 1988).

### A law is stated once per family, and declared per operation

**Decision.** `Family` names each kind of law conversion decides — unit and absorber at either position, idempotence, self-cancellation, commutativity, associativity, distribution, dual, successor seam, cancellation, the inverse pair and the exponent — and `laws` states each family's laws once, as equations between `Expr`s over variables and a carrier's `Constant`s. `TABLE` declares, for each operation at each carrier, exactly the families conversion decides for it, with its constants: `And` at `Bool` has the unit `true` and the absorber `false` on the left alone, its definition matching on its first operand, at ℕ the absorber `0` and no unit, and at ℤ the absorber `0` and the unit `-1`. `curios`'s `tests::laws::generated` spells every instance as Curios source and holds it through both checkers and at closed values.

**Rationale.** Stated at each carrier by hand under a convention, a law true at two carriers slips past the convention — the `<`/`<=` seam is the case. Declared once and instantiated, the row at every carrier is a consequence, and a family declared where no procedure decides it fails there instead of going unstated. At `Bool` the table is held from the other side too: a test requires it to declare of each connective exactly the steps its definition takes at a literal first operand, so no step the fold takes goes unheld by the audit, and no law past the definition is the trusted base's.

**Rejected.** Declaring a carrier a member of a structure — ℕ a commutative semiring, `Bool` a Boolean algebra — and deriving its laws, which enables every law of the structure where conversion decides some. `map`, `fold`, `get`, `slice` and `replicate` are in no family, since their laws take a function operand, read a binder or carry a bound, and stay rows written by hand.

### A comparison has one linear form, in one total order

**Decision.** `LinearForm` is a comparison read as the difference of its sides over ℤ: each monomial once, its atoms in rank order, the monomials lexicographically ordered, the constant separated, and the atoms known non-negative recorded beside it. Atoms of equal rank are ordered as their caller handed them out.

**Rationale.** A relation stated two ways — commuted, reassociated, a term moved across — is one form, so a reader outside the converters can ask what conversion decides of a comparison. The second key is reached only when ranks collide, where it orders two atoms and never merges them.
