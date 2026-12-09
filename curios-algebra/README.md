# curios-algebra

The carriers' algebra over abstract atoms: what conversion decides about the carriers — the arithmetic of `Nat` and `Int`, the Boolean laws, the free monoid a sequence is, the round trips between carriers, and the strength of what a comparison concludes — stated without the terms it is decided over. Both checkers reach it through `curios-core`, which decides which terms are one atom and rebuilds results from the terms it was given, and through `curios-analysis`'s conversion chain; the elaborator's packed-literal view and its procedure proving a bound from the facts in scope read its forms directly. Which crate owns which part of the algebra, and why its laws are decided in conversion, is [The carriers' algebra stays in conversion](../documentation/design/arithmetic/the-carriers-algebra-stays-in-conversion.md); the algorithms and their contracts belong to the crate rustdoc.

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

**Rationale.** Identity is a fact about a carrier's terms, and the carriers disagree on it: two comparisons that state one proposition are one atom of a truth value, while every other atom is matched as written, a list's element and a word's chunk as a number is; what conversion holds one besides is the classing's to find. Keeping it out lets one algorithm serve both, and makes a hash collision in the caller's keys cost a probe rather than a false equation. A comparison here is transitive over handles, and over a caller's terms only where the caller hands one handle to every two terms that convert: `curios-analysis`'s chain has each checker class a pair's opaque atoms by its own conversion, and the readers its operations, before the pair is read ([A term is one where conversion says so](../documentation/design/arithmetic/a-term-is-one-where-conversion-says-so.md)).

### An operation's meaning is stated once, and its mapping is Core's

**Decision.** `Operation` names each operation this crate gives a meaning to — sum, truncated or group difference, product, the two halves of a division, the bitwise operations, the shifts, a power, the comparisons, the conversions between carriers, `min` and `max`, and a float's sum, product and fused multiply-add in each rounding direction — and states its meaning once: which operands bound its result (`bound_reads`, `upper_bound`), what it is at least (`lower_bound`), which it never exceeds (`dominators`), which operation it is the residual of (`residual_of`), which identities it satisfies (`bitwise_identity`, `shift_identity`), and which conversion undoes which (`undoes`, over `round_trip`). An operation that is another at a divisor it names is stated as that one: a right shift by `k` is the quotient by `2ᵏ`, and its bounds and dominators are the quotient's, read at that divisor. Which concrete operation is which is `curios-core`'s `Intrinsic::algebra`, an exhaustive match. An intrinsic is declared an operation only where an implemented rule reads it at its carrier.

**Rationale.** Stated per operation, the bound criterion — an operand is read where the result is not antitone in it — is a fact checked arm by arm without reading term plumbing, and an intrinsic joins a law by being declared an operation of that kind; declaring only what a rule reads keeps membership from enabling an identity nothing implements.

### A float's sign operations are a magnitude under a sign

**Decision.** `SignMagnitude` reads a composition of binary64's `neg`, `abs` and `copysign` over its caller's values as one value's bits below the sign, under a sign bit that is clear, set, some value's, or some value's flipped, and `form` writes each reading one way: the value, its negation, its absolute value, that negated, or a `copysign` whose magnitude carries no sign operation and whose sign carries at most a negation. It compares two values only for equality, which tells a value under its own sign from one under another's.

**Rationale.** Each of the three moves one bit and reads no other, on every pattern, so the reading is complete: two compositions are one pattern at every assignment exactly when they are one form, and the module's tests hold both directions to `curios_num::Floating`. A form rather than a list of laws gives one verdict however a composition is nested.

**Rejected.** A rule per pair of operations — `neg` of `neg`, `abs` of `neg`, `copysign` of `copysign` — which decides the pairs listed and leaves `copysign(a, abs(b))` to be found. Reading a sign through an operation that rounds: `neg(a + b)` and `neg(a) + neg(b)` differ where the sum is a zero and under a directed rounding, and a product of two NaNs answers the greater pattern, its sign included.

### `min` and `max` are the meet and the join, read over the comparison's verdicts

**Decision.** `Lattice` states what a comparison reads of a `min` or a `max` of a total order — a meet is at most each operand and at least what is at most all of them, a join the mirror — as functions of the verdicts the comparison already reached of the operands, and which of two leaves a verdict leaves standing (`keeps`). A leaf another answers for is dropped by a verdict alone.

**Rationale.** The equations are those of a semilattice with a successor that distributes, the theory Agda decides of its universe levels and `curios-core`'s `Level` normalizes. Stated over verdicts, the four order facts and the dropping rule are one text for `Nat` and for `Int` and are held to closed values without a term. Dropping by verdict needs the order the comparison decides to be transitive, since a leaf dropped for one that is dropped in turn must have been at least the one that stays; `curios-core` holds its comparison to that over a roster of shapes each operation joins.

**Rejected.** A sorted tree as the fold's normal form, which respells every node it is handed where two trees are compared once, as `&&` and `||` are; a `min` that asks the arm it stands in for the comparison of its two operands alone, under which its commutation holds outside the arm and not inside it ([The carriers' algebra stays in conversion](../documentation/design/arithmetic/the-carriers-algebra-stays-in-conversion.md)); and a sum with `min` and `max` decided whole, `min(a + c, b + c) = min(a, b) + c` at a symbolic `c`, since deciding the equations of idempotent semifields, of which the integers under `max` and `+` are one, is co-NP-complete ([Equational theories of idempotent semifields](https://arxiv.org/abs/2402.09876)).

### An `abs` and a `sign` read their operand as a scale over what is left

**Decision.** `Scale` reads a combination's coefficients as the greatest literal that divides them all and whether the one that leads is below zero, and the combination is that scale's divisor times what is left: a combination that shares no literal factor and leads above zero. An `abs` is the factor times what is left's, and a `sign` is what is left's, flipped where the scale negates.

**Rationale.** Dividing by the signed scale is what no substitution undoes: a literal factor of every coefficient divides every instance, and a combination and its negation leave one thing, so `abs(a - b)` and `abs(b - a)` are one term and `sign(a - b)` is `sign(b - a)` negated with no rule that pairs two nodes. Which coefficient leads is the caller's to say, as atom identity is: Core orders the monomials by their atoms.

**Rejected.** Negating only a combination whose every coefficient is below zero, which leaves `abs(a - b)` and `abs(b - a)` two terms and takes a pairing of opposite operands that `sign` cannot share, its two readings differing by a negation outside the node; and a homomorphism of the product, `abs(a * b) = abs(a) * abs(b)`, which is decided where the product still stands and refused where a fold has distributed it, so a verdict would follow a spelling.

### A power's exponent is a morphism, and nothing is read of its base

**Decision.** `Family::Exponent` states a power as a morphism from `(ℕ, +, 0)` into `(ℕ, ·, 1)` at a fixed base: `pow(x, 0)` is one, `pow(x, y + z)` is `pow(x, y) · pow(x, z)`, and so `pow(x, y + 1)` is `pow(x, y) · x`. `Operation::Power` is at least one where its base is, and at least its base where its exponent is at least one too. Core's fold reads the exponent in the sum's normal form: its floor is so many factors of the base, one literal where the base is one, and each monomial is a power of its own, an atom of the product, repeated by the monomial's literal coefficient. A left shift is its value times that power at base two, so `shl(1, k)` and `pow(2, k)` are one atom.

**Rationale.** It is the normal form Mathlib's `ring` keeps for a variable exponent, and it is closed under substitution: whatever is put for an exponent's atom, a sum splits and a literal becomes factors, and whatever is put for the base, the atom stays an atom over it, compared up to conversion. A floor as factors is what lets a proof about a power recurse on its exponent's successor.

**Rejected.** The high-school identities whole, a power of a power and a power of a product of bases: beside `pow(x, 2) = x · x` the first gives the second, which at two literals is `pow(6, a)` against `pow(2, a) · pow(3, a)`, a base to factor, and no finite set of identities is complete for exponentiation over the naturals (Wilkie 1980, Gurevič 1988). A tactic's miss there is a goal left open; in conversion it is a law that fails at a term put for its variable.

### A law is stated once per family, and declared per operation

**Decision.** `Family` names each kind of law conversion decides — unit and absorber at either position, idempotence, self-cancellation, commutativity, associativity, complement, nested cancellation, distribution, dual, successor seam, cancellation, the length homomorphism and the inverse pair — and `laws` states each family's laws once, as equations between `Expr`s over variables and a carrier's `Constant`s. `TABLE` declares, for each operation at each carrier, exactly the families conversion decides for it, with its constants: `And` at `Bool` has the unit `true` and the absorber `false`, at ℕ the absorber `0` and no unit, and at ℤ the absorber `0` and the unit `-1`. `curios`'s `tests::laws::generated` spells every instance as Curios source and holds it through both checkers and at closed values.

**Rationale.** Stated at each carrier by hand under a convention, a law true at two carriers slips past the convention — the `<`/`<=` seam is the case. Declared once and instantiated, the row at every carrier is a consequence, and a family declared where no procedure decides it fails there instead of going unstated. At `Bool`, whose decision diagram decides every identity of the connectives, the converse is held too: a test evaluates every family of a connective at every value and requires the table to declare each that holds, but for what declared families give, so no decided law goes unheld by the audit.

**Rejected.** Declaring a carrier a member of a structure — ℕ a commutative semiring, `Bool` a Boolean algebra — and deriving its laws, which enables every law of the structure where conversion decides some. `map`, `fold`, `get`, `slice` and `replicate` are in no family, since their laws take a function operand, read a binder or carry a bound, and stay rows written by hand.

### A comparison has one linear form, in one total order

**Decision.** `LinearForm` is a comparison read as the difference of its sides over ℤ: each monomial once, its atoms in rank order, the monomials lexicographically ordered, the constant separated, and the atoms known non-negative recorded beside it. Atoms of equal rank are ordered as their caller handed them out.

**Rationale.** A relation stated two ways — commuted, reassociated, a term moved across — is one form, so a reader outside the converters can ask what conversion decides of a comparison. The second key is reached only when ranks collide, where it orders two atoms and never merges them.

### A word's measures are its caller's

**Decision.** A `Word` is generic over an `Alphabet`, which supplies the arithmetic and identity of the word's numbers, a chunk's length, how a position is rooted through the windows it is read through, and where an operand begins inside a root. The free monoid's decisions are stated here: the normal form, window fusion, the prefix strip and its verdicts, and when two positions are one.

**Rationale.** A window's offset and length are `Nat`s whose normal form under addition includes Euclid's recombination, which reads which summand is the remainder of which division — terms this crate never sees — so summed here, windows that fuse would stop fusing. Read through the alphabet, a number is read only where it is compared. The alphabet converts and reduces nothing, so it is not the host trait rejected above.

**Rejected.** Offsets and lengths held here as `Combination`s, which still need the recombining sum and add an atom table per comparison.
