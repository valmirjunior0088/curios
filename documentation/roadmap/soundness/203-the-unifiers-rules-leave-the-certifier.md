# The unifier's rules leave the certifier

**Whoever reads the trusted base reads a unifier whole, for conclusions a term could state.** The certifier types an arm of a match by solving the equations between the value's indices and the case's, with seven rules and their side conditions, and it runs the elaborator's own code to do it. So a rule taken wrongly is taken by both checkers at once, and nothing after them would tell. All but two of the rules conclude what an ordinary proof says. This leaves the certifier deletion and the solution of a variable: what the others decide, the elaborator writes as a term, which the certifier checks as it checks any other. No proof of `False` came of a rule of inversion's, so what this answers is the size and the kind of what is trusted, and no wrong solution.

**It may refuse a match accepted today**, where the elaborator does not find the term for what a rule concluded. That is a cost [the steps it is built on](../arithmetic/100-an-arm-learns-what-its-index-equations-say-a-step-at-a-time.md) may not have, and why it stands apart from them.

**Blocked on that specification**, which releases it: the elaborator has to solve by steps before a rule can go. The user adopted it on 2026-12-09, and on 2026-12-22 put it after the rest of its area's adopted work, since taking conflict out of the certifier refuses matches accepted today and which way out to take is open.

## What is wrong today

- **The trusted base solves an arm's index equations.** Each checker specializes an arm by the most-general solution of `actual indices ~ case targets`, and both run one unifier for it, `curios-analysis`'s (`curios-analysis/src/invert.rs`, 1,092 lines at `dfa0cad35a`, `solve_indices`), whose rules are deletion, solution, a field read's solution, injectivity, a literal's eta, conflict and cycle ([An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)), and which decides an equation between two operations of `Nat` or `Int` by the ring's laws, a sum's summands cancelled or a symmetric operation's two orders taken for one (`peel_intrinsic`, `curios-core/src/spine.rs`). The certifier's arm rule binds each solved variable and excuses an arm the rules rule out (`curios-cert/src/certifier/infer/eliminate.rs`).
- **A wrong rule is a route to `False` in both checkers at once.** A solution that does not hold specializes an arm at values it is never taken at, and a conflict or a cycle that does not hold excuses an arm a value reaches. The two checkers run the same unifier, so a rule the certifier takes wrongly the elaborator takes too. None of the 24 tickets of [the soundness board](../../../xboard/README.md) is a wrong rule of inversion's; two graded a recursion through what it had solved.
- **Most of what it decides is what a term can state.** Injectivity is a constructor's no-confusion, conflict its disjointness, a cycle a refutation by size, a field read's solution a congruence of its projection, and a literal's eta the field-wise equations eta gives. What only the trusted base can do is substitute: a variable solved is bound in the arm, which a term inside the arm cannot do.

## What was measured

By a probe on standard input at the compiler built from `a1132824c`. What was measured of the terms themselves is [the steps' specification's](../arithmetic/100-an-arm-learns-what-its-index-equations-say-a-step-at-a-time.md#what-was-measured).

- **A match with variable indices needs solution alone, and Curios writes the rest today.** Over `induct Vec(A: Type): (n: Nat) -> Type` with `nil(): (0)` and `cons(n: Nat, x: A, xs: Vec(A)(n)): (n + 1)`, `head` over `Vec(A)(k + 1)` with no `nil` arm is accepted, the unifier's conflict excusing it. So is the same `head` written as `go(v, Eq/refl())`, where `go` takes `v: Vec(A)(n)` and `h: Eq()(n, k + 1)`: every match in it has variable indices, and its `nil` arm refutes `Eq()(0, k + 1)` by `Eq/subst(IsZero, h, Bool/True/qed())`, `IsZero` a definition by a match on `Nat`. With `h: Eq()(n, k)`, the arm left out is refused, "they all hold at `k = 0`".

## Settled

- **Solution stays, of a variable alone, and the certifier finds it.** One pass over the index equations in order, each read through what those before it bound. Where one side is then a variable the other does not reach, it is bound to the other side, the scrutinee's where both are variables, and only where the two sides are at one type. An equation whose sides are one is dropped, and any other stands. A variable scrutinee is then refined to its case. Nothing is searched for, and no solution is stated to the certifier, so none can be less general than the equations. It is the one rule the rest is written with, `Eq/subst` being a match on `refl()`. A match is typed at its goal and needs no motive: where every index is a variable, solving it is what a motive's instantiation at the case's targets is in Lean's `casesOn` or Rocq's `match … in … return`. That holds where the match stands as written: once an expression stands for the variable, as where a definition holding the match is unfolded at a sum, the arm does not check, which is [a specification of its own](../theory/101-a-second-match-keeps-names-of-its-own.md).
- **What a rule no longer decides stands in the `let` above the match**, as each equation the unifier leaves does once the steps are written, and the elaborator writes from it what the rule concluded: a refutation where it ruled the arm out, and a transport where the arm reads what it solved.
- **An arm no reduction takes is told by a comparison of values.** `another_case` (`curios-analysis/src/case_equation.rs`), by which the certifier leaves an arm untyped or withdraws one, asks the unifier for a clash between a computed value and a case. An equation an inner arm restated holds the solution in its case, `some(0)` for `some(k)`, so the comparison goes beneath one constructor into its payload, and stops at a proposition, whose constructors are one value. It solves nothing, and is written as its own walk.

## Open

**Before the first stage:**

- **The census.** Over `/std`, its tests and the corpus, with each rule turned off in both checkers in a scratch build: the arms each rule specializes or excuses, and the declarations each refuses.
- **What the terms cost**, read over `/std` before and after, an increase short of ridiculous landing and filed: a transport at every arm that reads a value the rules solved, and a refutation at every arm a bound closes, whose equation [A bound is stated in a decided proposition and discharged by reduction](../../design/arithmetic/a-bound-is-stated-in-a-decided-proposition-and-discharged-by-reduction.md) states, in the checkers' time and in the erased program until the CPS optimizer, and whether that optimizer removes every transport as it removes the one measured. The census says how many of each there are, and what each rule's leaving refuses. What is left to read is answered by each stage's own check.
- **When a step is written once a rule is gone.** The steps' specification writes one where the elaborator refuses. An elaborator that keeps a rule the certifier has lost accepts what the rule decided, writes nothing, and is refused after. Either it gives up each rule as the certifier does, and so refuses where a step is owed, or it records where it used one.

**Before the second:**

- **A family's no-confusion.** Written by the elaborator at each use, by large elimination as `IsZero` is, a definition by a match on `Nat`, or generated once at the family's declaration, Lean's `noConfusion`. No name of `/std` stands for it that only the compiler calls: generated code writes the form the library already writes.
- **A word taken apart.** Between two sequences the unifier cancels an element at either end (`peel_sequence`, `curios-core/src/spine.rs`), which no constructor's congruence states. Not known: what the elaborator writes for it, a function that reads the element or a lemma of `/std`, and what it does for a word that ends in a stretch.

**Before the last:**

- **Whether two sides are at one type, without the unifier's bookkeeping.** The unifier tracks which equations stand and which each names. One question may replace it, asked under what is bound so far. Either the other side is checked at the variable's declared type, which types a term and takes it at a sort below too; or the index's type at the scrutinee's indices is converted with its type at the case's targets, which types nothing, since each checker holds the telescope. Conversion answers both, so two proofs of one proposition in a type keep nothing apart. The arm's decision rejects the first while the elaborator runs the rule, since it types no finished term. To be shown the same or stronger over the census.

## Weighed against it

- **A derivation the certifier checks**, each unification step carried as evidence and checked as an equivalence ([Cockx and Devriese](https://doi.org/10.1017/S095679681800014X)): the search leaves, and every rule's side condition stays trusted, which is most of `invert.rs`.
- **Every index forded**, a parameter and a proof in its place: every constructor's call then states the proof, and it gives up the specialization a family's indices exist for.

## Peers

Lean's kernel has no unifier: a match is compiled to `casesOn` with a motive over the indices, each index equation a hypothesis of the motive, discharged by the family's generated `noConfusion` and `Eq.rec`, and the matcher is an auxiliary definition the kernel checks ([Theorem Proving in Lean 4](https://lean-lang.org/theorem_proving_in_lean4/)). Rocq's kernel types `match … in … return` by its motive. Agda keeps its unifier in the checker, each rule justified as an equivalence that translates to eliminators ([Proof-relevant unification](https://doi.org/10.1017/S095679681800014X)).

## Stages

Each stage's check has three parts beside what it names: `/std`, its tests and the corpus check; each verdict that moves is named and argued; and each checker's time over `/std` is read before and after.

1. **Field reads and literals leave the certifier.** A field read's solution and a literal's eta go, the elaborator writing them in the form the steps' specification settled, where `Str/eq_of_bytes`, `Bytes/Sized/eq_of_bytes` and a derived struct law match an equation between fields, eta staying definitional. Check: `match e end` at `Thrice((q.0.0, q.0, q.0.0))` against `((0, (f(n), n), 1))`, and `Eq()(q.0.0, 0)` in the arm of `Pair((q.0.0, q.0))` against `((0, (f(n), n)))`, are accepted as today; `/same`, of the steps' specification, is accepted by both checkers with `p` listed second and last; and each charter that names a field equation is read again for what is left of it.
2. **Injectivity and conflict leave it.** An equation between two constructors, or two literals apart, is handed to the arm, `Eq()(false, true)` among them, by which a bound's dead arm is closed ([A bound is stated in a decided proposition and discharged by reduction](../../design/arithmetic/a-bound-is-stated-in-a-decided-proposition-and-discharged-by-reduction.md)), and the elaborator writes its no-confusion step or the arm's refutation; `another_case` is given its own comparison first. It starts once how a word is taken apart is settled. Check: an arm withdrawn for a value that differs beneath one constructor stays withdrawn.
3. **Cycles leave it.** A variable met against a value holding it leaves the certifier, the arm written in with its refutation by size.
4. **The unifier leaves the trusted base.** What the certifier keeps, the single pass and the refinement of a variable scrutinee, stands in the shared half, the rest moves to the elaborator's side, and the certifier's closure is counted again.

## Verification and retirement

Each stage's check, then: the certifier's closure holds no rule of inversion but deletion and solution, `/std`, its tests and the corpus check, and each checker's time over `/std` is read before and after. [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) is restated for the rules the certifier keeps, `curios-analysis/src/invert.rs`'s module documentation is restated for what it keeps, and this file is deleted.
