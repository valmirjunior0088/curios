# An index equation left standing is a fact of its arm

**An incompleteness.** A match on a value of an indexed family gives each arm an equation for each index, the value's against the case's. Both checkers solve what they can, and an equation neither side of which can be solved, as one between a call and `k + 1`, is forgotten: no bound of the arm is proved from it, and no arm is ruled out by it. So a correct program is refused, and accepted once its author moves the match into a function whose index is a variable. Nothing false is accepted.

**Its next step is a delivery**, the third stage, the first two having landed. It waits on nothing.

## What is wrong today

Seen on 2026-12-28 by `check -` with the compiler built from `adbca2c390`, and again the same day over `main` at `f004e6b7d0` with [a value answered only by a case that names nothing](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) in it, over `induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end` and `induct Two: Type | one() | two() end`. Each has a control that is refused, the same program with one value changed so that it is false.

**A standing equation is forgotten.**

- *A bound.* `def last(xs: List(Nat), v: Vect(List/length(xs))) -> Nat => match v | nil() => 0 | cons(k, _) => List/get(xs, k) end;` is refused, "undischarged bound", `Holds(k < List/length(xs))`. It is accepted over `v: Vect(n)` with `e: Eq()(List/length(xs), n)`.
- *An arm no value reaches.* Over `induct Pair: (Nat, Nat) -> Type | mk(): (0, 1) | ok(n: Nat): (n, n) end`, `match e | ok(m) => m end` at `e: Pair(g(n), g(n))` is refused, "no arm matches `mk()`", and accepted at `Pair(n, n)`. So are a case at `(0, Two/two())` against `(n, pick(n))`, where `pick(0)` is `one()`, and one at `(1, 2, 4)` against `(p.0, p.1, p.0 + p.1)`.
- *A variable only an arm around it names.* In the arm `m + 1` of `match g(n)`, a match on `h(g(n))`, a value of a family at `(a, a)` indexed by `(g(n), 1)`, does not say that `m` is `0`.
- *A lemma that undoes itself.* Under `e: Eq()(f(n), n)`, `match e | refl() => prove() end` at `Eq()(f(n) + 1, n + 1)` is refused, and so it is with `Eq/refl()` in the arm, though `prove()` with no match is accepted, and so is the match at `Eq()(n, f(n))`. The case puts its own variable for `n`, and `f` of it against it is left standing. So `reverse(reverse(xs)) = xs`, matched, teaches nothing.

**What an outer arm said is hidden by an arm inside it.** For `g: (Nat) -> Nat` and `e: Eq()(n, m)`, under `match g(n) | u + 1`, `match g(m) | v + 1` and `match e | refl()`, `Eq()(g(m), u + 1)` by `prove()` is refused, "undischarged bound". The last match makes the two calls one, and one spelling is answered by one equation, the inner. It is accepted with `let one: Eq()(g(n), u + 1) = Eq/refl();` written above `match e`, and `u + 2` refused there. No index equation is left standing: the match solves `n`.

## Context

- **The unifier** (`Unifier::solve`, `curios-analysis/src/invert.rs`) keeps an equation it cannot decide aside and drops it at the end. Both checkers run it, and it is not changed here.
- **The prover asks a refused bound again with the arms' facts as hypotheses** (`from_hypotheses`, `curios-elab/src/entailment/hypotheses.rs`), rewrites each by the others and refutes two values of two constructors (`curios-elab/src/entailment/rewriting.rs`). It takes its equations off the arms in force alone (`Hypotheses::take`), and is not asked where no arm is. What it writes is a term both checkers check. All that a declaration's bounds spend on being asked again comes out of one allowance, a tenth of its budget.
- **A match the elaborator builds is read as it is written.** Only a match of the source is turned into a function of its equation's right side, where nothing solves that side (`written_as_a_function`, called in `curios-elab/src/elaborate/matrix.rs` alone). So a proof the prover writes over a call states that function itself, as `carry` does.
- **A match can bind its scrutinee a second time above itself**, at the type it has there, for the search of an arm left out, and the `let` is written only where that search used it (`NominalSplit::second_name`, `curios-elab/src/elaborate/match_.rs`). For a scrutinee that is a proof of an equation, that type states the equation left standing. For any other family it states an index and no equation.

## Goal

What an arm's indices say is proved from as a guard is, in whichever order the family lists them, by the one engine that reads facts. A proof that engine writes is checked by one function, and one that does not check is told as the compiler's fault. The certifier is unchanged, and no program accepted today is refused.

## Settled

- **A proof these stages write is submitted as every proof of the prover's is** (`submit`, `curios-elab/src/entailment.rs`): what does not check is told as the compiler's fault, so whether a statement makes sense where it stands is asked apart (`stated`), and no is an answer.
- **The scrutinee is named once more above its match**, at the type it has there, as an author's `let` names it: `let s = v;`. In an arm the scrutinee is typed as its case and `s` is not, and `s` computes to the case, so the name says that its type's index and the case's are one. It extends the second name (`NominalSplit::second_name`), which was bound for an arm left out alone, to every arm of a match on an indexed family. Written by hand it loses no program that was tried, and each program of the first claim follows from it.
- **The equation is derived in the arm, where a bound was refused.** The prover's last step reads each local held at an indexed family's type that computes to a constructor, and writes for each index its equation with a proof: a function of any index that matches the value and answers `Eq/refl()` in each arm, applied to the indices and the name. It is read as an equation held as a proof is, after everything else, so nothing is worked out for a bound that is proved without it and nothing is attempted again.
- **An equation is derived for each index, and for each field where every case writes a record.** One whose two sides have no common type where the match stands is not, nor one between two proofs.
- **The equation of an outer arm that a case may hide is named beside it**, by reflexivity where the match stands, `let one: Eq()(g(n), u + 1) = Eq/refl();`: of each arm around whose scrutinee names a variable the match's indices name. A guard that rules out an arm left out is bound so today (`Compiler::closed_by`, `curios-elab/src/elaborate/matrix.rs`).
- **A name is written only where the match reads it, or a proof of it is still to be found.** Both are told where the match is built, the first with its filled holes put in it, since a hole's scope names all that stood there. A proof may come later and need the name, as where a later argument settles the index its bound is about. A scrutinee that is a call is computed once, the match and the name both on what it came to.
- **Nothing of it runs.** It is read by proofs alone: `size(n, v)` over `v: Vect(dear(n))` never computes `dear(n)`, which the same match written as a function of its index computes (`curios wonder --stage anf`).
- **A match on an equation is on the one form an equation is read in** ([the prover's decision](../../design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md)), **where the goal names what is replaced.** Today it is written as a function of the equation's right side, and not where that is a variable, "which inversion solves" (`Moving::of`, `curios-elab/src/elaborate/match_/convoy.rs`). Under `e: Eq()(f(n), n)` inversion does not, since `f(n)` holds `n`. Turned, it is a match today's rule covers: by hand, on 2026-12-28 with the compiler built from `adbca2c390`, `match Eq/sym(e) | refl() => Eq/refl() end` is accepted at a number and at a type of two values, by `prove()` too, refused with another variable for `n` in the claim, and a value carried along it is emitted alone, `f(n)` computed nowhere, since erasure knows the function of a right side (`Func::kept_side`, `curios-core/src/term/shape.rs`). Where the goal does not name what is replaced it is left as written: turned by hand, a value at `P(f(n))` handed back at `P(n)` is refused, and is accepted today.
- **A claim written `Eq/refl()`, and a value whose type differs, are asked again nowhere.** `prove()` is how a claim that rests on facts is written, and `match prove(@Eq()(0, g(n))) | refl() => z end` hands `z: P(0)` on at `P(g(n))`, today.

## Weighed against it

- **The elaborator solving by steps**, each a term, every equation read again after each: a second engine beside the prover, for the same facts.
- **The unifier taught each place it does not look in**: every rule adds to the trusted base, and leaves the next place to be found.
- **The match written as a function of its indices, applied where it stands**: it computes the index when the program runs, and an index that never returns would then be run.
- **The equations stated above the match, each by a proof over every case**, from the first or in a further attempt at a declaration that was refused. Prototyped on 2026-12-28: they are worked out for every match and read by few bounds, and a further attempt hid faults of the prototype, which lost programs once it was taken away.
- **The equations handed to conversion**: [the prover's decision](../../design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md) rejects hypotheses there.

## Peers

F* checks a branch in a context that holds the equation of the matched value and the pattern, and its solver rules out the branch no value reaches ([Length-indexed Lists](https://fstar-lang.org/tutorial/book/part2/part2_vectors.html)); it accepts `last` above as it is written. Agda 2.9.0 refuses it, `UnificationStuck`, "`0 ≟ length xs`". Lean 4.37.1 refuses it, a type mismatch, and accepts it with the index matched beside the value, `match h : xs.length, v with`. Rocq's `Program` states an equality for each index in a branch, a heterogeneous one where the types differ, and leaves them to its obligations ([`pretyping/cases.ml`](https://github.com/rocq-prover/rocq/blob/master/pretyping/cases.ml)). F*, Agda and Lean were run on 2026-12-28, each beside a control: F* and Lean refuse `k + 1` in place of `k`, and Agda accepts the match over a variable. To adopt: the equation left to the engine that reads facts. To avoid: a match refused for an equation its arm may never need.

## Stages

Each stage's check has two parts beside what it names: no program of `/std`, its tests and the corpus accepted today is refused, and the time over `/std` is read before and after.

3. **A match names above itself what its arms no longer say**, the scrutinee at its own type and the outer cases it may hide, for the search of an arm left out and for a bound of an arm that is written; and a match on an equation is on its one form. Check: the programs under *A standing equation is forgotten*, each with its family's indices in both orders, and at a constructor as at a number; the program under *What an outer arm said is hidden*, with numbers and with options, there `Eq()(Option/some(u), Option/some(v))` by `prove()` under `match h(n) | some(u)`, `match h(m) | some(v)` and a match on `n = m`; a match no bound of which reads an index, over two types and in a recursion, elaborated as it is today; the emitted program of `size` above, and one of a match on a call, which makes it once; and the lemma that undoes itself, by `prove()` and by `Eq/refl()`, at a number and at a type that is none, each refused of another variable, by a match into data whose emitted program computes no `f(n)`, and beside it the value at `P(f(n))` handed back at `P(n)`, still accepted.

## Verification and retirement

Every program under *What is wrong today* is accepted by both checkers beside its control. [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) states where an equation left standing goes, the prover's decision what it reads and why, and this file is deleted.
