# A bound is proved with the facts of its arms as hypotheses

**What breaks today.** Correct programs are refused, and the order or the number of a program's matches decides which. An arm knows facts, that `List/length(xs)` is `m + 1`, that a guard is `true`, and both checkers apply them by rewriting: one answer at a time, at one height, in one order. The prover reads a bound and the guards around it through that rewriting, so what it can prove depends on it too. One of the shapes below is met by ordinary programs, and it asks for a bound. None accepts anything false.

**The first and the third stage are in**: a bound the search refuses is asked again with the facts of its arms as hypotheses (`curios-elab/src/entailment/hypotheses.rs`), and then with those facts rewritten by one another (`curios-elab/src/entailment/rewriting.rs`). They ask only of a bound that is refused, so no program accepted without them is read otherwise, and `/std` comes out the same byte for byte.

**The second waits on the user.** It is built and lies outside the branch. It accepts what it is for, and it loses a program accepted today: the claim that is no bound, below, whose first line it proves another way, so that the certifier no longer holds what the second needs. Written `prove()` for `Eq/refl()`, that program is accepted, with its first line and without it.

**Rewritten on 2026-12-26 around bounds** (decided by the user). It was to put the terms of any refused comparison in classes and write a step wherever two met. A scratch build of that showed that every ordinary program it is for asks for a bound, that a bound's proof already has a place of its own, and that handing the prover the facts as hypotheses reaches those programs with no classes at all. A step for an equation claimed by `Eq/refl()`, or for an argument of a type a fact makes another, is given up: it reaches only shapes nobody is known to have met, and the same claims are proved where `prove()` asks for them.

## What is wrong today

Each is refused by `cargo curios check -` at `880ffa7e3b` on 2026-12-26, and its control accepted. `told(b: Bool, @_: Holds(b))` asks for the bound `b`.

**Met by ordinary programs:**

- **A bound that needs the guard and the match together.** Under `match List/length(xs) < 10 | true` and `match List/length(xs) | w + 1`, `told(w <= 8)`, by the certifier alone. Control: the same with a variable `n` for `List/length(xs)`; and `w <= 7`, which does not follow, is refused.

**Accepted by the luck of an order**, shown at `880ffa7e3b` and at `5408216af4` on 2026-12-27. The certifier answers from what an earlier bound of the arm left settled, so a correct one is accepted after another and refused before it:

- **A bound that reduction decides.** Under `match h(n) + 1 | w + 1`, `match h(n) + 1 <= 6 | true`, `match n | k + 1` and `match h(n) + 1 < k + 1 | true`, `told(k <= k + n) + told(w < 6)` is accepted. Controls: `told(w < 6)` alone, and the two the other way round, are each a certifier refusal.
- **A claim that is no bound**, at `880ffa7e3b`. Under the same guards, `let _ = told(k <= k + n); let _: Eq()(w < 6, true) = Eq/refl(); 1` is accepted. Control: without its first line it is a type mismatch. No stage here removes this one: it claims by reflexivity, which asks for no bound.

**Met by nobody known**, each claimed by `prove()`:

- **Two calls matched apart, then made one.** Under `match f(n)` at `u + 1`, `match f(m)` at `v + 1` and `match e | refl()` for `e: Eq()(n, m)`, `Eq()(f(m), u + 1)`. Control: `Eq()(f(m), v + 1)`.
- **A spelling kept past a newer fact.** Under matches at `true` on `e(0)`, `pick(e(small(e(1))), s(0), s(1))` and `e(1)`, the line `let _: Eq()(e(same(2)), e(2)) = Eq/refl();` and then a match on `u(0)`, `Eq()(s(0), true)`, by the certifier alone. Control: without the line.

**Why it is one cause.** Each has a fix of its own, and most of those add a rule to both checkers: what a settled guard keeps beside its spelling, what falls at each height, which forms an equation is asked about. Each rule orders the rewriting a little better, and the next program finds the order that is left: the commit `hk-guard-reach`, "Put a form over an arm's binder to the guards around it", accepts the bound above that needs the guard and the match together and files, in the same commit, one it still refuses. It is held for this specification (decided by the user on 2026-12-26).

## What it is to be

Where the search refuses a bound under facts, the elaborator asks it again with no fact in force and each of them a hypothesis, and writes the proof as a function applied where the bound stands:

```text
((xs: List(Nat), w: Nat, g: Eq()(List/length(xs) < 10, true), e: Eq()(List/length(xs), w + 1)) -> Holds(w <= 8) => …)(xs, w, Eq/refl(), Eq/refl())
```

Inside it nothing rewrites, so the two checkers read the same thing and the order of the matches says nothing. Outside it each fact is handed over by reflexivity, at the spelling its arm recorded it under, which the certifier answers from the equation as it is written. The elaborator checks the function and not what hands the facts over: it answers a sum by an outer arm's equation before it looks the sum up as written. The bound it returns is the one its place asks for, as it is spelled there.

The prover's decision states this already of the cases it opens itself: [a split is a convoy](../../design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md), so that "every fact of a case is proved from an argument and none by what an arm's equation answers". A guard is its one exception, and stops being one where the exception costs a program.

**Peers.** Lean's `match h : e with` hands an arm its equation as a hypothesis ([Pattern Matching](https://lean-lang.org/doc/reference/latest/Terms/Pattern-Matching/)), and `omega` and `grind` read hypotheses and no context of rewriting ([the `grind` tactic](https://lean-lang.org/doc/reference/latest/The--grind--tactic/)). Zombie elaborates up to congruence over a core that knows nothing of it, and leaves reduction out, since congruence closure with full reduction is undecidable ([Programming up to Congruence](https://www.cis.upenn.edu/~sweirich/papers/congruence-extended.pdf), section 1). Selsam and de Moura join two proofs of one proposition where its spellings meet ([Congruence Closure in Intensional Type Theory](https://arxiv.org/pdf/1701.04391), section 4), which proof irrelevance gives both checkers here.

## Settled

- **The certifier takes no rule**, and neither does the elaborator's conversion.
- **Nothing is asked where the search answers**, but for the second stage's one case. So a program accepted today is read as it was, and a library that is proved is proved as it was.
- **A proof is kept only where it checks**, and the refusal the search made first is the one reported.
- **A fact is a hypothesis at the spelling it was recorded under.** One an arm further in set aside is no fact there.
- **A test that failed is handed over as its negation holding**, the form the search reads.
- **No value is chosen and no variable solved** by the asking.
- **A proof names no function that is not known to end.** A fact over such a function is a hypothesis of no proof, so a bound that needs one is refused as it is today.
- **A bound in an arm shown to be reached by no value is proved**, whatever its guards are spelled as (decided by the user on 2026-12-27), as one is today where the comparisons are written out. Two constructors, `none()` and `some(1)`, contradict one another as two numbers do. So an arm may be left out where its constructor is ruled out, `match Option/some(n) | some(y) => y end` (decided by the user the same day), as one of a number or of a truth value may. A check asked twice is known in the inner arm by its nearer answer alone, so nothing hands over the outer one and the bound is refused as today, with the report that the arm is never taken.
- **A search that ran out of its cap is not asked again**, which would run out over the same facts.
- **The facts that bear on a bound are asked first**, those of the variables it names, and every fact only where they do not prove it: over a record of forty checked fields, a tenth of the work.
- **What one arm matched is looked for in another's fact as it is written, and then in what a call there computes to**, so a check says as much as a function of a whole record as of the field handed over.
- **Nothing is asked while anything waits.** A bound refused in a scope that still holds an unsolved variable is asked again by the search once it is solved, as it is today, and so by this asking only where its refusal stands.
- **The askings of a declaration share one allowance**, a tenth of its budget and beside it, restored with it (decided by the user on 2026-12-27): so a declaration spends at most a tenth more than its budget, however many bounds it has, and one run out is said beside the refusal.
- **A bound asked again is asked for no product**, so one that needs two arms' facts and a product of them is refused.
- **A recursion's own result is no hypothesis** while the recursion is elaborated, since whether it ends is not known yet: a proof that names it is given up.

## Stages

- Stage 2: **a bound proved by a guard another arm's match says more of** is proved from the hypotheses instead, where that checks. It accepts the bound above that needs the guard and the match together, the programs `hk-guard-reach` is for, `match n / 2 < 10 | true` over `match n / 2 | k + 1` and the bound `k < 9`, whatever else the arm asks before it, and those of the seventeen programs of the test `a_guard_is_read_through_a_match_that_says_more_of_it`, on the branch `housekeeping/guard-through-facts`, that no `Option` stands between, but the fourth, whose arm no value reaches. The guards it is asked of are told without a search.
- Stage 4: **the decisions restated and this retired**, with the branch `housekeeping/guard-through-facts` told to be spent.

**Verification.** `/std` before and after, declaration by declaration: the same but where a proof is written so. The certifier's code unchanged. The library costs less than a tenth more to check. The programs saved from earlier work, those a match stands in, keep their verdicts but where a refused one is accepted.

**Not this.** Facts followed until the budget runs out, entries of [soundness](../soundness/000-findings.md) and [compilation](../compilation/000-findings.md), since nothing is refused before the budget is spent; the equations between a value and its case, which are [An arm is handed the index equations no variable solves](../arithmetic/104-an-arm-is-handed-the-index-equations-no-variable-solves.md)'s; and taking the rule by which a fact answers out of the trusted base, which a proof that takes its facts as arguments makes easier to weigh and is an undertaking of its own.
