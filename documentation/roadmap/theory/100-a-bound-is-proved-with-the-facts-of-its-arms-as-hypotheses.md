# A bound is proved with the facts of its arms as hypotheses

**What breaks today.** Correct programs are refused, and the order or the number of a program's matches decides which. An arm knows facts, that `List/length(xs)` is `m + 1`, that a guard is `true`, and both checkers apply them by rewriting: one answer at a time, at one height, in one order. The prover reads a bound and the guards around it through that rewriting, so what it can prove depends on it too. One of the shapes below is met by ordinary programs, and it asks for a bound. None accepts anything false.

**The first stage is in**: a bound the search refuses is asked again with the facts of its arms as hypotheses (`curios-elab/src/entailment/hypotheses.rs`). The next is a delivery, the second.

**Rewritten on 2026-12-26 around bounds** (decided by the user). It was to put the terms of any refused comparison in classes and write a step wherever two met. A scratch build of that showed that every ordinary program it is for asks for a bound, that a bound's proof already has a place of its own, and that handing the prover the facts as hypotheses reaches those programs with no classes at all. A step for an equation claimed by `Eq/refl()`, or for an argument of a type a fact makes another, is given up: it reaches only shapes nobody is known to have met, and the same claims are proved where `prove()` asks for them.

## What is wrong today

Each is refused by `cargo curios check -` at `880ffa7e3b` on 2026-12-26, and its control accepted. `told(b: Bool, @_: Holds(b))` asks for the bound `b`.

**Met by ordinary programs:**

- **A bound that needs the guard and the match together.** Under `match List/length(xs) < 10 | true` and `match List/length(xs) | w + 1`, `told(w <= 8)`, by the certifier alone. Control: the same with a variable `n` for `List/length(xs)`; and `w <= 7`, which does not follow, is refused.

**Accepted by the luck of an order**, shown at `880ffa7e3b` and at `5408216af4` on 2026-12-27. The certifier, and in the second the search, answers from what an earlier bound of the arm left settled, so a correct bound is accepted after another and refused before it:

- **A bound that reduction decides.** Under `match h(n) + 1 | w + 1`, `match h(n) + 1 <= 6 | true`, `match n | k + 1` and `match h(n) + 1 < k + 1 | true`, `told(k <= k + n) + told(w < 6)` is accepted. Controls: `told(w < 6)` alone, and the two the other way round, are each a certifier refusal.
- **A bound the search proves.** Over `half(o)` answering `match o | some(n) => n / 2 | none() => 0 end`, under `match half(o(n)) < 4 | true` and `match o(n) | some(x)`, `told(x <= x + n) + told(half(o(n)) <= 8)` is accepted. Controls: `told(half(o(n)) <= 8)` alone, and the two the other way round, are each an undischarged bound.
- **A claim that is no bound**, at `880ffa7e3b`. Under the first of these guards, `let _ = told(k <= k + n); let _: Eq()(w < 6, true) = Eq/refl(); 1` is accepted. Control: without its first line it is a type mismatch. No stage here removes this one: it claims by reflexivity, which asks for no bound.

**Met by nobody known**, each claimed by `prove()`:

- **A guard spelled through an outer match.** Over `small(o)` answering `match o | some(n) => n < 5 | none() => false end`, under `match g(y) | some(x)` and `match small(g(y)) | true`, `Holds(x < 5)`. Control: a line before it that says nothing of `x`.
- **A fact inside the argument of another.** Over `g(n)` answering `match n | 0 => 7 | _ + 1 => 3 end` and `h: (Nat) -> Bool`, under `match g(a) | 3` and `match h(3) | true`, `Eq()(h(g(a)), true)`. Control: `h` of two arguments, the guard `h(3, a)` and the claim `h(g(a), a)`.
- **Two calls matched apart, then made one.** Under `match f(n)` at `u + 1`, `match f(m)` at `v + 1` and `match e | refl()` for `e: Eq()(n, m)`, `Eq()(f(m), u + 1)`. Control: `Eq()(f(m), v + 1)`.
- **A spelling kept past a newer fact.** Under matches at `true` on `e(0)`, `pick(e(small(e(1))), s(0), s(1))` and `e(1)`, the line `let _: Eq()(e(same(2)), e(2)) = Eq/refl();` and then a match on `u(0)`, `Eq()(s(0), true)`, by the certifier alone. Control: without the line.
- **One claim under three facts.** Under `e(1)`, `e(0)` and `pick(e(small(e(1))), s(0), s(1))` matched at `true`, `Eq()(s(0), true)` is proved in four of the six orders of the matches and refused in the two that match `e(1)` last.

**Why it is one cause.** Each has a fix of its own, and most of those add a rule to both checkers: what a settled guard keeps beside its spelling, what falls at each height, which forms an equation is asked about. Each rule orders the rewriting a little better, and the next program finds the order that is left: the commit `hk-guard-reach`, "Put a form over an arm's binder to the guards around it", accepts the third ordinary program and files, in the same commit, one it still refuses. It is held for this specification (decided by the user on 2026-12-26).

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
- **A fact is a hypothesis at the spelling it was recorded under.** One an arm further in set aside is no fact there. One that still holds an unsolved variable is left out, as is a local whose type does, and the bound is asked again once it is solved.
- **A test that failed is handed over as its negation holding**, the form the search reads.
- **No value is chosen and no variable solved** by the asking.
- **A proof names no function that is not known to end.** A fact over such a function is a hypothesis of no proof, so a bound that needs one is refused as it is today.
- **An arm no value reaches keeps its refusal.** Its facts contradict one another and would prove any bound, and what its reader is told is that the arm is never taken. A proof is given up where the equations in force prove `False` together, unless the bound is `False` by its name, as `prove(@False)` and a case no arm takes ask for it.
- **A search that ran out of its cap is not asked again**, which would run out over the same facts.

## Stages

2. **A bound proved by a guard another arm's match says more of** is proved from the hypotheses instead, where that checks. It accepts the third ordinary program, the programs `hk-guard-reach` is for, `match n / 2 < 10 | true` over `match n / 2 | k + 1` and the bound `k < 9`, whatever else the arm asks before it, and those of the seventeen programs of the test `a_guard_is_read_through_a_match_that_says_more_of_it`, on the branch `housekeeping/guard-through-facts`, that no `Option` stands between, but the fourth, whose arm no value reaches. The guards it is asked of are told without a search.
3. **The facts are rewritten by one another**, where the bound is refused from them as they stand: where what one arm matched stands in another's fact or in the bound, its case is put there, under a stated cap, and the proof is carried across by the match a reader would write. It was to be classes of equal terms, closed under every operation; one direction, from what is matched to its case, reaches every shape here that a proof can. It accepts the fact inside the argument of another, both orders of the three facts that are refused, and a guard through an `Option`. Whatever of the lists above stands refused after it is filed as findings with its program. **It lands only if it earns its cost**: where the library costs one part in a hundred more to check than after the second stage, or a program accepted then is lost, it is left out, and what it was for is filed as findings.
4. **The decisions restated and this retired**, with the branch `housekeeping/guard-through-facts` told to be spent.

**Verification.** `/std` before and after, declaration by declaration: the same but where a proof is written so. The certifier's code unchanged. The library costs less than a tenth more to check. The programs saved from earlier work, those a match stands in, keep their verdicts but where a refused one is accepted.

**Not this.** Facts followed until the budget runs out, entries of [soundness](../soundness/000-findings.md) and [compilation](../compilation/000-findings.md), since nothing is refused before the budget is spent; the equations between a value and its case, which are [An arm is handed the index equations no variable solves](../arithmetic/104-an-arm-is-handed-the-index-equations-no-variable-solves.md)'s; and taking the rule by which a fact answers out of the trusted base, which a proof that takes its facts as arguments makes easier to weigh and is an undertaking of its own.
