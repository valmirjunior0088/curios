# A bound is proved with the facts of its arms as hypotheses

**What breaks today.** Correct programs are refused, and the order or the number of a program's matches decides which. An arm knows facts, that `List/length(xs)` is `m + 1`, that a guard is `true`, and both checkers apply them by rewriting: one answer at a time, at one height, in one order. The prover reads a bound and the guards around it through that rewriting, so what it can prove depends on it too. Three of the shapes below are met by ordinary programs, and each asks for a bound. None accepts anything false.

**Its next step is a delivery**, the first stage. It waits on nothing.

**Rewritten on 2026-12-26 around bounds** (decided by the user). It was to put the terms of any refused comparison in classes and write a step wherever two met. A scratch build of that showed that every ordinary program it is for asks for a bound, that a bound's proof already has a place of its own, and that handing the prover the facts as hypotheses reaches those programs with no classes at all. A step for an equation claimed by `Eq/refl()`, or for an argument of a type a fact makes another, is given up: it reaches only shapes nobody is known to have met, and the same claims are proved where `prove()` asks for them.

## What is wrong today

Each is refused by `cargo curios check -` at `880ffa7e3b` on 2026-12-26, and its control accepted. `told(b: Bool, @_: Holds(b))` asks for the bound `b`.

**Met by ordinary programs:**

- **A call matched twice.** `match List/length(xs) | 0 => 0 | _ + 1 => match List/length(xs) | 0 => 0 | m + 1 => List/get(xs, m) end end`. Control: matched once.
- **A size matched before the flag it depends on.** Over `size(h)` answering `match h.long | true => h.extra | false => 4 end`, under `match h.extra <= Bytes/length(b) | true`, `match size(h) | 12` and `match h.long | true`, the bound of `Bytes/get(b, 11)`. Control: the flag matched outside the size.
- **A bound that needs the guard and the match together.** Under `match List/length(xs) < 10 | true` and `match List/length(xs) | w + 1`, `told(w <= 8)`, by the certifier alone. Control: the same with a variable `n` for `List/length(xs)`; and `w <= 7`, which does not follow, is refused.

**Met by nobody known**, each claimed by `prove()`:

- **A guard whose text no longer holds what a later match answers.** Over `next(n)` answering `n + 1`, under `match next(n) + m < 10 | true` and `match next(n) | 3`, `Eq()(m < 7, true)`. Control: the two matches the other way round.
- **A sum, or a call of a function a field holds, matched twice.** Under `match x + y | u + 1` and `match x + y | w + 1`, `Eq()(x + y, w + 1)`. Control: `f(x)` for the sum, `f` a parameter.
- **A guard spelled through an outer match.** Over `small(o)` answering `match o | some(n) => n < 5 | none() => false end`, under `match g(y) | some(x)` and `match small(g(y)) | true`, `Holds(x < 5)`. Control: a line before it that says nothing of `x`.
- **A fact inside the argument of another.** Over `g(n)` answering `match n | 0 => 7 | _ + 1 => 3 end` and `h: (Nat) -> Bool`, under `match g(a) | 3` and `match h(3) | true`, `Eq()(h(g(a)), true)`. Control: `h` of two arguments, the guard `h(3, a)` and the claim `h(g(a), a)`.
- **A fact learned between two calls.** Under `p.0 = k(0)`, `q.0 = k(1)`, `p = (k(5), 0)` by a call and `q = (k(0), 0)` by the same call, each an equation matched at `refl()` in that order, `Eq()(k(0), k(1))`. Control: the first two the other way round.
- **Two calls matched apart, then made one.** Under `match f(n)` at `u + 1`, `match f(m)` at `v + 1` and `match e | refl()` for `e: Eq()(n, m)`, `Eq()(f(m), u + 1)`. Control: `Eq()(f(m), v + 1)`.
- **A spelling kept past a newer fact.** Under matches at `true` on `e(0)`, `pick(e(small(e(1))), s(0), s(1))` and `e(1)`, the line `let _: Eq()(e(same(2)), e(2)) = Eq/refl();` and then a match on `u(0)`, `Eq()(s(0), true)`, by the certifier alone. Control: without the line.
- **One claim under three facts.** Under `e(1)`, `e(0)` and `pick(e(small(e(1))), s(0), s(1))` matched at `true`, `Eq()(s(0), true)` is proved in four of the six orders of the matches and refused in the two that match `e(1)` last.

**Why it is one cause.** Each has a fix of its own, and most of those add a rule to both checkers: what a settled guard keeps beside its spelling, what falls at each height, which forms an equation is asked about. Each rule orders the rewriting a little better, and the next program finds the order that is left: the commit `hk-guard-reach`, "Put a form over an arm's binder to the guards around it", accepts the third ordinary program and files, in the same commit, one it still refuses. It is held for this specification (decided by the user on 2026-12-26).

## What it is to be

Where the search refuses a bound under facts, the elaborator asks it again with no fact in force and each of them a hypothesis, and writes the proof as a function applied where the bound stands:

```text
((xs: List(Nat), w: Nat, g: Eq()(List/length(xs) < 10, true), e: Eq()(List/length(xs), w + 1)) -> Holds(w <= 8) => …)(xs, w, Eq/refl(), Eq/refl())
```

Inside it nothing rewrites, so the two checkers read the same thing and the order of the matches says nothing. Outside it each fact is handed over by reflexivity, at the spelling its arm recorded it under, which either checker answers without computing. The bound it returns is the one its place asks for, as it is spelled there.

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
- **Facts that contradict one another prove any bound**, by the search's own refutation: no value reaches the arm. They are no licence to hold two terms one.

## Stages

1. **A bound the search refuses** is asked again with the facts as hypotheses. It accepts the first two ordinary programs, the guard whose text no longer holds a later match's answer, and the sum and the field's call matched twice, each beside a claim that does not follow and is refused.
2. **A bound proved by a guard another arm's match says more of** is proved from the hypotheses instead, where that checks. It accepts the third ordinary program, the programs `hk-guard-reach` is for, `match n / 2 < 10 | true` over `match n / 2 | k + 1` and the bound `k < 9`, whatever else the arm asks before it, and those of the seventeen programs of the test `a_guard_is_read_through_a_match_that_says_more_of_it`, on the branch `housekeeping/guard-through-facts`, that no `Option` stands between. The guards it is asked of are told without a search.
3. **What the facts make equal together is handed over as well**: two terms are one where a fact says so, or where they are one operation, constructor, field or call over parts that are, found over the bound and the facts under a stated cap, each found equation proved from the facts by the match a reader would write. It accepts the fact inside the argument of another, both orders of the three facts that are refused, and a guard through an `Option`. Whatever of the lists above stands refused after it is filed as findings with its program. **It lands only if it earns its cost**: where the library costs one part in a hundred more to check than after the second stage, or a program accepted then is lost, it is left out, and what it was for is filed as findings.
4. **The decisions restated and this retired**, with the branch `housekeeping/guard-through-facts` told to be spent.

**Verification.** `/std` before and after, declaration by declaration: the same but where a proof is written so. The certifier's code unchanged. The library costs less than a tenth more to check. The programs saved from earlier work, those a match stands in, keep their verdicts but where a refused one is accepted.

**Not this.** Facts followed until the budget runs out, entries of [soundness](../soundness/000-findings.md) and [compilation](../compilation/000-findings.md), since nothing is refused before the budget is spent; the equations between a value and its case, which are [An arm is handed the index equations no variable solves](../arithmetic/104-an-arm-is-handed-the-index-equations-no-variable-solves.md)'s; and taking the rule by which a fact answers out of the trusted base, which a proof that takes its facts as arguments makes easier to weigh and is an undertaking of its own.
