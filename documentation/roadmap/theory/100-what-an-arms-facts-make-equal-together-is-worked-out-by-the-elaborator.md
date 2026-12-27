# What an arm's facts make equal together is worked out by the elaborator

**What breaks today.** Correct programs are refused, and the order or the number of a program's matches decides which. An arm knows facts, that `List/length(xs)` is `m + 1`, that a guard is `true`, and both checkers apply them by rewriting: one answer at a time, at one height, in one order. Nothing works out what the facts make equal together. Three of the ten shapes below are met by ordinary programs. None accepts anything false.

**Not refined yet.** Its next step is a bounded investigation, the first stage: which of the programs below the design reaches, and what it costs the library. It waits on nothing.

## What is wrong today

Each was refused by `cargo curios check -` on 2026-12-26, and its control accepted.

**Met by ordinary programs:**

- **A call matched twice.** `match List/length(xs) | 0 => 0 | _ + 1 => match List/length(xs) | 0 => 0 | m + 1 => List/get(xs, m) end end`. Control: matched once.
- **A size matched before the flag it depends on.** Over `size(h)` answering `match h.long | true => h.extra | false => 4 end`, under `match h.extra <= Bytes/length(b) | true`, `match size(h) | 12` and `match h.long | true`, the bound of `Bytes/get(b, 11)`. Control: the flag matched outside the size.
- **A bound that needs the guard and the match together.** Under `match List/length(xs) < 10 | true` and `match List/length(xs) | w + 1`, the bound `w <= 8`, by the certifier alone. Control: the same with a variable `n` for `List/length(xs)`; and `w <= 7`, which does not follow, is refused.

**Met by nobody known:**

- **A guard whose text no longer holds what a later match answers.** Over `next(n)` answering `n + 1`, under `match next(n) + m < 10 | true` and `match next(n) | 3`, `Eq()(m < 7, true)`. Control: the two matches the other way round.
- **A sum, or a call of a function a field holds, matched twice.** Under `match x + y | u + 1` and `match x + y | w + 1`, `Eq()(x + y, w + 1)`. Control: `f(x)` for the sum, `f` a parameter.
- **A guard spelled through an outer match.** Over `small(o)` answering `match o | some(n) => n < 5 | none() => false end`, under `match g(y) | some(x)` and `match small(g(y)) | true`, `Holds(x < 5)`. Control: a line before it that says nothing of `x`, `let _: Eq()(same(g(5)), g(5)) = Eq/refl();`, `same` answering its argument.
- **A fact inside the argument of another.** Over `g(n)` answering `match n | 0 => 7 | _ + 1 => 3 end` and `h: (Nat) -> Bool`, under `match g(a) | 3` and `match h(3) | true`, `Eq()(h(g(a)), true)`. Control: `h` of two arguments, the guard `h(3, a)` and the claim `h(g(a), a)`, where the guard names `a` too.
- **A fact learned between two calls.** Under `p.0 = k(0)`, `q.0 = k(1)`, `p = (k(5), 0)` by a call and `q = (k(0), 0)` by the same call, matched in that order, `Eq()(k(0), k(1))`. Control: the first two the other way round.
- **Two calls matched apart, then made one.** Under `match f(n)` at `u + 1`, `match f(m)` at `v + 1` and `match e | refl()` for `e: Eq()(n, m)`, `Eq()(f(m), u + 1)`. Control: `Eq()(f(m), v + 1)`, which holds, as `u + 1` does and `v + 1` does not with the first two matches exchanged: the inner match's case answers.
- **A spelling kept past a newer fact.** Under matches at `true` on `e(0)`, `pick(e(small(e(1))), s(0), s(1))`, `e(1)`, the line `let _: Eq()(e(same(2)), e(2)) = Eq/refl();` and then `u(0)`, `Eq()(s(0), true)`. Control: without the line.

**Why it is one cause.** Five of the ten have a fix of their own, and four of those add a rule to both checkers: what a settled guard keeps beside its spelling, what falls at each height, which equation is asked first, what a kept spelling remembers. One attempt at the sixth came to over a hundred lines of the certifier's, and refused programs accepted today. Each rule orders the rewriting a little better, and the next program finds the order that is left.

## What it is to be

Where a comparison is refused under facts, the elaborator puts the terms that stand in it, and those of the facts in force, in classes: two are in one where a fact says so, or where they are one operation, constructor, field or call over parts that are. Where the two sides meet in a class, it writes the step as a `match` on the facts it used, as the prover writes a proof, and both checkers judge it as they judge any term.

**Peers.** Zombie does this over a core that knows nothing of it ([Programming up to Congruence](https://www.cs.yale.edu/homes/vilhelm/papers/popl15congruence.pdf)), and GHC's solver writes coercions that a small checker reads, its difficulty being the order in which equalities are settled ([`InertSet.hs`](https://hackage.haskell.org/package/ghc-9.12.3/src/GHC/Tc/Solver/InertSet.hs)). Lean keeps classes in a tactic that hands back a proof. Agda's smart case put the facts in conversion, where two that contradict one another make any two terms equal ([its talk](https://people.cs.nott.ac.uk/psztxa/talks/shonan11.pdf)).

## What is at hand

**One of the ten is built, and stands outside `main`.** The branch `housekeeping/guard-through-facts`, one commit of 2026-12-26, "Read a guard through the facts that stand in it", accepts the bound that needs the guard and the match together. Where another match of the arm says more of what stands in a guard, the proof that uses the guard is carried to that value by a function matched on the equation the match gives, the step a reader would write. It also accepts the guard spelled through an outer match, and a guard whose text no longer holds a later match's answer where the claim is a bound. Its seventeen programs, each with a claim that does not follow and is refused, are the test `a_guard_is_read_through_a_match_that_says_more_of_it` there. The certifier is unchanged.

**It is not landed** (decided by the user on 2026-12-26). It looks for which fact stands in which guard by a search of its own, one fact at a time, which is what the classes are to find: about 200 of its 600 lines (`carried`, `at_values`, `occurrences`, `put_for`, `says`, `guard_opened`, `curios-elab/src/entailment/facts.rs`) would be taken out again. By reading, and not tried, the third stage can take about 150 as they stand: the step's writing (`through`, `carried_over`), and a guard cited by a variable whose proof is chosen once the search is over (`LiveGuard`, `carrying`, `computed_over`).

**What it showed**, which holds for any such step:

- **The guard as it stands is tried first.** Carried wherever a guard is read, it refused ten programs accepted today and cost five to ten times as much where many bounds are asked under many guards. Tried after the guard as it stands, it lost none of 1,929 saved programs and cost 1% more there.
- **A guard states an atom as it is spelled**, and a hypothesis may spell the same one otherwise. Read at the match's value first, the two no longer met.
- **A step names no function that is not known to end** (`a_proof_may_name`), though the fact it goes through may: such a proof is refused as written, so the guard is then proved as it computes.

## Settled

- **The certifier takes no rule.** It checks what is written.
- **Nothing changes where a comparison is accepted.** The rewriting answers first, so no program accepted today is read otherwise.
- **The classes find, and never decide.** What they find is a term, checked before it is kept, and dropped where it does not check. [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) rejects "congruence closure over the equations in force, as Zombie: a second conversion". It would be one if its yes were taken for an answer, and that sentence is restated to say so.
- **A step is written only where conversion has said no.** [Case equations and their key](../../design/soundness/case-equations-and-their-key.md) rejects the facts handed over as hypotheses, since a transport would then be owed wherever two types are one by a fact.
- **No value is chosen.** A side that holds an unsolved variable enters no class, and a step solves none.
- **The order of the facts decides nothing.**

## Open

- **What of reduction enters**: terms as written, as they reduce with no fact, or again when a class gains a constructor, which is where an end has to be shown.
- **A part whose type names an earlier part**, where one step is ill typed by itself.
- **How what a call opens to is written.** A step written over it holds a match its author wrote at a variable, and with an expression put in the variable's place that match no longer checks ([an entry of the findings](000-findings.md) shows it, with the way out by hand). Written as a function of the call's parameters, applied, it checks as it did.
- **A comparison with no term at its place**, inside a type's own type or beneath a binder.
- **Which refusals ask.** Elaboration tries and takes back, so most comparisons that fail are never reported.
- **Facts that contradict one another**: the arm left out, or told to be one no value reaches. They are no licence to equate the rest.
- **What a report says** where the classes meet and the step cannot be written.
- **Whether the prover reads the same classes** in place of what it follows by itself.

## What may follow

The rule by which a fact answers may then leave the trusted base. Five of the board's twenty-four tickets are a proof of `False` through it, each fixed. With it off in the certifier alone, 302 of the 3,758 declarations of `/std` it judges are refused, by a scratch build at `1bc898672`. The first stage says how many of them the elaborator could write out. Taking the rule out would be a specification of its own.

## Stages

1. **Measure it, in a scratch build.** An elaborator that builds the classes at each comparison refused under facts, and one that records which facts an accepted comparison used, run over the ten programs, `/std`, its tests and the corpus. It ends with which programs are reached, how often the classes are asked and at what cost, and how many of the 302 could be written. If the three ordinary programs are not all reached, or the library costs a tenth more to check, this specification ends and its programs go back to the findings, with the branch of [what is at hand](#what-is-at-hand) as the answer to the one it accepts.
2. **The classes**, in `curios-elab`, held to a model over generated facts: every claim that follows is found in every order, and none that does not.
3. **The step written**, for an argument, a body and a bound. The ten programs are its tests, each with its control, through both checkers. So are the seventeen of [what is at hand](#what-is-at-hand).
4. **One finder of what follows from facts**: the prover reads the classes, as far as the first stage showed that it can.
5. **The decisions restated and this retired.**

**Verification.** `/std` before and after, term by term: the same but where a step is written. The certifier's code unchanged. The elaborator's work over nests of 10, 20 and 40 facts, by count, with the bound the second stage states.

**Not this.** Facts followed until the budget runs out, entries of [soundness](../soundness/000-findings.md) and [compilation](../compilation/000-findings.md), since nothing is refused before the budget is spent; and the equations between a value and its case, which are [An arm learns what its index equations say a step at a time](../arithmetic/100-an-arm-learns-what-its-index-equations-say-a-step-at-a-time.md)'s.
