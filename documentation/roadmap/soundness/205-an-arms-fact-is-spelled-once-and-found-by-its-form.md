# An arm's fact is spelled once and found by its form

What a guard comes to is worked out again in every arm inside it, because nothing records what moved it. So comparing a form with a guard is dear, and a filter over names stands in front to avoid comparing. The filter guesses: it passes over guards that would have answered, so correct claims made by computing are refused, and a nest of guards still costs about the fourth power of its depth. Nothing false is accepted, and nobody is known to meet the refusals. The filter and what each height keeps are some 600 lines of code that the certifier rests on. **The next step is a bounded investigation.**

## What is wrong today

Each program was checked by `check` on 2026-12-28 with the compiler built from `535636bd0b`, and its cost counted in instructions, save where another day or a reading is named. A claim is `let _: … = Eq/refl();` unless `prove()` is named.

### What the filter passes over

- **A form whose part another fact answers.** Over `let three(n: Nat) -> Nat => match n | 0 => 7 | _ + 1 => 3 end;` and `h: (Nat) -> Bool`, under `match three(a) | 3` and `match h(3) | true`, `Eq()(h(three(a)), true)` is refused, a type mismatch, and accepted by `prove()`. The form names `a`, and the guard `h(3)` names no binder. Controls: with the guard `h(3, a)` and the claim on `h(three(a), a)` it is accepted; `h(three(a) + 1)` is refused.
- **A guard beside a fact no arm could record of its scrutinee.** For `f: (Nat) -> Nat`, `table: List(Nat)`, `u: {List(Nat), Nat}` and `e: Eq()(u.1, List/length(table) + 1)`:
  - Under `match f(n) <= 9 | true` and `match f(n) | k + 1`, `Eq()(k + 1 <= 9, true)` is accepted. Inside `match e | refl()` it is refused, a type mismatch, and accepted by `prove()`.
  - In a function `size` that takes `e` too, checks `size(t, table, u, e) < 10` and matches that call at `w + 1`, the bound `w <= 8` is refused inside `match e | refl()`, as a call's bound and by `prove()`, in either order of the two matches, and accepted outside it.
  - Over `let width(table: List(Nat), i: Nat) -> Nat => match i < List/length(table) | true => List/get(table, i) | false => 0 end;`, under `match width(table, i) | w + 1`, `match width(table, 0) | 8` and `match i | 0`, `w < 100` is refused inside `match e | refl()`, for `e: Eq()(t.1, List/length(table) + 1)`, in both ways, and accepted outside it.
  - For `a: Eq()(p.0, pick(k(3), k(2), k(1)))` and `c: Eq()(p, at(k, 2))`, where `pick` answers its third argument at a `some` and `at(k, n)` is `(k(n), 0)`, under `match k(2) | some(v)`, `let refl() = a;`, `let refl() = c;` and `match k(3) | some(w)`, `Eq()(k(1), k(2))` is refused, and accepted by `prove()` and with the outer match left out.
  - Controls: `k + 1 <= 8`, `w <= 7`, `w + 100 < 100` and `Eq()(k(1), k(3))` are refused in each place.
  - Cause: beside such a fact a form is held to the binders the guard names (`first_not_an_arms_own`), whichever facts could reach either. A value that is a pattern only once computed makes its fact one of these too: a string literal, or `Option/some(wrap(x))` where `wrap(x)` is `Option/some(x)`.
- **An arm's own fact taken for such a one.** Over `induct Run: (Nat) -> Type | empty(): (0) | longer(length: Nat, rest: Run(length)): (length + 1) end` and `g: (Nat) -> Run(m + 1)`, under `match m <= 5 | true`, `match f(n) <= 9 | true`, `match f(n) | k + 1` and `match g(n) | longer(_, _)`, `Eq()(k + 1 <= 9, true)` is refused, a type mismatch. The index pins `length` to `m`, which an earlier guard names (`written_as_a_pattern`). Controls: accepted with the match on `m <= 5` left out, or moved inside the `longer` arm, and by `prove()`; `k + 1 <= 8` is refused in each.
- **A form that differs from the guard at a type of one inhabitant.** Over `h: ({}) -> Nat`, `p: {}`, `q: {}`, `r: (Nat) -> Nat` and `k: Eq()(r(0), 1)`, under `match h(p) | 0`, `let e: Eq()(r(h(q)), 1) = k;` is refused, "`0` and `h(q)` differ", though conversion holds `h(p)` and `h(q)` one. The filter passes over a proof, and not over a value of `{}`, of a struct of such fields or of a function into one. Controls: `Eq()(h(p), h(q))` by `Eq/refl()` is accepted, and so is the program with `h(p)` for `h(q)`.
- **A binder asked whether it is a proof, by reading; no program is known.** `proofs_named` counts a binder as no proof while it asks, and what plain reduction filed meanwhile is kept after. Which of two terms was read first could then refuse a true claim. The question is asked for the filter alone.
- **A value the filter read before its hole was solved, by reading; no program is known.** The elaborator's filter reads each fact's value for the binders it names (`Filtered::new`, `curios-elab/src/reduce.rs`). Where a hole in it is solved later, what was kept on that reading stands.

### What each height costs

- **A nest of guards that hold one another.** Over `let step(o: Option(Nat)) -> Option(Nat) => match o | none() => Option/none() | some(z) => Option/some(z + 1) end;`, a nest of matches on `step(step(g(0, n)))`, `step(g(0, n))` and `g(0, n)`, each in the `some` arm of the one before, with one claim in the innermost arm that the outermost scrutinee is its case. From 4 matches to 8, 16 and 32, what the claim adds is multiplied by eight, by sixteen and by twenty-two. Controls: the nest without the claim grows by two fifths over those sizes, and four times as many matches side by side by a half. Eight such guards about double a check.
- **Whether every fact could be an arm's own, judged again at each stuck form.** Over a nest whose level is `match small(g(x)) | true` and `match g(x) | some(y)`, with a bound `told(y < 5)` at each: 1.06, 7.31 and 37.0 G at 8, 16 and 24 levels, against 0.97, 6.20 and 32.4 G with the judgment left out. Control: guards that name no binder of another cost the same either way.
- **A guard that is dear to compute, computed for a line that has nothing to do with it.** Over `let slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;` and `let same(n: Nat) -> Nat => n;`, under `match slow(100000) + x | v + 1`, `Eq()(same(x * x), x * x)` takes 20 G, and with `slow(1000000)` it is a budget spent after 59 G. With `match x * x | w + 1` around the two, the claim over `w * w` takes 2.5 G at 10 000 steps, 20 G at 100 000, and spends the budget at 1 000 000, where a filter that does not follow the name accepts each in 0.5 G. Control: over `y * y`, for a parameter `y`, 0.5 G at 100 000 steps.
- **What the filter spares**, seen on 2026-12-27. Built without it, the whole library checks and 2 000 false claims are refused; the library's build costs 5.2 % more with the certifier alone unfiltered and 7.3 % with both. With `match i < List/length(xs) | true => match k | 0 => List/get(xs, i) | _ + 1 => 0 end | false => 0 end` under 10, 20 and 30 guards over other variables, `check` takes 0.45, 2.8 and 7.1 s unfiltered, and under 0.2 s filtered.
- **A spelling is kept where working it out again would change it.** Over `gate(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end` and `yes(_: Bool) -> Bool => true`, under matches at `true` on `v(yes(q(y)))`, `gate(v(q(y)), r(y))` and `q(y)`, the line `let _: Eq()(v(true), true) = Eq/refl();`, and then a match on `s(y)`, `Eq()(r(y), true)` is refused, `r(y)` and `true` differ. Controls: without the line it is accepted; without the match on `s(y)` it is refused either way; `Eq()(r(y), false)` is refused in each. By reading, a question asked while a guard is spelled reads the facts one arm late, so it meets `q(y)` in the arm of `s(y)`, where the test for keeping asks only what `s(y)` answers.
- **No test would notice the fact that answered a form left out of the record**, by reading. A spelling could then be kept after that fact's own spelling moved. `a_spelling_is_settled_again_where_a_spelling_it_reads_has_moved`, in both checkers' suites, moves a fact that was read and did not answer.

## Context

- **A spelling is kept by height.** Past its own arm a guard is reduced again at each arm inside, or kept where a test shows that nothing moved it (`kept_spelling`, `answers_a_probe` and `stands_one_height_down`, `curios-cert/src/certifier/whnf.rs` and `curios-elab/src/reduce.rs`). The test runs for each guard at each height.
- **The filter is there for that cost.** `could_answer` (`curios-analysis/src/case_equation.rs`) says of itself that admitting every form proves nothing false, and costs what it puts to the equations.
- **Which two forms may be one is told already** (`Pairing`, `curios-analysis/src/pairing.rs`), but only once the guard is reduced.

## Goal

A stuck form is compared with every fact in force that it could be, and with no other. A guard is reduced when a form of its kind first asks, and again only where a fact moved it. No binder's name decides either. Nothing accepted today is refused, and both checkers read one rule.

## Settled

- **What moves a spelling** is a fact, added or itself moved, that answers a form where the spelling's reduction stopped, or where a question it asked stopped; or a fact that answered such a form and has moved. The record holds those forms, and which fact answered each.
- **A question reads the facts that the reduction asking it reads**, the newest among them.
- **A spelling is kept by the arm that moved it**, and serves every arm from there to the next that moves it. So it is a function of the facts in force, never of which line asked first, and it ends with its arm. The board's `elimination` tickets are what follows where it does not.
- **One round for each arm.** A spelling worked out again reads the others as they stood before that arm.
- **The lookup narrows and never answers.** A guard is found by its head and then its parts. A head that a checker may unfold, an operation that may collapse to an operand, two locals that differ in a part, since either may be a proof, and an unsolved hole each match anything. What is found is put to conversion.
- **What ends a circle of facts** is [Facts that lead round come to an end wherever the circle runs](204-facts-that-lead-round-come-to-an-end.md)'s. The rule of two names for one value (`names_a_value`) stays until [What two facts say of one value together is written by the elaborator](../theory/102-what-two-facts-say-of-one-value-together-is-written-by-the-elaborator.md) retires it.

## Open

- **Whether the filter hides circles.** One wider reading of guards was tried and spends the budget on a claim that is answered today: a guard `p2.1 < 9`, with `p2.1` taken for `m + 1` ahead of it. Stage 1 answers it. Where it does hide them, the smallest remedy seen is one mark on each fact, read once as the fact is recorded, that holds forms to its guard's own binders.
- **That a question reading the newest facts always ends.** By reading it does: each spelling read is of an earlier arm, or the newest fact's own, which reads earlier arms alone. Stage 1 has to state it as an argument.

## Stages

1. **Investigation: may the filter go?** Four builds of the compiler in a scratch tree, none landed.
   - (a) **No filter**: every form is put to every fact, the rule of two names kept. It changes one function, and takes one build, the library and every suite once. It answers whether a circle spends the budget, by the circle tests of `curios`'s `tests::rules::inversion` above all, and names each verdict that moves.
   - (b) **The lookup in the filter's place.** It is a function to write, and takes one build, the library and every suite once, and the programs above. It answers what the lookup costs: the library, the nest at 4, 8, 16 and 32, and the 10, 20 and 30 guards, each counted beside `main`'s.
   - (c) **Each spelling found both ways**, by height and by what moved it. It is the largest to write, and takes one build, and the library and every suite once, slower for working out each spelling twice. It answers whether *Settled* holds: each difference is named, with whether it refuses a program.
   - (d) **The certifier's facts answer nothing**, the elaborator's unchanged. It is a switch, with a refused declaration counted and taken as certified so that the build goes on, and takes one build and the library once. It answers how many declarations rest on a fact inside conversion, by what each needed: a type that had to compute, a claim by `Eq/refl()`, or a bound's proof. **It counts and decides nothing**: no stage here waits on it, and whether the certifier could hold no equations is the user's to weigh.

   It ends with stages 2 and 3 released, where (c) shows no difference that refuses a program and (b) costs the library's build no more than one part in a hundred; or with this file restated by what refused.

2. **A spelling is worked out again only where a fact moved it**, in both checkers. The table by height, `kept_spelling`, `answers_a_probe` and `stands_one_height_down` go. The filter stays, and a fact that widens what it admits counts as moving a spelling until stage 3. Check: no program of any suite is refused that was accepted; the claim on `r(y)` accepted with the line, without it and without the match on `s(y)`, its false neighbour refused; a fixture in both suites where the fact that answered moves, red with that fact left out of the record; what the claim adds to the nest growing no faster than the square of its depth, in `tests::growth`; and every `elimination` ticket refused.

3. **A guard is found by its form**, in both checkers, by one function of `curios-analysis`. `could_answer`, `first_not_an_arms_own`, `reaches`, `widens_the_filter`, `ReadsProofs` and `proofs_named` go, and `names_a_value` is asked by the lookup. Check: each program under *What the filter passes over* accepted, its controls as they are; the claims over `x * x` and `w * w` within a second at each size; the 10, 20 and 30 guards within a tenth of their filtered time; the bound `k < 9` under `match n / 2 < 10` and `match n / 2 | k + 1` proved as it is; the circle tests as they are.

## Rejected

- **Taking a spelling out where the new fact's guard occurs in it**, as GHC's inert set does by its [kick-out criteria](https://github.com/ghc/ghc/blob/ghc-9.12.1-release/compiler/GHC/Tc/Solver/InertSet.hs): GHC's left sides are variables and type-family applications matched by form, and a guard here may meet another only once a definition is unfolded.
- **A congruence closure in the checkers**, as Lean's [`grind`](https://github.com/leanprover/lean4/blob/master/src/Lean/Meta/Tactic/Grind/Types.lean) and [Zombie](https://www.cs.yale.edu/homes/vilhelm/papers/popl15congruence.pdf) have in front of theirs: both write a proof that a smaller core checks, which is a search and belongs to the elaborator; and it makes no type compute, Zombie's core having no automatic reduction.
- **Repeating the round until nothing moves**: [Burke's thesis](https://github.com/NathanielB123/fyp) shows that one added equation can take any number of rounds to settle.
- **One lifted definition for each match that assumes a fact**, the same thesis's way out: a match is then no longer one with the same match written elsewhere.
- **Working out each guard as its arm opens**: a program that never asks pays for a dear guard.
- **A finer filter over names**: three rules for a fact no arm could record were tried, and each refused a program accepted today or spent the budget on one.

## Retirement

[Case equations and their key](../../design/soundness/case-equations-and-their-key.md) states what moves a spelling, how long it serves, which facts a question reads and how a guard is found, in place of its text on heights and on the filter, and [A question reduction asks is answered by plain reduction](../../design/soundness/a-question-reduction-asks-is-answered-by-plain-reduction.md) follows it. [A term is one where conversion says so](../../design/arithmetic/a-term-is-one-where-conversion-says-so.md) keeps its rule on filters, which the lookup meets. This file is deleted.
