# A question that only helps ends no program

The order of two parameters decides whether a program is accepted. A bound that one hypothesis states outright is refused, "budget spent", where another hypothesis, long to compute and of no use to it, is written first. Nothing in the elaborator says whether a question must be answered or only helps, so each caller decides alone what running out of budget means. Nothing false is accepted, and nobody is known to meet a refusal. **Its next step is stage 1, a delivery.**

## What is wrong today

The error keeps the two apart: a spent budget is no refusal (`Exhaustion`, `curios-core/src/reduce.rs`), and `Probe::probed` hands it on where it reads every other failure as none. What no type states is what the question was for.

- **The order of two hypotheses decides.** Shown on 2026-12-28 by `check --budget 1000000`, with the compiler built from `a54ce7c9e1`:

  ```text
  def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
  def row: (n: Nat, x: Nat, y: Nat, p: Holds(slow(100000000) == n), q: Holds(x < y)) -> Holds(x < y) = (n, x, y, p, q) => prove();
  ```

  This is a budget spent, reducing `Holds(x < y)`, and the report never names `p`. Controls: accepted with `q` ahead of `p`, and with `slow(3)` in `p`. Asking `Holds(x <= y)`, it is a budget spent in either order. Cause, by reading: each hypothesis in turn is read and compared on the declaration's budget (`stated_by_a_fact`, `curios-elab/src/entailment.rs`), and then every one is reduced for what it says (`Reader::collect`, `curios-elab/src/entailment/facts.rs`), where a guard has an allowance.

- **A claim is rewritten thirty-two times, and its refusal does not say that it stopped there.** Shown on 2026-12-30 by `check`: with `q: (Nat) -> Two` and an equation `Eq()(q(i), Two/one())` held for each `i`, `F([q(0), …])` follows from `F([Two/one(), …])` by `prove()` at 32 elements and is refused at 33, "nothing discharged". Cause: `rewritten` (`curios-elab/src/entailment/rewriting.rs`) ends at `REWRITES` as it does where no equation applies.

- **A hypothesis that is never true has no end to it.** Shown on 2026-12-28 by `check --budget`, on `main` at `41313a107e`: over `def down(n: Nat) -> Bool => match 0 < n | true => down(n - 1) | false => false end;`, `def row(n: Nat, x: Nat, y: Nat, p: Holds(down(n)), q: Holds(x < y)) -> Holds(x <= y) => prove();` spends 250,000, 500,000 and 1,000,000 units, its peak memory 0.5, 1.0 and 2.0 GB. Control: without `p` it is accepted in 0.3 s. Cause, by reading: a conjunction is taken apart into its halves and each half again (`conjuncts`, `facts.rs`), and `down(n)` is `0 < n && down(n - 1)` for every `n`.

- **Every other way of proving a bound is asked so too**, by reading: what the bound computes to, whether two parts of the facts are one (`asked`, `linear/classes.rs`), its decision (`equated`), a part, a law and `Eq/refl()` (`asked_last`), its arms computed (`by_its_arms`), and whether a proof found checks. A proof that does not check ends the search, whatever is left to ask (`ended_in_values`). Of the bound with its arms computed, only an asking again that ran out is handed up: a search there that stopped at its bound on derived rows, or left a guard uncomputed, is told as a plain refusal (`asked_again`).

- **Beside the budget, nothing counts.** By reading, a guard and the truth value of an arm (`computed_value_of`) each take up to 100,000 units charged to nothing, and one asked inside another takes as much again (`Spend::aside`). A guard goes on to ten times more, up to a whole budget each. The truth value runs out as one that is not known, and no report says so. So does each half of a fact opened to an `&&` or an `||`, which is then read as one that stands (`Context::within_first_allowance`).

- **A recursion is not shown to end, for a value a little long to compute.** Its matches are written otherwise where that shows it to end, and what each is on is computed for it on 100,000 units, once (`comes_to_soon`, `curios-elab/src/elaborate/match_.rs`). One that takes more leaves the match as it was, and `--budget` does not move that figure. A recursion refused so is told only that its report ran out, and one accepted so is told nothing. Shown on 2026-12-28 by `check`, with the compiler built from `adbca2c390`:

  ```text
  def down(n: Nat, sum: Nat) -> Nat => match n | 0 => sum | k + 1 => down(k, sum + n) end;
  def far(k: Nat) -> Option(Nat) => match down(1000, 0) | 0 => Option/none() | _ + 1 => Option/some(k) end;
  def g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => match far(k) | none() => 0 | some(j) => g(j) + 1 end end;
  ```

  `Eq()(g(0), 0)` is refused by `Eq/refl()`, "`g` is not shown to end, so nothing unfolds it", at 1,000 rounds, and at 10,000 under `--budget 300000000`. Controls: accepted at 3 rounds, and at 10,000 with `none() => 0` left out.

- **A missing arm is told as a budget spent.** Shown on 2026-12-28 by `check --budget 3000000`, over `slow` as above, `induct Msg: pub Type | ask() | tell() end` and `def slowly(x: Msg, m: Nat) -> Bool => match x | ask() => match slow(100000000) | 0 => 0 < m | _ + 1 => true end | tell() => false end;`: `match x | ask(), slowly(x, m) => 1 | tell() => 2 end` is "budget spent, reducing: `slowly(x, m)`", which never says that `ask()` with the guard false has no arm. So is `match slow(100000000) | 0 => m end`. Controls: both accepted with an arm for every case. Cause, by reading: where a match leaves a case to no arm, the value matched is computed on the declaration's budget (`comes_to`, `curios-elab/src/elaborate/match_.rs`), ahead of the leaf no arm reaches, whose facts and guards have allowances of their own.

- **What a fact is told as is worked out again by every bound that needs it.** It costs time and changes no verdict; no program is known to pay it but those written to measure it. Shown on 2026-12-29 by `check`, over `def marks(n: Nat, xs: List(Nat)) -> Bool => match n | 0 => true | k + 1 => k < List/length(xs) && List/get(xs, k) == 0 && marks(k, xs) end;`. With `held: Holds(marks(20, xs))`, a function that sums `List/get(xs, 0) + List/get(xs, 1) + …` takes 1.7, 2.5 and 3.4 s for 5, 10 and 20 reads. Control: one bound proved beside 40 steps takes 1.0 s. Cause: a condition asked under another is told to the asking that needs it (`Hypotheses::tell_conditions`, `curios-elab/src/entailment/hypotheses.rs`), and each asking begins with nothing told. The report of a refusal alone looks among what its own search was told (`Context::with_told`, `curios-elab/src/context/budget.rs`). Each round of rule 3, below, would tell it once more.

## How peers answer it

- **Rocq** ranks the two and asks again on more. Its search for an instance fails by `ReachedLimit` or by `NoApplicableHint`, the first having "priority over NoApplicableHint to handle iterative deepening", goes a level deeper only at the first, and is told as "Proof search reached its limit" or "Proof search failed" ([`class_tactics.ml`](https://github.com/rocq-prover/rocq/blob/master/tactics/class_tactics.ml)). Its [`timeout`](https://github.com/rocq-prover/rocq/blob/master/doc/sphinx/proof-engine/ltac.rst) does the opposite, "If it is interrupted the outcome is a failure", and warns that this is machine-dependent.
- **Lean** gives the search for an instance an allowance of its own, `synthInstance.maxHeartbeats`, and turns running out there into an ordinary error that holds the reason ([`SynthInstance.lean`](https://github.com/leanprover/lean4/blob/master/src/Lean/Meta/SynthInstance.lean)). Everywhere else a `try` does not catch it, and who means to says so by another name, `tryCatchRuntimeEx` ([`CoreM.lean`](https://github.com/leanprover/lean4/blob/master/src/Lean/CoreM.lean)).
- **Agda** answers a candidate `Yes`, `No` or `HellNo`, and the depth of the search exceeded is the last, which ends it where a `No` goes on to the next ([`InstanceArguments.hs`](https://github.com/agda/agda/blob/master/src/full/Agda/TypeChecking/InstanceArguments.hs)).
- **To adopt:** Rocq's three outcomes and its asking again, Lean's allowance and its separate name for catching. **To avoid:** a limit by the clock, and a run out read as a failure.

## Settled

A question **only helps** where the judgment has another way and its answer solves nothing. Every way of proving a bound is such, and every fact read for one: two proofs of one proposition are one. So is what a match of a recursion not shown to end is on, computed to write the match otherwise: the recursion answers the same either way. Solving an implicit, finding a witness and writing a match as a function are not, since there the first answer decides what the program means.

1. **What must be answered is paid by the declaration's budget**, and running out of it refuses the declaration, as today.
2. **What only helps is paid by the declaration's allowance**, always: as large as its budget, and restored with it. It is the tenth that asking a bound again has today (`Spend::again`), made whole. A question asked inside another draws on the same allowance, and is counted apart from it.
3. **It is asked on 100,000 units, then on ten times more, and at last on all that is left.** This is the guards' ladder (`Guards`), for all of them. It is asked on more only where the refusal would stand: every way of proving the bound has been asked on this much, and nothing that the bound or its scope waits on is unsolved. What a fact was told as is kept for as long as its scope stands, over variables of its own in the place of those each asking makes, and only what ran out is asked again.
4. **A proof whose check refuses it, or runs out, is no proof found**, and the search goes on.
5. **Running out is no no.** The door that asks hands back a type of its own, answered or ran out, with no way to an `Option` and no `probed`. A search that stopped at a bound of its own, as at the rows it may derive, ran out as well. Nothing is told where the program is accepted. Where a bound is refused, what ran out is named, as a guard is today: "`Holds(down(n))`, assumed as `p`, may prove it, but takes too long to compute".

**The certifier gets no allowance and no rule.** It checks the proof it is handed. Of what it asks, only a guard spelled out for every form that may be it is known to end a correct program, and that is [An arm's fact is spelled once and found by its form](205-an-arms-fact-is-spelled-once-and-found-by-its-form.md)'s, in both checkers.

## What could refuse a program accepted today

**A declaration whose proofs take more than the allowance.** They have a whole budget to themselves, where most are paid from the declaration's own today. But a question asked again is paid again: the three smaller askings come to 11,100,000 units, so of the default allowance one question alone can have 18,900,000 at most. Before stage 1 lands, what proving takes is counted for each declaration of the library and of `programs/`. One that takes under a quarter of a budget is safe, there being four askings. Each above that is run, and one that is lost is filed.

A declaration whose proofs fit the allowance and not the certifier's budget is refused by the certifier, where the elaborator refuses it today.

## Stages

1. **The door and the allowance**, with what is read as a fact and rule 4: hypotheses, their fields, guards, each half of a fact opened to two, the truth value of an arm, asking a bound again, and the check of a proof. `Spend::aside` stays for reports and lints. The name of the door's type is settled there against its claimants: `Asked`, `Answered`, `RanOut`, `Within` and `Outcome` are taken. Check:
   - `row` over `slow` accepted in either order, for `x < y` and for `x <= y`, and `row` over `down` within a second;
   - `row` over `down` for `Holds(y <= x)` refused under `--budget 1000000`, naming `p`;
   - a guard too long to compute around a bound that only a later way proves, and around one whose scope still waits as it is first asked, both accepted: `a_bound_asked_again_does_without_a_guard_too_long_to_compute` (`curios/src/tests/bounds.rs`) as it is, and a test for the second;
   - a bound whose first proof does not check and whose second does, accepted;
   - `f` with `e: claim(20000, g(n), Two/one())` accepted by `prove()`, as it is with `3`, and with `100000000` refused under `--budget 1000000`, naming `e`, over `induct Two: pub Type | one() | two() end`, `def claim(n: Nat, a: Two, b: Two) -> Prop => match n | 0 => Eq()(a, b) | k + 1 => claim(k, a, b) end;` and `def f(g: (Nat) -> Two, n: Nat, F: (Two) -> Prop, z: F(Two/one()), e: claim(20000, g(n), Two/one())) -> F(g(n)) => prove();`;
   - `prove()` at `Holds(odd(n) == yes(100000))` from `held: Holds(odd(n))` accepted, as it is with `yes(10)`, and with `yes(100000000)` refused under `--budget 1000000`, naming it, over `def slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;`, `def yes(n: Nat) -> Bool => match slow(n) | 0 => true | _ + 1 => false end;` and `def odd(n: Nat) -> Bool => match n | 0 => false | k + 1 => Bool/not(odd(k)) end;`;
   - the tests that state the tenth restated at the allowance, and every other test on a guard long to compute as it is.
2. **Every way of proving a bound, through the door**, each asked in every round, and the last of the fixes below. Check: for each way, a bound that it cannot settle in the first round and a later way proves, accepted, and refused with its name once the later way is taken out; `size`, below, accepted; a bound over 200 decisions, each long to compute, ended within twice its budget under `--budget 1000000`; a match with an arm missing at a value too long to compute, or after a last arm whose guard is, told as missing that arm, with the value or the guard named; a recursion on what a match on `far(k)` hands it, `far` taking more than 100,000 units to answer `Option/some(k)`, shown to end with its `none()` arm written as with it left out, and, at more than the allowance, refused or folded with `far(k)` named.
3. **What must be answered is named where it spends the budget**: solving by a call's steps, a witness's premises, a match written as a function, and whether a refused arm is ever taken, where the arm's own refusal is told and the run out beside it. It accepts nothing more. Check: one program a kind, whose report says what was being asked.

What a refused program takes in memory on its way through the allowance is [A reduction's budget bounds the memory it takes](202-a-reductions-budget-bounds-the-memory-it-takes.md)'s.

## What is written already

Three fixes were written before this file, and are kept apart from `main` as material, on the branch `housekeeping/held-for-helps`. None lands as it stands.

- **A hypothesis read on a part of the budget**, with a goal's report on 1,000,000 units of its own: stage 1's, once the allowance pays.
- **What the decision that chose a value says**, read once the bound is refused. `main` reads it since `98809d71dc`, in each case of the value and with no second search, and proves `Holds(3 != (match x == 3 | true => 4 | false => x end))` so. What is left of it is `size`, below, a program stage 2 is checked by.
- **A matched value too long to compute, where an arm is left out**: stage 2's.

`size` is what the second lost. In a function on two lists, a guard `size(…, k + 1) == 4 || size(…, k + 1) == 5` proves the bound, and `size(…, k) < 10` beside a proof matched around both lets the decision in the bound give a proof that does not check. On 2026-12-28 `main` accepted it in 17 s, and the compiler with that fix gave no verdict in 200 s, holding 4.7 GB. Its text is the test's.

## Verification

Each stage: the library and every suite of `curios-elab`, `curios-cert` and `curios`, no verdict changed but those named; `curios-prelude`'s `memo_parity_in`; and the build of the library, by its count of instructions, within one part in a hundred.

## Rejected

- **A last round that is today's search whole, with the declaration's budget given back for it.** It refuses nothing accepted today, but for what no limit allows. It takes four more rules, on what each round pays and which way is asked when, to keep programs nobody is known to have.
- **Elaborating the declaration as today, and again with allowances only where its budget ran out.** It first runs the endless hypothesis to a whole budget, at about 2 GB a million units.
- **An allowance for each question, charged to nothing**, as today: many of them have no bound.
- **Charging the declaration for each run out**: a program near its budget would be refused for questions it did not need.
- **Reading a run out as a no, and saying so in the report**: a correct program is refused all the same.
- **Marking a hypothesis that takes itself apart** and stopping there: it ends `down` alone, and not a hypothesis that is only long.

## Retirement

[A reduction step costs what it builds](../../design/soundness/a-reduction-step-costs-what-it-builds.md) states the allowance and what it pays, in place of its sentence on the one question paid beside the budget. [A bound that follows from the facts in scope is proved by the elaborator](../../design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md) states that any fact, and not a guard alone, is read on it. `Probe`'s doc keeps its rule for what must be answered and names the door for the rest, as does the sentence on a refusal by the budget in `.claude/rules/rust.md`. This file is deleted.
