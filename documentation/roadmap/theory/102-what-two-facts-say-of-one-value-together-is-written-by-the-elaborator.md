# What two facts say of one value together is written by the elaborator

In an arm, a value is what it is, and only a case that names nothing, `5` or `none()`, says more of it. Two rules still stand in both checkers that only a value read as another value had need of, and a refused `Eq/refl()` does not say that `prove()` would do. Nothing false is accepted, and nobody is known to have met it outside our own probes. **Its next step is stage 4, a delivery.**

## What is wrong today

- **Two rules of both checkers decide nothing**, and the trusted base carries them: an answer by a reduced spelling is final, and of two names for one value the later stands (`EquationRun`, `curios-analysis/src/weak_head.rs`; `names_a_value`, `curios-analysis/src/case_equation.rs`).
- **A refused `Eq/refl()` does not say that `prove()` proves the claim.** Under `match wrap(g(n)) | some(w)`, where `wrap(n)` is `Option/some(n)`, `Eq()(w, g(n))` by `Eq/refl()` is a type mismatch, and by `prove()` accepted. A goal written there, `?`, is reported with `/std/prove()` among what fits.

## Context

- **An equation answers two ways**: by the spelling it was recorded under, and by what its scrutinee reduces to (`EquationRun::reduced`, `curios-analysis/src/weak_head.rs`; `could_answer`, `curios-analysis/src/case_equation.rs`). A value is met by the second alone, and answered by it only where the case names neither a local nor a loop.
- **Two rules kept answers from going round** ([Case equations and their key](../../design/soundness/case-equations-and-their-key.md)), and every example either was written for is a value whose case names a local, which nothing answers now. A third, that a run that comes back to where it was takes no equation's answer more, is about any term, and stays.
- **The certifier's test for facts that contradict** (`contradicts`, `curios-cert/src/certifier/by_value.rs`), which erasure asks, compares two values with every fact in force, and is right only by the rule of the later name. `overruled_guard` (`curios-elab/src/typing.rs`), the elaborator's, compares them with the fact in question set aside.
- **A second match is written at the first's names** where its scrutinee is read to be at a case, and where it only computes to one, once the text is refused as it stands (`Turns`, `curios-elab/src/elaborate/module/turns.rs`). So `Eq()(w, u)` holds by `Eq/refl()` under two matches on one value, and a type read at one name is read at the other.
- **The prover reads the parts of the values a fact equates** (`Hypotheses::take_apart`, `curios-elab/src/entailment/hypotheses.rs`), so `prove()` proves what `Eq/refl()` does not: that `w` is `n` under `match wrap(n) | some(w)`, and that `w` is `u` with `match again(n) | some(u)` within it.

## Goal

Both checkers read a value as the value it is, but where an arm's case names nothing, and hold neither of the two rules. What two facts say together is a proof the elaborator writes. No program accepted today is elaborated otherwise, and none costs more.

## Settled

- **A value is answered only by a case that names neither a local nor a loop**: `5`, `none()`, `[]`, `true`. Such a case is put to no equation in turn, so nothing goes round, and an arm at a literal still says what the number is: `match n | k + 1 => match n | 5 => …` reads an `Of(n)` as an `Of(5)`.
- **Two losses are accepted.** Two options learnt of two calls that a proof makes one afterwards are no longer one by computing: [An arm learns what its index equations say a step at a time](../arithmetic/100-an-arm-learns-what-its-index-equations-say-a-step-at-a-time.md) has the case of an outer arm that an inner match hides, and until then the outer fact is named above the inner match and matched on. And a proof by `Eq/refl()` that splits on a value and then on a proof is written `prove()`.
- **A refused `Eq/refl()` is not asked again as a proof.** Its report offers the proof found, as a written goal's does.

## Rejected

- **No equation answering a value at all.** It ends the disagreements, and loses every arm at a literal under a successor, which no proof gives back where a type reads the number.
- **Retiring the rule of the later name alone.** It loses programs, leaves the disagreements, and makes one more.
- **The step taken at every match**, tried on 2026-12-27: it broke programs accepted without it, by time and by a recursion's descent.

## Stages

4. **The two rules go.** `names_a_value`, the final answer and its mark on a run leave `curios-analysis`, and `contradicts` compares two values as they stand. Check: the suites, and the certifier's own test of facts that contradict.
5. **A refused `Eq/refl()` offers the proof found.** Check: the report of `Eq()(w, g(n))` by `Eq/refl()` names it, and that of a false claim does not.

## What it does not reach

- **A type that must compute before a match on it is typed**, `match mk(k < 9)` under `match n / 2 < 10` and `match n / 2 | k + 1`.
- **A form whose part another fact answers**: [An arm's fact is spelled once and found by its form](../soundness/205-an-arms-fact-is-spelled-once-and-found-by-its-form.md).
- **A scrutinee long to compute**, which a second attempt leaves as it stands: [A question that only helps ends no program](../soundness/206-a-question-that-only-helps-ends-no-program.md).

## Retirement

The report above names `prove()`, beside its control. [Case equations and their key](../../design/soundness/case-equations-and-their-key.md) states the one rule for the two that went. This file is deleted.
