# What two facts say of one value together is written by the elaborator

In an arm, a form that is a value already is answered by the arm's equation as a stuck form is, so `some(n)` is read as `some(w)` under `match wrap(n) | some(w)`. A program is then accepted by the elaborator and refused by the certifier, a claim true by computation alone is refused, and two rules stand in both checkers for no other reason than to keep such answers from going round. Nothing false is accepted, and nobody is known to have met it outside our own probes. **Its next step is stage 1, a delivery.**

## What is wrong today

Each shown on 2026-12-28 by `check`, with the compiler built from `adbca2c390`, over `wrap` and `again`, both `(n: Nat) -> Option(Nat) => Option/some(n)`, `get` reading an option's payload, `g: (Nat) -> Nat` and `e: Eq()(n, m)`.

- **The two checks disagree.** Under `match g(n) | u + 1` and `match g(m) | v + 1`, with `let one: Eq()(g(n), u + 1) = Eq/refl();`, `match e | refl() => let _: Eq()(g(m), u + 1) = match one | refl() => Eq/refl() end; …` is accepted by the elaborator and refused by the certifier. Controls: accepted without either match on `g`, and at the goal `Eq()(g(m), v + 1)`.
- **A claim true by computation alone is refused in an arm.** `Eq()(get(Option/some(n)), n)` by `Eq/refl()` is accepted above `match wrap(n)` and refused in its arm `some(w)`; so it is at a structure's field that computes to a constructor. Control: `n + 1` for `n` is refused in both places.
- **Being one is not transitive.** Under `match q(same(n) + 1) | k1 + 1` and `match q(n + 1) | k2 + 1`, `k1 + 1` is `k2 + 1` and `q(n + 1)` is each of them, and `q(same(n) + 1)` is neither.
- **Two matches on one value give it two names, and `Eq/refl()` holds them apart**: `Eq()(w, u)` under `match wrap(n) | some(w)` and `match again(n) | some(u)`. `prove()` proves it, and is refused `Eq()(w, n)` there, which it proves under the first match alone. Control: `Eq()(w, u + 1)` is refused by both.
- **A part whose name was taken apart since is not read.** Under `match wrap(g(n)) | some(w)` and `match w | k + 1`, `Eq()(g(n), k + 1)` by `prove()` is refused, and a congruence written by hand proves it. Control: `k + 2` is refused.
- **An arm that never runs decides what the arm that runs may say.** `match wrap(n) | none() => 0 | some(y) => let _: Eq()(y, n) = Eq/refl(); … end` is refused, and accepted with `| none() => 0` left out.

## Context

- **An equation answers two ways**: by the spelling it was recorded under, and by what its scrutinee reduces to (`EquationRun::reduced`, `curios-analysis/src/weak_head.rs`; `could_answer`, `curios-analysis/src/case_equation.rs`). A value has no spelling of its own to be recorded under, so only the second reaches it.
- **Two rules keep such answers from going round** ([Case equations and their key](../../design/soundness/case-equations-and-their-key.md)): an answer by a reduced spelling is final, and of two names for one value the later stands. Every example either gives is a value. A third, that a run that comes back to where it was takes no equation's answer more, is about any term, and stays.
- **The certifier's test for facts that contradict** (`contradicts`, `curios-cert/src/certifier/by_value.rs`), which erasure asks, compares two values with every fact in force, and is right only by the rule of the later name. `overruled_guard` (`curios-elab/src/typing.rs`), the elaborator's, compares them with the fact in question set aside.
- **A second match is written at the first's names** where its scrutinee is read to be at a case, and where it only computes to one, in a recursion not shown to end alone (`WrittenAs::Computed`, `gives_way`).
- **The prover rewrites each fact in place** (`Hypotheses::by_rewriting`, `curios-elab/src/entailment/hypotheses.rs`), so what a fact said before is lost to the step that reads its parts, and that step proves a part by a match that has to solve a variable.

## Goal

Both checkers read a value as the value it is, but where an arm's case names nothing, and hold neither of the two rules. What two facts say together is a proof the elaborator writes, or a second match written at the first's names. No program accepted without a second attempt is elaborated otherwise, and nothing costs more that is accepted.

## Settled

- **A value is answered only by a case that names no local**: `5`, `none()`, `[]`, `true`. Such a case is put to no equation in turn, so nothing goes round, and an arm at a literal still says what the number is: `match n | k + 1 => match n | 5 => …` reads an `Of(n)` as an `Of(5)`.
- **Two losses are accepted.** Two options learnt of two calls that a proof makes one afterwards are no longer one by computing: [An arm learns what its index equations say a step at a time](../arithmetic/100-an-arm-learns-what-its-index-equations-say-a-step-at-a-time.md) has the case of an outer arm that an inner match hides, and until then the outer fact is named above the inner match and matched on. And a proof by `Eq/refl()` that splits on a value and then on a proof is written `prove()`.
- **A declaration refused is attempted once more**, each second match written at the case it computes to, where one can be. It stands where it is accepted, and otherwise the first attempt is what is reported.
- **A refused `Eq/refl()` is not asked again as a proof.** Its report offers the proof found, as a written goal's does.

## Rejected

- **No equation answering a value at all.** It ends the disagreements, and loses every arm at a literal under a successor, which no proof gives back where a type reads the number.
- **Retiring the rule of the later name alone.** It loses programs, leaves the disagreements, and makes one more.
- **The step taken at every match**, tried on 2026-12-27: it broke programs accepted without it, by time and by a recursion's descent.

## Stages

1. **A refused declaration is attempted again.** Check: the arm that never runs, and `Eq()(w, u)`, accepted by `Eq/refl()`, controls refused; a declaration refused either way reports what its first attempt did.
2. **The prover reads the parts of each fact as it was recorded, and those no variable solves.** Check: `Eq()(w, n)` and `Eq()(g(n), k + 1)` above by `prove()`, controls refused.
3. **A value is answered only by a case that names nothing.** Check: the first three programs above, controls refused; an `Of(n)` read as an `Of(5)` still; every declaration of `/std` elaborated as before; the board as it was.
4. **The two rules go.** `names_a_value`, the final answer and its mark on a run leave `curios-analysis`, and `contradicts` compares two values as they stand. Check: the suites, and the certifier's own test of facts that contradict.
5. **A refused `Eq/refl()` offers the proof found.** Check: the report of `Eq()(w, g(n))` by `Eq/refl()` names it, and that of a false claim does not.

## What it does not reach

- **A type that must compute before a match on it is typed**, `match mk(k < 9)` under `match n / 2 < 10` and `match n / 2 | k + 1`.
- **A form whose part another fact answers**: [An arm's fact is spelled once and found by its form](../soundness/205-an-arms-fact-is-spelled-once-and-found-by-its-form.md).
- **A scrutinee long to compute**, which a second attempt leaves as it stands: [A question that only helps ends no program](../soundness/206-a-question-that-only-helps-ends-no-program.md).

## Retirement

Every program above is accepted by both checkers beside its control. [Case equations and their key](../../design/soundness/case-equations-and-their-key.md) states the one rule for the two that went, and [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) the second attempt. This file is deleted.
