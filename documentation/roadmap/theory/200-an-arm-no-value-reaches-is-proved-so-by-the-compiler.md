# An arm no value reaches is proved so by the compiler

A false claim written in an arm that no value reaches is told "budget spent" or a mismatch, and not that the arm is never taken, where the reason is that the arm's facts put a structure inside itself: `s.t` is `node(s)`, or `a.t` is `node(b)` beside `b.t` is `node(a)`. Nothing false is accepted, and nobody is known to have met it. Such an arm may be left out already: the compiler proves that no value reaches it, from its facts stated over the fields of the structures they read. The report does not ask for that proof. **Its next step is stage 2.**

## What is wrong today

Run on 2026-12-29 at `224ca53172`, over `struct S(A: Type): Type { q: Nat, t: A }` and `induct T: Type | leaf() | node(S(T)) end`:

- **A claim in it is not told so.** With `h: (r: S(T)) -> Eq()(s, r)`, in the arm of `match s.t | leaf() => 0 | node(r) => match h(r) | refl() => … end end`, over `def size(t: T) -> Nat => match t | leaf() => 0 | node(r) => size(r.t) + 1 end;`, `Eq()(size(s.t), 7)` by `Eq/refl()` spends the budget there, and `Eq()(s.q + 1, 7)` is told that the two differ. That two facts leading to one another are followed without end is [Facts that lead round come to an end wherever the circle runs](../soundness/204-facts-that-lead-round-come-to-an-end.md)'s; that nothing reaches the arm is said here.

## Context

- **The place is there.** A leaf no arm reaches is asked of the prover at `False`, which writes a proof from the facts; the arm is written into the match and certified as one a reader wrote (`unreached`, `curios-elab/src/elaborate/matrix.rs`). Refused, it is asked again with each fact as a hypothesis, last over the fields of the values they read (`from_hypotheses`, `curios-elab/src/entailment/hypotheses.rs`).
- **Why an arm is never taken is said by a reason the report holds** (`DeadArm`, `curios-elab/src/error.rs`): a guard, a scrutinee as written, or two indices that clash.

## Goal

A refused claim in an arm whose facts put a structure or a tuple inside itself is told that the arm is never taken. The certifier gains no rule.

## Settled

- **A refused claim is asked about once, where its report is made**, at the arm it stands in and not beneath what the claim itself assumes. A refusal nobody reads pays nothing.

## Rejected

- **A recursion the compiler writes**, a declaration of its own: it takes a third kind of name, read in eight crates, for circles the fields refute without one. What only it would refute is an [entry](000-findings.md) of its own, "What a function answers may hold the function".
- **A wider rule in the unifier.** It is trusted, one that read what a function answers as no larger than the function proved `False` (`tests::rules::inversion::an_arm_is_owed_where_a_function_may_answer_what_holds_it_cut_down`), and it loses programs accepted today: a value computed under a guard, and a claim in an arm that is written though nothing reaches it.

## Stages

2. **A refused claim in such an arm is told so.** Check: both claims above say that the arm is never taken and may be left out, and it may; a claim in an arm a value reaches, and one beneath a function whose own parameter is absurd, say nothing of it.

## Verification and retirement

The stage's check; `/std` and `programs/` unchanged, and the library's `check` within what it cost. [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) states what the compiler proves of an arm left out, and this file is deleted.
