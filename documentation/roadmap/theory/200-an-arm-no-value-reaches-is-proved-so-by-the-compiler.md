# An arm no value reaches is proved so by the compiler

A match must spell out an arm that no value reaches, where the reason is that the arm's facts put a structure inside itself: `s.t` is `node(s)`, or `a.t` is `node(b)` beside `b.t` is `node(a)`. A false claim written in such an arm is told "budget spent" or a mismatch, and not that the arm is never taken. Nothing false is accepted, a way round exists, and nobody is known to have met it. Both checkers refute the circle already once the structure is read as its fields: `t` is then `node(S { q = q, t = t })`, a variable inside its own value. So the compiler states the facts over the fields, and needs no new rule. **Its next step is stage 1.**

## What is wrong today

Run on 2026-12-29 at `224ca53172`, over `struct S(A: Type): Type { q: Nat, t: A }` and `induct T: Type | leaf() | node(S(T)) end`:

- **The arm is asked for.** With `h: (r: S(T)) -> Eq()(s, r)`, `match s.t | leaf() => 0 | node(r) => match h(r) end end` is told "missing arm". So is `match h | refl() => match k end end` over `h: Eq()(a.t, T/node(b))` and `k: Eq()(b.t, T/node(a))`. Control: `match h end` over `h: Eq()(t, T/node(S { q = 0, t = t }))` is accepted, the unifier's rule reading one variable in its own value.
- **The same arm is refuted by hand, over the fields.** `def go(q: Nat, t: T, h: Eq()(t, T/node(S { q = q, t = t }))) -> False => match h end;` is accepted, and so is `go(s.q, s.t, h)` over `h: Eq()(s.t, T/node(s))`, a structure being one with the literal of its fields.
- **A claim in it is not told so.** Over `def size(t: T) -> Nat => match t | leaf() => 0 | node(r) => size(r.t) + 1 end;`, `Eq()(size(s.t), 7)` by `Eq/refl()` spends the budget there, and `Eq()(s.q + 1, 7)` is told that the two differ. That two facts leading to one another are followed without end is [Facts that lead round come to an end wherever the circle runs](../soundness/204-facts-that-lead-round-come-to-an-end.md)'s; that nothing reaches the arm is said here.

## Context

- **The place is there.** A leaf no arm reaches is asked of the prover at `False`, which writes a proof from the facts; the arm is written into the match and certified as one a reader wrote (`unreached`, `curios-elab/src/elaborate/matrix.rs`). Refused, it is asked again with each fact as a hypothesis, the proof a function of them applied where the leaf stands (`from_hypotheses`, `curios-elab/src/entailment/hypotheses.rs`).
- **A fact is refuted there where its two sides are of two cases** (`Stated::refuting`, `curios-elab/src/entailment/rewriting.rs`), by the match on it that leaves no arm to write. One whose side stands in its own value is not tried, though the same match refutes it.
- **Why an arm is never taken is said by a reason the report holds** (`DeadArm`, `curios-elab/src/error.rs`): a guard, a scrutinee as written, or two indices that clash.

## Goal

An arm whose facts put a structure or a tuple inside itself may be left out, and a refused claim in one is told that the arm is never taken. The certifier gains no rule.

## Settled

- **The facts are stated over the fields.** Each value of a structure or a tuple that a fact names, a variable or what a call answers, is put as the literal of a variable for each field, which is handed the field read off that value where the arm stands. The two are one term to both checkers, so nothing is lost by it.
- **The unifier's rule refutes the circle**, and the facts are joined as the asking already joins them, each rewritten by the others. The proof is a term like any other: one that does not check is no proof, and the report is today's.
- **It is asked last, and of an arm left out alone.** A program that leaves out no arm pays nothing, and neither does a refused bound.
- **A refused claim is asked about once, where its report is made**, at the arm it stands in and not beneath what the claim itself assumes. A refusal nobody reads pays nothing.

## Rejected

- **A recursion the compiler writes**, a declaration of its own: it takes a third kind of name, read in eight crates, for circles the fields refute without one. What only it would refute is an [entry](000-findings.md) of its own, "What a function answers may hold the function".
- **The unifier reading a structure's variable as its fields**, as Agda's does: it is trusted, and what it would conclude a term states.
- **A wider rule in the unifier.** It is trusted, one that read what a function answers as no larger than the function proved `False` (`tests::rules::inversion::an_arm_is_owed_where_a_function_may_answer_what_holds_it_cut_down`), and it loses programs accepted today: a value computed under a guard, and a claim in an arm that is written though nothing reaches it.

## Stages

1. **An arm its facts put in a circle may be left out.** Check: over a field, a tuple's half, a structure within a structure, what a call answers, two facts that lead to one another, parameters and an index, the arm is left out; with the circle broken, and where a function's answer holds the function, it is asked for as today. Random facts between trees that hold structures, against an exact answer, leave out no arm a value reaches and lose nothing accepted today.
2. **A refused claim in such an arm is told so.** Check: both claims above say that the arm is never taken and may be left out, and it may; a claim in an arm a value reaches, and one beneath a function whose own parameter is absurd, say nothing of it.

## Verification and retirement

Each stage's check; `/std` and `programs/` unchanged, and the library's `check` within what it cost. [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) states what the compiler proves of an arm left out, and this file is deleted.
