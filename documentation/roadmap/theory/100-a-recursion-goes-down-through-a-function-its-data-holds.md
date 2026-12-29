# A recursion goes down through a function its data holds

An ordinary program is refused: the fold over data whose cases hold functions, such as a question beside what to do with its answer, where the fold answers a type its caller chooses. No induction over such data is accepted either. The design is settled: what a function answers is no larger than the function. **Its next step is stage 1.**

## What is wrong today

Run on 2026-12-28 at `5762dd574f`. This only runs, and is refused:

```crs
use /std/{Str}

induct Ask(A: Type): Type | done(A) | ask(Str, (Str) -> Ask(A)) end

def fold(@A: Type, @B: Type, p: Ask(A), done: (A) -> B, ask: (Str, (Str) -> B) -> B) -> B =>
    match p | done(a) => done(a) | ask(q, go) => ask(q, (s) => fold(go(s), done, ask)) end;
```

- **A fold is refused where its answer's type is its caller's to choose**, the one above: "`fold` is not shown to end, and no value of what it answers, `B`, was found". With `ask(Str, Ask(A))` it is accepted.
- **So it is wherever the function stands**: a field deeper, `ask({q: Str, go: (Str) -> Ask(A)})`; in a structure, in a list, `node(List((Nat) -> T))`, or put for a parameter, `node(Step(T))` over `step((Nat) -> R)`; and where it answers a pair, an `Option` or a family declared beside the one walked.
- **No induction is accepted.** Over `induct T: Type | leaf() | node(f: (Nat) -> T) end`, one step of `ind(P, l, n, t)`, `node(f) => n(f, (k) => ind(P, l, n, f(k)))`, is refused in the same words. With `node(T, T)` it is accepted.
- **A type described by such data is refused.** `induct V(c: Code): Type | intro(Decode(c, V(c))) end` is accepted where `Decode` goes down a `rest: Code`, and is "not strictly positive" where a case of `Code` holds `(A) -> Code`.
- **An arm no value reaches is entered, and a fold goes round in it.** Where one fact of an arm says that `s.t` is `node(r)` and an equation then says that `s` is `r`, `s.t` is `node(s)`, which no value is. The arm is asked for where it is left out, and a claim in it about a fold of `s.t` spends the budget. Of a plain variable, `s` as `node(s)`, both checkers say that the arm is never taken. The rule for functions makes more folds unfold, so more programs would meet this.

## Context

- **The rule that stands.** A function a datum holds is a leaf of [the size order](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md), since a function that loops may have built it: with `def wrap(n: Nat) -> T => T/node((k) => wrap(n))`, a walk down `wrap(0)` never returns.
- **What the reason was for is refused by another rule.** It kept out a `walk(w: W) -> False` over `induct W: Type | node((Nat) -> W) end`, called on a `W` a loop builds. That loop is refused now, a recursion not shown to end answering a type that has a value, and `W` has none.
- **What is left of the reason is given up elsewhere.** `def at(g: (Nat) -> Nat) -> Nat => g(0)` is shown to end, and does not return where `g` loops.
- **Who reads that a recursion is shown to end.** Unfolding in both checkers, positivity, the variance of a universe parameter, the value a recursion owes, the closed machine, the compile-time evaluator, which has a budget, and the drop of an unread call, which gives up its claim where a function is read out of a value.
- **Peers.** Agda reads a variable applied as the variable, at any type, which is the rule below, and refuses a function handed the value that holds it by its levels. [Lean](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/) goes down a function a case holds, or a structure's field applied, and accepts the induction beside a `partial` definition that builds such a tree without end. F\* proved `False` by the rule ([2069](https://github.com/FStarLang/FStar/issues/2069)) through an encoding that lost the levels: with them, its report says, no function returns itself.

## Goal

What a function answers is no larger than the function, in the one reading of sizes both checkers ask. The fold, the induction and the described type are accepted by both. An arm whose equalities make a value smaller than itself is one no value reaches, for both.

## Settled

- **The rule is of functions, wherever they stand.** A field is below its record and a payload below its case already, so a function's answer is below whatever holds the function.
- **Why it holds.** A function's rank is the least that none of its answers exceeds. Two functions that answer alike have one rank, so what lies below is an answer and never what the function's text holds: `(_: Empty) => a` answers nothing. A function that took itself, or what holds it, would need its type to range over itself, which levels refuse before a size is asked. A proof counts nothing in a datum's rank and keeps a scale of its own, by what it proves, so no equation between two propositions moves a datum's; and a cast moves the rank of no datum.
- **A loop keeps its condition.** A recursion not shown to end still answers a type that has a value, which is what makes the rule safe: a family whose every value holds another of its own has none.
- **The arm.** The two sides of an equality are one value, a value is larger than each part it holds, and what is read from a value, a field, an answer, an element, a difference or a quotient, is no larger than it. So a round of these with one smaller step in it holds of no value. It is asked once an arm's equations are solved, of every equality in force and of each equation left standing, and of data alone, since a proof that holds a proof is one with it. A variable met against a value that holds it is the shortest such round, so this is the cycle rule, stated once.
- **No equality is followed to read another.** Each side is read with every equation withheld, and the order joins them. Read through one another, two facts that lead round spend the budget in the very check that looks for them.

## Rejected

- **Only where the function answers the family, or one declared with it.** It refuses the fold a field deeper, over a pair, an `Option`, a structure of functions, a list of them and a parameter. It asks which families were declared together, which no declaration states. And it adds a reading of declared types to the trusted base, where the rule takes one away.
- **Only a function a case handed out by name**, the set of names both checkers keep for a proposition's case today: a field's function is as much below the record.
- **Leaving the arm to the budget.** Nothing false is accepted by it, but the report names a cost where the arm has no value.

## Stages

1. **An arm whose equalities make a value smaller than itself is never taken**, in the one unifier both checkers run, in place of its cycle rule. Check: over a field, a tuple's half, an answer, an element, a difference, an equation left standing, and two facts that lead to one another, the arm may be left out, and a claim in it is told that the arm is never taken. An arm some value reaches is asked for still, and a round through a proof stands. The cycle rule's tests hold as they are. [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) states it, and the charter on an arm left out by a clash is restated.
2. **What a function answers is no larger than the function**, and the set of names a proposition's case hands out is gone from both checkers. Check: every program above accepted by both. Refused still: a loop that builds a `W`, `node` rebuilt around the same answer, and a function handed the value that holds it. `/std` and `programs/` are unchanged, and the library's `check` costs what it did. The decision's paragraph on the leaf, its sentence on Agda and Lean, the reference's list of what is smaller than an argument, the documents of the modules it touches, and [Strict positivity, modulo polarity](../../design/theory/strict-positivity-modulo-polarity.md) on a record that holds itself through a function's result are restated, and a charter is filed on what both checkers newly accept.

## Verification

The tests of `curios-analysis`, `curios-cert` and `curios-elab`, and of `curios` those of its rules, its recursions and what is dropped unread; `/std` and `programs/` unchanged.

## Retirement

Both checkers accept `fold`, `ind` and the described type, and leave out the arm. The two decisions state the two rules. This file is deleted.
