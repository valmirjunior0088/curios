# A recursion goes down through a function its data holds

An ordinary program is refused: the fold over data whose cases hold functions, such as a question beside what to do with its answer, where the fold answers a type its caller chooses. No induction over such data is accepted either. **Its next step is stage 1, a bounded investigation.**

## What is wrong today

Run on 2026-12-28 at `152bb404ae`. This only runs, and is refused:

```crs
use /std/{Str}

induct Ask(A: Type): Type | done(A) | ask(Str, (Str) -> Ask(A)) end

def fold(@A: Type, @B: Type, p: Ask(A), done: (A) -> B, ask: (Str, (Str) -> B) -> B) -> B =>
    match p | done(a) => done(a) | ask(q, go) => ask(q, (s) => fold(go(s), done, ask)) end;
```

- **A fold is refused where its answer's type is its caller's to choose**, the one above: "`fold` is not shown to end, and no value of what it answers, `B`, was found". With `ask(Str, Ask(A))` it is accepted. What makes it stand is a parameter of type `B` that nothing reads.
- **No induction is accepted.** Over `induct T: Type | leaf() | node(f: (Nat) -> T) end`, one step of `ind(P, l, n, t)`, `node(f) => n(f, (k) => ind(P, l, n, f(k)))`, is refused in the same words. With `node(T, T)` it is accepted. A walk that takes a proof beside the tree goes down by the proof, `h: Fin(t)` over `induct Fin: (T) -> Prop | end_(): (T/leaf()) | all(f: (Nat) -> T, each: (n: Nat) -> Fin(f(n))): (T/node(f)) end`, for whoever builds each tree with its `Fin`.
- **A type described by such data is refused.** `induct V(c: Code): Type | intro(Decode(c, V(c))) end` is accepted where `Decode` goes down a `rest: Code`, and is "not strictly positive" where a case of `Code` holds `(A) -> Code`, since `Decode` is not shown to end and nothing unfolds it.

## Context

- **The rule and its reason.** A function a datum holds is a leaf of [the size order](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md), since a function that loops may have built it: with `def wrap(n: Nat) -> T => T/node((k) => wrap(n))`, a walk down `wrap(0)` never returns.
- **What the reason was for is refused by another rule.** It kept out a `walk(w: W) -> False` over `induct W: Type | node((Nat) -> W) end`, called on a `W` a loop builds. That loop is refused now, a recursion not shown to end answering a type that has a value, and `W` has none.
- **What is left of the reason is given up elsewhere.** `def at(g: (Nat) -> Nat) -> Nat => g(0)` is shown to end, and does not return where `g` loops.
- **Where it is read.** An application of a payload in `Grader::payloads` reads as the payload (`curios-analysis/src/totality/grade.rs`), which is filled for a family at `Prop` alone, and `payload_measures` (`curios-analysis/src/totality/measure.rs`) says what each payload is measured by. Both checkers ask the one reading.

## Goal

What a function held by a case answers is below that case, at the least where it answers the family being declared, or one declared with it. The fold, the induction and the described type above are accepted by both checkers.

## Settled

- **The narrow rule, at the least.** The function's answer, given all its arguments, is the family as its declaration writes it, or one declared with it.
- **A loop keeps its condition.** A recursion not shown to end still answers a type that has a value, which is what makes the rule safe. [Lean](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/) has both, and accepts the induction beside a `partial` definition that builds such a tree without end.

## Open

- **How wide the rule may be.** A function that answers a list of the family, `node((Nat) -> List(T))`, or a type put for a parameter, `node(Step(T))` over `step((Nat) -> R)`, is left a leaf by the narrow rule. The reason for narrowing it was a payload that quantifies over every proposition, `c(f: (P: Prop, P) -> P)`, and hands back the value that holds it. That reason is of a `Prop` that is no more: [a proposition is sized](../../design/theory/prop-is-strict-proof-irrelevant-and-definitionally-k.md), and the walk down `c` is refused today at its level. F\* proved `False` by reading every function's answer as below the function ([2069](https://github.com/FStarLang/FStar/issues/2069)), through an encoding that lost the levels: with them, its report says, no function returns itself. What is to be known is whether both checkers keep the levels wherever a size is compared, two instances of one definition among them.
- **Whether the function may stand a field deeper**, in a tuple or a structure the case holds, `ask({q: Str, go: (Str) -> Ask(A)})`. A field applied is read no further today.

## Stages

1. **What the order rests on is stated, and who reads its verdict is listed.** One rank for a datum that holds functions, the same whatever family and constructor built it, since [two data over the same parts are of one size](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md); that what lies below is an application of the function and never what its text holds, since two lambdas that answer alike may be one, `(_: Empty) => a` and `(_: Empty) => b` for any `a` and `b`; what a proof's rank makes of the same function; what a cast between a family and a function type does to it; and how wide the rule may be. And each reader of a recursion shown to end, the drop of an unread call and what is computed while a program compiles among them, held to a value a loop built. It ends with the paragraph the decision will hold and one program for each premise, or with a program that proves `False` or that loops while it compiles, which goes to the user.
2. **The rule, in the one reading both checkers ask.** Check: the three programs above accepted, beside neighbours that stay refused: a loop that builds a `W`, the walk down `c`, and stage 1's programs. The library's `check` costs what it did. The decision's paragraph on the leaf, its sentence on Agda and Lean, and the reference's list of what is smaller than an argument are restated, and a charter is filed on what both checkers newly accept. So are the other places that give today's reason: the head of `curios-analysis/src/totality.rs`, `Tag::Datum` and `Tag::Proof` in `shape.rs`, the projection in `grade.rs`, and [Strict positivity, modulo polarity](../../design/theory/strict-positivity-modulo-polarity.md) on a record that holds itself through a function's result, whose refusal stands on eta.

## Verification

The tests of `curios-analysis`, `curios-cert` and `curios-elab`, and of `curios` those of its rules, its recursions and what is dropped unread; `/std` and `programs/` unchanged.

## Retirement

Both checkers accept `fold`, `ind` and the described type. The decision states the rank and the rule at the width stage 1 found. This file is deleted.
