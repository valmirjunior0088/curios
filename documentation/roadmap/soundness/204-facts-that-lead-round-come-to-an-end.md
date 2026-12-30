# Facts that lead round come to an end wherever the circle runs

A reduction that comes back to a term an arm's fact answered is stopped, but only within one run of the weak-head loop: a circle through a run inside a run, or through one run after another, is followed until the budget is spent. So a correct program is refused, and the report says "budget spent" and not that two facts of the arm lead to one another. Nothing false is accepted, and nobody is known to meet it, since each program matches equations by hand. **Not refined yet.** The first step says it to the reader; what ends the circle is an investigation.

## What is wrong today

Each was shown on 2026-12-28 by `check --budget 1000000`, on `main` at `41313a107e`, over `down` the predecessor, `same` answering its argument, and `pick(k, x, y)` answering `x` at `0` and `y` past it. An arm of `match e | refl() => … end` assumes the equation `e` proves.

**Through a run inside a run.** With `p`, `q`, `r` and `s` pairs of `Nat`, under `a: Eq()(p.0, q.0 + k)`, `b: Eq()(r.0, s.0 + j)`, `c: Eq()(q, r)` and `d: Eq()(p, s)`, matched in that order, `Eq()(down(p.0), down(same(p.0)))` by `Eq/refl()` spends the budget. So it does under `a: Eq()(p.0, pick(k, q.0, 0) + w)` and `c: Eq()(p, q)`, in the arm `0` of `match k`. Controls: each is accepted without its last proof, and the second with `match k` around the two proofs. Values satisfy the hypotheses of both, so each claim holds.

**Through a form that names a proof alone**, in an arm no value reaches. With `cast(x, y, e: Eq()(x, y), v)` answering `v` under a match on `e`, and `first` a pair's first half or `0`: under `e: Eq()(3, 4)` and `a: Eq()(p.0, first(cast(3, 4, e, Option/some((5, 5)))) + k)`, then `match cast(3, 4, e, Option/some((5, 5))) | some(x)`, then `Eq()(x.0, s.0 + j)` and `Eq()(p, s)`, `Eq()(p.0 + 0, p.0)` spends the budget. Controls: accepted without the last proof, and `Eq()(p.0 + 1, p.0)` refused.

**Through one run after another.**

```text
def r(n: Nat, t: Nat) -> Bool => match n | 0 => t < 3 | m + 1 => r(m, t) end;
def at(n: Nat, t: Nat) -> {Bool, Nat} => (r(n, t), 0);
def one(b: Bool) -> Nat => match b | true => 1 | false => 0 end;
def two(b: Bool) -> Nat => match b | true => 1 | false => 0 end;
```

Under `a: Eq()(p.0, r(n, 5))` and `c: Eq()(p, at(n, 5))`, `Eq()(one(r(n, 5)), two(r(n, 5)))` by `Eq/refl()` spends the budget, and at five times the budget it takes four times as long. The two facts together say that `r(n, 5)` is `r(n, 5)`, which computing says already. Controls: accepted in a fifth of a second without `a`, with `r(n, 2)` in `a`, and over a parameter `k: (Nat) -> Bool` in place of `r(n, _)`.

**Through a value and a part of it.** Shown on 2026-12-29 on `main` at `d1a1bec195`.

```text
struct S(A: Type): Type { q: Nat, t: A }
induct T: Type | leaf() | node(S(T)) end
def size(t: T) -> Nat => match t | leaf() => 0 | node(r) => size(r.t) + 1 end;
```

Under `s: S(T)` and `h: (r: S(T)) -> Eq()(s, r)`, in the arm `node(r)` of `match s.t` and past `match h(r) | refl()`, the two facts say that `s.t` is `node(r)` and that `r` is `s`, so `size(s.t)` goes round without end: `Eq()(size(s.t), size(r.t) + 1)`, which holds there, spends the budget. Control: the arm is accepted without that claim. No value reaches it.

**Through a value that holds itself.** Shown on 2026-12-29 on `main` at `186bc0f07f`, over the same `S` and `T`: `def f(b: S(T), d: S(T), y: S(T), h: Eq()(T/node(S { q = b.q, t = d.t }), d.t), k: Eq()(y.t, d.t), l: Eq()(d, b)) -> Nat => match h | refl() => match k | refl() => match l end end end;` has no answer in 20 s, and its time grows with the budget: it is told its missing arm in 0.1 s at 100,000 and in 0.5 at 300,000. Controls: 0.3 s without `k`, and `match h end` is accepted at once, since no value reaches past `h`. So it is one structure further in: over `struct D(A: Type): Type { in: S(A), n: Nat }` and `induct T: Type | leaf() | deep(D(T)) end`, `def f(a: S(T), d: D(T), h: Eq()(a.t, T/deep(D { in = S { q = a.q, t = a.t }, n = 0 })), k: Eq()(d.in.t, a.t)) -> Nat => match h | refl() => match k end end;` is told its missing arm in 33 s, with the compiler of `da16344240`. Controls: 0.1 s without `h`, and 0.2 s where the structure `h` names holds `e.t` of another `e: S(T)` in place of `a.t`.

## Context

- **Two rules end a circle today**, both in [Case equations and their key](../../design/soundness/case-equations-and-their-key.md): an answer by a reduced spelling is final, and a run that comes back to where it was takes no equation's answer more. Each is held by one run of `weak_head` (`curios-rules/src/weak_head.rs`), and `force` and a settlement each begin another.
- **`recorded_equation`** (`curios-rules/src/case_equation.rs`) leaves out an equation whose value always reads its key, and names two ways round it leaves to the budget: a value read through its key by way of another equation, and by way of a form an arm may answer. Refusing the first would lose what an arm that takes `p.0` for `0` says of `q.0`.
- **Both checkers run the same circle**, so a rule that ends it is in the trusted base, and nothing the elaborator writes spares the certifier. The elaborator meets it first, holds the facts in force, and is the one that reports.
- Each checker's budget is what ends the circle now, but for one the solutions of a match on an equation make ([findings](000-findings.md)), so nothing here is needed for either to stop.

## Goal

A program is refused for its budget where it asks for more work than the budget holds, and never because two facts of an arm lead to one another. Where they do, and no answer is found, the report names the two facts.

## Rejected

- **Leaving the second fact out**: what an arm that takes one side for a constructor says of the other is lost, and programs are accepted by it now.
- **Taking an answer wherever it is another term than the form asked about**: two equations spelled as each other's values trade it until the budget runs out, as the decision above records.
- **A larger budget**: the work has no end.

## Stages

1. **The report names the facts.** Where a budget is spent with equations in force, two of them whose values name one another's keys, as written or once reduced, are named beside it, with "each is worked out through the other". It touches the elaborator alone, and accepts nothing more. Check: the four programs say so, and a budget spent under one fact, or under two that do not meet, says nothing of them.
2. **An equation that says only what computing says is settled as having no spelling**, as one whose key reduction refuses is already, in both checkers. No answer is lost with it. It accepts the program of `r`, and neither of the others; the claim with `r(n, 2)` on one side stays refused. It costs one reduction of the value at each settlement, to be counted over the library.
3. **Investigation: may what a run was answered be known to the runs inside it, and to the one after?** A circle through runs inside runs is one the inner run cannot see, since the term it comes back to is the outer one's. Kept by the runs under way, the terms answered are few; what is not known is whether a run may stop for an outer run's term without keeping an answer that depends on where it stopped, which the evaluation memos of both checkers would then hold. It ends with the rule and its argument, or with the statement that the budget is what ends this circle and stage 1 is what a reader has.

## Retirement

[Case equations and their key](../../design/soundness/case-equations-and-their-key.md) states what ends a circle through several runs, or that the budget does, in the bullet on a run that comes back to where it was; the sentence on two ways round in `recorded_equation`'s doc follows it, and this file is deleted.
