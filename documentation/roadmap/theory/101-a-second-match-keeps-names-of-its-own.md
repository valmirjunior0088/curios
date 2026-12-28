# A second match keeps names of its own

A match on a value whose case is already known is written as its arm, whose names become another term's, and the size order holds those below that term alone. So a correct recursion is refused, or stands for nothing in a type, and what decides it is the order of two matches, or whether an arm that never runs is written. Nothing false is accepted, and nobody is known to have met it: no match of `/std` or of `programs/` is of the kind. The next step is a delivery.

## What is wrong today

Each was seen on 2026-12-28 by `check`, with the compiler of `41313a107e`.

**The order of two matches decides.** With `Vect` indexed by its length, `nought(n: Nat) -> Vect(n)`, and `Le` with `zero(n): (0, n)` and `succ(m, n, Le(m, n)): (m + 1, n + 1)`:

```text
let low(n: Nat, v: Vect(n)) -> Le(n, n) =>
    match v
    | nil() => Le/zero(0)
    | cons(k, r) => match n | m + 1 => Le/succ(m, m, low(m, nought(m))) end
    end;
```

is refused, "`low` is not shown to end", with the arm `0` of the inner match written or left out. Control: accepted with the two matches exchanged. `cons` solved `n` to `k + 1`, so the match on `n` is written with `k` for `m`, and nothing says that `k` is below `n`. It is so too where an index solved the variable to a literal, or to a list or bytes with an element ahead.

**An arm left out decides.** Over `induct T: Type | leaf() | node(sub: T) end` and `struct S(y: T): pub Type { x: T, e: Eq()(x, y) }`:

```text
let f(y: T, s: S(y)) -> Nat =>
    let x = s.x;
    let refl() = s.e;
    match x
    | leaf() => 0
    | node(a) => match y | node(b) => f(b, S { x = b, e = Eq/refl() }) + 1 end
    end;
```

is kept folded, "its recursion is not shown to end, so no type unfolds it". Control: with `| leaf() => 0` written in the inner match it is shown to end. Left out, the match is written with `a` for `b`, and `a` is below `x` and not below `y`.

**An arm written decides.** With `let wrap(n: Nat) -> Option(Nat) => Option/some(n);` and `struct R(x: T): pub Type { y: T, e: Eq()(x, y) }`:

```text
let g(n: Nat) -> Nat =>
    match n | 0 => 0 | k + 1 => match wrap(k) | none() => 0 | some(j) => g(j) + 1 end end;

let h(x: T, r: R(x)) -> Nat =>
    let refl() = r.e;
    match x
    | leaf() => 0
    | node(a) => match r.y | leaf() => 0 | node(b) => h(b, R { y = b, e = Eq/refl() }) + 1 end
    end;
```

are both kept folded. Control: with `none()` left out of the one and the inner `leaf()` out of the other, each is shown to end. The arm left out is what has the elaborator compute the scrutinee, and write the match with `k` for `j` and `a` for `b`, which are below `n` and `x`.

## Context

- **`read_case`** (`curios-elab/src/elaborate/match_.rs`) says what a scrutinee is known to be. It takes the names of an arm on the same term (`names_around`), and where there is none, the parts the scrutinee stands as. `known` computes the scrutinee besides, where an arm is left out. `name_parts` and `at_parts` then write the arm at those parts, and the match is gone.
- **The size order reads nothing an index solved** (`refined_by_arm`, `curios-analysis/src/totality/grade.rs`), because a solution is an equation conversion concluded, and between proofs conversion holds any two equal. That stays.
- **`Settling::settle`** (`curios-elab/src/totality.rs`) finds whether a recursion is shown to end, once its bodies are elaborated and before anything reads what a member is worth.
- **`Demand::stood`** (`curios-elab/src/elaborate/module/demand.rs`) is one attempt at a declaration, which can be undone whole and made again.
- **The convoy** (`curios-elab/src/elaborate/match_/convoy.rs`) already writes a match on an equation as a function applied on the spot.

## Goal

Exchanging two matches, or writing an arm that never runs, does not decide whether a recursion is shown to end. No program accepted today is refused. The certifier takes no new rule.

## Settled

- **Today's form is written first**, and it stands wherever its recursion is shown to end.

- **Otherwise the declaration is elaborated again**, and only where a match in it can be written otherwise. In order:
  1. A match on a variable, or on a field read off one, keeps its own names where its case is known from anything but an arm on it. A match on a call is the arm the call computes to, whichever arms are written.
  2. Every match whose case is known or computed is its arm at the known parts.

- **A further attempt stands only where it is accepted and its recursion is shown to end.** Where none does, today's form stands, with today's report. A recursion that holds a goal is not tried again.

- **Names of its own are written as a function applied where the match stands**:

  ```text
  ((x: Nat, e: Eq()(x, k + 1)) =>
      match x | 0 => match e end | m + 1 => match e | refl() => body end end)(n, Eq/refl())
  ```

  `m` is below `n`, and `e` makes it `k`. Every arm at another case is the one `e` rules out, written or not.

- **What an earlier attempt read belongs to the declaration's record**, since which attempt stands follows from it: a recompile that lost it could keep what a whole build would not make.

## How others answer it

- **Agda** checks a recursion without the names an index solved, and again with them only where that fails, keeping the first answer where neither ends ([`withOrWithoutDotPatterns`](https://github.com/agda/agda/blob/v2.8.0/src/full/Agda/Termination/TermCheck.hs)). Its source conjectures that such a name "could be turned into actual splits", which is the function above. The second try has admitted a proof of falsity ([#4606](https://github.com/agda/agda/issues/4606)), since the checker trusts the names it reads. Here every attempt is a term, and the certifier grades the one that stands.
- **Lean** removes the variable. [`subst`](https://github.com/leanprover/lean4/blob/v4.26.0/src/Lean/Meta/Tactic/Subst.lean) looks at the right side of the equation first, so of two variables the right one goes and the left one's name stands everywhere. **Rocq's** [`subst`](https://github.com/rocq-prover/rocq/blob/V9.1.0/doc/sphinx/proofs/writing-proofs/equality.rst) does the same for the variable its author names. Rejected here: an arm's text is checked as its author wrote it.

## Rejected

- **Names of its own for every such match, at the first attempt.** `Eq/refl()` at `Eq()(n, k + 1)` is typed only while `n` is a variable an arm solved. Unfolded at `y + z` the match is ill typed, so `prove()` and an implicit argument found through the call lose programs they accept today, and `h` with its arm left out loses its descent.
- **The size order reading both names**: a rule of the trusted base over what conversion concluded.
- **The solution written into the arm, or bound at its head by a `let`**: it changes every program with such an arm, leaves a closed scrutinee refused, and may break a recursion on the solved name.

## What it does not reach

One recursion that needs a name of its own in one call and the outer name in another stays not shown to end: an attempt writes all its matches one way. Its author writes the outer name, which is in scope, and it is shown to end.

## Stages

1. **A recursion not shown to end is elaborated again**, with the arm a call computes to in place of its match, whichever arms are written. Check: `g` and `h` with every arm written; a version of each that loops, refused; no further attempt over `/std`, none of whose declarations moves; a recompile equal to a whole build where an edit moves which attempt stands, both ways. One commit.
2. **A second match under names of its own**, for a constructor, a number, a list and bytes. Check: `low` in both orders and with its `0` arm written, and `f` both ways; a literal, a list and bytes an index solved; two functions that call each other; an arm that never runs and calls its own function; a version of each that loops, refused; and the programs the first of the rejected forms loses, accepted. One commit.

## Verification

The programs above in both checkers, each with its control; the suites under `matching/`, `rules/`, `recursion/` and `bounds`; `/std` rebuilt, with no definition newly kept folded.

## Retirement

[An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) gains the rule, and what it rejects of another term's names is said of the first attempt. [A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md) says what a further attempt adds to the record. `g` leaves [What two facts say of one value together is written by the elaborator](102-what-two-facts-say-of-one-value-together-is-written-by-the-elaborator.md), and this file is deleted.
