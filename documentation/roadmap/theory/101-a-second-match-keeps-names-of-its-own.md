# A second match keeps names of its own

A match on a variable that something other than an arm on it says the case of is rebuilt with another term's names in place of its own, and the size order holds those names below the other term alone. So a correct recursion is refused, or stands for nothing in a type, and what decides it is the order of two matches, or whether an arm that never runs is written. Nothing false is accepted, and nobody is known to have met it outside our own probes. The next step is a delivery.

## What is wrong today

**The order of two matches decides.** Seen on 2026-12-27 by `run`, with `Vect` indexed by its length, `nought(n: Nat) -> Vect(n)`, and `Le` with `zero(n): (0, n)` and `succ(m, n, Le(m, n)): (m + 1, n + 1)`:

```text
let low(n: Nat, v: Vect(n)) -> Le(n, n) =>
    match v
    | nil() => Le/zero(0)
    | cons(k, r) => match n | m + 1 => Le/succ(m, m, low(m, nought(m))) end
    end;
```

is refused, "`low` is not shown to end". Accepted with the two matches exchanged. `cons` solved `n` to `k + 1`, so the match on `n` is rebuilt with `k` for `m`, and nothing says that `k` is below `n`. Since b89da68bdc.

**An arm that never runs decides.** Seen on 2026-12-27 by `run`, over `induct T: Type | leaf() | node(sub: T) end` and `struct S(y: T): pub Type { x: T, e: Eq()(x, y) }`:

```text
let f(y: T, s: S(y)) -> Nat =>
    let x = s.x;
    let refl() = s.e;
    match x
    | leaf() => 0
    | node(a) => match y | node(b) => f(b, S { x = b, e = Eq/refl() }) + 1 end
    end;
```

is kept folded, "its recursion does not descend". With `| leaf() => 0` written in the inner match it descends. Left out, the match is rebuilt with `a` for `b`, and `a` is below `x` and not below `y`.

**A match that keeps its names is refused where it is unfolded.** Seen on 2026-12-24, and on 2026-12-27 again, by `run`, over `let same(n: Nat, m: Nat, e: Eq()(n, m)) -> Bool => n == m;`:

```text
let both(n: Nat, v: Vect(n), s: Str, t: Str) -> Bool =>
    (match v | nil() => true | cons(k, r) => same(n, k + 1, Eq/refl()) end) && s == t;
```

Under `v: Vect(y + z)` and `p: Holds(both(y + z, v, s, t))`, `prove()` is refused at `Holds(s == t)`. Accepted with a variable for `y + z`. The arm checks by solving `n`, and unfolding puts a sum there, which no arm solves.

## Context

- **`read_case`** (`curios-elab/src/elaborate/match_.rs`) says what a scrutinee is known to be. It takes the names of an arm on the same term (`names_around`), and where there is none, the parts the scrutinee stands as. `known` reduces the scrutinee besides, where an arm is left out. `name_parts` and `at_parts` then write the arm at those parts, and the match is gone.
- **Their comments argue the cases one by one.** An arm on the same term lends its names, which the size order holds below that term. An arm on another term that is the same value lends none, since a recursion that ends at the match's own name would not at theirs. [The decision on arms](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) rejects those names for the same reason. The two programs above get them all the same, one through what an index solved and one through what the scrutinee computes to.
- **The size order reads nothing an index solved** (`refined_by_arm`, `curios-analysis/src/totality/grade.rs`), because a solution is an equation conversion concluded, and between proofs conversion holds any two equal. That stays.
- **The convoy** (`curios-elab/src/elaborate/match_/convoy.rs`) already writes a match on an equation as a function applied on the spot.
- **`open_layer`** (`curios-elab/src/typing.rs`) opens a call for the prover by putting its arguments into the body. `opened` (`curios-elab/src/entailment/rewriting.rs`) puts for a call what it computes to.

**The attempt that was lost.** On 2026-12-27 every such match was given its own names, each held equal to the outer arm's. It accepted `f` and refused this, which is accepted today:

```text
let g(n: Nat) -> Nat =>
    match n | 0 => 0 | k + 1 => match wrap(k) | some(j) => g(j) + 1 end end;
```

with `let wrap(n: Nat) -> Option(Nat) => Option/some(n);`. `wrap(k)` is a call, which the size order holds below nothing of `n`, so `j` is below `n` only as `k`. The attempt gave one answer to two cases: a variable, whose parts are below it, and a call, whose parts are below nothing useful.

## Goal

Writing an arm that never runs, or exchanging two matches, does not decide whether a recursion ends. The certifier takes no new rule.

## Settled

- **A match on a variable, or on a field read off one, keeps its own names** where its case is known from anything but an arm on it. It is written as a function applied where it stands:

  ```text
  ((x: Nat, e: Eq()(k + 1, x)) =>
      match x | 0 => match e end | m + 1 => match e | refl() => body end end)(n, Eq/refl())
  ```

  `m` is below `n`, and `e` makes it `k`. An arm left out is the one `e` rules out. Written by hand for `low`, both checkers accept it, and at `low(n, v)` in the same form it is refused.
- **An arm on the same term still lends its names.** They are below that term already.
- **A match on a call still takes the parts**, so `g` stands.
- **What unfolds a call keeps the match under its own variable**: `((n: Nat, w: Vect(n)) => match w | … end)(y + z, v)`, and never a value put into it. `Bool/and/second` at that term was accepted by both checkers on 2026-12-26.

## Open

- **Which of two equal names a recursive call hands on.** The rule above settles `f` and may lose its mirror, where the recursion is on the term matched first:

  ```text
  struct R(x: T): pub Type { y: T, e: Eq()(x, y) }
  let h(x: T, r: R(x)) -> Nat =>
      let refl() = r.e;
      match x
      | leaf() => 0
      | node(a) => match r.y | node(b) => h(b, R { y = b, e = Eq/refl() }) + 1 end
      end;
  ```

  Three answers. **The name as written**: the author writes `a` there, as they must today once the arm is written. **The elaborator tries the other name** in a recursive call where the group does not descend: both are in scope, and the certifier checks what is handed on. **The size order reads both**: a rule of the trusted base over what conversion concluded. The first is recommended, with the second only if stage 4 finds a program that needs it.
- **What it costs.** The match is tested again at run time, and a call whose second value is a variable no longer computes past it. Stage 2 counts the matches of `/std` it reaches.

## How others answer it

- **Lean** removes the variable. [`subst`](https://github.com/leanprover/lean4/blob/v4.26.0/src/Lean/Meta/Tactic/Subst.lean) looks at the right side of the equation first, so of two variables the right one goes and the left one's name stands everywhere. Rejected here: an arm's text is checked as its author wrote it.
- **Rocq's** [`subst`](https://github.com/rocq-prover/rocq/blob/V9.1.0/doc/sphinx/proofs/writing-proofs/equality.rst) does the same for the variable its author names.
- **Agda** ranks variables by where they come from, and solves a dot pattern or an implicit one before one that was written ([`ChooseFlex`](https://github.com/agda/agda/blob/v2.8.0/src/full/Agda/TypeChecking/Rules/LHS/Problem.hs)). Its termination checker runs without dot patterns and again with them where that fails, which is the third answer above. It was repaired in [#4606](https://github.com/agda/agda/issues/4606), [#7346](https://github.com/agda/agda/issues/7346) and [#8699](https://github.com/agda/agda/issues/8699), the first two of them proofs of the empty type.

## Rejected

- **Every match given its own names**: refuses `g`, as above.
- **The solution written into the arm, or bound at its head by a `let`**: changes every program with such an arm, leaves a closed scrutinee refused, and may break a recursion on the solved name.

The decision on arms sets aside the function form for an arm left out past `some(half(n))`, as three hundred lines for what a `let` says. That is a call, and stays so. Here the scrutinee is a variable, and no `let` says it.

## What it does not reach

- **A value that is closed and no constructor written in place.** Nothing is solved there and no equation is recorded (`records_case_equation`, `curios-analysis/src/case_equation.rs`), so a proof its arm rests on what was matched is shown by nothing. With `let both(o: Option(Nat), k: (Bool) -> Bool, s: Str, t: Str) -> Bool`, whose arm `some(w)` of `match o` applies `(x: Option(Nat), e: Eq()(o, x)) => match x | none() => true | some(u) => let r: Eq()(w, u) = match e | refl() => Eq/refl() end; match r | refl() => w == u end end` to `o` and `Eq/refl()`, `prove()` at `Holds(s == t)` is accepted for a variable `o` and for `Option/some(3)`, and refused for `wrap(3)`, "`w` and `3` differ", seen with the compiler built from `689a8231ab`. Control: accepted for both with `match o | none() => true | some(u) => w == u end` in the arm, which holds no proof. The comment on that rule, that it costs nothing a program needs, holds of what a program computes and not of such a proof.
- **A goal that names the index.** It still names it in the arm, so such a match stays refused once unfolded. What answers that is a motive, which [An arm learns what its index equations say a step at a time](../arithmetic/100-an-arm-learns-what-its-index-equations-say-a-step-at-a-time.md) rejects for the match as written.
- **A conjunction found only by reducing the whole statement**, where no call was opened, is not covered by the first stage.

## Stages

1. **What unfolds a call keeps the match under its own variable**, in `open_layer`'s callers in the prover and in `rewriting.rs`. Check: `both` at `y + z`, and the same with a false `s == t` refused. First, since the next two write more matches of this form. One commit.
2. **A match on a variable an index solved keeps its names.** Check: `low` in both orders; `low(n, v)` refused in both; the matches of `/std` it reaches, counted; `an_arm_a_value_computes_past_is_left_unwritten` and the suites of `payload_refinement.rs` unmoved. One commit.
3. **An arm left out over a variable is the same form.** Check: `f` with the arm written and left out, `y` matched first and second; `g` in both forms as today; the row `/called` unmoved. The decision then states one rule where it states two. One commit.
4. **The mirror `h` is decided**, by the first answer above or the second. One commit at most.

## Verification

The programs above in both checkers, each with its control; the suites under `matching/`, `rules/totality*`, `rules/coverage.rs` and `rules/index.rs`; `/std` rebuilt, with no definition newly kept folded.

## What it stands on

- **[What an arm's facts make equal together is worked out by the elaborator](100-what-an-arms-facts-make-equal-together-is-worked-out-by-the-elaborator.md)**, for stage 1: its work adds `entailment/rewriting.rs` and `hypotheses.rs`, and changes `convoy.rs`. It does not touch `match_.rs`.
- **[A loop is accepted where its own text shows a value](../soundness/103-a-loop-is-accepted-where-its-own-text-shows-a-value.md)**, for the refusals' words alone: its work changes what is said of a recursion not shown to end. It does not touch `match_.rs` either.

## Retirement

The three entries go with their stages. The decision on arms keeps the rule and `g`'s reason, and this file is deleted.
