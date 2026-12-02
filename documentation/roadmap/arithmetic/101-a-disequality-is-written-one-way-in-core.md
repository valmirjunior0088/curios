# A disequality is written one way in Curios/Core

This breaks today: `Flt/neq(x, y)` and `Bool/not(Flt/eql(x, y))` are one at every value, and `refl` is refused of the two. [Syntax forms are closed, semantics extend by witness](../../design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md) has `a != b` be `Bool/not(a == b)` and rejects "a `neq` method beside `eql`", and `3ace98926` took out the method and the rows `Nat/neq` and `Int/neq`. Four intrinsics of Curios/Core that say the same were left: `BoolNeq`, `NatNeq`, `IntNeq` and `FltNeq` (`curios-core/src/intrinsic.rs`).

**Its next step is stage 1, a delivery nothing holds back.** Stage 2 removes a row nothing calls any more: `/std` writes `!=` where it named `Flt/neq`. Stage 3 is a design, put to the user before any of it is built.

## What is wrong today

Each answer below was taken at `de57b319a`, beside controls that answered as they should, and the first two again at `f402fea78`.

- **A true statement has no form a program writes.** `FltNeq` and the negation of `FltEql` are two intrinsics conversion does not hold one, though `Flt`'s model answers `neq` as the negation of `eql` (`curios-num/src/floating.rs`), a NaN included. No program reaches the first: `Flt/neq` is `unknown name` in `/std`, and `/sys/Flt/neq` is `internal name`, "`sys` is internal to the standard library".
- **`FltNeq` is a row of `/sys` nothing calls.** `/sys/Flt/neq` (`curios-prelude-build/src/sys_module.rs`) is no longer re-exported by `/std`, whose four calls of it, twice in `Flt/Env.crs` and once each in `Flt/rounded.crs` and `Flt/signals.crs`, write `!=`, which is `FltEql` negated.
- **`NatNeq` and `IntNeq` are made by conversion and a signature alone.** No row names either: `Nat/neq(x, y)` is refused, since "`/std/Nat` has no `neq`", and `Int/neq` the same. `dual_comparison` turns a negated equality into one (`curios-core/src/reduce/intrinsic.rs`), `LinearViews::respell` writes one (`curios-core/src/linear.rs`), the elaborator's search for a bound states its goals with one (`curios-elab/src/entailment/facts.rs`), and `IntNeq` is the bound `Int/div` and `Int/rem` state (`curios-core/src/intrinsic/signature.rs`). The decision's rationale has conversion hold "`Bool/not(a == b)` one proposition with `a != b` at `Nat` and `Int`", which is now a sentence about these two intrinsics and about nothing a program writes.
- **`BoolNeq` is made by nothing** but the reader of Curios/Core's text, by reading.
- **What the four cost.** Tests left out, 45 lines of `curios-core` and 6 of `curios-analysis` name one of them: signature rows, reduction arms, the algebra's rows, the totality guard's reading of `NatNeq`, positivity and the case equations' key. Curios/ANF has all four, made by erasure alone.
- **Curios/CPS keeps its own, as decided.** It folds a negated comparison on a total order into the inverse comparison after erasure (`fold_negated_comparisons`, `curios-cps/src/optimize/negated.rs`), which makes its `NatNeq` and `IntNeq`. It folds no comparison of `Flt`, for a reason that holds of the order's comparisons and not of equality, whose negation is exact.

## Stage 1: `BoolNeq` goes

The intrinsic is taken out of Curios/Core and Curios/ANF.

**Check.** Nothing but text that names it changes its answer, and `/std`'s images are the bytes they were but for what their format states of the intrinsics.

## Stage 2: `FltNeq` goes, with its row

`/sys/Flt/neq` and the intrinsic are taken out, and Curios/CPS folds the negation of `FltEql` into a `FltNeq` of its own, so the four calls `/std` writes as `!=` compile to the comparison they compiled to while they named `Flt/neq`.

**Check.** Each of the four callers compiles to the comparison it compiled to while it named `Flt/neq`.

## Stage 3: a design for `NatNeq` and `IntNeq`

A bounded investigation in a scratch tree. Nothing lands from it. It ends in a design, or in the reason there is none.

- **The question.** Do the comparison views read and write `xor(eql, true)` themselves, the algebra's relation `Unequal` standing as it is, so that neither intrinsic is a form of Curios/Core?
- **A first step by itself.** `Int/div` and `Int/rem` state their bound as the form `d != +0` already comes to. It shows whether any verdict moves before the rest is tried.
- **Limits.** Both checkers align comparisons through these forms, and a case equation is keyed by its spelling: each verdict of `/std` that moves is named and argued. Curios/CPS keeps its fold.
- **Evidence.** `/std`'s images, the tests of the bound search, and the law suite, from a prototype.

## Stage 4: build what was approved

**Check.** Curios/Core has no intrinsic for a disequality. A bound stated with `!=` and one stated with `Bool/not` of `==` are one term. The decision's rationale says what conversion then holds.

## Not known

- Whether another reader needs a disequality as a head of its own: `Term`'s head tags give `BoolNeq`, `NatNeq` and `IntNeq` one each.
- Whether a term holding one of the four reaches an archive, and so what a stage does to the images' format.
- Whether stage 3 moves any verdict of `/std`.
