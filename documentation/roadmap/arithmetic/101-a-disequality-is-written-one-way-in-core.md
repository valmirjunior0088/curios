# A disequality is written one way in Curios/Core

This breaks today: `Flt/neq(x, y)` and `Bool/not(Flt/eql(x, y))` are one at every value, and `refl` is refused of the two. [Syntax forms are closed, semantics extend by witness](../../design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md) has `a != b` be `Bool/not(a == b)` and rejects "a `neq` method beside `eql`", and `3ace98926` took out the method and the rows `Nat/neq` and `Int/neq`. Four intrinsics of Curios/Core that say the same were left: `BoolNeq`, `NatNeq`, `IntNeq` and `FltNeq` (`curios-core/src/intrinsic.rs`).

**Its next step is stage 1, a delivery nothing holds back.** Stage 2 is settled with the session that has `prelude/100`, where `Flt` already drops its `neq`. Stage 3 is a design, put to the user before any of it is built.

## What is wrong today

Each answer below was taken at `de57b319a`, beside controls that answered as they should.

- **A true statement is refused at `Flt`.** `Eq()(Flt/neq(x, y), Bool/not(Flt/eql(x, y)))` by `refl` is refused, the two sides being two intrinsics conversion does not hold one. With the negated equality on both sides it is accepted, and so is the statement itself at two literals. `Flt`'s model answers `neq` as the negation of `eql` (`curios-num/src/floating.rs`), a NaN included.
- **`FltNeq` is a row of `/sys`.** `/sys/Flt/neq` (`curios-prelude-build/src/sys_module.rs`) is called by `/std` four times, twice in `Flt/Env.crs` and once each in `Flt/rounded.crs` and `Flt/signals.crs`.
- **`NatNeq` and `IntNeq` are made by conversion and a signature alone.** No row names either: `Nat/neq(x, y)` is refused, since "`/std/Nat` has no `neq`", and `Int/neq` the same. `dual_comparison` turns a negated equality into one (`curios-core/src/reduce/intrinsic.rs`), `LinearViews::respell` writes one (`curios-core/src/linear.rs`), the elaborator's search for a bound states its goals with one (`curios-elab/src/entailment/facts.rs`), and `IntNeq` is the bound `Int/div` and `Int/rem` state (`curios-core/src/intrinsic/signature.rs`). The decision's rationale has conversion hold "`Bool/not(a == b)` one proposition with `a != b` at `Nat` and `Int`", which is now a sentence about these two intrinsics and about nothing a program writes.
- **`BoolNeq` is made by nothing** but the reader of Curios/Core's text, by reading.
- **What the four cost.** Tests left out, 45 lines of `curios-core` and 6 of `curios-analysis` name one of them: signature rows, reduction arms, the algebra's rows, the totality guard's reading of `NatNeq`, positivity and the case equations' key. Curios/ANF has all four, made by erasure alone.
- **Curios/CPS keeps its own, as decided.** It folds a negated comparison on a total order into the inverse comparison after erasure (`fold_negated_comparisons`, `curios-cps/src/optimize/negated.rs`), which makes its `NatNeq` and `IntNeq`. It folds no comparison of `Flt`, for a reason that holds of the order's comparisons and not of equality, whose negation is exact.

## Stage 1: `BoolNeq` goes

The intrinsic is taken out of Curios/Core and Curios/ANF.

**Check.** Nothing but text that names it changes its answer, and `/std`'s images are the bytes they were but for what their format states of the intrinsics.

## Stage 2: `FltNeq` goes, with its row

`/sys/Flt/neq` and the intrinsic are taken out, `/std`'s four calls write the negated equality, and Curios/CPS folds the negation of `FltEql` into a `FltNeq` of its own, so the program compiled is the one it was. Whether this is `prelude/100`'s own work or follows its landing is asked of the user first.

**Check.** The statement above is `refl` of one form. Each of the four callers compiles to the comparison it compiled to.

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
