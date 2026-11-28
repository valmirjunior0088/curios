# A counted growth is linear in its size

[Every stage but reduction costs the graph it is handed](../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md), and three growths' looks still grow past `HELD_SLOPE` in `growth_slopes` (`xbench/src/measurements/growth.rs`), all at erasure, while `UNHELD` still leaves two growths unheld whose looks no longer do. The next step is stage 1, a ready delivery.

## What is wrong today

- Read off `growth_slopes`' record over the compiler of `a6ac3aa7b` (`xbench/records/growth_slopes/01.toml`), a slope the second difference over the first across a growth's three sizes, its looks repeating over the record's groups: erasure's looks grow at 3.98 for nested `let`s (`Lets`), 3.97 for a family's values (`Values`) and 3.76 for curried lambdas applied in turn (`Lambdas`), their allocations at 6.36, 3.97 and 3.61. Every other growth's looks read at most 2.00 in every stage, `ChainedMatches` and `ProductCommuted` among them, which `UNHELD` still lists.
- `Values`: an item makes one constructor of a family it declares by making every constructor the family has and keeping the one named (`Item::constructor`, `curios-core/src/definitions.rs`), so each value's erasure, asking for its own constructor once (`Places::made`, which keeps what it made), makes all `n` of them, where [the decision this specification opens on](../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) reads a declaration a fact at a time, as `InductDecl::at` does.
- `Lambdas`: whether a value carries anything at run time is read past every parameter of its function type, to the type's end (`is_erasable`, `curios-erase/src/read.rs`), and an application asks it of its callee's type (`erase_apply`, `curios-erase/src/eraser/function.rs`), so a curried chain of `n` arrows applied in turn asks it of each partial application's type, the arrows that remain, and walks them again each time.
- `Lets`: an application asks the type of its head (`Eraser::type_of`, `curios-erase/src/eraser/typed.rs`), and a lambda's type is its body's under its binders (`lambda_type`), so each `(() => let x = …; tail)()` of a chain types the whole chain that remains. The walk then opens each `let` tail at locals of its own (`erase_let`, `curios-erase/src/eraser/walk.rs`), so no term it asks the type of at a level below is one the reading above filed, and the chain is typed again at every level.

## Goal

Every growth `growth_slopes` counts is held to `HELD_SLOPE` in every stage, its looks linear in its size, and `UNHELD` is empty.

## Decided

- No wider grid: a profile of a growth's steepest stage at two sizes names its cause, and the three sizes `growth_slopes` reads already tell a square from a linear growth with room for a logarithm.
- Allocations and bytes move with the keys a run draws, so the measurement holds them to nothing; the squares it records in them are filed apart, as uncertain entries of [surface's findings](surface/000-findings.md) and [compilation's](compilation/000-findings.md).
- An application whose head is a literal lambda applied in full is erased as the `let` it is: each parameter bound to its argument as a `let` binds its value, the body walked at the application's type, no type of the head asked, as GHC's simplifier and Lean's LCNF reduce a redex to a `let`.
- Erasability is the eraser's, remembered per type beside the types it reads and dropped where they are, and a walk past a function type's parameters files every codomain it passes with the one answer its end decides.

## Open

- Whether a value's evaluation where its unit is erased (`evaluate_item`, `curios-erase/src/evaluated.rs`) also pays for the values before it: a profile reads its time growing where it reads no look; read again once stage 3 lands, and filed where it holds.

## Stages

1. **What holds is held.** `ChainedMatches` and `ProductCommuted` dropped from `UNHELD`. Check: a sitting of `growth_slopes` holds them, its assert passing.
2. **Erasure's spans.** Each item's erasure, the entry's, a type reading past its memo and an erasability reading spanned, so a profile splits erasure's cost by item and by reading. Check: a profile of each growth below names its reading.
3. **A constructor made alone.** `Item::constructor` makes the one constructor named, through the one spelling `Made::constructors` makes each by. Check: a test that it makes each as `Made::constructors` does; `Values`' looks at erasure linear at two sizes, `Values` dropped from `UNHELD`.
4. **Erasability remembered.** Check: `Lambdas`' looks at erasure linear at two sizes, `Lambdas` dropped from `UNHELD`.
5. **An applied literal lambda erased as a `let`.** Check: `Lets`' looks at erasure linear at two sizes, `Lets` dropped from `UNHELD`, which is then empty and goes.

## Verification and retirement

Retired once `UNHELD` is gone, every growth held by a sitting of `growth_slopes`.
