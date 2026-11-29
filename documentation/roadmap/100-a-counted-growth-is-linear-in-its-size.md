# A counted growth is linear in its size

[Every stage but reduction costs the graph it is handed](../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md), and every growth `growth_slopes` counts (`xbench/src/measurements/growth.rs`) is now held to `HELD_SLOPE` by its own assert. The next step is the retirement, a sitting of `growth_slopes` holding them.

## What is wrong today

- No sitting of `growth_slopes` has held every growth yet: its record over the compiler of `a6ac3aa7b` (`xbench/records/growth_slopes/01.toml`) reads three growths' looks past `HELD_SLOPE` at erasure, `Lets`, `Values` and `Lambdas`, each since made linear.

## Goal

Every growth `growth_slopes` counts is held to `HELD_SLOPE` in every stage, its looks linear in its size, and `UNHELD` is empty.

## Decided

- No wider grid: a profile of a growth's steepest stage at two sizes names its cause, and the three sizes `growth_slopes` reads already tell a square from a linear growth with room for a logarithm.
- Allocations and bytes move with the keys a run draws, so the measurement holds them to nothing; the squares it records in them are filed apart, as uncertain entries of [surface's findings](surface/000-findings.md) and [compilation's](compilation/000-findings.md).
- An application whose head is a literal lambda applied in full is erased as the `let` it is: each parameter bound to its argument as a `let` binds its value, the body walked at the application's type, no type of the head asked, as GHC's simplifier and Lean's LCNF reduce a redex to a `let`.
- Erasability is the eraser's, remembered per type beside the types it reads and dropped where they are, and a walk past a function type's parameters files every codomain it passes with the one answer its end decides.

## Open

- Whether a value's evaluation where its unit is erased (`evaluate_item`, `curios-erase/src/evaluated.rs`) also pays for the values before it: a profile reads its time growing where it reads no look; read again at the retirement, and filed where it holds.

## Verification and retirement

Retired once `UNHELD` is gone, every growth held by a sitting of `growth_slopes`.
