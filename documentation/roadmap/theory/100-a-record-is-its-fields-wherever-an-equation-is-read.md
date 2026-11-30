# A record is its fields wherever an equation is read

A record is its fields wherever an equation is read: conversion projects both sides at a tuple and at a judged struct ([Conversion is one relation in both checkers](../../design/soundness/conversion-is-one-relation-in-both-checkers.md)), and index inversion takes a record literal apart and solves a field read ([An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)). What is left is the tuples' congruences under *What is wrong today*, which work as they stand. Stage 5 is a ready fix.

## What is wrong today

- **The proofs of a law at a tuple, where the witness is written.** `Eql`'s `eq` is written at each of the eight tuples of a field or more (`curios-prelude-build/std/Tuple.crs`) as a congruence over field variables in a helper, taking an equation for each field, applied at the projections, and `Ord`'s `eq` reads one too, `same1` to `same8`. Each helper becomes a `refl()` match on each field's equation and `Eq/refl()`.

## Stages

**5. What it simplifies.** The tuples' written witnesses lose their helpers. Check: `/std` builds and its tests pass.

## Verification and retirement

Stage 5's check, then `cargo xtask compiler lint`, `cargo xtask jig lint`, the suite and `cargo xtask docs build`. A literal against a neutral that is no variable, `(m, n)` against `g(c)`, solved field by field, has no consumer and is filed as a finding if it still has none. Once stage 5 lands, this file is deleted.
