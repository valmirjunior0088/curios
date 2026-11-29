# A record is its fields wherever an equation is read

A record is its fields wherever an equation is read: conversion projects both sides at a tuple and at a judged struct ([Conversion is one relation in both checkers](../../design/soundness/conversion-is-one-relation-in-both-checkers.md)), and index inversion takes a record literal apart and solves a field read ([An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)). What is left is the benefit: `/std`'s convoys and helpers under *What is wrong today*, which work as they stand, each becoming a `refl()` match for each field, as a proof about an inductive's payloads is written. Stage 5 is a ready fix.

## What is wrong today

- **`Str/eq_of_bytes` and `Uuid/eq_of_bytes`.** Each carries its equation over the proof field by `Eq/subst` under a written motive, a convoy. Each becomes a `refl()` match on the equation and `Eq/refl()`.
- **The proof of a law at a struct and at a tuple.** `Eql`'s `eq` is written at each as a congruence over field variables in a helper, taking an equation for each field, applied at the projections, the form both checkers accept today, eta closing it: the derivation's (`congruent`, `curios-elab/src/derive.rs`), and one in each written witness of `Char`, `Map`, `Path`, `Set`, `Str/At` and the eight tuples of a field or more (`Tuple.crs`). `Ord`'s `eq` reads the same congruence at each, the derivation's, `Char/eq_of_code`, `Str/At`'s `eq_of_offset` and the tuples' `same1` to `same8`, and `OffsetDateTime`'s writes one more. `Vec`'s witness reads the convoy beside it, `Vec/eq_of_list`, as `Str`'s and `Uuid`'s read `eq_of_bytes`, and `Map/try_get`'s `of_root` is another. Each helper and each convoy becomes a `refl()` match on its field's equation and `Eq/refl()`.

## Stages

**5. What it simplifies.** `Str/eq_of_bytes` and `Uuid/eq_of_bytes` lose their convoys, and the derivation and the written witnesses their helpers. Check: `/std` builds and its tests pass.

## Verification and retirement

Stage 5's check, then `cargo xtask compiler lint`, `cargo xtask jig lint`, the suite and `cargo xtask docs build`. A literal against a neutral that is no variable, `(m, n)` against `g(c)`, solved field by field, has no consumer and is filed as a finding if it still has none. Once stage 5 lands, this file is deleted.
