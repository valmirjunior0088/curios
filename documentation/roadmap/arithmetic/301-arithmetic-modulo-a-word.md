# Arithmetic modulo a word

**Not refined yet.** This specification reserves how a program computes modulo `2^32` or `2^64`, which Curios digest rounds of [bytes are digested](../prelude/308-bytes-are-digested.md) wait on, as would a generator of random values a seed determines, which no consumer has asked for: the measurement corpus's generators are part of what it measures. Encodings have no dependency on this decision of their own. It is not an implementation plan: it waits on the choice under *Refinement*, which its first consumer makes once here.

## What is missing

**A 32- or 64-bit step allocates.** `Nat` and `Int` are an i31 until they outgrow it ([Nat and Int are an i31 until they outgrow it](../../design/arithmetic/nat-and-int-are-an-i31-until-they-outgrow-it.md)), so a step whose intermediate passes `2^30` boxes its result, and `/sys/Byte` is the one carrier of a fixed width. The proposed SplitMix or PCG steps use 32- or 64-bit arithmetic, as do the rounds of SHA-1, SHA-2 and CRC-32. What is written today stays below `2^30` instead: `Hash/digest`'s three lanes, because "`Nat` has no wrapping arithmetic, so the modulus is what bounds a lane" (`curios-prelude-build/std/Hash.crs`), and the measurement corpus's Lehmer step `75 * x % 65537`, of period at most 65,536, which nine of its programs take (`programs/rng_state.crs` among them).

## The choices

- **A step that stays below `2^30`**, as the lanes and the corpus do. Nothing in arithmetic changes; a generator of this kind is short by today's measure (Wichmann and Hill's 1982 combination of three congruential generators has a period near `7 · 10^12`), and no digest a standard states is one.
- **`Nat` or `Int` reduced by a mask at each step**, paying a tag test an operand and a box a result where no bound reaches a value, the cost [Nat and Int are an i31 until they outgrow it](../../design/arithmetic/nat-and-int-are-an-i31-until-they-outgrow-it.md) accepts.
- **A `Nat` the representation analysis holds in a word past `2^30`**, the choice to try first (decided by the user on 2026-12-13). The analysis bounds a remainder by a literal and a conjunction with one already (`Intrinsic::result_bound`, `curios-cps/src/intrinsic.rs`), and holds a natural below `2^32` in a word where it is a length, a window's count or a monus (`Repr::Length`, `Intrinsic::may_hold_length`). Let a bounded sum, product, shift and remainder ride one, their intermediates in an `i64`, and a 32-bit step allocates nothing, with no carrier added and nothing trusted. A 64-bit step's product passes an `i64`, and is not served by this alone. What it would save: ten million steps of `(acc * 3 + 7) % K` take about 0.4 s longer at `K = 2^30` and 0.6 s longer at `2^32` than at `2^28`, read at 0.17.1 on a machine in use.
- **A carrier of a fixed width beside `/sys/Byte`**, with modular operations whose laws are declared as [the declared operations](../../design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md) are. A carrier reaches every constant folder that shares `scalar`, `curios-emit`'s fast paths and the law grid, which is what it costs. It also adds to Core a number where [An integer is a family declared over the naturals](107-an-integer-is-a-family-declared-over-the-naturals.md) takes one out, so it waits on the choice above being read and found short.

## Refinement

The next step is blocked until a named consumer schedules Curios digest rounds or a replayable generator. That consumer releases the word decision and its allocation probes, and nothing else.

- **The choice**, the analysis's widening first, read against the two consumers' steps, a SplitMix or PCG step and a SHA-256 round, each counted in allocations under each choice.
- **For a carrier**: its widths, whether it is signed, its operations — addition, multiplication, shifts, rotations and the bitwise ones — its conversions with `Nat`, `Int` and `Byte`, and which of its laws conversion decides.
- **Check**: both steps run with no allocation, and [bytes are digested](../prelude/308-bytes-are-digested.md) answers its word from here.
