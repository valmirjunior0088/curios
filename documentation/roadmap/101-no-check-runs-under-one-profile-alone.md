# No check runs under one profile alone

This is adopted: our code states no `debug_assert` and reads no `cfg(debug_assertions)`, and every profile builds with debug assertions and overflow checks on, so what a build checks does not turn on its profile. An invariant is held by structure where a type can hold it, by a plain assertion where one is cheap, and by a test where it is a second computation of what the first already made. [Every profile compiles optimized and checked](../design/every-profile-compiles-optimized-and-checked.md) keeps both checks on under every profile, and nothing keeps our code from stating a check for a debug build alone.

**Its next step is stage 4, a delivery.**

## What is wrong today

No lint refuses a check stated for one profile.

- **One comment argues the rule already.** `curios-anf/src/optimize.rs` says of a check of its own that it is "not a debug assertion either".

## Decided

- Nothing of ours states a `debug_assert` or reads `cfg(debug_assertions)`: every profile builds with both checks on, so either would name a profile its check does not depend on.

## Stage 4: a lint holds the rule

Clippy's `disallowed_macros` names `std::debug_assert`, `std::debug_assert_eq` and `std::debug_assert_ne` in `clippy.toml`, and a step of `cargo xtask compiler lint` refuses `debug_assertions` in tracked Rust. The decision above states the rule and why, and `curios-anf/src/optimize.rs`'s paragraph arguing it goes.

**Check.** A `debug_assert` and a `cfg(debug_assertions)` put into a crate each fail the lint.
