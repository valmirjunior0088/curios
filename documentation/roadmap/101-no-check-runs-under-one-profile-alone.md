# No check runs under one profile alone

This is adopted: our code states no `debug_assert` and reads no `cfg(debug_assertions)`, and every profile builds with debug assertions and overflow checks on, so what a build checks does not turn on its profile. An invariant is held by structure where a type can hold it, by a plain assertion where one is cheap, and by a test where it is a second computation of what the first already made. [Every profile compiles optimized, and a test keeps its checks](../design/every-profile-compiles-optimized-and-a-test-keeps-its-checks.md) keeps a test's checks on, and the compiler that is shipped runs none of the six below and goes on past an overflow.

**Its next step is stage 2, a delivery.**

## What is wrong today

Outside tests, six checks in two crates run in a debug build alone, and the release profile leaves both of Cargo's checks off.

- **A second computation that checks the first, six times.** `curios-cps/src/optimize.rs` holds the module to its structure at each round's close; `optimize/cse.rs` holds it to being a tree before scoped CSE reads it; `optimize/sink.rs` walks every chain again to hold placement's index to the module, a check and its call; `optimize/contify.rs` takes the call analysis again for each contified copy; and `curios-module/src/into_core.rs` archives each item kept as it was stored again, to hold its stored bytes to it. A debug build pays each on every compile, and the released compiler runs none.
- **One comment argues the rule already.** `curios-anf/src/optimize.rs` says of a check of its own that it is "not a debug assertion either".
- **The released compiler runs without either check.** `[profile.release]` states neither, so Cargo's release defaults leave debug assertions and overflow checks off, and the compiler that is shipped, its certifier included, is built so (`xtask/tasks/distribution.toml`). Arithmetic that is meant never to overflow, and does, stops a test or a `dev` build, and in a released compiler goes on with another number, from which a verdict may follow; an assertion a dependency states for a debug build is skipped the same way. No such overflow is known, and no such assertion is known to fail. In a throwaway crate with the workspace's release profile, both the program and its build script wrap, and `overflow-checks = true` under `[profile.release]` makes both stop.
- **The images' key holds both settings.** `curios-prelude-build/src/images.rs` keys the prelude's images by whether the build script's own build stops on an overflow, found by making one, and by `cfg!(debug_assertions)`, so that images certified with the checks off are never taken by a build with them on. `CARGO_CFG_DEBUG_ASSERTIONS` cannot stand in for the second: it answers for the target, and stays set where a `build-override` turns the script's own assertions off.

## Decided

- A second computation becomes a test that drives the production pieces, over the corpus where it read the corpus, and no parameter exists for a test alone.
- Every profile builds with debug assertions and overflow checks on, so the images' key holds neither setting and nothing of ours reads `cfg(debug_assertions)`, the key included.

## Stage 2: the second computations as tests

The optimizer's rounds become a piece `optimize` drives and a test can: a test in `curios` takes each corpus program's Curios/CPS where the pipeline hands it over (`Stage::Cps`), drives its rounds, and holds each round's close to the module's structure, whose tree clause is the one scoped CSE reads. Placement's index and a contified copy's callers are held by the tests of `sink` and `contify`. A test restores the prelude's units and holds each item kept as it was stored to the bytes archiving it makes.

**Check.** Each test fails where its pass is broken by hand, as its debug assertion fails today, and a compile in a `dev` build spends none of the six.

## Stage 3: every profile checked

What the two checks cost is read first, at one quiet sitting, with a release build's compile of `/std` and the bench's compile times before and after, and the user is asked again if it is more than the checks are worth. Then `overflow-checks = true` and `debug-assertions = true` stand under `[profile.release]`, the images' key drops both settings, and the decision above states both as on under every profile, and why, as `curios-prelude`'s README and [Cached verdicts](../design/soundness/cached-verdicts.md) state the key.

**Check.** In a throwaway crate with the workspace's profiles, an overflow in the program, one in its build script and a debug assertion each stop a release build; and the images a release build makes are the bytes of `dev`'s.

## Stage 4: a lint holds the rule

Clippy's `disallowed_macros` names `std::debug_assert`, `std::debug_assert_eq` and `std::debug_assert_ne` in `clippy.toml`, and a step of `cargo xtask compiler lint` refuses `debug_assertions` in tracked Rust. The decision above states the rule and why, and `curios-anf/src/optimize.rs`'s paragraph arguing it goes.

**Check.** A `debug_assert` and a `cfg(debug_assertions)` put into a crate each fail the lint.
