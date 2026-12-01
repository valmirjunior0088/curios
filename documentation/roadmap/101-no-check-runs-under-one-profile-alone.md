# No check runs under one profile alone

This is adopted: our code states no `debug_assert` and reads no `cfg(debug_assertions)`, so what a build checks does not turn on its profile. An invariant is held by structure where a type can hold it, by a plain assertion where one is cheap, and by a test where it is a second computation of what the first already made. [Every profile compiles optimized, and a test keeps its checks](../design/every-profile-compiles-optimized-and-a-test-keeps-its-checks.md) keeps a test's checks on, and the compiler that is shipped runs none of the twenty-seven below.

**Its next step is stage 1, a delivery nothing holds back.** Each stage is a delivery of its own, and the last lands before the release profile turns debug assertions on, which soundness' findings ask for: a shipped compiler would otherwise run a second computation on every compile.

## What is wrong today

At `de57b319a`, outside tests, twenty-seven checks in eight crates run in a debug build alone. The trusted base's two, in `curios-core`, are an entry of soundness' findings.

- **Two sequences held to one length, three times.** `curios-elab/src/elaborate/matrix.rs` twice, and `curios-erase/src/eraser/eliminate.rs`.
- **A reader asked of the wrong kind of command, seven times.** Each reader in `curios/src/contract.rs` asserts the kind its command accepts (`self.accepts`), so one called on another kind answers in a released compiler as if the command were its own.
- **A second computation that checks the first, six times.** `curios-cps/src/optimize.rs`, `optimize/cse.rs`, `optimize/sink.rs` twice and `optimize/contify.rs` each put what a pass made through a second walk, and `curios-module/src/into_core.rs` does the same of a lowering. A debug build pays each on every compile, and the released compiler runs none.
- **A cheap local invariant, eleven times.** Three in `curios-cps/src/optimize/contify.rs`, and one each in `curios-anf/src/optimize/invert.rs`, `curios-cps/src/optimize.rs`, `optimize/dead_parameters.rs`, `curios-emit/src/expr_emitter.rs`, `curios-erase/src/eraser/walk.rs`, `curios-module/src/into_core.rs`, `curios-parse/src/primitive.rs` and `curios/src/cli.rs`.
- **One of the eleven is a fallback nothing reports.** `curios-cps/src/optimize.rs` says that its passes did not settle within their round limit only where debug assertions are on, "because the consequence is worse code rather than wrong code", so a released compiler emits the less optimized program and tells no one.
- **One comment argues the rule already.** `curios-anf/src/optimize.rs` says of a check of its own that it is "not a debug assertion either".

## Stage 1: the lengths and the local invariants

The three pairs of sequences become one sequence of pairs where one owner builds both, and a plain assertion elsewhere. Each of the eleven local invariants becomes a plain assertion, or goes where the code around it already holds it. The optimizer reports in every build that its passes did not settle, and still emits its program; how it reports is asked of the user first.

**Check.** The crates' own tests pass, and `/std`'s images and the corpus's compiled programs are the bytes they were.

## Stage 2: a command's readers

The seven readers of `curios/src/contract.rs` are read with their callers first. Where a reader has one kind, a type of that kind holds it and the assertion goes; where such a type would do nothing but forbid, the assertion is a plain one.

**Check.** `curios`'s tests of the command line pass, and no reader is callable on a kind it does not read, or each that is asserts in every build.

## Stage 3: the second computations

Each of the six becomes a function a test calls on what a pass made, over the programs the corpus tests already compile, so the check is a step of the suite and no behaviour of a build.

**Check.** Each function fails a test where its pass is broken by hand, as its debug assertion fails today, and a compile in a `dev` build spends none of the six.

## Stage 4: a lint holds the rule

Clippy's `disallowed_macros` names `debug_assert`, `debug_assert_eq` and `debug_assert_ne` in `clippy.toml`, and a step of `cargo xtask compiler lint` refuses `cfg(debug_assertions)` in tracked Rust. The key of the prelude's images, which reads the setting and acts on nothing, reads it from what Cargo hands a build script, or stands as the step's one stated exception. The decision above states the rule and why.

**Check.** A `debug_assert` and a `cfg(debug_assertions)` put into a crate each fail the lint.
