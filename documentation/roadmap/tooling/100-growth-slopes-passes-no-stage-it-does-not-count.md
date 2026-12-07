# `growth_slopes` passes no stage it does not count

This is a bug: `growth_slopes` is to hold every growth's looks under a slope of three in every stage ([Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md)), and it counts neither checker. It finds a stage by a span's name it writes again, and the names it writes for the checkers are the pipeline's, opened around work no growth's compile does, so it fails every growth at both and reads none of their work, where two growths turned superlinear on 2026-12-03. **Its next step is stage 3, a delivery nothing holds back.**

## What is wrong today

- **A name the recorder is asked for is written again where it is read, and the copies have parted.** `profile!` (`curios-tracing`) takes a literal, so every reader spells the names it asks for: `growth_slopes`' `STAGES` (`xbench/src/measurements/growth.rs`), `prelude_build_measurements`' (`prelude_build.rs`) and nine others, the bench's and the suite's. The elaborator opens its walk of a unit under `elaborate_and_zonk_with_prelude`, a function renamed since (`elaborate_and_zonk`, `curios-elab/src/elaborate/module.rs`), and the certifier each of its walks under `recheck_definitions` (`verdicts_within`, `curios-cert/src/recheck.rs`). `growth_slopes` asks for `elaborate_and_zonk`, which the pipeline opens around two paths no growth takes (`elaborate_lowered`, `close_over`, `curios-pipeline/src/compile.rs`), and for `recheck`, which it opens around the certifier's walk of the term that closes a program alone (`judged`).
- **So it counts neither checker.** A sitting fails every growth at elaborating, which it finds no span of, and every one but `Parentheses`, stated flat there, at certifying, which reads 395 looks at each size of every one. Read off the elaborator's and the certifier's own spans in a scratch tree at `6a4e51fb8`, the same sitting fails: certifying grows at 3.72 for `ProductCommuted`, 3.80 for `CodomainSummed` and 3.81 for `Matches`, and elaborating at 3.43 and 3.63 for the first two, the last two turned so by one of 40 commits of 2026-12-03.

## Known

- **Swift holds a counter it cannot find as a failure.** Its `scale-test` fails a selection it reads no data for, and a counter that reads nought at every size, unless told `--ignore-no-data` ([`utils/scale-test`](https://github.com/swiftlang/swift/blob/main/utils/scale-test)); each test names the one counter it holds by `--select` ([`validation-test/compiler_scale/`](https://github.com/swiftlang/swift/tree/main/validation-test/compiler_scale)).
- **A span's name may be any constant.** `tracing`'s `span!` puts its name in a `static` and takes it as an expression, so `profile!` can take one its owner states.
- **What holds each growth past the slope.** `ProductCommuted`'s cost is [compilation/204](../compilation/204-checking-that-two-products-commute-costs-near-their-size.md)'s, and `CodomainSummed`'s and `Matches`' an uncertain entry of [compilation's findings](../compilation/000-findings.md).

## Decided

- **The slope stays three.** It tells a linear stage, two, from a quadratic one, four.
- **A name a reader asks the recorder for is stated once**, a constant of the crate that opens it, read by its path; `profile!` takes it.
- **A growth past the slope is stated** at its stage, with the entry or specification that holds its cost, and fails the measurement once it is no longer past it, so the other growths' records are filed meanwhile.
- **The five stages with no count are [tooling/300](300-parsing-and-the-stages-past-erasure-count-their-work.md)'s**: here they are stated as uncounted.

## Stages

3. **Every name a reader asks the recorder for is its owner's.** Each span, sample and tally a reader names is a constant of the crate that opens it, and every reader reads it by its path; a span the pipeline names after another function's work is named after its own. Check: no reader writes a name the recorder is asked for; a sitting finds both checkers' stages in every growth.
4. **Both checkers are counted.** Elaborating is read off the elaborator's walk and certifying off the certifier's, the growths past the slope stated. Check: `cargo xbench sit growth_slopes` reads both stages of every growth and passes; with a stated growth left out, it fails on that growth.

## Verification and retirement

Each stage's check holds. The specification is retired with the measurement's own documentation stating what counts each stage, which stages have no count, and that a counted stage it does not find or that reads no work fails it; and with [Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) stating which stages its counts hold.
