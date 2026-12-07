# `growth_slopes` passes no stage it does not count

This is a bug: `growth_slopes` is to hold every growth's looks under a slope of three in every stage ([Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md)), and it passes every stage it does not count. It finds a stage by a span's name it writes again, reads a name it does not find as no work, and leaves out a stage that reads none, so it passed two growths that turned superlinear in the checkers after `b80501448`, a lowering whose looks went to nought at `063fd285e`, and five stages no count reaches. **Its next step is stage 1, a delivery nothing holds back.**

## What is wrong today

- **A name the recorder is asked for is written again where it is read, and the copies have parted.** `profile!` (`curios-tracing`) takes a literal, so every reader spells the names it asks for: `growth_slopes`' `STAGES` (`xbench/src/measurements/growth.rs`), `prelude_build_measurements`' (`prelude_build.rs`) and nine others, the bench's and the suite's. The elaborator opens its walk of a unit under `elaborate_and_zonk_with_prelude`, a function renamed since (`elaborate_and_zonk`, `curios-elab/src/elaborate/module.rs`), and the certifier each of its walks under `recheck_definitions` (`verdicts_within`, `curios-cert/src/recheck.rs`). `growth_slopes` asks for `elaborate_and_zonk`, which the pipeline opens around two paths no growth takes (`elaborate_lowered`, `close_over`, `curios-pipeline/src/compile.rs`), and for `recheck`, which it opens around the certifier's walk of the term that closes a program alone (`judged`).
- **A stage not found reads as no work, and one that reads none is left out.** `looks_by_stage` takes a span it does not find as nought (`map_or(0, …)`), and `steepest` passes over a stage that does not grow.
- **So it passes what it does not count.** A sitting at `6a4e51fb8` reads no elaborate stage in any of the 39 growths, a certify stage of 395 looks at each size of every one, and nought looks in every stage but erasure. Read off the elaborator's and the certifier's own spans in a scratch tree, the same sitting fails: certifying grows at 3.72 for `ProductCommuted`, 3.80 for `CodomainSummed` and 3.81 for `Matches`, and elaborating at 3.43 and 3.63 for the first two. In a scratch build over `b80501448`, `CodomainSummed` read 2.93 at elaborating, and `Matches` 2.00 at most in both.
- **Lowering's reads are no looks since `063fd285e`.** Lowering writes a `Lowered` (`curios-surface/src/lowered.rs`), a handle as Core's term is, whose `Deref` counts nothing: the lower stage reads nought in every growth, where `xbench/records/growth_slopes/02.toml` read it growing in 36, and the elaborator's reads of what lowering wrote count nothing either.
- **Five stages of ours have no count.** A look is a read of a Curios/Core term, and parsing, the ANF optimizer, the CPS lowering, its optimizer and emission read none. Binaryen and Cranelift are held to none: no guarantee of the pipeline rests on either (`.claude/rules/runtime.md`).

## Known

- **Swift holds a counter it cannot find as a failure.** Its `scale-test` fails a selection it reads no data for, and a counter that reads nought at every size, unless told `--ignore-no-data` ([`utils/scale-test`](https://github.com/swiftlang/swift/blob/main/utils/scale-test)); each test names the one counter it holds by `--select` ([`validation-test/compiler_scale/`](https://github.com/swiftlang/swift/tree/main/validation-test/compiler_scale)).
- **A span's name may be any constant.** `tracing`'s `span!` puts its name in a `static` and takes it as an expression, so `profile!` can take one its owner states.
- **What holds each growth past the slope.** `ProductCommuted`'s cost is [compilation/204](../compilation/204-checking-that-two-products-commute-costs-near-their-size.md)'s, and `CodomainSummed`'s and `Matches`' an uncertain entry of [compilation's findings](../compilation/000-findings.md), which a bisect settles.

## Decided

- **The slope stays three.** It tells a linear stage, two, from a quadratic one, four.
- **A name a reader asks the recorder for is stated once**, a constant of the crate that opens it, read by its path; `profile!` takes it.
- **A growth past the slope is stated** at its stage, with the entry or specification that holds its cost, and fails the measurement once it is no longer past it, so the other growths' records are filed meanwhile.
- **The five stages with no count are [tooling/300](300-parsing-and-the-stages-past-erasure-count-their-work.md)'s**: here they are stated as uncounted.

## Stages

1. **Lowering's reads are looks.** A `Lowered` counts a look at every read of its node, as Core's term does. Check: a sitting reads lowering's looks growing in the growths `02.toml` read them growing in.
2. **A stage passes only where it is counted.** Each stage states its count, or that it has none, which the measurement says of it and never passes. A counted stage is found in every growth and grows in each, but those stated flat at it by name; one not found, one reading no growth where none is stated, and one stated flat that grows each fail the measurement by the stage's name. Check: at the tip the measurement fails at elaborating, not found, and at certifying, not growing.
3. **Every name a reader asks the recorder for is its owner's.** Each span, sample and tally a reader names is a constant of the crate that opens it, and every reader reads it by its path; a span the pipeline names after another function's work is named after its own. Check: no reader writes a name the recorder is asked for; a sitting finds both checkers' stages in every growth.
4. **Both checkers are counted.** Elaborating is read off the elaborator's walk and certifying off the certifier's, the growths past the slope stated. Check: `cargo xbench sit growth_slopes` reads both stages of every growth and passes; with a stated growth left out, it fails on that growth.

## Verification and retirement

Each stage's check holds. The specification is retired with the measurement's own documentation stating what counts each stage, which stages have no count, and that a counted stage it does not find or that reads no work fails it; and with [Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) stating which stages its counts hold.
