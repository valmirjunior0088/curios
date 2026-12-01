# `growth_slopes` passes no stage it does not count

This is a bug: `growth_slopes` is to hold every growth's looks under a slope of three in every stage ([Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md)), and it passes a stage it has not counted. It counts neither of the two that check a program's declarations, nor any work of seven others, so a growth that is quadratic or worse in one of the nine passes. **Its next step is stage 1, a delivery nothing holds back.**

## What is wrong today

- **A stage not found is counted as no work.** `STAGES` (`xbench/src/measurements/growth.rs`) finds each stage by its span's name, written there again. `looks_by_stage` takes a span it does not find as nought (`map_or(0, …)`), and `steepest` leaves out a stage that does not grow. Elaborating is such a stage: `elaborate_and_zonk` is opened around no unit's declarations, and by nothing a growth's compile reaches.
- **A span of the name asked for may be another's.** `recheck` is found, and is opened in `judged` (`curios-pipeline/src/compile.rs`) around the term that closes a program alone, and in `examine_entrypoint`, which no growth takes. The program's declarations are certified in `recheck_definitions` (`verdicts_within`, `curios-cert/src/recheck.rs`), the span opened around every walk of the certifier's. So certifying is found, never grows, and is left out.
- **Every growth reads so.** No growth has an elaborate stage in the sitting `xbench/records/growth_slopes/02.toml` files, nor in a run of the 39 growths over `b80501448` with `GuardChain` among them, where the certify stage of each reads 375 looks at each of its three sizes. Nothing but `growth_slopes` reads `elaborate_and_zonk` or `recheck`.
- **Seven stages have no work counted.** A look is a read of a Curios/Core term. In that record, which holds ten stages of 38 growths, looks grow in lowering for 36 growths and in erasure for 35, and in no other stage for any. Certifying is read off the span above. Parsing, the ANF optimizer, the CPS lowering, its optimizer, emission, Binaryen and Cranelift read nought looks in every growth at every size, so the slope holds none of them.

## Known

- **A program's declarations are compiled as a unit**: `compile_lowered` (`curios-pipeline/src/compile.rs`) calls `elaborating` and `certify_definitions`, and `compile_unit_over` (`curios-pipeline/src/recompile.rs`) `elaborating` and `recheck_over`.
- **What both stages read once counted.** In a scratch build over `b80501448` with `GuardChain` among the growths, `elaborate_and_zonk` is opened around `elaborating`, and `recheck` around `certify_definitions` and inside `recheck_over`. Run by `cargo xbench sit growth_slopes`, which files no record, every growth has an elaborate stage, and the certify looks of every one but `Parentheses`, 6,347 at each size, move with its size. `ProductCommuted` is the only growth past the slope, 3.36 at elaborating and 3.70 at certifying. The next steepest are `CodomainSummed`, 2.93 at elaborating from a size of 250, `GuardChain`, 2.57 at elaborating and 2.12 at certifying from 40, and `Lambdas`, 2.43 at elaborating from 100. Every other growth reads 2.00 at most in both. Certifying has not been read off `recheck_definitions`.
- **`ProductCommuted`'s cost is [a specification of its own](../compilation/204-checking-that-two-products-commute-costs-near-their-size.md)**, and this waits on none of it. Once both stages are counted, the measurement fails on that growth, as it is to. A sitting that fails files nothing ([`xbench`'s README](../../../xbench/README.md)), so until that cost is gone `growth_slopes` files no new record, unless the first question under *Open* is answered otherwise. No step, workflow or slash command takes the measurement.
- **A span's name is a literal where it is opened** (`profile!`, `curios-tracing`), so a name the bench and the span's owner share takes a change to that macro.

## Decided

- **The slope stays three.** It tells a linear stage, two, from a quadratic one, four.

## Open

- What counts the work of parsing, the ANF optimizer, the CPS lowering, its optimizer and emission. The bytes and allocations of each are recorded, and move from run to run with the keys it draws, so neither carries a bound. Binaryen and Cranelift are held to none: no guarantee of the pipeline rests on either (`.claude/rules/runtime.md`).
- Whether a growth known to be past the slope is stated, with its stage and the specification that holds its cost, and fails the measurement once it is no longer past it, so that the other growths' records are filed meanwhile.
- Whether the name of a stage's span is stated once, by its owner, and read by the bench, or written in both and held by the failures below.

## Stages

1. **A stage passes only where it is counted.** Each stage states what its work is counted by, and one with no count is stated as uncounted, which the measurement says of it and never passes. A stage counted by looks is found in every growth that reaches it, and grows in each where its work does. The growths where such a stage is not reached, or does not grow, are stated by name, and one stated that does is refused too. Check: with the measurement otherwise as it is, it fails at elaborating, naming it as not found, and at certifying, naming it as not growing; and a span renamed in a scratch build fails it by that stage's name.
2. **Both stages are counted.** Elaborating is read off a span opened around `elaborating` on both paths, and certifying off `recheck_definitions`, or off a span opened for it where that one holds another's work. Check: `cargo xbench sit growth_slopes` finds and reads both stages of every growth, and fails on `ProductCommuted` at both and on nothing else.
3. **The five stages of ours with no count.** Each is counted as *Open* settles, or stays stated as uncounted with the reason. Check: each count repeats from run to run, and a growth made quadratic in that stage in a scratch build fails the measurement.

## Verification and retirement

Each stage's check holds. The specification is retired with the measurement's own documentation stating which spans its stages are read off and which stages have no count, and that one it is to count and does not find fails it.
