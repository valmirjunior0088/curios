# `growth_slopes` counts a program's elaboration and certifying

`growth_slopes` is to hold every growth's looks under a slope of three in every stage ([Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md)), and it counts neither of the two stages that check a program, so a growth whose checking is quadratic or worse passes it. Counting them shows a square before a program somebody needs meets it. **Its next step is stage 1, a bounded investigation nothing holds back**: counted, one growth is past the slope in both, and the measurement cannot count the stages before that growth is under it.

## What is wrong today

- **A stage's span is found by its name, and one not found is passed over.** `STAGES` (`xbench/src/measurements/growth.rs`) names `elaborate_and_zonk` for elaborating and `recheck` for certifying, and `looks_by_stage` reads a stage whose span is absent as no looks, whose slope `steepest` leaves out.
- **Neither span is opened around a program's own declarations.** They are compiled as a unit: `compile_lowered` (`curios-pipeline/src/compile.rs`) calls `elaborating` and `certify_definitions`, and `compile_unit_over` (`curios-pipeline/src/recompile.rs`) `elaborating` and `recheck_over`, none in a span of either name. `recheck` is opened in `judged`, around the term that closes the program alone, and in `examine_entrypoint`, which no growth takes. Nothing but `growth_slopes` reads either span, so no other measurement is blind this way.
- **Every growth reads so.** No growth has an elaborate stage in the sitting `xbench/records/growth_slopes/02.toml` files, nor in a run of the 39 growths over `b80501448` with `GuardChain` among them, where the certify stage of each reads 375 looks at each of its three sizes.

## Known

In a scratch build over `b80501448` with `GuardChain` among the growths, `elaborate_and_zonk` is opened around `elaborating`, and `recheck` around `certify_definitions` and inside `recheck_over`, on both paths. Run by `cargo xbench sit growth_slopes`, which files no record, every growth has an elaborate stage, and the certify looks of every one but `Parentheses` move with its size.

- **`ProductCommuted` is the only growth past the slope**: at 128, 256 and 512, elaborating takes 1,612,625, 4,514,257 and 14,249,681 looks, a slope of 3.36, and certifying 1,013,310, 3,328,318 and 11,890,494, a slope of 3.70. It claims by `Eq/refl()` that the product of two spines of nested calls commutes, each spine as deep as its size. The looks of its heaviest judgment in each checker are the same at `93cbeb06c` and at `b80501448`. What in it is quadratic or worse is not known.
- The next steepest are `CodomainSummed`, 2.93 at elaborating from a size of 250, `GuardChain`, 2.57 at elaborating and 2.12 at certifying from 40, and `Lambdas`, 2.43 at elaborating from 100. Every other growth reads 2.00 at most in both.

## Decided

- **The slope stays three.** It tells a linear stage, two, from a quadratic one, four.

## Open

- What in `ProductCommuted`'s judgments looks more than linearly, in each checker, and whether one cause is both checkers'.
- Whether a stage a growth never reaches is told apart from one whose span was not found, so that a renamed span fails the measurement where today it passes it.

## Stages

1. **What `ProductCommuted` looks at.** A bounded investigation: where its looks go in each checker at three sizes, told apart by spans. It ends in a fix put to the user, in the decision of its crate, or in the reason there is none. A fix in the layer both checkers share is designed first in its soundness or arithmetic decision. Check: its looks are under three at both stages, read as above, with no verdict of `/std` moved.
2. **The stages are counted.** The spans `STAGES` names are opened around a unit's elaborating and certifying on both paths, and a stage that every growth reaches and whose span is not found fails the measurement. Check: every growth has an elaborate and a certify stage, and all of them are under three; a growth whose certifying does not move with its size is named; and a build without either span fails the measurement.

## Verification and retirement

Each stage's check holds, and `growth_slopes` is taken, its record holding both stages for every growth. The specification is retired with the measurement's own documentation stating which spans its stages are read off.
