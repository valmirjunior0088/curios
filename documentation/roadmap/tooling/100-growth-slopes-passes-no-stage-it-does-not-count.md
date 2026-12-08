# `growth_slopes` passes no stage it does not count

This is a bug: `growth_slopes` is to hold every growth's looks under a slope of three in every stage ([Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md)), and three growths are past it in the checkers, each held by a document of its own that the measurement does not name, so every sitting fails and files no record of the growths under it. **Its next step is stage 4, a delivery nothing holds back.**

## What is wrong today

- **A growth past the slope fails every sitting, whatever holds it.** `growth_slopes` reads each checker off its own walk, the elaborator's (`elaborate_and_zonk_with_prelude`) and the certifier's (`recheck_definitions`), and states only the growths that read no work in a stage. A sitting over `4d820abb7` finds both checkers in every growth and fails on five readings alone: certifying grows at 3.72 for `ProductCommuted`, 3.80 for `CodomainSummed` and 3.81 for `Matches`, and elaborating at 3.41 and 3.62 for the first two, the last two turned so by one of 40 commits of 2026-12-03.

## Known

- **What holds each growth past the slope.** `ProductCommuted`'s cost is [compilation/204](../compilation/204-checking-that-two-products-commute-costs-near-their-size.md)'s, and `CodomainSummed`'s and `Matches`' an uncertain entry of [compilation's findings](../compilation/000-findings.md).

## Decided

- **The slope stays three.** It tells a linear stage, two, from a quadratic one, four.
- **A growth past the slope is stated** at its stage, with the entry or specification that holds its cost, and fails the measurement once it is no longer past it, so the other growths' records are filed meanwhile.

## Stages

4. **The growths past the slope are stated.** Each is stated at its stage with the document that holds its cost. Check: `cargo xbench sit growth_slopes` reads both checkers of every growth and passes; with a stated growth left out, it fails on that growth.

## Verification and retirement

Each stage's check holds. The specification is retired with the measurement's own documentation stating what counts each stage, which stages have no count, and that a counted stage it does not find or that reads no work fails it; and with [Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) stating which stages its counts hold.
