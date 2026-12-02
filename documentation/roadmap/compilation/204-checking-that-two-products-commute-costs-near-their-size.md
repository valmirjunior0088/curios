# Checking that two products commute costs near their size

Each doubling of `ProductCommuted`, one of `growth_slopes`' growths, adds over three times the looks the doubling before it added, in both checkers, where [Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) holds every growth under a slope of three. Without that, a claim about a long product is checked in time near its length. **Its next step is stage 1, a bounded investigation nothing holds back.** Once [`growth_slopes` counts both checkers](../tooling/100-growth-slopes-passes-no-stage-it-does-not-count.md), it fails on this growth until its cost is gone, and files no new record unless that specification decides otherwise.

## What is wrong today

- **Both checkers are past the slope.** `ProductCommuted` claims by `Eq/refl()` that the product of two spines of nested calls commutes, each spine as deep as its size. At 128, 256 and 512, elaborating takes 1,612,625, 4,514,257 and 14,249,681 looks, a slope of 3.36, and certifying 1,013,310, 3,328,318 and 11,890,494, a slope of 3.70, where two is linear and four quadratic. Both are read in a scratch build over `b80501448` that counts the two stages, by `cargo xbench sit growth_slopes`, which files no record.

## Known

- The looks of its heaviest judgment in each checker are the same at `93cbeb06c` and at `b80501448`.
- It is the only growth past the slope in either checker. Whether a program anyone has written pays the cost was not looked into.

## Open

- What in its judgments looks more than linearly, in each checker, and whether one cause is both checkers'. [The trusted base computes, and the library proves](../arithmetic/102-the-trusted-base-computes-and-the-library-proves.md) takes the algebra that settles this claim out of the certifier's conversion, so a cause the two share is fixed where they share it, and one in the certifier's algebra alone goes with that specification.

## Stages

1. **What `ProductCommuted` looks at.** A bounded investigation: where its looks go in each checker at three sizes, told apart by spans. It ends in a fix put to the user, stated here as the next stage, or in the reason there is none. A fix in the layer both checkers share is designed first in its soundness or arithmetic decision.

## Verification and retirement

Its looks are under a slope of three in both checkers, read as above, and no verdict of `/std` moves. The specification is retired with the owner of what it changed stating what such a comparison costs.
