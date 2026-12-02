# A campaign holds the checkers to a reference

**A missing capability, not adopted and not refined.** A property of the suite ([A property is tested one way](301-a-property-is-tested-one-way.md)) is tested on a few cases at every run. A campaign makes cases by the ten thousand, puts each to the built compiler from outside, and holds what the checkers say to a reference that is none of their code. An audit of the trusted base on 2026-12-01 wrote more than a dozen by hand, and what they found and missed is what is known of the design. Nothing here is a plan to act on.

**Its next step is refinement**: what a campaign is written as, where it lives and what a sitting keeps, by a design put to the user.

## What the audit's campaigns show

Each was a script in the audit's own scratchpad, run against a compiler built from `de57b319a` or from the three fixes of that day, under a cap of memory and of time. The figures are its own.

- **Identities over variables, held to a grid of values.** 180,000 statements of `Nat`, `Int` and `Bool` in Curios/Core, 26,808 accepted by `refl`, none false on the grid. It divided by literals alone, and never met the panic in Euclid's recombination that reading found; a later one, whose divisors are sums and variables, met it 673 times in 15,000.
- **Recursive groups that hand their own calls on, held to an interpreter** that runs each member strictly and lazily. Three versions found none of three holes on the compiler that had them. The fourth, which builds a body outwards from a hidden call, found 91 there, and none in 16,780 groups the fixed compiler takes as terminating. The first version met the size reader's crash on the way.
- **Families held to a reference of strict positivity.** 16,737 families and no disagreement, on the day two gaps in positivity were found by reading: its generator made no index in a constructor's target, no structure and no recursive function of types.
- **Universe levels held to every assignment up to 12.** 60,000 definitions, none accepted wrongly, 146 valid ones refused: the level constraint that is an entry of theory's findings.
- **Closed folds held to another implementation of the integers.** 60,000 of 60,000 agree.
- **Mutants of Curios/Core modules**, the board's witnesses and printed programs with one to three tokens changed: 14,303 verdicts, none admitted at `False`, 6,289 of them texts never read as a module, and 77 panics, each at a site already filed.

What they have in common:

- **A campaign is a generator of one shape and a reference.** Beyond agreement it has three outcomes: a hole, where the checkers accept and the reference refutes; a wrong refusal; and no verdict, a panic, a signal or the memory cap, counted by where it stopped.
- **A campaign that has not found a known hole has shown nothing.** The fourth version of the callback campaign was trusted only once it found the three holes on the compiler before their fixes, and one that counts which of its cases would have shown a lax rule said what a clean run could mean.
- **What a generator never makes is where the faults were.** A literal divisor, a body not built from a hidden call, a family whose constructors target no index: each clean run was a statement about the generator.
- **A campaign errs as a test does.** The self-test's first case for the third hole was wrong, one section's first run was ill-typed and was not counted, a hole was saved without the definitions it stood on, and one run left fifty core dumps, two gigabytes, on the disk. Every run was of a `dev` build, some of a tree with uncommitted changes, so none says what the released compiler does.
- **None of it is kept.** The scripts, their logs and the cases they found stand in a session's scratchpad.

## Known

- **`301`'s rules are a campaign's too.** The ways two cases can differ are stated and counted, so a kind a generator never makes is seen; the expected answer is independent; a case that must fail stands beside it; a run makes the same cases from its seed; and a failure is kept as a test of its own. Its seventh rule already has a wider search be a step a person starts.
- **What `301` weighs against is another thing.** "Random terms for the checkers" would mostly not type check, and for the checkers its case is "a row whose verdict is known and a change made to it". A generator of one shape over a small library, and a mutant of a module whose verdict is known, are neither.
- **The board is the calibration.** Each fixed ticket of [the soundness board](../../xboard/README.md) is a hole on the commit before its fix, with its witness, so what a campaign of the right shape must find is already written down.
- **The certifier is reached alone** through Curios/Core's text (`curios wonder --false --core -`), and both checkers through a program.
- **A hole is a ticket, and the rest are findings**, filed as [Pending work is owned by its specification](../design/pending-work-is-owned-by-its-specification.md) files each.

## Open

- **What a campaign is written in and where it lives.** A crate of the jig beside `xboard` and `xbench`, its generators drawing from `301`'s crate so that a case is its list of choices, replayed and shrunk from it; or scripts.
- **The references.** An interpreter of a fragment of Curios/Core is a second implementation to keep true, and the closed machine both checkers run is no reference for them.
- **What a sitting keeps.** A record as the bench files one, with the compiler's commit and profile, the seed, the counts of each kind made and of each outcome; and never a seed in place of a case.
- **Which build is attacked**, the released profile among them, where two checks of the trusted base do not run.
- **What bounds a run**: memory, time, the reduction budget an item gets, core dumps and the disk.
- **Whether a search follows coverage**, which `301` weighs a library for.
- **What starts one.** A person, or anything unattended, which is asked of the user on its own.

## Stages

1. **The harness and one campaign**, the recursive groups with their interpreter. Check: on the commit before each of the three fixes of 2026-12-01 it finds that fix's ticket, and on the fixed compiler it finds none; a case replays from its choices and shrinks to the ticket's witness or smaller.
2. **The other references**: the grid, the levels, positivity with the two shapes its generator lacked, the closed folds, and the mutants. Check: each is run against a fault planted for it, and finds it.
3. **Calibration against the board.** Each fixed ticket is marked with the campaign that finds it on its own commit, or as one no campaign reaches, with the reason.
4. **A sitting's record**, as *Open* settles it.
