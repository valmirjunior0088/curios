# A ring of functions is checked and erased in time near its size

Deciding that a group's functions terminate, and erasing the group, each grow far faster than the group where each function calls the next and the last the first. Without that, a large group is compiled in time near its size, as [Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) holds a stage to. No program is known to pay it: a ring of 25 is checked in 0.3 seconds, and the cost is large only in a group of many more. **Its next step is stage 1, a bounded investigation nothing holds back.**

## What is wrong today

The ring of `n` functions is `pub let f0(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => f1(p) end`, each `and` calling the next and the last calling `f0`. Each time in this section is one run under `--profile`, of a compiler built from `e335bfd14` with a change to how totality reads a record's fields, which no function of the ring answers, on a busy machine.

- **Erasing the ring costs about the fourth power of its size.** `erase_item` (`curios-erase/src/eraser/unit.rs`) is one span, and takes 30 ms, 441 ms and 6.84 s of its own time at 20, 40 and 80 functions, 14.5 and 15.5 times as much for twice the source.
- **Finding the ring to terminate costs about the cube of its size.** `group_totality` (`curios-analysis/src/totality.rs`) takes 13 ms, 95 ms and 950 ms of its own time at those sizes, over 62, 122 and 242 calls. The calls are about three a function, one of them its turn (`known_to_terminate`), which judges every function known before it again, and each call takes 3.6 and then 5 times as much for twice the functions. At 60 functions `decide`, which closes the calls, takes 42 ms of its own time beside the 357 of the walk that finds them.

## Known

- **A check of 25, 50 and 100 functions** took 0.30, 1.47 and 19.96 seconds in one run each, of the same build. At `de57b319a` it took 0.3, 2.6 to 2.8 and 37.0 to 37.4, in three runs, three and two, while the machine's load over a minute was 30 to 48 on its 16 processors. The two are of different builds, each on a busy machine, so they show neither that it has slowed nor that it has not.
- Between the two, `95f9ee707`, `9bfe9b9c2`, `9fe91e7fb`, `d19130525` and `2d237f38c` changed totality, to follow what a field stores.

## Open

- What each stage reads again for each function, and whether for each one that function names.
- What a call of `group_totality` reads more than once, the bodies among what it may, each of which names the whole group; and what a turn has to judge again of the functions known before it.
- Whether the two have one cause.

## Stages

1. **What each stage visits.** Samples of the terms that the walk of `group_totality`, with the calls its turns make, and `erase_item` enter, at three sizes, each double the last. The same samples are taken at the commit before `95f9ee707`. Where they are fewer there, the commit that added to them is found first. It ends with each cause named by the site and the slope that show it, and the next stages stated, a design for the turns among them where they need one.

## Verification and retirement

The samples of each stage grow under three times between one doubling and the next, held by a test at sizes where the cause fixed shows, and no verdict of `/std` moves. A ring is a growth of `growth_slopes`, under its slope in each stage it counts. The specification is retired with the documentation of both functions stating what each costs a group.
