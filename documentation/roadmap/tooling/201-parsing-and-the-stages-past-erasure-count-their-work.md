# Parsing and the stages past erasure count their work

**Not refined yet.** [Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) is held by counting each stage's work as a program grows, and the one count there is, a look, is a read of a Curios/Core term: parsing, the ANF optimizer, explication, the CPS optimizer and emission read none, so `growth_slopes` states them uncounted (`xbench/src/measurements/growth.rs`), and a growth quadratic in any of them is held by nothing. [The optimizers read in parallel and write in order](../compilation/303-the-optimizers-read-in-parallel-and-write-in-order.md) waits on it to tell whether one of those stages is superlinear. **Its next step is a design, put to the user**: what counts each stage's work, of the ways *Known* names.

## What is wrong today

- **A look counts no work of theirs.** `growth_slopes` (`xbench/src/measurements/growth.rs`) reads each stage's looks, the tally `curios::TALLIES` hands the recorder, of `curios-core`'s count of reads of a Curios/Core term (`curios_core::looks`). Parsing reads source text and the four stages from the ANF optimizer to emission read ANF and CPS, so each reads nought looks at every size of every growth.
- **What is recorded of them is no bound.** Their bytes and allocations are recorded, and a figure that moves from run to run is never asserted ([A measured figure is counted where it can be, and gated only where it repeats](../../design/a-measured-figure-is-counted-where-it-can-be-and-gated-only-where-it-repeats.md)). In `growth_slopes`' record 02, parsing's, explication's (the record's `cps`) and the CPS optimizer's read alike in every group, and emission's and the ANF optimizer's move with the keys a run draws; what repeats there repeats by what the code holds today, which nothing states.

## Known

- **ANF and CPS keep every node in one arena.** `curios-common`'s `Arena` (`curios-common/src/arena.rs`) is the slot vector both representations hold their entities in, read through `get`, `get_mut`, `iter_live` and `slots`: a count of its reads would stand to the four stages as looks stand to Core, counted at one site for all four.
- **The parser reads its source through one state.** `ParserState` (`curios-parse/src/state.rs`) holds the offset its primitives read from, so the parser's reads are counted where the state hands out its text.
- **A count a program keeps for each thread rides every span.** It is handed to the recorder as a `Tally` (`curios-profile/src/trace.rs`), beside the allocator's counts and the looks.
- **Binaryen and Cranelift are held to none**: no guarantee of the pipeline rests on either (`.claude/rules/runtime.md`).

## Open

- Whether a count of arena reads repeats from run to run, where an optimizer's order follows a map's.
- Whether a stage's count takes in what the stage keeps beside the arena. A count of the arena's reads sees a pass that reads the module again, as an analysis that takes a round for each link of a chain of calls does, and is blind to one whose work is over tables of its own: an analysis of what each function hands on (`curios-anf/src/summary.rs`) that found what a closure does anew for each value the closure is handed to would cost the cube of a function's width, and read no block more.
- Whether the parser's count is of the characters it reads, or of the places its primitives stand at.
- Whether each count is a tally of its own, or one count of the reads of every representation.

## Verification and retirement

Every stage `growth_slopes` states uncounted is counted, its count repeating from run to run, and a growth made quadratic in that stage in a scratch build fails the measurement. The specification is retired with the measurement's own documentation stating what counts each stage.
