# An equation is found once and no miss is answered

**Not refined yet.** This is a wart on a critical path: the elaborator reads the equations in force so at every stuck form it puts to them. It finds an entry again at each reading, by the depth of its frame and its key, and where there is none to find, each reader goes on with an answer of its own. An answer made up for a miss is wrong to give whether or not a caller reaches it today, which was not looked into: left alone, it waits for another fault to reach it. The certifier judges what the elaborator builds on its own, and reads an equation by its position (`Scope::spelled`, `curios-cert/src/certifier/scope.rs`).

**Its next step is a bounded investigation.** Can a reading find an entry once and hand on what it found, so that what reads it next takes an entry and not a depth and a key? It ends in a design with its stages, which names each place a miss can still arise and how it is refused there, or in what keeps an entry from being handed on.

## What is wrong today

- **One miss has four answers.** Where no entry stands under a key at a depth, `Context::own_bound` (`curios-elab/src/context/reduction.rs`) takes the frame's first equation (`unwrap_or_default`), and `Context::settling` (`curios-elab/src/context/scope.rs`) withholds the frame whole. `Frames::equations_held` (`curios-elab/src/context/frame/frames.rs`) counts a frame that does not stand as one that holds none, so any height up to that frame's end is taken as the entry's own. `Frames::spelling` and `Frames::spelling_again` answer `None`, which their readers take as a spelling no probe has asked for.
- **A miss may keep a spelling.** A spelling is kept one height up, and not reduced, where each entry its scan read stands one height down as it did. `stands_one_height_down` (`curios-elab/src/reduce.rs`) answers that by `own_bound`, so a miss there may be taken for an entry that stands. The entries it is asked of are a depth and a key each, recorded by the reduction that read them (`Stuck::read`), and a depth names whichever frame stands there when it is read back.
- **An entry is found again at each reading.** About thirty calls hand on a depth and a key, in `reduction.rs`, `scope.rs` and `reduce.rs`. `Context::settled_key` alone asks `Frames::scrutinee_equation`, `Frames::own_bound` and `Frames::spelling`, each of which walks to the frame, and `Frames::equations_held` counts the frame's equations at every asking.

## Known

- **An entry is not its equation.** An arm registers one equation under each spelling it is met by, each an entry of its own that may be an alias, and an entry may withhold or restate an equation registered in a frame outside (`ScrutineeEntry`, `curios-elab/src/context/frame.rs`). What is handed on names the entry, and says which equation it spells.
- **An entry is recorded under its key by exact lookup**, which [A refinement is keyed on the guard as written and decided at the read](../../../curios-elab/README.md#a-refinement-is-keyed-on-the-guard-as-written-and-decided-at-the-read) decides. That is how a probe finds one, and this leaves it as it is.
- **What probes cost is another specification's.** [A stuck form is put only to the equations it may meet](202-a-stuck-form-is-put-only-to-the-equations-it-may-meet.md) weighs an index over the entries and what a height records. A design here says what it leaves of either, and waits on neither.

## Open

- What names an entry past the reading that found it: one a reduction recorded, or one a spelling was kept for at a height past its own. A frame's number (`Frame::number`) tells apart two frames that stood at one depth, and no lookup by depth and key is handed one.
- How a miss that can still arise is refused: as an internal error that ends the declaration, or as a value each reader has to answer. It is never an answer of the lookup's own.
- Whether a position, as the certifier's, names an entry while entries stand aside and a frame's equations are settled apart.

## Verification and retirement

No reader of an entry goes on past a miss: `own_bound` takes no default, and a test asks of an entry that does not stand, and of one whose frame has been left and another entered at its depth, and is refused. No verdict of `/std` moves, its stored images are the bytes they were, the probes are put in the order they were, and the guard chain's looks are no more than they were (`guard_chain`, `curios/src/test_support/scans.rs`). The specification is retired with `curios-elab`'s README stating what names an entry, and what a lookup that finds none does.
