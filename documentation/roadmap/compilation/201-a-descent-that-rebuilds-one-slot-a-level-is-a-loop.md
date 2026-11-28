# A descent that rebuilds one slot a level is a loop

**Not refined yet.** A recursion that rebuilds one slot of a row at each level and returns the row, as a trie's insert does, keeps a frame, a guard and a return a level, where a destination with a hole for that slot would make it a loop. It waits on a reading: whether a program pays enough for those frames to want the loop, which nothing has measured.

## What is wrong today

- [A recursion closed by a monoid is a loop](../../../curios-anf/README.md#a-recursion-closed-by-a-monoid-is-a-loop) makes a loop of a recursion whose leaves close their call with combines of one monoid, and rejects a destination with a hole for a row because a hole makes its slot mutable in every construction of the row. A descent that rebuilds one slot a level is no such recursion, so each level keeps its frame.
- `/std/Map`'s descent forks sixteen ways a level ([`Map` is a trie forking sixteen ways, and its shape is its API](../../../curios-prelude-build/README.md#map-is-a-trie-forking-sixteen-ways-and-its-shape-is-its-api)), so 65,536 keys fill four levels of branches and a leaf below them: an insert there is four frames, guards and returns beside the work of each level.

## Known

- The rejection states its cost, the slot mutable in every construction of the row, and nothing has weighed it against what the frames cost.
- The bench reads an insert's marginal cost already: `spines_insert_slope` (`xbench/src/measurements/map_insert.rs`), the slope of `spines` between two sizes.

## Open

- Whether a program pays enough for the frames to want the loop.
- Where it does, whether the destination is reopened for rows, the slot the loop writes declared mutable, or the descent is made a loop another way.

## Stages

1. **The reading.** A descent timed as written and as a hand-written loop in a scratch copy of the tree, below the language, the slot the loop writes declared mutable in both, so the two differ in the frames alone; read by `spines_insert_slope` on a quiet machine, the two interleaved. It ends with this specification dropped, where the frames cost nothing a reading tells from its span, or with the open decision put to a design.

## Verification and retirement

Stated once the reading says there is something to deliver: a loop that lands is verified by `spines_insert_slope`'s record, and retired with `curios-anf`'s README stating what a descent's destination is.
