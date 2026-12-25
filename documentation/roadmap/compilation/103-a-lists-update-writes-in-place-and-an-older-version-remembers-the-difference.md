# A list's update writes in place, and an older version remembers the difference

**What breaks today.** A program that writes into a list in a loop, to fill a table, to sort or to shuffle, pays the square of the list's length: `List/set` copies the whole list at every step, for most lists a program builds. `rand/shuffle` is one of them: 0.7 s at 16,000 elements, 2.4 s at 32,000 and 10.2 s at 64,000, seen on 2026-12-22 on a loaded machine with a compiler built from the housekeeping branches over `2d135ee13`. An update writes in place only where `curios-cps`'s sharing analysis (`curios-cps/src/sharing.rs`) proves the list unshared, and it proves it for few.

**The list itself becomes cheap to write**, whoever holds it and however the program is written (decided by the user on 2026-12-22). **Its next step is the prototype**, in a scratch tree, and its figures go to the user before anything lands.

## What is wrong today

Seen: a list grown by appending `5` to one element `n` times, then written once at each index, is written by `List/overwrite` in `cps-optm` where that first element is `n + 1`, and by `List/set`, a copy at each write, where it is `n` or `7`, where the loop takes a step of `Io` in each round, and where the list is mapped before it is written: `list_write_census`, record 00. Four causes, each read in `curios-cps/src/sharing.rs` and `curios-cps/src/sharing/judgment.rs`, and each with a program that holds it alone: a list is judged shared where it holds what may be an object something else holds, as any answer of a step of `Io` may; a list some constant may be is never written; a loop in `Io` hands its list through a closure, which captures it; and what a `List/map` answers is a parameter, and so shared. A fifth is read in the code, and no program met holds it: an update at an index a jump handed on is refused, though it is the index an element was read at before the jump, since the judgment names an index by its value (`Index`, `curios-cps/src/sharing/places.rs`) and the parameter it was handed to is another; `/std/Map`'s insert hands no index on. A program meets one or another of them almost always, and only `wonder --name <PATH> --footprint` says so.

Two loops show it with nothing else in the way, the first by the first cause and the second by one more:

- **A new list holding something shared is copied by every update after it.** Shown on 2026-12-23 by `wonder --name /probe --footprint`, over a list literal of four values built from the program's arguments: a loop that stores one value `q` at each index and reads `q` afterwards counts one refused write, "something else may hold" the list. Control: the same loop storing a value built for each index, a `List/overwrite` in `--stage cps-optm`. Both answer right, and the first copies its list at every turn. The judgment (`curios-cps/src/sharing/judgment.rs`) says of a list that it is owned or shared, and one holding something shared is shared, though its own storage is held by nothing else. A row has the word a list lacks: a slot stated shared leaves its row owned.
- **Two elements of a list exchanged through their indexes copy the list twice.** Shown on 2026-12-23 in the same way: a loop that reads the elements at `j` and at 0 and stores each at the other's index counts two refused writes. Control: the same loop storing at each index a value built of the element read there, which overwrites both times. The first update stores an element that still stands at its own index, so it is held twice until the second, and the judgment lifts an object out of one place at a time. A sort in place pays this at each exchange. It is the exchange `shuffled` (`curios-prelude-build/std/rand.crs`) makes at each step.

## The design

- **A list has a fourth shape, a version**, beside the leaf, the node and the view: its length, and either a payload or, where it holds none, an index, the element that stood there and the newer version. `List/set` on a leaf, a node or a view copies once, as today, and answers a version. On a version that holds its payload it writes there, hands the payload to a new version, and turns the old one into the difference.
- **Leaves stay as they are.** An inline read asks whether it holds a leaf and loads its payload, so a leaf never changes under it, and a constant, which is a leaf, is copied and never written.
- **A payload handed out is sealed.** A view, a list the host is handed, what `List/map` keeps while it calls the program's function, and a run a loop keeps are taken from a version through one helper, which marks the payload as never written again; a later `List/set` copies.
- **No leaf a program can name is made over a version's payload.** `List/overwrite` writes into any leaf the analysis calls unshared, and an older version still reads through that payload. `ListSettle` hands a version on as it is.
- **An older version takes a payload of its own** at its first read, once, and is flat from then on: the one copy its `List/set` pays today. A `List/set` takes a fresh payload after as many writes as the list is long, so a write is constant on average, and an older version's first read costs at most the list's length.
- **A short list is copied**, below a fixed length, 32 say: the copy has a bound, and costs about what a version would. So a `Map`'s nodes, of sixteen slots, stay `List/overwrite`'s, and the analysis stays for them.

**What still copies at every step:** a loop that writes and also cuts a view, maps, or hands the list to the host in each round, as it does today.

**What it reverses.** [A value costs when it is kept, not when it is named](../../design/compilation/a-value-costs-when-it-is-kept-not-when-it-is-named.md) writes into a list only what is "proved at compile time and never tested at run time, so no count and no flag rides a value", for the traffic of counts and for an undercount that corrupts a shared value: a version has no count, and its payload is the flag. [`curios-emit`'s README](../../../curios-emit/README.md) rejects a moving owner mark on a rope, whose soundness rests on the mark staying unique through every path that copies a node: here the mark is the payload's own field, and `List/set` alone moves it.

**Rejected.** A proof of sharing that reaches further, one rule for each way a list is wrongly called shared: a program outside its rules copies its list at every step still, and the next cause asks for the next rule. Two such rules are drawn for the loops above, and are what is left where the prototype fails: a list stated owned with its elements shared, as such a slot is; and the element is taken out of the index the next update writes before it is stored, where both updates stand in one block.

**Rejected.** A writable list the author asks for: a second way to write every such loop.

## How peers answer it

- **Rocq** has Baker's persistent array in its kernel, `Array` or `Updated of int * 'a * 'a t`, every read turning the older version into the newest ([`parray.ml`](https://github.com/rocq-prover/rocq/blob/master/kernel/parray.ml)). Its `map` copies, "to avoid doing n reroots".
- **Haskell** moved `DiffArray` out of its `array` package in 2009 for its performance ([the proposal](https://gitlab.haskell.org/ghc/ghc/issues/3370)); the cause was not found, and it is the reason for a prototype.
- **Lean 4** counts references where a program runs and writes an array in place where the count is one ([Counting Immutable Beans](https://arxiv.org/abs/1908.05647)). Curios's values are the engine's to collect and carry no count.
- **Roc** writes in place where the count is one and copies otherwise ([its reference](https://www.roc-lang.org/docs/main/langref/expressions/)), its compiler deciding where counts are raised, and such copies come back there ([#13861](https://github.com/roc-lang/roc/issues/13861), [#14079](https://github.com/roc-lang/roc/issues/14079)).
- **Clojure** has transients, a set of operations apart, `assoc!` beside `assoc` ([its reference](https://clojure.org/reference/transients)).

## Open

- **What seals a list that is only read.** A version is read by two calls where a leaf is one array access, so a table filled once and read many times is read slowly until it is sealed; and a loop that reads and writes in each round must not seal it, or it copies in each.
- **Whether Binaryen or the engine may move a read of a payload past a write of it.**
- **What the objects cost the collector**, one a write.

## The prototype

It passes where each holds, and otherwise the choice goes back to the user, with the proof as the other design:

1. `rand/shuffle`, the five programs of `list_write_census` and the two loops above take about twice as long at 64,000 elements as at 32,000.
2. `programs/walk`, `spines` and the records of a `Map`'s insert do not move.
3. A list of 64,000 written once at each index and then read whole ten times takes less than today, the reading reported by itself beside a leaf's.
4. An older and a newer version read in turn; a view cut and the list then written; and a list of 40 kept under one name, written, stored in a field read by its index alone, taken out and written again, the first name read last: each prints what it prints today.

The delivery's stages are cut from what it shows.

## Verification and retirement

The four hold on the delivered compiler, the third group as programs run through `curios`'s. The decision and the README named above state the version and what seals one, `list_write_census` counts what is left to copy, and this file is deleted.
