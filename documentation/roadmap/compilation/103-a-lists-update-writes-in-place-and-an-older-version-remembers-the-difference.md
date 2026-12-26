# A list's update writes in place, and an older version remembers the difference

**What breaks today.** A program that writes into a list in a loop, to fill a table, to sort or to shuffle, pays the square of the list's length: `List/set` copies the whole list at every step, for most lists a program builds. `rand/shuffle` is one of them: 0.7 s at 16,000 elements, 2.4 s at 32,000 and 10.2 s at 64,000, seen on 2026-12-22 on a loaded machine with a compiler built from the housekeeping branches over `2d135ee13`. An update writes in place only where `curios-cps`'s sharing analysis (`curios-cps/src/sharing.rs`) proves the list unshared, and it proves it for few.

**The list itself becomes cheap to write**, whoever holds it (decided by the user on 2026-12-22, and this design on 2026-12-26 with the figures below), but in the few loops [The design](#the-design) names. A prototype of it answers as the compiler does today and takes time that grows with the writes ([What the prototype showed](#what-the-prototype-showed)). **Its next step is a delivery, stage 1**, which waits for nothing.

## What is wrong today

Seen: a list grown by appending `5` to one element `n` times, then written once at each index, is written by `List/overwrite` in `cps-optm` where that first element is `n + 1`, and by `List/set`, a copy at each write, where it is `n` or `7`, where the loop takes a step of `Io` in each round, and where the list is mapped before it is written: `list_write_census`, record 00. Four causes, each read in `curios-cps/src/sharing.rs` and `curios-cps/src/sharing/judgment.rs`, and each with a program that holds it alone: a list is judged shared where it holds what may be an object something else holds, as any answer of a step of `Io` may; a list some constant may be is never written; a loop in `Io` hands its list through a closure, which captures it; and what a `List/map` answers is a parameter, and so shared. A fifth is read in the code, and no program met holds it: an update at an index a jump handed on is refused, though it is the index an element was read at before the jump, since the judgment names an index by its value (`Index`, `curios-cps/src/sharing/places.rs`) and the parameter it was handed to is another; `/std/Map`'s insert hands no index on. A program meets one or another of them almost always, and only `wonder --name <PATH> --footprint` says so.

Two loops show it with nothing else in the way, the first by the first cause and the second by one more:

- **A new list holding something shared is copied by every update after it.** Shown on 2026-12-23 by `wonder --name /probe --footprint`, over a list literal of four values built from the program's arguments: a loop that stores one value `q` at each index and reads `q` afterwards counts one refused write, "something else may hold" the list. Control: the same loop storing a value built for each index, a `List/overwrite` in `--stage cps-optm`. Both answer right, and the first copies its list at every turn. The judgment (`curios-cps/src/sharing/judgment.rs`) says of a list that it is owned or shared, and one holding something shared is shared, though its own storage is held by nothing else. A row has the word a list lacks: a slot stated shared leaves its row owned.
- **Two elements of a list exchanged through their indexes copy the list twice.** Shown on 2026-12-23 in the same way: a loop that reads the elements at `j` and at 0 and stores each at the other's index counts two refused writes. Control: the same loop storing at each index a value built of the element read there, which overwrites both times. The first update stores an element that still stands at its own index, so it is held twice until the second, and the judgment lifts an object out of one place at a time. A sort in place pays this at each exchange. It is the exchange `shuffled` (`curios-prelude-build/std/rand.crs`) makes at each step.

## What the prototype showed

Built over `1acd00d17` on 2026-12-25 and 2026-12-26, in `curios-emit` alone, what each operation weighs in `curios-cps` left as it was. Seventeen programs print what they print today: older and newer versions of a list read in turn, a window cut and the list then written, lists joined, mapped and compared after a write, five hundred writes over forty-one elements, a list held in a field and taken out, a program that goes back to an earlier version and on from there, and the loops below. So do lists that hold their own past, three tasks on one list, each stopping between its steps, and four thousand operations drawn at random over 36 lists of 31 to 64 elements, from each of forty seeds. Instructions in billions, less the same program's at one element:

| A loop over a list of | today, 16,000 | 32,000 | prototype, 16,000 | 32,000 | 64,000 |
| --- | --- | --- | --- | --- | --- |
| one write at each index, the list holding what a step binds | 2.90 | 11.81 | 0.016 | 0.032 | 0.063 |
| the same in a loop of `Io` | 2.90 | 11.82 | 0.021 | 0.042 | 0.078 |
| `rand/shuffle` | 5.91 | 23.87 | 0.155 | 0.313 | 0.627 |
| two elements exchanged by their indexes | 5.79 | 24.62 | 0.027 | 0.055 | 0.112 |
| the same exchange, written first and read second | 5.92 | 24.63 | 0.038 | 0.073 | 0.149 |
| one write at each index, then the whole read ten times | 2.91 | 11.84 | 0.031 | 0.059 | 0.118 |
| one write at each index, proved in place today | 0.011 | 0.022 | 0.010 | 0.021 | 0.040 |

`programs/walk`, `trees`, `churn` and forty thousand inserts and reads of a `Map` do not move past what the measure tells apart.

**The copy moves from the write to the reads of an older version.** A read of one walks what was written since, and a version whose reads have walked as many steps as the list is long takes a payload of its own, the copy its write pays today. So a program that keeps every version pays for what it reads of them, and for nothing else. Over a list of 100, by the writes:

| Every version kept, and | today, 16,000 | 32,000 | 64,000 | prototype, 16,000 | 32,000 | 64,000 |
| --- | --- | --- | --- | --- | --- | --- |
| none read | 0.028 | 0.625 | 1.815 | 0.016 | 0.030 | 0.061 |
| each read once, the newest first | 0.042 | 0.649 | 1.867 | 0.052 | 0.103 | 0.216 |
| each read once, the oldest first | 0.036 | 0.642 | 1.854 | 0.073 | 0.145 | 0.288 |
| the same, the program going back one version every 99 writes | 0.040 | 0.644 | 1.855 | 0.072 | 0.142 | 0.283 |
| each read whole, the newest first | 0.228 | 1.025 | 2.613 | 0.567 | 1.139 | 3.152 |
| each read whole, the oldest first | 0.230 | 1.028 | 2.625 | 0.621 | 1.459 | 2.931 |

**A program that keeps every version and reads each whole is the one it makes dearer.** Its reads of a version walk as many steps as the list is long and then take the copy its write pays today, so it pays for both: 2.7 times today's at 16,000 writes, and little more than today's at 64,000.

Today's rows jump between the first two sizes, where the one that copies nothing does not: the jump is the price of holding the copies.

**A program that takes lists out of values of any type compiles a little dearer**, each such place testing for one shape more: `programs/spines` takes 8.477 before it has run anything, where it takes 8.370, 1.3 per cent. As it runs, from 1 insert to 400,000, it takes 1.686 where it takes 1.676, 0.6 per cent.

**A version kept holds what was written after it.** It reaches the versions made from it, up to as many as the list is long, and with each the element its write replaced, which no name may reach any more and which today is let go at once. It lets them go where it takes a payload of its own, which a version seldom read may never do, or is dropped. A program that keeps a list of 128 and replaces its first element 126 times, each time by a list of 20,000, holds 654 MB at its peak, where it holds 172 today.

**A read of a written list outside a loop is a call**, where a leaf's stands in line, since such a list stays a version: about 50 instructions more a read, 7 per cent of a program that does almost nothing else. A list never written is read as it is today.

Not measured: time by the clock, and what an object for each write costs the collector.

## The design

- **A list has a fourth shape, a version**, beside the leaf, the node and the view: its length, and either a payload or, where it holds none, an index, the element that stood there and the newer version. `List/set` on a leaf, a node or a view copies once, as today, and answers a version. On a version that holds its payload it writes there, hands the payload to a new version, and turns the old one into the difference.
- **A version counts those behind it**, one more at each write. Where they are as many as the list is long, the next `List/set` takes a fresh payload and leaves the old one where it is, sealed. So a write is constant on average, and no older version is further from a payload than the list is long.
- **An older version is read through the newer ones.** The first on the way whose write was at the index asked for holds what stood there, and otherwise the payload they lead to does. It counts the steps its reads walk, and takes a payload of its own where they are as many as the list is long, and where it is written, cut, handed out or copied into a list it was joined to: a copy of that payload, with what was written since put back. A read stops where the count is full, so however far a version is from a payload, all its reads together walk no further than the list's length before the copy. From then on it is a version as any other, read and written in place. It keeps its count, since those behind it read through it still. A joined list never flattened, asked for an element that stands in a version, reads that version so and copies nothing.
- **Leaves stay as they are.** An inline read asks whether it holds a leaf and loads its payload, so a leaf never changes under it, and a constant, which is a leaf, is copied and never written.
- **A payload handed out is sealed**: a view's, a list's the host is handed, one several lists are built into, and what `List/map` keeps while it calls the program's function. Each is taken through one helper, which marks the payload as never written again, and a later `List/set` copies.
- **A list only read is sealed by its reads.** A version that holds its payload counts its reads since it was last written or took that payload, and seals its payload where they are as many as the list is long. A loop then keeps its run and reads it as it reads a leaf's, and the copy a later write takes is paid for by those reads. A loop that reads fewer times between two writes seals nothing, and is linear in its reads and writes all the same.
- **No leaf a program can name is made over a version's payload**, since `List/overwrite` writes into any leaf the analysis calls unshared. `ListSettle` hands a version on as it is, and the one leaf made over such a payload is a view's base, which nothing names.
- **One function writes a list the long way**, `List/set`'s, told by its caller whether the analysis proved that nothing else holds the list. Told so, it writes into any version that is not sealed, and answers a leaf where it copies, so the next such write is made there. `List/overwrite` is the write into a leaf and a call of that function, and nothing more, since a loop the analysis proves pays for what stands there at every step.
- **A short list is copied**, below a fixed length: the copy has a bound, and costs about what a version would. So a `Map`'s nodes, of sixteen slots, stay `List/overwrite`'s, and the analysis stays for them. The prototype copies below 32, which stage 2 measures.

**What still copies at every step, as it does today:** a loop that writes a list and cuts a window of it in the same round, which a match on `[h, ..t]` does where the optimizer does not read it by its index; one that writes the same older version again and again, each write making a list of its own; and one whose round goes through the whole list anyway, to map it, to join it or to hand it to the host. A loop that reads at each write the version made `d` writes before walks `d` steps for it.

**An older version read whole walks as many steps as the list is long, and then takes its payload all the same.** A rule that is not told what is still to be read cannot spare them. `List/fold` could tell it, since it reads every element: with its list sealed ahead of the loop, an older version would take its payload at once, and any version would be read in line from the first element, where as many reads seal it by the end in any case. By the time a fold's reads are emitted it is a loop as any other, so that takes an operation of its own, from `curios-erase` to `curios-emit`, and stage 2 measures whether it earns one.

**Neither Binaryen nor the engine moves a read of a payload past a write of it**, by their sources. Binaryen orders any read of a mutable array against a write of one (`ir/effects.h`, version 133), and Wasmtime 50 holds the elements of one array type in one region of memory and marks no load of them as one that may move (`gc_memflags`, `wasmtime-internal-cranelift`).

**What it reverses.** [A value costs when it is kept, not when it is named](../../design/compilation/a-value-costs-when-it-is-kept-not-when-it-is-named.md) writes into a list only what is "proved at compile time and never tested at run time, so no count and no flag rides a value", for the traffic of counts and for an undercount that corrupts a shared value. A version's count is of writes and not of who holds it: only `List/set` raises it, by one, and no copy or drop of a reference touches it. A read writes too: it counts itself, or the steps it walks, and that count stops at the list's length, where the payload is sealed or taken, until the next write. Neither count can corrupt anything by being wrong: they say when a payload is taken afresh, and decide no other write. What must be right is the seal, that a payload handed out is marked before anything else reads it. A list proved alone has no older version anyone can still read, since the analysis states shared what is set from a list that lives on, and whatever is made of it. [`curios-emit`'s README](../../../curios-emit/README.md) rejects a moving owner mark on a rope, whose soundness rests on the mark staying unique through every path that copies a node: here the mark is the payload's own field, and an update alone moves it.

**Rejected.**

- **A count begun again where an older version takes a payload of its own**, as the prototype's first form did. A program that goes back one version and on from there makes the way to a payload longer each time: 0.345, 1.347 and 5.324 billion instructions at 4,000, 8,000 and 16,000 writes, where the count kept took 0.089 at the last, each with an older version still copied at its first read. The first version, kept, holds every one made after it.
- **An older version copied at its first read**, as the prototype's second form did: the exchange written first and read second copied its list at every step, 6.4 and 16.1 billion instructions at 16,000 and 32,000 elements with the compile, where the one that reads first took 3.2 and 3.3.
- **A write made in the version before it**, where that one was written at the same index and nothing but the versions behind it reads it, so that a version kept holds less. The analysis would have to state a third thing of a list, beside owned and shared: read by its older versions alone.
- **An older version sealed as it takes a payload**, flat from then on: the next write of it copies a second time.
- **Every read turning the version it reads into the newest**, as Baker's array does: two versions read in turn move the payload at each read, where here each is left where it is, and has a payload of its own once its reads have paid for one.
- **The version's arms left out of a module that updates no list.** What they cost is measured in one that does, `programs/spines`, whose `Map` writes its nodes: 1.2 per cent of its compile, which it would go on paying. `programs/walk`, `trees` and `churn`, which name no update, do not move, and each helper would have two bodies.
- **A proof of sharing that reaches further**, one rule for each way a list is wrongly called shared: a program outside its rules copies its list at every step still, and the next cause asks for the next rule. Two such rules were drawn for the loops above: a list stated owned with its elements shared, as such a slot is; and the element taken out of the index the next update writes before it is stored, where both updates stand in one block.
- **A writable list the author asks for**: a second way to write every such loop.

## How peers answer it

- **Rocq** has Baker's persistent array in its kernel, `Array` or `Updated of int * 'a * 'a t`, every read turning the older version into the newest ([`parray.ml`](https://github.com/rocq-prover/rocq/blob/master/kernel/parray.ml)). Its `map` copies, "to avoid doing n reroots".
- **Haskell** moved `DiffArray` out of its `array` package in 2009 for its performance ([the proposal](https://gitlab.haskell.org/ghc/ghc/issues/3370)); the cause was not found, and it is the reason for a prototype.
- **Lean 4** counts references where a program runs and writes an array in place where the count is one ([Counting Immutable Beans](https://arxiv.org/abs/1908.05647)). Curios's values are the engine's to collect and carry no count.
- **Roc** writes in place where the count is one and copies otherwise ([its reference](https://www.roc-lang.org/docs/main/langref/expressions/)), its compiler deciding where counts are raised, and such copies come back there ([#13861](https://github.com/roc-lang/roc/issues/13861), [#14079](https://github.com/roc-lang/roc/issues/14079)).
- **Clojure** has transients, a set of operations apart, `assoc!` beside `assoc` ([its reference](https://clojure.org/reference/transients)).

## Stages

### Stage 1: a list has a version

In `curios-emit`: the shape, the helper that gives a version its payload, and each reader and writer of a list as *The design* states it. In `curios-cps`: what an operation that takes a list out of a value weighs (`Intrinsic::weight_of`), stated again, since each such place tests for one shape more: `ListSlice` weighs 2 where it weighed 1, and `ListFlat(16)` 55 where it weighed 51. That crate inlines by those weights, so what it inlines may move. With them go the documents the version makes false: the decision named above, which says what a version's count is; and in `curios-emit`'s README the shapes a rope is entered through, the run a read in a loop keeps, what may write below a run's length and the rejected owner mark, beside a section of its own for the version. `curios-cps`'s README says what an overwrite does with a list that is no leaf, and that a list set from one that lives on is stated shared, which versions rest on.

**Check.**

- The programs of *What the prototype showed* are tests, each printing what it prints today, and so are lists of 31, 32 and 33 elements written, read and written again.
- A table of written programs crosses what is done to a list with the shape it is done to: a write, an overwrite, a read, a window, a join and a map, over a leaf, a node, a view, a version with none behind it, one with some behind it, an older one, and a sealed one. Each prints the answer and every list it began with, which is what today's compiler prints.
- A program of operations drawn at random over lists of 31 to 64 elements, and one that goes to the places a slip would show, two writes at one index, a version read to exactly the list's length in steps, one that took a payload among older ones, and a version joined to a list, print what plain lists print. Each differs once a rule is left out: that a payload handed out is sealed, that the first version on the way written at the index answers, that a loop keeps the run of a sealed payload alone, and that taking a payload puts the way to it back.
- A loop the analysis proves is handed a list set from one that lives on, and the older is read last: it prints what it prints today, and none of its writes is a `List/overwrite`. With the older let go, each of them is.
- Each loop of the two tables takes about twice as much at 64,000 as at 32,000, counted and not timed.
- `every_intrinsic_weighs_what_its_lowering_emits` holds the weights, and `programs/spines`, `walk` and the `Map` program are counted again once those are stated: the figures above were taken with the old ones.
- `list_write_census` counts what it counted, its words no longer calling a `List/set` a copy.

### Stage 2: the length below which a list is copied is measured

A measurement of the bench writes a list at each index in turn, a million writes at every length from 4 to 256, once with every list copied and once with every list a version, and the constant is the length the two cross at, stated beside the record that shows it. The same sitting takes a version read whole, as it is and with its payload sealed ahead of the loop; and, by the clock, the loops of the two tables, and `programs/walk` and `spines`; and the most memory each holds.

**Check.** The record is what the constant cites. `Map`'s nodes stay on the copying side of it, or what an insert then costs is stated and weighed.

## Verification and retirement

Both stages hold on the delivered compiler. The decision and the README then own the version, its count and what seals it, `list_write_census` and `xbench/src/measurements/list_writes.rs` name them in place of this file, and this file is deleted.
