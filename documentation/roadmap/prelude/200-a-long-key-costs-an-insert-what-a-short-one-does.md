# A long key costs an insert what a short one does

**Not refined yet.** A key whose encoding leaves the `i31` costs a map's insert more than twice a short key's. It waits on the choice among three routes, each timed over the map.

## What is wrong today

- `Hash/hash` of a `Nat` of `2^20` or more, of an `Int` as large and of a `Str` past three bytes is a `Bytes` on the heap, built an append a byte, where a shorter one rides the `i31` ([A field is declared at the carrier its shape names](../../design/compilation/a-field-is-declared-at-the-carrier-its-shape-names.md)); a branch reads its digit through `$bytes/read`, and a leaf's key is encoded again where it is compared.
- Timed at `231acaf5d`, each workload a program in the shape of `spines` built by the release compiler, seven interleaved rounds, the slope between 200,000 and 1,000,000 inserts, median and span over the rounds: `spines`' keys 226.6 ns [221.7, 231.8] an insert, the same keys times a thousand and seven 548.8 [544.8, 563.3], and `"key/"` followed by the number 772.8 [769.6, 787.5].

## Open

- Which route: a key read through a prepared form `Hash/Key` supplies, a digit reader with a law to `Hash/hash`, which changes a public concept; the emitter keeping a recursion's unchanged `Bytes` argument resolved, as a loop keeps the run it last resolved; or `Hash/hash` building one flat run.

## Stages

1. **The routes timed.** Each route prototyped in a copy of the tree and read by a measurement of the bench's over the map, text keys beside the numbers; the one that costs the fewest declarations is taken, and its stages stated here.

## Verification and retirement

Verified by that measurement reading a long key's insert against a short key's; retired with the route's owner stating it.
