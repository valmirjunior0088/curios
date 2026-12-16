# A long key costs an insert what a short one does

**What breaks today.** A map keyed by text, as `/std/Toml`'s tables are, takes 918 and 1,900 ns an insert at keys of five and ten bytes against 161 at three, the building of each key and 4 and 12 collections included (`spines_key_width_measurements`, its record 00): a key whose encoding leaves the `i31` is read through the heap at every branch and encoded again at every leaf.

**Not refined yet.** Its next step is a bounded investigation, stage 1: the three routes timed over the map, which also tells the map's share of those figures from the building of each key, and the figures put to the user under *Open*.

## What is wrong today

- `Hash/hash` of a `Nat` of `2^20` or more and of an `Int` as large is a `Bytes` on the heap, built an append a byte; a `Str` past three bytes encodes as the bytes it holds, which are on the heap already. A shorter one of each rides the `i31` ([A field is declared at the carrier its shape names](../../design/compilation/a-field-is-declared-at-the-carrier-its-shape-names.md)). A branch reads a heap key's digit through `$bytes/read`, and a leaf's key is encoded again where it is compared.
- Timed at `231acaf5d`, each workload a program in the shape of `spines` built by the release compiler, seven interleaved rounds, the slope between 200,000 and 1,000,000 inserts, median and span over the rounds: `spines`' keys 226.6 ns [221.7, 231.8] an insert, the same keys times a thousand and seven 548.8 [544.8, 563.3], and `"key/"` followed by the number 772.8 [769.6, 787.5]. The last includes building the text at each insert. The bench's `spines_key_width_measurements` reads keys of three, five and ten bytes at 161, 918 and 1,900 ns an insert between 25,000 and 75,000 inserts (its record 00), the last two with 4 and 12 collections where the first has none.

## Open

- Which route: a key read through a prepared form `Hash/Key` supplies, a digit reader with a law to `Hash/hash`, which changes a public concept; the emitter keeping a recursion's unchanged `Bytes` argument resolved, as a loop keeps the run it last resolved; or `Hash/hash` of a number building one flat run, which leaves a text key as it is, and which the entry "A number is hashed, and written as bytes, in the square of its length" rewrites as well.

## Stages

1. **The cost divided, then the routes timed.** `spines_key_width_measurements` is given a control that builds each key and inserts nothing, and its collections are read beside its times, so what is the map's is told from the key's own building and the collector's. Each route is then prototyped in a copy of the tree and read by it, and the user chooses among those that bring a ten-byte key's insert to a three-byte key's, the fewest declarations recommended; the route's stages are then stated here.

## Verification and retirement

Verified by that measurement reading a ten-byte key's insert at a three-byte key's, the building of each key told apart by stage 1's control; retired with the route's owner stating it.
