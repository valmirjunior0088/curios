# A list of declarations leaves `curios-core`

`curios-core` says of itself that it holds what a term is and nothing that judges one, and it holds a unit as it is stored: a list whose items are restored from their bytes when they are read, and the order they are filed in. The certifier judges [one item over an environment it is lent](../../../curios-cert/README.md#an-item-is-judged-over-an-environment-that-is-lent), so no judgment reads either, and whoever reads the trusted base reads both. This takes them out: `curios-core` holds a term and a declaration, and no list of them.

**Not refined yet.** It waits on nothing. Its next step is an investigation: what each stage below moves, counted on the tree as it stands then, and the two open points. The user set it apart on 2026-12-29, since it touches every stage that reads a predecessor and shortens no judgment.

## What is wrong today

Counted at `6648fed5a9`, a line being one neither blank nor a comment, outside tests.

- **The list and its bytes**: `items.rs`, 705 lines, and `item_run.rs`, 46.
- **The order items are filed in**: `order.rs`, 535.
- **The record a stage's result is reused by**: `trace.rs`, 330. The lowering, the elaborator and erasure each make one, and all three stand beneath `curios-unit`, so it leaves only for a place beneath them all.

## Stages

1. **Ordering and assembling leave the elaborator**, for `curios-unit`, and what the elaborator reads of a predecessor is asked through a trait of its own. Check: a recompile makes what a whole build makes, over the edits `std_recompile_census` compiles.
2. **A unit's list of declarations leaves `curios-core`.** Check: the certifier's closure holds no list of them, counted.

## Open

- **Where a stage's record goes.** Nothing beneath the lowering but `curios-core`, `curios-surface` and the foundations could hold `trace.rs`, and it is keyed by Core's names.
- **Where the list goes.** The crate that lowers makes it and tells a declaration by its place in it, but `curios-surface` stands beneath that crate, and its reader and printer of Core name the list. Either they take plain items, or the list goes to `curios-surface`.
- **What the certifier asks the list.** It keeps a verdict by the names its item reaches, which the list remembers beside the item (`Items::reached`, asked by `curios_cert::Standing::keep`). Taken by whoever holds the list, that answer would be another's word on the item.
- **Whether it is worth its reach.** `curios-elab`, `curios-erase` and `curios-surface` change what they read a unit by, and so do their tests, for some 1,620 lines out of the closure and no rule shortened.

## Verification and retirement

After each stage: the tests of every crate it touched, and the compiler's incremental and corpus tests. [The certifier's closure](201-the-certifiers-closure-holds-what-a-judgment-reads.md) lists `order.rs`. When the last stage has landed, `curios-core/README.md` states what the crate holds, and this file goes.
