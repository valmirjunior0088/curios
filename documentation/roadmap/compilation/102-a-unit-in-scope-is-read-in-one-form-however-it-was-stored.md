# A unit in scope is read in one form however it was stored

**Not refined yet.** [`curios-unit`'s README](../../../curios-unit/README.md#a-unit-is-a-function-of-what-it-was-compiled-from) holds that two compilations of one text against one scope store the same bytes. A unit compiled after another reads it in another form according to how it was come by: compiled in the same process, its module is what its elaboration gave it, positioned and with the sharing its elaboration built; restored, its items are consed, each run's members sharing one table and no two runs sharing a node. The elaborator decides by two terms being one allocation at dozens of sites, some of which decide what a declaration asks, so the unit after it files another record for one text against one scope. It waits on what restoring a unit in one form costs.

## What is wrong today

- Probed at `e3cee24cf` through `curios check` over a `CURIOS_CABINET` of the probe's own: a package `dep` declaring `Item`, `item(s: Str) -> Item` and a `Row` of an `Item` and a `List(Item)`, and a package `app` depending on it with `longs(r: Row, s: Str) -> Row => Row { ..r, aliases = [..r.aliases, item(s)] }`. `app` filed by the command that compiled `dep` stores another `unit` than `app` filed over that command's cabinet with `app`'s object taken out, `dep` restored and `app` alone compiled.
- A restored unit is consed a run at a time: a filing writes the items it made as one run (`curios_core::ItemRun::of`), each item a unit kept from its baseline is named by the digest it was restored with and found in the run it was first filed in, and a run is restored through a pool of its own (`ItemRun::members`). As filings accumulate, a cabinet merges an object's packs, and the runs of each kind in them are run again into one (`Packs`, `curios-verdict/src/packs.rs`; `curios_unit::repacked`). So two items of one unit share a node where they were filed in one run or merged into one, and how a unit in scope shares follows its filing history: one stored before a merge and after it hands its readers two forms.
- What a declaration reads of a unit in scope carries the unit's positions where it was compiled in the same process, and a declaration files the places of its own text alone for that reason (`checked_proof_positions`, `curios-elab/src/totality.rs`): a filter answering for the positions, and nothing answering for the sharing.

## Known

- Within a unit, what a declaration reads of its neighbours is one form ([A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md)): every one is consed in one table of the compile as it is published, however it was come by, a kept one as it is first read.
- Handing a unit on as a cabinet would restore it does not make one form: what a cabinet restores moves with its merges.
- Consing where a unit is assembled is rejected in `curios-unit`'s README, a keystroke paying for a unit nothing follows and no cabinet files; storing every item of a unit as one run at each filing rewrites the unit whole for a leaf edit, which the same README rejects.

## Candidates

- **A unit restores through one consing table of its own.** Each node of an item restored is looked up by its spelling, as `curios_core::Sharing` adopts one, rather than by its place in its run, so a unit's items are canonical across every run they were stored in, merged or not; a unit compiled in this process conses what it made into its baseline's table and hands that on, so in hand and restored are one form under every filing history.
- **Each declaration of a unit in scope consed into the reading compile's table as it is first read.** One form by construction, and every compile, a keystroke's among them, conses what it reads of its scope, the standard library first; it brings the scope in, against `Established`'s account of a scope read where it stands (`curios-elab/src/established.rs`).
- **Each stored item restored alone**, sharing nothing with another: one form, and every reader of a unit in scope holds each item's own nodes, more than one table of them holds, with no shortcut taken across two of them.

## Waits on

What restoring a unit through a table of its own costs a program over `/std` and a keystroke, against today's pool, which decides between the first candidate and the others. Where it is settled, the place filter of a declaration's own text is retired with it, no term a declaration reads then carrying another declaration's position.
