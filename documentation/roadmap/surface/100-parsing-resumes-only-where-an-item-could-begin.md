# Parsing resumes only where an item could begin

**A bug.** A file's text is read past each broken item, and an inline module's is not: it is read whole or not at all (`parse_top_mod`, `curios-surface/src/parse/top_level.rs`), so one broken item in it costs each of its siblings and refuses each name that reaches one. That costs a program diagnostics its author did not cause, and hides ones the author did.

**Its next step is a delivery, stage 3.** It waits on no other specification. The user settled its design on 2026-12-19. How a file is read past a broken item has landed, and [its decision](../../../curios-surface/README.md#a-broken-item-stays-in-the-tree-and-strparse-is-whole-or-nothing) states it.

## What is wrong today

Seen with the compiler built from `7c9899e88`: over `pub mod inner { pub let one: /std/Nat = ; }`, `/inner/one` is told also that `/inner` names no module, and a sound sibling of `one` is lost with it.

## The design

- **An inline module's reading resumes where a file's does**, its items' column being its own first one's. Brackets are not read, save the braces that find its `}`.
- **An inline module is read by the same loop as a file.** Its body ends at the `}` that balances its `{`, or at one that begins its line nearer the margin than its items, which says a brace within was left open. That `}` ends the list where it stands and is no candidate, though the broken item had read past it.
- **A module is left open only where the `}`s ahead are too few to close every module open there**, and the margin then says which: it ends where something stands no deeper than the module and nearer the margin than its first item. The missing `}` is a broken item there, and what follows is the module's neighbour, a program's final term included. So a text whose modules are all closed is read as it is today, at whatever column its lines stand.
- **Strict readings refuse at any depth.** `str::parse` and the formatter refuse at the first broken item, an inline module's among them.

## Stage 3: an inline module is read item by item

`parse_top_mod` reads its body by `curios_parse::recover_until`, to its `}`, and is handed how many modules stand around it. The `}`s ahead are counted once and remembered at each line (`memoize`), so modules left open one after another cost one reading of the text. `TopBroken` holds its `ParserError`, which `str::parse` and the formatter refuse with, at any depth; `Form::of` takes a text whose broken item reaches its end for a program, at any depth. The README's decision and its **Rejected** paragraph are restated, and this file is deleted.

**Check.** `/inner/one` and `use /inner/{one}` are withheld, `use /inner/*` brings what the body read, and a sound sibling binds, at the first depth and the second. A name the module does not hold is still refused. A `}` inside a block string, and one closing a brace of the item's own, close no module. A module never closed is told of its `}` at the item after it, and that item, a second module and a program's final term after it are read; with a broken item of its own it is told of both. With an inner module left open, the missing `}` is told at the item after it, and that item is read in the outer module. A `{` left open by a module's last item costs that item alone, where the item fails short of the module's `}` and where it fails past it: `pub let one: { a: /std/Nat` before the `}` is told one error, and its reading ends. An item nearer the margin than its module's others, or than the module itself, in a module that is closed, is still that module's: the tracked files read the same with their lines moved to any column. `str::parse` and the formatter refuse a broken item at the second depth. Modules opened twenty thousand deep and never closed are read, each told of its `}`.

## Verification and retirement

Each check is a test: the tree's in `curios-surface/src/parse/tests/recovery.rs`, the reports' in `curios/src/tests/recovery.rs`, the repetition's in `curios-parse/src/repeat/tests.rs`. The suites of `curios-parse`, `curios-surface`, `curios-module`, `curios-wonder` and `curios` pass. What reading past broken items costs is read by the bench, at sizes each double the last. When stage 3 lands, this file is deleted in its commit.
