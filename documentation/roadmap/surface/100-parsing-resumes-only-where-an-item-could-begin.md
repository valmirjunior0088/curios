# Parsing resumes only where an item could begin

**A bug.** Where parsing resumes past a broken item is read off the failure's line and the lines after it (`next_item_anchor`, `curios-surface/src/module.rs`), and at a file's top level alone. The failure's place says where the parser gave up, and not where the item ended: it stands lines past the end where a body was left out, and inside a string where a quote was. So items that were written whole are lost, a line of a string is read as an item, a documented constructor is reported as a mistake, and nothing in an inline module is resumed at all. Each costs a program diagnostics its author did not cause, or hides ones the author did.

**Its next step is a delivery, stage 1.** It waits on no other specification. The user settled its design on 2026-12-19, in place of the one of 2026-12-15, which read more brackets and still resumed by the failure's place: it reported a documented item twice, and lost every item after a bracket left open.

## What is wrong today

Each case was seen with the compiler built from `7c9899e88`.

- **A line of a block string that begins like an item is taken for one.** `pub let page: /std/Str = /std/Str/cat(, """`, then `pub let inner: /std/Nat = 1;`, the string's close `""");` and `pub let fine: /std/Nat = 2;` is told of a block string's opener at the third line, and nothing of the comma on the first.
- **A body left out takes the items after it.** `let x: /std/Nat =` with nothing after its `=`, then `let y: /std/Nat = 2;`, `let z: /std/Nat = y;` and `pub let w: /std/Nat = z;` reads `y` and `z` as bindings of `x`'s body: it is told of one error at the fourth line, and none of the three is read. Where the next item begins with `pub`, that item alone is lost, and what names it is told it is not in scope.
- **A documentation comment resumes whatever it documents.** An `induct` of three documented constructors, the first broken, is told three errors where it is told one without its comments. `pub and b: …` after a broken `a` is told `expected: a top-level item`.
- **A failure after a broken item hides it.** `pub let x: /std/Nat = ;`, `pub let y: /std/Nat = 2;` and a final line `"""x` is told of the string alone. A module file whose text after its last item is no item is told of that text alone.
- **An inline module is read whole or not at all.** Over `pub mod inner { pub let one: /std/Nat = ; }`, `/inner/one` is told also that `/inner` names no module, and a sound sibling of `one` is lost with it.
- **An indented file resumes nowhere**, since an anchor stands at column 0.

## The design

- **Where parsing resumes.** At the first line past the broken item's head, its documentation comment being before its head, that begins an item, stands no deeper than the items of its file or module do, and is outside every string and comment. The items' column is the first one's. A documentation comment begins an item only where an item's head follows it, and `pub and` begins none. The failure's place is not read.
- **A candidate is parsed, never trusted.** One short of the failure that does not read as an item is passed over, so a local `let` at the margin of an unformatted body costs nothing. The candidates are read once, in the order they stand, so each is offered once and the reading always ends.
- **Strings and comments are skipped by their extent**, apart from the checks of their value, so a malformed one is still skipped whole. A one-line string ends at its quote or its line's end, a backslash carrying it to the next line; one that nothing closes hides its own line alone.
- **Brackets are not read**, save the braces that find the `}` of an inline module. A line that begins an item where the items stand says better than a count that a bracket was left open.
- **In a module nothing but items stands**, so text that is no item is a broken item, whether or not its failure commits, and the reading goes on past it. Every failure is then a `TopItem::Broken` where it stands, and a module's reading still answers one refusal, for a file whose head cannot be read. A program's item loop still ends at a failure that does not commit, since its final term may begin there; where that term fails after broken items, the program is refused with each of them and then the term's own failure (`Unread`).
- **An inline module is read by the same loop as a file.** Its body ends at the `}` that balances its `{`, or at one that begins its line nearer the margin than its items, which says a brace within was left open. That `}` ends the list where it stands and is no candidate, though the broken item had read past it.
- **A module is left open only where the `}`s ahead are too few to close every module open there**, and the margin then says which: it ends where something stands no deeper than the module and nearer the margin than its first item. The missing `}` is a broken item there, and what follows is the module's neighbour, a program's final term included. So a text whose modules are all closed is read as it is today, at whatever column its lines stand.
- **Strict readings refuse at any depth.** `str::parse` and the formatter refuse at the first broken item, an inline module's among them.

## Stage 1: parsing resumes by where the items stand

`recover` (`curios-parse/src/repeat.rs`) asks its caller for the places an item could next begin, in order, over the text, where the first item began and where the broken one did; it takes the first at or past the failure, or one short of it that reads as an item or fails committed. `next_item_anchor` gives way to the rule of **The design**, in a module of its own beside `module.rs`, read in one pass from the broken item's start. The extent of a string, a character literal and a comment is stated beside its reader, in `parse/literals.rs` and `parse.rs`.

**Check.** The block-string program is told of its comma alone. After the body left out, `y`, `z` and `w` are read. The documented `induct` and the `pub and` are told one error each. A documented item broken on its own line is told once. A bracket opened after the failure and never closed costs no later item. A string whose escape `\u{zz}` is malformed, one carried over a newline, and a `"""` nothing closes each cost their own item alone. The unformatted local `let` costs its own item alone. An indented file resumes. No item of a tracked `.crs` file holds a place the rule would resume at, and every literal's extent there is the text its reader takes.

## Stage 2: no failure is hidden

`curios-parse` gains the repetition that runs to a given end: what neither reads as an item nor ends the list is broken, whether or not it committed, and the failure kept is the further of the two. A module's text is read by it to the end of the input. `Entrypoint::parse` adds the final term's own failure to the broken items' where text was left for one.

**Check.** `"""x` after a broken item is told after it. A module with text that is no item between two items, and one with it at the end, is told of each failure and reads the rest. `%%%` at the end of a module is still told that the end of the file was expected.

## Stage 3: an inline module is read item by item

`parse_top_mod` reads its body by stage 2's repetition, to its `}`, and is handed how many modules stand around it. The `}`s ahead are counted once and remembered at each line (`memoize`), so modules left open one after another cost one reading of the text. `TopBroken` holds its `ParserError`, which `str::parse` and the formatter refuse with, at any depth; `Form::of` takes a text whose broken item reaches its end for a program, at any depth. The README's decision and its **Rejected** paragraph are restated, and this file is deleted.

**Check.** `/inner/one` and `use /inner/{one}` are withheld, `use /inner/*` brings what the body read, and a sound sibling binds, at the first depth and the second. A name the module does not hold is still refused. A `}` inside a block string, and one closing a brace of the item's own, close no module. A module never closed is told of its `}` at the item after it, and that item, a second module and a program's final term after it are read; with a broken item of its own it is told of both. With an inner module left open, the missing `}` is told at the item after it, and that item is read in the outer module. A `{` left open by a module's last item costs that item alone, where the item fails short of the module's `}` and where it fails past it: `pub let one: { a: /std/Nat` before the `}` is told one error, and its reading ends. An item nearer the margin than its module's others, or than the module itself, in a module that is closed, is still that module's: the tracked files read the same with their lines moved to any column. `str::parse` and the formatter refuse a broken item at the second depth. Modules opened twenty thousand deep and never closed are read, each told of its `}`.

## Verification and retirement

Each check is a test: the tree's in `curios-surface/src/parse/tests/recovery.rs`, the reports' in `curios/src/tests/recovery.rs`, the repetition's in `curios-parse/src/repeat/tests.rs`. The suites of `curios-parse`, `curios-surface`, `curios-module`, `curios-wonder` and `curios` pass. What reading past broken items costs is read by the bench, at sizes each double the last. When stage 3 lands, this file is deleted in its commit.
