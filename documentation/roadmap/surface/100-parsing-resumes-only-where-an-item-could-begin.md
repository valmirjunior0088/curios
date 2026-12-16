# Parsing resumes only where an item could begin

**A bug.** Where parsing resumes past a broken item is read off lines alone (`next_item_anchor`, `curios-surface/src/module.rs`). It does not see the strings, comments and brackets the grammar reads, and it works at a file's top level alone. So a line inside a block string that begins like an item is taken for one. The line the failure is reported on is never tried, though the next item may begin there. And nothing in an inline module's body is resumed at all. Each of these costs a program diagnostics its author did not cause, and the first costs it a wrong tree.

**Its next step is a delivery, stage 1.** It waits on no other specification. The user decided its design on 2026-12-15.

## What is wrong today

Each case was seen with the compiler built from `main` on 2026-12-16.

- **A line of a block string that begins like an item is taken for one.** The program is `pub let page: /std/Str = /std/Str/cat(, """`, then `pub let inner: /std/Nat = 1;`, the string's close `""");` and `pub let fine: /std/Nat = 2;`. It is told `` a block string literal opens with `"""` and a newline `` at the third line, and nothing of the comma on the first. With the second line indented, the one report is `` expected: `)` `` at the comma. Parsing resumes at the second line, inside the string, reads it as an item, and fails at the close.
- **A failure after a broken item hides it.** The program is `pub let x: /std/Nat = ;`, then `pub let y: /std/Nat = 2;`, then a final line `"""x`. It is told of the block string alone. With `y` as the final line instead, it is told of the `;` on the first line. Where a program's tail fails with a committed error, that error is reported in place of every broken item before it (`Entrypoint::parse`). The broken items' errors stand only where the tail is missing (`Unread`). A module's reading does the same with text after its last item that fails: it answers one error (`Module::parse_reading`, `curios-surface/src/module.rs`), and the broken items before it are not reported.
- **A failure reported on the next item's line swallows that item.** The program is `pub let x: /std/Nat =` with nothing after its `=`, then `pub let y: /std/Nat = 2;` and `pub let z: /std/Nat = y;`. It is told of the syntax error at the second line's `pub`, and `` `y` is not in scope `` at the third. With `= ;` on the first line, it is told of the syntax error alone. The anchor is looked for from the line after the one the failure is reported on, so the item that begins on that line joins the broken item's skipped text.
- **An inline module is read whole or not at all.** Over `pub mod inner { pub let one: /std/Nat = ; }`, `let y: /std/Nat = /inner/one;` is told of the syntax error and also that `` `/inner` names no module ``, and a `use /inner/{one}` is told the same. A reference to a broken `let` by its name is withheld (`BrokenItem`), and so should this be. `parse_top_mod` (`curios-surface/src/parse/top_level.rs`) reads a body by `many0`, so a failure inside it breaks the `mod` item, and a broken module declares nothing ([`curios-surface`'s README](../../../curios-surface/README.md#a-broken-item-stays-in-the-tree-and-strparse-is-whole-or-nothing)).

The rule all four fall short of is that README's decision: recovery is "commitment read one level up", and "a candidate is parsed, never trusted". `next_item_anchor`'s comment says that "a wrong candidate cannot produce a wrong tree", and the first case is one. The decision's **Rejected** paragraph turns down "resynchronizing at an item's terminator, which needs a lexer for strings, comments and `end` nesting the scannerless grammar lacks". What is done here is something else: an anchor is still a line beginning an item, and needs no lexer, since the skip reads a string, a comment and a bracket by the grammar's own rule for each.

An attempt of 2026-12-15, on the branch `housekeeping/inline-module` (`3c5578a60`), read an inline module's body by `recover`. It found items again at the column the first one stands at, and closed the module at a `}` on a line indented less. A second reading found two things it needs first:

- a line beginning with `}` nearer the margin closes the module even where it stands inside an item's own block or inside a block string;
- the whole-or-nothing readings, `str::parse` and the formatter's (`parse_for_format`), do not refuse a broken item inside an inline module, since `broken` (`module.rs`) reads the top level alone.

## How peers answer it

rustc lexes a file into token trees before it parses. Its recovery discards tokens up to a closing one while respecting those trees ([`eat_to_tokens`](https://doc.rust-lang.org/beta/nightly-rustc/src/rustc_parse/parser/diagnostics.rs.html)), so a skip never stops inside a string or a delimited group. Whether it recovers at all is one setting of the parser, `Recovery`, switched off where it reads a macro's arguments ([`Parser`](https://doc.rust-lang.org/beta/nightly-rustc/rustc_parse/parser/struct.Parser.html)), and every depth follows that setting. Curios's grammar is scannerless and has no token stage, so the skip here reads the same three things, strings, comments and brackets, by the rules the grammar already reads them by.

## The design

- **What the skip reads.** The skip reads from where the broken item began to the next anchor. It reads each string, character literal and comment by its extent alone, apart from the checks of its value, so one that is malformed is still skipped whole and no line inside one is a candidate: each literal's reader is split into the two, since today it gives a literal's extent only where the literal is well formed.
- **Brackets.** The skip holds the brackets it meets as a stack, each closed by its own kind. A bracket still open where the failure stands is one the grammar gave up in: a line that begins an item at the items' column ends it, so a missing `)` costs no item after it. A bracket opened after the failure is closed before a line inside it is a candidate. A closing bracket met with nothing open closes the body the item stands in, a module's `}`, so a `}` that closes a block of the item's own does not close its module.
- **What an anchor is.** An anchor is still a line that begins an item, at the column the items of its file or module stand at, outside every string and comment and every bracket opened after the failure.
- **The failure's own line.** The line the failure is reported on is tried too, where it begins past the broken item's first character.
- **Inline modules.** An inline module's body is read by the same loop as a file's. Its items are found again at the column its first one stands at, and the body ends at the `}` that balances its `{`, whether or not the body stands on one line. A broken item of the body is the module's own, and the module declares every item it read, the broken one's name withheld.
- **Every failure is reported.** Where a program's tail, or a module's text after its last item, fails after broken items, the reading fails with each broken item's error and then that failure's, in the order they stand. A module's reading then answers several errors, as a program's does (`Unread`), and its callers in `curios-module` and `curios-wonder` report each.
- **Strict readings.** The whole-or-nothing readings refuse at the first broken item at any depth: `broken` walks every inline module in the order the items stand. So whether a reading recovers is said once, at its top, and the nested bodies need no setting of their own. A mode held by the run instead, which each `recover` read, would be carried by `run_parser`'s nine callers in two crates.

## Stage 1: the skip reads strings, comments and brackets, and no failure is hidden

`recover` and `resumed` (`curios-parse`) hand the anchor the broken item's start beside the failure's place, each literal's reader is split into its extent and its value's checks, and `next_item_anchor` skips as **The design** states. A reading whose tail, or whose text after its last item, fails after broken items reports them all, and `next_item_anchor`'s comment is restated.

**Check.** The block-string program above is told of its comma alone. A broken item whose block string holds a line `pub let …` at column 0 is told nothing of that line. `pub let x: /std/Nat = f(1,` followed by two items binds both. The program whose final line is `"""x` is told of the `;` first and then of the string. A broken item holding a string whose escape `\u{zz}` is malformed is skipped whole.

## Stage 2: the failure's own line is tried

The line holding the failure is tried too, where it begins past the item's first character.

**Check.** The program whose first `let` ends at its `=` is told of its syntax error alone, and `y` is bound.

## Stage 3: an inline module is read item by item

`parse_top_mod` reads its body by `recover`, with the anchor of **The design** at the body's column. `broken` collects every depth, and the README's decision is restated: the sentence that a failure inside an inline module body is the `mod` item's goes, and the body's reading is stated in its place.

**Check.** The inline module of the fourth case is checked twice, once written on one line and once over several. Each way it is told of its syntax error alone, `/inner/one` and `use /inner/{one}` are withheld, and `use /inner/*` brings the names the body read. A `}` at a shallower column inside a block string within a module does not close it. `str::parse` and the formatter refuse a broken item at the second depth of inline modules. A broken item of a module whose failure stands inside a `{ … }` of its own, a structure's literal, does not close the module at that brace.

## Verification and retirement

Each stage's check is a test, in `curios-surface/src/parse/tests/recovery.rs` for the tree and in `curios/src/tests/recovery.rs` for the reports. The suites of `curios-parse`, `curios-surface`, `curios-module` and `curios` pass. When stage 3 lands, this file is deleted in its commit.
