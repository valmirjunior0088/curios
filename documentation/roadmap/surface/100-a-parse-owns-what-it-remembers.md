# A parse owns what it remembers

**This is a bug on a critical path:** every Curios and Curios/Core text is parsed so. What a parse remembers stands in two tables of its thread, the packrat memo and the comments it has read. So a parse starts right only where it clears both or every parse before it has, and some of them do neither for the comments: what another text left there is then read as this one's, and places a term by it. `curios wonder --name '/m/witness~3 -- x' --core -` reads the comment `-- x` out of the name it is asked, and the Curios/Core read after it on standard input is placed by that comment: `/std/Nat/zzzzzzzz` is refused with its caret four characters short, and `"aééééééé"` panics, `end byte index 13 is not a char boundary`, in `trimmed`. The design below is decided, and modelled apart from the tree.

**Its next step is delivery, stage 1.**

## What is wrong today

- **Three parses start without clearing the comments**, and none of the three takes its own out. `parse_whole_term` (`curios-surface/src/parse.rs`) is how a `Term` is read from text, as `curios test` reads the record of a failed check (`curios/src/testing/outcome.rs`). `witness_named` (`curios-surface/src/parse/core_text.rs`) is how `--name` reads a witness, as the command line is read. `CoreFile::parse_spanned`, in the same file, is how a `.crsc` text is read: by `Form::of` (`curios-surface/src/module.rs`) to tell a program from a module, and by `read_core_text` (`curios-pipeline/src/read.rs`) to check it, the board's tickets among them; the formatter clears the comments before it.
- **Five more leave theirs where they fail.** `Module::parse_reading`, `Entrypoint::parse_with_comments`, `Entrypoint::parse_whole` and `parse_for_format` (`module.rs`), and `parse_core_for_format` (`core_text.rs`), clear the comments as they begin, and return a refusal before they reach `take_comments`. `Entrypoint::parse_with_comments` also returns the broken items that lost a program its final term without taking them.
- **A term's place believes what is there.** `trimmed` (`curios-surface/src/parse/expr.rs`), which every place a term is stamped with passes through, steps back over a comment that ends where the term's text does. `comment_ending_at` finds one by its offsets, and asks nothing of the text they are offsets into. One left by another text, ending at the same offset, cuts the term's place short, to where that comment began, and a report points there. Where that falls inside a character of the text being read, slicing the text there panics.
- **The memo tells its parsers apart by a number chosen by hand.** `MEMO` (`curios-parse/src/memo.rs`) is keyed by a `u32` and an offset, and holds its results without their types. Two parsers of one type under one number would answer for each other, and nothing would say so; of two types, the read panics. The four numbers in use are distinct (`MEMO_TERM` to `MEMO_MATCH_PATTERN`, `curios-surface/src/parse.rs`). `run_parser` clears this table as each parse begins and as it ends, so no parse reads another's.
- **The comments a module's or a program's parse hands back are read by tests alone.** `Module::parse_with_comments` and `Entrypoint::parse_with_comments` (`module.rs`) return them beside the tree, and `Module::parse` and `Entrypoint::parse`, their one production caller each, drop them; `comments_of` (`curios-surface/src/parse/test_support.rs`) and `entrypoint_parses_capture_tail_comments` read them. The formatter's parse hands back the comments it reads, and is what reads them in production.

## Known

- **The state is what a parser is a function of.** `ParserState` (`curios-parse/src/state.rs`) is an offset, the text from there and its source, and is `Copy`, as [A parser is a function of the input](../../../curios-parse/README.md#a-parser-is-a-function-of-the-input) has a parser take it. A reference to a parse's tables would be copied with it.
- **[Memoization is packrat, keyed by nonterminal and offset](../../../curios-parse/README.md#memoization-is-packrat-keyed-by-nonterminal-and-offset)** decides the table of the thread, and gives a reason for clearing it as a parse ends and none for its being the thread's. Entries share the tree, and dropped as the thread ends they would drop a deep one on what stack is left. A table that goes with its parse is dropped before then. The decision is restated with the stage that moves the table.
- **`curios-parse` knows no comment.** It is also what reads WebAssembly text (`curios-wasm/src/parse.rs`), so the comments are the surface grammar's own state, which the state has to carry without naming it.
- **The comments have three readers.** `trimmed` asks, as the text is parsed, for the one a term's text runs up to. The formatter takes them all, and so does `Module::trimmed` (`curios-surface/src/module.rs`), which cuts each item back to its own text: both read them once the parse has ended. A memoized result that skips text has recorded its comments already, when it was first parsed.
- **`trimmed` asks because a span ends where its parser stopped**, past the blanks and comments that a token reads after itself. It is handed a span and no state, in eight places: `with_span`, a postfix chain and a `let` block (`expr.rs`), an alternative (`match_expr.rs`), a tuple pattern (`patterns.rs`), a `use` (`top_level.rs`), a witness's name (`core_text.rs`) and `parse_terminator` (`parse.rs`), which hands the end it finds to `fail_after`, that primitive's one caller.
- **What `spanned` covers is needed as it is.** The formatter marks both ends of an item by it (`emit`, `curios-surface/src/format.rs`). An item that could not be read has no written end to take either: the text skipped past it is parsed by nothing.
- **A parse starts in nine places**, none of them a test: five calls of `run_parser` in `module.rs`, two in `core_text.rs`, one in `parse.rs` and one in `curios-wasm`. None answers what borrows from its text.
- **[A comment is placed by following the source](../../../curios-surface/README.md#a-comment-is-placed-by-following-the-source)** rejects comments kept on the tokens of a lossless tree, so they are kept on none here.
- **The other tables of a thread are [item tasks](../compilation/200-item-tasks.md)'.** Of them, the parsed-file memo (`PARSED`, `curios-module/src/root_source.rs`) answers only for one text of one file under one name, and an extent's last read (`READ_LAST`, `curios-core/src/extent.rs`) holds the pointer it is keyed by, so neither answers for another.

## Decided

By the user, on 2026-12-01, and the last line of the first two on 2026-12-03.

- **The state knows where the last written text ended**, beside its offset. A combinator of `curios-parse` runs a parser and leaves that place as it was, and `parse_whitespace` stands under it. The eight places above take their end from the state. `trimmed` and `comment_ending_at` go, and no place depends on a table. A memoized result keeps both places. `fail_after` fails where the written text ended, and takes no span.
- **A run owns its tables.** `run_parser` makes the run, which holds the source, the memo, and the spans a grammar asks it to keep, each once for where it starts. The state borrows the run in place of the source, and the kept spans are handed back beside the result. The comments are what the surface grammar keeps, and `curios-parse` names no comment. `MEMO`, `COMMENTS`, `clear_comments` and `take_comments` go. So do `Module::parse_with_comments` and `Entrypoint::parse_with_comments`: a test reads the comments of a parse off the formatter's, which hands them back.
- **No other parse can reach a run.** It is made inside `run_parser`, so a parser is taken for whatever lifetime the run has, and each of the nine calls hands over a closure of the state that runs its chain. The state gains no parameter, and by its fields it grows from 32 bytes to 40.
- **A memoized parser is told apart by its own function.** Each named function has a type of its own, which fixes its result, and the memo is keyed by that type and the offset. No number is chosen, two parsers of one result are two, and so is one parser over each dialect. A result read at another type does not compile. The type of a function pointer does not say which function it is, and a closure that holds a value may answer otherwise for each, so a parser of any size but zero is refused. That is an assertion read as code is built, which the lint is not, and every build of the grammar reads it of all four. Three of the four are named functions already, and `term()`, which answers a chain, becomes one.
- **`Module::trimmed` stays**, and reads the comments that the run hands back.

Two programs apart from the tree compile and run as stated. In the second, of the key alone, five parsers stay apart, two of them of one result and two of them one parser over two dialects, and each is parsed once; a function pointer, a closure that holds a value, and a result read at another type are each refused. The first, of a run, a state, the combinator, the kept spans and the memo, shows that a word with two comments after it is placed by its own text, the same when the memo answers it and it is read once; the two comments are handed back; a chain runs in a closure; and a parse that fails after a comment leaves the next one nothing.

## Weighed against it

- **A parameter of the state's type**, for tables of the grammar's own. [winnow's `Stateful`](https://docs.rs/winnow/0.6.4/winnow/stream/struct.Stateful.html) and [chumsky's `InputRef`](https://docs.rs/chumsky/0.13.0/chumsky/input/struct.InputRef.html) hand a parse's state to its parsers, by a type each parser is over. Here 411 lines name `ParserState`, 60 of them in `curios-parse`, 267 in `curios-surface` and 84 in `curios-wasm`, whose grammar keeps nothing.
- **A run the caller makes and lends to `run_parser`.** A chain is handed over as it is today, and one run may then serve two parses.
- **`trimmed` kept, asking the run for a comment.** A place would still be found by looking for one, and each of the eight would have to be handed the state.
- **A memo keyed by its result's type and a number, by a type named for each nonterminal, or by a variant of an enum.** Two parsers of one result, given one key by mistake, would still answer for each other.

## Open

- The names of the combinators, and of what a grammar asks to be kept.

## Stages

Each is one commit.

1. **Where written text ends.** Each wrong place and the panic are shown first on the code as it stands, by a text that leaves a comment behind and one read after it: a module that is refused and then a term, two `.crsc` texts, a witness's name and then a `.crsc` text, and a term holding a character of several bytes where the comment began. Then the state's second place, the combinator over `parse_whitespace`, `fail_after` taking no span, and `trimmed` and `comment_ending_at` gone. Check: each of those is a test that the second text's places are its own; a term the memo answers is placed as one that is parsed; and every place in `/std` and `programs/`, compared once before and after, is the same.
2. **The run.** The memo, the kept spans and the entries, and the comments' tests reading the formatter's parse. Check: neither crate holds a `thread_local!`, no parse clears or takes a table by hand, a parse that fails leaves nothing for the next, and `cargo xtask format` changes nothing.
3. **The memo's key.** Check: no number tells nonterminals apart; and a function pointer, a closure that holds a value, and a result read at another type are each refused, shown by one made of each.

## Verification and retirement

No place a parse gives depends on a text parsed before it, and what each stage checks holds. The specification is retired with `curios-parse`'s README stating whose the tables are and `curios-surface`'s what it keeps in them.
