# A parse owns what it remembers

**Not refined yet.** This is a wart on a critical path: every Curios and Curios/Core text is parsed so. What a parse remembers stands in two tables of its thread, the packrat memo and the comments it has read. So a parse starts right only where it clears both or every parse before it has, and some of them do neither for the comments: what another text left there is then read as this one's, and places a term by it. Each claim below is read from the code, and none was run.

**Its next step is a bounded investigation.** How does the state a parser is handed carry the tables of its parse, the grammar's own among them, so that each is made with the parse and gone with it? It ends in a design with its stages, or in what keeps a table out of the state.

## What is wrong today

- **Three parses start without clearing the comments**, and none of the three takes its own out. `parse_whole_term` (`curios-surface/src/parse.rs`) is how a `Term` is read from text, as `curios test` reads the record of a failed check (`curios/src/testing/outcome.rs`). `witness_named` (`curios-surface/src/parse/core_text.rs`) is how `--name` reads a witness. `CoreFile::parse_spanned`, in the same file, is how a `.crsc` text is read to be checked (`read_core_text`, `curios-pipeline/src/read.rs`); the formatter clears the comments before it.
- **Four more leave theirs where they fail.** `Module::parse_reading`, `Entrypoint::parse_reading` and `parse_for_format` (`curios-surface/src/module.rs`), and `parse_core_for_format` (`core_text.rs`), clear the comments as they begin, and return a refusal before they reach `take_comments`.
- **A term's place believes what is there.** `trimmed` (`curios-surface/src/parse/expr.rs`), which every place a term is stamped with passes through, steps back over a comment that ends where the term's text does. `comment_ending_at` finds one by its offsets, and asks nothing of the text they are offsets into. One left by another text, ending at the same offset, cuts the term's place short, to where that comment began, and a report points there. Where that falls inside a character of the text being read, slicing the text there panics.
- **The memo tells its parsers apart by a number chosen by hand.** `MEMO` (`curios-parse/src/memo.rs`) is keyed by a `u32` and an offset, and holds its results without their types. Two parsers of one type under one number would answer for each other, and nothing would say so; of two types, the read panics. The four numbers in use are distinct (`MEMO_TERM` to `MEMO_MATCH_PATTERN`, `curios-surface/src/parse.rs`). `run_parser` clears this table as each parse begins and as it ends, so no parse reads another's.

## Known

- **The state is what a parser is a function of.** `ParserState` (`curios-parse/src/state.rs`) is an offset, the text from there and its source, and is `Copy`, as [A parser is a function of the input](../../../curios-parse/README.md#a-parser-is-a-function-of-the-input) has a parser take it. A reference to a parse's tables would be copied with it.
- **[Memoization is packrat, keyed by nonterminal and offset](../../../curios-parse/README.md#memoization-is-packrat-keyed-by-nonterminal-and-offset)** decides the table of the thread, and gives a reason for clearing it as a parse ends and none for its being the thread's. Entries share the tree, and dropped as the thread ends they would drop a deep one on what stack is left. A table that goes with its parse is dropped before then. The decision is restated with the stage that moves the table.
- **`curios-parse` knows no comment.** It is also what reads WebAssembly text (`curios-wasm/src/parse.rs`), so the comments are the surface grammar's own state, which the state has to carry without naming it.
- **The comments have two readers.** The formatter takes them all, and `trimmed` asks for the one a term's text runs up to. A memoized result that skips text has recorded its comments already, when it was first parsed.
- **[A comment is placed by following the source](../../../curios-surface/README.md#a-comment-is-placed-by-following-the-source)** rejects comments kept on the tokens of a lossless tree, so they are kept on none here.
- **The other tables of a thread are [item tasks](../compilation/200-item-tasks.md)'.** Of them, the parsed-file memo (`PARSED`, `curios-module/src/root_source.rs`) answers only for one text of one file under one name, and an extent's last read (`READ_LAST`, `curios-core/src/extent.rs`) holds the pointer it is keyed by, so neither answers for another.

## Open

- How the state carries a table of the grammar's: a parameter of its type, or a reference to what the grammar hands `run_parser`.
- Whether a memoized parser is told apart by a key that holds its result's type, so that neither mistake above can be written.
- Whether `trimmed` needs the comments: the state could carry where the last token ended, and a term's place end there.

## Verification and retirement

Each wrong place and the panic are shown first on the code as it stands, by a text that leaves a comment behind and one read after it: a module that is refused and then a term, two `.crsc` texts, and a term holding a character of several bytes where the comment began. Each is then a test that the second text's places are its own. Neither `curios-parse` nor `curios-surface` holds a `thread_local!`, no parse clears or takes a table by hand, and `cargo xtask format` changes nothing. The specification is retired with `curios-parse`'s README stating whose the tables are and `curios-surface`'s what it keeps in them.
