# curios-parse

The parser combinator DSL behind both the `.crs` surface grammar (`curios-surface`) and the WAT parser (`curios-wasm`): single-use parsers that are functions of the input, freely backtracking ordered choice that an alternative stops with `commit`, packrat memoization, places that end where the written text ended, a run that owns what its parse remembers, recovery past a committed failure, and byte-offset errors rendered as caret snippets. Each combinator's contract belongs to the crate rustdoc; why this and `curios-print` are two crates is `curios-print/README.md`'s decision.

## Design

### A parser is a function of the input

**Decision.** `Parser<'a, A>` is a trait every `FnOnce(ParserState<'a>) -> Parsed<'a, A>` implements: a nonterminal is a plain function of the input, a combinator returns the closure it is, and a parser runs once, so the repetition combinators — `many0`, `sep_by0_trailing` and their siblings — take what hands them a parser for each iteration, a function that builds one or a parser that is `Copy`, as a nonterminal is. Where a grammar chooses at run time among parsers of different shapes, each is `boxed`.

**Rationale.** Nothing is allocated to run a grammar but at a box a choice asks for: a combinator a grammar function builds on the way is a value on that function's stack, and a nonterminal that names itself, or another that names it back, is a function calling a function, so recursion needs no box and no return type states a shape. A parser that runs once moves what it captured into its result without cloning.

**Rejected.** A boxed `FnOnce` for every application of a combinator that captures anything, which a grammar function built again at every position it was tried at, most of them for an ordered choice to drop unrun. Parsers built once and shared behind `Rc<dyn Fn>`, which keeps a box at every nonterminal and clones whatever a parser hands on of what it captured. Nonterminals written by hand as functions of the input, which restate commitment and the offset tie-break at every site.

### A combinator takes a parser or what builds one

**Decision.** Every combinator that holds a parser it may not run takes an `IntoParser`: a `Parser` in hand, a nonterminal among them, or a function that builds one, which the combinator calls where the parser would run and nowhere else. A grammar hands a combinator its nonterminal, `term.and_drop(parse_whitespace)`, and an operand it would build for nothing behind a closure, `open.or(|| parse_literal("["))`.

**Rationale.** An ordered choice reaches a fraction of what it is handed: the alternatives after the one that matched, and whatever follows a token that was not there. A function handed over is built only once its combinator gets that far.

**Rejected.** An operand that is always a function: a parser made of values in hand, a literal or a prefix already parsed, would be wrapped in a closure that defers nothing.

### A grammar function that takes arguments returns one closure

**Decision.** A grammar function that takes arguments answers `impl Parser`, and its body is one closure of the input that builds its chain where it runs: `move |state| take_exact(expected).and_drop(parse_whitespace).parse(state)`.

**Rationale.** A combinator's type is the chain it was built from, and a closure's is what it captures. A function returning its chain returns the chain's whole type, and a function over such a function nests it into the type of every caller, which the compiler's checks of each caller pay for, the borrow checker's most: returned as their chains, the struct and concept members over `declared` over `parse_literal` make the borrow checking of `curios-module` most of its build.

**Rejected.** Boxing what such a function returns, an allocation at every application again. A check of the source refusing a function written as its chain, which reads Rust text for what a type says.

### A failure is rendered where it is reported

**Decision.** A `ParserError` holds what its message is made of, and `report` renders it: a message the grammar wrote, borrowed where it is a constant, or the literal or the keyword a primitive did not find, with what stood in its place read off the source when a report asks.

**Rationale.** A grammar tries a literal or a keyword wherever an alternative could begin, so nearly every failure is backtracked and dropped unread. Formatted where it is raised, each of them allocates the text it obtained and the sentence around it, and what a keyword obtains where no word stands is the run of punctuation ahead, as long as a nesting is deep.

**Rejected.** A message built by a closure the error carries, which boxes what the enumeration states in a word.

### Choice backtracks until an alternative commits

**Decision.** `or` tries its second alternative whenever the first failed, however much input it read. `commit` marks a failure as the diagnosis, and an alternative that commits stops the choice on either side; `uncommit` takes a commitment back, for a caller that may legitimately re-read the same text. When neither alternative committed, the error that got further into the input is reported.

**Rationale.** An alternative knows when it has read the prefix that discriminates it, and nothing else does: `parse_func` has read `(params) =>` and owes the body that follows, while a grammar with shared prefixes — WAT's `(keyword …` forms, a Curios tuple against a parenthesized term — must probe past the `(` and still yield. Commitment is asked for rather than inferred from consumption, so the two cannot disagree, and the offset heuristic decides only between two failures that are both guesses. A default that commits on progress is known-bad for error quality: Parsec ships `try` alone, and [elm/parser](https://github.com/elm/parser/blob/master/comparison.md) names the consequence — *"`try` often leads to 'bad commits' where your parser fails in a very specific way, but you then backtrack to a less specific error message."* Elm ships `backtrackable` and `commit` as the primitive pair and derives `try` from them; `nom` backtracks by default with `cut` to commit and no way to undo it, which is this crate's default with `uncommit` beside it. Each `uncommit` marks a real boundary, a speculative alternative invoking the term grammar containing what that grammar commits to: a guard's condition, tried before the guard as a bind; a function type's parameters, tried before any other reading of a `(`; and a term read in a parameter's place only to be reported. A further one is a reason to ask whether the grammar shares too much.

**Rejected.** Furthest-failure tracking threaded through the combinators and reported at the top, which treats depth as the selector: the furthest failure is not the right one, and it blames `mod` for every unrecognized top-level head.

### A place ends where written text ended

**Decision.** The state knows, beside its offset, where the last written text ended: a primitive that reads a character moves it to its end, and `trivia` runs a parser and leaves it as it was, so what a grammar reads between its tokens — blanks and comments — is never written text. `placed` answers what a parser read beside its place, from where it began to where its written text ended, and `ended` marks that end for a place that begins at an earlier mark; `spanned` keeps answering the whole text a parser read, which a formatter marks an item's ends by. A memoized result keeps where its written text ended beside where it stopped, and one that wrote nothing leaves the caller's.

**Rationale.** A token reads the blanks and comments after it, so where a parser stopped is past them, and a place built from it would run on to the next token. The parse knows where the written text ended as it reads it, and nothing else does: a place looked for afterwards, by stepping back over what looks like blanks and comments, has to be told which of them were comments, and a table of them is another parse's as soon as one leaves it behind. rustc's parser keeps the previous token and ends a node's span at it, `lo.to(self.prev_token.span)`; Roslyn tells a node's `Span`, its trivia excluded, from its `FullSpan`, which `placed` and `spanned` are here.

**Rejected.** A span cut back after the parse, by trimming its text and stepping back over a recorded comment that ends where it does, which believed a comment another parse recorded at the same offset — a place cut short, and a panic where the cut fell inside a character. A token convention that reads its blanks before itself rather than after, which would rewrite every token of both grammars for what one field holds.

### A run owns what a parse remembers

**Decision.** `run_parser` makes a run of one source, which holds what its parse remembers — the packrat memo, and the spans a grammar asks it to keep by `kept`, each once for where it starts — and drops it before it returns. The state borrows the run in place of the source. A parser is taken for whatever lifetime the run has, so an entry point hands over a closure of the state that runs its chain, `run_parser(source, |state| item.and_drop(take_eof).parse(state))`, and is handed back what it answered beside the spans kept, `Ran { value, kept }`; a parse that fails hands back nothing. The run is made and dropped on the segment the parse runs on.

**Rationale.** What a parse remembers is about its own text: an offset into another means nothing, and a span kept from another, read as this one's, is a comment it never had. A table of the thread is right only where every entry point clears it as it begins and takes out what it kept however it ends, which none of them can be made to do; a run made and dropped by the one entry point holds it by construction, since no parser can reach a run but its own. The memo's entries share the tree they built, and a deep one that only they hold drops with the run, on the grown segment, never at thread teardown on what stack is left. `curios-parse` names no comment: what a grammar keeps is spans, and `curios-surface` keeps its comments so.

**Rejected.** Tables of the thread, cleared and taken by each entry point, which left one parse's comments for the next where an entry point cleared nothing or failed before it took them. A parameter of the state's type for a grammar's own tables, as [winnow's `Stateful`](https://docs.rs/winnow/0.6.4/winnow/stream/struct.Stateful.html) and [chumsky's `InputRef`](https://docs.rs/chumsky/0.13.0/chumsky/input/struct.InputRef.html) hand them: every line naming the state would name it, the WebAssembly reader's, which keeps nothing, among them. A run the caller makes and lends to `run_parser`, through which one run could serve two parses.

### Memoization is packrat, keyed by the parser's own function and offset

**Decision.** `memoize(parser)` caches one nonterminal's result per start offset in its run's memo ([A run owns what a parse remembers](#a-run-owns-what-a-parse-remembers)), keyed by the parser's own type: a named function, whose type is its own and fixes its result. A parser of any size but zero is refused as the code is built.

**Rationale.** The term grammar probes one position through several overlapping alternatives — a `(` is tried as a dependent function type, a non-dependent one, a lambda, then parentheses — so without memoization the grammar is exponential. Straight packrat is sound because the memoized parsers are pure functions of the offset, with no symbol table that could make one input parse differently. A key the function is gives each parser its own entries with nothing chosen by hand: two parsers of one result are two, so are one parser's instances over two dialects, and a result is never read at another type. A function pointer's type names no one function, and a closure that holds a value may answer otherwise for each value, so a parser that is not a function is the one that does not compile.

**Rejected.** A number chosen for each nonterminal, which two parsers of one result could share and answer for each other silently. The result's type and a number, a type named for each nonterminal, or a variant of an enum, any of which a mistake could give two parsers of one result.

### A repetition can recover past a committed failure

**Decision.** `recover` is `many0` with one more outcome: a committed failure is kept in the list as `Recovered::Broken`, with the span the loop skipped, and parsing resumes at one of the places the caller says an item could next begin: the first at or past the failure, or one short of it where an item reads or breaks. An uncommitted failure ends the loop, so a tail grammar still gets its turn. `recover_until` is the same loop over a list that runs to an end its caller names: what neither ends the list nor reads as an item is broken, whether or not it committed, and the further of the two failures is kept, the end's on a tie; a place that is the list's end ends it, though the broken item had read past it. `tagging` lets an alternative name what its failure was about, the outermost name winning, and `raise` fails with an error already in hand.

**Rationale.** Recovery is commitment read one level up: a committed failure is an item that was there and broke, an uncommitted one the loop ending. Where the caller names the end nothing else may stand in the list, so text that commits to nothing is a mistake in it, and ending the loop there would hide every failure before it. The places are the caller's, since only the grammar knows what a line beginning an item looks like; the crate owns the loop and its progress guarantee. A failure may stand past items written whole, so a place short of it is tried too, and the loop goes on from what was read there, so a grammar that nests its items reads none twice, as long as an item that holds others never fails once it has begun to read them.

**Rejected.** Resuming wherever the deepest alternative stopped, depth again as the selector; recovering inside `many0` itself, which would make every argument, field and case list swallow a failure its enclosing grammar owes a diagnosis for.

### Reading control flow is temporary instrumentation

**Decision.** What this crate carries permanently is one span per parse. A question about which alternative ran, or where a commitment went, is answered by adding a `curios_tracing::profile!` span to `or`, `commit` and `uncommit` carrying as its fields the site from `Location::caller()` under `#[track_caller]` and the error's offset and message, capturing with `curios_profile::trace`, and removing the spans again.

**Rationale.** A commitment that escapes reads as a `commit` row with no `uncommit` after it, an alternative that never ran as the short-circuit that skipped it. The notes cost rows for every byte of input, where the permanent spans cost a few for a whole module, so leaving them in would make every profile mostly parser chatter.
