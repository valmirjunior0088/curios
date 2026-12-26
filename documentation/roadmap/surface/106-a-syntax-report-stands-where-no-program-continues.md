# A syntax report stands where no program continues

**A bug.** A syntax error is told before the text that is wrong, as a list's missing close or a statement's missing `;`, wherever its reader's failure is dropped on the way: where a later alternative of a choice succeeds, or a repetition ends on an item that failed, the failure that read further is lost, and the next reader's, at text that is right, is told. The parser asks each site to prevent that by hand, by committing once it has read the prefix that discriminates it, and nothing holds a site to it: of 136,756 texts, each a program or a library file of this repository cut after one of its tokens, 15,268 are told an error that ends before the cut's last token, in 335 of the 362 files. The rule that is missing: a parse that stops short of a failure it dropped fails as that one.

**Its next step is a delivery**: stage 1.

## What is wrong today

Each is checked by `check -` with the compiler built from `f76b3acca`, over `use /std/{Nat}` and a last line `/std/print("ok")`. Control: `([1; 2], 1)` is told at its `;`, a tuple's first field being read by no repetition.

| Written | Told today | The slip |
| --- | --- | --- |
| `(1, [1; 2])`, and so `(1, {Nat; Nat})` | expected `)`, at the inner bracket | the `;` |
| `(1, match 1 \| a => 1)` | expected `)`, at `match` | the missing `end` |
| `f(1, (2 + ))` | expected `)`, at the inner `(` | the missing operand |
| `f(1, Nat/)` | expected `)`, at the `/` | the missing segment |
| `1 + );` and `(1, 2).;` | expected `;`, after the `1`, and at the dot | the missing operand, the missing field |
| `let f(n: _) -> Nat => 0;` | expected `)`, at the `:` | the `_` |
| `match o \| some(n, ..) => …` | expected `=>`, at the payload's `(` | the `..` |
| `struct S: Type { f: (Nat) -> , n: Nat }` | expected `}`, at the arrow | the missing result |
| `let x: Nat = _;`, and so `end` | expected the keyword `let` | a word that begins no term |
| `match 1 \| a, ) => 1 end` | "a program writes no form of Curios/Core" | the missing guard |

## What is known

- **Where a failure is dropped.** `Parser::or` hands back the further of two failures where both alternatives failed uncommitted, and loses the first's where the second succeeds (`curios-parse/src/parser.rs`). `many0`, the separated lists, an optional written `.or(pure(…))` and `recover` end on a recoverable failure and hand back what they read (`curios-parse/src/repeat.rs`).
- **Two places are one field.** A failure is weighed by the offset its reader stood at and told from where its text began (`offset` and `from`, `curios-parse/src/error.rs`). A keyword that is not the word read is weighed past the word, so every reader of a word ties past it and the first alternative of the choice is told. Refusals read a character more so as to win a tie, as `refuse_non_term` does, which a word defeats.
- **Patches.** The call's `)`, a tuple's and a tuple pattern's first comma, and a witness body's `}` after `..` commit the token they miss, and `parse_headless_default` runs the arm parser a second time to recover what `many0` dropped.
- **The design was prototyped whole**, over `f76b3acca`: none of the 136,756 cuts is told an error that ends before its last token; with one of twelve wrong tokens put past the cut, 10 of 84,156 texts are, against 8,225, each a lambda's parameter refused by name once the `=>` past its list is read. No text is read by one parser and refused by the other, and none is told earlier. Six tests of `curios-surface` move. Parsing the 362 files, 2 MB, takes 762 ms where it took 703, the least of twelve runs each.

## How peers answer it

The case is Ford's own: his packrat thesis states it of `'{' Statement* '}'` and answers that every result, a success included, carries an error, two joined "giving preference to the one farthest right". Parsec does so by construction. megaparsec merges two errors by the further offset, and at one offset takes the worded error over the missed token (`mergeError`, `Text/Megaparsec/Error.hs`). rust-peg, pest and chumsky keep the furthest failure of the whole parse; rust-peg records its place alone and parses again to word it, and lets no look-ahead count (`peg-runtime/error.rs`). Idris 2, nom and winnow keep nothing and place commitments by hand; elm/parser names what that costs: "we get a precise error from `term`, but then throw it away".

## The design

1. **A failure is told where its text begins, and weighed by how far its reader read.** A missed token read nothing: it stands at the token there, a keyword and a name that is a reserved word included. A refusal by name read the text it refuses: it is weighed at that text's end and told from its start. The further is told, and at one place the refusal by name. A look-ahead read nothing, so its failure stands where it began, and a reader that judges a word it read declines at the word. A production has a name, told where none of its alternatives began: a term, at a term's place, a result's and an operand's.
2. **A parse that stops short of a failure it dropped fails as that one.** A choice whose later alternative succeeds, and a repetition, a separated list or an optional that ends on a recoverable failure, hand on with their success the furthest of the failures dropped, until the parse reads up to it. Whatever fails before then is told as that failure, committed where what failed was. A failure another alternative committed is told over a dropped one, as now, and so is a refusal of text the dropped failure was read through. A memoized result keeps what its own parser dropped and nothing of its caller's.
3. **A token is read whole or not at all.** A reader that reads part of one only to refuse the rest declines before it: an infix operator at `->`, `---` or an absolute path, a field's `=` at `==` or `=>`, a comment's `--` at `---`, the postfix `!` at `!=`. A family's cases are judged against its indices once its `end` is read, since a case may go on until then.
4. **A token is quoted alone and underlined.** What stands in a missed token's place is one token: a word, a bracket, a comma, a semicolon or a quote alone, or a run of other symbols. The report spans it.
5. **The measure is a test.** A suite cuts every program and library file after a sample of its tokens, and asks of each cut that its report not end before the cut's last token.

**Rejected.** Each site committing by hand once its prefix is read: it is what the rule asks today and what the sites counted above did not do. **Rejected.** An item that read input failing its repetition, Lean's rule and Parsec's: an operator below the level being read and a function type's parameters read past their start and yield by design. **Rejected.** The furthest failure of the whole parse told over a commitment: a bind guard written `| m, let Option/some(k) = …` would be told an unexpected `=`, where the pattern's refusal says what to write. **Rejected.** A second parse that words what the first found furthest, rust-peg's: it spares a parse that succeeds what it carries, and is a second reading of every grammar site to keep equal to the first.

## What it does not take

- **Several expectations at one place told together.** Ford's and Parsec's merged sets are a design of their own.
- **Recovery.** What `recover` and `recover_until` skip and keep stays as it is.
- **A commitment inside its own alternative.** A lambda's parameter refused by name once its `=>` is read is told at the parameter.

## Stages

1. **Where a failure stands**, design 1. Check: the last two rows of the table told at their slip; a refusal by name told over a missed token at one place, and a look-ahead's failure at its start, as tests of `curios-parse`.
2. **A dropped failure is told**, designs 2, 3 and 5, with the five patches taken out. Check: every row of the table; the cut suite, which fails before this stage; the time to parse `/std` read before and after.
3. **A token is quoted alone**, design 4. Check: `1 ]] y` quotes one `]`, and each report of a missed token spans it.

## Verification and retirement

- Each row of [What is wrong today](#what-is-wrong-today) is a test with its control, and the cut suite passes.
- Each test that asserts a syntax report and moves is read: a report moves only to a later place, or to its own token's words.
- It retires with [Choice backtracks until an alternative commits](../../../curios-parse/README.md#choice-backtracks-until-an-alternative-commits) restated, its rejection narrowed to the furthest failure of the whole parse told over a commitment, and this file deleted.
