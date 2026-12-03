# A parse owns what it remembers

**This is a wart on a critical path:** every Curios and Curios/Core text is parsed so. A term's place ends where its parse's written text ended ([A place ends where written text ended](../../../curios-parse/README.md#a-place-ends-where-written-text-ended)), and a run owns what its parse remembers ([A run owns what a parse remembers](../../../curios-parse/README.md#a-run-owns-what-a-parse-remembers)), so no parse reads what another left. What is left is the memo's key: its parsers are told apart by numbers chosen by hand. The design below is decided, and modelled apart from the tree.

**Its next step is delivery, stage 3.**

## What is wrong today

- **The memo tells its parsers apart by a number chosen by hand.** `memoize` (`curios-parse/src/memo.rs`) keys its run's memo by a `u32` and an offset, and holds its results without their types. Two parsers of one type under one number would answer for each other, and nothing would say so; of two types, the read panics. The four numbers in use are distinct (`MEMO_TERM` to `MEMO_MATCH_PATTERN`, `curios-surface/src/parse.rs`).

## Known

- **[Memoization is packrat, keyed by nonterminal and offset](../../../curios-parse/README.md#memoization-is-packrat-keyed-by-nonterminal-and-offset)** decides the key. The decision is restated with the stage that changes it.

## Decided

By the user, on 2026-12-01.

- **A memoized parser is told apart by its own function.** Each named function has a type of its own, which fixes its result, and the memo is keyed by that type and the offset. No number is chosen, two parsers of one result are two, and so is one parser over each dialect. A result read at another type does not compile. The type of a function pointer does not say which function it is, and a closure that holds a value may answer otherwise for each, so a parser of any size but zero is refused. That is an assertion read as code is built, which the lint is not, and every build of the grammar reads it of all four. Three of the four are named functions already, and `term()`, which answers a chain, becomes one.

A program apart from the tree compiles and runs as stated: five parsers stay apart, two of them of one result and two of them one parser over two dialects, and each is parsed once; a function pointer, a closure that holds a value, and a result read at another type are each refused.

## Weighed against it

- **A memo keyed by its result's type and a number, by a type named for each nonterminal, or by a variant of an enum.** Two parsers of one result, given one key by mistake, would still answer for each other.

## Stages

Each is one commit.

3. **The memo's key.** Check: no number tells nonterminals apart; and a function pointer, a closure that holds a value, and a result read at another type are each refused, shown by one made of each.

## Verification and retirement

No parse reads a table another parse filled, and what the stage checks holds. The specification is retired with `curios-parse`'s README stating the memo's key.
