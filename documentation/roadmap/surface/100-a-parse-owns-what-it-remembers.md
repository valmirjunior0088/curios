# A parse owns what it remembers

**This was a wart on a critical path:** every Curios and Curios/Core text is parsed so. Each stage has landed: a term's place ends where its parse's written text ended ([A place ends where written text ended](../../../curios-parse/README.md#a-place-ends-where-written-text-ended)), a run owns what its parse remembers ([A run owns what a parse remembers](../../../curios-parse/README.md#a-run-owns-what-a-parse-remembers)), and the memo tells its parsers apart by their own functions ([Memoization is packrat, keyed by the parser's own function and offset](../../../curios-parse/README.md#memoization-is-packrat-keyed-by-the-parsers-own-function-and-offset)).

**Its next step is retirement.**

## Verification and retirement

No parse reads a table another parse filled, and what each stage checked holds. The specification is retired with `curios-parse`'s README stating whose the tables are and how the memo is keyed, and `curios-surface`'s what it keeps in them.
