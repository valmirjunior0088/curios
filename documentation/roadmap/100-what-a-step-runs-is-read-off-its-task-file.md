# What a step runs is read off its task file

Every check of the repository is a step of `xtask`'s, and every stage has landed: what a step runs is read off its task file alone.

**Its next step is its retirement.**

## Verification and retirement

What each step runs is read off the task files alone, and no run passes with a check left out. The specification is retired once `xtask`'s README states the forms and the flags, each with what was rejected for it:

- A table in a command, `{ each = …, words = … }`; words that a flag's declaration adds; a list repeated with nothing marked; text outside the braces repeated by what is in them; a list written inside a string, which its spaces would split; and `[[step.run]]` tables.
- A limit on what a flag may name.
- Conditions, which it rejects already, `{.x ? '…'}` among them.
