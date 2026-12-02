# What a step runs is read off its task file

**This is a wart on a critical path.** Every check of the repository is a step of `xtask`'s, and what a step runs cannot be read off its task file: which crates it takes is the root manifest's to say.

**Its next step is delivery, stage 4.**

## What is wrong today

Read off the code of `b46e4252a`.

- **The crates are chosen outside the task files.** `compiler lint clippy` names no package, and `compiler test` names those given and none where none is. What either takes then is `default-members = ["curios*"]` in the root `Cargo.toml`, which every bare cargo command reads too.

## Known

Read over the code of `b46e4252a`.

- **`--package 'curios*'` selects what `default-members` does**: the same 36 crates, and the same packages with the same features line for line, by `cargo tree --edges normal,build,dev --prefix none --format '{p} {f}'` over each, sorted. Over the whole workspace it differs. `cargo tree` takes `--package` more than once, and so does nextest, which hands it to cargo: `nextest list --package 'curios-ab*' --package curios-num` lists both selections.
- **No other cargo command relies on `default-members`** in the workflows, the scripts, the task files or the aliases; the one Rust that spawns cargo, `xbench`'s runner, names its package.

## Decided

By the user, on 2026-12-01, and the questions it left open on 2026-12-02.

- **`default-members` goes completely**, and the task files state which crates each step takes. A bare cargo command then takes every member.

## Stages

4. **The crates.** Clippy and the tests share `package`, whose `else` is `curios*`, and `default-members` goes. The jig keeps `--package x*` and takes no flag. Check: Clippy and nextest each take `--package` more than once; the packages and features of each selection are what they were, by the `cargo tree` of *Known*; and no member is left out of both the compiler's steps and the jig's.

## Verification and retirement

What each step runs is read off the task files alone, and no run passes with a check left out. The specification is retired once `xtask`'s README states the forms and the flags, each with what was rejected for it:

- `default-members`, which *The jig's crates are members the compiler's checks leave out* argues for.
- A table in a command, `{ each = …, words = … }`; words that a flag's declaration adds; a list repeated with nothing marked; text outside the braces repeated by what is in them; a list written inside a string, which its spaces would split; and `[[step.run]]` tables.
- A limit on what a flag may name.
- Conditions, which it rejects already, `{.x ? '…'}` among them.
