# What a step runs is read off its task file

**This is a wart on a critical path.** Every check of the repository is a step of `xtask`'s, and what a step runs cannot be read off its task file: which crates it takes is the root manifest's to say, and which steps run depends on the words of their commands. The second lets a run pass with a check left out.

**Its next step is delivery, stage 3.**

## What is wrong today

Read off the code of `b46e4252a`.

- **The crates are chosen outside the task files.** `compiler lint clippy` names no package, and `compiler test` names those given and none where none is. What either takes then is `default-members = ["curios*"]` in the root `Cargo.toml`, which every bare cargo command reads too.
- **A flag chooses steps.** A run keeps, of the steps asked for, those that use every flag given (`xtask/src/schedule.rs`). `compiler --package X` leaves the lint out, and a word added to one step's command changes which steps another command line runs. Where no step uses every flag given, nothing runs and the run passes. No two flags of today reach that.
- **A positional argument has rules of its own.** A group takes none. A step that requires one and is reached through a group or a requirement panics (`argued`, `xtask/src/values.rs`). None is today.
- **A document gives a command no runner takes.** [A top-level value is computed where its unit is compiled](../design/compilation/a-top-level-value-is-computed-where-its-unit-is-compiled.md) files its spans by `cargo xtask profile programs/hello_world.crs --profile release`, where the step is `profile release` and the program its argument.

## Known

Read over the code of `b46e4252a`.

- **The task files declare seven values from the command line.** Two are flags, `package` and `expression`, both `compiler test`'s. Five are positional, each used as one word: `bump`, `version`, `stream`, `program` and `sql`.
- **`--package 'curios*'` selects what `default-members` does**: the same 36 crates, and the same packages with the same features line for line, by `cargo tree --edges normal,build,dev --prefix none --format '{p} {f}'` over each, sorted. Over the whole workspace it differs. `cargo tree` takes `--package` more than once, and so does nextest, which hands it to cargo: `nextest list --package 'curios-ab*' --package curios-num` lists both selections.
- **No other cargo command relies on `default-members`** in the workflows, the scripts, the task files or the aliases; the one Rust that spawns cargo, `xbench`'s runner, names its package.
- **Every command a document gives with a flag names one step.**
- **A step's own flag may be spelled `--version`.** The top command's `--version` is the top's alone, and `cargo xtask installer --version 1.2.3` reaches the step's.

## Decided

By the user, on 2026-12-01, and the questions it left open on 2026-12-02.

- **`default-members` goes completely**, and the task files state which crates each step takes. A bare cargo command then takes every member.
- **The command line takes flags and no positional argument.** Any flag may be given more than once, and no key limits that.
- **The path chooses the steps, and a flag never does.** A step takes the flags its commands use and a group takes none. Any other flag is refused before anything runs. Passing `--package` to both Clippy and the tests is then two commands.
- **A value is the same for the whole run**, in the steps that the chosen one needs too. A flag that the chosen step does not use is refused, so none reaches the handoff's steps through `handoff`. A value that a run needs and nothing gives is refused before the first step.
- **A flag is named as its value.** `package` is `--package`, with no short form, and `expression` becomes `filterset`. Its declaration is `{ flag = <its help>, else = … }`, with no `else` where it is required. It is declared once and shared by being used, as a tool is. Two values of one name in two files are two flags, and a step that uses both is refused as the files are read, as is a flag named `help`.

## Stages

3. **The command line.** The rules of *Decided* on flags, with positional arguments and the choice of steps by flag gone. Each caller is changed with them: `.github/workflows/release.yml`, `curios-profile/README.md`, `programs/README.md`, `documentation/design/every-profile-compiles-optimized-and-a-test-keeps-its-checks.md`, `documentation/design/compilation/a-top-level-value-is-computed-where-its-unit-is-compiled.md`, `xbench/src/measurements/unfolding.rs`, `xtask/README.md`'s release, and the comments of `install.sh.in` and `release.sh`. Check: a flag moves no step in or out of a run; a group refuses one; a needed value that is not given, or given twice where one word stands, is refused before the first step, through a requirement too; and a search finds no positional argument in use.
4. **The crates.** Clippy and the tests share `package`, whose `else` is `curios*`, and `default-members` goes. The jig keeps `--package x*` and takes no flag. Check: Clippy and nextest each take `--package` more than once; the packages and features of each selection are what they were, by the `cargo tree` of *Known*; and no member is left out of both the compiler's steps and the jig's.

## Verification and retirement

What each step runs is read off the task files alone, and no run passes with a check left out. The specification is retired once `xtask`'s README states the forms and the flags, each with what was rejected for it:

- `default-members`, which *The jig's crates are members the compiler's checks leave out* argues for.
- A table in a command, `{ each = …, words = … }`; words that a flag's declaration adds; a list repeated with nothing marked; text outside the braces repeated by what is in them; a list written inside a string, which its spaces would split; and `[[step.run]]` tables.
- A key that limits how often a flag is given, a limit on what it may name, and steps chosen by flag. The README kept flags apart from its other values partly because they chose steps, and that reason goes.
- Conditions, which it rejects already, `{.x ? '…'}` among them.
