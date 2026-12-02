# What a step runs is read off its task file

**This is a wart on a critical path.** Every check of the repository is a step of `xtask`'s, and what a step runs cannot be read off its task file: which crates it takes is the root manifest's to say, what a word becomes depends on what its value holds, and which steps run depends on the words of their commands. Two of these let a run pass with a check left out. The runner also knows this repository and Rust in its code, where it is to be any repository's.

**Its next step is delivery, stage 1.**

## What is wrong today

Read off the code of `b46e4252a`.

- **The crates are chosen outside the task files.** `compiler lint clippy` names no package, and `compiler test` names those given and none where none is. What either takes then is `default-members = ["curios*"]` in the root `Cargo.toml`, which every bare cargo command reads too. A flag cannot state what it stands for where it is not given: only a positional argument has an `else`.
- **What a word becomes depends on its value.** `{.x}` alone in a string may be several words or none, and is refused beside other text where it may be (`Word::alone` and `several`, `xtask/src/tree.rs`). A flag's value is always handed on after the flag's own long spelling, so a step cannot choose the option it passes (`Values::word`, `xtask/src/values.rs`).
- **An empty output leaves its command out, and the step passes.** `Values::command` answers `None`, and the runner goes on to the next instruction (`xtask/src/runner.rs`). A pattern that matches no file turns the check of those files into a pass: a step running `false` over such an output passes without running it.
- **A flag chooses steps.** A run keeps, of the steps asked for, those that use every flag given (`xtask/src/schedule.rs`). `compiler --package X` leaves the lint out, and a word added to one step's command changes which steps another command line runs. Where no step uses every flag given, nothing runs and the run passes. No two flags of today reach that.
- **A positional argument has rules of its own.** A group takes none. A step that requires one and is reached through a group or a requirement panics (`argued`, `xtask/src/values.rs`). None is today.
- **A command's first words are read by their look.** Each that looks like `NAME=value` sets the environment (`is_assignment`, `xtask/src/launch.rs`), and so does a value's word that looks so: `{.distribution.remapped}` is `CARGO_ENCODED_RUSTFLAGS=…`.
- **The runner is this repository's and Rust's.** In its code are the task files' places (`tree.rs`), `xtask/.artifacts` and cargo's directories (`places.rs`), the four values of Rust's and the `rustc` one of them asks (`values.rs`), `cargo` launched through `$CARGO` (`launch.rs`), the command's name and version (`cli.rs`), and data a crate's build reads kept in that crate's `.artifacts`, where a `Cargo.toml` is wanted (`tools.rs`).
- **A document gives a command no runner takes.** [A top-level value is computed where its unit is compiled](../design/compilation/a-top-level-value-is-computed-where-its-unit-is-compiled.md) files its spans by `cargo xtask profile programs/hello_world.crs --profile release`, where the step is `profile release` and the program its argument.

## Known

Read over the code of `b46e4252a`.

- **The task files declare seven values from the command line.** Two are flags, `package` and `expression`, both `compiler test`'s. Five are positional, each used as one word: `bump`, `version`, `stream`, `program` and `sql`.
- **48 steps hold 66 instructions**, and `handoff` none: 54 commands written as lists, 10 as `{ in, do }` and 2 writes. 20 of them are written over several lines. Eight commands set their environment by their first word: six by a word written so, in `bundle test`, `compiler caches binaryen`, `compiler caches prelude` and `distribution test`, and two by `{.distribution.remapped}`, in `compiler launcher` and `distribution build`.
- **Eight values are a command's output**, each a `git ls-files`, and none is empty: the shortest is 5 files and the longest 352.
- **`--package 'curios*'` selects what `default-members` does**: the same 36 crates, and the same packages with the same features line for line, by `cargo tree --edges normal,build,dev --prefix none --format '{p} {f}'` over each, sorted. Over the whole workspace it differs. `cargo tree` takes `--package` more than once, and so does nextest, which hands it to cargo: `nextest list --package 'curios-ab*' --package curios-num` lists both selections.
- **No other cargo command relies on `default-members`** in the workflows, the scripts, the task files or the aliases; the one Rust that spawns cargo, `xbench`'s runner, names its package.
- **Every command a document gives with a flag names one step.**
- **A step's own flag may be spelled `--version`.** The top command's `--version` is the top's alone, and `cargo xtask installer --version 1.2.3` reaches the step's.
- **The forms below were modelled**, apart from `xtask`, over 15 cases, each as expected: an option repeated as a word of its own and as one word, a value with spaces, one value named twice, another value beside it, a join, an empty list, and each refusal.

## Decided

By the user, on 2026-12-01, and the questions it left open on 2026-12-02.

- **`default-members` goes completely**, and the task files state which crates each step takes. A bare cargo command then takes every member.
- **The runner is a library that any repository could use.** It relies on nothing of this one's, and has no behaviour fit to it. `main.rs` may assume things of the repository, and hands the library's entry point all it needs to know: the task files, the root, the runner's own directory and the name a reader keeps its downloads under, the command's name and version, the values it fills, the host triple, and the program that `cargo` is launched as.
- **`main.rs` reads the task files as it runs** and hands the library their text, each file of `xtask/tasks/` a group named after it, so an edit to them needs no build, as today.
- **The values `main.rs` fills are a table it hands over**, each computed before the run, `{!rust_sysroot}` by the one `rustc --print sysroot` a run asks.
- **A download is kept in the `.artifacts` of what reads it.** `main.rs` hands the library the runner's own directory, `xtask`, and that name: a tool, and data a step's command reads, is kept in `xtask/.artifacts`, and data `beside` a directory in that directory's `.artifacts`, which needs the directory alone. No task file changes for it.
- **The command line takes flags and no positional argument.** Any flag may be given more than once, and no key limits that.
- **A value is a list of words**, wherever it is from. An empty one is refused unless it has an `else`, and `else = []` says that empty is fine. A command's output may state one too.
- **A command is a list whose items are strings and lists.**
  - **A string is one word.** In it, `{.x}` is exactly one word of `x`, and the run is refused otherwise. `{.x[,]}` is every word of `x`, with the text in the brackets between them.
  - **A list is written once for each word of one value**, which it marks `{.x[]}`: `["--package", "{.compiler.package[]}"]`. It may name that value more than once, beside others as `{.y}` and `{.y[,]}`. It holds strings alone. One that marks no value, or two, is refused, and so is `{.x[]}` outside a list. `["{.compiler.sources[]}"]` is every file, each a word.
  - Braces affect nothing outside them, and a form means one thing alone and beside other text. There is no condition, no calculation and nothing nested. Anything else is a script's.
- **A mistake in what a command is given is its author's.** `"--files", ["{.files[]}"]` leaves `--files` alone where `files` is empty, and the runner does not look for it.
- **`run` keeps its shape**: a list of instructions, where a command is a list, or a table where it states more. Every `run` is written over several lines, each instruction on one line, and a list in a command inline. This is how the files are written, and no rule of the runner's.
- **The path chooses the steps, and a flag never does.** A step takes the flags its commands use and a group takes none. Any other flag is refused before anything runs. Passing `--package` to both Clippy and the tests is then two commands.
- **A value is the same for the whole run**, in the steps that the chosen one needs too. A flag that the chosen step does not use is refused, so none reaches the handoff's steps through `handoff`. A value that a run needs and nothing gives is refused before the first step.
- **A flag is named as its value.** `package` is `--package`, with no short form, and `expression` becomes `filterset`. Its declaration is `{ flag = <its help>, else = … }`, with no `else` where it is required. It is declared once and shared by being used, as a tool is. Two values of one name in two files are two flags, and a step that uses both is refused as the files are read, as is a flag named `help`.
- **`env` states a command's environment**, in the table that `in` and `do` are in: `{ env = { NAME = "value" }, do = […] }`. No word is read by its look. `remapped` becomes the list of rustc's flags, which `CARGO_ENCODED_RUSTFLAGS` joins as `{.distribution.remapped[\u001F]}`.
- **A row draws a command as its task file writes it**: a list in brackets, `[--package {.compiler.package[]}]`, and its environment in a span of its own before the command's, after its directory's where it states one, `` in `<directory>` with `NAME=value`: `<command>` ``, so the command's span still holds the command alone.

## Stages

1. **The library.** `xtask/src/lib.rs` holds the runner, and `main.rs` hands it what *Decided* lists. Data kept `beside` a directory needs that directory alone. The tests of this repository's files move to `main.rs`. Check: the library's tests build trees whose places, command name and filled values are none of this repository's; a search of the library, its tests included, finds no name of this repository's, cargo's or Rust's, `cargo` among them; and `--help` at every path prints what it did.
2. **The words.** First a commit of layout alone, which puts each instruction on one line. Then the forms, an `else` for a flag and for an output, a flag's value as the words given, and `env` with its span on the rows. Check: the files hold the same data before and after the layout; each case of the model, each refusal among them, is a test of the library's; a step whose output is empty with no `else` fails; and every command of the task files, with each flag given and not, becomes the same words in the same environment as before.
3. **The command line.** The rules of *Decided* on flags, with positional arguments and the choice of steps by flag gone. Each caller is changed with them: `.github/workflows/release.yml`, `curios-profile/README.md`, `programs/README.md`, `documentation/design/every-profile-compiles-optimized-and-a-test-keeps-its-checks.md`, `documentation/design/compilation/a-top-level-value-is-computed-where-its-unit-is-compiled.md`, `xbench/src/measurements/unfolding.rs`, `xtask/README.md`'s release, and the comments of `install.sh.in` and `release.sh`. Check: a flag moves no step in or out of a run; a group refuses one; a needed value that is not given, or given twice where one word stands, is refused before the first step, through a requirement too; and a search finds no positional argument in use.
4. **The crates.** Clippy and the tests share `package`, whose `else` is `curios*`, and `default-members` goes. The jig keeps `--package x*` and takes no flag. Check: Clippy and nextest each take `--package` more than once; the packages and features of each selection are what they were, by the `cargo tree` of *Known*; and no member is left out of both the compiler's steps and the jig's.

## Verification and retirement

What each step runs is read off the task files alone, and no run passes with a check left out. The specification is retired once `xtask`'s README states the forms, the flags and the library's bounds, each with what was rejected for it:

- `default-members`, which *The jig's crates are members the compiler's checks leave out* argues for, and the runner that "know[s] nothing of cargo, npm or Biome", now true of the library.
- A table in a command, `{ each = …, words = … }`; words that a flag's declaration adds; a list repeated with nothing marked; text outside the braces repeated by what is in them; a list written inside a string, which its spaces would split; and `[[step.run]]` tables.
- A key that limits how often a flag is given, a limit on what it may name, and steps chosen by flag. The README kept flags apart from its other values partly because they chose steps, and that reason goes.
- Conditions, which it rejects already, `{.x ? '…'}` among them.
