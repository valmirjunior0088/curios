# What an unread item may hold is never told as missing

**A bug.** One slip is told as several, and the reports after the first send the reader to mend what is not broken. An item the parser could not read, an *unread item*, stays in its unit as a hole, and what the hole may hold is told as missing: a witness it may have been is "no witness", a file its `mod` line may have declared is no file of the package, and a question about the unit is answered as though nothing were wrong with it. The unread item is known where the unit is refused (`with_broken`, `curios-pipeline/src/compile.rs`), and whatever reads the unit before that reads the hole as empty.

**Its next step is a delivery**: stage 3.

## What is wrong today

Each is a text put on standard input to the compiler of `601a0f500`, unless it says otherwise, and each is told its syntax error too, which is all it should be told.

**A witness an unread item may have been is told as missing.**

- `satisfy Show(One) { show(x) => }` beside `Show/show(One { value = 1 })`: "no witness", "wanted: `Show(One)`". `Eql(One)` is told the same at an `==`.
- A numeral at a type whose `Number` witness was not read: "type mismatch".
- A `!` over a type whose `Monad` witness was not read: "not a monad".
- `pub let x: Nat = 1 1; satisfy Show(One) { … }` on one line: "no witness", the witness skipped with `x`.

**A file whose `mod` line was not read is taken for no unit's.** Where `lib.crs` holds `pub mod = area;`, `curios check area.crs` compiles the file on its own: "`/shapes` names no module" for a dependency its package declares, and nothing of `lib.crs`. [`usage.md`](../../usage.md) states the reverse: a file no line that was read reaches is "the first unit's whose lines could not be read, which reports what it could not read" (`Chain`, `curios-package/src/selection.rs`, which asks whether a header parsed and not whether each of its items did).

**A question about the unit is answered as though it were read.**

- Over `pub let x: /std/Nat = ;` and `pub let y: /std/Nat = 2;`, `curios wonder --name /x -` says "unknown declaration", "nothing in scope is declared or exported at this path", where `--name /y` says the syntax error in `x`.
- Over a module `m` holding those two, `--name /m` says "exposing 1 name" and exits 0.
- `--stage text` and `--stage core` over the module print it, exit 0 and write nothing to standard error, `core` leaving `x` out. `--stage core-elab` refuses it. A program at `text` and `core` prints and writes the error to standard error, which is what `usage.md` states of a program; it states neither way of a unit.

What is told rightly beside an unread item, and stays told: a misspelling beside `pub let x: Nat = 1 1;` alone on its line; a missing witness beside the same; a misspelling beside an unread `satisfy` in whose text no other item may stand; a witness missing at a type parameter with no premise; and a name another module lacks, every item of which was read.

## What is known

- **Whoever asks for the unread items asks by hand.** `with_broken` at the compile boundary, the prelude's build, `set_broken` at each of its call sites. Every other reader takes the lowering as whole.
- **An item elaboration refuses is no hole.** It was read, so what it reads, declares and is a witness of is known.

## How peers answer it

Read at each project's default branch in December 2026; rustc 1.99.1, javac 27, Clang and GCC were run.

- **Most report syntax errors alone**: TypeScript, C#, Java, `go build`, Zig, GHC, Agda and Idris 2 resolve no name of a program that did not parse. Curios reads on, [as decided](../../../curios-surface/README.md#a-broken-item-stays-in-the-tree-and-strparse-is-whole-or-nothing).
- **rustc is silent where text was lost, and nowhere else.** A path into a file module is told nothing where the parser could not recover, since the error "might have caused `bar` to not be parsed" ([#133937](https://github.com/rust-lang/rust/pull/133937)), and is told its misses where it did recover. [#160664](https://github.com/rust-lang/rust/pull/160664), open, narrows a like rule to the module the lookup fails in, since the wider one hid real misses.
- **gopls is silent over the whole file**, "as parser recovery can be quite lossy" ([golang/go#59888](https://github.com/golang/go/issues/59888)).
- **Go's checker binds an import that failed to a package it marks `fake`**: every lookup in it fails silently, and it counts as used (`go/types/package.go`, `resolver.go`).
- **Lean 4, Scala 3, Swift, Clang and GCC are silent within the broken piece**, and report what it took from elsewhere.
- **An unused finding is withheld near an error** by Go, TypeScript, Clang, Scala 3 and Lean 4.
- **None answers for a witness**: an `impl` lost in a file rustc could not read is told as "`One` doesn't implement `Display`".

## The design

**What an unread item may have declared is kept with it** (`Lost`, `curios-surface/src/resume.rs`), read off its text by the parser, and a name it may have declared is withheld, as [recovery decides](../../../curios-surface/README.md#a-broken-item-stays-in-the-tree-and-strparse-is-whole-or-nothing). What is left reads the same fact.

**A goal no witness answers is withheld** where the unit holds an unread item that may have been one, and where a witness at the goal's key is one the unit could declare, by the orphan rule. Whoever asks is answered so: a goal, an operator, a numeral, a premise, a bound, and a `!`. The unit is asked and no scope, a witness standing for its unit wherever it is written.

**A `mod` chain answers that it could not be read where a header on it holds an unread item that may be a `mod` line**, and the file is then that unit's.

**A question about a unit holding an unread item is answered by the unit's refusal**, a miss and a module's page as any other name. A unit's rungs are answered as a program's: `text` and `core` printed, each unread item's report on standard error.

**Rejected.**

- **Silence over the unit for a witness wherever anything of it is unread**, which hides every missing witness of a unit while one line of it is being typed.
- **A guard in each reader**, each asking for the unread items itself: every reader written beside the compile boundary since has read the hole as empty. [A path being typed is completed](304-a-path-being-typed-is-completed-from-what-its-module-exposes.md) and [the places a declaration is written](305-the-places-a-declaration-is-written-are-answered-and-renamed.md) are the next two.
- **The key of an unread witness read off its head**, which silences the uses of that witness alone and costs a mechanism in three crates; one broken in its head is still told as missing (decided by the user on 2026-12-22).
- **A line saying what was withheld**, as Gleam names each module it skipped: the unread item's report is what there is to mend.

## What it does not take

- A `let`, a `concept`, a `satisfy` or a `test` that begins a line deeper than its module's first item, in the text of a broken one: it stands as a body's own does, and what it declared is told as missing.
- The exit of a rung that was reached and holds an unread item: it stays the 0 `usage.md` states of a program.
- Where a syntax report stands: [A syntax report stands where no program continues](../surface/106-a-syntax-report-stands-where-no-program-continues.md).

## Stages

3. **A witness an unread item may have been is withheld** (`curios-elab`, handed the fact beside the names `Context::set_broken` takes). Check: each program above of a witness is told its syntax error alone, with a witness broken in its body and in its head; a missing witness beside an unread `let` or `use`, and one at a type parameter, are told; a witness that stands answers its goals beside an unread one.
4. **A file whose `mod` line may not have been read is its unit's** (`curios-module`'s `RootSource`, `curios-package`). Check: `area.crs` is told `lib.crs`'s error; with every item of `lib.crs` read and none declaring it, it is loose.
5. **A question about a unit says what was not read** (`curios-wonder`). Check: `--name /x` and `--name /m` are told the syntax error, and a name absent from a unit read whole is told as absent; the module at `text` and at `core` prints, with the error on standard error.

Each stage restates what it makes stale: the third, `curios-elab/README.md`'s decision on recovery; the last, `usage.md`'s Wondering, which states a unit's rungs.

## Verification and retirement

Every program under What is wrong today is a test of the stage that settles it, with its control, in the suite of the crate the stage changes. No verdict of either checker moves for a unit whose every item was read, and no unit is stored that says otherwise than it did: one holding an unread item is refused before it is stored. The specification retires when each group is told as its stage states, and the rule stands in [a broken item stays in the tree](../../../curios-surface/README.md#a-broken-item-stays-in-the-tree-and-strparse-is-whole-or-nothing).
