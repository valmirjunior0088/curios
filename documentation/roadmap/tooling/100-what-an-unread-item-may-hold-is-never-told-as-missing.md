# What an unread item may hold is never told as missing

**A bug.** One slip is told as several, and the reports after the first send the reader to mend what is not broken. An item the parser could not read, an *unread item*, stays in its unit as a hole, and what the hole may hold is told as missing: a name it may have declared or brought in is "not in scope", a witness it may have been is "no witness", what only it reads is "never used, delete it", a file its `mod` line may have declared is no file of the package, and a question about the unit is answered as though nothing were wrong with it. The unread item is known where the unit is refused (`with_broken`, `curios-pipeline/src/compile.rs`), and whatever reads the unit before that reads the hole as empty.

**Its next step is a delivery**: stage 1.

## What is wrong today

Each is a text put on standard input to the compiler of `601a0f500`, unless it says otherwise, and each is told its syntax error too, which is all it should be told.

**What only an unread item reads is told as never used.**

- Over `let f(n: /std/Nat) -> /std/Nat => n;`, `pub let x: /std/Nat = f(1) f;` and `pub let y: /std/Nat = 2;`: "`f` is never used", "delete it". Control: with `pub let x: /std/Str = f(1);`, read and then refused for its type, no lint is told.
- Over `use /std/{Nat, Str}`, `pub let x: Str = Str/concat("a", "b") Str;` and `pub let y: Nat = 2;`: "`Str` is never used", "delete it", which breaks the unit once `x` is mended.
- In a package whose one use of the dependency `shapes` stands in an unread item: "`shapes` is never used", "delete its row". A library the lowering refuses whole, here for declaring `x` twice, is told the same of every dependency it names.

**A name an unread item may have declared or brought in is told as not in scope.**

- `use /std/{Nat, Str` with its brace left open, then `pub let x: Str = "a";`: "`Str` is not in scope", "write it absolute, or `use /std/{Str}`", which is the line the reader wrote.
- `pub let x: Nat = 1 1; let y: Nat = 2;`, then `pub let z: Nat = y;`: "`y` is not in scope". The unread item's own name was read, and the item after it on its line was skipped with it.
- `pub induct Tree: pub Type | leaf() | node(Nat end`, then a use of `Tree/leaf()`: "`Tree` is not in scope". A `concept` is told the same of its methods, and `Size/size(1)` is sent to `/std/Tty/Size`. The unread item's name is bound, and no namespace is.
- `use m/{U}`, `m/U`, and `pub use m/{U}` read through another module, where `m` holds a `struct` whose name was not read: "`/m` has no `U`". A `use` that finds nothing also ends the lowering, so no other declaration of the unit is judged. After `use m/*`, `U` is "not in scope", and `m/*` is "never used".
- In a module whose `pub use inner/{T` was left open, `pub let f(_: inner/T) -> /std/Nat => 1;`: "private item exposed", "re-export `inner/T` beside `f`", which is the line that was not read. Control: with no such line written, it is told the same, and rightly.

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

- **What recovery skips is rarely another item, and where it may be is written in the text.** Over 327 files of `/std`, each broken a token at a time, no unread item whose name was read took another with it where the files stand as formatted (0 of 12,532 texts). With two items to a line it took one in 1,026 of 9,134, and where a module's items begin on its `{`'s line, so that no margin is there to resume at, in 7,277 of 8,569. In every one of those the skipped text holds, past the unread item's own head, a word that begins an item in a place an item could stand: where the reading failed, past a `;`, a `}` or an `end` on its line, or, where there is no margin, at the start of a line. The same words stand there in 10 of the 12,532.
- **A name whose declaration was not read is withheld already.** `Head::Broken` binds the name its head declared, public, and the elaborator withholds whatever reaches it, silently (`Poison`, `curios-elab/src/elaborate/module/recovery.rs`). A name that resolves to what an unread item *may* have declared goes the same way, with nothing added to the elaborator. Prototyped over `601a0f500`: every program above of a name, a witness and an unused declaration is told its syntax error alone, save the glob's lint, and every report told rightly is still told.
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

**What an unread item may have declared is read off its text, by the parser, which alone knows what it skipped.** Three facts are kept with it: whether it may have declared or brought in a *name* that nothing says, whether it may have been a *witness*, and whether the name it is known to declare is a *namespace* whose members nothing says. Its first word decides:

| It begins with | Its name was read | Its name was not |
| --- | --- | --- |
| `use` | | a name |
| `satisfy` | | a witness |
| `mod` | | a name and a witness |
| `induct`, `concept` | members of its namespace | a name |
| `let`, `struct`, `foreign` | nothing more | a name |
| `test` | nothing more | nothing more, since no name resolves to a test |
| none of these | | a name and a witness |

Each further item that may stand in its text, at a word that begins one in a place it could stand, adds what its own word may declare. The places are the ones [What is known](#what-is-known) names, outside every string and comment, and inside a bracket as outside one, since an unread item often leaves one open. A word in doubt costs a true report until the line is mended, when it is told; it never makes a false one.

**A name a lookup misses where an unread item may have declared it resolves to the name it would have there, and is withheld as a broken item's own name is.** This holds of a bare name, of each step of a path and of a `use` line, which so ends no lowering. It is asked of the module the name is missed in, and of no module the path passed through. A module's names are not all known where one of its items says so, where it brings in by a glob a module whose names are not, and below a module that may itself not have been read. A `pub use` selecting a name nothing says exports that name, and one that globs such a module leaves the exporting module's own names not all known. A name that is known is found as today, a private one is told as private, and a binder of the declaration comes first. No question answers such a name as a declaration or a module: a place written on one is answered as a place on an unread item's own name is today, by its term where one stands there and otherwise by nothing.

**A refusal that rests on no export showing a name is not made** of a unit where a module's names are not all known.

**A goal no witness answers is withheld** where the unit holds an unread item that may have been one, and where a witness at the goal's key is one the unit could declare, by the orphan rule. Whoever asks is answered so: a goal, an operator, a numeral, a premise, a bound, and a `!`. The unit is asked and no scope, a witness standing for its unit wherever it is written.

**What an unread item reads is not known**, whatever its first word. `unused-declaration` is told of no declaration of a unit holding one, `unused-import` of no import of a module holding one nor of a glob over a module whose names are not all known, and `unused-dependency` of no row of a package holding one, as [the lint decision](../../design/tooling/a-lint-is-an-exact-finding-read-off-the-compilation.md) states already. The mounts a unit's references were written under are a set or not known: not known for such a unit, for one the lowering refuses and for a subject whose text could not be read, each of which answers the empty set today.

**A `mod` chain answers that it could not be read where a header on it holds an unread item that may be a `mod` line**, and the file is then that unit's.

**A question about a unit holding an unread item is answered by the unit's refusal**, a miss and a module's page as any other name. A unit's rungs are answered as a program's: `text` and `core` printed, each unread item's report on standard error.

**Rejected.**

- **Silence wherever anything of the module is unread**, as gopls answers a file, and over the unit for a witness. The rule is one sentence and reads no text, and it hides every misspelling of a module while one line of it is being typed: 12,522 of the 12,532 texts hold no word in doubt.
- **Every name known where the unread item's own was read**, which is false of an item that shares its line.
- **Resuming at every word that begins an item, so that nothing is lost on a line.** `let`, `concept`, `satisfy` and `test` are words a body may go on with, as [recovery decides](../../../curios-surface/README.md#a-broken-item-stays-in-the-tree-and-strparse-is-whole-or-nothing); an item read where none stood is a false report, where a doubt costs a silence.
- **A cause of its own for such a miss, filed with the names that resolved to nothing.** Each stage that reads one would answer for it, where a name that resolves is withheld by what withholds the others.
- **A guard in each reader**, each asking for the unread items itself: every reader written beside the compile boundary since has read the hole as empty. [A path being typed is completed](304-a-path-being-typed-is-completed-from-what-its-module-exposes.md) and [the places a declaration is written](305-the-places-a-declaration-is-written-are-answered-and-renamed.md) are the next two.
- **The names an unread `use` line spelled before it broke**: a name past the break is still told as not in scope, and a line read in part is handed on as the line.
- **The key of an unread witness read off its head**, which silences the uses of that witness alone and costs a mechanism in three crates; one broken in its head is still told as missing (decided by the user on 2026-12-22).
- **A line saying what was withheld**, as Gleam names each module it skipped: the unread item's report is what there is to mend.

## What it does not take

- The exit of a rung that was reached and holds an unread item: it stays the 0 `usage.md` states of a program.
- Where a syntax report stands: [A syntax report stands where no program continues](../surface/106-a-syntax-report-stands-where-no-program-continues.md).

## Stages

1. **What only an unread item reads is not told as never used** (`curios-module`, `curios-pipeline`, `curios-wonder`). Check: the three programs of the first group and the refused library are told their error alone; with `x` mended to name neither, `f`, `Str` and `shapes` are told as never used.
2. **A name an unread item may have declared is withheld** (`curios-surface` for what it may have declared, `curios-module` for the lookups, the exports and the audit). Check: each program of the second group is told its syntax error alone, and each report told rightly stays told; `--at` on a segment of a path that nothing declares answers no module; the parser's own tests hold each row of the table and each place, with a text that holds the word where no item could stand.
3. **A witness an unread item may have been is withheld** (`curios-elab`, handed the fact beside the names `Context::set_broken` takes). Check: each program of the third group, with a witness broken in its body and in its head; a missing witness beside an unread `let` or `use`, and one at a type parameter, are told; a witness that stands answers its goals beside an unread one.
4. **A file whose `mod` line may not have been read is its unit's** (`curios-module`'s `RootSource`, `curios-package`). Check: `area.crs` is told `lib.crs`'s error; with every item of `lib.crs` read and none declaring it, it is loose.
5. **A question about a unit says what was not read** (`curios-wonder`). Check: `--name /x` and `--name /m` are told the syntax error, and a name absent from a unit read whole is told as absent; the module at `text` and at `core` prints, with the error on standard error.

Each stage restates what it makes stale: the first two, the surface README's decision, which gains the rule; the third, `curios-elab/README.md`'s decision on recovery; the last, `usage.md`'s Wondering, which states a unit's rungs.

## Verification and retirement

Every program under What is wrong today is a test of the stage that settles it, with its control, in the suite of the crate the stage changes. No verdict of either checker moves for a unit whose every item was read, and no unit is stored that says otherwise than it did: one holding an unread item is refused before it is stored. The specification retires when each group is told as its stage states, and the rule stands in [a broken item stays in the tree](../../../curios-surface/README.md#a-broken-item-stays-in-the-tree-and-strparse-is-whole-or-nothing).
