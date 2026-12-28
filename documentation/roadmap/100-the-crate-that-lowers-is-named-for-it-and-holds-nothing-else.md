# The crate that lowers is named for it and holds nothing else

This work, which the project has adopted, lets the compiler's first stage be found by its name, as every other stage is, and lets a crate that only reads files depend on no more than that. The first stage of the compiler lowers what an author wrote to Curios/Core, and its crate is called `curios-module`, after the module system it once was. Some 12,600 of its 14,400 lines are the lowering. The rest gathered there because the crate stood first: the names the compiler knows, the reading of files, and what the documentation is made from.

**Its next step is a delivery**, stage 1.

## What is wrong today

- **The name.** The compiler's Rust says "the lowering" 288 times and "module system" five. Every other stage's crate is named by its verb: `curios-elab`, `curios-erase`, `curios-explicate`, `curios-emit`.
- **The verb is shared.** About 590 lines use "lower" for something else: `curios-emit` of writing WebAssembly, `curios-cps` of what `curios-emit` does, `curios-erase` of itself, tests of compiling to the end.
- **The names the compiler knows are held in three places.** Their shape is `curios-common`'s (`syntax.rs`, 794 lines), which the certifier links and never reads. Their spellings are `curios-module`'s (`registry.rs`, 174). The suites beneath that crate read a second spelling (`curios-common`'s `test_support/registry.rs`), which the library has left behind: it says `/std/Digest`, `/std/Subtract` and `/std/Bool/False`, and the library `/std/Hash`, `/std/ops/Sub` and `/sys/Bool/False`. And `curios-surface`, which `curios-module` stands on, depends on it in its tests for the spellings alone: a cycle.
- **Finding and reading files** (`root_source.rs`, `load.rs`, `package_root.rs`, 809 lines) is taken by seven crates. `curios-package` depends on the lowering for it and for two words of the registry, and `curios-js` for it alone.
- **The documentation's record** is made of a finished unit (`into_core/document.rs`, 979). The lowering never calls it, and depends on the crate that renders pages for it.
- **`Definitions` holds more than definitions**: a unit's `def`s and recursions, its families, structures and concepts, and its `foreign`s, for all of which the guide's word is a declaration.
- **The word it should have is taken twice.** `curios_core::Declarations` says which item declares a name, which `curios_core::Places` says too, and the lowering revises the two side by side (`into_core/revision.rs`). `curios_analysis::Declarations` is the families one analysis runs over.

Lines are neither blank nor comment, outside tests, read at `f004e6b7d0`.

## Goal

`curios-lower` turns a parsed unit into Curios/Core, resolves its names on the way, and holds what that walk needs. Each stage has one verb and no other stage uses it: lower, elaborate, certify, erase, explicate, emit.

## Settled

- **The names**: `curios-module` becomes `curios-lower`, and `Definitions` becomes `Declarations`, with the functions, fields and parameters that hold one. `Definition` stays the name of one definition. `module` keeps the language's sense, what `mod` declares, and the freed name is given to nothing.
- **The word's claimants**: the table goes and `Places` answers for it. The analysis's set is `Analyzed`.
- **The phrase**: "a module's items" becomes "a unit's declarations", and the comments of the list and of its tables say so. A comment elsewhere that says "module" of what a stage hands on stays: it is the name Curios/ANF, Curios/CPS and WebAssembly give theirs.
- **The verbs**: `curios-emit` emits WebAssembly and `curios-cps` calls it the emitter. The step of `curios-emit` that makes the machine graph (`machine.rs`) builds it, and writes nothing yet. `curios-erase` erases. `frames.rs` rewrites. The back half is `emit_from_anf`. A rule that binds every stage says "a stage".
- **`Lift` and `Lower` stay at the host boundary.** They are the Component Model's own pair, and name no stage.
- **The registry goes to `curios-surface` whole**, shape and spellings. The two were parted because its readers stood beneath the crate that fills it, and every one of them depends on `curios-surface` already.
- **Files are found and read in `curios-surface`.** How a unit's modules lie in files is a rule of the written language ([Modules](../language.md#modules)), which that crate implements. A crate of its own would add one for 809 lines, to part a source from the few words a manifest says of its unit.
- **The documentation's record is made in `curios-unit`**, of the three parts of a unit. The lowering answers it questions and hands out no table, as that crate's README decides.
- **Resolution, the audit of what is exposed, the unused-declaration lint and what a place in a file names stay**: they run with the lowering, or read what it recorded and keeps to itself. The last (`mention.rs`) would need eight doors opened for 386 lines.

## Stages

1. **The registry goes to `curios-surface`**, and the suites' second spelling goes: the certifier's fixtures, which write some 700 names in it, take the library's. Check: no crate `curios-surface` stands on names a slot; its tests depend on no crate above it; the library's images are the same bytes; the suites of `curios-common`, `curios-surface`, `curios-elab`, `curios-erase` and `curios-cert` pass.
2. **Finding and reading files go to `curios-surface`.** What can go wrong there is an error of its own, `ModuleError`, which the lowering's holds. Check: neither `curios-package` nor `curios-js` depends directly on the lowering, and every report of a file not found or not read says what it said, no expected text being edited.
3. **The documentation's record goes to `curios-unit`.** It takes the trees from the unit's source, and asks the lowering through one view, which `PreparedText::named_by` and `unnamed_by` share. Check: the lowering depends on neither `curios-document` nor `curios-print`, and the standard library's records are the same bytes.
4. **The crate and the verbs.** Check: by a search over the tree, no line uses "lower" of another stage, the host boundary aside; every link of the documents leads somewhere; no expected output changes but where it names the crate or the span.
5. **`Definitions` becomes `Declarations`**, its claimants renamed first. Check: by a search, nothing is called by the old name; the library's images are the same bytes.

## What it costs

Stage 4 moves some 50 files, and changes the name in some 210 Rust files, 28 documents and 15 others; stage 5 changes 96 files. Each is mechanical, and each meets every branch open at the time, so both are written as scripts that are run again after a rebase. No stage changes what a program means or what is stored, but for the name of a span in a profile.

## Verification and retirement

After each stage: format, lints, the documentation build and its links, and the tests its check names. The tests of every crate the work touched run once, before it lands. When the last stage has landed, `curios-lower/README.md` states what the crate holds and what it does not, [the certifier's closure](soundness/201-the-certifiers-closure-holds-what-a-judgment-reads.md) no longer counts the registry, and this file goes.
