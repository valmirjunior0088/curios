# The crate that lowers is named for it and holds nothing else

**Adopted.** The first stage of the compiler lowers what an author wrote to Curios/Core, and its crate is called `curios-module`, after the module system it once was. Some 12,600 of its 14,000 lines are the lowering. The rest gathered there because the crate stood first: the reading of files, the names the compiler knows, and what the documentation is made from. Named and cut for what it does, it is found by whoever looks for the lowering, and `curios-package` no longer links the whole of it to find a file.

**Its next step is a delivery**, stage 1. It is taken once `loops-owe-a-value`, `facts-in-classes` and the housekeeping line are on `main`, since it moves files the three of them change.

## What is wrong today

- **The name.** The compiler's Rust says "the lowering" 287 times and "module system" five. Every other stage's crate is named by its verb: `curios-elab`, `curios-erase`, `curios-explicate`, `curios-emit`.
- **The verb is shared.** About 590 lines use "lower" for something else: `curios-emit` of writing WebAssembly, `curios-cps` of what `curios-emit` does, `curios-erase` of itself, tests of compiling to the end.
- **`Definitions` holds more than definitions**: a unit's `let`s and recursions, its families, structures and concepts, and its `foreign`s, for all of which the guide's word is a declaration. Its items are called "a module's", where they are a whole unit's.
- **Finding and reading files** (`root_source.rs`, `load.rs`, `package_root.rs`, 790 lines) is taken by seven crates. `curios-package` links the lowering for it and for two words of the registry, and `curios-js` for it alone.
- **The names the compiler knows** (`registry.rs`, 174) name nothing of the lowering, and `curios-surface`, which the crate stands on, depends on it in its tests for them alone: a cycle.
- **The documentation's record** is made of a finished unit (`into_core/document.rs`, 986). The lowering never calls it, and depends on the crate that renders pages for it.

Lines are neither blank nor comment, outside tests, read at `c1f21e5a8a`.

## Goal

`curios-lower` turns a parsed unit into Curios/Core, resolves its names on the way, and holds what that walk needs. Each stage has one verb and no other stage uses it: lower, elaborate, certify, erase, explicate, emit.

## Settled

- **The names**: `curios-module` becomes `curios-lower`, and `Definitions` becomes `Declarations`. `Definition` stays the name of one `let`. "A module's items" becomes "a unit's declarations". `module` keeps the language's sense, what `mod` declares, and the freed name is given to nothing.
- **The verbs**: `curios-emit` emits WebAssembly and `curios-cps` calls it the emitter. The step of `curios-emit` that makes the machine graph (`machine.rs`) builds it, and writes nothing yet. `curios-erase` erases. `frames.rs` rewrites. A rule that binds every stage says "a stage".
- **`Lift` and `Lower` stay at the host boundary.** They are the Component Model's own pair, and name no stage.
- **Resolution, the audit of what is exposed, the unused-declaration lint and what a place in a file names stay**: they run with the lowering, or read what it recorded and keeps to itself. The last (`mention.rs`) would need eight doors opened for 386 lines.
- **The type of the registry stays where it is.** `SyntaxRegistry` stands in `curios-common`, 794 lines the certifier links and never reads, and [the certifier's closure](soundness/100-the-certifiers-closure-holds-what-a-judgment-reads.md) decides what leaves there.

## Open

- **What `lower_from_anf` is called.** It spans four stages and ends in the emitted module. Recommended: `emit_from_anf`.
- **Whether stage 5 is worth its price.** It asks a public view of how names resolve, four questions wide, for one reader, and spares the lowering its dependency on the documentation. Recommended, as the weakest gain of the five.

## Stages

1. **The names the compiler knows go to `curios-surface`**, as they are. Check: `curios-surface` no longer depends on the crate in its tests, and `curios-package` takes its two words from there.
2. **Finding and reading files go to `curios-surface`**, which reads a file into its tree. What can go wrong there is an error of its own, which the lowering's holds. Check: neither `curios-package` nor `curios-js` depends on the lowering, and every report of a file not found or not read says what it said.
3. **The crate and the verbs.** Check: by a search over the tree, no line uses "lower" of another stage, the host boundary aside; every link of the documents leads somewhere; the whole suite passes, with no expected output changed but where it names the crate.
4. **`Definitions` becomes `Declarations`.** Check: the same, and every stored byte is as before.
5. **The documentation's record goes to `curios-unit`**, if it is taken: it is made of the three parts of a unit. Check: the pages of the standard library are as before, to the byte.

## What it costs

Stage 3 moves some 55 files, and changes the name in some 210 Rust files, 32 documents and 16 others; stage 4 changes 99 files. Each is mechanical, and each meets every branch open at the time. No stage changes what a program means or what is stored, but for the names in a report that tell a stage.

## Verification and retirement

After each stage: format, lints, the documentation build and its links, and the tests of every crate it touched; after stage 3, the whole suite once. When the last has landed, `curios-lower/README.md` states what the crate holds and what it does not, and this file goes.
