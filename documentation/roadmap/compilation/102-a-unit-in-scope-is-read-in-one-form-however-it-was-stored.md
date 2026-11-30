# A unit in scope is read in one form however it was stored

[A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md) holds that what a declaration compiles to follows what it reads and not how that was come by. What it reads of another declaration is one form now, its own unit's and a scope's consed in one table of the compile (`Established::published`), so a unit is stored alike however one in its scope was come by. What is left is a filter over the difference in form that is gone, and the decisions to restate. Its next step is its delivery.

## What is wrong today

- A declaration files the places of its own text alone (`checked_proof_positions`, `curios-elab/src/totality.rs`), since a term of a unit in scope carried that unit's position where the unit was in hand. No term read of another declaration carries a position, so the filter keeps out nothing, and an item's search for the text it is written in (`Item::text`) serves it alone.

## Known

- The fixed prelude is one form: each root is consed whole in one table, imaged as one run, and restored through one pool (`curios-prelude-build/src/compile.rs`, `curios-prelude/src/restore.rs`).
- Consing adopts a node whose children are canonical already as itself (`Term::consed`), so the table a unit's own declarations are published through may hold a node of a unit in scope where a neighbour was elaborated in this compile, and never where the neighbour was kept from a restored baseline. No program is known that shows it: two shapes, each recompiled over a baseline in hand and over one restored, after one `/dep` in hand and one restored, are stored alike.
- Every term a declaration reads of its scope as it elaborates is read through `Established`.
- Prototyped with every unit in scope so read and the places filed with nothing filtering them, the suites of `curios-elab`, `curios-pipeline` and `curios-verdict` pass, the filter's own test among them, and the images of `/sys` and `/std` are the bytes they were.
- Prototyped at `50424350c`, the declarations a compile reads of its scope consed, as each is first read, in the table its own are published through: with every unit in scope so read, and with every one but the compiler's own, both programs that showed the difference are stored alike however their scope was come by.
- What the prototype costs over the fixed prelude, each reading the median of rounds turned among the modes in one process, against the tree as it stands. With the compiler's own units read where they stand it conses what the tree does and no more, so its readings are the spread of the instrument: a median of nought, within 1.7 % either way but for the smallest compiles. With every unit consed, the whole compile of the declarations of 25 programs takes 1.7 % more at the median (0.5 % less to 2.7 % more, 0.85 ms at the median); over a baseline, a declaration added that reads next to nothing costs nothing to be told from that spread, and `execute` elaborated again takes 2.2 % more at the median (0.8 % less to 2.8 % more, 0.95 ms at the median, 22 programs). One program's readings over a baseline, `walk_mirror_baseline`'s, were disturbed, the mode that does the tree's own work reading 13 % above it, and are left out.

## Decided

What a declaration reads of another is consed in one table of the compile, whichever unit declares the other: a declaration of its own unit as it is published, and one of a unit in scope as it is first read, the compiler's own among them. Each structure as it is spelled is then one node wherever a declaration reads it, under no position, and no read hands out a node that is not the table's.

- **Rejected: a table for each unit.** A unit is then one form, and how its nodes stand to the compile's own table still follows what that table adopted. Carried from a baseline to each version of a unit, such a table keeps every node an edit has dropped for as long as the session lives; made anew for each version, it is another table a compile reads beside its own.
- **Rejected: each stored item restored alone**, sharing nothing with another: a reader holds again for each item what several spell, no shortcut is taken across two of them, and a unit in hand is still read as its elaboration gave it.
- **Rejected: the compiler's own units read where they stand.** They are one form already, and no read of them is recorded, so both programs that showed the difference are stored alike without consing them. But whether a node of the compile's table is the library's own allocation would still follow how a neighbour was come by, and the rule would hold of all but the units every program reads most.
- **Rejected: the shortcuts made blind to sharing, a site at a time**, as [A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md) rejects it for a unit's own declarations.
- **Rejected: a unit handed on as it would be restored**, as Agda and GHC do: what a cabinet restores follows its runs, and storing a unit to read it again is a walk of the whole unit for the few declarations a compile reads.

## What peers do

- [Agda](https://github.com/agda/agda/blob/v2.7.0/src/full/Agda/Interaction/Imports.hs)'s `writeInterface` hands back the interface it decodes from the bytes it has just encoded, and [GHC](https://gitlab.haskell.org/ghc/ghc/-/blob/ghc-9.8.1-release/compiler/GHC/Driver/Main.hs) makes a module's details again from its interface under `--make` (Note [ModDetails and --make mode], for memory): adopted is that a unit is read in one form however it was come by; avoided is storing it to get there.
- [rustc](https://github.com/rust-lang/rust/blob/1.85.0/compiler/rustc_middle/src/ty/codec.rs) interns each type it decodes in the session's interner (`mk_ty_from_kind`), whichever crate's metadata it is read from: adopted, for what a declaration reads and not for every node a judgment builds.
- [Lean](https://github.com/leanprover/lean4/blob/v4.19.0/src/Init/Util.lean) takes a pointer shortcut through `withPtrEq`, which asks for a proof that equal values take the shortcut's answer: each site is proven blind, which Rust has no way to hold.
- [Rocq](https://github.com/rocq-prover/rocq/blob/V9.0.0/kernel/safe_typing.ml) hash-conses a constant as it is added (`add_constant_aux`), and `import` links a loaded library as it was stored: the two forms this specification removes.

## Stages

6. **The filter over places is gone.** `checked_proof_positions` files the place of every term that carries a position, no term read of another declaration carrying one, and what only the filter reads goes with it: an item's search for the text it is written in (`Item::text`), and the test that holds that search. Check: `a_declaration_files_the_places_of_its_own_text_alone` holds with nothing filtering, and fails with a scope read where it stands.

After stage 6 the images of `/sys` and `/std` are compared with the ones before the work: reading a scope through the table left them as they were. A record a unit stores of its elaboration, what its declarations asked and the places they settled, may change where the unit was compiled after one that is not the compiler's own; a verdict, an elaborated module, an erased form and an executable may not.

## Verification and retirement

Every stage's check, and the suites of the crates each touches. The specification is retired with the declaration decision's rule stated of every unit, [A compile costs what it reads](../../design/compilation/a-compile-costs-what-it-reads.md)'s sentence on a scope read where it stands restated for elaboration, which conses what its declarations read and nothing else, `curios-unit`'s README with the rule beside its own, and the module documentation of `established.rs` and `in_scope.rs`.
