# A module's path and a declaration's name are two types

**A bug, and the wart that causes it, on the path of every stage from the lowering to the reports.** A module and a declaration are two namespaces living beside each other, and the compiler writes a name of either as one type, `Qualifier` (`curios-common/src/qualifier.rs`). So a declaration is taken for the module of the same path wherever the code does not stop to ask which one it holds, and nothing refuses the mistake. With a type for each, the comparison that makes it does not compile.

**Its next step is a delivery**, stage 1. It waits on nothing.

## What is wrong today

Run on 2026-12-29 with the compiler of `93da90faca`. Each program is answered rightly once the name in question is changed. Three more answers of the kind were mended on 2026-12-29, each at its own site: a program's `struct sys` refused as private, its `struct std` refused a witness, and a module that hands on the declaration of its own name told as unused.

- **A program's own type is reported as the compiler's.** Where a program declares `struct sys`, a mismatch reads "inferred: `/sys`" and adds that the term "is shown in the compiler's form, not a program's". A `struct syt` reads `syt`. Reports leave out every path under the root `/sys`, and the program's type stands at that very path (`curios-surface/src/spell.rs`).
- **A program's own function is reported unfolded.** A call `sys(n2)` of the program's `def sys` is written `n2 + 1`, where a call of `def syt` is written `syt(n2)`.
- **An editor paints a program's own name as the library's.** `wonder --classes` marks a program's `def std` as `default-library`, and a `def stt` as a declaration alone (`curios-wonder/src/classes.rs`).

## Why it comes back

- **Two rules need to know whose a declaration is**: who may declare a witness for a type, and who may see a name. Both ask the module the declaration stands in. The declaration's own path does not say: a program's `struct sys` stands at the path of the root `/sys`, and is none of it.
- **The type does not carry that module.** `Global::Authored` holds one `Qualifier`, and the module is found by dropping its last segment. That departs from [A name is an identity, not a record](../../../curios-core/README.md#a-name-is-an-identity-not-a-record): a fact known where a name was built is carried as a value, never recovered by taking the name apart.
- **Dropping the last segment has three meanings**, and `without_last()` is written for each: the module that declares a declaration, the parent of a module, and the family of a constructor or the concept of a method, which is itself a declaration.
- **The sites that are right are right by hand.** The two rules above read the module through `Mount::declaring` and `AudienceScope`, and the lint on unused modules drops the last segment itself (`hands_on`, `curios-lower/src/into_core/reachability.rs`). Three places in `spell.rs` and one in `audit.rs` ask whether a path lies within a module "and is not it". Nothing holds the next site to either habit.

Outside the tests, `Qualifier` is written some 870 times, `Global::Authored` is built or matched in 240 places, and `without_last()` stands in 53.

## Settled

- **`Qualifier` is a scope's path**: a module's, or the namespace a family or a concept opens for its constructors or methods.

- **`Authored` is a declaration's name**, beside it in `qualifier.rs`, over the same interned path. `Global::Authored` holds one, and so does a witness's concept.

- **They meet in named functions alone:**

  | | |
  | --- | --- |
  | `Qualifier::declaring(label)` | the declaration a scope holds under a label |
  | `Authored::scope()`, `Authored::label()` | the scope it stands in, and its own name there |
  | `Authored::opens()` | the scope a family or a concept opens |
  | `Authored::owner()` | the family of a constructor, or the concept of a method |
  | `Authored::read(path)` | a path somebody wrote, taken for a declaration's: none for the root |

- **Whether a declaration lies in a module is not a question `Authored` answers.** It has no `is_within`. A site asks `name.scope().is_within(module)`, which says what it means.

- **A family's scope stays a `Qualifier`.** Paths walk through it, `pub use Option/*` reads it, and it has an audience, as a module does. The lowering tells the two apart where it matters (`Reached`). A third type would tell them apart everywhere, and no site is known to be wrong for want of it.

- **Nothing is added at run time.** Each is still one pointer, copied and compared as today, and `scope()` costs what `without_last()` does.

- **The certifier gains one type and no rule.** Its own crate names a declaration's path in one place, a pattern that ignores it.

**Not taken:**

- **A declaration as two fields, a module and a label.** It rules out the same mistakes. But the derived order would then compare the module first and the label after, where today's order, which every sorted table and report rests on, compares segments. It would have to be written by hand.
- **`Mount::owning` alone taking a module's type.** It guards the two rules that are already right, and none of the three answers above.
- **The module the lowering recorded, looked up by name** (`Context::island_of`). It answers rightly where it is asked, and stops nobody from comparing the path instead.
- **An owner stamped on each declaration**, refused by [A mount is a prefix, not an identity beside it](../../../curios-common/README.md#a-mount-is-a-prefix-not-an-identity-beside-it). That stands: `Authored` holds a scope's path, which means the same in every compilation, and the table of mounts still says whose the scope is.

## Open

- **The name `Authored`.** Recommended: it is already the word for these names, in `Global::Authored`. Against it, `DefinitionKind::Authored` means a definition that is neither a witness's nor a test's, and a test's name is an `Authored` here. Taken by other senses: `Name`, `Named`, `Declared`, `Module`, `Scope`, `Place`, `Namespace`.

## What peers do

None of these five works out a declaration's owner from its spelling.

- **Agda is the same case.** A [`QName`](https://github.com/agda/agda/blob/153f16c7496d2ea88f27288d1cb63a9c88b31ac3/src/full/Agda/Syntax/Abstract/Name.hs#L80) is a module's name and a name, and [`ModuleName`](https://github.com/agda/agda/blob/153f16c7496d2ea88f27288d1cb63a9c88b31ac3/src/full/Agda/Syntax/Abstract/Name.hs#L106) is a type of its own. A data type's constructors stand in a module named by the type, reached by a named function, [`qnameToMName`](https://github.com/agda/agda/blob/153f16c7496d2ea88f27288d1cb63a9c88b31ac3/src/full/Agda/Syntax/Abstract/Name.hs#L378), as `opens()` is here.
- **rustc added the module's type later**, [`ModId`](https://github.com/rust-lang/rust/blob/543beefebe9b92570125380e9bdbdd8b0cf55ad1/compiler/rustc_span/src/def_id.rs#L486), over the [`DefId`](https://github.com/rust-lang/rust/blob/543beefebe9b92570125380e9bdbdd8b0cf55ad1/compiler/rustc_span/src/def_id.rs#L244) it already had, which stores its crate.
- **Rocq** makes a [`KerName`](https://github.com/rocq-prover/rocq/blob/3e800caf0b3145ea62d022de123cf5a8ecde45dc/kernel/names.mli#L251) of a `ModPath`, a type of its own, and a label. **GHC**'s external [`Name`](https://github.com/ghc/ghc/blob/bcf08323fb46596af631cf70b7bf3af6ee470c56/compiler/GHC/Types/Name.hs#L261) holds its `Module`.
- **Lean has one `Name` for both**, and [looks the module up](https://github.com/leanprover/lean4/blob/c9214f51d67055fb07d1501b37826e56ea5a5aea/src/Lean/Environment.lean#L321) in a table of its environment.

## Stages

1. **`Authored`, held by `Global` and by a witness's concept.** The functions above, and every site that builds a constructor's or a method's name, or goes back from one to its owner, through them. `Mount::declaring` goes, since `Mount::owning` takes only a scope. Check: every answer is as it was. The programs under `programs/` compile to the same bytes before and after, `/std`'s own tests pass, and no `without_last()` is left on a declaration's name in the crates it reaches. A line that asks a declaration's name `is_within` a module is refused by `rustc`.
2. **The lowering's tables.** What a module exports, who may see it and what an import brings are each of a scope or of a declaration, by type. Nine functions and two records of `curios-lower` say which by a `bool`: where it decides what the answer's path is, the function parts in two. Check: the tests on visibility, imports and unused declarations pass unchanged.
3. **What people read.** The reports, the documentation's pages, `wonder` and the editor's colours. The four guards written by hand go. Check: `sys` reads in a report as `syt` does, as a type and as a function, and `def std` is painted as `def stt` is, each a test beside its other name.

The bytes a unit is stored as may change at stages 1 and 2. No verdict changes at any stage, and neither does an executable.

## Verification and retirement

After each stage, the tests of every crate it touched, and `curios-prelude`'s. Once stage 3 lands, `curios-core`'s decision on names and `curios-common`'s on mounts say that a scope and a declaration are two types, with the shapes above that were not taken, and this file goes.
