# A module's path and a declaration's name are two types

**A bug, and the wart that causes it, on the path of every stage from the lowering to the reports.** A module and a declaration are two namespaces living beside each other, and the compiler writes a name of either as one type, `Qualifier` (`curios-common/src/qualifier.rs`). So a declaration is taken for the module of the same path wherever the code does not stop to ask which one it holds, and nothing refuses the mistake. With a type for each, the comparison that makes it does not compile.

**Its next step is a delivery**, stage 1. It waits on nothing.

## What is wrong today

Run on 2026-12-29 with the compiler of `91662cf1db`. Each program is answered rightly once the name in question is changed.

- **A program's own type is reported as the compiler's.** Where a program declares `struct sys`, a mismatch reads "inferred: `/sys`" and adds that the term "is shown in the compiler's form, not a program's". A `struct syt` reads `syt`. Reports leave out every path under the root `/sys`, and the program's type stands at that very path (`curios-surface/src/spell.rs`).
- **A program's own function is reported unfolded.** A call `sys(m)` of the program's `def sys` is written `m + 1`, where a call of `def syt` is written `syt(m)`. The report asks whether the first segment of the function's path is `sys` (`curios-elab/src/report.rs`).
- **An editor paints a program's own name as the library's.** `wonder --classes` marks a program's `def std` as `default-library`, and a `def stt` as a declaration alone (`curios-wonder/src/classes.rs`).
- **A question about a program's own function is answered with its library.** In a package `shape` whose program declares `def shape`, `wonder --name /shape` lists the library and says nothing of the function, where `def shapf` is answered with its head. The unit asked is the one mounted at the path's first segment, which here is the function's own name (`undeclared_among`, `curios-wonder/src/named.rs`).

## Why it comes back

- **Two rules need to know whose a declaration is**: who may declare a witness for a type, and who may see a name. Both ask the module the declaration stands in. The declaration's own path does not say: a program's `struct sys` stands at the path of the root `/sys`, and is none of it.
- **The type does not carry that module.** `Global::Authored` holds one `Qualifier`, and the module is found by dropping its last segment. That departs from [A name is an identity, not a record](../../../curios-core/README.md#a-name-is-an-identity-not-a-record): a fact known where a name was built is carried as a value, never recovered by taking the name apart.
- **Dropping the last segment has three meanings**, and `without_last()` is written for each: the module that declares a declaration, the parent of a module, and the family of a constructor or the concept of a method, which is itself a declaration.
- **The sites that are right are right by hand.** Three places in `spell.rs` and one in `audit.rs` ask whether a path lies within a module "and is not it". Nothing holds the next site to the habit.
- **An owner is worked out where it was in hand.** Resolution learns that a name is a method by finding its concept, answers the method alone, and the lowering cuts the concept back out of it. The derivations cut the type `Ordering` out of the name of its constructor `lt`.

## Settled

- **`Qualifier` is a scope's path, or a path somebody wrote.** A scope is a module, or the namespace a family or a concept opens for its constructors or methods. A written path, in a program, a flag or a filter, may name a module, a declaration or both, and stays a `Qualifier` until it is resolved.

- **`Authored` is a declaration's name**, beside it in `qualifier.rs`, over the same interned path. `Global::Authored` holds one, and so do a witness's concept and the lineage of compiled code.

- **They meet in named functions alone:**

  | | |
  | --- | --- |
  | `Qualifier::declaring(label)` | the declaration a scope holds under a label |
  | `Authored::scope()`, `Authored::label()` | the scope it stands in, and its own name there |
  | `Authored::opens()` | the scope a family or a concept opens |
  | `Authored::member(label)` | its constructor or its method |
  | `Authored::owner()` | the declaration it would be a member of |
  | `Authored::below(module)` | the labels that lead down to it from a module, where it stands below one |
  | `Authored::shown_at(module, path)` | the name an export of that module at another path shows it as |
  | `Authored::read(path)` | a path somebody wrote, taken for a declaration's: none for the root |

- **Whether a declaration lies in a module is not a question `Authored` answers.** It has no `is_within`. A site asks `name.scope().is_within(module)`, which says what it means.

- **An owner is carried where it was known, and checked where it is worked out.** A path does not say whether the scope above it is a module or a family, so `owner()` answers a candidate. A name resolved to a method holds its concept beside it, `Ordering` has a slot of its own in the registry, and whoever has a name alone asks the family's entry whether it has that constructor, in one function.

- **The lowering reads its two namespaces by one set of functions.** A label leads to a module or to a binding, and one trait says how each is held. The nine functions told which by a `bool` stay nine, and the type of the answer says which it was.

- **What `--name` asks is a type of its own**: a written path or a witness. The root, which `/` names, is a path that names no declaration.

- **A family's scope stays a `Qualifier`.** Paths walk through it, `pub use Option/*` reads it, and it has an audience, as a module does. The lowering tells the two apart where it matters (`Reached`). A third type would tell them apart everywhere, and no site is known to be wrong for want of it.

- **Nothing is added at run time.** Each is still one pointer, copied and compared as today, and `scope()` costs what `without_last()` does.

- **The certifier gains one type and no rule.** Its own crate names a declaration's path in one place, a pattern that ignores it.

**Not taken:**

- **A declaration as two fields, a module and a label.** It rules out the same mistakes. But the derived order would then compare the module first and the label after, where today's order, which every sorted table and report rests on, compares segments. It would have to be written by hand.
- **Two functions in place of each that takes a `bool`.** The two bodies are one rule, and would be kept in step by hand.
- **`Mount::owning` alone taking a module's type.** It guards the two rules that are already right, and none of the four answers above.
- **The module the lowering recorded, looked up by name** (`Context::island_of`). It answers rightly where it is asked, and stops nobody from comparing the path instead.
- **An owner stamped on each declaration**, refused by [A mount is a prefix, not an identity beside it](../../../curios-common/README.md#a-mount-is-a-prefix-not-an-identity-beside-it). That stands: `Authored` holds a scope's path, which means the same in every compilation, and the table of mounts still says whose the scope is.

## What peers do

None of these five works out a declaration's owner from its spelling.

- **Agda is the same case.** A [`QName`](https://github.com/agda/agda/blob/153f16c7496d2ea88f27288d1cb63a9c88b31ac3/src/full/Agda/Syntax/Abstract/Name.hs#L80) is a module's name and a name, and [`ModuleName`](https://github.com/agda/agda/blob/153f16c7496d2ea88f27288d1cb63a9c88b31ac3/src/full/Agda/Syntax/Abstract/Name.hs#L106) is a type of its own. A data type's constructors stand in a module named by the type, reached by a named function, [`qnameToMName`](https://github.com/agda/agda/blob/153f16c7496d2ea88f27288d1cb63a9c88b31ac3/src/full/Agda/Syntax/Abstract/Name.hs#L378), as `opens()` is here. Its [`isInModule`](https://github.com/agda/agda/blob/153f16c7496d2ea88f27288d1cb63a9c88b31ac3/src/full/Agda/Syntax/Abstract/Name.hs#L411) still compares a name's whole path with a module's, the question `Authored` leaves out.
- **rustc added the module's type later**, [`ModId`](https://github.com/rust-lang/rust/blob/543beefebe9b92570125380e9bdbdd8b0cf55ad1/compiler/rustc_span/src/def_id.rs#L486), over the [`DefId`](https://github.com/rust-lang/rust/blob/543beefebe9b92570125380e9bdbdd8b0cf55ad1/compiler/rustc_span/src/def_id.rs#L244) it already had, which stores its crate.
- **Rocq** makes a [`KerName`](https://github.com/rocq-prover/rocq/blob/3e800caf0b3145ea62d022de123cf5a8ecde45dc/kernel/names.mli#L251) of a `ModPath`, a type of its own, and a label. **GHC**'s external [`Name`](https://github.com/ghc/ghc/blob/bcf08323fb46596af631cf70b7bf3af6ee470c56/compiler/GHC/Types/Name.hs#L261) holds its `Module`.
- **Lean has one `Name` for both**, and [looks the module up](https://github.com/leanprover/lean4/blob/c9214f51d67055fb07d1501b37826e56ea5a5aea/src/Lean/Environment.lean#L321) in a table of its environment.

## Stages

1. **An owner is carried or checked.** On today's types: a method's name holds its concept, `Ordering` has its slot, "the family this is a constructor of" is one function, and what `wonder` says of a declaration holds its name. Check: every program under `programs/` compiles to the same bytes, every page of the library is the same and every name of it is answered alike.
2. **The type, in every crate.** `Authored` and its functions. `Global`, a witness's concept, the lineage of compiled code and the lowering's tables hold one, `Mount::declaring` goes, and what `--name` asks takes its own type. The four sites above keep asking a declaration's own path, written out as `opens()`, so that nothing answers otherwise yet. Check: stage 1's, the tests pass, changed only in how they write a name, and every call of `owner()` checks its answer against a declaration.
3. **What asks where a declaration stands.** Each of the four asks its scope, and a page's record of a witness, which holds its module's path where every other holds its own name, holds none. Check: a test for each of the four, with a name one letter away beside it, seen to fail before the change, and no other answer moves.

The bytes a unit is stored as may change at each stage. No verdict changes at any, and neither does an executable.

## Verification and retirement

Each stage runs its own tests by name. The tests of every crate the work touched, and `curios-prelude`'s, run once before it lands. Once stage 3 is in place, `curios-core`'s decision on names and `curios-common`'s on mounts say that a scope and a declaration are two types, with the shapes above that were not taken, and this file goes.
