# A package chooses the conventions it is held to

A package has no way to ask that its public names be documented, or that what it exports use no wide tuple. A `[lint]` table in the manifest turns such a lint on; the first is `undocumented-pub`, and `/std` turns it on.

**Its next step is a delivery**, stage 1. It waits on nothing.

## What is missing today

- **Every lint reports a fact of the program, and there is no place for one that states a convention.** The nine of [A lint is an exact finding read off the compilation](../../design/tooling/a-lint-is-an-exact-finding-read-off-the-compilation.md) are right for every package: an import nothing reads has no use to anyone. That a public name owes its reader a sentence, or that three values owe theirs a name, is a choice, and one a package may rightly decline.
- **A public name without a `---` block is told nowhere.** `curios document` lists it with its signature alone, and `curios check` says nothing.
- **`/std` keeps that convention by care alone.** Read on 2026-12-27, all 1,709 modules and declarations its pages show have their block, and so have their public fields, cases and methods. Nothing refuses the first that has none.

## Settled

- **`[lint]` holds conventions alone**, each off unless the table says `true`:

  ```toml
  [lint]
  undocumented-pub = true
  ```

- **The nine stay always on.** One of them named in the table is refused where it is written, saying so, as is a name that is no lint's.

- **A setting is `true` or `false`.** No severity, since a lint already has one outcome, `check`'s exit code; no group and no preset; no exception for a file, a line or a name.

- **The table is inherited as `[format]` is**: an umbrella's is every member's, and a member that writes its own is refused naming its umbrella. It says nothing of a dependency.

- **`undocumented-pub` tells a name a consumer can reach that has no prose**: a module, a declaration, and a field, case or method of a public representation. A block of empty lines is none.

- **It follows visibility, not the word `pub`.** A private link anywhere in the chain ends it: a `pub` name beneath a private module is seen by that module's own tree alone, and is not told. A `pub use` that exposes such a name to consumers makes it reachable, and it is told once, where it is declared. This is the export view the lowering resolves and `curios document` shows, asked and not worked out a second time.

- **Neither a `satisfy` nor another package's name is told.** A `satisfy` has no name to look up, and 433 of `/std`'s 519 have no block; a name re-exported from a dependency is documented where it is declared.

- **`check` decides it, and no stored build holds it**, as it decides `unused-dependency`, so changing the table compiles nothing again.

## Open

- **The place it points at.** The record the pages are made of (`curios-document/src/record.rs`) holds each name's prose and not where the name is written. Recommended: `check` reads the public interface where `document_unit` does (`curios-module/src/into_core.rs`), which has the text in hand.
- **Whether the editor shows it.** `unused-dependency` is `check`'s alone. Recommended: the same, until somebody asks.
- **The name `wide-tuple`.**

## What peers do

- **Off by default** is what all do of missing documentation: Rust, ["because it can be noisy, and not all projects may want to enforce everything to be documented"](https://doc.rust-lang.org/rustc/lints/listing/allowed-by-default.html), [Lean](https://github.com/leanprover/lean4/blob/master/src/Lean/Linter/MissingDocs.lean) and [SwiftLint](https://github.com/realm/SwiftLint/blob/main/Source/SwiftLintBuiltInRules/Rules/Lint/MissingDocsRule.swift). An empty comment [counts as none](https://github.com/jfmengels/elm-review-documentation/blob/main/src/Docs/NoMissing.elm) for elm-review.
- **What their tables grew is what this one leaves out.** TSLint's [`latest` preset](https://github.com/palantir/tslint/blob/master/docs/usage/configuration/index.md) "may introduce breaking changes across minor releases". Cargo's groups of lints [needed a priority](https://github.com/rust-lang/rfcs/blob/master/text/3389-manifest-lint.md) to say which of two settings wins. ESLint's `warn` [does not affect the exit code](https://github.com/eslint/eslint/blob/main/docs/src/use/configure/rules.md), and turning a rule on over old code took [a file of what to ignore](https://github.com/eslint/eslint/blob/main/docs/src/use/suppressions.md).
- **Deno asks it of the documentation command**, [`deno doc --lint`](https://docs.deno.com/runtime/reference/cli/doc/). Not taken: `check` is the one command that checks.

## Stages

1. **The table and `undocumented-pub`.** Check: with the setting on, a library with a public function, a module, a field, a case and a method of no block is told five times, each at its place; with a block on each, never; with the setting off, never; a private name and a `satisfy`, never. A `pub` function in a private module, itself under a public one, is not told, nor one in a public module under a private one; the first exposed by a `pub use` is told, once and at its declaration. `unused-import = false`, an unknown name and a member's own table are each refused at their line.
2. **`/std` turns it on**, by the table in `curios-prelude-build/std/curios.toml`. The tests that hold the library lint clean (`curios-prelude/src/tests.rs`, `curios-prelude/tests/std.rs`) read lints that builds store, so they hold it to its manifest's table as well. Check: the library is told nothing, and a block taken out of a copy of it is told.
3. **`wide-tuple`**, off by default: a signature a package exports, a `foreign`'s apart, that writes a tuple of three members or more. Every type written, or every value, would tell what is right as it stands, a table of a test's data or three values matched column by column. Being a choice, it does not pull against [One witness covers every tuple](../surface/200-one-witness-covers-every-tuple.md). Check: an exported answer of three members is told; one of two, a private one of three, a `satisfy`'s and a `foreign`'s are not. `/std` turns it on in the same commit, since each answer it exports that wide has a name ([its rule](../../../curios-prelude-build/README.md#std-is-laid-out-by-purity-subject-and-kind)).

## Verification and retirement

After each stage, `curios-package`'s and `curios-wonder`'s tests, and `check` over `/std` and `programs/`. Stage 1 restates the decision on lints, whose "nothing to configure" becomes true of the nine alone, with its reason, and keeps its rejections of levels, suppression files and comments. The table's page goes to `documentation/usage.md`, beside `[format]`. Once stage 3 lands, this file goes.
