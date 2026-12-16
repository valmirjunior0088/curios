# A crate that seals a dependency speaks its own language

**A wart on a critical path.** Every judgment the checkers record and every type a unit stores goes through `curios-tracing` or `curios-archive`. Each exists so that one crate alone depends on `tracing` and on `rkyv`, and the manifests hold that: each dependency stands in its sealing crate's alone. What the workspace writes does not: whoever instruments a judgment writes `tracing`'s field syntax and names its types through the wrapper, and whoever declares a stored type writes `rkyv`'s clauses inside the wrapper's attribute. A reader of either learns the dependency and the wrapper for one job, a field misspelt in a record is one no recorder writes and nothing refuses, and replacing either dependency is a change of every site and not of one crate.

**Its next step is a delivery, stage 1.** `curios-tracing` is in the certifier's closure, which [The certifier's closure holds what a judgment reads](soundness/100-the-certifiers-closure-holds-what-a-judgment-reads.md) reads whole: stage 1 adds to it the site, the judgment's value and the recorder's trait, and restates that specification's row and reading of the crate.

## What is wrong today

- **What instruments writes `tracing`'s own language.** `curios-tracing/src/lib.rs` ends in `pub use tracing;`, the path its macros expand through, and four production files of the checkers name `tracing`'s types by that path: `Empty` in `curios-analysis/src/conversion.rs` and `curios-cert/src/certifier/infer.rs`, `Span` and `EnteredSpan` beside it in `curios-elab/src/convert.rs` and `curios-elab/src/context/hearing.rs`. The sites that name none still write its forms: `group = %row`, `{ FLOW_IN } = flow`, `"type" = Empty`, `judged!(…).entered()`, then `record(OUTCOME, …)`. `curios-profile`'s recorder implements `tracing`'s `Subscriber`, and `curios-native/src/engine/tests.rs` a second one, to ask which recorder a thread hears. The macros expand to `tracing`'s, which write a callsite in the crate that calls them and so need a path to it there.
- **A stored type names one of `rkyv`'s adapters.** `About::Path` is archived `with(curios_archive::rkyv::with::AsString)` (`curios-common/src/span.rs`), the one place outside `curios-archive` and its derive that writes `rkyv`'s name, and the crate's rustdoc and README offer the path for it, where `Proxy` and `Via` exist so that a type's owner names no mechanism of `rkyv`'s.
- **A stored type is declared in `rkyv`'s clauses.** What `curios-archive-derive` does not read it forwards "verbatim into rkyv's own clause" (`curios-archive`'s rustdoc), and a field reaching its own type is marked `archived_omit_bounds`, for what `rkyv`'s derive must be told and not for what is true of the field. The workspace asks two things by them: that an archived form compares, orders and hashes as the value does, spelled `derive(PartialEq, Eq, PartialOrd, Ord, Hash)` at nineteen types and shorter at two, each an identity a stored table is keyed by; and that a type reaches itself, `recursive` with the marker.

## How peers answer it

- **Serde** names the one case a wrapper cannot seal: a derive writes its impls in the crate that declares the type, over a path to the library that has to resolve there, so a crate that offers the derive under its own name hands the path over ([`#[serde(crate = "…")]`](https://serde.rs/container-attrs.html#crate)). `rkyv`'s derive is the same, `rkyv(crate = …)`, which is why one re-export stays here.
- **`tracing-core`** publishes what a callsite is made of, `Metadata::new`, `FieldSet::new` and `DefaultCallsite::new`, apart from the macros that usually write one: a crate may state a site in a type of its own and register it through them.
- **To adopt:** the dependency's name reaches a caller's crate only where an expansion has to resolve it there, hidden from the documentation and said to be the expansion's; everything a caller writes is the sealing crate's.

## The design

- **The rule.** A crate that seals a dependency offers what its callers do with it, in words of its own, so that none of them reads the dependency beside the wrapper. A name of the dependency's is passed on only where an expansion must resolve it in the caller's crate.
- **`curios-tracing` owns what a site and a recorder say.** `profile!`, `sample!` and `judged!` expand to a static site of this crate's own type, made of the constructors `tracing-core` publishes, and to calls of its functions. A judgment is a value with a method for each thing the checkers record of one: its outcome, the type it found, the flow in and the flows out, so a field is a method that exists or does not compile. A recorder is a trait of this crate's, which `curios-profile` implements. The re-export goes, with its exception in `.claude/rules/rust.md`, in [Visibility is decided at each hop](../design/visibility-is-decided-at-each-hop.md) and in [A dependency is stated once and taken where it is needed](../design/a-dependency-is-stated-once-and-taken-where-it-is-needed.md).
- **`curios-archive` offers the adapter**, a path archived as its text. Its re-export of `rkyv` stays for the derive's expansion and nothing else, hidden from the crate's documentation and said to be the expansion's.
- **The `archived` attribute takes a word for each thing the workspace asks**, and anything else is refused where it is written, the forwarding gone. The attribute's own re-export, `pub use curios_archive_derive::archived;`, is no part of this: a procedural macro is a crate of its own, and the name is the sealing crate's API.

## Decided

- **The attribute's words** (decided by the user on 2026-12-15). `archived(key)` for a type a stored table is keyed by, standing for the whole list of comparisons, the two types that ask less of it taking it whole; and `archived_recursive` on the field that reaches the type, from which the type's bounds follow with no word on the type, but for `recursive(T::Place)`, which names a type no field's marker can.

## Stage 1: what instruments is `curios-tracing`'s

The sites, the judgment's value and the recorder's trait, and every caller moved to them; the re-export and its three stated exceptions go.

**Check.** No file outside `curios-tracing` names `tracing`. A site no recorder listens to costs the relaxed load it costs today and evaluates no field. The streams `--profile` and `--judgments` write hold the slices and the arguments they held. The suites of `curios-profile`, `curios-native`, `curios-analysis`, `curios-cert` and `curios-elab`, and `curios-tracing`'s README and rustdoc restated.

## Stage 2: a stored type names nothing of `rkyv`'s

The adapter, and the attribute's words.

**Check.** No file outside `curios-archive` and `curios-archive-derive` writes `curios_archive::rkyv`, and no `rkyv` clause stands at any `archived` type. The images of `/sys` and `/std` are the same bytes, and the archived form of a report is unchanged. `curios-archive-derive`'s README and the rustdoc of both crates are restated.

## Retirement

The rule is stated in [A dependency is stated once and taken where it is needed](../design/a-dependency-is-stated-once-and-taken-where-it-is-needed.md), and [Visibility is decided at each hop](../design/visibility-is-decided-at-each-hop.md) and `.claude/rules/rust.md` lose the exception for a sealing crate's re-export but the one an expansion needs; then this file is deleted.
