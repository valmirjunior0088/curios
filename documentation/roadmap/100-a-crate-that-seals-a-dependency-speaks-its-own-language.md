# A crate that seals a dependency speaks its own language

**Restated on 2026-12-20, as its delivery begins.** A judgment carries nine fields, not four; a site's values are made by the one constructor `tracing-core` hides from its documentation, which the design names and argues; a value shown by its `Display` reaches the recorder unformatted, as it does today; and a flow is heard as the number it was written as.

**A wart on a critical path.** Every judgment the checkers record and every type a unit stores goes through `curios-tracing` or `curios-archive`. Each exists so that one crate alone depends on `tracing` and on `rkyv`, and the manifests hold that: each dependency stands in its sealing crate's alone. What the workspace writes does not: whoever instruments a judgment writes `tracing`'s field syntax and names its types through the wrapper, and whoever declares a stored type writes `rkyv`'s clauses inside the wrapper's attribute. A reader of either learns the dependency and the wrapper for one job, a field misspelt in a record is one no recorder writes and nothing refuses, and replacing either dependency is a change of every site and not of one crate.

**Its next step is a delivery, stage 2.**

## What is wrong today

- **A stored type names one of `rkyv`'s adapters.** `About::Path` is archived `with(curios_archive::rkyv::with::AsString)` (`curios-common/src/span.rs`), the one place outside `curios-archive` and its derive that writes `rkyv`'s name, and the crate's rustdoc and README offer the path for it, where `Proxy` and `Via` exist so that a type's owner names no mechanism of `rkyv`'s.
- **A stored type is declared in `rkyv`'s clauses.** What `curios-archive-derive` does not read it forwards "verbatim into rkyv's own clause" (`curios-archive`'s rustdoc), and a field reaching its own type is marked `archived_omit_bounds`, for what `rkyv`'s derive must be told and not for what is true of the field. The workspace asks two things by them: that an archived form compares, orders and hashes as the value does, spelled `derive(PartialEq, Eq, PartialOrd, Ord, Hash)` at nineteen types and shorter at two, each an identity a stored table is keyed by; and that a type reaches itself, `recursive` with the marker.

## How peers answer it

- **Serde** names the one case a wrapper cannot seal: a derive writes its impls in the crate that declares the type, over a path to the library that has to resolve there, so a crate that offers the derive under its own name hands the path over ([`#[serde(crate = "…")]`](https://serde.rs/container-attrs.html#crate)). `rkyv`'s derive is the same, `rkyv(crate = …)`, which is why one re-export stays here.
- **`tracing-core`** publishes what a callsite is made of, `Metadata::new`, `FieldSet::new`, `DefaultCallsite::new` and `identify_callsite!`, apart from the macros that usually write one: a crate may state a site in a type of its own and register it through them. A span's or an event's values, a `ValueSet`, are made by `FieldSet::value_set` and `value_set_all` alone, which it hides from its documentation as its macros' own; every expansion of a `tracing` 0.1 macro calls one, in every crate that instruments, so neither can go within 0.1.
- **`log` and `tracing`** expand their macros through a hidden module of their own crate (`__private_api`, `__macro_support`): what an expansion needs is said to be the expansion's.
- **To adopt:** the dependency's name reaches a caller's crate only where an expansion has to resolve it there, hidden from the documentation and said to be the expansion's; everything a caller writes is the sealing crate's.

## The design

- **The rule.** A crate that seals a dependency offers what its callers do with it, in words of its own, so that none of them reads the dependency beside the wrapper. A name of the dependency's is passed on only where an expansion must resolve it in the caller's crate.
- **A site is `curios-tracing`'s.** `profile!`, `sample!` and `judged!` expand to a static `Site` of this crate, made of `tracing-core`'s published constructors and guarded as `tracing`'s macros guard theirs: the maximum level read inline, a relaxed load, and the site's interest asked past it, out of line. Its values are made by `FieldSet::value_set_all`, the one item below `tracing-core`'s documented surface the crate takes, for the reason under *How peers answer it*. The crate takes `tracing-core` for the site and the dispatch, and `tracing` for the span's handle.
- **A field is `name = value`.** A number or a bool is given by value, and anything shown by its `Display` by reference, `group = &item.keyed()`, which the recorder formats only where it listens. No `%`, `?`, `Empty` or `{ … }`.
- **A judgment is a value.** `judged!(rule, question)` opens a judgment, entered until it is dropped, and a field it carries from its beginning, its flow in, how classing asked or a solution's check, is written `name = value` after the question, each such name a method of its opening. Each thing recorded of it once its rule returns is a method of the judgment: its outcome, a flow out, the type it found, the algebra's step, a solution's check and the name out of scope. So a field is a method that exists or does not compile. An outcome is an `Outcome`, whose name is the text a reader reads. The nine fields are one list of this crate's, declared at every judgment's site.
- **A recorder is a trait of `curios-tracing`'s**, which `curios-profile` implements. It is asked once a site whether it hears it, and hears a span created, recorded onto, entered, exited and closed, and a sample, each with the values its site wrote, read as this crate's `Value` and `Reading` inside the recorder's own callback, and a flow apart, as the number it was written as. A span's id, its shared handles and the scoping of a recorder, to a thread, to the process or handed to a spawned thread, are this crate's. The re-export goes, with its exception in `.claude/rules/rust.md`, in [Visibility is decided at each hop](../design/visibility-is-decided-at-each-hop.md) and in [A dependency is stated once and taken where it is needed](../design/a-dependency-is-stated-once-and-taken-where-it-is-needed.md).
- **`curios-archive` offers the adapter**, `PathText`, a path archived as its text in the bytes `rkyv`'s `AsString` writes. Its re-export of `rkyv` stays for the derive's expansion and nothing else, hidden from the crate's documentation and said to be the expansion's.
- **The `archived` attribute takes a word for each thing the workspace asks**, and anything else is refused where it is written, the forwarding gone. The attribute's own re-export, `pub use curios_archive_derive::archived;`, is no part of this: a procedural macro is a crate of its own, and the name is the sealing crate's API.

## Decided

- **The attribute's words** (decided by the user on 2026-12-15). `archived(key)` for a type a stored table is keyed by, standing for the whole list of comparisons, the two types that ask less of it taking it whole; and `archived_recursive` on the field that reaches the type, from which the type's bounds follow with no word on the type, but for `recursive(T::Place)`, which names a type no field's marker can.
- **A site is a static of this crate's own type** (decided by the user on 2026-12-20), over the hidden `FieldSet::value_set_all`, rather than an expansion through `tracing`'s macros behind a hidden re-export.
- **A field is a number or a bool by value, or anything shown by reference** (decided by the user on 2026-12-20), rather than `%` and `?` kept as this crate's words.
- **An outcome is an `Outcome`** (decided by the user on 2026-12-20), rather than five constants of text.

## Stage 2: a stored type names nothing of `rkyv`'s

The adapter, and the attribute's words.

**Check.** `PathText` writes the bytes `AsString` writes, as a test of `curios-archive` holds. No file outside `curios-archive` and `curios-archive-derive` writes `curios_archive::rkyv`, and no `rkyv` clause stands at any `archived` type; a word the attribute does not take is refused where it is written. The images of `/sys` and `/std` are the same bytes as the base's, and the archived form of a report is unchanged. `curios-archive-derive`'s README and the rustdoc of both crates are restated.

## Retirement

The rule is stated in [A dependency is stated once and taken where it is needed](../design/a-dependency-is-stated-once-and-taken-where-it-is-needed.md), and [Visibility is decided at each hop](../design/visibility-is-decided-at-each-hop.md) and `.claude/rules/rust.md` lose the exception for a sealing crate's re-export but the one an expansion needs; then this file is deleted.
