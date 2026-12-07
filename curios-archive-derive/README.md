# curios-archive-derive

The attribute macro behind `curios-archive`: `#[archived]`, which derives rkyv's three traits on a type and redirects their paths through `curios_archive::rkyv`. Depend on `curios-archive`, never on this crate. What the macro accepts, how its keywords compose and how a field marker is rewritten belong to the crate rustdoc.

## Design

### A crate of its own, because a proc-macro crate can export nothing else

**Decision.** The macro is a separate crate, the serde and serde_derive arrangement for serde's reason: a `proc-macro = true` crate exports nothing but macros, so `curios-archive`'s types, traits and functions cannot share a crate with the attribute that annotates them.

### No dependencies, by token concatenation

**Decision.** The crate depends on nothing, neither `syn` nor `quote`: it prepends attributes and walks the item's token trees only far enough to recognise the three field markers — `#`, a bracket group, and one of three idents.

**Rationale.** Recognising a marker needs no grammar, so the field adapters are read without a parser dependency.

### The field markers are inert

**Decision.** `#[archived_with(Adapter)]`, `#[archived_skip]` and `#[archived_omit_bounds]` are declared by nothing; the macro consumes them and rewrites them into the `rkyv(…)` helper.

**Rationale.** A marker written outside an `#[archived]` item is an unresolved-attribute error rather than a line that silently does nothing, and consuming them here lets rkyv be spelled nowhere but its two owning crates.
