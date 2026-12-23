# curios-archive-derive

The attribute macro behind `curios-archive`: `#[archived]`, which derives rkyv's three traits on a type, in words of its own, and redirects their paths through `curios_archive::rkyv`. Depend on `curios-archive`, never on this crate. What the macro accepts, how its keywords compose and how a field marker is rewritten belong to the crate rustdoc.

## Design

### A crate of its own, because a proc-macro crate can export nothing else

**Decision.** The macro is a separate crate, the serde and serde_derive arrangement for serde's reason: a `proc-macro = true` crate exports nothing but macros, so `curios-archive`'s types, traits and functions cannot share a crate with the attribute that annotates them.

### No dependencies, by token concatenation

**Decision.** The crate depends on nothing, neither `syn` nor `quote`: it prepends attributes, reads its own two words, and walks the item's token trees only far enough to recognise the three field markers — `#`, a bracket group, and one of three idents.

**Rationale.** Recognising a marker needs no grammar, so the field adapters are read without a parser dependency.

### The field markers are inert

**Decision.** `#[archived_with(Adapter)]`, `#[archived_skip]` and `#[archived_recursive]` are declared by nothing; the macro consumes them and rewrites them into the `rkyv(…)` helper, and refuses one written otherwise than it takes, or on the type itself, where it is written.

**Rationale.** A marker written outside an `#[archived]` item is an unresolved-attribute error rather than a line that silently does nothing, and consuming them here lets rkyv be spelled nowhere but its two owning crates. A marker refused here is refused in its own words, where rkyv would refuse the clause it was rewritten into in rkyv's, or read nothing past its name.

### The attribute speaks of what the workspace asks

**Decision.** `archived` takes a word for each thing a stored type asks of its archived form, and refuses anything else where it is written: `key`, for a type a stored table is keyed by, standing for every comparison its archived form is read by; and the field marker `#[archived_recursive]` on the field through which a type reaches itself, from which the type's bounds follow, and at which each level of a value is walked with room for the next (`Roomed`), with `recursive(T::Place)` naming a type that field holds and no parameter bounds, which no marker can name. Nothing is forwarded into rkyv's own clause.

**Rationale.** What a stored type's owner states is what is true of the type — that a table is keyed by it, that it reaches itself — and not what rkyv's derive must be told. A word forwarded unread is rkyv's language at every stored type, and one misspelt reaches rkyv's derive to be refused there, in its terms; a word this crate reads is refused where it stands, in its own. The two types whose tables read fewer comparisons take `key` whole: a comparison derived and never read costs nothing at run time.

**Rejected.** Every argument forwarded verbatim into rkyv's clause, as it was: the workspace spelled the same five comparisons at nineteen types and a field's marker named the bound rkyv omits, not the recursion it serves. A `recursive` word on the type beside a field marker: two statements of one fact, which can disagree.
