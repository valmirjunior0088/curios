# A spread is a form any type satisfies

**Not refined yet.** This specification keeps the spread as a form that extends by witness: `[..a, ..b]` elaborates to its carrier's concatenation at `List` and at `Bytes` with no concept, where [Syntax forms are closed, semantics extend by witness](../../design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md) has a form any type could satisfy. As a form, the free monoid's laws are a structure concept's fields, and the elaborator writes the step between two propositions apart by them, as it writes a ring's. It waits for a consumer: a third carrier that wants the spread, or sites citing the sequences' laws by hand past what `/std`'s lemmas serve.

## What is missing

- **A carrier outside `List` and `Bytes` has no spread.** A list literal and a bytes literal elaborate their spreads to the intrinsics `ListConcat` and `BytesConcat` (`curios-elab/src/written.rs`), naming no concept, so a rope, a set or a builder joins by a function of its own.
- **A proposition apart by a sequence's law is its author's to carry.** The sequences' laws are out of both conversions, a concatenation's associativity and its right unit with them, and the elaborator cites none: their author applies `/std`'s lemma at each site (decided by the user on 2026-12-10).

## What is known

- **The form names no `/std` name today**, so the rule that the compiler names the language and no theorem ([Syntax forms are closed, semantics extend by witness](../../design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md)) does not reach it: what it lacks is a carrier's door, and no path leaves the registry by this.
- **The step writer for it is the one a ring has.** A free monoid's normal form is a list of its atoms, each move an application of associativity or a unit, and [The ring's equations and the theory leave the trusted base](108-the-rings-equations-and-the-theory-leave-the-trusted-base.md) builds the writer this would extend, each law a field of a concept reached by the carrier's witness.
- **C# is the peer that made it a form.** A collection expression spreads any enumerable into any type that states how it is built, by a `CollectionBuilder` attribute or a constructor and an `Add` method ([collection expressions](https://learn.microsoft.com/dotnet/csharp/language-reference/operators/collection-expressions)).

## Refinement

- The concept the spread dispatches on and its method, and what a literal with elements and spreads elaborates to at a carrier outside `List` and `Bytes`.
- The structure concept that holds the free monoid's laws, and which of them the elaborator's step cites.
- What the dispatch costs a literal at `List` and `Bytes`, whose spreads are one intrinsic today.

It retires when a carrier of `/std` or the corpus satisfies the form and a proposition apart by the laws refinement names is accepted with its step written by the elaborator.
