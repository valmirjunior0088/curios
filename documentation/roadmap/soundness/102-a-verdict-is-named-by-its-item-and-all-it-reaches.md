# A verdict is named by its item and all it reaches

Whether a verdict of an earlier build still stands is decided from a list kept beside it: what its judgment read, and what each of those was. The list is right only while three pieces of code agree on it, and three times it fell behind what it stood for, and a proof of `False` stood. An item says by itself everything its judgment can read. A verdict named by the item and all it reaches has no list to fall behind: where anything beneath it moved it has another name, and is not found.

## What is wrong today

- **What a judgment read is kept in three places.** The record of each definition names its reads (`curios_unit::Certification`), a table beside the records holds the digest of each part read of another unit (`curios_core::Abroad`), and an index holds the records backwards, from what was read to who read it (`curios_unit::ReadBy`). The walk over a baseline finds what an edit reached through all three (`curios-unit/src/certify.rs`).
- **They have parted three times**, and [the soundness board](../../../xboard/README.md) holds the proof of `False` each time let stand, all three refused now: a record named one member of a recursion that was compared whole, the table kept a digest past the name it was of, and nobody asked again of what a unit since taken out of the fold had declared.
- **What a read is compared by is chosen field by field** (`curios_unit::lent_digest`), and a field left out keeps a verdict as a missing read does.
- **No check covers any of it.** The library is judged from nothing over no baseline, so it answers for no verdict kept, and a sample of edits answers for the rest ([Cached verdicts](../../design/soundness/cached-verdicts.md)).

## Goal

A verdict is found by one digest, its item's key: of the item, and of what each name it reaches says, taken the same way. Nothing else says whether it stands. The certifier's walk keeps no record of what was read, no table of digests and no index read backwards, and the certifier answers a judgment of no name a key leaves out.

## Settled

- **A key is the digest of the item, byte for byte as a unit stores it, and of what each name it reaches says.** Names stay written in the item, so two members of a recursion that say the same are told apart by whoever names one. A verdict holds its whole key and is held to the whole of it, never to a prefix.
- **A name whose body is handed on says its item's key**, so an edit to it reaches everything that names it, whatever part was read. **One whose body is handed to nobody**, a proof's or that of a recursion not shown to end, says all that is answered of it, what the certifier concluded among it, and what its type reaches. An edit to a proof moves its own key alone.
- **One predicate says which of the two a name is**, for the key and for what a judgment may come to through the name. A type former has no body and is answered for by its constructors, so it is of the first kind.
- **The certifier answers a judgment of nothing it has not come to**: the names the item reaches, then those each answer opens, by the functions a key is made with. A name a key leaves out stops the build that first asks for it, and never keeps a verdict over an edit.
- **A name of a unit the compiler carries says itself**, a constant of whoever judges. The same name of a package standing in for the library says a digest, so neither is taken for the other.
- **There is no early cutoff.** An item judged again and found as it was moves its readers all the same. The cost is accepted: it is what naming a verdict by its inputs is.
- **The elaborator and erasure keep their records.** What elaboration read can leave no name in a term, so no reach covers it, and none of the three proofs was theirs.
- **The peers part the same way.** GHC fingerprints a declaration with the fingerprints of what it uses ([`GHC.Iface.Recomp`](https://gitlab.haskell.org/ghc/ghc/-/blob/master/compiler/GHC/Iface/Recomp.hs)); rustc records what a query read and asks it again ([Incremental compilation](https://rustc-dev-guide.rust-lang.org/queries/incremental-compilation.html)). The first is taken for the one stage whose mistake is a false verdict.

## Stages

1. **The certifier answers for what a judgment has come to and nothing else.** `curios_cert::Environment` says what may be come to through a name, and the certifier, handed an item, answers within it. No program is accepted or refused otherwise. *Check:* a lender that leaves a name out has the judgment that asks for it stop, naming both; the library is judged from nothing; the board reports what it did.
2. **The walk finds a verdict by its key.** The keys, the verdicts filed under them and a walk that asks one question of each item, with what the cabinet, the helpers and the pipeline hand it. The record of reads, the table and the index leave the certifier's walk with their code. *Check:* the board's three proofs refused, and its module that declares one name twice still refused by name; a recompile stored as the whole compile of the edited text; for each kind of edit, what reaches it judged and what does not kept.
3. **The bench reads the walk as it is.** What a recompile judges again is read off the certifier's spans, since a record no longer says it. *Check:* the measurements run, over a hub that reaches the library.

## Verification and retirement

The checks above hold on the tree that lands, and the census of a recompile is taken again there. Then [Cached verdicts](../../design/soundness/cached-verdicts.md), [A compile costs what it reads](../../design/compilation/a-compile-costs-what-it-reads.md) and [A stored unit is a baseline for an item-level recompile](../../design/compilation/a-stored-unit-is-a-baseline-for-an-item-level-recompile.md) state the rule, with why the certifier's stage parts from the elaborator's, and this file goes.
