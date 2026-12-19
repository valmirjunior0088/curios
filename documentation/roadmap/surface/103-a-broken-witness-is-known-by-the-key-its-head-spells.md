# A broken witness is known by the key its head spells

**A bug.** A syntax error inside a witness is told again at each use of the witness: the item the parser could not read is withheld by the name its head declared, a witness has no name, and so nothing poisons the key it stood at. Every goal the witness would have answered is told `no witness`, and every `!` over its monad a mismatch, at declarations with nothing wrong in them, which is what [the elaborator's recovery](../../../curios-elab/README.md) rejects for a refused witness. What stands in its place: a broken item declares what its head spelled, a name or a witness's key, and the key is poisoned as the name is.

**Its next step is a delivery**: stage 1.

## What is wrong today

Each is checked on standard input with the compiler built from `f88289303`, over `use /std/{Nat, Str, Show}` and `pub struct One: pub Type { value: Nat }`.

- **A goal the broken witness would answer is told `no witness`.** `satisfy Show(One) { show(x) => }` beside `let s: Str = Show/show(One { value = 1 });` is told the syntax error at the `}` and then "no witness … wanted: `Show(One)`" at the call. Control: with the body `3`, a witness refused by elaboration, the mismatch at the `3` is told alone.
- **An action of its monad is told a mismatch.** Over a `Monad(Box)` witness whose `bind` ends at `=>`, `satisfy Lift(Box, Io)` is told an error and the `!` of a function that binds a `Box` action in `Io` a type mismatch. Control: with `f(m.value)` the program checks.
- **Nothing tags the witness.** `parse_witness_member` (`curios-surface/src/parse/top_level.rs`) wraps nothing in `tagging`, where every named declaration's failure is named for its label (`named`, `curios-surface/src/parse.rs`); `TopBroken::declares` (`curios-surface/src/module.rs`) is a label or nothing, and `BrokenItem::declares` (`curios-module/src/into_core.rs`) a name or nothing.

## What is known

- **A witness's key is read off how its signature is spelled, before anything elaborates.** `Keying::key` (`curios-surface/src/lowered/keying.rs`) reads the concept and the key off the lowered signature's type, and the lowering names every witness by it once its items are lowered (`witness_names`, `curios-module/src/into_core/witness.rs`). The body is no part of it.
- **A poisoned key is everything the elaborator needs.** Resolution answers a miss at one with `Resolution::Poisoned` (`curios-elab/src/resolve.rs`), which withholds the goal's declaration and reports nothing; `Context::witness_stands` answers that a witness is declared there; and `withdraw` (`curios-elab/src/elaborate/module/recovery.rs`) poisons the key of every refused or withheld witness. A name the lowering reports broken is poisoned before the first item (`Poison::seeded`); no key is.
- **A unit holding a broken item is refused**, so nothing made over a poisoned key is stored or becomes a baseline.

## How peers answer it

Lean elaborates the partial tree a parse error leaves, missing nodes in it, and suppresses the errors that follow from them, so a declaration whose body did not parse still declares what its header states. That is a second recovery, a declaration with no body that every stage must tell from a whole one; Curios has the narrower one already, a dependent withheld, and this specification extends it to the one declaration it does not reach.

## The design

1. **The parser names a witness's failure for where its head stands.** A witness member reads its head, the telescope, the concept and its arguments, by a parser of its own, and a failure past it is tagged with the head's place, as a named declaration's is tagged with its label. The tag of a failure (`curios-parse/src/error.rs`) is a name or a place. The loop that recovers reads the head back at that place with the same parser, so `TopBroken::declares` is nothing, a label, or a witness's head: no second grammar reads it, and the text was read once already.
2. **The lowering reads the key and names nothing.** For a broken item that declares a witness's head, the lowering lowers the signature's type as a witness's is lowered, by the function split from the one that lowers a witness with its body, and reads its key in the naming pass with the unit's own `Keying`. The broken witness takes no name and no place among the witnesses spelled alike, so no sound witness is renamed by it. `BrokenItem::declares` is nothing, a name, or a concept with a key.
3. **The elaborator poisons the key before the first item**, where it seeds the broken names: `Context::set_broken` takes both, and both of its callers (`curios-pipeline/src/compile.rs`) hand both.

## What it does not take

- **A witness broken inside its head** spells no key, and its uses are told `no witness` still. Poisoning its concept whole is rejected where the same is rejected for a withheld witness: it silences a witness that is missing elsewhere.
- **A head that parsed and does not lower**, a concept misspelled, spells no key either, and its refusal is told once the item reads, as nothing of a named broken item's signature is told today. A lowering that fails refuses its unit whole, which a broken item must not.
- **A member of a group** past or before the one that broke is [A group is whole declarations joined by `and`](102-a-group-is-whole-declarations-joined-by-and.md)'s, which makes each member an item the loop reads by itself. Until then a group of witnesses is tagged for the member it broke in, and a broken later member of a `let` or an `induct` group leaves its own name unbound, each use told `unknown name`.

## Stages

1. **A broken witness is tagged, keyed and poisoned.** The three parts of the design, in one commit, since each is read only by the next. Check: the two programs above, each told its syntax error alone, kept as tests beside `curios-pipeline`'s of a refused witness; a parser test that a witness broken in its body declares its head and one broken in its head declares nothing; and a witness sound at the key of a broken one answering its goal.
2. **The decision states it.** `curios-surface/README.md`'s *A broken item stays in the tree* and `curios-elab/README.md`'s recovery decision say what a broken item declares and what is poisoned for it.

## Verification and retirement

Verified by the two programs told one error each, and by no witness of `/std` or the corpus taking another name. Not known, and settled in stage 1: whether an editor's session lowers over a baseline whose text held a broken item, and what Curios/Core's named witnesses are tagged with. Retired with the two READMEs owning the rule.
