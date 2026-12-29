# The certifier judges what it is handed

The certifier is handed a finished declaration and judges it. It should know nothing of how a declaration is stored, nor that an earlier build judged one. It judges one item at a time over an environment it is lent (`curios-cert/src/standing.rs`), and the walk that decides which earlier verdicts hold still stands beside it, in the trusted base. That walk states no rule, is read by whoever reads the trusted base, and has let a proof of `False` stand by a mistake. Rid of it, the certifier is what judges and nothing else, and a note of what was read cannot leave out what was read.

**Its next step is a delivery**, stage 2. It waits on nothing. The user adopted it on 2026-12-29 and set its scope the same day: the certifier alone. What it leaves in `curios-core` is [a specification of its own](208-a-list-of-declarations-leaves-curios-core.md).

## What is wrong today

- **The certifier decides which verdicts of an earlier build still hold**, and keeps the notes that takes, in its own crate (`curios-cert/src/recheck.rs`, `baseline.rs`, `lender.rs`). [The ticket of 2026-12-25](../../../xboard/tickets/admission/2026_12_25_a_judgment_that_compares_two_recursions_whole_is_recorded_as_reading_one_member_of_each_so_its_verdict_stands_over_an_edit_to_a_sibling/) stood there: a judgment that compared two recursions whole was noted as reading one member of each, so its verdict stood over an edit to a sibling.
- **Judging needs none of it.** An item is judged over what it is lent, and nothing under `standing.rs` names a record, a baseline or a store.
- **Erasure reads the certifier's records too**: what a unit's walk filed, and the digest of a part (`curios-erase/src/asked.rs`, `over.rs`).

## Goal

`curios-cert` holds the judging of one item over an environment it is lent ([`Standing`](../../../curios-cert/src/standing.rs), [`Environment`](../../../curios-cert/src/certifier/environment.rs)) and the order of what stands, and nothing of an earlier build. `keep` takes an earlier verdict by names alone:

```rust
fn keep(&mut self, names: &[Global], reads: impl IntoIterator<Item = Global>, environment: &dyn Environment) -> Result<(), Box<Refusal>>;
```

Whoever lends the environment loads what is asked, notes what was asked over the answer it gave, and decides what need not be judged again.

## Settled

- **The note is made of the answer.** A lender that notes what it handed over cannot note less than was read.
- **An answer is lent by reference, and asked once an item.** The certifier keeps it for the length of one judgment. Two walks tell nodes apart by address, so one made afresh at each question would be walked again: a cost, and no wrong verdict.
- **What stands is held in one order, by the certifier**, by names alone. Every read of every verdict, one kept as well as one made, names an item that stood earlier. Without that, `a : P := b` kept and `b : P := a` made anew prove each other, and `P` may since have become `False`.
- **`keep` is asked of every kept verdict.** Asked only of what an edit moved, the order would rest on the lender finding every reader of it, which is the mistake the ticket was. The user settled it on 2026-12-29, its cost [measured](#measured).
- **The environment is asked of every name a judgment meets, and its answer dropped where the name does not stand.** Whoever notes the questions then leaves none out, where a name answered unasked would be read and noted by nobody.
- **A name of a unit in scope stands on the word of the walk that accepted the unit whole**, which the lender gives, asked of the names a judgment meets and of no other, so a program does not pay for the library's names.
- **No cycle passes between items, and nothing looks for one.** An item is refused for a name that does not stand, whether it reads the name, mentions it, or names it in an arm no rule types, so in a module with no refusal each item names only earlier ones.
- **What is asked of a module before any item is asked of each item.** An item refused there, for a name declared twice, a case whose counts are not its family's, what elaboration left, or a universe nothing binds, is never lent, so what names it finds it unbound. An item its judgment refuses is lent as written, with how it stands, so later items are judged on their own; no verdict that read one is kept.
- **`Environment` and `Standing` are the names.** `Scope` is Core's scope of binders and the certifier's locals in force, and `Settled` an equation's spelling in the certifier.
- **No crate is new.** The reuse of verdicts goes to `curios-unit`, which already runs the certifier for the helpers. `curios-erase` stands beneath it, so it asks for a part's digest through a trait of its own.
- **How a term becomes bytes stays with the term**: Rust wants the mark beside the type, and no judgment runs it.

## Measured

Over `/std`'s 3,839 items, whose verdicts hold 92,601 reads.

- **What `keep` of every verdict costs**: 21 milliseconds at the least and 24 at the middle of its rounds, on a machine others were using, where an edit that reaches one declaration of `/std` recompiles in 155 (`std_recompile_census`, 00). It grows with the unit.

## Open

- **What the decisions say.** [Cached verdicts](../../design/soundness/cached-verdicts.md) holds that nothing outside the certifier computes any part of a verdict's key, and [a stored unit is a baseline](../../design/compilation/a-stored-unit-is-a-baseline-for-an-item-level-recompile.md) rejects a trace handed to the certifier. Nothing is handed to it here, but the everyday build then rests on code its trusted base does not name. Both are restated with stage 3, on the user's word.

## Stages

2. **Erasure over the same environment.** It reads what stands through the trait, names none of the certifier's records, and asks a part's digest through a trait of its own. Check: every erased form is as before.
3. **Keeping verdicts leaves the certifier**, for `curios-unit`, with the records a walk files (`curios-core/src/declarations.rs`, `read_table.rs`) and what the helpers hand over. A second lender stays in `curios-cert`, a map of what was judged, which keeps no verdict: a step of the handoff judges the library through it from nothing, and holds the result to the images as filed. Check: that step fails over a forged record; `curios-cert` names no store, no digest and no earlier build.

The branch leaves `main` whole after each.

## What it costs

- About 2,800 lines leave the certifier's closure and about 150 come in: `recheck.rs`'s 1,275, `baseline.rs`'s 406, `lender.rs` and `globals.rs`'s 516, 485 of `declarations.rs` and `read_table.rs`'s 146. Almost none are deleted, and no rule is shortened.
- The everyday build believes more code outside the trusted base than it does now. The library judged from nothing answers for it over the library, about 35 seconds on one processor. Over a user's own package nothing does, as nothing answers today for a verdict wrongly kept.

## Peers

Lean's kernel is this seam: it finds a constant by name and adds one declaration at a time (`environment::find`, `environment::add`, [environment.h](https://github.com/leanprover/lean4/blob/master/src/kernel/environment.h)), a loaded library is believed by no code of the kernel's, and `replay`, outside it, puts each stored constant to it again ([Replay.lean](https://github.com/leanprover/lean4/blob/master/src/Lean/Replay.lean)). Rocq's kernel holds each required library's digest and compares them itself ([safe_typing.ml](https://github.com/rocq-prover/rocq/blob/master/kernel/safe_typing.ml)), which is what leaves here. rustc notes a query's read where the answer is handed over, a remembered one's among them ([calls.rs](https://github.com/rust-lang/rust/blob/master/compiler/rustc_middle/src/query/calls.rs)).

## Verification and retirement

After each stage: the tests of every crate it touched, and the compiler's incremental and corpus tests. [The certifier's closure](201-the-certifiers-closure-holds-what-a-judgment-reads.md) weighs the walk over a baseline: filing this takes that point out of it. When stage 3 has landed, the seam is stated in `curios-cert/README.md`, what a build believes in `cached-verdicts.md`, and this file goes.
