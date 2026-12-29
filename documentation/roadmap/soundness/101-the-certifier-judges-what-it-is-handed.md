# The certifier judges what it is handed

The certifier is handed a finished declaration and judges it. It should know nothing of how a declaration is stored, nor that an earlier build judged one. Today it knows both. What decides which earlier verdicts hold states no rule, is read by whoever reads the trusted base, and has let a proof of `False` stand by a mistake. Rid of it, the certifier is what judges and nothing else, and a note of what was read cannot leave out what was read.

**Its next step is a delivery**, stage 1. It waits on nothing. The user adopted it on 2026-12-29 and set its scope the same day: the certifier alone. What it leaves in `curios-core` is [a specification of its own](208-a-list-of-declarations-leaves-curios-core.md).

## What is wrong today

- **The certifier decides which verdicts of an earlier build still hold**, and keeps the notes that takes, in the walk that judges (`curios-cert/src/recheck.rs`, `baseline.rs`, `certifier/reads.rs`). [The ticket of 2026-12-25](../../../xboard/tickets/admission/2026_12_25_a_judgment_that_compares_two_recursions_whole_is_recorded_as_reading_one_member_of_each_so_its_verdict_stands_over_an_edit_to_a_sibling/) stood there: a judgment that compared two recursions whole was noted as reading one member of each, so its verdict stood over an edit to a sibling.
- **A read is noted beside the answer, by hand**: 13 of the certifier's accessors each call the recorder and then the table (`curios-cert/src/certifier.rs`).
- **Judging needs none of it.** A judgment asks two things of a name, its signature and its body, through one owner (`curios-cert/src/certifier/globals.rs`).

## Goal

The certifier judges one item at a time over an environment it is lent, and holds the names that stand so far:

```rust
trait Environment {
    fn signature(&self, name: &Global) -> Option<Signature<'_>>;
    fn body(&self, name: &Global) -> Option<Body<'_>>;
    /// Whether a unit an earlier walk accepted whole declares `name`.
    fn believed(&self, name: &Global) -> bool;
}

impl Standing {
    fn judge(&mut self, item: &Item, environment: &dyn Environment, budget: u64) -> Result<Judged, Refused>;
    fn keep(&mut self, names: &[Global], reads: &Reads) -> Result<(), Refusal>;
}

struct Refused { refusals: Vec<Refusal>, stands: Option<Judged> }
```

`judge` answers a name that does not stand as unbound, without asking the environment, and refuses an item that declares one that does. `keep` takes an earlier verdict, and refuses one that read a name that does not stand. `Judged` is the item as the certifier states it, with its totality, its vectors, how it applies its function parameters, and whether it withdrew an arm. A `Signature` answers all of that but the arm, with the type, the universes, the value's sort and the registry entry; the `Body` of a recursion's member is the whole recursion. The term a program closes with has no name and is judged by a function of its own.

Whoever lends the environment loads what is asked, notes what was asked over the answer it gave, and decides what need not be judged again.

## Settled

- **The note is made of the answer.** A lender that notes what it handed over cannot note less than was read.
- **An answer is lent by reference, and asked once an item.** The certifier keeps it for the length of one judgment. Two walks tell nodes apart by address, so one made afresh at each question would be walked again: a cost, and no wrong verdict.
- **What stands is held in one order, by the certifier**, by names alone. Every read of every verdict, one kept as well as one made, names an item that stood earlier. Without that, `a : P := b` kept and `b : P := a` made anew prove each other, and `P` may since have become `False`.
- **`keep` is asked of every kept verdict.** Asked only of what an edit moved, the order would rest on the lender finding every reader of it, which is the mistake the ticket was. The user settled it on 2026-12-29, its cost [measured](#measured).
- **A name of a unit in scope stands on the word of the walk that accepted the unit whole**, which the lender gives, asked of the names a judgment meets and of no other, so a program does not pay for the library's names.
- **No cycle passes between items, and nothing looks for one.** An item is refused for a name that does not stand, whether it reads the name, mentions it, or names it in an arm no rule types, so in a module with no refusal each item names only earlier ones. The search between items goes (`Reaching`, `curios-cert/src/recheck.rs`), the part inside one item stays, and what that search refused by its own name is refused as undeclared.
- **What is asked of a module before any item is asked of each item.** An item refused there, for a name declared twice, a case whose counts are not its family's, what elaboration left, or a universe nothing binds, is never lent, so what names it finds it unbound. An item its judgment refuses is lent as written, with how it stands, so later items are judged on their own; no verdict that read one is kept.
- **`Environment` and `Standing` are the names.** `Scope` is Core's scope of binders and the certifier's locals in force, and `Settled` an equation's spelling in the certifier.
- **No crate is new.** The reuse of verdicts goes to `curios-unit`, which already runs the certifier for the helpers. `curios-erase` stands beneath it, so it asks for a part's digest through a trait of its own.
- **How a term becomes bytes stays with the term**: Rust wants the mark beside the type, and no judgment runs it.

## Measured

In a scratch tree at `6648fed5a9`, over `/std`'s 3,839 items.

- **What judging asks**: 3.3 million questions about names, over the walk and its helpers, about 119,000 of them the first an item asks of a name.
- **The whole library holds the order.** Of the 83,140 reads its record holds, none names an item stored later than its reader.
- **The search between items refuses nothing the library needs refused.** With it off, `/sys` and `/std` are accepted with every image the same byte for byte, and of `curios-cert`'s 901 tests three report another refusal, each of their programs still refused by an item of its own.
- **What `keep` of every verdict costs**: 12 milliseconds at the least and 19 at the middle of twenty rounds, on a machine others were using, where an edit that reaches one declaration of `/std` recompiles in 155 (`std_recompile_census`, 00). It grows with the unit.

## Open

- **What the decisions say.** [Cached verdicts](../../design/soundness/cached-verdicts.md) holds that nothing outside the certifier computes any part of a verdict's key, and [a stored unit is a baseline](../../design/compilation/a-stored-unit-is-a-baseline-for-an-item-level-recompile.md) rejects a trace handed to the certifier. Nothing is handed to it here, but the everyday build then rests on code its trusted base does not name. Both are restated with stage 3, on the user's word.

## Stages

1. **The seam**, in three commits, still in `curios-cert`. What is asked of a module before any item is asked of the item. Then the environment is a trait, and the walk of today its first lender, which notes and digests its own answers. Then `judge` and `keep`, and a function for the term a program closes with. Check: every verdict and every stored byte is as before over the library and `programs/`, save records that note more; the tests of refused modules that report otherwise are named, each program still refused; the ticket's program is refused; the pair above is refused in both stored orders, and accepted where `b` is given another proof; and what certifying the library allocates is read before and after.
2. **Erasure over the same environment.** It reads what stands through the trait, names none of the certifier's records, and asks a part's digest through a trait of its own. Check: every erased form is as before.
3. **Keeping verdicts leaves the certifier**, for `curios-unit`, with the records a walk files (`curios-core/src/declarations.rs`, `read_table.rs`) and what the helpers hand over. A second lender stays in `curios-cert`, a map of what was judged, which keeps no verdict: a step of the handoff judges the library through it from nothing, and holds the result to the images as filed. Check: that step fails over a forged record; `curios-cert` names no store, no digest and no earlier build.

The branch leaves `main` whole after each.

## What it costs

- About 1,850 lines leave the certifier's closure and about 150 come in: some 1,000 of `recheck.rs`, `baseline.rs`'s 350, `reads.rs`, 342 of `declarations.rs` and `read_table.rs`'s 116. Almost none are deleted but the search between items, and no rule is shortened.
- The everyday build believes more code outside the trusted base than it does now. The library judged from nothing answers for it over the library, about 35 seconds on one processor. Over a user's own package nothing does, as nothing answers today for a verdict wrongly kept.

## Peers

Lean's kernel is this seam: it finds a constant by name and adds one declaration at a time (`environment::find`, `environment::add`, [environment.h](https://github.com/leanprover/lean4/blob/master/src/kernel/environment.h)), a loaded library is believed by no code of the kernel's, and `replay`, outside it, puts each stored constant to it again ([Replay.lean](https://github.com/leanprover/lean4/blob/master/src/Lean/Replay.lean)). Rocq's kernel holds each required library's digest and compares them itself ([safe_typing.ml](https://github.com/rocq-prover/rocq/blob/master/kernel/safe_typing.ml)), which is what leaves here. rustc notes a query's read where the answer is handed over, a remembered one's among them ([calls.rs](https://github.com/rust-lang/rust/blob/master/compiler/rustc_middle/src/query/calls.rs)).

## Verification and retirement

After each stage: the tests of every crate it touched, and the compiler's incremental and corpus tests. [The certifier's closure](201-the-certifiers-closure-holds-what-a-judgment-reads.md) weighs the walk over a baseline: filing this takes that point out of it. When stage 3 has landed, the seam is stated in `curios-cert/README.md`, what a build believes in `cached-verdicts.md`, and this file goes.
