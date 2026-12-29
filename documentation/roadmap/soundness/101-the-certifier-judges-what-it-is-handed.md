# The certifier judges what it is handed

The certifier is handed a finished declaration and judges it. It should know nothing of how a declaration is stored, nor that an earlier build judged one. Today it knows both, and so does `curios-core` beneath it. Some 3,260 lines that state no rule are read by whoever reads the trusted base, and a mistake in them has let a proof of `False` stand. Rid of them, the trusted base is what judges and nothing else, and a note of what was read cannot leave out what was read.

**Its next step is a delivery**, stage 1. It waits on nothing. The user adopted it on 2026-12-29.

## What is wrong today

- **The certifier decides which verdicts of an earlier build still hold**, and keeps the notes that takes: about 1,190 lines for the one and 740 for the other (`curios-cert/src/recheck.rs`, `baseline.rs`, `certifier/reads.rs`; `curios-core/src/trace.rs`, `read_table.rs` and the records of `declarations.rs`). [The ticket of 2026-12-25](../../../xboard/tickets/admission/2026_12_25_a_judgment_that_compares_two_recursions_whole_is_recorded_as_reading_one_member_of_each_so_its_verdict_stands_over_an_edit_to_a_sibling/) stood there: a judgment that compared two recursions whole was noted as reading one member of each, so its verdict stood over an edit to a sibling.
- **`curios-core` holds a unit as it is stored**: a list whose items are restored from their bytes when they are read (`items.rs`, `item_run.rs`), 751 lines, and the order they are filed in (`order.rs`), 535. `curios-core` says of itself that it holds what a term is and nothing that judges one.
- **Judging needs none of it.** By reading at `c1f21e5a8a`, a judgment asks two things of a name, its signature and its body, through one owner (`curios-cert/src/certifier/globals.rs`), and reads the stored list nowhere else.

A line is counted where it is neither blank nor a comment, outside tests, by reading on 2026-12-27.

## Goal

The certifier judges one item at a time over a scope it is lent, and holds the names settled so far:

```rust
trait Scope {
    fn signature(&self, name: &Global) -> Option<Signature<'_>>;
    fn body(&self, name: &Global) -> Option<Body<'_>>;
}

impl Settled {
    fn judge(&mut self, item: &Item, scope: &dyn Scope, budget: u64) -> Result<Judged, Vec<Refusal>>;
    fn keep(&mut self, names: &[Global], reads: &Reads) -> Result<(), Refusal>;
}
```

`judge` answers a name not settled as unbound, without asking the scope, and refuses an item that declares a settled one. `keep` takes an earlier verdict, and refuses one that read a name not settled. `Judged` is the item as the certifier states it, with its totality, its vectors, how it applies its function parameters, and whether it withdrew an arm. A `Signature` answers all of that but the arm, with the type, the universes, the value's sort and the registry entry; the `Body` of a recursion's member is the whole recursion. The term a program closes with has no name and is judged by a function of its own.

Whoever lends the scope loads what is asked, notes what was asked over the answer it gave, and decides what need not be judged again. `curios-core` holds a term and a declaration, and no list of them.

## Settled

- **The note is made of the answer.** A lender that notes what it handed over cannot note less than was read.
- **An answer is lent by reference**, for as long as the judgment lasts. Two walks tell nodes apart by address, so an answer made afresh at each question is walked again: a cost, and no wrong verdict.
- **What stands is settled in one order, and the certifier holds it**, by names alone. Every read of every verdict, one kept as well as one made, names an item settled earlier. Without that, `a : P := b` kept and `b : P := a` made anew prove each other, and `P` may since have become `False`.
- **A refused item is lent as it is written**, as today, so later items are judged on their own, and it is marked refused: no verdict that read one is kept. An item that reads one stored after it finds it unbound, so the check of a cycle between items goes (`Reaching`, 95 lines), and the part inside one item stays.
- **No crate is new.** The reuse of verdicts goes to `curios-unit`, which already runs the certifier for the helpers. `curios-erase` stands beneath it, so it asks for a part's digest through a trait of its own.
- **How a term becomes bytes stays with the term**: Rust wants the mark beside the type, and no judgment runs it.

## Open

- **What asking through a trait costs.** Names are looked up often. Stage 1 begins by counting the asks over the library, and where the count is dear the certifier keeps an answer for the length of one judgment.
- **What `keep` asks of a small edit.** Asked of every kept verdict, it costs an edit the unit and not what the edit reached, against [a compile costs what it reads](../../design/compilation/a-compile-costs-what-it-reads.md). It is counted in stage 1, and either accepted or asked only of what the edit moved, which is then the lender's word.
- **Whether the plan goes past stage 3.** Stages 1 to 3 clear the certifier. Stages 4 and 5 clear `curios-core`, and touch every stage that reads a predecessor.
- **Where the list of declarations goes in stage 5.** The crate that lowers makes it and tells a declaration by its place in it, but `curios-surface` stands beneath that crate, and its reader and printer of Core name the list. Either they take plain items, or the list goes to `curios-surface`.
- **What the decisions say.** [Cached verdicts](../../design/soundness/cached-verdicts.md) holds that nothing outside the certifier computes any part of a verdict's key, and [a stored unit is a baseline](../../design/compilation/a-stored-unit-is-a-baseline-for-an-item-level-recompile.md) rejects a trace handed to the certifier. Nothing is handed to it here, but the everyday build then rests on code its trusted base does not name. Both are restated with stage 3, on the user's word.

## Stages

1. **The seam.** The walk of today becomes the first lender, still in `curios-cert`: for each item it calls `judge` or `keep`, and notes and digests its own answers. What it asks of a whole module before any item goes into `judge`. Check: every verdict and every stored byte is as before over the library and `programs/`, save records that note more; `curios-cert`'s tests of refused modules report as they do; the ticket's program is refused; the pair above is refused in both stored orders, and accepted where `b` is given another proof; and the cost is measured by `stored_prelude_measurements`.
2. **Erasure over the same scope.** It reads what stands through the trait, and names none of the certifier's records. Check: every erased form is as before.
3. **Keeping verdicts leaves the certifier**, for `curios-unit`, and what the helpers hand over with it. A second lender stays in `curios-cert`, a map of what was judged, which keeps no verdict: a step of the handoff judges the library through it from nothing, and holds the result to the images as filed. Check: that step fails over a forged record; `curios-cert` names no store, no digest and no earlier build.
4. **Ordering and assembling leave the elaborator**, for `curios-unit`, and what the elaborator reads of a predecessor is asked through a trait of its own. Check: a recompile makes what a whole build makes, over the edits `std_recompile_census` compiles.
5. **A unit's list of declarations leaves `curios-core`.** Check: the certifier's closure holds no list of them, counted.

## What it costs

- About 3,260 lines leave the certifier's closure and about 150 come in. Almost none are deleted, and no rule is shortened.
- The everyday build believes more code outside the trusted base than it does now, about 7,000 lines in place of 3,744. The library judged from nothing answers for it over the library, about 35 seconds on one processor. Over a user's own package nothing does, as nothing answers today for a verdict wrongly kept.
- `curios-elab`, `curios-erase` and `curios-surface` change what they read a unit by, and so do their tests.

## Verification and retirement

After each stage: the tests of every crate it touched, and the compiler's incremental and corpus tests. [The certifier's closure](201-the-certifiers-closure-holds-what-a-judgment-reads.md) lists `order.rs` and weighs `trace.rs` and the walk over a baseline: filing this takes those points out of it. When the last stage taken has landed, the seam is stated in `curios-cert/README.md`, what a build believes in `cached-verdicts.md`, and this file goes.
