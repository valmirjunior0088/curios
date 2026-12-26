# A compilation is a graph of item tasks

**Its next step is its retirement: every stage has landed.** A compile elaborates and certifies a unit's declarations one after another on one thread, though each waits on few others. So building a library, and a package heavy in proofs, takes the sum of its declarations' times, where its longest chain of declarations would do. A small program gains nothing here: its time is in the optimizers, [another specification's](303-the-optimizers-read-in-parallel-and-write-in-order.md) subject.

The goal is that threads finish declarations ahead of the walk that asks for them, and that a compile's units, verdicts and reports are the same bytes however many there are.

## What this builds on

- **A declaration is a function of what it reads** ([the decision](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md)): no identity, budget, cache or order flows from one declaration into another, so where and when one is elaborated is no part of what it is.
- **An attempt that reads an unfinished declaration is void already**, whatever it concluded, and is made again once what it needed has finished (`curios-elab/src/elaborate/module/demand.rs`, `Needs` in `curios-elab/src/context/needs.rs`). Which declarations are one recursion the same walk finds, their members in an order that follows no schedule (`curios-elab/src/elaborate/module/recursions.rs`).
- **The elaborator's walk takes what helpers finish**: the shelf (`curios-elab/src/shelf.rs`), what crosses on it and what the walk takes of it (`curios-elab/src/elaborate/module/demand/ahead.rs`), and the threads (`curios-unit/src/helpers.rs`). `curios` and the library's build start them (`Judging::with_helpers`, `helpers_here`), over a unit compiled whole and over an earlier version of itself.
- **The certifier's walk takes what helpers judge**, by [the rule a cabinet's records are taken by](../../design/soundness/cached-verdicts.md): what a walk is handed beside its module (`Alongside`), a walk in an order of its own (`certify_ahead`, both in `curios-cert/src/recheck.rs`), and the threads (`curios-unit/src/helpers/certifying.rs`).
- **A value is written, checked and restored as deep as it nests** ([`curios-archive`'s decision](../../../curios-archive/README.md#a-type-that-reaches-itself-is-walked-with-room-for-its-depth)), so any declaration a compile holds can cross as bytes.
- **Names cross threads**: qualifiers, symbols and anchors are interned once per process ([`curios-common`'s decision](../../../curios-common/README.md#qualifiers-and-symbols-are-interned-once-per-process)), and compare and hash by what they hold, so no order follows which thread met one first.
- **The instruments read every thread** ([`curios-profile`'s decision](../../../curios-profile/README.md#each-thread-counts-what-it-takes-while-someone-reads-and-a-program-installs-the-allocator)).

## Decided

**The walk stays the authority.** Each checker's walk runs as it does on one thread, in one state. Where it is about to make a declaration, it first asks a *shelf* whether a helper finished it. Every refusal, goal, cycle, lint, progress line and stored byte is the walk's own, so none of them can follow a schedule.

**A helper shares nothing.** It is a thread with a heap of its own: a context, a table of consed terms, and the scope and the lowered unit restored from the bytes they are stored as. It attempts one declaration at a time, over what others finished. No representation changes, and no term crosses a thread.

**Only an accepted declaration crosses**, as bytes: its items with their positions, its record of what it read, and what was concluded of it. One that is refused or holds a goal is left, and the walk makes it as if no helper had tried.

**Over a baseline the walk alone decides what is kept, and asks for what is to be made.** It asks for a declaration once it knows it is to make it: one lowered again, and one a part of whose reads has moved. One it keeps is on the shelf in the bytes the baseline holds it in, finished as one it made is, so no helper knows of a baseline, and none makes a declaration the walk may yet keep.

**A recursion its texts show is one task, and any other is the walk's to find.** Declarations whose texts reach one another are one recursion whatever they turn out to read, so a helper makes them as the one item they are. A cycle closed through a witness no text shows: its declarations wait for each other on the shelf, so no helper is handed one of them, and the walk that closes the cycle makes the recursion and leaves it on the shelf for every member.

**An attempt that is void asks for the declaration it needed first, and for no other.** It goes on past that read, so what it needs after it the attempt that stands may never read. Asked for, such a declaration would be settled before the lemmas are offered, or close a cycle and be tied into a recursion it is no part of, by what had finished when.

**Nobody waits for a declaration.** A helper that needs an unfinished one voids its attempt and queues the declaration again behind what it needs. The walk makes a declaration a helper is making as well, and is cut short where the helper finishes first: so no wait can close a cycle, and a declaration that is refused is refused as soon as the walk alone would refuse it. The certifier's walk does wait, for a helper that is judging the item it has come to: nothing in the certifier can cut a judgment short, and a helper waits for nobody while it judges, so the wait ends in what the walk would have spent.

**The prover's lemmas keep their order.** Helpers take the declarations of the prover's vocabulary first, and every other only once the walk has offered the lemmas, as the walk does itself.

**The certifier takes a helper's verdict as it takes a cabinet's**: where every part the verdict's record read digests as the walk settled it, by the certifier's own digest. No thread, queue or lock enters `curios-cert`.

**How many helpers there are is the product's to say, and never an input to a result.** `curios` and the library's build ask for as many as the machine has room for, at most eight threads with the walk's own; the browser and the fixtures ask for none, on the same code. None starts where a declaration's judgments are asked for, since the walk is what writes them. The walk starts alone, and helpers join it once it has gone on for what they cost to start and has more than that to go at its pace so far: a small unit pays nothing for them, and a unit of a few long proofs has them as a unit of many declarations has.

## Peers

**What worked.**

- **Hack** keeps its declarations serialized in memory its workers share, where two values under one key must be equivalent and a value that is missing is computed again ([`hh_shared.c`](https://github.com/facebook/hhvm/blob/master/hphp/hack/src/heap/hh_shared.c)). That is the shelf's contract.
- **Isabelle** checks proofs apart: a promised proof stands as an axiom with an explicit mark until a proof fulfils it, the promises in a well-founded order, and one join closes them all ([Wenzel, *Parallel Proof Checking in Isabelle/Isar*](https://www21.in.tum.de/~wenzelm/papers/parallel-isabelle.pdf)).
- **TypeScript 7** gives each of its checkers its own types and caches and shares none of them ([`checkerpool.go`](https://github.com/microsoft/typescript-go/blob/main/internal/compiler/checkerpool.go)).
- **Lean** elaborates theorem bodies in parallel since 4.19 ([its release notes](https://lean-lang.org/doc/reference/4.26.0/releases/v4.19.0/)), and **Rocq** checks opaque proofs in worker processes ([its manual](https://rocq-prover.org/doc/v9.1/refman/addendum/parallel-proof-processing.html)): both part a proof from its statement, where the work is independent by construction.

**What went wrong.**

- **rustc shares everything behind locks.** Its parallel front end is on by default on nightly since November 2026, three years after it was announced, and "the produced order of diagnostics might not be deterministic"; it "will likely not scale very well above ~8 threads" ([the announcement](https://blog.rust-lang.org/2026/11/16/enabling-parallel-frontend-on-nightly)). A query that waits on another worker's needs a deadlock detector ([the dev guide](https://rustc-dev-guide.rust-lang.org/parallel-rustc.html)).
- **Pyre's lock-free shared memory** was "super cool, but not very friendly to debug or easy to develop", in the words of its authors, whose next checker left it ([the Pyrefly talk](https://www.janestreet.com/tech-talks/pyrefly/)).
- **TypeScript 7 warns** that varying the number of its checkers may surface results that depend on order ([the announcement](https://devblogs.microsoft.com/typescript/announcing-typescript-7-0/)), and **mypy's** parallel mode requires an option its serial mode does not ([its command line](https://mypy.readthedocs.io/en/stable/command_line.html)): the count of workers became an input to the answer.
- **GHC's `-j`** stops scaling at a few cores on the tables every module writes, and separate processes scaled better ([GHC #9221](https://gitlab.haskell.org/ghc/ghc/issues/9221)).
- **An atomic count is paid by every term**: Kontroli measures 28.2% on one thread for its atomic terms on the HOL Light dataset ([Färber, CPP 2022](https://arxiv.org/pdf/2102.08766)), a workload and a representation that are not Curios's and supply no figure for it.

## Verification

- `/std` and the corpus compile to the same stored units and the same reports with no helper, one and many, under injected delays, with cold and warm cabinets. A difference is a finding, never a fixture update.
- No document quotes a speed before `helped_build_measurements` has a record.

## Rejected

- **Terms every thread shares**, by an atomic count or by Lean's mode bit: every cache, table and context of the elaborator is then made safe to share, and what a thread reads follows the schedule unless each read is guarded. What an atomic count costs is not the reason.
- **Rounds of a parallel iterator over the ready declarations**: each round waits for its slowest declaration. **Rayon as the pool**: a helper keeps one heap for the whole compile, so each would be one long task, which the standard library's scoped threads are already.
- **A second form of a finished declaration**, a kept one named by its place in a baseline each helper restores beside the unit: a helper would know which version it reads, and publish a declaration in two ways.
- **The certifier judging against facts the elaborator claims**, joined at the end: a new argument in the trusted base, where records in the order of what is read need none.
- **Processes, and a lock-free table**: a lock taken once a declaration is no contention, and threads of one process share the compiler's own images.
- **A helper that waits for another's declaration**, as rustc's and Salsa's queries do: a wait needs a deadlock detector, and an attempt made again needs none. **An elaborator's walk that waits for its helper**: a declaration the helper could not finish is then made twice over, one making after the other, and a slow refusal takes twice as long.
- **A least number of declarations for helpers to start at**: a hundred short declarations are done before a helper is ready, and a dozen long proofs are what helpers are for.
- **A signature published ahead of its body**: a declaration's signature is not final before its body, and what bounds a library's build is its heaviest declarations and not its chains. Two declarations that each read the other's signature ask for none: they are one recursion, made as one item.
- **Scheduling units rather than items**: the time is inside units.

## Non-goals

Erasure, the optimizers, which [the optimizers' specification](303-the-optimizers-read-in-parallel-and-write-in-order.md) reserves, and the emitter; running `format`, `check` or `test` over several files at once; a flag for the number of helpers; compiling across processes or machines; sharing cores with an outer build through a job server.

## Retirement

The decision and its rejections become a design decision in `documentation/design/compilation/`. *Cached verdicts* says that a record may come from a helper of the same compile. The documentation of `curios-wonder/src/server.rs`, *single-threaded by construction*, is restated, and so are the READMEs of the crates touched. Then this specification is deleted and no reference to its filename remains.
