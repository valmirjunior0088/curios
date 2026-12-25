# A compilation is a graph of item tasks

**Its next step is stage 1, a delivery nothing holds back.** A compile elaborates and certifies a unit's declarations one after another on one thread, though each waits on few others. So building a library, and a package heavy in proofs, takes the sum of its declarations' times, where its longest chain of declarations would do. A small program gains nothing here: its time is in the optimizers, [another specification's](303-the-optimizers-read-in-parallel-and-write-in-order.md) subject.

The goal is that threads finish declarations ahead of the walk that asks for them, and that a compile's units, verdicts and reports are the same bytes however many there are.

## What this builds on

- **A declaration is a function of what it reads** ([the decision](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md)): no identity, budget, cache or order flows from one declaration into another, so where and when one is elaborated is no part of what it is.
- **An attempt that reads an unfinished declaration is void already**, whatever it concluded, and is made again once what it needed has finished (`curios-elab/src/elaborate/module/demand.rs`, `Needs` in `curios-elab/src/context/needs.rs`).
- **A finished declaration has a form as bytes already**, its items and a record of what it read, and each checker's walk has one place where it takes such a record in place of its own work: `Demand::adopted` for the elaborator, `stored` and `take` for the certifier (`curios-cert/src/recheck.rs`), under [the rule a cabinet's records are taken by](../../design/soundness/cached-verdicts.md).
- **Names cross threads**: qualifiers, symbols and anchors are interned once per process ([`curios-common`'s decision](../../../curios-common/README.md#qualifiers-and-symbols-are-interned-once-per-process)), and compare and hash by what they hold, so no order follows which thread met one first.
- **The instruments read every thread** ([`curios-profile`'s decision](../../../curios-profile/README.md#each-thread-counts-what-it-takes-while-someone-reads-and-a-program-installs-the-allocator)).

## Decided

**The walk stays the authority.** Each checker's walk runs as it does on one thread, in one state. Where it is about to make a declaration, it first asks a *shelf* whether a helper finished it. Every refusal, goal, cycle, lint, progress line and stored byte is the walk's own, so none of them can follow a schedule.

**A helper shares nothing.** It is a thread with a heap of its own: a context, a table of consed terms, and the scope and the lowered unit restored from the bytes they are stored as. It attempts one declaration at a time, over what others finished. No representation changes, and no term crosses a thread.

**Only an accepted declaration crosses**, as bytes: its items with their positions, its record of what it read, and what was concluded of it. One that is refused, holds a goal or stands on a cycle is left, and the walk makes it as if no helper had tried.

**A helper waits for no declaration, and the walk may wait for a helper.** A helper that needs an unfinished declaration voids its attempt and queues the declaration again behind what it needs. The walk waits only for a declaration a helper is making, which ends without asking anything of the walk, so no wait can close a cycle.

**The prover's lemmas keep their order.** Helpers take the declarations of the prover's vocabulary first, and every other only once the walk has offered the lemmas, as the walk does itself.

**The certifier takes a helper's verdict as it takes a cabinet's**: where every part the verdict's record read digests as the walk settled it, by the certifier's own digest. No thread, queue or lock enters `curios-cert`.

**How many helpers there are is the product's to say, and never an input to a result.** `curios` and the library's build start them where enough declarations wait, at most eight threads with the walk's own and never more than the machine has; the browser and the fixtures start none, on the same code. None starts where a declaration's judgments are asked for, since the walk is what writes them.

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

## Stages

Each leaves the tree whole.

1. **A deep term crosses as bytes.** A `Term` (`curios-core/src/term.rs`) and a `Lowered` (`curios-surface/src/lowered.rs`) are archived through the field that holds their node, so rkyv's derived code calls itself a level of the term at each of `to_bytes`, `access`, `from_bytes` and `deserialize` (`curios-archive/src/serialize.rs`) and at `Pooled::restore`, with no bracket, where [depth is bought with stack](../../design/compilation/depth-is-bought-with-stack-not-with-hand-rolled-frames.md). Today a package whose library nests a call 20,000 deep overflows the stack as it is stored, while the same levels check from standard input, where nothing is stored; with helpers, that program would overflow too. An adapter at the field `#[archived_recursive]` marks writes, checks and restores it inside a bracket that `curios-archive` states as a trait and `curios-common` fills with `recurse`. The check is reached through the archived type the adapter names, whose `CheckBytes` is an `unsafe impl` that calls the derived check and nothing else. Check: a `Term` and a `Lowered` of 20,000 levels, each written, checked and restored on a test thread; the package above builds; the prelude's images are byte for byte what they were.
2. **The elaborator's helpers.** The shelf is a queue over declaration numbers and bytes, under one mutex and one condition variable: what is ready, claimed, finished or left, and what each voided attempt needed. The walk asks it where it asks a cabinet, and puts there what it makes itself. A declaration taken from a helper registers its witnesses at their keys. The threads are hosted in `curios-unit`, the lowest crate that `curios-pipeline` and `curios-prelude-build` both stand on. Check: `/std` and the corpus in `programs/` stored alike with no helper, one and several, under injected delays; a refusal of the elaborator, of the certifier and of erasure, a goal and a cycle, each worded and placed alike.
3. **The products start helpers.** `Judging` (`curios-pipeline/src/judging.rs`) states how many may start, none by default, and `curios` and the library's build ask for them where enough declarations wait. A measurement of the bench takes the library's build by the number of helpers: time, processor time and peak memory. Check: stage 2's comparison through the command line, over cold and warm cabinets; a program of `hello_world`'s size starts none.
4. **The certifier's helpers.** The certifier's walk is handed records to take with or without a baseline, where today they come only inside `CertifiedBaseline`. Helpers judge items in the order of what they read. Check: every verdict, mark and stored byte alike; a helper's verdict whose reads moved is not taken; the soundness board answers as before. A change to what the certifier admits stops the stage.
5. **A recompile hands helpers what its edit reached.** The baseline crosses as its stored bytes; a declaration lowered again is queued at once, and one that only read such a declaration once the walk finds that a read of it moved. Check: the `incremental_*` suites of `curios-pipeline` with helpers. Where a wide edit to `/std` leaves helpers idle, the stage is dropped and what it showed is filed.

## Verification

- `/std` and the corpus compile to the same stored units and the same reports with no helper, one and many, under injected delays, with cold and warm cabinets. A difference is a finding, never a fixture update.
- No document quotes a speed before the measurement of stage 3 has a record.

## Rejected

- **Terms every thread shares**, by an atomic count or by Lean's mode bit: every cache, table and context of the elaborator is then made safe to share, and what a thread reads follows the schedule unless each read is guarded. What an atomic count costs is not the reason.
- **Rounds of a parallel iterator over the ready declarations**: each round waits for its slowest declaration. **Rayon as the pool**: a helper keeps one heap for the whole compile, so each would be one long task, which the standard library's scoped threads are already.
- **The certifier judging against facts the elaborator claims**, joined at the end: a new argument in the trusted base, where records in the order of what is read need none.
- **Processes, and a lock-free table**: a lock taken once a declaration is no contention, and threads of one process share the compiler's own images.
- **A helper that waits for another's declaration**, as rustc's and Salsa's queries do: a wait needs a deadlock detector, and an attempt made again needs none.
- **A signature published ahead of its body**: a declaration's signature is not final before its body, and what bounds a library's build is its heaviest declarations and not its chains. Two declarations that each read the other's signature ask for none: they are one recursion, made as one item.
- **Scheduling units rather than items**: the time is inside units.

## Non-goals

Erasure, the optimizers, which [the optimizers' specification](303-the-optimizers-read-in-parallel-and-write-in-order.md) reserves, and the emitter; running `format`, `check` or `test` over several files at once; a flag for the number of helpers; compiling across processes or machines; sharing cores with an outer build through a job server.

## Retirement

The decision and its rejections become a design decision in `documentation/design/compilation/`. *Cached verdicts* says that a record may come from a helper of the same compile. The documentation of `curios-wonder/src/server.rs`, *single-threaded by construction*, is restated, and so are the READMEs of the crates touched. Then this specification is deleted and no reference to its filename remains.
