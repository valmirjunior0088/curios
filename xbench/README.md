# xbench — where Curios's cost is, and whether it moved

The benchmark bench, and the owner of every measurement's record: `cargo xbench measure <MEASUREMENT>` takes a sitting and files it as the measurement's next record, `cargo xbench report <MEASUREMENT>` computes what its records say, and `cargo xbench sit <MEASUREMENT>` takes a measurement once and files no record, with `--profile <PATH>` writing the trace of the whole taking, which is read and never cited. One measurement is the bench's own, the cross-language measurement, `cross_language_measurements`: Curios and Rust on every workload of the corpus, held to the answers those workloads are known to have and timed, a run-once-every-never comparison for orientation — "Curios is ~Nx off Rust on integer loops" — and **not** a rigorous benchmark suite. Every other is a function of the bench's, which the runner takes by name. What the bench answers rigorously is whether a figure moved, by the method [A measured figure is counted where it can be, and gated only where it repeats](../documentation/design/a-measured-figure-is-counted-where-it-can-be-and-gated-only-where-it-repeats.md) states: a record holds everything its sitting was taken under, nothing derived from a reading is stored, and a comparison the records cannot justify is refused rather than drawn.

A record is a historical fact and cannot be re-run. That is what separates this crate from [`xboard`](../xboard/README.md), whose witnesses go to the checkers on every run and fail where they disagree with their ticket. Nothing here regresses; the bench fails only where a filed record is malformed.

## Run it

```text
xbench/
  src/main.rs                     the command line, and the records the build embeds
  src/measurements/               every measurement but the cross-language one, a module by subject, each named once
  src/                            what a record is and what it is taken under, the lines a measurement prints for one and the harness that prints them, the cross-language measurement, the runner, the report
  src/bin/twin.rs                 the runner `rust-wasm` runs under, on the engine the compiler embeds
  records/<measurement>/NN.toml   one record each, the file its sitting filed

../programs/
  lcg/ big_lcg/ trees/ chain/ churn/ walk/ spines/   the timed programs, one directory per workload
```

```sh
cargo xbench measure cross_language_measurements        # a sitting, filed as the measurement's next record
cargo xbench report cross_language_measurements         # every record of it, and what changed between them
cargo xbench report cross_language_measurements 00      # one record in full
cargo xbench measure launcher_guard_positive_control   # another measurement, by its name
cargo xbench report launcher_guard_positive_control    # its records, figure by figure
cargo xbench sit prelude_build_measurements                       # one taking, its readings printed and nothing filed
cargo xbench sit prelude_build_measurements --profile prelude.pftrace   # one taking, the trace of the sitting written
```

`measure` files the record itself, once the sitting has ended, under the next number of its measurement and never over a file that stands, so a sitting that fails files nothing; the build log, the agreement check and the live tables go to standard error.

A measurement is a function of the bench's, named once in [`src/measurements.rs`](src/measurements.rs), that names each figure through this crate's harness — [`read`](src/harness.rs), [`turn`](src/harness.rs) and [`phase`](src/harness.rs) — which prints each reading as a line under `xbench:`. A phase is a span the harness opens around a measurement's work, under the recorder: its time, its allocations and its looks are read off that span, as the spans inside it are, so each quantity is read one way. A set a measurement reports is read a member a figure of one, and a map a key a figure of its count, so a record holds the whole of a survey and two records compare it member by member. The runner sits the measurement in the bench's own executable as many times as its table entry's spread asks — five where a figure moves from run to run, a time, and two where every figure is a count that repeats — a group a process of its own, each a taking of `cargo xbench sit <MEASUREMENT>`, and files the figures those printed, each figure's readings by group.

Taking a sitting needs a checkout and `cargo`. `rust-wasm` runs under `twin`, the bench's own runner, which links the `wasmtime` `Cargo.lock` resolves for the compiler's own, so the WebAssembly comparison is between two compilers on one engine by construction, and a record names that engine for each. `measure` builds the runner beside the compiler, and the runner precompiles each twin once, so an execution spends a load and a run as `curios`'s self-contained executable does. Everything else is already here: `rustc` and the `wasm32-wasip2` target come from the workspace's own `rust-toolchain.toml`. There is no image and nothing to install.

## Contestants

| Contestant | What it is | What it tells you |
| --- | --- | --- |
| **Curios** | a self-contained executable, reading its size from its arguments | the subject |
| **Rust (Native)** | `rustc -O`, native | the ceiling |
| **Rust (WebAssembly)** | the same source, `--target wasm32-wasip2`, precompiled and run by `twin` on the engine the compiler embeds | what WebAssembly itself costs |

Rust (Native) against Rust (WebAssembly) is one source compiled two ways, so what separates them is WebAssembly's own cost, and what remains between Curios and Rust (WebAssembly) is Curios's.

On a workload that allocates, Rust (WebAssembly) is a **bound** and the report names it one. Rust manages linear memory while Curios delegates collection to the engine, so that gap holds Curios's codegen and the whole cost of having a collector at all, and no contestant separates them. A WebAssembly-GC peer would, and none is reachable: WASI passes its arguments through linear memory while WebAssembly-GC values live on the engine's heap, so every WebAssembly-GC toolchain targets a JavaScript host. Curios runs standalone only because [`curios-abi`](../curios-abi/README.md) is its own host boundary. That question is answered inside Curios instead, by counts and by arrangements of the collector — `chain_collection_decomposition` in `xbench/src/measurements/churn.rs` is where it lives.

## Workloads

Seven, one directory each, carrying the same program in Curios and in Rust. What each computes, its anchors and what its constants hold it to are [the corpus's to state](../programs/README.md).

What belongs here is the guarantee: before anything is timed, all three contestants are held to the answer each workload is known to have — at a small check size, and at the size it is timed at — and the run stops where one differs, so a mistranslation surfaces as a failed run rather than a wrong number.

## How a figure is read

A contestant is measured in **five groups of five executions**, one untimed round opening each group, with the contestants **interleaved round-robin inside a group** rather than run one at a time. Each execution is timed, from before its process starts to after it has been waited for.

- Within a group is iteration noise. Between the group medians is the **span**.
- A contestant's figure is the median of its group medians; its span is the least and greatest of them.
- Across two records, what is compared of times is **Curios over each Rust, group by group**: each group's Curios median over its Rust (Native) median, and over its Rust (WebAssembly) median, each read as a figure is.
- A difference is **proven only where two spans are disjoint**. Overlapping spans could have produced each other, so the report says `no difference proven`.
- Every figure is stated to the place of the first significant digit of its half-span, so no number claims a precision its span does not support.

Interleaving is what makes the ratio survive a disturbance: a compile elsewhere on the machine, a thermal ramp or a cache warming reaches all three contestants alike when they run adjacent in time, and unevenly when each runs to exhaustion in turn.

## When a comparison is refused

| Differs between two records | Times |
| --- | --- |
| `machine` | refused, naming it |
| `state` — governor, boost, SMT | refused, naming it |
| `pinned` — rustc's, Wasmtime's and Binaryen's versions | refused, naming it |
| a workload's size | that workload compared no further, naming both sizes on its row |
| `software` — kernel, microcode | compared |

Every other measurement has figures in other measures, each refused the same way, as its measure is gated (`Measure::gated`): bytes, allocations and an engine's collections across a pin alone, the standard library, the optimizer and the engine a pin builds each deciding theirs, and a count the compiler keeps of its own work — calls, looks, budget units, the bytes it alone emits, a sampled magnitude — across nothing. A refusal reaches only the unit it crosses, as [A measured figure is counted where it can be, and gated only where it repeats](../documentation/design/a-measured-figure-is-counted-where-it-can-be-and-gated-only-where-it-repeats.md) carries each: a machine and its arrangement move a time, and no count the compiler or a pinned build decides. Software is not gated because a patch that moves a figure moves Rust with Curios, and the ratio a comparison reads cancels it; gating on it would strand the record at every update for nothing.

Two records of such a measurement are compared figure by figure, a figure being its name and its measure: one only the later record holds is `new`, one only the earlier holds is `gone`, and one both read as a single value has no row and is counted in the line that closes the comparison, so a census of thousands of figures prints the ones that changed.

## Design

### A measurement is the bench's, and its record leaves it on standard output

**Decision.** A measurement is a function of this crate, named once in its table of measurements, that drives the compiler through its public entries and the test support a crate keeps for another's tests, as [`xboard`](../xboard/README.md) drives the checkers, and names its figures through this crate's harness, which prints each reading as a line under a fixed prefix; the code it measures keeps only its spans, each stage's owner opening one over its work, so a compile's stages are read off them (decided by the user on 2026-11-25). A check too long for the suite is a measurement too, and no ignored test beside its code: it reads the counts of what it compared, and what it finds apart either stops its sitting, so a record filed is the claim held, or is read a member a figure of one, so a record holds what differed. No step and no workflow sits one: a sitting is taken by hand (decided by the user on 2026-11-28). The runner refuses a sitting that reads no figure. One taking of a measurement is the bench's too: `cargo xbench sit` takes one once and files no record, and with `--profile` writes the trace of the whole taking where it is told, for Perfetto's readers, a profile being read and never cited (decided by the user on 2026-11-29; one command, a trace of every phase, on 2026-12-09). The runner takes it by name and sits it in the bench's own executable, the build `cargo xbench` made, a process of its own a group, each a taking of that command, five groups where a figure moves from run to run and two where every figure repeats, as the measurement's entry states and the sitting's figures hold, a figure of a measurement stated to repeat read once in each group and alike in both, and files what those processes printed as the measurement's next record, nothing where one fails.

**Rationale.** A measurement reaches its crate's test fixtures, not its private code, so the bench reaches what it did beside the code once those fixtures are the crate's test support, and one home holds every measurement, costs and surveys alike. Its record passes out of it as the lines it prints, as Go's benchmarks print [the Go benchmark format](https://go.googlesource.com/proposal/+/master/design/14313-benchmark-format.md) a reader files, so a run that fails files nothing and no path is spelled twice. A process is where what a run draws differs — its hash keys, its addresses, its restore of the prelude — so the span between groups is the span between processes, as [pyperf](https://pyperf.readthedocs.io/en/latest/run_benchmark.html) runs each of its readings' groups in a worker of its own; inside one, the harness turns the contestants a measurement compares round-robin, so no fixed order puts one always first. Five groups are the fewest whose ranks separate two records entirely, which a comparison of a figure that moves needs; a count that repeats needs only to be seen repeating, which two groups show, so a survey of counts sits two groups rather than five (decided by the user on 2026-11-25). A figure is compared only with records sat in its build, which a record states and the report gates on as it gates a pin, so the bench needs no build of its own: every group runs in the build `cargo xbench` made, which a taking by hand runs in too, and what a figure holds of its dependencies' checks every record of that build holds alike (decided by the user on 2026-12-09).

**Rejected.** A measurement as an ignored test beside its code: a test used as a tag, read through libtest's harness, with the bench's dependency in every crate holding one. A measurement running a binary it did not build — a `curios` the runner built beside the bench, as the language server's and the real host's measurements once did — whose figures are of whatever that binary was, and which no other measurement can share a phase with: the bench runs the language server on a thread of its own and writes the executables it times itself. A long check as an ignored test a step of the handoff runs, or a scheduled workflow: the library compiled whole a dozen times on every handoff, or a job that runs with no one asking. A measurement as an example or a bench target beside its code: the same exposure of fixtures as the bench needs, and a binary each linking the whole compiler. Every measurement driving the shipped binary over `--profile`, rustc-perf's shape: the costs a scripted host or a skipped Binaryen reads, and every survey of structure, cannot reach it, which would leave measurements two homes; it stays open as an addition for the product's own costs. Costs in the bench and surveys beside their code, one concept in two homes. A record written to a file by the measurement, its path spelled in the harness and the runner and a failed run's predecessor filed as its own. Every group taken in one process, whose span never sees a second process's draws. The bench built again in release for a sitting: a second build of everything it links, which a taking by hand does not share, for figures a record compares only with records of its own build. A taking that writes a trace as a command of its own beside the one that writes none.

### The harness is the bench's own

**Decision.** The record, the lines a measurement prints for one and the harness that prints them are modules of this crate's binary, beside the measurements that call them and the runner and the report that read them back. The harness reads the instruments through `curios-profile`'s recorder, which hands each record to a sink of the harness's own as it is recorded, summing what the measurements read: a phase is a span the harness opens over a measurement's work, its time, allocations and the tallies it names read off what the recorder handed it while the phase ran as every span's are, its peak above what was live as it began (decided by the user on 2026-11-25), and no stream stands between, a taking being one recording from its beginning to its end, whose trace carries every tally the taking hands, as a profile of the command line does (2026-12-09).

**Rationale.** The method — groups, an untimed round opening each, contestants turned round-robin — is the cross-language measurement's already, and a figure is what a record holds, so the writer and the reader of the lines are one crate; with every measurement the bench's, nothing outside it calls the harness, so it needs no library. Recording stays `curios-profile`'s, a crate the compiler ships, which holds nothing only a measurement calls, and summing is the bench's, the one consumer that sums: it sums what its measurements read and nothing more, so a figure here is one a record holds, and any other question is asked of the stream a profile files. A time, an allocation and a look are read off what the recorder handed it and nowhere else, so each quantity is read one way.

**Rejected.** The harness in `curios-profile`, which states the cross-language measurement's method a second time or takes it from the bench that applies it, and compiles what measurements alone call into a crate the compiler ships. The harness as a library of this crate, which the crates holding measurements took as a dev-dependency while measurements lived beside their code, its dependencies with it into their test builds. A clock of the harness's own beside the recorder's, a second way to read a time. A recorder for each phase: a trace is one recorder's, its clock, its tracks and its counters, so a taking of several phases could write none, and each phase's peak would stand on whatever the phases before it held. Every phase reading every tally its taking hands: a measurement's figures would follow what a profile carries, and a tally counted a thread reads nothing of a phase whose work runs on another. A phase recorded into a stream kept in memory and folded back in the same process: a writer and a reader of one format between records the harness already held and their sums, and a fold in the compiler's crate kept for the bench alone.

### A record holds what it was taken under, and nothing derived from it

**Decision.** A record holds the version of the compiler it is about, the machine, that machine's arrangement, the tool pins, and each figure of its sitting: its name within its measurement, the measure it is counted in, the size it was taken at, and every reading in the order it was taken. It holds no median, span, ratio or percentage: the report computes each when it is asked. It names no commit: a sitting measures the tree it is taken in, committed or not, the record is committed with that tree, and the commit that files it is the compiler it is about. Ten were filed later than that, and the commit each was sat at is here alone: `cross_language_measurements` 00 to 07 at `2b9e45bca`, `e6fcc2989`, `9c543476a`, `a819aab3e`, `ee927404f`, `ab7d24f14`, `753016eb3` and `d5594add4`, `growth_slopes` 01 at `a6ac3aa7b` and `std_recompile_reproduction` 01 at `e3cee24cf`. A document cites a record by its measurement and its number.

**Rationale.** A figure whose conditions are not recorded cannot be repeated, and a ratio across two such figures cannot be wrong, because nothing says what it is a ratio of. Keeping the samples rather than a summary of them is what lets the span — and so the whole question of whether anything moved — be computed at all.

**Rejected.** The commit checked out as the sitting was taken, written into the record: it is the tree measured only where nothing was changed, it names nothing once a rebase rewrites it, and the history of the record's own file says it already. Refusing a sitting over a changed tree, which keeps that name true and leaves a change and the figure it moved two commits. A record of a measurement beside its code in a format of its own beside the cross-language measurement's, two shapes of record and two readers. The machine as a sentence written after the fact: nothing holds it to the sitting and nothing can compare two of them. A mean and a standard deviation over one batch: five samples summarised that way cannot tell a one percent move from nothing, and stating a ratio from them claims a precision the measurement does not have. Sizes read from the cross-language measurement at print time rather than from the record: changing a workload's size would silently relabel what every earlier record measured.

### A record is a file the build embeds

**Decision.** A record is `records/<measurement>/<NN>.toml`, the file its sitting filed, its directory naming the measurement it is a sitting of: the day as a TOML local date, every reading an integer of its measure, whole microseconds for a time, the build of the bench it was sat in as Cargo names its profile, and the pins and the figures as arrays in the order they were taken. The build embeds every file there, a measurement a directory, in the order of its number, and refuses a name that is not the next number of its measurement's, and a test holds each file to what its sitting files of the record it holds.

**Rationale.** A record is data, and a record kept as code is read by Rust alone: a field added rewrote every record, and each was listed by hand. A microsecond is an integer, so the record is exact where a decimal millisecond is a float a reader parses again, and TOML refuses a day its month does not have, which a date type of the bench's own held before. Embedding keeps a binary built at one commit reporting that commit's records. The measurement is its directory's name alone, so no path is spelled twice.

**Rejected.** A record as a Rust module, for the reasons above. Reading the directory where the bench runs, under which a binary built at one commit reports another's records. A sitting printed for a redirect to file, which leaves a file cut short where the sitting fails. The TOML printer's pretty form, which lays a nested array out unevenly where the plain form puts a group's samples on one line.

### A difference is proven only where two spans are disjoint

**Decision.** The span between group medians is the bar, and a movement under it is `no difference proven` rather than a number.

**Rationale.** It is the one standard that needs no judgement of ours, because the sitting measured it rather than asserting it. It assumes nothing about how wall-clock samples are distributed — they are skewed and serially correlated, so a test assuming otherwise over-claims — and it errs toward missing a real movement rather than announcing one, since a single bad batch widens a span and hides a change.

**Rejected.** A threshold written by hand, "ignore moves under two percent": a number someone believed, where the machine can measure the real one. Student's t over the samples, as `ministat` does: the samples are not independent and not normal, and the assumption buys a confidence level to argue about rather than an answer. Two groups rather than five: the span would be a single difference between two numbers instead of an estimate of one.

### A movement is read against each Rust

**Decision.** Across two records the report compares Curios's time over each Rust's, taken group by group — each group's Curios median over that group's Rust (Native) median, and over its Rust (WebAssembly) median, a table each — and a movement is proven where the two records' spans of that ratio are disjoint. A record's own tables read every contestant against both.

**Rationale.** The contestants run interleaved inside a group, so what moves the machine during a group or between two sittings — a kernel update, a thermal state, something else running — reaches both and cancels in the ratio, where Curios's time alone would carry it as a movement of the compiler. The bench this one replaces asked of every sitting, by hand in prose, whether the controls held still; the ratio answers that in the figure itself, on every workload, with nothing left for a person to remember to apply. The two ratios read two things: against Rust (Native), how far Curios stands from the ceiling, and against Rust (WebAssembly), on the engine Curios runs on, how far the code Curios emits stands from a WebAssembly compiler's, which a change of the engine moves for both alike and so leaves still.

**Rejected.** Curios's time alone, which reports a movement of the machine as one of the compiler. Rust (Native) alone, which reads a change of the engine as one of Curios's code. Drawing no figure for a workload whose Rust moved past its span: it leaves the workload without a verdict, and a Rust span wide enough to hold still hides a shift that moved Curios with it. Reporting the movement with a caveat beside it: a caveat is read after the number, and the number is what gets quoted.

### The contestants are Curios and Rust, compiled two ways

**Decision.** Three outputs, from two sources.

**Rationale.** Those two carry every cross-language argument a record of the measurement makes: a Curios figure is read against what WebAssembly costs Rust, and needs no third language. Every other contestant is a toolchain to install and keep steady, for a row no argument reads.

**Rejected.** Seven contestants: five never entered an argument, two were the noisiest rows in the harness, and one of them alone required an emulated build stage. A peer kept for the occasional finding that the paradigm is not the excuse — that is an investigation, run once and filed, not a toolchain installed forever.

### The bench runs where it is, and there is no image

**Decision.** `cargo xbench measure` runs on the host. The platform is recorded rather than standardised.

**Rationale.** With three contestants, the engine the bench's own runner, the image would install nothing, and it never made the platform uniform in any case — a container shares the host's kernel, CPU and governor. What makes two records comparable is the protocol each carries, which a container is not.

**Rejected.** The kitchen-sink image: it existed for the five contestants that are gone. Pinning the timed processes to one core: core 0 is the one interrupts favour, and holding one core while the rest of the machine runs free invites interference rather than excluding it.
