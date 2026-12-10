# The certifier's closure holds what a judgment reads

**Adopted, and not refined yet.** What Curios trusts is `curios-cert`'s dependency closure ([`curios-cert`'s README](../../../curios-cert/README.md)), so every line in it is a line a reader of the trusted base reads, if only to learn that no judgment reaches it, and a crate that enters it for one name brings the rest of itself and its dependencies. The closure sheds what no judgment reads, and what stays is held so that a slip of the hand does not reach a verdict. A review of its eleven workspace crates, begun on 2026-12-10 and still reading, states here what it finds; the user adopted it the same day.

**Its next step is a bounded investigation**: the review's remaining reading, listed under *Where the reading stands*. It ends when each crate is read whole and each point below is a stage of this specification, an entry of a findings file, or dropped with its reason. No stage is drawn before the user has settled its point.

## What is wrong today

At `3d5ab2a5a`. A line is counted where it is neither blank nor a `//` comment, in the files `git ls-files <crate>/src` lists outside `tests.rs`, a `tests` directory, a name ending `_tests.rs` and `test_support`:

| Crate | Lines | Files | Takes of the workspace | Takes of others |
| --- | --- | --- | --- | --- |
| `curios-core` | 25,251 | 67 | `abi`, `algebra`, `archive`, `common`, `num`, `tracing` | |
| `curios-cert` | 12,344 | 25 | `analysis`, `archive`, `common`, `core`, `num`, `tracing` | |
| `curios-analysis` | 10,154 | 25 | `algebra`, `archive`, `common`, `core`, `num`, `tracing` | |
| `curios-common` | 3,771 | 30 | `archive`, `unicode` | `sha2`, `stacker` |
| `curios-algebra` | 3,020 | 18 | `num` | |
| `curios-abi` | 1,458 | 7 | `archive` | |
| `curios-num` | 1,443 | 8 | `archive` | `num-bigint`, `num-traits` |
| `curios-unicode` | 408 | 4 | | |
| `curios-archive` | 391 | 6 | `archive-derive` | `rkyv` |
| `curios-archive-derive` | 167 | 1 | | |
| `curios-tracing` | 51 | 1 | | `tracing` |

That is 58,458 lines in eleven crates, and thirty-five crates of others beneath them. None of the eleven writes `unsafe`, and the closure holds one lint waiver, in `curios-core/src/order.rs`.

### Code the closure links and no judgment reads

- **The host's half of `curios-abi`**, which [`curios-cert`'s README](../../../curios-cert/README.md) counts among the crates that "serialize and time rather than decide". `curios-core` takes five names of it, `ForeignFunction`, `WireType`, `WireResults`, `WireReturn` and `ResultShape`, what a `foreign` declaration's signature is, all of `host/store.rs`. The rest is the host's side of the boundary: `host/crossing.rs`, how a value is encoded across it and a reply awaited; `host/ops.rs`, the host's operations; `host/types.rs`, a handle over `Arc<dyn Any + Send + Sync>` and what an operation answers; and `codes.rs`. `store.rs` is 632 of the crate's 2,124 lines outside its tests.

- **The front end's half of `curios-common`, and `curios-unicode` whole.** No trusted crate imports a name from `span.rs`, `style.rs`, `arena.rs`, `once_map.rs`, `keyword.rs`, `source_name.rs`, `staged.rs`, `series.rs` or `lineage.rs`, 1,465 of the crate's 5,130 lines outside its tests. `curios-unicode` is reached through two files alone: `span.rs`, for a report's columns, and `qualifier.rs`, where the rule of what an identifier may spell sits beside `Qualifier`. That rule's callers are `curios-surface`, `curios-package`, `curios-module`, `curios-parse`, `curios-wonder` and `source_name.rs`; no trusted crate calls it. So the Unicode Character Database's tables are linked into the certifier for the lexer's sake. [`curios-common`'s README](../../../curios-common/README.md) keeps the rule there because "a segment's legality is a property of the identity" and one statement must stand below `curios-surface` and `curios-package` both; no constructor of `Qualifier` asks the rule, so it is its callers', and a crate below those two that the certifier does not link keeps the one statement. [`curios-cert`'s README](../../../curios-cert/README.md) names `curios-unicode` in the closure as taken "to class the characters of a name and to measure those of a report", and a judgment does neither.

- **What the stages share, kept in `curios-core`.** By each module's own opening, these serve the lowering, the elaborator, a report or a recompile, and neither `curios-cert` nor `curios-analysis` names what they export: `lexicon.rs`, what a report spells a unit's names by; `unread.rs`, the written sites no name reads, which the binder lints are decided from; `unresolved.rs`, a name that did not resolve, with the suggestion a report makes for it; `concept.rs`, what resolution needs of a concept beyond its record; the keys of `witness.rs`, which resolution reads, beside the `WitnessId` a name holds; and `order.rs`, the order a module's items are stored in, which the certifier's walk does not compute. They are 1,427 lines. `extent.rs`, `notation.rs`, `hearing.rs` and `trace.rs` stand between: the certifier writes its judgments through the hearing and keeps its reads in a record of `trace.rs`. A concept's entry rides in the item that declares it (`Nominal::Concept`), so what an item holds and what the certifier reads of it part there. [`curios-core`'s README](../../../curios-core/README.md) keeps the lexicon there as "data kept with the unit"; what it argues and what it turns down is where the printer lives, and nothing in it says why the unit's own crate could not keep the data.

- **The elaborator's record of a metavariable's birth, kept on the node.** `Metavar` holds an `origin` beside its id and its spine (`curios-core/src/term/shape.rs`): a silent hole or a written goal, which the lowering writes, or a lambda's domain, an inserted implicit or a witness, which the elaborator makes. An inserted implicit's origin names the slot it fills by an `ArgumentSite` and a `CalleeId`, "the identity a report names" (`names.rs`), one case of which is an infix operator. The equality and the hash of two metavariables read the origin beside the id, and the elaborator keeps an entry a metavariable already. The certifier refuses a metavariable wherever it meets one, so none of this reaches a verdict; it is the report's vocabulary inside the shared term type. [`curios-core`'s README](../../../curios-core/README.md) holds a metavariable Core's, as its peers' terms hold theirs, and says nothing of the origin. Not known: whether one id is ever born at two origins, and which reader takes an origin off a node with no store in hand.

### What nothing reaches

- **A mode of the traversal driver no walk is made in.** `Visit::rewriting_universes_shared` (`curios-core/src/scope.rs`) is a public constructor nothing in the workspace calls, tests included, and it is the one maker of `Mode::RewritingUniverses`, which the driver keeps three arms for. Read off every tracked Rust file: among the public and private items of the closure's crates, it is the only one production names at its declaration alone that no test names either. The others so named are what [the workspace's findings](../000-findings.md) already list as called by tests alone.

### An evaluator the certifier may not need, and its switch

- **The closed machine.** `curios-core/src/machine.rs`, 1,262 lines, evaluates a closed term on a stack of its own, a second evaluator beside each checker's reduction that both run. [`curios-cert`'s README](../../../curios-cert/README.md) leaves its place in the certifier open: "If the strategy alone certifies `/std` within the budget every item has, the machine leaves the certifier's path; if not, it stays a trusted evaluator." That reading has not been taken.

- **Its switch is turned off by one test fixture.** `Certifier::machine` is `true` wherever a certifier is made and `false` in `strategy_certifier` alone (`curios-cert/src/certifier/whnf/test_support.rs`), and `machine_admissible` reads it at every weak-head reduction of a closed term: the trusted base branching on a value no compile sets, as `Memos::enabled` did.

### What a slip of the hand reaches

- **`Natural` exports operators that panic beside the checked forms of the same name.** `-`, `/` and `%` forward to `num-bigint`'s, which panic on an underflow and on a zero divisor (`binary_op!`, `curios-num/src/natural.rs`); the carrier's `monus`, `div` and `rem` answer the monus and a `ScalarTrap`. So `a.div(&b)` is checked and `a / &b` is not, in the crate every constant folder shares; `Integer` exports no `/` or `%`. A panic refuses, so no verdict is wrong by it.

- **A foreign call's row is compared by its name alone.** `ForeignFunction`'s equality and hash read `name` (`curios-abi/src/host/store.rs`), `Subterm::Foreign` derives its own over the row it holds, and the certifier types a call off that row (`foreign_signature`, `curios-cert/src/certifier/infer.rs`), remembering a typing by the term's equality. So two calls under one import name with two signatures are one term to every table. What keeps them from meeting is an assertion in `ForeignStore::register`, one row a name; nothing found puts two before the certifier.

- **The supply of fresh identities can be copied and started over by anyone who holds it.** `Entropy` derives `Clone` and `PartialEq` and offers `reset` (`curios-common/src/entropy.rs`), each a way to hand one identity out twice. The certifier's own use is sound as read: a local enters its context through two doors, each raising the counter past it (`Spend::reserve`), and the counter starts over a declaration with every open local reserved again.

### What the text says that the code no longer does

- **The certifier's typing names two refused forms the term language no longer holds.** `curios-cert/src/certifier/infer.rs` opens with "Three term forms are elaboration-only — a metavariable, an unresolved infix operator, and a polymorphic numeric literal". `Subterm` has nineteen kinds and the certifier refuses one as `Error::NotCore`, the metavariable; no type of `curios-core`, `curios-cert` or `curios-analysis` spells the other two.

### What a stored value costs

- **A window of a byte buffer is stored as the whole buffer.** `Binary` archives its buffer by value beside the window's offset and length (`OwnedBuffer`, `curios-num/src/archive.rs`), as that module says, while its equality and its hash read the window alone. Two equal values, one a window and one owning its bytes, are stored as different bytes, and a buffer many windows read is written once for each. How much of the prelude's images that is has not been counted.

### Crates of others that could leave

- **`stacker`, with `psm`**, which grows the native stack for a walk whose depth is its data's (`recurse`, `grown`, `curios-common/src/recurse.rs`). `psm` switches stacks in assembly. Without it a walk keeps frames of its own, which [Depth is bought with stack, not with hand-rolled frames](../../design/compilation/depth-is-bought-with-stack-not-with-hand-rolled-frames.md) turns down, or a stage runs on a thread spawned with a large stack, where depth has a ceiling.

- **`tracing`, with three crates beneath it**, which the closure links for instrumentation alone: `curios-tracing` is 51 lines of macros over it, written in 29 files of `curios-core`, `curios-cert` and `curios-analysis`, and a site evaluates nothing unless a recorder listens. Leaving it takes a facility of the workspace's own, which is more code to trust, or instrumentation behind a feature, which makes the certifier tested another than the one shipped.

## Beside it

[The trusted base computes, and the library proves](../arithmetic/102-the-trusted-base-computes-and-the-library-proves.md) takes the carriers' laws out of both conversions, and with them `curios-algebra`, the normal forms and atoms of `curios-core`, and the classing and law steps of `curios-analysis`. [Totality grades no call by a summary its callee publishes](201-totality-grades-no-call-by-a-summary-its-callee-publishes.md) and [A step both checkers take alike is stated once](202-a-step-both-checkers-take-alike-is-stated-once.md) own theirs. This specification names nothing of what those remove, and a defect met on their ground is filed as any finding is.

## Where the reading stands

Read whole: `curios-archive` and its derive, whose every entry is the checked one; `curios-tracing`; `curios-num` but for `floating.rs` past its rounding; and of `curios-common`, the persistent maps, the digest, `Keyed`, `recurse`, `Entropy`, the interner, `Symbol` and the search for strongly connected components. Of `curios-cert`, the budget and the context's doors, and how a verdict is taken from a cabinet's record: the record's input is held to the item's identity and each part it read to the digest it had. Of `curios-core`, a term's node, its equality, its hash and its drop, and a scope's closing, opening and consing, whose key holds each binder's labels, the mark that it binds a proof among them. Of `curios-abi`, the signature's half, where the cut between a row and its carriers runs through `host/store.rs`. Of `curios-analysis`, the seam (`Driver`, `Judge`). Still to read: the syntax registry and the small modules of `curios-common`, `curios-unicode`, and the bulk of `curios-core`, `curios-analysis` and `curios-cert` outside what the specifications above remove.

## Peers

- **Where the boundary is drawn.** HOL Light's kernel is one file, `fusion.ml`, "the complete HOL kernel of types, terms and theorems" ([source](https://sources.debian.org/src/hol-light/20120602-1/fusion.ml)), which a verified port restates in about five hundred lines of CakeML ([Myreen, Owens and Kumar](https://www.cl.cam.ac.uk/~mom22/talks/2013-itp-verified-hol.pdf)) and Stateless HOL splits into a core without state and the state beside it ([Wiedijk](https://arxiv.org/abs/1103.3322)). Rocq's is a directory with two libraries of utilities beneath it: its users count `kernel`, `lib` and `clib` as the trusted base, with whatever builds the checker, and say that "since the checker and the kernel have been merged, it's harder to get an idea of what really constitutes the TCB" ([Coq Discourse](https://coq.discourse.group/t/coq-trusted-kernel-code-size/1012)). That is this closure's shape: a checker over a foundation it shares with every other stage. Metamath Zero keeps its verifier apart from its front end and counts the specification the verifier is proved against as trusted with it ([Carneiro](https://arxiv.org/abs/1910.10703)).

- **What an object file is trusted for.** A Lean 4 `.olean` and a Rocq `.vo` are believed as loaded, and a checker run apart replays them: `lean4checker` "replays the environment" of a module and "checks that the kernel accepts every declaration" ([lean4checker](https://github.com/leanprover/lean4checker)), and `rocqchk` is "the standalone checker of compiled libraries" ([rocqchk(1)](https://man.archlinux.org/man/rocqchk.1.en)). Lean's developers count the loading of an `.olean` inside the trust boundary, a crafted file being a way past the replay ([Zulip](https://leanprover-community.github.io/archive/stream/270676-lean4/topic/SafeVerify-passing.20kernel.20soundness.20exploit.html)). Neither kernel decides which earlier verdicts stand. Here the certifier does: its walk over a baseline, the verdicts it adopts and the ones it takes from a cabinet's record are about three thousand of `curios-cert`'s lines, as [Cached verdicts](../../design/soundness/cached-verdicts.md) decides.

- **A second checker.** Lean 4 has two external checkers of six to eight thousand lines each, `lean4lean` and `nanoda_lib` ([Zulip](https://leanprover-community.github.io/archive/stream/113488-general/topic/Trusted.20codebase.20size.html)); Lean4Lean is written in Lean, runs between a fifth and a half slower than the kernel, and says of itself that it shares the kernel's design and so some of its faults ([Carneiro](https://arxiv.org/abs/2403.14064)). The published sizes of Lean 4's own kernel disagree, and none is repeated here. Curios's certifier is itself the second checker of the elaborator, and nothing checks the certifier again.

- **The elaborator's node in the term language.** Lean 4's `Expr` holds a metavariable by its identity alone, `mvar : MVarId → Expr` ([Metaprogramming in Lean 4](https://leanprover-community.github.io/lean4-metaprogramming-book/main/03_expressions.html)), and what is known of one, its type, its context and its kind, is kept in the elaborator's own context ([`MetavarContext`](https://lean-lang.org/doc/api/Lean/MetavarContext.html)). `Metavar` here holds its origin beside its identity.

## Open

- **Where the shared vocabulary goes.** What the stages share and no judgment reads could be a crate above `curios-core` and beside `curios-cert`, and the front end's foundation one beside `curios-common`: two crates added, to be weighed against moving each module to the one stage that makes it.

- **Whether the strategy alone certifies `/std`**, each item within its budget, with the closed machine off: the reading `curios-cert`'s README asks for, taken in a scratch tree by the prelude's build, with the items that run out and the walk's units beside the machine's.

- **Whether a restored unit is checked again by anything.** A stored unit's terms are validated as bytes and trusted as terms, as an `.olean` and a `.vo` are; Lean 4 and Rocq each ship a checker that replays them.

- **Each point above**: whether it is taken, and how.

## Stages

None is drawn. Each point the user settles becomes a stage with its own check, an entry of a findings file where it lands in two commits at most, or leaves this text with its reason.

## Verification and retirement

The closure is counted again by the count above after each stage, and `cargo tree --package curios-cert --edges normal` lists what it links. This specification is deleted when the reading has ended and every point is landed, filed or dropped.
