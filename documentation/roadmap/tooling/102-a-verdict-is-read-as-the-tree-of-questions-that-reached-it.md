# A verdict is read as the tree of questions that reached it

**Adopted.** Why a checker accepted or refused a term is answered today by a scratch tree, probes patched into the checkers and a rebuild for each question, gated by environment variables the recorder's own decision refuses, filtered by substrings that miss, each term written through a bounded `Debug` and read back by a script: finding the one pair at fault in a refusal of `/std/Str/At/prev`, since fixed, `x + 1 <= x' + (n - x')` against `0 < n - x'`, takes probes in six files. Recorded as the tree of judgments the checker made, the same answer is one run of the compiler, read by a person, a test or a diff.

**Its next step is a delivery, stage 3.**

## What is wrong today

- **The elaborator's typing, its bound prover and its level solver write no node** ([`curios-profile`'s *Four questions, three tools*](../../../curios-profile/README.md#four-questions-three-tools)). Under `--judgments`, both checkers' comparisons, the certifier's typing, the elaborator's queue and its solutions, conversion's chain and the classing write theirs; the elaborator's typing (`elaborate`, `curios-elab/src/elaborate.rs`), its bound prover (`curios-elab/src/entailment.rs`) and its level solver (`curios-elab/src/universes/solver.rs`) write none. A check parked until its expected type is known (`ParkedWork::Checking`, `curios-elab/src/context/solutions.rs`) carries nothing of the attempt that waited for it, where a parked comparison names that attempt.
- **A note holds one decision, apart from the comparison it was made in.** The elaborator's notes on solving (`curios-elab/src/convert.rs`, `curios-elab/src/context/metavariables.rs`, `curios-elab/src/context/solutions.rs`, `curios-elab/src/universes/solver.rs`) name a metavariable by its number and never the candidate it was offered, a free name by its `Debug` form, and a term, where they write one, as one string; none says which comparison it was taken in.
- **A bound's refusal names its last question only.** A bound whose found proof did not check reports "a proof was found and did not check", the check's own refusal being a note since `cb90ef59b`.

## How peers answer it

- **Lean 4** registers trace classes, enabled by `set_option trace.Meta.isDefEq true` and scoped to one declaration or term by `set_option … in`. `withTraceNode` builds a node around an action, its message made once the action returns so it can state the result, and records the outcome; `trace.profiler.output` writes the same nodes into the Firefox Profiler's format ([`Lean.Util.Trace`](https://lean-lang.org/doc/api/Lean/Util/Trace.html), [`Lean.Util.Profiler`](https://lean-lang.org/doc/api/Lean/Util/Profiler.html)).
- **Agda** keys its debug output by a hierarchy of names at a level, `-v tc.conv:30`, printed only from a build with its `debug` flag, as text its maintainers pipe to a file ([Agda's debugging](https://agda.readthedocs.io/en/latest/tools/debugging.html)). **Idris 2** keys its log the same way, `%logging "elab.unify" 5` or `--log` ([debugging the compiler](https://idris2.readthedocs.io/en/latest/reference/debugging.html)), and **GHC** writes its type checker's and constraint solver's steps as text under `-ddump-tc-trace` and `-ddump-cs-trace` ([debugging the compiler](https://haskell.org/ghc/docs/latest/html/users_guide/debugging.html)).
- **Rocq**'s `Set Debug` turns components on and off by name ([`CDebug`](https://ocaml.org/p/rocq-runtime/9.2.0/src/rocq-runtime.lib/cDebug.ml.html)).
- **rustc**'s next trait solver builds a proof tree by a builder handed to its search graph, and its diagnostics read it through `ProofTreeVisitor`; its guide sends a reader debugging the solver to `RUSTC_LOG` tracing instead, since debugging and analysis asked different things of one tree ([proof trees](https://rustc-dev-guide.rust-lang.org/solve/proof-trees.html), [`ProofTreeVisitor`](https://doc.rust-lang.org/nightly/nightly-rustc/rustc_trait_selection/solve/inspect/analyse/trait.ProofTreeVisitor.html)).
- **Isabelle**'s interactive simplifier trace keeps the rewriting's hierarchy, with filtering, memoization and search (Hupel, [*Interactive Simplifier Tracing and Debugging in Isabelle*](https://arxiv.org/pdf/1406.0292), CICM 2014).
- **egg** explains why two terms are one as a proof over its unions (Flatt and others, [*Small Proofs from Congruence Closure*](https://arxiv.org/pdf/2209.03398), FMCAD 2022; [egg's explanations](https://docs.rs/egg/*/egg/tutorials/_03_explanations/index.html)).
- **Z3** writes a log its Axiom Profiler reads after the run, as a graph of the causal links between instantiations, and reads one cut short ([Axiom Profiler](https://github.com/viperproject/axiom-profiler)).
- **To adopt:** a node holding its question, its rule and its outcome, the outcome written as the rule returns; the tree written by the recorder a profile is, as Lean's profiler output holds its nodes, into a stream of its own; a scope narrower than the run; a memo's answer shown as a reference to the first; a reader apart from the writer, which reads a stream cut short.
- **To avoid:** a build of its own for debugging, text with no structure, a switch in the environment, and a term written for a node no one reads.

## What Curios holds that no peer does

- **Two checkers of one relation, over one shared chain.** Both drivers write the shared chain's nodes in one form, so the questions both asked are joined by their text, and one they answered apart is a disagreement read with nothing by hand.
- **A declaration is judged alone.** Each checker judges it on a budget restored for it and reads another only through what that one published ([A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md)), so judged again alone it asks every question its verdict asked, and its tree is a function of the program: two compilers' trees of one declaration diff line by line, and a bisect names the first judgment that moved.
- **A recorder that loses nothing.** Each packet is on disk before the next step runs, so a judgment that hangs is read up to the node it was inside.

## Goal

One invocation of this tree's compiler, scoped to a declaration, records the judgments both checkers make in it as a tree, in a Perfetto stream of the judgments alone. Each node holds its question in Curios/Core, the rule that answered and its outcome. A person, a test and a diff each read the tree back.

## Settled

- **Asked by an argument, never by the environment**, as a recording is asked. Every build carries the nodes.
- **One recorder.** A node is a span or an event of `curios-tracing`, written into the Perfetto stream and read back by `curios profile` and by `trace_processor`. There is no second engine.
- **The scope hands each checker what writes its terms.** For the declaration asked, the pipeline hands each checker its hearing, the notation its nodes are written through, and judges that declaration again whatever a cache holds of it; anywhere else a node site finds no hearing and writes nothing. No notation is installed for the process, so `curios-profile`'s rejection of one ([*The trace is Perfetto's*](../../../curios-profile/README.md#the-trace-is-perfettos-written-over-messages-generated-from-its-schema)) stands.
- **One form of a node for both checkers**, written once wherever a rule is shared: conversion's chain, the classing and the folds, in `curios-analysis` and `curios-core`. Each driver writes its own rules' nodes beside them.
- **A node is linked to the node it continues**, by nesting where the rule recurses, and otherwise by naming it: the step that posed what it asks, or the attempt at it that waited, a judgment that waits being resumed beneath itself.
- **A question spells what its rule is handed, as handed**, in Curios/Core at its rung — `core-elab` for an elaborated term, `core` for a lowered one, as `wonder --stage` prints them — and what the rule produces is a field recorded as it returns. Each checker's typing writes `e : T` where it checks and `e` with its `type` where it infers; the bound prover's question is the bound, and its written proof's check is the elaborator's typing beneath it.
- **The nodes are permanent.** They answer a fourth question beside the recorder's three: why a checker concluded what it did. A span added to investigate one cost is still removed once that question is answered.
- **The flag is `--judgments <DECLARATION> <STREAM>`**, global as `--profile` is and refused beside it, naming a declaration by its absolute path and the stream its judgments are filed in, which records nothing else: a judgment writes its question, which a cost measured around it would count, and a run's every span would bury the tree; the units that declare it are compiled again whatever the cabinet holds. A place is not taken until a reader needs one.
- **A node is a rule's outcome**: a comparison and the rule that decided it, a step of the shared chain that decides, a class joined, a bound's facts, certificate, written proof and check, a metavariable solved or refused, a level constraint. A reduction step is no node, and no reader selects nodes by name. The elaborator's notes become nodes, and `note!` leaves `curios-tracing`.
- **The tree is the trace.** Perfetto's UI holds it whole and `trace_processor` answers what is asked of it; `curios profile`'s summary states each refusal's spine, its outermost question first, and compares the questions of a second stream; a test reads the tree through `curios-profile`'s fold.
- **The stream holds every node of the declaration asked.** A term is written once a hearing, by the term it holds, and interned by the recorder.

## Stages

3. **Each driver's own rules.** The elaborator's typing, its bound prover and level solving write their nodes, a check parked to wait read beneath the attempt that waited, and the solver's notes become nodes. Check: an undischarged bound's tree names the written proof's own refusal.
4. **The two checkers joined, and two builds diffed.** `curios profile` joins the questions both checkers asked by their text, and compares a second stream's trees of one declaration up to the first node at which they part. Check: a fixture whose question the two checkers answer apart names that question, and two trees of one declaration from builds apart by one rule name the first node it moved.

## Verification and retirement

Retired once one invocation answers, for a refusal by either checker, with the tree of questions that reached it in the declaration asked. Each stage's check is held by a test, and `documentation/usage.md` and `curios-profile`'s README state what a stage adds to the reader.
