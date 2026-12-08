# A verdict is read as the tree of questions that reached it

**Adopted.** Why a checker accepted or refused a term is answered today by a scratch tree, probes patched into the checkers and a rebuild for each question, gated by environment variables the recorder's own decision refuses, filtered by substrings that miss, each term written through a bounded `Debug` and read back by a script: finding the one pair at fault in a refusal of `/std/Str/At/prev`, since fixed, `x + 1 <= x' + (n - x')` against `0 < n - x'`, takes probes in six files. Recorded as the tree of judgments the checker made, the same answer is one run of the compiler, read by a person, a test or a diff.

**Its next step is a delivery, stage 1.**

## What is wrong today

- **The recorder holds what a run cost, and nothing of what a checker concluded** ([`curios-profile`'s *Three questions, three tools*](../../../curios-profile/README.md#three-questions-three-tools)). Its spans name units of work: `declaration` and `certify_declaration` carry a declaration's key, and `entailment::check`, `reduce::settle` and the rest carry no term and no outcome.
- **A note holds one decision, apart from the comparison it was made in.** The elaborator's notes on solving (`curios-elab/src/convert.rs`, `curios-elab/src/context/metavariables.rs`, `curios-elab/src/context/solutions.rs`, `curios-elab/src/universes/solver.rs`) name a metavariable by its number and never the candidate it was offered, a free name by its `Debug` form, and a term, where they write one, as one string; none says which comparison it was taken in.
- **A checker below `curios-surface` writes no term while it judges.** `curios-core`, `curios-analysis` and `curios-cert` write one through a `curios_core::Notation` a reporter hands a refusal as it renders it, after the judgment. The one notation, `curios-surface`'s `Spelling`, holds `Rc`s, so it is no value a process installs once for every thread, and `curios-profile` reaches no crate that names a term.
- **A refusal names its last question only.** A bound whose found proof did not check reports "a proof was found and did not check", the check's own refusal being a note since `cb90ef59b`; a type mismatch names the two sides the outermost comparison was handed, `(x: Nat) -> {Nat, {Nat, Nat}}` against `(Nat) -> {Nat, {Nat, Bool}}`, not the pair inside them that no rule decided.
- **The elaborator's conversion is a queue.** A problem posed while another is compared is taken up after it returns, outside its span, and one waiting on a metavariable is parked on the context and retried in a later run (`Convert::pending`, `curios-elab/src/convert.rs`). A span's nesting holds the certifier's recursion and the shared chain's, and not the elaborator's tree.

## How peers answer it

- **Lean 4** registers trace classes, enabled by `set_option trace.Meta.isDefEq true` and scoped to one declaration or term by `set_option … in`. `withTraceNode` builds a node around an action, its message made once the action returns so it can state the result, and records the outcome; `trace.profiler.output` writes the same nodes into the Firefox Profiler's format ([`Lean.Util.Trace`](https://lean-lang.org/doc/api/Lean/Util/Trace.html), [`Lean.Util.Profiler`](https://lean-lang.org/doc/api/Lean/Util/Profiler.html)).
- **Agda** keys its debug output by a hierarchy of names at a level, `-v tc.conv:30`, printed only from a build with its `debug` flag, as text its maintainers pipe to a file ([Agda's debugging](https://agda.readthedocs.io/en/latest/tools/debugging.html)). **Idris 2** keys its log the same way, `%logging "elab.unify" 5` or `--log` ([debugging the compiler](https://idris2.readthedocs.io/en/latest/reference/debugging.html)), and **GHC** writes its type checker's and constraint solver's steps as text under `-ddump-tc-trace` and `-ddump-cs-trace` ([debugging the compiler](https://haskell.org/ghc/docs/latest/html/users_guide/debugging.html)).
- **Rocq**'s `Set Debug` turns components on and off by name ([`CDebug`](https://ocaml.org/p/rocq-runtime/9.2.0/src/rocq-runtime.lib/cDebug.ml.html)).
- **rustc**'s next trait solver builds a proof tree by a builder handed to its search graph, and its diagnostics read it through `ProofTreeVisitor`; its guide sends a reader debugging the solver to `RUSTC_LOG` tracing instead, since debugging and analysis asked different things of one tree ([proof trees](https://rustc-dev-guide.rust-lang.org/solve/proof-trees.html), [`ProofTreeVisitor`](https://doc.rust-lang.org/nightly/nightly-rustc/rustc_trait_selection/solve/inspect/analyse/trait.ProofTreeVisitor.html)).
- **Isabelle**'s interactive simplifier trace keeps the rewriting's hierarchy, with filtering, memoization and search (Hupel, [*Interactive Simplifier Tracing and Debugging in Isabelle*](https://arxiv.org/pdf/1406.0292), CICM 2014).
- **egg** explains why two terms are one as a proof over its unions (Flatt and others, [*Small Proofs from Congruence Closure*](https://arxiv.org/pdf/2209.03398), FMCAD 2022; [egg's explanations](https://docs.rs/egg/*/egg/tutorials/_03_explanations/index.html)).
- **Z3** writes a log its Axiom Profiler reads after the run, as a graph of the causal links between instantiations, and reads one cut short ([Axiom Profiler](https://github.com/viperproject/axiom-profiler)).
- **To adopt:** a node holding its question, its rule and its outcome, the outcome written as the rule returns; the tree in the stream a profile is, as Lean's profiler output holds its nodes; a scope narrower than the run; a memo's answer shown as a reference to the first; a reader apart from the writer, which reads a stream cut short.
- **To avoid:** a build of its own for debugging, text with no structure, a switch in the environment, and a term written for a node no one reads.

## What Curios holds that no peer does

- **Two checkers of one relation, over one shared chain.** Both drivers write the shared chain's nodes in one form, so the questions both asked are joined by their text, and one they answered apart is a disagreement read with nothing by hand.
- **A declaration is judged alone.** Each checker judges it on a budget restored for it and reads another only through what that one published ([A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md)), so judged again alone it asks every question its verdict asked, and its tree is a function of the program: two compilers' trees of one declaration diff line by line, and a bisect names the first judgment that moved.
- **A recorder that loses nothing.** Each packet is on disk before the next step runs, so a judgment that hangs is read up to the node it was inside.

## Goal

One invocation of this tree's compiler, scoped to a declaration, records the judgments both checkers make in it as a tree, in the stream `--profile` writes. Each node holds its question in Curios/Core, the rule that answered and its outcome. A person, a test and a diff each read the tree back.

## Settled

- **Asked by an argument, never by the environment**, as a recording is asked. Every build carries the nodes.
- **One recorder.** A node is a span or an event of `curios-tracing`, written into the Perfetto stream and read back by `curios profile` and by `trace_processor`. There is no second engine.
- **The scope hands each checker what writes its terms.** For the declaration asked, the pipeline hands each checker its hearing, the notation its nodes are written through, and judges that declaration again whatever a cache holds of it; anywhere else a node site finds no hearing and writes nothing. No notation is installed for the process, so `curios-profile`'s rejection of one ([*The trace is Perfetto's*](../../../curios-profile/README.md#the-trace-is-perfettos-written-over-messages-generated-from-its-schema)) stands.
- **One form of a node for both checkers**, written once wherever a rule is shared: conversion's chain, the classing and the folds, in `curios-analysis` and `curios-core`. Each driver writes its own rules' nodes beside them.
- **A node is linked to the node that posed it**, by nesting where the rule recurses and by naming its poser where it was queued.
- **The nodes are permanent.** They answer a fourth question beside the recorder's three: why a checker concluded what it did. A span added to investigate one cost is still removed once that question is answered.
- **The flag is `--judgments <PATH>`**, global as `--profile` is and refused without it, naming a declaration by its absolute path; the units that declare it are compiled again whatever the cabinet holds. A place is not taken until a reader needs one.
- **A node is a rule's outcome**: a comparison and the rule that decided it, a step of the shared chain that decides, a class joined, a bound's facts, certificate, written proof and check, a metavariable solved or refused, a level constraint. A reduction step is no node, and no reader selects nodes by name. The elaborator's notes become nodes, and `note!` leaves `curios-tracing`.
- **The tree is the trace.** Perfetto's UI holds it whole and `trace_processor` answers what is asked of it; `curios profile`'s summary states each refusal's spine, its outermost question first, and compares the questions of a second stream; a test reads the tree through `curios-profile`'s fold.
- **The stream holds every node of the declaration asked.** A term is written once a hearing, by the term it holds, and interned by the recorder.

## Stages

1. **The hearing and the recording.** The flag, the hearing handed to both checkers for the declaration asked, a node at each checker's outermost comparison, an outcome written on its slice, and the summary's spine of each refusal. Check: a test records one comparison of a small program in both checkers and reads its tree back.
2. **The shared rules.** Conversion's chain, the classing and the folds write their nodes, in both drivers. Check: a refused comparison of a small program reads, in both checkers' trees, down to the pair of which the readers decided nothing.
3. **Each driver's own rules.** The elaborator's queue, its bound prover, unification and level solving, and the certifier's typing each write their nodes, a queued problem naming its poser, and the solver's notes become nodes. Check: an undischarged bound's tree names the check's own refusal, and a problem the queue took up reads under the problem that posed it.
4. **The two checkers joined, and two builds diffed.** `curios profile` joins the questions both checkers asked by their text, and compares a second stream's trees of one declaration up to the first node at which they part. Check: a fixture whose question the two checkers answer apart names that question, and two trees of one declaration from builds apart by one rule name the first node it moved.

## Verification and retirement

Retired once one invocation answers, for a refusal by either checker, with the tree of questions that reached it in the declaration asked. Each stage's check is held by a test, `documentation/usage.md` states the flag and the reader, and `curios-profile`'s README states the fourth question.
