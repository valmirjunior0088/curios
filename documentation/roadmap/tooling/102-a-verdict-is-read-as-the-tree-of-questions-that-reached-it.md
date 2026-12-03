# A verdict is read as the tree of questions that reached it

**Adopted.** Why a checker accepted or refused a term is answered today by a scratch tree, a probe patched into the checkers and a rebuild for each question; recorded as the tree of judgments the checker made, the same answer is one run of the compiler that refused, read by a person, a test or a diff. The read-back refusal of `/std/Str/At/prev` (`soundness/000-findings.md`, restated in `2719fc648`) took probes patched into six files of a scratch tree — conversion's chain, both checkers' comparisons, the bound prover's check and its fact reader, and the test that refused — gated by environment variables the recorder's own decision refuses, filtered by substrings that missed twice (a `floor` call read once its group had unfolded, a slice read as a call), each term written through a bounded `Debug` so that `/std`'s graphs would not print as trees, and read back by a script. The pair at fault, `x + 1 <= x' + (n - x')` against `0 < n - x'` with `x` and `x'` one call under two proofs of its bound, was one node of a tree that no recording holds.

**Its next step is a design, put to the user before any of it is built**: the questions *Open* names.

## What is wrong today

- The recorder answers what a run cost ([`curios-profile`'s *Three questions, three tools*](../../../curios-profile/README.md#three-questions-three-tools)). Its spans name units of work: `declaration` and `certify_declaration` carry a declaration's key, while `entailment::check`, `reduce::settle` and the rest carry no term and no outcome. A question about what a checker concluded is left to a debugger, which prints a term's derived structure rather than Curios/Core.
- `note!` states why a decision went the way it did. The elaborator's notes on solving (`curios-elab/src/convert.rs`, `curios-elab/src/context/metavariables.rs`, `curios-elab/src/universes/solver.rs`) name a metavariable by its number and no term.
- A term reaches a recording only from a crate that reaches the printer ([*The trace is Perfetto's*](../../../curios-profile/README.md#the-trace-is-perfettos-written-over-messages-generated-from-its-schema)), and the checkers do not: `curios-core`, `curios-analysis` and `curios-cert` stand below `curios-surface`, which a reporter hands them as a `curios_core::Notation`. That decision rejects a notation installed with the recorder on the ground that no span needed one.
- A refusal names its last question only. "A proof was found and did not check" (the bound prover in `curios-elab/src/entailment.rs`) drops the check's own refusal. A type mismatch names the two sides the outermost comparison was handed, not the pair inside them that no rule decided.

## How peers answer it

- **Lean 4** registers trace classes, enabled by `set_option trace.Meta.isDefEq true` and scoped to one declaration or term by `set_option … in`. `withTraceNode` builds the tree, each node marked by its outcome, and `set_option diagnostics true` counts the definitions each judgment unfolded past a threshold ([`Lean.Util.Trace`](https://lean-lang.org/doc/api/Lean/Util/Trace.html), [debugging Lean](https://lean-lang.org/lean4/doc/dev/debugging.html)).
- **Agda** keys its debug output by a hierarchy of names at a level, `-v tc.conv:30`. It prints only from a build with its `debug` flag, as text its maintainers pipe to a file and skip through by its balanced braces ([Agda's debugging](https://agda.readthedocs.io/en/latest/tools/debugging.html), [the agda list, 2017](https://lists.chalmers.se/pipermail/agda/2017/009697.html)).
- **Rocq**'s `Set Debug` turns components on and off by name ([`CDebug`](https://ocaml.org/p/rocq-runtime/9.2.0/src/rocq-runtime.lib/cDebug.ml.html)).
- **rustc**'s next trait solver builds a proof tree of its goals. Its diagnostics read it through `ProofTreeVisitor`, and rust-analyzer serializes it. Its guide sends a reader debugging the solver to `RUSTC_LOG` tracing instead, since debugging and analysis asked different things of one tree ([proof trees](https://rustc-dev-guide.rust-lang.org/solve/proof-trees.html), [`ProofTreeVisitor`](https://doc.rust-lang.org/nightly/nightly-rustc/rustc_trait_selection/solve/inspect/analyse/trait.ProofTreeVisitor.html), [rust-analyzer's `format_proof_tree.rs`](https://rust-lang.github.io/rust-analyzer/src/hir_ty/next_solver/format_proof_tree.rs.html)).
- **Isabelle**'s interactive simplifier trace keeps the rewriting's hierarchy, with filtering, memoization and search (Hupel, [*Interactive Simplifier Tracing and Debugging in Isabelle*](https://arxiv.org/pdf/1406.0292), CICM 2014).
- **egg** explains why two terms are one as a proof over its unions (Flatt and others, [*Small Proofs from Congruence Closure*](https://arxiv.org/pdf/2209.03398), FMCAD 2022; [egg's explanations](https://docs.rs/egg/*/egg/tutorials/_03_explanations/index.html)).
- **To adopt:** a tree of judgments, each node holding its question, its rule and its outcome; a scope narrower than the run; filtering; a memo's answer shown as a reference to the first.
- **To avoid:** a build of its own for debugging, text with no structure, and a switch in the environment.

## What Curios holds that no peer does

- **Two checkers of one relation, over one shared chain.** Both drivers write the nodes of `curios-analysis` and `curios-core` in one form. So the first node at which the elaborator's tree and the certifier's part names a disagreement, with nothing read by hand.
- **A tree that is a function of the program.** An identity is read by its age and never by its value ([A term is one where conversion says so](../../design/arithmetic/a-term-is-one-where-conversion-says-so.md)), and Curios/Core names every global in full. So two compilers' trees of one program diff node by node, and a bisect names the first judgment that moved.
- **A node that reads back.** A pair conversion was asked about is Curios/Core, which `check --core -` reads. Written as an `Eq` by `refl` over its node's locals, a node is a reproduction of its own, as `x + 1 <= x' + (n - x')` was written by hand.
- **A place every term holds.** An extent anchors each term to its declaration, and `wonder --at` already answers a place, so the scope is wherever a reader or an editor points.
- **A recorder that loses nothing.** Each packet is on disk before the next step runs, so a judgment that hangs can be read up to the node it was inside.

## Goal

One invocation of this tree's compiler, scoped to a place or a declaration, records the judgments both checkers make there as a tree, in the stream `--profile` writes. Each node holds its question in Curios/Core, the rule that answered and its outcome. A person, a test and a diff each read the tree back.

## Settled

- **Asked by an argument, never by the environment**, as a recording is asked. Every build carries the nodes, and a node outside the scope costs what an instrumented site no one listens to costs.
- **One recorder.** A node is a span or an event of `curios-tracing`, written into the Perfetto stream and read back by `curios profile` and by `trace_processor`. There is no second engine.
- **A node's terms are written through the `Notation` the invocation hands the recorder**, bounded by a Core print's graph bound and interned. This reopens `curios-profile`'s rejection of a notation installed with the recorder, since its ground, that no span needed one, no longer holds.
- **One form of a node for both checkers**, written once wherever a rule is shared: conversion's chain, the classing and the folds, in `curios-analysis` and `curios-core`. Each driver writes its own rules' nodes beside them.
- **The nodes are permanent.** They answer a fourth question beside the recorder's three: why a checker concluded what it did. A span added to investigate one cost is still removed once that question is answered.

## Open

- **The scope.** A place (`<FILE>:<LINE>:<COLUMN>`, as `wonder --at` reads one), a declaration (by `--name`), or both. Also the flag's name, and which command it belongs to: `check` and `run`, beside `--profile`, or a `wonder` query.
- **The grain.** Which rule points are nodes: a comparison, each step of the chain, a class joined, a fold taken and retaken, a bound's facts, certificate, written proof and check, a metavariable solved or refused. And whether a reader selects among them by name, as Lean's classes and Agda's keys allow.
- **The view.** The tree as text with each node's outcome, a node a memo answered shown as a reference to the first, and the first node at which two trees part.
- **Reading a node back.** Whether every conversion node can be written as a program over its locals, and what is written for one under a binder or at an open level.
- **What the scope costs when on.** Whether there is a bound on the nodes a run records.

## Stages

1. **The recording.** A node is written under its scope through the notation handed to the recorder, and the flag asks for it. Check: a test records one comparison of a small program and reads its tree back.
2. **The shared rules.** Conversion's chain, the classing and the folds write their nodes, in both drivers. Check: in both checkers' trees, the pair `x + 1 <= x' + (n - x')` against `0 < n - x'` reads as the classed pair of which the readers decided nothing.
3. **Each driver's own rules.** The elaborator's bound prover, unification and level solving, and the certifier's typing, each write their nodes, and the solver's notes become nodes. Check: an undischarged bound's tree names the check's own refusal.
4. **The view and the diff.** The tree is read as text, and two trees are compared up to the first node at which they part. Check: the two checkers' trees of a fixture they disagree on each name the node where they part, and so do two builds' trees of one program.

## Verification and retirement

Retired once one invocation answers, for a refusal by either checker, with the tree of questions that reached it at the place asked. Each stage's check is held by a test, `documentation/usage.md` states the flag, and `curios-profile`'s README states the fourth question.
