//! The ANF transformations — the ones whose leverage is semantic, and nothing else.
//!
//! Pruning, the fold of suspension tests in a program that cannot suspend, compile-time partial evaluation with literal-spine specialization beside it, reconstruction recovery, the monoid worker/wrapper rebase, and the inversion of a structural recursion into a loop. General structural and local optimization — folding, dead code, inlining, contification, specialization — belongs to CPS, which runs after explication; ANF's leverage is what it still knows: don't hand CPS work it can delete (pruning), run what compile time has already decided (partial evaluation), and make a loop of a recursion that would take a frame an element, re-based around a monoid (worker/wrapper) or inverted to take its levels from the innermost out (inversion).

mod prune;
use prune::*;

mod evaluate;
pub use evaluate::*;

mod rebase;
use rebase::*;

mod invert;
use invert::*;

mod suspension;
use suspension::*;

mod reconstruct;
use reconstruct::*;

use {
    super::{Mark, Module},
    curios_common::grown,
    curios_tracing::profile,
};

/// The rounds a fold of closed applications runs at most. A curried chain folds one application per round, and the copy a reified closure makes may carry closed applications of its own into the next. No program in `programs/` reaches the cap: each settles in three rounds or four, the last installing nothing.
const ROUNDS: usize = 8;

/// The span [`optimize`] opens.
pub const ANF_OPTIMIZE: &str = "anf_optimize";

/// Run the ANF transformations in place: prune, fold the suspension tests of a program that cannot suspend and prune what they alone reached, evaluate, specialize and prune what the copies did not take, recover reconstruction identities, rebase, invert, and prune again (evaluation strands the code it collapses). The module must arrive verified; the compaction after the final prune re-verifies on exit. Taking a match arm during specialization orphans the untaken arms' values until the prune after it tombstones them, so nothing is verified between the two.
///
/// Each prune is followed by a compaction whose [`Compaction`](super::Compaction) is dropped, so this must run on a module nothing else indexes into: the pipeline hands it the module `ErasedProgram::into_module` released, a linked program no fragment holds an identity of.
///
/// **The module is not verified again on entry: that would be a second reading of the same bytes.** A program's module arrives here straight from its link, which verifies the whole module ([`Module::verify_structure`]) and hands it over unmutated; verifying again walks everything it linked a second time to reach the same verdict. Every other verification stays: erasure's, the one after closed-term evaluation, and the one each prune and compaction ends with.
///
/// The stage takes its first segment with [`grown`], as every stage does: what the transformations walk is as deep as the program they are handed.
pub fn optimize(module: &mut Module) {
    profile!(ANF_OPTIMIZE);
    grown(|| optimize_within(module));
}

/// [`optimize`], on the segment it took.
fn optimize_within(module: &mut Module) {
    prune_unreachable(module);
    compact(module);
    // Before anything reads the arms a fold orphans: the evaluation's own verification refuses an orphan, and its budgets would count one.
    if fold_suspension_tests(module) {
        prune_unreachable(module);
        compact(module);
    }
    // What keeps the rounds from multiplying the module is each round's reification drawing on one shared node pool, and the prune after the loop drops the copies nothing kept.
    for _ in 0..ROUNDS {
        if !evaluate_closed_terms(module) {
            break;
        }
    }
    // Verified once for the loop rather than once per round. Every round installs only what `apply` proved closed and in scope, so a violation is a defect of that proof either way, and naming the round it happened in is all a per-round walk would buy — eight walks over a module that grows tenfold under reification.
    module.verify_structure();
    // The passes after it count who uses a value over every function the module holds, those in the arms a copy did not take among them.
    if specialize_literal_spines(module) {
        prune_unreachable(module);
        compact(module);
    }
    eliminate_reconstruction(module);
    rebase_monoid_recursion(module);
    // After the rebase, which makes an accumulator's loop of a recursion a monoid closes, where the inversion's loop would keep the order of its combines.
    invert_structural_recursion(module);
    prune_unreachable(module);
    compact(module);
}

/// Fold the closed applications among the items `module` gained since `mark`, a round at a time until one installs nothing, and say whether any round installed anything.
///
/// What a fragment's top-level statements compute, computed where the fragment is: linked last into a module of what it reaches, so that everything at or past `mark` is its own, and taken back out with what the rounds appended for it ([`Module::taken`]). No statement before `mark` is a candidate and none is rewritten, and each round draws on a pool of its own, as a round over a whole program does.
pub fn evaluate_since(module: &mut Module, mark: &Mark) -> bool {
    let mut installed = false;
    for _ in 0..ROUNDS {
        if !evaluate_closed_items(module, mark.items()) {
            break;
        }
        installed = true;
    }

    installed
}

/// Compact after a prune, and check the result.
///
/// Pruning tombstones; every later walk then steps over the dead slots, and both the verifier and the analysis walk the whole arena — which, once what a program links and does not reach is pruned, is mostly tombstones.
///
/// An identity the compaction's maps lack stops it. The verification after it holds what the passes before it wrote to the representation's contract, over the module as it is explicated.
fn compact(module: &mut Module) {
    module.compact();
    module.verify_structure();
}
