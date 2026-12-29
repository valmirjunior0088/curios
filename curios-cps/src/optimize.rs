//! Deterministic canonicalization and propagation over Curios/CPS.
//!
//! The pipeline never keys on input names: every rewrite depends only on graph structure and the enforced budget constants below, so the same module always optimizes identically. Every pass carries a permanent span and a sample of whether it fired, as `curios-profile` prescribes for optimizer passes: the span's `calls` is the round count and its total the pass's share, and the sample's total is the number of rounds that pass kept the fixpoint alive. Anything finer is investigated with revision worktrees and temporary instrumentation, never a permanent metrics API.

mod budget;
pub use budget::*;

mod clone;
pub use clone::*;

mod contify;
pub use contify::*;

mod cse;
pub use cse::*;

mod dead_parameters;
pub use dead_parameters::*;

mod evaluate;
pub use evaluate::*;

mod fields;
pub use fields::*;

mod guards;
pub use guards::*;

mod inline;
pub use inline::*;

mod merge;
pub use merge::*;

mod protocol;
pub use protocol::*;

mod reachable;
pub use reachable::*;

mod shrink;
pub use shrink::*;

mod simplify;
pub use simplify::*;

mod sink;
pub use sink::*;

mod specialize;
pub use specialize::*;

mod successor;
pub use successor::*;

mod unchanged;
pub use unchanged::*;

mod uncurry;
pub use uncurry::*;

use {
    super::{Atom, Module, known_values},
    curios_common::grown,
    curios_tracing::{profile, sample},
};

/// What one copy of a callee with more than one call site may weigh, past [`MULTI_SITE_INLINE_FLOOR`], and still be made at each site, where all its copies together weigh at most [`SCC_CLONE_WEIGHT_LIMIT`].
///
/// A fold's step is what it is read against: `/std/Str/fold` calls it at each width of a UTF-8 scalar, and the steps the walks of `programs/` hand the fold weigh up to twenty-four, the comparisons a range test makes of each byte weighing two apiece and the `&&` between them a branch. Under a smaller limit the fold calls its step as a function of its own, a call `programs/parse_digits.crs` and `programs/parse_bindless.crs` pay at every character they decode.
///
/// That argues for no less than twenty-four. A budget tuned to clear one measured callee clears exactly that callee, and the next one a little heavier pays the same price with nobody watching, so the value has no room to spare. What keeps the larger limit from copying a callee of many sites into each, `/std/Map/insert` into every test that builds a map, is the bound on all its copies, not this one.
pub const MULTI_SITE_INLINE_LIMIT: usize = 24;
/// What a callee with more than one call site may weigh and be copied into every one of them, however many: the helpers a walk calls per byte, `/std/Nat/in_range` among them, which a large program reaches from hundreds of sites.
pub const MULTI_SITE_INLINE_FLOOR: usize = 8;
pub const BRANCH_SPECIALIZATION_GROWTH_LIMIT: usize = 24;
/// How many parameters a known function may take once one of them is taken apart into its fields ([`split_workers`]), and so how many values a call of it hands over. A continuation's parameter that some jump hands on to a call is held to it as well ([`split_parameters`]): taken apart where the call takes it whole, it would be built again for each call.
///
/// A record read at every level of a recursion costs one word a call whole and one a field taken apart, which is why GHC bounds a worker's arguments (`-fmax-worker-args`). The count bounds the module as well: a function's fields are taken apart again where they are structures themselves, and `n` pairs, each of the one before it twice, have `2ⁿ` fields. No measurement has weighed sixteen against another figure.
pub const CALL_PARAMETER_LIMIT: usize = 16;
pub const SCC_CLONE_WEIGHT_LIMIT: usize = 256;
/// Maximum cumulative copying of callees with several call sites into a call that hands them a known function they apply, each copy within [`SCC_CLONE_WEIGHT_LIMIT`].
pub const KNOWN_FUNCTION_COPY_WEIGHT_LIMIT: usize = 64 * SCC_CLONE_WEIGHT_LIMIT;
/// Maximum cumulative SCC-specialization copying under the complete-extent ceiling.
pub const SCC_COPY_WEIGHT_LIMIT: usize = 64 * SCC_CLONE_WEIGHT_LIMIT;
/// Maximum cumulative call-pattern copying, including head rebuilds.
pub const BRANCH_COPY_WEIGHT_LIMIT: usize = 64 * BRANCH_SPECIALIZATION_GROWTH_LIMIT;
/// Maximum cumulative jump-specialization copying, including head rebuilds.
pub const JUMP_COPY_WEIGHT_LIMIT: usize = 64 * BRANCH_SPECIALIZATION_GROWTH_LIMIT;
/// What the reuse version of one function a rebuild in place copies may weigh.
pub const REBUILD_CLONE_WEIGHT_LIMIT: usize = SCC_CLONE_WEIGHT_LIMIT;
/// Maximum cumulative copying of reuse versions, each within [`REBUILD_CLONE_WEIGHT_LIMIT`].
pub const REBUILD_COPY_WEIGHT_LIMIT: usize = 64 * REBUILD_CLONE_WEIGHT_LIMIT;
/// How many loops [`separate_loop_entries`] may copy for one more call site each, across a module.
pub const ENTRY_CLONE_LIMIT: usize = 64;

/// How many times the pass sequence may be re-run before the fixpoint gives up.
///
/// A backstop against a pass pair that undoes each other's work, not a budget: what bounds the *real* work is the growth limits above, each of which refuses an individual rewrite. Reaching this limit therefore means the sequence did not converge, a defect of the optimizer, and the compile stops naming it: the module the last round left would be less optimized than an equivalent one that settled, and nothing downstream could tell a fixpoint that finished from one that ran out.
///
/// A limit in the tens would stop real programs for nothing anything depends on, so the value is set far above any round count the corpus reaches: a backstop that a real program can reach is indistinguishable from a budget nobody documented.
pub const ROUND_LIMIT: usize = 1024;

/// The span [`optimize`] opens.
pub const CPS_OPTIMIZE: &str = "cps_optimize";

/// Run the verifier-delimited, FIFO simplifier of Curios/CPS: its [`Rounds`] until one settles, between a verification at entry, of what a module holds before a round has run ([`Module::verify_unsettled`]), and one at exit, of the whole. What a pass reads off the module whole is the module's, filed with the generation it was read at (`Module::calls` and its siblings), so a fact asked again over a module no pass has written since is not built again, and nothing outlives a write.
///
/// The stage takes its first segment with [`grown`], as every stage does: what the passes walk is as deep as the program they are handed, and each reads the module's cycles anew, a guarded walk of its own from every block and every function.
pub fn optimize(module: &mut Module) {
    profile!(CPS_OPTIMIZE);
    grown(|| optimize_within(module));
}

/// [`optimize`], on the segment it took.
fn optimize_within(module: &mut Module) {
    module
        .verify_unsettled()
        .expect("invalid high CPS before optimization");

    let mut rounds = Rounds::default();
    // A broken invariant like any other, as `ROUND_LIMIT` states: two passes undoing each other's work, whatever the program's size.
    let settled = (1..=ROUND_LIMIT)
        .find(|_| rounds.run(module))
        .unwrap_or_else(|| {
            panic!("the continuation optimizer did not settle within {ROUND_LIMIT} rounds")
        });
    sample!("cps_optimize::rounds", settled);

    // Once the fixpoint has settled, each class of equal continuations is kept once: before it, a body the inliner would copy into each of its callers is merged first and copied again.
    profile!(
        "cps::merge_equal_continuations" => merge_equal_continuations(module)
    );

    module
        .verify()
        .expect("invalid high CPS after optimization");
}

/// The fixpoint's rounds, run one at a time: the copy budgets every round spends from, and whether a value from outside may stand for a loop's parameter yet. [`optimize`] runs them until one settles.
///
/// A round's close, behind its prune, leaves the module structurally canonical, where the states between its passes are transiently unscoped by design; the clauses on the row vocabulary and on fillers are asked of a module before its first round and once it has settled, and that no value in view is held where it cannot stand of the settled module alone.
pub struct Rounds {
    scc_clone_budget: CopyBudget,
    known_function_budget: CopyBudget,
    branch_clone_budget: CopyBudget,
    jump_clone_budget: CopyBudget,
    entry_clone_budget: usize,
    /// A value from outside stands for a loop's parameter only once the rounds have settled without it, and the rounds run on until they settle again: before that, it would take the rope a window splits, `split_windows` running only once everything else has settled, and the loop would slice the rope on every round where the window allocated nothing (`walk_mirror_family_isolates_each_obligation`).
    values_taken: bool,
    /// The passes with nothing to do over the module as it stands.
    unchanged: Unchanged,
}

impl Default for Rounds {
    fn default() -> Self {
        Self {
            scc_clone_budget: CopyBudget::new(SCC_COPY_WEIGHT_LIMIT),
            known_function_budget: CopyBudget::new(KNOWN_FUNCTION_COPY_WEIGHT_LIMIT),
            branch_clone_budget: CopyBudget::new(BRANCH_COPY_WEIGHT_LIMIT),
            jump_clone_budget: CopyBudget::new(JUMP_COPY_WEIGHT_LIMIT),
            entry_clone_budget: ENTRY_CLONE_LIMIT,
            values_taken: false,
            unchanged: Unchanged::default(),
        }
    }
}

impl Rounds {
    /// Run one round over `module`, answering whether the sequence has settled: whether the round changed nothing once values from outside are taken.
    pub fn run(&mut self, module: &mut Module) -> bool {
        // Run one pass unless it changed nothing of the module as it stands, name and time it, and record whether it fired. The two together are what separate the fixpoint's hypotheses: a pass that admits one candidate per call fires on as many rounds as it has candidates, while a pair undoing each other's work fires in lockstep for rounds neither needed.
        macro_rules! pass {
            ($name:literal, $pass:expr) => {{
                let changed = !self.unchanged.holds($name, module) && {
                    let before = module.generation();
                    let changed = profile!($name => $pass);
                    if !changed {
                        self.unchanged.file($name, before);
                    }
                    sample!($name, changed as u64);
                    // The growth ledger beside the fired ledger: what each pass left standing, so a size regression names its pass the way a time regression names its span.
                    sample!(
                        concat!($name, "::nodes"),
                        module.live_nodes().count()
                    );
                    sample!(
                        concat!($name, "::conts"),
                        module.live_continuations().count()
                    );
                    sample!(concat!($name, "::cap"), module.nodes().len());
                    sample!(concat!($name, "::values"), module.value_ids().count());
                    changed
                };
                changed
            }};
        }

        // What is known of each value is read for the rewrite alone.
        let rewritten = !self.unchanged.holds("cps::rewrite_atoms", module) && {
            let mut substitutions = profile!("cps::known_values" => known_values(module));
            if !self.values_taken {
                substitutions.retain(|_, atom| !matches!(atom, Atom::Value(_)));
            }
            pass!("cps::rewrite_atoms", rewrite_atoms(module, &substitutions))
        };
        let changed = rewritten
            | pass!("cps::forward_continuations", forward_continuations(module))
            | pass!("cps::forward_calls", forward_calls(module))
            | pass!("cps::shrink", shrink(module))
            | pass!("cps::answer_row_tests", answer_row_tests(module))
            | pass!("cps::prune_switches", prune_switches(module))
            | pass!("cps::answer_window_guards", answer_window_guards(module))
            | pass!("cps::dedupe_computations", dedupe_computations(module))
            | pass!(
                "cps::fold_successor_comparisons",
                fold_successor_comparisons(module)
            )
            | pass!("cps::fuse_append_chains", fuse_append_chains(module))
            | pass!("cps::flatten_indexed_lists", flatten_indexed_lists(module))
            | pass!(
                "cps::eliminate_dead_parameters",
                eliminate_dead_parameters(module)
            )
            | pass!("cps::eliminate_dead_calls", eliminate_dead_calls(module))
            | pass!("cps::eliminate_dead_loops", eliminate_dead_loops(module));
        let inlined = pass!(
            "cps::inline_known_calls",
            inline_known_calls(module, &mut self.known_function_budget)
        );
        // Placement runs between inlining, which hands it the operation an inlined wrapper computed, and contification, which would turn a call it could move into a loop it cannot; and it reads what inlining left once the jumps inlining leaves into each call's resume are put in place, which the next round's shrink would do only after contification.
        let placed = (inlined && pass!("cps::shrink_inlined", shrink(module)))
            | pass!("cps::sink_computations", sink_computations(module));
        let changed = changed
            | inlined
            | placed
            | pass!("cps::contify_groups", contify_groups(module))
            | pass!("cps::contify_calls", contify_calls(module))
            | pass!(
                "cps::specialize_scc_calls",
                specialize_scc_calls(module, &mut self.scc_clone_budget)
            )
            // After the specializer, which copies a loop for a caller whose arguments it can then fold: what that leaves with several callers is copied for contification alone.
            | pass!(
                "cps::separate_loop_entries",
                separate_loop_entries(module, &mut self.entry_clone_budget)
            )
            | pass!(
                "cps::specialize_call_patterns",
                specialize_call_patterns(module, &mut self.branch_clone_budget)
            )
            | pass!(
                "cps::specialize_jump_patterns",
                specialize_jump_patterns(module, &mut self.jump_clone_budget)
            )
            | pass!("cps::split_returns", split_returns(module))
            | pass!("cps::split_parameters", split_parameters(module))
            | pass!("cps::split_workers", split_workers(module))
            | pass!("cps::uncurry_nests", uncurry_nests(module))
            | pass!("cps::uncurry_returns", uncurry_returns(module))
            | pass!("cps::prune_unreachable", prune_unreachable(module));
        // Windows are virtualized only once everything else has settled, because a window split is irrevocable in a way no other rewrite here is: it records a group over every position the region spans, and a later region that transfers into one of those positions is declined whole. A region's extent is a fact of the *converged* graph — the continuations inlining, contification and specialization mint do not exist in the round that split a region they will turn out to flow into — so deciding it earlier measures something transient and then freezes it. `programs/walk_mirror_held_scan.crs` is the case: its walk's continuation is minted a round after the sub-region below it would be split, which would leave the walk slicing a fresh rope per character.
        let changed = changed || pass!("cps::split_windows", split_windows(module));
        if changed {
            return false;
        }
        let settled = self.values_taken;
        if !settled {
            // The one pass handed something beside the module: from here it is handed the values it was not.
            self.values_taken = true;
            self.unchanged.forget("cps::rewrite_atoms");
        }

        settled
    }
}

#[cfg(test)]
mod tests;
