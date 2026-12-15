//! The analyses both Curios checkers run, and the seam they run behind.
//!
//! Each is a total function of what it is handed — terms, declarations, a universe constraint set — and what differs between the two checkers' inputs arrives through [`Driver`]: reduction, the local context and unfolding through a local's definition, fresh binders, and the registry fallback for declarations outside the analyzed set. `curios-elab` implements it over its elaboration `Context`; `curios-cert` implements it over its `Certifier`. Why the rules are shared rather than duplicated, and what that costs, is `README.md`'s decision, and `documentation/design/soundness/` argues them on that understanding.
//!
//! These rules admit terms, so they are inside the trusted base, which `cargo tree -p curios-cert --edges normal` enumerates; why they are a crate of their own is `README.md`'s decision.

mod judge;
use judge::*;
pub use judge::{ArmHeads, Driver, Judge, arm_heads};

mod by;
pub use by::By;

mod case_equation;
pub use case_equation::{
    Answered, RESOLVED_SPELLING_LAYERS, ReadsProofs, Threshold, Thresholds, another_case, answers,
    answers_classed, catch_all_tests, constructed, could_answer, equation_threshold,
    probe_thresholds, read_scrutinee, records_case_equation, tested_dispatch,
};

mod reduction;
pub use reduction::{
    ReductionDriver, expose_rec_tail, forced_group, restuck, unfold_rec, unfold_rec_apply,
    unfold_rec_proj,
};

mod weak_head;
#[cfg(feature = "test-support")]
use weak_head::LastCalls;
pub use weak_head::{
    RefinedWritten, WeakHeadHost, canonical_operands, contracted, force, resolved_spelling,
    unfold_kept_call, unfold_spelling, weak_head,
};

mod classify;
use classify::*;
pub use classify::{
    AsReduced, ClassAsked, ClassFound, Classes, Classification, Within, atoms_in, atoms_within,
    classed_in, is_node, read_operands, refold,
};

mod conversion;
use conversion::*;
pub use conversion::{
    Congruence, IntrinsicDriver, Obligation, Outcome, Pass, convert_classed, convert_intrinsics,
    foreign_congruence,
};

mod invert;
pub use invert::{
    Invert, Pinned, case_target_indices, invert_indices, pinned_by_targets, pinned_instance,
    relevance, solve_indices, wholly_pinned,
};

mod specialize;
pub use specialize::{reads_one_of, retyped, scrutinee_solution};

mod unfolding;
use unfolding::*;

mod data;
use data::*;

mod reading;
use reading::*;

mod positivity;
use positivity::*;
pub use positivity::{
    Declarations, DeclaredPart, HoldsItself, MemberLabel, NotPositive, PositivityRefusal,
    positivity_vectors,
};

mod variance;
pub use variance::{
    GROUP_HELD, HeldHeads, HeldLevels, VarianceVectors, held_by, held_levels, held_pairs,
    variance_vectors,
};

mod totality;
use totality::*;
pub use totality::{
    Answer, Applied, Call, Circuit, CircuitCall, CircuitParam, CircuitPart, FieldPlace, GroupParts,
    PartShape, Segment, SizeContext, Standing, Stored, TOTALITY_PARTS, Undescended, base_part,
    binder_bounds, blocker, call_path, decide, definition_applications, grade, group_applications,
    group_parts, group_totality, handed, handed_member, handed_within, part_calls, refined_by_arm,
    ruled_out, stored_calls, undescended, yields_a_sort_where,
};

mod erased;
pub use erased::{Erased, reached_as_reduced};

mod obtain;
pub use obtain::{
    FromNoValue, LocalHead, Obtaining, definition_obtains, group_obtains, known_inhabited,
    local_heads, local_root, obtained_from_no_value,
};

mod level_model;
pub use level_model::LevelModel;
use level_model::*;

mod entail;
pub use entail::entails;

mod satisfy;
pub use satisfy::{model, satisfiable};

#[cfg(test)]
mod tests;

// A namespace rather than a root export, for `curios-native`'s `test_support` reason: `curios_analysis::test_support::Chain` says at its use site that the caller reached for scaffolding rather than product API. The path is the warning label.
#[cfg(feature = "test-support")]
pub mod test_support;
