//! The rules both Curios checkers run, and the seam they run behind.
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
    Answered, EquationInView, RESOLVED_SPELLING_LAYERS, ReadsProofs, another_case, answers,
    built_by_a_call, catch_all_tests, constructed, could_answer, first_not_an_arms_own,
    leaves_the_filter, reads_as_settled, recorded_as_written, recorded_equation,
    records_case_equation, sticks_further_on, tested_dispatch, told_by_their_keys,
    widens_the_filter, written_as_a_case,
};

mod reduction;
pub use reduction::{
    ReductionDriver, forced_member, member_named, unfold_rec_apply, unfold_rec_proj,
};

mod weak_head;
#[cfg(feature = "test-support")]
use weak_head::LastCalls;
pub use weak_head::{
    Reducts, RefinedWritten, WeakHeadHost, canonical_operands, contracted, force, reduce_folded,
    resolved_spelling, restuck, step_let, unfold_kept_call, unfold_spelling, weak_head,
};

mod pairing;
pub use pairing::{Pairing, may_be_one, two_literals};

mod conversion;
use conversion::*;
pub use conversion::{
    IntrinsicDriver, Obligation, Outcome, convert_intrinsics, written_congruence,
};

mod invert;
use invert::*;
pub use invert::{
    Invert, Pinned, Solved, case_target_indices, fits_its_type, invert_indices, pinned_by_targets,
    pinned_instance, reached, relevance, solve_indices, wholly_pinned,
};

mod specialize;
pub use specialize::{retyped, scrutinee_solution};

mod unfolding;
use unfolding::*;

mod data;
use data::*;

mod reading;
use reading::*;

mod positivity;
use positivity::*;
pub use positivity::{
    Analyzed, DeclaredPart, HoldsItself, MemberLabel, NotPositive, PositivityRefusal,
    answers_a_type, positivity_vectors,
};

mod variance;
pub use variance::{
    GROUP_HELD, HeldHeads, HeldLevels, VarianceVectors, held_by, held_levels, held_pairs,
    variance_vectors,
};

mod totality;
use totality::*;
pub use totality::{
    Answer, Applied, Call, Circuit, CircuitCall, CircuitParam, CircuitPart, FieldPlace, Graded,
    GroupParts, Measures, PartShape, Segment, SizeContext, Standing, Stored, TOTALITY_PARTS,
    Undescended, base_part, binder_bounds, blocker, call_path, codomain, decide,
    definition_applications, grade, graded, group_applications, group_parts, group_totality,
    handed, handed_member, handed_within, part_calls, refined_by_arm, ruled_out, stopped_at,
    stored_calls,
};

mod erased;
pub use erased::Erased;

mod level_model;
pub use level_model::LevelModel;
use level_model::*;

mod entail;
pub use entail::entails;

mod satisfy;
pub use satisfy::{model, satisfiable};

// A namespace rather than a root export, for `curios-native`'s `test_support` reason: `curios_rules::test_support::Chain` says at its use site that the caller reached for scaffolding rather than product API. The path is the warning label.
#[cfg(feature = "test-support")]
pub mod test_support;
