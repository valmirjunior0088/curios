//! The elaborator of the Curios compiler, between `curios-lower`, whose `into_core` lowers surface syntax into a `curios_core::Declarations`, and `curios-erase`, which erases what it elaborated for `curios-anf`. The certifier that independently re-checks what this crate accepts is `curios-cert`.
//!
//! The stage runs module-at-a-time: [`elaborate_and_zonk_unit`] walks a unit's lowered definitions item by item, elaborating each definition (bidirectional infer/check with implicit-argument insertion, witness resolution, and infix/numeric-literal overload resolution) under a [`Context`] that accumulates metavariables, inductive/struct/concept declarations, and the program-wide witness table; each item is zonked as it is published, which substitutes solved metavariables and reports unsolved holes; erasure, `curios-erase`, strips types, proofs, and other runtime-irrelevant structure for `curios-anf`.
//!
//! # What this stage starts from
//!
//! A compilation unit is elaborated *against* what is already in scope, and that scope is not part of the unit. [`Established`] carries it for elaboration, as a view a context reads through to where its own stores miss — a name's type and body, a registry entry, the witness at a key, each by reference into the unit that holds it — and `curios_erase::Erasures` carries it for erasure, pairing the Core of each unit in scope and the record its certification filed with what its items erased to. `Established::nothing()` is a from-scratch elaboration, so one protocol serves both entry points instead of two implementations kept in agreement by reading.
//!
//! That they are types rather than a re-seeded context and two values passed apart is `documentation/design/compilation/a-unit-holds-its-own-declarations-and-the-prelude-is-an-environment.md`'s decision; the lowered module carries only its own items.
//!
//! `Type` is internally indexed by canonical algebraic `Level`s even though the surface term is nullary. Written levels and elaborator classifiers occupy distinct `UniverseMetaId`s, each carrying where it came from — a `Type` written in an input position is chosen, a use's instance level an occurrence, any other inferred; inequalities are solved transactionally with term metavariables, and declaration finalization settles each level by where it stands — one the signature holds where conversion compares it kept as the declaration's parameter, an occurrence nothing holds at its least value, a chosen level bounded only by one other chosen level at that level — before generalizing what is left into a closed `UniverseContext`. An occurrence therefore adds no level that nothing holds. A written type may still sit above its reduct, a call at its declaration's answer, and never below it: the certifier types one as written, so what is declared over it is sized as written (`documentation/design/theory/a-universe-level-is-implicit-cumulative-and-settles-by-where-it-stands.md`). Top-level and local definitions instantiate those contexts freshly, while every member of a recursive group shares one monomorphic instance internally. Whether a finished module's contexts are met, its levels closed and its instances as wide as their schemes is the certifier's to say, and nothing here says it a second time. The Core-to-ANF boundary then removes instances, contexts, and nominal vectors before any runtime representation is built.
//!
//! Everything else is that pipeline's machinery: `reduce` is budget-bounded type-level evaluation (`normalize` for full normal forms); `convert` decides definitional equality, solving metavariables and distinguishing hard mismatches from goals merely blocked on unsolved metas (`Outcome`) so `typing` can park and retry them; `resolve` implements witness (concept) resolution with global coherence checks. The term language and its printer belong to `curios-core`, and the shared inversion, positivity, and totality analyses to `curios-rules`; this crate drives those analyses and renders their refusals as [`Error`]s.
//!
//! The crate is a flat module space: every module re-exports at the root, so downstream crates use `curios_elab::Context`, not paths into the modules.

mod universes;
use universes::*;

mod concept;
pub use concept::{ArchivedWitness, Witness};

mod derive;
use derive::*;

mod positivity;
use positivity::*;

mod totality;
use totality::*;

mod inhabitant;
pub use inhabitant::CutShort;
use inhabitant::*;

mod reduce;
use reduce::*;
pub use reduce::{REDUCE_REFINED_REDUCT, REDUCE_SCAN};

mod context;
use context::*;
pub use context::{
    Answered, ArchivedAnswered, ArchivedQuestion, AwaitId, Context, HeldFrames, InModuleOf,
    LINT_ALLOWANCE, LoneArm, LonePlace, Observed, Question, ReaderWrites, RuledOut, SITES_CLASSIFY,
    SITES_COLUMN, SpelledHearing, WalkListener, Walked,
};

mod convert;
use convert::*;

mod denoise;
use denoise::*;

mod error;
use error::ordinal;
pub use error::{
    ArgumentSlot, AtKey, BinderSite, Callee, CycleMember, CycleNeed, CycleReason, DeadArm,
    Derivable, EmbeddingDiagnosis, EnclosingArm, Error, FunctionTyped, Given, GoalReport, Guessed,
    Joining, Near, Need, Offer, OpenKey, Parted, Passage, PatternShape, ReaderScope, Reading,
    RecordKeyword, Reduct, Reported, ShapeDiagnosis, TypedUse, Unasked, Uncomputed, Underivable,
    Unfit, Unreached, Unread, UntypedName, Watched, Whose, WrittenLiteral,
};

mod report;
pub use report::Pending;
use report::*;

mod stopped;
use stopped::*;
pub use stopped::{Held, Stopped};

mod typing;
use typing::*;

mod resolve;
use resolve::*;

mod suggest;
use suggest::*;

mod written;
use written::*;

mod linear;
use linear::*;

mod entailment;
use entailment::*;
pub use entailment::{
    Again, Answer, Case, Conclusion, EqualCalls, Half, MemberName, MemberWanted, Noted, Origin,
    RanOutOf, Rational, Refusal, Stands, UnshownMember, Valued,
};

mod law;
use law::*;
pub use law::{ArchivedLaw, Called, Law, RunOperation};

mod established;
pub use established::{Established, Preceding};

mod shelf;
pub use shelf::{Claim, Claimed, Prospect, Shelf};

mod lints;
use lints::*;

mod traces;
use traces::*;
pub use traces::{
    ArchivedClassifications, ArchivedClassified, ArchivedExposed, ArchivedOpenedBy,
    ArchivedSettledPlace, ArchivedTraceTable, ArchivedTraces, ArchivedVectors, Classifications,
    Classified, Concluded, Exposed, HeldTrace, KeyAnswers, Keyed, Made, OpenedBy, Parts, Readers,
    Resolved, SettledPlace, TraceRecord, TraceTable, Traced, TracedEntry, Traces, Vectors,
};

mod same;
use same::*;

mod candidate;
use candidate::*;
pub use candidate::{Candidating, LoweredUnit, declaration_input, lowered_digest};

mod elaborate;
use elaborate::*;
pub use elaborate::{
    DECLARATION, DEMAND_FURTHER, DEMAND_OVERTAKEN, DEMAND_TAKEN, DEMAND_VOID, ELABORATE_AND_ZONK,
    ElaboratedUnit, Helping, Recompile, Recompiled, SharedTasks, Tail, elaborate_ahead,
    elaborate_and_zonk_entry, elaborate_and_zonk_program, elaborate_and_zonk_unit,
};

#[cfg(test)]
mod tests;

mod zonk;
use zonk::*;

mod proof_binders;
use proof_binders::*;

mod test_tail;
use test_tail::*;

// A namespace rather than a root export, for `curios-native`'s `test_support` reason: `curios_elab::test_support::written_for_reader` says at its use site that the caller reached for scaffolding rather than product API.
#[cfg(any(test, feature = "test-support"))]
pub mod test_support;
