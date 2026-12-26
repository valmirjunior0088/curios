//! The compile driver: the one crate that strings the pipeline stages together, from a parsed `curios_surface::Entrypoint` to a `curios_wasm::Module`. `compile_entrypoint` runs the full `into_core → elaborate → zonk → judge → erase → anf optimize → explicate → cps optimize → into_wasm` sequence. Each stage is passed to the caller's observer as a borrowed [`Stage`], which is how `wonder --stage` dumps IRs without the driver retaining them.
//!
//! **A compilation is units folded over a dependency order, and this crate is the fold.** [`compile_units`] takes a [`Predecessors`](curios_unit::Predecessors) — every unit already compiled, borrowed in order — and a slice of [`UnitSource`](curios_module::UnitSource)s, and runs each through *lower → elaborate → judge → erase* against the base and everything before it. `compile_entrypoint` is that fold's last step, for the one unit that carries an entrypoint and owns the empty prefix.
//!
//! Judgment sits *between* elaboration and erasure rather than after both, so a module the certifier refuses never reaches erasure's budget. That ordering is a property of the sequence, which is why it lives here: [`globals`] assembles the [`Globals`](curios_cert::Globals) environment from the predecessors beside the walk that reads it, since a `curios_unit::Unit` holds what the stages produced, the module the certifier accepted with its record among it, and judges nothing.
//!
//! A unit the cache holds is a baseline as well as a hit: where none agrees with the record, `compile_unit` compiles the edited unit over the one the [`Cache`] offers, as `README.md`'s "A baseline crosses the cache seam as a unit, and the cache decides" states, and [a stored unit is a baseline for an item-level recompile](../../documentation/design/compilation/a-stored-unit-is-a-baseline-for-an-item-level-recompile.md) argues that the two are one unit.
//!
//! `compile_entrypoint` and [`compile_units`] cannot tell which unit is `/std`; in `standard.rs`, [`compile_with_prelude`] and its siblings put the fixed prelude in front of the fold. The crate stops at the wasm module plus the program's harvested `ForeignStore`, and Binaryen, Cranelift precompilation and execution stay downstream in `curios` and `curios-native`. Both boundaries are `README.md`'s decisions.

#[cfg(test)]
mod tests;

mod stage;
pub use stage::{DumpScope, PartRung, PartView, Reached, Rung, Stage, UnitRung};

mod judging;
pub use judging::{Judging, Judgments};

mod compile;
use compile::*;
pub use compile::{
    After, COMPILE_ENTRYPOINT, Cache, Checked, CheckedProgram, CompileError, Earlier, EntryTail,
    Examined, Findings, LOWER_FROM_ANF, Obligation, Progress, ReadElaborated, Refused, Refuted,
    Runner, ScheduledTest, TestModule, TestProgram, Took, compile_units, declared_test_paths,
    examine_entrypoint, globals, spelling_at, spelling_for, with_broken,
};

mod recompile;
pub use recompile::complete_records;
use recompile::*;

mod read;
pub use read::{EnteredText, Read, Unmade, Unread, compile_read, enter_core_text, read_core_text};

mod put;
pub use put::{
    Answer, Checker, Put, Refusal, certifier_said, put_core_text, put_program, standing_at,
};

mod standard;
pub use standard::{
    Fold, compile_with_prelude, fold_sources, granted_in_place, prelude_documentation, stood_in_for,
};

// A namespace rather than a root export, for `curios-native`'s `test_support` reason: `curios_pipeline::test_support::recheck_with_prelude` says at its use site that the caller reached for scaffolding rather than product API.
#[cfg(any(test, feature = "test-support"))]
pub mod test_support;
