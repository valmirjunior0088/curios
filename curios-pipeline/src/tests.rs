//! The pipeline's test suite, one file per subject.
//!
//! A case compiles a program or a unit, whole or short of a stage, through what [`test_support`] wraps, and reads the answer off what the compile reports or stores.

pub mod test_support;

mod alone;
mod baseline;
mod budget;
mod candidate;
mod certification;
mod diagnostic;
mod elaborated;
mod erasure;
mod foreign;
mod goal;
mod helpers;
mod identity;
mod implicit;
mod incremental_agreement;
mod incremental_dependency;
mod incremental_edit;
mod incremental_placement;
mod incremental_recursion;
mod inductive;
mod inference;
mod law;
mod lint;
mod order;
mod paste_back_module;
mod paste_back_type;
mod paste_back_witness;
mod placement;
mod read;
mod refusal;
mod resolution;
mod spelling;
mod suggestion;
mod translation;
mod tuple;
mod unit;
mod walk;
