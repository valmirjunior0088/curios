//! What the elaborator works out rather than being told.
//!
//! Inference is not one mechanism, and this is deliberately not one file. An implicit is *solved*; a checked-only form is *postponed* until its expectation has structure, or synthesized once nothing is left to give it any; a match's goal nothing expects is *inferred* from its arms; a `?` is *reported*. A test belongs here when what it pins is the elaborator supplying something the program left out — and belongs in one of the modules below, never beside them, which is what keeps a file named for a whole phase from becoming the place anything type-directed lands.

mod argument;
mod arm_implicit;
mod birth;
mod block;
mod budget;
mod drain;
mod elimination;
mod goal;
mod imitation;
mod implicit;
mod lambda;
mod mismatch;
mod numeral;
mod postponement;
mod retry;
mod spine;
mod steps;
mod tuple;

mod type_sequencing;
