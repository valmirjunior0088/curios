//! The Curios certifier: the trusted base as a crate.
//!
//! This crate holds the rules only *this* checker runs: the certifier deciding, from a finished term alone, whether a term is well-typed, the whole-module walk that applies it ([`certify_declarations`]), the verdict each definition is filed with, whether it is shown to end, and the verdict on a universe context a walk assumes, closed and satisfiable; the two decisions over a universe constraint set that verdict and `Certifier::level_leq` read are the shared layer's, which `README.md`'s decision states.
//!
//! What this checker shares with the elaborator is the layer both judge through. `curios-core` holds what a term *is* — the representation and its binder discipline — and two things beside it that decide: the literal folds of the intrinsic roster, which are arithmetic over `curios-num`'s scalar semantics, and the closed machine, a trusted evaluator both checkers enter, held to each one's own strategy by a differential. An operation of a carrier steps there by its defining equations, and conversion decides no law beside them. `curios-analysis` holds the rules both run behind the `Driver`/`Judge` seam — index inversion, what a case's solution re-types, strict positivity, size-change totality's grading of a call and closure of a group's calls, the erasure-shape queries and the chain conversion runs when two intrinsics meet — and beside the seam the two decisions over a universe constraint set, entailment and satisfiability, which read nothing a checker supplies. Which calls a group makes, this certifier records as it types them. Why `curios-analysis` is a crate of its own is its README's decision. None of the layer is re-exported to a consumer, who names the crate it wants a rule from. Inside this crate, a judgment imports each function of the layer from the crate that defines it, and the crate's suite lists every one a judgment calls, failing on one imported off the list or listed and imported nowhere.
//!
//! So the trusted base is this crate's dependency closure, which `cargo tree -p curios-cert --edges normal` enumerates, and `documentation/design/soundness/` argues the rules it holds. Sharing the representation is not sharing a judgment. Why the base is a crate boundary, and why the judgments flatten onto the root, are `README.md`'s decisions; why the certifier depends on nothing of the elaborator is `documentation/design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md`'s.
//!
//! The crate is a flat module space: its root names what another crate reads, so consumers use `curios_cert::Certifier` and `curios_cert::convert`.

mod satisfy;
use satisfy::*;

mod totals;

mod baseline;
use baseline::*;
pub use baseline::{Filed, complete, part_digest};

mod lender;
pub use lender::Lender;
use lender::{Noted, Unvisited};

mod recheck;
pub use recheck::{
    Accepted, Alongside, CertifiedBaseline, Rechecked, Records, Settling, VERDICTS_WITHIN,
    certify_ahead, certify_declarations, certify_program,
};

mod standing;
pub use standing::{CERTIFY_DECLARATION, Closed, Judged, Making, Refusal, Refused, Standing};

mod certifier;
use certifier::*;
pub use certifier::{
    Arm, Body, ByValue, Certifier, Counted, Declared, Environment, Error, Globals, Reader,
    Signature, WHNF_REFINED_REDUCT, WHNF_SCAN, carries_information, check, convert, infer,
};

// A namespace rather than a root export, for `curios-native`'s `test_support` reason: `curios_cert::test_support` says at its use site that the caller reached for scaffolding rather than product API.
#[cfg(any(test, feature = "test-support"))]
pub mod test_support;

#[cfg(test)]
mod tests;
