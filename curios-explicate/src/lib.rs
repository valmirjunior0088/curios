//! Explication into CPS — the one-way door from meaning to mechanism.
//!
//! Every encoding decision the erasure deliberately deferred is made here, exactly once, and this is the table: `Unit`, `Bool`, and `Byte` ride the `Nat` carrier (`Bool`'s exclusive or and equality become `Nat`'s, `NatToByte` a mask, `ByteToNat` the identity); a `Handle` constant, a standard stream's, is the `Nat` it is; a declared product and a variant are nominal rows (a variant is `(tag, payload…)`, the tag the constructor's position in its family, every construction padded to its family's width with each field in the slot its carrier owns), and a shared anonymous row stays a structural tuple; a single-constructor family collapses instead — nothing ever needs discriminating, so the tag is never minted and it encodes as the struct with the same relevant row would (one payload the bare value, several an untagged tuple, none the `Nat` zero, matches dispatch-free); a family of several constructors that all carry nothing is its constructor's number, as a `Bool` is, and matches switch on it; a family whose one constructor of a single immediate or number stands beside boxed siblings rides that constructor bare too, matches discriminating with an `IsImmediate` test instead of a tag read; matches and switches are otherwise one `Nat`-keyed `Switch` behind the tag projection; a function-only recursive group is a `LetFun`, and a group with computed members is a knot tied through write-once result cells and boxes holding what forcing a member does next; a top-level statement that computes, or reads a value explicated so, is a knot of its own, computed where a program first reads it, and every other top-level statement is bound where it stands. The per-family choice is `FamilyEncoding` (`layout.rs`), a pure function of the registered schema; see `documentation/design/compilation/a-variant-collapses-when-nothing-needs-to-distinguish-it.md` for the decision.
//!
//! Explication is target-continuation shaped: each arena block is explicated against the continuation that receives its result — its terminator delivers there, and its statements build the node chain in front. Because the arena is already ANF, every operand is an atom and maps directly to a [`curios_cps::Atom`]; no administrative continuation is introduced merely to evaluate an operand. Only a genuine control split — an application return, a switch or match, a host call — opens a join continuation whose parameter receives the split's result and whose body is the rest of the block.
//!
//! Arena identities are globally unique and never shadowed, so flat maps to their CPS counterparts suffice; source hints are carried onto the CPS values and functions they explicate to.

mod census;
use census::*;

mod explication;
use explication::*;

mod explicator;
use explicator::*;

mod intrinsic;
use intrinsic::*;

mod layout;
use layout::*;

#[cfg(test)]
mod tests;

// A namespace rather than a root export: the path says at its use site that the caller reached for scaffolding rather than the crate's interface.
#[cfg(any(test, feature = "test-support"))]
pub mod test_support;

use {curios_common::grown, curios_tracing::profile};

/// The span [`explicate_module`] opens.
pub const EXPLICATE: &str = "explicate";

/// Explicate a verified arena [`curios_anf::Module`] into a CPS [`curios_cps::Module`]. The module's top level — its item chain followed by its entry block — becomes the parameterless CPS entry `main`, delivering its result to a bodyless `return_cont`. The produced module is verified as one no round has run over; a failure is an explication bug, not a user error, so it panics.
///
/// The walk recurses once per statement and once per block nesting, inside [`recurse`](curios_common::recurse), and the stage takes its first segment with [`grown`]: a folded parser is a chain of thousands of statements, which would overflow the default test-thread stack at about 1 900 levels.
pub fn explicate_module(source: &curios_anf::Module) -> curios_cps::Module {
    profile!(EXPLICATE);
    grown(|| explicate_module_within(source))
}

fn explicate_module_within(source: &curios_anf::Module) -> curios_cps::Module {
    Explicator::new(source).finish()
}

/// An argumentless edge into a switch arm.
fn edge(target: curios_cps::ContinuationId) -> curios_cps::Edge {
    curios_cps::Edge {
        target,
        args: Vec::new(),
    }
}
