//! Congruence for intrinsic operations.
//!
//! Two intrinsics are equal when they are the same operation applied to convertible operands. That is a congruence rule rather than a computation rule — the computation already happened, since both sides arrived in weak-head normal form and a foldable operation would have folded.
//!
//! The rule is stated *generically* rather than as one arm per operation, and it is stated once for both checkers: `curios-analysis`'s `convert_intrinsics` decides a pair by its constructors and reads the congruence off the traversal that defines an intrinsic's operands, so a new operation is covered the moment it is representable. What this module keeps is the certifier's own discharge.

use {
    super::{Pairs, by_lookup, compare},
    crate::{ByValue, Error},
    curios_analysis::{IntrinsicDriver, Obligation, Outcome, convert_intrinsics},
    curios_core::Intrinsic,
};

/// Whether `this` and `that` are the same intrinsic operation on convertible operands.
///
/// The chain that decides the pair or leaves what is left to compare is `curios-analysis`'s `convert_intrinsics`, the elaborator's too. What is the certifier's is the discharge: a residual is compared by a lookup and each operand in order by what the chain says it is compared by, all inside the pairs the goal stands in, stopping at the first that fails.
pub fn convert_intrinsic(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    this: &Intrinsic,
    that: &Intrinsic,
) -> Result<bool, Error> {
    match convert_intrinsics(certifier, this.clone(), that.clone())? {
        Outcome::Equal => Ok(true),
        Outcome::Unequal | Outcome::Congruence(None) => Ok(false),
        Outcome::Residual(this, that) => by_lookup(certifier, pairs, &this, &that),
        Outcome::Congruence(Some(operands)) => obligations_convert(certifier, pairs, operands),
        Outcome::Heads(parts) | Outcome::Joined(parts) => {
            obligations_convert(certifier, pairs, parts)
        }
    }
}

/// Each pair the chain hands back in order, by what the chain says it is compared by, stopping at the first that fails.
fn obligations_convert(
    certifier: &mut ByValue,
    pairs: &mut Pairs,
    operands: impl IntoIterator<Item = Obligation>,
) -> Result<bool, Error> {
    for Obligation { by, this, that } in operands {
        if !compare(certifier, pairs, &by, &this, &that)? {
            return Ok(false);
        }
    }
    Ok(true)
}

/// The certifier is handed finished terms, so it prepares nothing, and it splits no sequences: the elaborator's splits only propose solutions, and once they are committed the two spellings agree by reduction. A reading's reduction trusts what it is handed ([`ByValue`]).
impl IntrinsicDriver for ByValue<'_, '_> {
    fn prepare(&mut self, intrinsic: Intrinsic) -> Intrinsic {
        intrinsic
    }

    fn split_sequences(&mut self, _: &Intrinsic, _: &Intrinsic) -> Option<bool> {
        None
    }
}
