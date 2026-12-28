//! The words a `foreign` declaration is written in, as the types they stand for.
//!
//! **One map, read both ways.** A program writes a `foreign`'s signature in the wire's closed vocabulary (`curios-abi`'s [`WireType`]), and the lowering makes the declaration's type of it ([`foreign_declared`]). A declaration states that type and nothing of a host, so what crosses to one is read back off the type where a call of it is built: [`wire_type`] looks a type up among the types the words make, and states none of them again.

#[cfg(test)]
mod tests;

use {
    crate::SyntaxRegistry,
    curios_abi::{ResultShape, WireLeaf, WireResults, WireReturn, WireSignature, WireType},
    curios_common::Plicity,
    curios_core::{
        Build, Free, Global, Intrinsic, Produced, Sort, Subterm, Telescope, Term, Universes,
    },
};

/// The type `wire` stands for.
///
/// An option is `/sys/Option`, the family `syntax` names, at the sort its element's own signature produces: the instance elaboration gives an `Option` written of the same element, so a program's own type and a row's are one term. Every leaf is an intrinsic carrier, closed, so its sort is stated by its signature.
pub fn wire_term(wire: &WireType, syntax: &SyntaxRegistry) -> Term {
    let intrinsic = match wire {
        WireType::Nat => Intrinsic::NatType,
        WireType::Int => Intrinsic::IntType,
        WireType::Bool => Intrinsic::BoolType,
        WireType::Byte => Intrinsic::ByteType,
        WireType::Flt => Intrinsic::FltType,
        WireType::Bytes => Intrinsic::BytesType,
        WireType::Handle => Intrinsic::HandleType,
        WireType::List(element) => Intrinsic::ListType(wire_term(&(*element).into(), syntax)),
        WireType::Option(element) => {
            let element = wire_term(&(*element).into(), syntax);
            let universes = match &*element {
                Subterm::Intrinsic(carrier) => match carrier.signature().produced {
                    Produced::Fixed(sort) => match &*sort {
                        Subterm::Sort(Sort { quality, level }) => Universes {
                            levels: vec![level.clone()],
                            qualities: vec![*quality],
                        },
                        _ => unreachable!("a leaf's carrier produces its sort"),
                    },
                    Produced::Sort => unreachable!("a leaf's carrier is closed"),
                },
                _ => unreachable!("a leaf is an intrinsic carrier"),
            };

            return Term::induct_type_at(
                Global::Authored(syntax.option.family.qualifier()),
                universes,
                vec![element],
                Vec::<Term>::new(),
            );
        }
    };

    Subterm::Intrinsic(intrinsic).into()
}

/// Every type the wire's words write, each once.
fn wire_types() -> impl Iterator<Item = WireType> {
    let bare = WireType::words().filter_map(WireType::read);
    let elemented = WireType::words()
        .filter_map(WireType::elemented)
        .flat_map(|wrap| WireLeaf::ALL.map(wrap));

    bare.chain(elemented)
}

/// The words of the wire as a refusal lists them, one that takes an element with its parentheses.
pub fn wire_words() -> impl Iterator<Item = String> {
    WireType::words().map(|word| match WireType::elemented(word) {
        Some(_) => format!("{word}(...)"),
        None => word.to_string(),
    })
}

/// The wire type that stands for `type_`, itself and an element it is of each reduced to its head: [`wire_term`] read the other way. `None` for a type no word of the wire writes.
pub fn wire_type(type_: &Term, syntax: &SyntaxRegistry) -> Option<WireType> {
    wire_types().find(|wire| wire_term(wire, syntax) == *type_)
}

/// The type a call's results have in the guest: the unit type for no result, the bare type for one, and a record of the named fields otherwise, each label bound by a binder `fresh` mints.
fn answer_term(
    results: &WireResults,
    syntax: &SyntaxRegistry,
    mut fresh: impl FnMut(&str) -> Free,
) -> Term {
    match results.shape() {
        ResultShape::Unit => Term::tuple_type_unit(),
        ResultShape::Single(wire) => wire_term(&wire, syntax),
        ResultShape::Record(fields) => Term::tuple_type(
            fields
                .into_iter()
                .map(|(label, wire)| (fresh(label), wire_term(&wire, syntax)))
                .collect::<Vec<_>>(),
        ),
    }
}

/// The two halves of a declaration written `signature` ([`curios_core::Foreign`]): what a call takes, each operand explicit and hintless, ending in what a call answers.
///
/// **A call that does not return is wanted at some type and answers it.** One written `-> Never` takes that type ahead of its operands, hidden, at `sort`, and answers it, which is sound because `Io` has no eliminator: an inhabitant of `Io(False)` is a description that proves nothing. `documentation/design/theory/effects-are-descriptions-and-the-carrier-has-no-eliminator.md` states it.
pub fn foreign_declared<T: Build>(
    signature: &WireSignature,
    syntax: &SyntaxRegistry,
    sort: impl FnOnce() -> T,
    embed: impl Fn(&Term) -> T,
    mut fresh: impl FnMut(Option<&str>) -> Free,
) -> Telescope<T, T> {
    let (wanted, answer) = match &signature.returns {
        WireReturn::Never => {
            let binder = fresh(None);

            (
                Some((Plicity::Implicit, binder, sort())),
                T::free_var(&binder),
            )
        }
        WireReturn::Answers(results) => {
            let answer = answer_term(results, syntax, |label| fresh(Some(label)));

            (None, embed(&answer))
        }
    };
    let operands = wanted
        .into_iter()
        .chain(signature.params.iter().map(|wire| {
            (
                Plicity::Explicit,
                fresh(None),
                embed(&wire_term(wire, syntax)),
            )
        }))
        .collect::<Vec<_>>();

    Telescope::build_marked(operands, answer)
}
