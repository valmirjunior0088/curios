//! What the driven suites share: a certifier, a family declared over a single payload, and the declarations a fixture states.

use {
    curios_cert::Certifier,
    curios_common::Authored,
    curios_core::{
        Atom, Constructors, Free, Global, GroundSort, InductDecl, InductParam, Telescope, Term,
        UniverseContext,
    },
};

pub fn certifier() -> Certifier<'static> {
    Certifier::new(100_000)
}

/// A nullary family at `result_sort` with two nullary constructors, `a` and `b`.
///
/// Two constructors is the point: it gives the family two closed inhabitants that are syntactically distinct, so whether they are *interchangeable* is decided by the family's sort and by nothing else.
pub fn declare(certifier: &mut Certifier, path: &str, result_sort: GroundSort) -> Global {
    let family = Global::Authored(Authored::from([path]));

    certifier
        .declare_induct(
            &family,
            &InductDecl::new(
                UniverseContext::default(),
                Telescope::done(Telescope::done(())),
                Constructors::try_from(
                    ["a", "b"]
                        .into_iter()
                        .map(|tag| {
                            (
                                Atom::from(tag),
                                InductParam::over::<Free>(&[], Telescope::done(Vec::new())),
                            )
                        })
                        .collect::<Vec<_>>(),
                )
                .expect("each constructor's tag is its own"),
                result_sort,
                true,
            ),
        )
        .expect("a name is declared once");

    family
}

/// A family with no constructor at `result_sort`, as `False` is.
pub fn no_constructors(result_sort: GroundSort) -> InductDecl {
    InductDecl::new(
        UniverseContext::default(),
        Telescope::done(Telescope::done(())),
        Constructors::default(),
        result_sort,
        true,
    )
}

/// A single-constructor family whose one payload is `payload_type`.
pub fn single_payload(payload_type: Term, result_sort: GroundSort) -> InductDecl {
    let binder = Free::local(0, Some("f"));

    InductDecl::new(
        UniverseContext::default(),
        Telescope::done(Telescope::done(())),
        Constructors::try_from(vec![(
            Atom::from("c"),
            InductParam::over::<Free>(&[], Telescope::build([(binder, payload_type)], Vec::new())),
        )])
        .expect("each constructor's tag is its own"),
        result_sort,
        true,
    )
}

/// The index telescope a case's equations are read at: one index at each of `types`, in their order, none naming another.
pub fn indexed(types: impl IntoIterator<Item = Term>) -> Telescope<()> {
    Telescope::build(
        (800..)
            .zip(types)
            .map(|(id, type_)| (Free::local(id, None), type_)),
        (),
    )
}
