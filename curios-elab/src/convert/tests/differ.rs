//! Two terms told apart for certain: the one question that reads what is still open as no difference, and leaves it open.

use {
    crate::{convert::test_support::*, *},
    curios_core::{
        Build, Intrinsic, Level, MetavarId, Subterm, Term, UniverseMetaId, UniverseRole,
    },
};

/// The level `meta` stands for now.
fn level(context: &Context, meta: UniverseMetaId) -> Level {
    context
        .universes()
        .zonk(&Level::meta(meta))
        .expect("a level the test minted")
}

/// Two applications of one name at two open levels are one once the levels are, so they are not apart, and the levels are left as they were. A question that joins no levels answers that they are not one, which is no verdict that they part.
///
/// Mutation-checked: asked with no level joined, the two are apart; and with what the question wrote kept, the levels are one after it.
#[test]
fn two_terms_apart_in_open_levels_alone_do_not_differ() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let [one, other] = [(); 2].map(|()| {
        context
            .universes_mut()
            .fresh(UniverseRole::Generalizable, None)
    });
    let [this, that] = [one, other].map(|meta| {
        Term::apply(
            Term::instance(nominal("classify"), vec![Level::meta(meta)]),
            [Term::free_var(&x)],
        )
    });

    assert_eq!(same_uncommitted(&mut context, &this, &that), Ok(false));
    assert_eq!(differ(&mut context, &nat_type(), &this, &that), Ok(false));
    assert_ne!(level(&context, one), level(&context, other));
}

/// An unknown term that may be the other side is not apart from it, and is left unknown.
///
/// Mutation-checked: with an answer that took a solution read as a difference, the two are apart; and with what the question wrote kept, the term is known after it.
#[test]
fn an_unknown_term_does_not_differ_from_what_it_may_be() {
    let mut context = context();
    context.birth_metavar(MetavarId(0), Vec::new(), nat_type());

    assert_eq!(
        differ(&mut context, &nat_type(), &Term::hole(0), &nat(1)),
        Ok(false)
    );
    assert_eq!(context.metavar_solution(MetavarId(0)), None);
}

/// A pair conversion cannot decide yet is not apart: `?0 - 1` is `0` where `?0` is `1`.
///
/// Mutation-checked: with every answer but yes read as a difference, the two are apart.
#[test]
fn two_terms_not_yet_decided_do_not_differ() {
    let mut context = context();
    context.birth_metavar(MetavarId(0), Vec::new(), nat_type());
    let stuck = Term::from(Subterm::Intrinsic(Intrinsic::NatSub(Term::hole(0), nat(1))));

    assert!(matches!(
        convert_outcome(&mut context, &nat_type(), &stuck, &nat(0)),
        Ok(Outcome::Blocked(_))
    ));
    assert_eq!(
        differ(&mut context, &nat_type(), &stuck, &nat(0)),
        Ok(false)
    );
}

/// Two constants are apart, alone and beside a part that was solved on the way to them, which is left unknown.
///
/// Mutation-checked: with no difference ever answered, neither pair is apart; and with what the question wrote kept, the part is known after it.
#[test]
fn two_terms_no_solution_makes_one_differ() {
    let mut context = context();
    context.birth_metavar(MetavarId(0), Vec::new(), nat_type());

    assert_eq!(
        differ(&mut context, &nat_type(), &nat(0), &nat(1)),
        Ok(true)
    );

    let [first, second] = ["first", "second"].map(|hint| context.fresh(Some(hint)));
    let pair = Term::tuple_type([(first, nat_type()), (second, nat_type())]);
    let this = Term::tuple([Term::hole(0), nat(0)]);
    let that = Term::tuple([nat(1), nat(1)]);
    assert_eq!(differ(&mut context, &pair, &this, &that), Ok(true));
    assert_eq!(context.metavar_solution(MetavarId(0)), None);
}
