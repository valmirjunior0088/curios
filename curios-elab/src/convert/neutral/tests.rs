//! The binders a walk opens beside the types it reads, each found by its name, and the neutrals typed off them.

use {
    crate::convert::test_support::*,
    crate::*,
    curios_core::{
        Build, DefinitionKind, Free, Intrinsic, RecGroup, RecMember, Term, Universes,
        test_support::BuildMatch,
    },
};

/// A name opened again is read at its innermost type while that stands, and at the one before once it is closed.
///
/// Mutation-checked: a close that forgot the position it shadowed leaves the name unbound.
#[test]
fn a_name_opened_again_is_read_innermost_until_it_is_closed() {
    let name = Free::local(0, Some("x"));
    let mut opened = Opened::default();
    opened.push(name, Term::type_ground());
    opened.push(name, Term::prop());

    assert_eq!(opened.type_of(&name), Some(&Term::prop()));
    opened.truncate(1);
    assert_eq!(opened.type_of(&name), Some(&Term::type_ground()));
    opened.pop();
    assert!(!opened.binds(&name));
}

/// A type names an opened binder where one of its free names is open, whether it holds fewer names than are open or more.
#[test]
fn a_type_names_an_opened_binder_through_its_free_names() {
    let [x, y, z] = [0, 1, 2].map(|identity| Free::local(identity, None));
    let mut opened = Opened::default();
    opened.push(x, Term::type_ground());
    opened.push(y, Term::type_ground());

    assert!(opened.names_one_in(&Term::free_var(&y)));
    assert!(!opened.names_one_in(&Term::free_var(&z)));
    assert!(opened.names_one_in(&Term::tuple([
        Term::free_var(&z),
        Term::free_var(&Free::local(5, None)),
        Term::free_var(&x),
    ])));
    assert!(!opened.names_one_in(&Term::tuple([
        Term::free_var(&z),
        Term::free_var(&Free::local(3, None)),
        Term::free_var(&Free::local(4, None)),
    ])));
}

/// A slot of a local whose type is a recursive member's call is typed as elaboration types it, the call forced to the tuple type it unfolds to: plain reduction keeps such a call folded, and the slot would read as no typeable neutral. `Pairs(1)` is `{Nat, Pairs(0)}`.
#[test]
fn a_slot_of_a_recursive_members_call_is_typed() {
    let mut context = context();
    let [n, pred, member, head, tail, x] =
        ["n", "pred", "member", "head", "tail", "x"].map(|hint| context.fresh(Some(hint)));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let type_ = Term::func_type([(n, nat_type.clone())], Term::type_ground());
    let body = Term::func(
        [(n, nat_type.clone())],
        Term::nat_match(
            Term::free_var(&n),
            Term::type_ground(),
            nat_type.clone(),
            &pred,
            Term::tuple_type([
                (head, nat_type.clone()),
                (
                    tail,
                    Term::apply(Term::free_var(&member), [Term::free_var(&pred)]),
                ),
            ]),
        ),
    );
    let pairs = nominal("Pairs");
    let group = RecGroup::closing(vec![RecMember {
        label: member,
        type_: type_.clone(),
        body,
    }])
    .stating(true);
    context.define_declaring(
        &pairs,
        &type_,
        &Term::rec_proj(group, 0),
        &DefinitionKind::Authored,
    );
    let mut opened = Opened::default();
    opened.push(
        x,
        Term::apply(Term::instance(pairs, Universes::default()), [nat(1)]),
    );

    assert_eq!(
        synth_neutral(
            &mut context,
            &Binders::default(),
            &opened,
            &Term::proj(Term::free_var(&x), 0),
        ),
        Ok(Some(nat_type)),
    );
}
