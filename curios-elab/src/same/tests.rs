//! Which parts of a definition elaborated again answer as its baseline's.

use {
    crate::{test_support::total, *},
    curios_common::{Authored, Qualifier},
    curios_core::{
        Build, Definition, DefinitionKind, Free, Global, Intrinsic, Item, Level, Nat, RecItem,
        Sharing, Term, UniverseConstraint, UniverseContext, UniverseParam,
    },
};

fn name() -> Global {
    Global::Authored(Authored::from(["stated"]))
}

/// `stated : Nat = <body>`, marked a proof where `proof`: the parts compared are read off the record, whatever a checker would make of the mark.
fn stated(body: usize, proof: bool) -> Item {
    Item::Def(Box::new(Definition {
        name: name(),
        kind: DefinitionKind::Authored,
        universe_context: UniverseContext::empty(),
        proof,
        value_sort: None,
        type_: Term::intrinsic(Intrinsic::NatType),
        body: Term::intrinsic(Intrinsic::Nat(Nat::new(body))),
    }))
}

/// Whether what `made` unfolds to is what `held` does, and whether its signature is, both concluded total.
fn unfolds_alike(made: &Item, held: &Item) -> (bool, bool) {
    let total = total();
    let compared = |item| Compared {
        item,
        classified: &total,
        island: Qualifier::empty(),
    };
    let same = Same::of(compared(made), compared(held), &name());

    (
        same.answers(&Question::Body(name())),
        same.answers(&Question::Signature(name())),
    )
}

/// A proof unfolds to nothing whatever its body, so one proved another way answers a question about what it unfolds to as its baseline did, where a definition that is no proof answers it another way.
#[test]
fn a_proof_proved_another_way_unfolds_to_what_it_did() {
    assert_eq!(
        unfolds_alike(&stated(1, true), &stated(2, true)),
        (true, true)
    );
    assert_eq!(
        unfolds_alike(&stated(1, false), &stated(2, false)),
        (false, true)
    );
}

/// What a name unfolds to moves with its mark though no term does: a definition that starts or stops being a proof answers the question another way, at the signature it had.
#[test]
fn a_definition_whose_mark_moved_unfolds_to_something_else() {
    assert_eq!(
        unfolds_alike(&stated(1, true), &stated(1, false)),
        (false, true)
    );
    assert_eq!(
        unfolds_alike(&stated(1, false), &stated(1, true)),
        (false, true)
    );
}

/// `stated(1, false)` under a scheme of one constraint, `0 ≤ upper`.
fn constrained(upper: usize) -> Item {
    Item::Def(Box::new(Definition {
        universe_context: UniverseContext {
            parameter_count: 3,
            quality_count: 0,
            constraints: vec![UniverseConstraint {
                lower: Level::param(UniverseParam(0)),
                upper: Level::param(UniverseParam(upper)),
            }],
        },
        ..match stated(1, false) {
            Item::Def(definition) => *definition,
            Item::Rec(_) | Item::Nominal(_) | Item::Foreign(_) => {
                unreachable!("a definition of its own")
            }
        }
    }))
}

/// A signature digests as it is compared: the definition elaborated now and the one restored from a cabinet digest alike, and one with another inequality digests otherwise and compares otherwise.
#[test]
fn a_signature_digests_as_it_is_compared() {
    let made = constrained(1);
    let further = constrained(2);
    let digest = |item: &Item| {
        let place = item
            .placed_alone(&name())
            .expect("the item declares the name");

        item_part_digest(
            item,
            place,
            &total(),
            Qualifier::empty(),
            &Question::Signature(name()),
        )
        .expect("a signature digests")
    };
    let alike = |made: &Item, held: &Item| unfolds_alike(made, held).1;

    assert_eq!(digest(&made), digest(&made.shared(&Sharing::new())));
    assert_ne!(digest(&made), digest(&further));
    assert!(!alike(&made, &further));
}

/// The name `path` in the root.
fn named(path: &str) -> Global {
    Global::Authored(Authored::from([path]))
}

/// The group of `first : Nat = 0` and `second : Nat = 1`, under the names given.
fn paired(first: &str, second: &str) -> Item {
    let member = |index: u8, path: &str| match stated(index.into(), false) {
        Item::Def(definition) => (
            Free::local(index.into(), Some(path)),
            Definition {
                name: named(path),
                ..*definition
            },
        ),
        Item::Rec(_) | Item::Nominal(_) | Item::Foreign(_) => {
            unreachable!("a definition of its own")
        }
    };

    Item::Rec(RecItem::new(vec![member(0, first), member(1, second)]))
}

/// `first : Nat = 0` and `second : Nat = 1` as [`paired`] writes them, `T` and `U`, the first stating `inhabitant` as its inhabitant.
fn stating(inhabitant: Option<usize>) -> Item {
    let Item::Rec(rec) = paired("T", "U") else {
        unreachable!("a recursion");
    };
    let locals = [Free::local(0, Some("T")), Free::local(1, Some("U"))];
    let inhabitant = inhabitant.map(|value| Term::intrinsic(Intrinsic::Nat(Nat::new(value))));

    Item::Rec(rec.with_inhabitants(&locals, vec![inhabitant, None]))
}

/// What a member states as its inhabitant is a part of its recursion: two recursions apart in it alone, one stating another value or none, are two, whichever member is asked, so a verdict that stood on the one is not kept for the other.
#[test]
fn a_recursion_that_states_another_inhabitant_is_another_part() {
    let total = total();
    let compared = |item| Compared {
        item,
        classified: &total,
        island: Qualifier::empty(),
    };
    let held = stating(Some(0));
    let stated = [
        (stating(Some(0)), true),
        (stating(Some(1)), false),
        (stating(None), false),
    ];

    for name in ["T", "U"].map(named) {
        let digest = |item: &Item| {
            let place = item.placed_alone(&name).expect("the group declares it");
            let question = Question::Signature(name);

            item_part_digest(item, place, &total, Qualifier::empty(), &question)
                .expect("a part digests")
        };
        for (made, alike) in &stated {
            let same = Same::of(compared(made), compared(&held), &name);

            assert_eq!(same.answers(&Question::Signature(name)), *alike);
            assert_eq!(digest(made) == digest(&held), *alike);
        }
    }
}

/// A member's name is its place in the group: two members that change names leave every term of the group as it was, and each name reads the other's member, so its signature and its body compare otherwise and digest otherwise.
#[test]
fn a_member_that_takes_anothers_place_is_another_part() {
    let (held, turned) = (paired("T", "U"), paired("U", "T"));
    let total = total();
    let compared = |item| Compared {
        item,
        classified: &total,
        island: Qualifier::empty(),
    };
    let digest = |item: &Item, question: &Question| {
        let place = item
            .placed_alone(&named("T"))
            .expect("the group declares the name");

        item_part_digest(item, place, &total, Qualifier::empty(), question).expect("a part digests")
    };
    let same = Same::of(compared(&turned), compared(&held), &named("T"));

    for question in [Question::Signature(named("T")), Question::Body(named("T"))] {
        assert!(!same.answers(&question));
        assert_ne!(digest(&turned, &question), digest(&held, &question));
        assert_eq!(
            digest(&paired("T", "U"), &question),
            digest(&held, &question)
        );
    }
}
