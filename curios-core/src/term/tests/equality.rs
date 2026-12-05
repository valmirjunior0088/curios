//! Structural equality: as a term, and as a unit stores one.

use {crate::term::*, crate::*, curios_common::Keyed};

/// A renamed binder is another text: equal as a term, since a name moves no judgment, and not as spelled, since it moves what is stored.
#[test]
fn a_renamed_binder_is_another_text() {
    let over = |hint: &str| {
        Term::func_type(
            [(
                Free::local(0, Some(hint)),
                Term::intrinsic(Intrinsic::NatType),
            )],
            Term::intrinsic(Intrinsic::NatType),
        )
    };

    assert_eq!(over("n"), over("m"));
    assert!(over("n").equal_as_spelled(&over("n")));
    assert!(!over("n").equal_as_spelled(&over("m")));
}

/// Two terms whose cached hashes are made one, as a collision would make them: the hash is consulted only to refuse, so equality walks past the two roots to the operands that differ, a `Keyed` key compares the terms it holds, and a table keyed by one misses the other. A collision costs a walk and never a verdict.
#[test]
fn two_terms_hashed_alike_are_still_two() {
    let x = Term::free_var(&Free::local(0, Some("x")));
    let sum = |addend: usize| {
        Term::intrinsic(Intrinsic::NatAdd(
            x.clone(),
            Term::intrinsic(Intrinsic::Nat(Nat::new(addend))),
        ))
    };
    let (one, two) = (sum(1), sum(2));
    for term in [&one, &two] {
        term.inner.scalars.fill(Scalars {
            hash: 0x5eed,
            ..Scalars::of(term.look())
        });
    }

    assert_eq!(one.structural_hash(), two.structural_hash());
    assert_ne!(one, two);
    assert!(Keyed::new(one.clone()) != Keyed::new(two.clone()));
    let table = HashMap::from([(one.clone(), ())]);
    assert!(table.contains_key(&one));
    assert!(!table.contains_key(&two));
}
