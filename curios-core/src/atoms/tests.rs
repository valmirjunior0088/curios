use {super::*, crate::*, curios_common::Qualifier};

/// One call of a universe-polymorphic name at two instances, and the call at another argument.
fn calls() -> (Term, Term, Term) {
    let name = Global::Authored(Qualifier::from(["f"]));
    let at = |level: u32, argument: u64| {
        Term::apply(
            Term::instance(name, vec![Level::constant(level)]),
            [Term::free_var(&Free::local(argument, Some("x")))],
        )
    };
    (at(0, 1), at(1, 1), at(0, 2))
}

/// An atom is known by its term as written: one call at two universe instances is two atoms, as the call at another argument is, and so are two comparisons stating one proposition, `x < y` and `x + 2 <= y + 1`. What conversion holds one besides is the classing's to find.
#[test]
fn an_atom_is_known_as_written() {
    let (this, that, other) = calls();
    let mut atoms = Atoms::default();
    let handle = atoms.handle(&this);
    assert!(handle == atoms.handle(&this));
    assert!(handle != atoms.handle(&that));
    assert!(handle != atoms.handle(&other));
    assert_eq!(atoms.term(&handle), &this);

    let sym = |index: u64, hint| Term::free_var(&Free::local(index, Some(hint)));
    let (x, y) = (sym(3, "x"), sym(4, "y"));
    let less = Term::intrinsic(Intrinsic::nat_lt(x.clone(), y.clone()));
    let floored = Term::intrinsic(Intrinsic::nat_le(
        Nat::rebuild(2u32.into(), x),
        Nat::rebuild(1u32.into(), y),
    ));
    assert!(atoms.handle(&less) != atoms.handle(&floored));
}
