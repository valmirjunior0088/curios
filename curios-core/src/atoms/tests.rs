use {super::*, crate::*, curios_algebra::Carrier, curios_common::Qualifier};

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

/// An atom is known by its term as written at every carrier: one call at two universe instances is two atoms, to the direct comparison and to the handle a table hands out, as the call at another argument is. What conversion holds one besides is the classing's to find.
#[test]
fn an_atom_is_known_as_written_at_every_carrier() {
    let (this, that, other) = calls();
    for carrier in [
        Carrier::Natural,
        Carrier::Integer,
        Carrier::Boolean,
        Carrier::Byte,
        Carrier::Float,
        Carrier::Bytes,
        Carrier::List,
    ] {
        assert!(same_atom(carrier, &this, &this), "{carrier:?}");
        assert!(!same_atom(carrier, &this, &that), "{carrier:?}");
        assert!(!same_atom(carrier, &this, &other), "{carrier:?}");

        let mut atoms = Atoms::default();
        let handle = atoms.handle(&this);
        assert!(handle == atoms.handle(&this), "{carrier:?}");
        assert!(handle != atoms.handle(&that), "{carrier:?}");
        assert!(handle != atoms.handle(&other), "{carrier:?}");
    }
}

/// A product's factor is known as written at every carrier: its rank is its own structural hash, which is the order distribution spells a spine in.
#[test]
fn a_factor_as_written_is_two_at_two_instances() {
    let (this, that, _) = calls();
    let mut atoms = Atoms::default();
    let handle = atoms.handle(&this);
    assert!(handle == atoms.handle(&this));
    assert!(handle != atoms.handle(&that));
}

fn sym(index: u64, hint: &'static str) -> Term {
    Term::free_var(&Free::local(index, Some(hint)))
}

fn nat(value: u32) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(value)))
}

/// Two comparisons met as values of `Bool` are one where they state one proposition, `x < y` and `x + 2 <= y + 1`, and a comparison is never its dual; a table's handles are the terms as written.
#[test]
fn two_comparisons_that_state_one_proposition_are_one_value() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    let less = Term::intrinsic(Intrinsic::nat_lt(x.clone(), y.clone()));
    let floored = Term::intrinsic(Intrinsic::nat_le(
        Nat::rebuild(2u32.into(), x.clone()),
        Nat::rebuild(1u32.into(), y.clone()),
    ));
    let dual = Term::intrinsic(Intrinsic::nat_le(y, x));

    assert!(same_atom(Carrier::Boolean, &less, &floored));
    assert!(!same_atom(Carrier::Boolean, &less, &dual));

    let mut atoms = Atoms::default();
    assert!(atoms.handle(&less) != atoms.handle(&floored));
}

/// An equality of a sum of naturals against zero states what the order comparison against zero does, and an equality is one whichever way round it is written: `n == 0` is `n <= 0`, and `i == j` is `j == i`.
#[test]
fn an_equality_is_one_with_what_it_states() {
    let n = sym(0, "n");
    let zero = Term::intrinsic(Intrinsic::nat_eql(n.clone(), nat(0)));
    let at_most = Term::intrinsic(Intrinsic::nat_le(n, nat(0)));
    assert!(same_atom(Carrier::Boolean, &zero, &at_most));

    let (i, j) = (sym(1, "i"), sym(2, "j"));
    let equal = Term::intrinsic(Intrinsic::IntEql(i.clone(), j.clone()));
    let swapped = Term::intrinsic(Intrinsic::IntEql(j, i));
    assert!(same_atom(Carrier::Boolean, &equal, &swapped));
}

/// A comparison with no linear view is known as written: on `Flt` both `a < b` and `b <= a` are false against a NaN, so neither is the other's negation and they are two atoms.
#[test]
fn a_comparison_with_no_view_is_known_as_written() {
    let (a, b) = (sym(0, "a"), sym(1, "b"));
    let less = Term::intrinsic(Intrinsic::FltLt(a.clone(), b.clone()));
    let mirrored = Term::intrinsic(Intrinsic::FltLe(b, a));
    assert!(!same_atom(Carrier::Boolean, &less, &mirrored));

    let mut atoms = Atoms::default();
    assert!(atoms.handle(&less) != atoms.handle(&mirrored));
}
