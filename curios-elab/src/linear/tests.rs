//! The view: what it merges and what it keeps apart, and that it states of its atoms what the comparison states of its sides.

use {
    super::*,
    curios_core::{Free, Reducer, test_support::Folding},
};

fn sym(index: u32, hint: &'static str) -> Term {
    Term::free_var(&Free::local(u64::from(index), Some(hint)))
}

fn nat(value: u32) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(value)))
}

fn int(value: i32) -> Term {
    Term::intrinsic(Intrinsic::Int(Integer::from(value)))
}

fn image(natural: &Term) -> Term {
    Term::intrinsic(Intrinsic::NatToInt(natural.clone()))
}

/// `intrinsic` folded, as a caller hands the view its sides.
fn folded(intrinsic: Intrinsic) -> Term {
    Folding
        .reduce(Term::intrinsic(intrinsic))
        .expect("a sum folds")
}

fn add(left: &Term, right: &Term) -> Term {
    folded(Intrinsic::nat_add(left.clone(), right.clone()))
}

fn int_add(left: &Term, right: &Term) -> Term {
    folded(Intrinsic::IntAdd(left.clone(), right.clone()))
}

fn int_sub(left: &Term, right: &Term) -> Term {
    folded(Intrinsic::IntSub(left.clone(), right.clone()))
}

/// What `view` states where `values` answers each atom's value.
fn states(view: &LinearView, values: impl Fn(&Atom) -> i64) -> bool {
    let zero = Integer::from(0);
    let sum = view.form.terms.iter().fold(
        view.form.constant.clone(),
        |sum, (coefficient, monomial)| {
            let product = monomial
                .atoms()
                .iter()
                .fold(coefficient.clone(), |product, atom| {
                    product * Integer::from(values(atom))
                });
            sum + product
        },
    );
    match view.relation {
        Operation::Less => sum < zero,
        Operation::AtMost => sum <= zero,
        Operation::Equal => sum == zero,
        Operation::Unequal => sum != zero,
        relation => panic!("a comparison is read as one of the four relations, not {relation:?}"),
    }
}

// A view is the difference of the sides, so how the sums were written — nested, commuted, or with a summand on the other side — is not part of it: `x + (y + z) < w + 1` and `(z + y) + x < 1 + w` are one view, and so are `i + j < k` and `j < k - i` at `Int`, and `x + y + 1 < z + y` and `x + 1 < z`, whose shared summand is gone from it.
#[test]
fn a_view_does_not_depend_on_how_its_sums_are_written() {
    let (x, y, z, w) = (sym(0, "x"), sym(1, "y"), sym(2, "z"), sym(3, "w"));
    let above = add(&w, &nat(1));
    let mut views = LinearViews::default();
    let nested = views.view(&Term::intrinsic(Intrinsic::nat_lt(
        add(&x, &add(&y, &z)),
        above.clone(),
    )));
    let commuted = views.view(&Term::intrinsic(Intrinsic::nat_lt(
        add(&add(&z, &y), &x),
        above,
    )));
    assert!(nested.is_some());
    assert_eq!(nested, commuted);

    let shared = views.view(&Term::intrinsic(Intrinsic::nat_lt(
        add(&add(&x, &y), &nat(1)),
        add(&z, &y),
    )));
    let alone = views.view(&Term::intrinsic(Intrinsic::nat_lt(
        add(&x, &nat(1)),
        z.clone(),
    )));
    assert_eq!(shared, alone);

    let (i, j, k) = (sym(4, "i"), sym(5, "j"), sym(6, "k"));
    let summed = views.view(&Term::intrinsic(Intrinsic::int_lt(
        int_add(&i, &j),
        k.clone(),
    )));
    let moved = views.view(&Term::intrinsic(Intrinsic::int_lt(j, int_sub(&k, &i))));
    assert!(summed.is_some());
    assert_eq!(summed, moved);
}

// A widened natural is the natural it widens, read at `Int`: `m < n` and `Int/of_nat(m) < Int/of_nat(n)` are one view, and its atoms are the naturals', known non-negative.
#[test]
fn a_widened_natural_is_read_as_the_natural_it_widens() {
    let (m, n) = (sym(0, "m"), sym(1, "n"));
    let mut views = LinearViews::default();
    let natural = views
        .view(&Term::intrinsic(Intrinsic::nat_lt(m.clone(), n.clone())))
        .expect("a `Nat` ordering");
    let widened = views
        .view(&Term::intrinsic(Intrinsic::int_lt(image(&m), image(&n))))
        .expect("an `Int` ordering");

    assert_eq!(natural, widened);
    assert_eq!(natural.form.nonnegative.len(), 2);
}

// A truncated difference is one atom wherever it stands and whatever the comparison: `x - y <= z`, which the adjunction makes `x <= y + z`, is a view over the difference and `z`, since what a proof sums is facts about the atom.
#[test]
fn a_truncated_difference_is_an_atom() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));
    let difference = Term::intrinsic(Intrinsic::nat_sub(x, y));
    let mut views = LinearViews::default();
    let view = views
        .view(&Term::intrinsic(Intrinsic::NatLe(
            difference.clone(),
            z.clone(),
        )))
        .expect("a `Nat` ordering");
    let atoms = view
        .form
        .terms
        .iter()
        .flat_map(|(_, monomial)| monomial.atoms())
        .map(|atom| views.term(atom).clone())
        .collect::<Vec<_>>();
    assert_eq!(atoms.len(), 2);
    assert!(atoms.contains(&difference) && atoms.contains(&z));
}

// The view states of its atoms what the comparison states of its sides, at every value sampled, under each of the four relations: `2 * x + y ⋈ x + 3` at `Nat` and `i - Int/of_nat(x) ⋈ -2` at `Int`.
#[test]
fn a_view_states_what_its_comparison_states() {
    let (x, y, i) = (sym(0, "x"), sym(1, "y"), sym(2, "i"));
    let natural = |spelled: fn(Term, Term) -> Intrinsic| {
        Term::intrinsic(spelled(add(&add(&x, &x), &y), add(&x, &nat(3))))
    };
    let integer = |spelled: fn(Term, Term) -> Intrinsic| {
        Term::intrinsic(spelled(int_sub(&i, &image(&x)), int(-2)))
    };
    type Compared = fn(i64, i64) -> bool;
    let rows: [(Term, Term, Compared); 4] = [
        (
            natural(Intrinsic::nat_lt),
            integer(Intrinsic::int_lt),
            |left, right| left < right,
        ),
        (
            natural(Intrinsic::NatLe),
            integer(Intrinsic::IntLe),
            |left, right| left <= right,
        ),
        (
            natural(Intrinsic::nat_eql),
            integer(Intrinsic::IntEql),
            |left, right| left == right,
        ),
        (
            Term::negated(natural(Intrinsic::nat_eql)),
            Term::negated(integer(Intrinsic::IntEql)),
            |left, right| left != right,
        ),
    ];
    for (natural, integer, compared) in rows {
        let mut views = LinearViews::default();
        let natural = views.view(&natural).expect("a `Nat` comparison");
        let integer = views.view(&integer).expect("an `Int` comparison");
        for (a, b, c) in
            (0..5).flat_map(|a| (0..5).flat_map(move |b| (-5..5).map(move |c| (a, b, c))))
        {
            let value = |atom: &Atom| match views.term(atom) {
                term if *term == x => a,
                term if *term == y => b,
                term if *term == i => c,
                term => panic!("an atom neither side is written over: {term:?}"),
            };
            assert_eq!(
                states(&natural, value),
                compared(2 * a + b, a + 3),
                "{natural:?} at x = {a}, y = {b}"
            );
            assert_eq!(
                states(&integer, value),
                compared(c - a, -2),
                "{integer:?} at x = {a}, i = {c}"
            );
        }
    }
}
