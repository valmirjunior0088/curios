use super::*;

/// The atom at `place`, a natural.
fn atom(place: usize) -> Atom {
    Atom::new(place, Integral::Natural)
}

/// `Σ coefficient · product of atoms + constant`.
fn polynomial(terms: &[(i32, &[usize])]) -> Polynomial {
    let mut polynomial = Polynomial::default();
    for (coefficient, atoms) in terms {
        polynomial.gain(
            Monomial::of(atoms.iter().map(|&place| atom(place)).collect()),
            Integer::from(*coefficient),
        );
    }
    polynomial
}

// A monomial is held once and never at nought, whatever order its summands come in, and a product meets its own commutation.
#[test]
fn like_monomials_are_one_and_none_is_held_at_nought() {
    let sum = polynomial(&[(2, &[0]), (1, &[0, 1]), (-2, &[0]), (3, &[1, 0]), (5, &[])]);
    assert_eq!(sum, polynomial(&[(4, &[0, 1]), (5, &[])]));
    assert_eq!(
        sum.clone().plus(sum.negated()),
        Polynomial::default(),
        "a polynomial and its negation"
    );
}

// A product is distributed: `(x + 2) * (y - 1)` is `x * y - x + 2 * y - 2`.
#[test]
fn a_product_is_distributed_over_both_its_sums() {
    let left = polynomial(&[(1, &[0]), (2, &[])]);
    let right = polynomial(&[(1, &[1]), (-1, &[])]);
    assert_eq!(
        left.times(&right),
        polynomial(&[(1, &[0, 1]), (-1, &[0]), (2, &[1]), (-2, &[])])
    );
    assert_eq!(left.times(&Polynomial::default()), Polynomial::default());
}

// The two sides of a form are what it adds and what it takes away, no constant or coefficient of either below nought.
#[test]
fn a_forms_sides_hold_nothing_below_nought() {
    let form = LinearForm::difference(
        polynomial(&[(3, &[0]), (1, &[])]),
        polynomial(&[(2, &[1]), (4, &[])]),
    );
    let [low, high] = form.sides();
    assert_eq!(low.terms, [(Integer::from(3), Monomial::of(vec![atom(0)]))]);
    assert_eq!(low.constant, Integer::from(0));
    assert_eq!(
        high.terms,
        [(Integer::from(2), Monomial::of(vec![atom(1)]))]
    );
    assert_eq!(high.constant, Integer::from(3));
}
