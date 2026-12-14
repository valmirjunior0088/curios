use super::*;

/// The form `a·x + b·y + c` over two atoms, in canonical order, with the atoms it stands on recorded non-negative where `naturals` says so.
fn form(a: i32, b: i32, c: i32, naturals: bool) -> LinearForm {
    let (x, y) = (Atom::new(0, 0), Atom::new(1, 1));
    let terms = [(a, x), (b, y)]
        .into_iter()
        .filter(|(coefficient, _)| *coefficient != 0)
        .map(|(coefficient, atom)| (Integer::from(coefficient), Monomial::new(vec![atom])))
        .collect::<Vec<_>>();
    let nonnegative = match naturals {
        true => terms
            .iter()
            .flat_map(|(_, monomial)| monomial.atoms().to_vec())
            .collect(),
        false => Vec::new(),
    };
    LinearForm {
        constant: Integer::from(c),
        terms,
        nonnegative,
    }
}

/// What `relation` states of `form` against zero where its atoms take `values`, in the order they were handed out.
fn holds(relation: Operation, form: &LinearForm, values: [i32; 2]) -> bool {
    let value = form
        .terms
        .iter()
        .fold(form.constant.clone(), |sum, (coefficient, monomial)| {
            let product = monomial
                .atoms()
                .iter()
                .fold(Integer::from(1), |product, atom| {
                    product * Integer::from(values[atom.index() as usize])
                });
            sum + coefficient.clone() * product
        });
    let zero = Integer::from(0);
    match relation {
        Operation::Less => value < zero,
        Operation::AtMost => value <= zero,
        Operation::Equal => value == zero,
        Operation::Unequal => value != zero,
        _ => unreachable!("a comparison"),
    }
}

// The reading states what the comparison states, at every value its atoms take: over ℤ, and over ℕ where the atoms are naturals, which is where a sum against zero is read as an order comparison.
#[test]
fn a_reading_states_the_comparison_at_every_value() {
    let relations = [
        Operation::Less,
        Operation::AtMost,
        Operation::Equal,
        Operation::Unequal,
    ];
    for naturals in [false, true] {
        let values = match naturals {
            true => 0..=4,
            false => -3..=3,
        };
        for (a, b, c) in
            (-2..=2).flat_map(|a| (-2..=2).flat_map(move |b| (-3..=3).map(move |c| (a, b, c))))
        {
            for relation in relations {
                let stated = form(a, b, c, naturals);
                let (read, aligned) = stated.clone().aligned(relation);
                for x in values.clone() {
                    for y in values.clone() {
                        assert_eq!(
                            holds(read, &aligned, [x, y]),
                            holds(relation, &stated, [x, y]),
                            "{relation:?} of {stated:?} read as {read:?} of {aligned:?}, at ({x}, {y})"
                        );
                    }
                }
            }
        }
    }
}

// One proposition however it is spelled: `x < y` and `x + 1 <= y` read alike, and `x == y` and `y == x`; and over naturals `x + y == 0` and `x + y <= 0` do.
#[test]
fn a_proposition_has_one_reading_however_it_is_spelled() {
    assert_eq!(
        form(1, -1, 0, false).aligned(Operation::Less),
        form(1, -1, 1, false).aligned(Operation::AtMost)
    );
    assert_eq!(
        form(1, -1, 2, false).aligned(Operation::Equal),
        form(-1, 1, -2, false).aligned(Operation::Equal)
    );
    assert_eq!(
        form(1, 1, 0, true).aligned(Operation::Equal),
        form(1, 1, 0, true).aligned(Operation::AtMost)
    );
}
