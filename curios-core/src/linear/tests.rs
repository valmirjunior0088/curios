use {
    super::*,
    crate::{test_support::*, *},
};

fn sym(index: u32, hint: &'static str) -> Term {
    Term::free_var(&Free::local(u64::from(index), Some(hint)))
}

fn nat(value: u32) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(value)))
}

fn image(natural: &Term) -> Term {
    int_of_nat(&mut Folding, natural).expect("a natural widens")
}

fn add(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::nat_add(left, right))
}

fn int(value: i32) -> Term {
    Term::intrinsic(Intrinsic::Int(Integer::from(value)))
}

/// `comparison` with each of `symbols` replaced by the literal `values` gives it, folded to its `Bool`: [`Folding`] folds intrinsics all the way down.
fn value_at(comparison: &Intrinsic, symbols: &[(u64, &'static str)], values: &[Term]) -> bool {
    let mut term = Term::intrinsic(comparison.clone());
    for ((index, hint), value) in symbols.iter().zip(values) {
        let binder = Free::local(*index, Some(hint));
        term = Scope::close(One, &[&binder], term).open(&[value]);
    }
    match &*Folding.reduce(term).expect("reduces") {
        Subterm::Intrinsic(Intrinsic::Bool(value)) => *value,
        other => panic!("a closed comparison folds to a `Bool`, not {other:?}"),
    }
}

// A view is the difference of the sides, so how the sums were written — nested, commuted, or with a summand on the other side — is not part of it: `x + (y + z) < w + 1` and `(z + y) + x < 1 + w` are one view, and at `Int`, `i + j < k` and `j < k - i` are one too.
#[test]
fn a_view_does_not_depend_on_how_its_sums_are_written() {
    let (x, y, z, w) = (sym(0, "x"), sym(1, "y"), sym(2, "z"), sym(3, "w"));
    let mut views = LinearViews::default();
    let nested = views.view(&Intrinsic::nat_lt(
        add(x.clone(), add(y.clone(), z.clone())),
        Nat::rebuild(1u32.into(), w.clone()),
    ));
    let commuted = views.view(&Intrinsic::nat_lt(
        add(add(z.clone(), y.clone()), x.clone()),
        Nat::rebuild(1u32.into(), w.clone()),
    ));
    assert_eq!(nested, commuted);
    assert!(nested.is_some());

    let (i, j, k) = (sym(0, "i"), sym(1, "j"), sym(2, "k"));
    let mut views = LinearViews::default();
    let summed = views.view(&Intrinsic::int_lt(int_sum(&i, &j), k.clone()));
    let moved = views.view(&Intrinsic::int_lt(j.clone(), int_sum(&k, &int_negate(&i))));
    assert_eq!(summed, moved);
}

// Two comparisons with one view agree at every value their atoms take, and the view says which: `x + y + 1 < z + y` and `x + 1 < z` differ in a summand both sides share, and are one view; the shared `y` is gone from it.
#[test]
fn comparisons_with_one_view_agree_at_every_sampled_valuation() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));
    let wide = Intrinsic::nat_lt(
        add(add(x.clone(), y.clone()), nat(1)),
        add(z.clone(), y.clone()),
    );
    let narrow = Intrinsic::nat_lt(add(x.clone(), nat(1)), z.clone());

    let mut views = LinearViews::default();
    assert_eq!(views.view(&wide), views.view(&narrow));

    let symbols = [(0, "x"), (1, "y"), (2, "z")];
    for a in 0..3 {
        for b in 0..3 {
            for c in 0..3 {
                let values = [nat(a), nat(b), nat(c)];
                assert_eq!(
                    value_at(&wide, &symbols, &values),
                    value_at(&narrow, &symbols, &values),
                    "at x = {a}, y = {b}, z = {c}"
                );
            }
        }
    }
}

// The contract's one case the view decides alone: every atom cancelled, and the constant's sign the answer — at `Nat`, at `Int`, and through the embedding, where `Int/of_nat(m)` is the natural `m` read as an integer. A view that keeps an atom decides nothing.
#[test]
fn a_view_decides_exactly_when_every_atom_cancels() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    let decided =
        |comparison: Intrinsic| LinearView::of(&comparison).and_then(|view| view.decided());

    assert_eq!(
        decided(Intrinsic::nat_lt(
            add(x.clone(), nat(1)),
            add(x.clone(), nat(2))
        )),
        Some(true)
    );
    assert_eq!(
        decided(Intrinsic::nat_eql(
            add(x.clone(), y.clone()),
            add(y.clone(), x.clone())
        )),
        Some(true)
    );
    assert_eq!(decided(Intrinsic::nat_lt(x.clone(), y.clone())), None);

    let (m, i) = (sym(0, "m"), sym(1, "i"));
    let widened = image(&m);
    assert_eq!(
        decided(Intrinsic::IntLe(
            int_sum(&widened, &i),
            int_sum(&i, &int_sum(&widened, &int(1)))
        )),
        Some(true)
    );
    assert_eq!(decided(Intrinsic::int_lt(i.clone(), int(0))), None);
}

// A widened natural is the natural it widens, read at `Int`: `m < n` and `Int/of_nat(m) < Int/of_nat(n)` are one view, and its atoms are the naturals', known non-negative.
#[test]
fn a_widened_natural_is_read_as_the_natural_it_widens() {
    let (m, n) = (sym(0, "m"), sym(1, "n"));
    let mut views = LinearViews::default();
    let natural = views
        .view(&Intrinsic::nat_lt(m.clone(), n.clone()))
        .expect("a `Nat` ordering");
    let widened = views
        .view(&Intrinsic::int_lt(image(&m), image(&n)))
        .expect("an `Int` ordering");

    assert_eq!(natural, widened);
    assert_eq!(natural.form().nonnegative.len(), 2);
}

// A reader tells the carrier it read a comparison at, which the view alone does not, and spells each atom of the view as the term it was handed out for.
#[test]
fn a_reader_reports_the_carrier_and_spells_each_atom() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    let mut views = LinearViews::default();
    let (carrier, view) = views
        .read(&Intrinsic::nat_lt(add(x.clone(), nat(1)), y.clone()))
        .expect("a `Nat` ordering");
    assert_eq!(carrier, curios_algebra::Carrier::Natural);

    let spelled = view
        .form()
        .terms
        .iter()
        .flat_map(|(_, monomial)| monomial.atoms().iter().map(|atom| views.term(atom).clone()))
        .collect::<Vec<_>>();
    assert_eq!(spelled.len(), 2);
    assert!(spelled.contains(&x) && spelled.contains(&y));

    let (carrier, _) = views
        .read(&Intrinsic::IntLe(int(0), image(&x)))
        .expect("an `Int` ordering");
    assert_eq!(carrier, curios_algebra::Carrier::Integer);
}

// Two truth values conversion holds one atom agree at every value their symbols take, which is what makes the reading a definitional equation rather than a guess: over a grid of comparisons a truncated difference stands in — bare on either side, floored, against a literal, against a bounded remainder, and at `Int` across a side that may be negative — every pair `same_atom` holds one is held to the carriers' values, and so is every verdict the view decides by its constant alone. The move across the comparison is what puts two spellings in one class, and an inexact one is a false equation congruence carries to `False`. Mutation checks: dropping the `positive` guard from `LinearViews::moved`'s `(AtMost, false)` arm fails this at `x <= y` against `0 <= y - x`, which part at `x = 1, y = 0`; and dropping its `natural_valued` test fails it at `x <= y` against `-1 < Int/of_nat(y - x)`, which part at `x = 1, y = 0`.
#[test]
fn two_truth_values_conversion_holds_one_agree_at_every_valuation() {
    let (x, y, i) = (sym(0, "x"), sym(1, "y"), sym(2, "i"));
    let sub =
        |minuend: Term, subtrahend: Term| Term::intrinsic(Intrinsic::nat_sub(minuend, subtrahend));
    let remainder = Term::intrinsic(Intrinsic::IntRem {
        dividend: image(&x),
        divisor: int(4),
        non_zero: sym(9, "qed"),
    });
    let natural = [
        ("x", x.clone()),
        ("y", y.clone()),
        ("0", nat(0)),
        ("2", nat(2)),
        ("x + 1", add(x.clone(), nat(1))),
        ("x + y", add(x.clone(), y.clone())),
        ("x - y", sub(x.clone(), y.clone())),
        ("y - x", sub(y.clone(), x.clone())),
        ("x - 2", sub(x.clone(), nat(2))),
        ("(x - y) + 1", add(sub(x.clone(), y.clone()), nat(1))),
        ("Int/rem(Int/of_nat(x), 4)", remainder.clone()),
        ("Int/rem(Int/of_nat(x), 4) - y", sub(remainder, y.clone())),
    ];
    let integer = [
        ("Int/of_nat(x)", image(&x)),
        ("Int/of_nat(y)", image(&y)),
        ("i", i.clone()),
        ("+0", int(0)),
        ("+2", int(2)),
        ("-1", int(-1)),
        ("Int/of_nat(y) + i", int_sum(&image(&y), &i)),
        ("Int/of_nat(y) + +2", int_sum(&image(&y), &int(2))),
        ("Int/of_nat(x - y)", image(&sub(x.clone(), y.clone()))),
        ("Int/of_nat(y - x)", image(&sub(y.clone(), x.clone()))),
        (
            "Int/of_nat(x - y) + +1",
            int_sum(&image(&sub(x.clone(), y.clone())), &int(1)),
        ),
    ];
    let nat_relations: [(&str, Relation); 4] = [
        ("<=", |left, right| Intrinsic::NatLe(left, right)),
        ("<", |left, right| Intrinsic::nat_lt(left, right)),
        ("==", |left, right| Intrinsic::nat_eql(left, right)),
        ("!=", |left, right| {
            Intrinsic::nat_eql(left, right).negated()
        }),
    ];
    let int_relations: [(&str, Relation); 4] = [
        ("<=", |left, right| Intrinsic::IntLe(left, right)),
        ("<", |left, right| Intrinsic::int_lt(left, right)),
        ("==", |left, right| Intrinsic::IntEql(left, right)),
        ("!=", |left, right| Intrinsic::IntEql(left, right).negated()),
    ];
    let symbols = [(0, "x"), (1, "y"), (2, "i")];
    let valuations = (0..5u32)
        .flat_map(|a| (0..5u32).flat_map(move |b| (-2..3i32).map(move |c| (a, b, c))))
        .collect::<Vec<_>>();
    let mut grid = Vec::new();
    let mut spelled = |sides: &[(&str, Term)], relations: &[(&str, Relation)]| {
        for (left_name, left) in sides {
            for (right_name, right) in sides {
                for (symbol, spell) in relations {
                    let comparison = spell(left.clone(), right.clone());
                    let table = valuations
                        .iter()
                        .map(|(a, b, c)| {
                            value_at(&comparison, &symbols, &[nat(*a), nat(*b), int(*c)])
                        })
                        .collect::<Vec<_>>();
                    grid.push((
                        format!("{left_name} {symbol} {right_name}"),
                        comparison,
                        table,
                    ));
                }
            }
        }
    };
    spelled(&natural, &nat_relations);
    spelled(&integer, &int_relations);

    let mut held = 0;
    for (at, (this_name, this, here)) in grid.iter().enumerate() {
        if let Some(decided) = LinearView::of(this).and_then(|view| view.decided()) {
            let refuted = here
                .iter()
                .zip(&valuations)
                .find(|(value, _)| **value != decided);
            assert!(
                refuted.is_none(),
                "the view decided `{this_name}` is {decided}, which fails at {:?}",
                refuted.map(|(_, values)| values)
            );
        }
        for (that_name, that, there) in &grid[at + 1..] {
            if !same_atom(
                curios_algebra::Carrier::Boolean,
                &Term::intrinsic(this.clone()),
                &Term::intrinsic(that.clone()),
            ) {
                continue;
            }
            held += 1;
            let apart = here
                .iter()
                .zip(there)
                .zip(&valuations)
                .find(|((here, there), _)| here != there);
            assert!(
                apart.is_none(),
                "conversion holds `{this_name}` and `{that_name}` one truth value, and they part at {:?}",
                apart.map(|(_, values)| values)
            );
        }
    }
    assert!(
        held > 100,
        "a grid that held almost nothing one would hold vacuously: {held} pairs"
    );
}

// A bare truncated difference as one whole side is read across by the adjunction where that is exact, so the comparison and the one the adjunction gives it are one view once aligned, as conversion reads two views (`LinearViews::align`), and agree at every sampled valuation: at most another side, below as the greater side, against the literal zero as the order of its operands, and at any relation across a side at least one. The controls keep the difference an atom — at least, below or equal to a side that may be zero, and a floored difference — so each pair there is two views; and a fact about the atom is read atomic, where the moved reading of `x - y <= x` would hold no atom at all.
#[test]
fn a_bare_difference_is_read_across_its_comparison_where_the_adjunction_is_exact() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));
    let difference = Term::intrinsic(Intrinsic::nat_sub(x.clone(), y.clone()));
    let floored = |term: &Term| Nat::rebuild(1u32.into(), term.clone());
    let moved = [
        (
            Intrinsic::NatLe(difference.clone(), z.clone()),
            Intrinsic::NatLe(x.clone(), add(y.clone(), z.clone())),
        ),
        (
            Intrinsic::nat_lt(z.clone(), difference.clone()),
            Intrinsic::nat_lt(add(y.clone(), z.clone()), x.clone()),
        ),
        (
            Intrinsic::nat_eql(difference.clone(), nat(0)),
            Intrinsic::NatLe(x.clone(), y.clone()),
        ),
        (
            Intrinsic::nat_eql(difference.clone(), nat(0)).negated(),
            Intrinsic::nat_lt(y.clone(), x.clone()),
        ),
        (
            Intrinsic::nat_lt(difference.clone(), floored(&z)),
            Intrinsic::nat_lt(x.clone(), floored(&add(y.clone(), z.clone()))),
        ),
        (
            Intrinsic::NatLe(floored(&z), difference.clone()),
            Intrinsic::NatLe(floored(&add(y.clone(), z.clone())), x.clone()),
        ),
        (
            Intrinsic::nat_eql(difference.clone(), floored(&z)),
            Intrinsic::nat_eql(x.clone(), floored(&add(y.clone(), z.clone()))),
        ),
    ];
    let kept = [
        (
            Intrinsic::NatLe(z.clone(), difference.clone()),
            Intrinsic::NatLe(add(y.clone(), z.clone()), x.clone()),
        ),
        (
            Intrinsic::nat_lt(difference.clone(), z.clone()),
            Intrinsic::nat_lt(x.clone(), add(y.clone(), z.clone())),
        ),
        (
            Intrinsic::nat_eql(difference.clone(), z.clone()),
            Intrinsic::nat_eql(x.clone(), add(y.clone(), z.clone())),
        ),
        (
            Intrinsic::NatLe(floored(&difference), z.clone()),
            Intrinsic::NatLe(floored(&x), add(y.clone(), z.clone())),
        ),
    ];

    let symbols = [(0, "x"), (1, "y"), (2, "z")];
    let aligned = |views: &mut LinearViews, comparison: &Intrinsic| {
        views
            .view(comparison)
            .map(|view| view.form.aligned(view.relation))
    };
    for (written, across) in &moved {
        let mut views = LinearViews::default();
        assert_eq!(
            aligned(&mut views, written),
            aligned(&mut views, across),
            "{written:?} is one view with {across:?}"
        );
        for a in 0..4 {
            for b in 0..4 {
                for c in 0..4 {
                    let values = [nat(a), nat(b), nat(c)];
                    assert_eq!(
                        value_at(written, &symbols, &values),
                        value_at(across, &symbols, &values),
                        "{written:?} against {across:?} at x = {a}, y = {b}, z = {c}"
                    );
                }
            }
        }
    }
    for (written, across) in &kept {
        let mut views = LinearViews::default();
        assert_ne!(
            aligned(&mut views, written),
            aligned(&mut views, across),
            "{written:?} keeps its difference an atom apart from {across:?}"
        );
    }

    let within = Intrinsic::NatLe(difference.clone(), x.clone());
    let mut views = LinearViews::default();
    let (_, atomic) = views.read_atomic(&within).expect("a `Nat` ordering");
    assert!(
        atomic.form().terms.iter().any(|(_, monomial)| monomial
            .atoms()
            .iter()
            .any(|atom| *views.term(atom) == difference)),
        "read atomic, `x - y <= x` holds the difference as an atom"
    );
    let (_, moved) = views.read(&within).expect("a `Nat` ordering");
    assert!(
        moved.form().terms.iter().all(|(_, monomial)| monomial
            .atoms()
            .iter()
            .all(|atom| *views.term(atom) != difference)),
        "read across, it holds none"
    );
}

// A view is the difference of the sides, so a summand both sides hold moves none of it, the adjunction's move included: a difference left alone once that summand cancels is read across as one written alone is. Each row of the adjunction's grid, moved or kept, written again with `w` on both sides is the view the row is and agrees with it at every sampled valuation; so is `x + 1 <= x + (n - x)` beside `1 <= n - x`, whose summand is the difference's own subtrahend, and a row at `Int` over widened naturals. The control keeps a difference beside another summand on its own side an atom: moved, `(x - y) + w <= z` would be read as `x + w <= y + z`, which a valuation refutes.
#[test]
fn a_summand_both_sides_hold_moves_no_view() {
    let (x, y, z, w) = (sym(0, "x"), sym(1, "y"), sym(2, "z"), sym(3, "w"));
    let difference = Term::intrinsic(Intrinsic::nat_sub(x.clone(), y.clone()));
    let from_x = Term::intrinsic(Intrinsic::nat_sub(y.clone(), x.clone()));
    let floored = |term: &Term| Nat::rebuild(1u32.into(), term.clone());
    let with_w = |term: &Term| add(w.clone(), term.clone());
    let d = &difference;
    let rows = [
        (
            Intrinsic::NatLe(d.clone(), z.clone()),
            Intrinsic::NatLe(with_w(d), with_w(&z)),
        ),
        (
            Intrinsic::nat_lt(z.clone(), d.clone()),
            Intrinsic::nat_lt(with_w(&z), with_w(d)),
        ),
        (
            Intrinsic::nat_eql(d.clone(), nat(0)),
            Intrinsic::nat_eql(with_w(d), w.clone()),
        ),
        (
            Intrinsic::nat_eql(d.clone(), nat(0)).negated(),
            Intrinsic::nat_eql(with_w(d), w.clone()).negated(),
        ),
        (
            Intrinsic::nat_lt(d.clone(), floored(&z)),
            Intrinsic::nat_lt(with_w(d), floored(&with_w(&z))),
        ),
        (
            Intrinsic::NatLe(floored(&z), d.clone()),
            Intrinsic::NatLe(floored(&with_w(&z)), with_w(d)),
        ),
        (
            Intrinsic::nat_eql(d.clone(), floored(&z)),
            Intrinsic::nat_eql(with_w(d), floored(&with_w(&z))),
        ),
        (
            Intrinsic::NatLe(z.clone(), d.clone()),
            Intrinsic::NatLe(with_w(&z), with_w(d)),
        ),
        (
            Intrinsic::nat_lt(d.clone(), z.clone()),
            Intrinsic::nat_lt(with_w(d), with_w(&z)),
        ),
        (
            Intrinsic::nat_eql(d.clone(), z.clone()),
            Intrinsic::nat_eql(with_w(d), with_w(&z)),
        ),
        (
            Intrinsic::NatLe(floored(d), z.clone()),
            Intrinsic::NatLe(floored(&with_w(d)), with_w(&z)),
        ),
        (
            Intrinsic::NatLe(nat(1), from_x.clone()),
            Intrinsic::NatLe(floored(&x), add(x.clone(), from_x.clone())),
        ),
        (
            Intrinsic::IntLe(image(d), image(&z)),
            Intrinsic::IntLe(
                int_sum(&image(&w), &image(d)),
                int_sum(&image(&w), &image(&z)),
            ),
        ),
    ];

    let symbols = [(0, "x"), (1, "y"), (2, "z"), (3, "w")];
    let valuations = || {
        (0..4).flat_map(|a| {
            (0..4).flat_map(move |b| {
                (0..4).flat_map(move |c| (0..4).map(move |e| [nat(a), nat(b), nat(c), nat(e)]))
            })
        })
    };
    for (alone, padded) in &rows {
        let mut views = LinearViews::default();
        assert_eq!(
            views.view(alone),
            views.view(padded),
            "{padded:?} is the view {alone:?} is"
        );
        for values in valuations() {
            assert_eq!(
                value_at(alone, &symbols, &values),
                value_at(padded, &symbols, &values),
                "{alone:?} against {padded:?} at {values:?}"
            );
        }
    }

    let beside = Intrinsic::NatLe(add(d.clone(), w.clone()), z.clone());
    let across = Intrinsic::NatLe(add(x.clone(), w.clone()), add(y.clone(), z.clone()));
    let mut views = LinearViews::default();
    assert_ne!(
        views.view(&beside),
        views.view(&across),
        "a difference beside another summand on its own side stays an atom"
    );
    assert!(
        valuations()
            .any(|values| value_at(&beside, &symbols, &values)
                != value_at(&across, &symbols, &values)),
        "moving it would read another proposition"
    );
}
