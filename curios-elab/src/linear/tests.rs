//! What a table of atoms reads of a term: which terms it holds one atom, how far a number is taken apart, and that a reading's form states of its atoms what the comparison states of its sides.

use {
    super::*,
    crate::{Context, convert::test_support::*},
    curios_core::{Build, Free, Level, UniverseRole, Variance},
};

fn sym(index: u32, hint: &'static str) -> Term {
    Term::free_var(&Free::local(u64::from(index), Some(hint)))
}

fn image(natural: &Term) -> Term {
    Term::intrinsic(Intrinsic::NatToInt(natural.clone()))
}

fn difference(left: &Term, right: &Term) -> Term {
    Term::intrinsic(Intrinsic::IntSub(left.clone(), right.clone()))
}

/// The form of `left <= right` at `carrier`, read over `atoms`.
fn form(
    context: &mut Context,
    atoms: &mut Atoms,
    carrier: Integral,
    left: &Term,
    right: &Term,
) -> LinearForm {
    let [left, right] = [left, right].map(|side| {
        let reading = atoms.read(context, carrier, side).expect("a number reads");
        Polynomial::of(context, &reading).expect("a small number is within the budget")
    });
    LinearForm::difference(left, right)
}

/// The terms of the atoms `form` stands on, in their order.
fn named(atoms: &Atoms, form: &LinearForm) -> Vec<Term> {
    form.terms
        .iter()
        .flat_map(|(_, monomial)| monomial.atoms())
        .map(|&atom| atoms.term(atom).clone())
        .collect()
}

// A form is the difference of the sides, so how the sums were written — nested, commuted, or with a summand on the other side — is not part of it, and neither is whether a product was written over a sum or over each summand: `x + (y + z) <= w` and `(z + y) + x <= w` are one form, and so are `(x + 1) * y <= z` and `x * y + y <= z`, and `i <= k - j` and `i + j <= k` at `Int`.
#[test]
fn a_form_does_not_depend_on_how_its_sides_are_written() {
    let (x, y, z, w) = (sym(0, "x"), sym(1, "y"), sym(2, "z"), sym(3, "w"));
    let (mut context, mut atoms) = (context(), Atoms::default());
    let natural = Integral::Natural;
    let sum = |left: &Term, right: &Term| natural.sum(left.clone(), right.clone());
    let product = |left: &Term, right: &Term| natural.product(left.clone(), right.clone());
    let pairs = [
        (
            [sum(&x, &sum(&y, &z)), w.clone()],
            [sum(&sum(&z, &y), &x), w],
        ),
        ([sum(&x, &y), sum(&z, &y)], [x.clone(), z.clone()]),
        (
            [product(&sum(&x, &natural.literal(1u32)), &y), z.clone()],
            [sum(&product(&y, &x), &y), z],
        ),
    ];
    for ([left, right], [low, high]) in pairs {
        let one = form(&mut context, &mut atoms, natural, &left, &right);
        let other = form(&mut context, &mut atoms, natural, &low, &high);
        assert!(!one.terms.is_empty());
        assert_eq!(one, other);
    }

    let (i, j, k) = (sym(4, "i"), sym(5, "j"), sym(6, "k"));
    let integer = Integral::Integer;
    let moved = form(&mut context, &mut atoms, integer, &i, &difference(&k, &j));
    let summed = form(&mut context, &mut atoms, integer, &integer.sum(i, j), &k);
    assert_eq!(moved, summed);
}

// A widened natural is the natural it widens, read at `Int`: `m <= n` and `Int/of_nat(m) <= Int/of_nat(n)` are one form, whose atoms are naturals.
#[test]
fn a_widened_natural_is_read_as_the_natural_it_widens() {
    let (m, n) = (sym(0, "m"), sym(1, "n"));
    let (mut context, mut atoms) = (context(), Atoms::default());
    let natural = form(&mut context, &mut atoms, Integral::Natural, &m, &n);
    let widened = form(
        &mut context,
        &mut atoms,
        Integral::Integer,
        &image(&m),
        &image(&n),
    );

    assert_eq!(natural, widened);
    assert!(natural.is_natural());
    assert_eq!(named(&atoms, &natural), [m, n]);
}

// A truncated difference is one atom wherever it stands: `x - y <= z`, which the adjunction makes `x <= y + z`, is a form over the difference and `z`, since what a proof sums is facts about the atom.
#[test]
fn a_truncated_difference_is_an_atom() {
    let (x, y, z) = (sym(0, "x"), sym(1, "y"), sym(2, "z"));
    let truncated = Term::intrinsic(Intrinsic::nat_sub(x, y));
    let (mut context, mut atoms) = (context(), Atoms::default());
    let form = form(&mut context, &mut atoms, Integral::Natural, &truncated, &z);

    assert_eq!(named(&atoms, &form), [truncated, z]);
}

// Two terms conversion holds one are one atom, each reading's among those of the readings before it: `f(x + 1)` and `f(k)` where `k` is a `let` for `x + 1`, whose arguments no reduction opens in place.
#[test]
fn terms_conversion_holds_one_are_one_atom() {
    let (f, x) = (sym(0, "f"), sym(1, "x"));
    let mut context = context();
    let raised = Integral::Natural.sum(x, Integral::Natural.literal(1u32));
    let named = context.fresh(Some("k"));
    let call = |argument: Term| Term::apply(f.clone(), [argument]);
    context.define_assuming(&named, &Integral::Natural.type_(), &raised);
    let mut atoms = Atoms::default();
    let [left, right] = [raised, Term::free_var(&named)].map(call);
    let found = form(&mut context, &mut atoms, Integral::Natural, &left, &right);

    assert_eq!(found.terms, []);
}

// A form states of its atoms what the comparison states of its sides, at every value sampled: `2 * x + y <= x + 3` at `Nat` and `i - Int/of_nat(x) <= -2` at `Int`.
#[test]
fn a_form_states_what_its_comparison_states() {
    let (x, y, i) = (sym(0, "x"), sym(1, "y"), sym(2, "i"));
    let (mut context, mut atoms) = (context(), Atoms::default());
    let natural = Integral::Natural;
    let twice = natural.product(natural.literal(2u32), x.clone());
    let low = natural.sum(twice, y.clone());
    let high = natural.sum(x.clone(), natural.literal(3u32));
    let at_nat = form(&mut context, &mut atoms, natural, &low, &high);
    let below = Term::intrinsic(Intrinsic::Int(Integer::from(-2)));
    let low = difference(&i, &image(&x));
    let at_int = form(&mut context, &mut atoms, Integral::Integer, &low, &below);
    for (a, b, c) in (0..5).flat_map(|a| (0..5).flat_map(move |b| (-5..5).map(move |c| (a, b, c))))
    {
        let states = |form: &LinearForm| {
            let sum =
                form.terms
                    .iter()
                    .fold(form.constant.clone(), |sum, (coefficient, monomial)| {
                        monomial
                            .atoms()
                            .iter()
                            .fold(coefficient.clone(), |product, &atom| {
                                let value = match atoms.term(atom) {
                                    term if *term == x => a,
                                    term if *term == y => b,
                                    term if *term == i => c,
                                    term => {
                                        panic!("an atom neither side is written over: {term:?}")
                                    }
                                };
                                product * Integer::from(value)
                            })
                            + sum
                    });
            sum <= Integer::from(0)
        };
        assert_eq!(states(&at_nat), 2 * a + b <= a + 3, "x = {a}, y = {b}");
        assert_eq!(states(&at_int), c - a <= -2, "x = {a}, i = {c}");
    }
}

// A part is spelled as the term it reads back as, a natural widened at `Int`, and one no natural is has no spelling at `Nat`.
#[test]
fn a_part_is_spelled_as_a_term_that_reads_back_as_it() {
    let (x, y, i) = (sym(0, "x"), sym(1, "y"), sym(2, "i"));
    let (mut context, mut atoms) = (context(), Atoms::default());
    let natural = Integral::Natural;
    let low = natural.sum(
        natural.product(natural.literal(3u32), natural.product(x.clone(), y.clone())),
        natural.literal(2u32),
    );
    let bound = form(&mut context, &mut atoms, natural, &low, &y);
    for carrier in [natural, Integral::Integer] {
        let [low, high] = bound.sides().map(|side| {
            atoms
                .spell(carrier, &side)
                .expect("a side of naturals has no coefficient below nought")
        });
        assert_eq!(
            form(&mut context, &mut atoms, carrier, &low, &high),
            bound,
            "at {carrier:?}"
        );
    }

    let bound = form(&mut context, &mut atoms, Integral::Integer, &i, &image(&x));
    let [low, _] = bound.sides();
    assert_eq!(atoms.spell(natural, &low), None);
}

/// Quotients by three literals are three atoms with nothing asked of conversion; by one literal, over three numbers, they are three once compared.
#[test]
fn quotients_by_different_literals_are_told_apart_unasked() {
    let spent = |divisors: [u32; 3]| {
        let mut context = context();
        let quotients = (0..)
            .zip(divisors)
            .map(|(index, divisor)| {
                let quotient = Term::intrinsic(Intrinsic::NatDiv {
                    dividend: sym(index, "x"),
                    divisor: Integral::Natural.literal(divisor),
                    non_zero: sym(3, "p"),
                });
                (Integral::Natural, quotient)
            })
            .collect::<Vec<_>>();
        let before = context.remaining_budget();
        let atoms = Classes::default()
            .join(&mut context, &quotients)
            .expect("the classing answers");
        let places = atoms.iter().map(|atom| atom.place()).collect::<Vec<_>>();
        assert_eq!(places, [0, 1, 2]);

        before - context.remaining_budget()
    };

    assert_eq!(spent([3, 5, 7]), 0);
    assert_ne!(spent([7, 7, 7]), 0);
}

/// A use one with no class as the two stand, which two classes apart would each take once its open level is joined, joins neither, in whichever order the classing meets the three. Under `w`, over `Wrap` invariant in its level, `w(Wrap.{u}(Nat))` beside `w(Wrap.{0}(Nat))` and `w(Wrap.{1}(Nat))` is joined to neither and its level is left open, where joining it to the class met first would part it from the other. The control is the same use beside one class, which it joins in either order.
#[test]
fn a_use_two_classes_apart_would_take_once_joined_joins_neither() {
    let joins = |order: &[usize]| {
        let mut context = context();
        declare_wrap(&mut context, Variance::Invariant);
        let [reader, over] = ["w", "A"].map(|hint| context.fresh(Some(hint)));
        let type_ = Term::func_type([(over, Term::type_at(Level::constant(1)))], nat_type());
        context.assume(&reader, &type_);
        let w = Term::free_var(&reader);
        let open = Level::meta(context.universes_mut().fresh(UniverseRole::Flexible, None));
        let calls = [Level::constant(0), open, Level::constant(1)].map(|level| {
            Term::apply(
                w.clone(),
                [Term::induct_type_at(
                    nominal("Wrap"),
                    [level],
                    [nat_type()],
                    Vec::<Term>::new(),
                )],
            )
        });
        let atoms = order
            .iter()
            .map(|&at| (Integral::Natural, calls[at].clone()))
            .collect::<Vec<_>>();
        let before = context.universes().state_token();
        Classes::default()
            .join(&mut context, &atoms)
            .expect("the classing answers");

        !context
            .universes()
            .state_token()
            .requires_the_same_as(&before)
    };

    for order in [
        [0, 1, 2],
        [0, 2, 1],
        [1, 0, 2],
        [1, 2, 0],
        [2, 0, 1],
        [2, 1, 0],
    ] {
        assert!(!joins(&order), "the open level is joined in {order:?}");
    }
    for order in [[0, 1], [1, 0]] {
        assert!(
            joins(&order),
            "beside one class the use joins it in {order:?}"
        );
    }
}
