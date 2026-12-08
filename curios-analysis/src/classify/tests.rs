//! Classing what the carriers' readers read: which terms are handed out as atoms, which pairs a judge is asked about, a pair read back one spelling to a class, and an operation held to another by its own reader.

use {
    super::{test_support::*, *},
    curios_algebra::Operation,
    curios_common::Qualifier,
    curios_core::{
        Cases, Free, Global, Intrinsic, Level, Match, Nat, Reducer, Subterm, Term, int_same,
        reduce_intrinsic,
    },
    std::{convert::Infallible, iter},
};

fn applied(head: u32, hint: &'static str, argument: Term) -> Term {
    Term::apply(
        Term::free_var(&Free::local(u64::from(head), Some(hint))),
        [argument],
    )
}

/// A call of the definition `name`, over one argument.
fn defined(name: &'static str, argument: Term) -> Term {
    Term::apply(
        Term::instance(Global::Authored(Qualifier::from([name])), Vec::new()),
        [argument],
    )
}

fn int_add(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::IntAdd(left, right))
}

fn int_mul(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::IntMul(left, right))
}

fn mul(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::nat_mul(left, right))
}

fn pow(base: &Term, exponent: &Term) -> Term {
    Term::intrinsic(Intrinsic::NatPow(base.clone(), exponent.clone()))
}

fn nat_min(left: &Term, right: &Term) -> Term {
    Term::intrinsic(Intrinsic::NatMin(left.clone(), right.clone()))
}

/// `term` as the folds leave it, so a fixture stands in the normal form a reduct does.
fn reduced(term: Term) -> Term {
    Folding
        .reduce(term)
        .expect("the folding reducer spends nothing")
}

/// A product of two symbolic sums the fold leaves stuck, `(a + w + 1) * (w + a + 1)`, and the sum it distributes to as the fold writes it.
fn stuck_product_and_its_distribution(a: &Term, w: &Term) -> (Term, Term) {
    let sum =
        |first: &Term, second: &Term| reduced(add(add(first.clone(), second.clone()), lit(1)));
    let product = reduced(mul(sum(a, w), sum(w, a)));
    let twice = |term: Term| mul(lit(2), term);
    let distribution = reduced(add(
        add(
            add(
                add(
                    add(mul(a.clone(), a.clone()), twice(mul(a.clone(), w.clone()))),
                    mul(w.clone(), w.clone()),
                ),
                twice(a.clone()),
            ),
            twice(w.clone()),
        ),
        lit(1),
    ));
    assert!(Nat::stuck_product(&product) && !Nat::has_stuck_product(&distribution));
    (product, distribution)
}

/// A product the fold leaves stuck is one node with the sum it distributes to, to every reader above it: `pow(P, y) * pow(P, z)` against `pow(D, y) * pow(D, z)`, `P` the product and `D` its distribution, is spelled as one term with no checker asked, where the product reader pairs nothing of the pair as written since the two bases are two atoms to it; and so under `Nat/min`. Against the distribution of another polynomial, `D + 1`, the two stay apart.
#[test]
fn a_product_the_fold_leaves_stuck_is_one_node_with_its_distribution() {
    let (a, w, y, z) = (sym(1, "a"), sym(2, "w"), sym(3, "y"), sym(4, "z"));
    let (product, distribution) = stuck_product_and_its_distribution(&a, &w);
    let powers = |base: &Term| mul(pow(base, &y), pow(base, &z));
    let (this, that) = (powers(&product), powers(&distribution));
    assert!(!classable(&atoms(&this, &that)));

    let (classed_this, classed_that) =
        layered(&mut Inert, &this, &that).expect("one polynomial is one node");
    assert_eq!(classed_this, classed_that);

    let mins = |base: &Term| add(nat_min(base, &y), nat_min(base, &z));
    let (classed_this, classed_that) = layered(&mut Inert, &mins(&product), &mins(&distribution))
        .expect("one polynomial is one node under a lattice operation");
    assert_eq!(classed_this, classed_that);

    let bumped = reduced(add(distribution, lit(1)));
    let apart = layered(&mut Inert, &this, &powers(&bumped));
    assert!(apart.is_none_or(|(this, that)| this != that));
}

/// Two nodes over one set of atoms that are two polynomials are read against nothing: their images part, so no normal form is taken, which is what keeps a web of products each naming the one before it from being distributed level against level. A pair that is one polynomial has its normal form taken once, to be read.
#[test]
fn two_polynomials_over_one_atom_set_cost_no_distribution() {
    let (a, w, y, z) = (sym(1, "a"), sym(2, "w"), sym(3, "y"), sym(4, "z"));
    let (product, distribution) = stuck_product_and_its_distribution(&a, &w);
    let other = reduced(mul(
        reduced(add(add(a.clone(), w.clone()), lit(1))),
        reduced(add(add(w.clone(), a.clone()), lit(2))),
    ));
    assert!(Nat::stuck_product(&other));
    let powers = |base: &Term| mul(pow(base, &y), pow(base, &z));

    let mut classes = Classes::default();
    let apart = classed(&mut Inert, &powers(&product), &powers(&other), &mut classes)
        .expect("the inert reducer spends nothing");
    assert!(apart.is_none_or(|(this, that)| this != that));
    assert!(classes.canonical.is_empty());

    let mut classes = Classes::default();
    classed(
        &mut Inert,
        &powers(&product),
        &powers(&distribution),
        &mut classes,
    )
    .expect("the inert reducer spends nothing");
    assert!(!classes.canonical.is_empty());
}

/// The root pair is the chain's to distribute, before its peels and not against a literal: a stuck sum classed against `0` is held in no bucket with a partner, so no normal form is taken.
#[test]
fn the_root_pair_against_a_literal_distributes_nothing() {
    let (a, w, y) = (sym(1, "a"), sym(2, "w"), sym(3, "y"));
    let (product, _) = stuck_product_and_its_distribution(&a, &w);
    let stuck = reduced(add(product, y));
    assert!(Nat::has_stuck_product(&stuck));

    let mut classes = Classes::default();
    classed(&mut Inert, &stuck, &lit(0), &mut classes).expect("the inert reducer spends nothing");
    assert!(classes.canonical.is_empty());
}

/// The atoms of a pair, through the reducer that reduces nothing, so an atom is the operand as it was written.
fn atoms(this: &Term, that: &Term) -> Vec<Term> {
    atoms_of(&mut Inert, this, that).expect("the inert reducer spends nothing")
}

/// The judge a checker's conversion is here, a checker whose levels are all decided: two applications are one where they are of one head and their arguments are one sum up to the order of its summands.
fn commuted(asked: ClassAsked<'_>) -> Result<ClassFound, Infallible> {
    let argument = |term: &Term| match &**term {
        Subterm::Apply(apply) => Some((apply.head.clone(), apply.arguments[0].term.clone())),
        _ => None,
    };
    ClassFound::decided(asked, |this, that| {
        Ok(match (argument(this), argument(that)) {
            (Some((this_head, this)), Some((that_head, that))) if this_head == that_head => {
                one_sum(&this, &that)
            }
            _ => false,
        })
    })
}

/// Whether two sums are one up to the order of their summands.
fn one_sum(this: &Term, that: &Term) -> bool {
    let (this, mut that) = (summands(this), summands(that));
    this.len() == that.len()
        && this.iter().all(|summand| {
            that.iter()
                .position(|other| other == summand)
                .map(|at| that.swap_remove(at))
                .is_some()
        })
}

/// The summands of a sum, in the order they are written.
fn summands(term: &Term) -> Vec<Term> {
    match &**term {
        Subterm::Intrinsic(Intrinsic::NatAdd(left, right)) => {
            [summands(left), summands(right)].concat()
        }
        _ => vec![term.clone()],
    }
}

fn classes(atoms: &[Term]) -> Classes {
    let Ok(classes) = Classes::of(atoms, None, commuted);
    classes
}

/// Whether some atom joined another's class.
fn joined(classes: &Classes) -> bool {
    !classes.representatives.is_empty()
}

#[test]
fn an_atom_is_an_operand_that_is_no_operation_of_the_algebra() {
    let (a, b, c) = (sym(1, "a"), sym(2, "b"), sym(3, "c"));
    let call = applied(10, "f", add(a.clone(), b.clone()));
    // The sum is a layer of the walk, and the call is an atom whole: its argument's own sum is no atom of the pair.
    assert_eq!(
        atoms(&add(call.clone(), c.clone()), &add(c.clone(), call.clone())),
        vec![call, c]
    );
}

#[test]
fn a_pair_neither_side_of_which_is_read_into_has_no_atoms() {
    let (a, b) = (sym(1, "a"), sym(2, "b"));
    // Two calls of one head are each the whole of their side: the only pair to class would be the pair being decided.
    let this = applied(10, "f", add(a.clone(), b.clone()));
    let that = applied(10, "f", add(b.clone(), a.clone()));
    assert!(atoms(&this, &that).is_empty());

    // So are two quotients: each is handed out whole, which would hand the pair back as its own two atoms.
    let (p, q) = (sym(5, "p"), sym(6, "q"));
    let this = quotient(add(a.clone(), b.clone()), sym(3, "c"), p);
    let that = quotient(add(b, a), sym(3, "c"), q);
    assert!(atoms(&this, &that).is_empty());
}

#[test]
fn two_calls_of_definitions_may_be_one_whatever_their_heads_and_two_paths_over_locals_only_over_one()
 {
    let (a, b) = (sym(1, "a"), sym(2, "b"));
    let this = defined("f", add(a.clone(), b.clone()));
    let that = defined("f", add(b.clone(), a.clone()));
    let other = defined("g", add(b.clone(), a.clone()));
    assert!(classable(&[this.clone(), that]));
    assert!(classable(&[this.clone(), other]));
    // A call may be one with a stuck `match`, as a definition's call is with its own unfolding.
    let matched = Term::from(Subterm::Match(Match {
        head: sym(3, "p"),
        goal: Term::intrinsic(Intrinsic::NatType),
        cases: Cases::Bool {
            false_case: a.clone(),
            true_case: b.clone(),
        },
    }));
    assert!(classable(&[this.clone(), matched.clone()]));
    // A value is one only with a value of its own former, which no call or `match` is.
    let paired = Term::tuple([a.clone(), b.clone()]);
    assert!(classable(&[
        paired.clone(),
        Term::tuple([b.clone(), a.clone()])
    ]));
    assert!(!classable(&[paired.clone(), this.clone()]));
    assert!(!classable(&[paired, matched.clone()]));
    // A variable converts with nothing but itself, so no judge is asked about one, and a path over a local is one only with a path over that local: a call through it, or a field of it, beside a call through it.
    assert!(!classable(&[this.clone(), a.clone()]));
    let through = applied(10, "h", add(a.clone(), b.clone()));
    assert!(classable(&[
        through.clone(),
        applied(10, "h", add(b.clone(), a.clone()))
    ]));
    assert!(classable(&[through.clone(), Term::proj(sym(10, "h"), 0)]));
    assert!(!classable(&[
        through.clone(),
        applied(11, "k", add(a.clone(), b.clone()))
    ]));
    assert!(!classable(&[through.clone(), this.clone()]));
    assert!(!classable(&[through, matched]));
    assert!(!classable(&[Term::proj(a.clone(), 0), this.clone()]));

    let length = |bytes: Term| Term::intrinsic(Intrinsic::bytes_len(bytes));
    let (s, t) = (sym(3, "s"), sym(4, "t"));
    let truncated = Term::intrinsic(Intrinsic::FltToNat {
        flt: sym(5, "f"),
        non_neg: sym(6, "p"),
    });
    assert!(classable(&[length(s.clone()), length(t)]));
    assert!(!classable(&[length(s.clone()), truncated]));
    assert!(!classable(&[length(s), this]));
}

#[test]
fn a_judge_is_asked_about_every_pair_but_one_conversion_answers_no_of() {
    let (a, b) = (sym(1, "a"), sym(2, "b"));
    let length = Term::intrinsic(Intrinsic::bytes_len(sym(3, "s")));
    let atoms = [
        defined("f", add(a.clone(), b.clone())),
        defined("g", add(a.clone(), b.clone())),
        defined("f", add(b.clone(), a.clone())),
        length,
        applied(12, "h", add(a.clone(), b.clone())),
        applied(12, "h", add(b.clone(), a.clone())),
        a,
    ];
    let mut asked = Vec::new();
    let Ok(classes) = Classes::of(&atoms, None, |question| {
        let (_, pair) = recorded(question);
        asked.push((pair[0].clone(), pair[1].clone()));
        commuted(question)
    });
    assert_eq!(
        asked,
        vec![
            (atoms[0].clone(), atoms[1].clone()),
            (atoms[0].clone(), atoms[2].clone()),
            (atoms[4].clone(), atoms[5].clone()),
        ]
    );
    assert!(joined(&classes));
}

#[test]
fn commuted_sums_inside_the_summands_of_a_sum_meet_once_classed() {
    let (a, b, c) = (sym(1, "a"), sym(2, "b"), sym(3, "c"));
    let this = add(
        applied(10, "f", add(a.clone(), b.clone())),
        applied(11, "g", c.clone()),
    );
    let that = add(applied(11, "g", c), applied(10, "f", add(b, a)));
    assert!(!Nat::same(&this, &that));

    let mut classes = classes(&atoms(&this, &that));
    let (this, that) = classed(&mut Inert, &this, &that, &mut classes)
        .expect("the inert reducer spends nothing")
        .expect("one atom joined another's class");
    assert!(Nat::same(&this, &that));
}

#[test]
fn commuted_sums_inside_the_factors_of_an_int_product_meet_once_classed() {
    let (i, j, k) = (sym(1, "i"), sym(2, "j"), sym(3, "k"));
    let call = |left: &Term, right: &Term| applied(10, "h", int_add(left.clone(), right.clone()));
    let this = int_mul(call(&i, &j), applied(11, "e", k.clone()));
    let that = int_mul(applied(11, "e", k), call(&j, &i));
    assert!(!int_same(&this, &that));

    let Ok(mut classes) = Classes::of(&atoms(&this, &that), None, |_| {
        Ok::<_, Infallible>(ClassFound::One)
    });
    let (this, that) = classed(&mut Inert, &this, &that, &mut classes)
        .expect("the inert reducer spends nothing")
        .expect("one atom joined another's class");
    assert!(int_same(&this, &that));
}

#[test]
fn a_partition_that_joins_nothing_hands_nothing_back() {
    let (a, b) = (sym(1, "a"), sym(2, "b"));
    let this = add(applied(10, "f", a.clone()), b.clone());
    let that = add(b, applied(11, "g", a));
    let mut classes = classes(&atoms(&this, &that));
    assert!(!joined(&classes));
    assert_eq!(classed(&mut Inert, &this, &that, &mut classes), Ok(None));
}

/// A term read with nothing beside it is its own atom where it is no operation of the algebra, which is the pair `atoms_of` hands nothing back for.
#[test]
fn a_term_read_alone_is_its_own_atom_where_it_is_no_operation() {
    let (a, b, c) = (sym(1, "a"), sym(2, "b"), sym(3, "c"));
    let call = applied(10, "f", add(a, b));
    let alone = |term: &Term| atoms_in(&mut Inert, term).expect("the inert reducer spends nothing");
    assert_eq!(alone(&call), vec![call.clone()]);
    assert_eq!(alone(&add(call.clone(), c.clone())), vec![call, c]);
}

/// A reader that keeps its classes meets an atom a second time in another term: it joins the class the first reading opened, and a term read after is spelled with that class's representative whether it is an operation over the atom or is the atom itself.
///
/// Mutation-checked: a `join` that opens its classes afresh at each call leaves the second call an atom of its own.
#[test]
fn an_atom_read_later_joins_the_class_an_earlier_reading_opened() {
    let (a, b, c) = (sym(1, "a"), sym(2, "b"), sym(3, "c"));
    let first = applied(10, "f", add(a.clone(), b.clone()));
    let second = applied(10, "f", add(b, a));
    let alone = |term: &Term| atoms_in(&mut Inert, term).expect("the inert reducer spends nothing");
    let read = |term: &Term, classes: &mut Classes| {
        classed_in(&mut Inert, term, classes).expect("the inert reducer spends nothing")
    };

    let mut classes = Classes::default();
    let Ok(()) = classes.join(&alone(&add(first.clone(), c.clone())), None, commuted);
    assert!(!joined(&classes));
    assert_eq!(
        read(&add(first.clone(), c.clone()), &mut classes),
        add(first.clone(), c.clone())
    );

    let Ok(()) = classes.join(&alone(&second), None, commuted);
    assert!(joined(&classes));
    assert_eq!(read(&second, &mut classes), first);
    // The sum over it is the sum the first reading met, commuted, which its own reader holds one with it.
    assert_eq!(
        read(&add(c.clone(), second), &mut classes),
        add(first.clone(), c)
    );
    // The representative reads as itself.
    assert_eq!(read(&first, &mut classes), first);
}

/// An atom the classes already hold is asked about no more, neither a representative nor an atom that joined one, so reading a term again costs no question.
///
/// Mutation-checked: a `join` that skips nothing asks about the second call against the first once more.
#[test]
fn an_atom_already_classed_is_asked_about_no_more() {
    let (a, b) = (sym(1, "a"), sym(2, "b"));
    let first = applied(10, "f", add(a.clone(), b.clone()));
    let second = applied(10, "f", add(b, a));

    let mut asked = 0;
    let mut counted = |question: ClassAsked<'_>| {
        asked += 1;
        commuted(question)
    };
    let mut classes = Classes::default();
    let Ok(()) = classes.join(&[first.clone(), second.clone()], None, &mut counted);
    let Ok(()) = classes.join(&[second, first], None, &mut counted);
    assert_eq!(asked, 1);
}

/// `operation` as its fold leaves it stuck, folded once more over its atoms as `commuted` classes them: what a checker's reducer does at a stuck fold, with the judge standing for its conversion.
fn taken_again(operation: Intrinsic) -> Option<Term> {
    let stuck: Term = reduce_intrinsic(&mut Folding, &operation)
        .expect("the folding reducer spends nothing")
        .into();
    let Subterm::Intrinsic(stuck) = &*stuck else {
        panic!("the fold left no operation to take again: {stuck:?}");
    };
    let mut within =
        atoms_within(&mut Inert, stuck, &[]).expect("the inert reducer spends nothing");
    let Ok(()) = within.class(None, commuted);
    let (folded, _) =
        refold(&mut Folding, stuck, within, &[]).expect("the folding reducer spends nothing");
    folded
}

/// An equality, an ordering and a truncated difference over two calls a judge holds one are each stuck to a fold that pairs atoms by identity, and each is decided once the fold is taken again over one spelling to the class. A difference's fold cancels what its two operands share, which no reader of a pair reads, so it is here by name.
///
/// Mutation-checked with the test below: a `refold` that keeps whatever the classed fold built passes this one.
#[test]
fn a_fold_over_atoms_classed_as_one_is_taken_again() {
    let (a, b) = (sym(1, "a"), sym(2, "b"));
    let this = applied(10, "f", add(a.clone(), b.clone()));
    let that = applied(10, "f", add(b, a));

    let equal = taken_again(Intrinsic::nat_eql(this.clone(), that.clone()));
    assert_eq!(equal.and_then(|term| term.as_bool()), Some(true));
    let at_most = taken_again(Intrinsic::nat_le(this.clone(), that.clone()));
    assert_eq!(at_most.and_then(|term| term.as_bool()), Some(true));
    assert_eq!(taken_again(Intrinsic::nat_sub(this, that)), Some(lit(0)));
}

/// A sign copied from a value the judge holds one with the magnitude is the magnitude's own: `copysign(f(a + b), f(b + a))` is stuck to a fold that compares the two by identity, and is `f(a + b)` once the fold is taken again over one spelling, as `copysign(f(a + b), neg(f(b + a)))` is its negation. The negation is a layer of the walk, so the atom under it is the call and not the negation of the call, which no judge is asked to hold one with a call.
#[test]
fn a_sign_copied_from_a_value_classed_with_its_magnitude_is_its_own() {
    let (a, b) = (sym(1, "a"), sym(2, "b"));
    let this = applied(10, "f", add(a.clone(), b.clone()));
    let that = applied(10, "f", add(b, a));

    assert_eq!(
        taken_again(Intrinsic::FltCopysign(this.clone(), that.clone())),
        Some(this.clone())
    );
    let negated = Term::intrinsic(Intrinsic::FltNeg(that));
    assert_eq!(
        taken_again(Intrinsic::FltCopysign(this.clone(), negated)),
        Some(Term::intrinsic(Intrinsic::FltNeg(this)))
    );
}

/// A fold that decides no more keeps the spelling it had: `f(a + b) < f(b + a) * c` classed is still a comparison, and the representative it would be spelled with was picked by the order a walk met the atoms in, which is no property of the term. So nothing is handed back, and the operation stands as it was written.
///
/// Mutation-checked: a `refold` that keeps whatever the classed fold built hands back a comparison over one spelling of the call.
#[test]
fn a_fold_that_decides_no_more_keeps_its_spelling() {
    let (a, b, c) = (sym(1, "a"), sym(2, "b"), sym(3, "c"));
    let this = applied(10, "f", add(a.clone(), b.clone()));
    let that = applied(10, "f", add(b, a));

    let product = Term::intrinsic(Intrinsic::NatMul(that, c.clone()));
    assert_eq!(taken_again(Intrinsic::nat_lt(this.clone(), product)), None);
    // Nothing classed is nothing taken again: two heads are two atoms to this judge.
    let other = applied(11, "g", c);
    assert_eq!(taken_again(Intrinsic::nat_eql(this, other)), None);
}

fn nat_and(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::NatAnd(left, right))
}

fn quotient(dividend: Term, divisor: Term, non_zero: Term) -> Term {
    Term::intrinsic(Intrinsic::NatDiv {
        dividend,
        divisor,
        non_zero,
    })
}

/// A pair as the readers class it with no checker asked: what a consumer reads where no two of the pair's atoms may be one.
fn layered(reducer: &mut impl Reducer, this: &Term, that: &Term) -> Option<(Term, Term)> {
    classed(reducer, this, that, &mut Classes::default()).expect("the reducer spends nothing")
}

/// An operation one reader reads is one atom of the reader above it wherever its own reader holds it one: the sum under `Nat/and` is commuted, no two of the pair's atoms may be one, and the two sides are spelled as one term with no checker asked.
///
/// Mutation-checked: a walk that holds no node to another hands nothing back.
#[test]
fn an_operation_under_another_readers_is_spelled_as_the_first_its_own_reader_holds_it_one_with() {
    let (a, b, c) = (sym(1, "a"), sym(2, "b"), sym(3, "c"));
    let this = nat_and(add(a.clone(), b.clone()), c.clone());
    let that = nat_and(add(b.clone(), a.clone()), c.clone());
    assert!(!classable(&atoms(&this, &that)));

    let (classed_this, classed_that) =
        layered(&mut Inert, &this, &that).expect("the commuted sum is spelled as the first");
    assert_eq!(classed_this, this);
    assert_eq!(classed_that, this);

    // Two sums the linear reader holds apart stay two atoms of the reader above.
    let other = nat_and(add(b, c.clone()), c);
    assert_eq!(layered(&mut Inert, &this, &other), None);
}

/// Two operations of two kinds are never held one, whatever their operands: a node is held only to the earlier nodes of its own operation. So two sums over them are two sums, though they stand over one set of atoms.
///
/// Mutation-checked: with any two nodes of a bucket held one, the two sums are.
#[test]
fn an_operation_is_held_only_to_operations_of_its_kind() {
    let (a, b, c) = (sym(1, "a"), sym(2, "b"), sym(3, "c"));
    let this = add(nat_and(a.clone(), b.clone()), c.clone());
    let that = add(
        Term::intrinsic(Intrinsic::NatOr(a.clone(), b.clone())),
        c.clone(),
    );
    assert_eq!(layered(&mut Inert, &this, &that), None);
}

/// A walk spells an operation over its operands and folds none but a magnitude: `Nat/and(f(a + b) - f(b + a), c)` is read as `Nat/and(f(a + b) - f(a + b), c)`, the difference standing. Its fold is a reducer's to take again, where it takes one (`a_fold_over_atoms_classed_as_one_is_taken_again`), and a question, answered by plain reduction, takes none, which both checkers' `a_fold_inside_a_question_is_not_taken_again` hold. A magnitude's fold chooses by its atoms' order, which no reader chooses again (`a_magnitude_is_spelled_by_its_fold_over_its_classed_operand`).
#[test]
fn a_walk_spells_an_operation_and_folds_none_but_a_magnitude() {
    let (a, b, c) = (sym(1, "a"), sym(2, "b"), sym(3, "c"));
    let first = applied(10, "f", add(a.clone(), b.clone()));
    let second = applied(10, "f", add(b, a));
    let difference = |left: &Term, right: &Term| {
        Term::intrinsic(Intrinsic::nat_sub(left.clone(), right.clone()))
    };
    let this = nat_and(difference(&first, &second), c.clone());
    let that = nat_and(lit(0), c.clone());

    let mut classes = classes(&atoms(&this, &that));
    assert!(joined(&classes));
    let (classed_this, _) = classed(&mut Inert, &this, &that, &mut classes)
        .expect("the inert reducer spends nothing")
        .expect("the second call is spelled as the first");
    assert_eq!(classed_this, nat_and(difference(&first, &first), c));
}

fn int_sub(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::IntSub(left, right))
}

/// `operation` as its fold leaves it, through the reducer that folds every intrinsic: what a converter is handed.
fn folded(operation: Intrinsic) -> Term {
    reduce_intrinsic(&mut Folding, &operation)
        .expect("the folding reducer spends nothing")
        .into()
}

/// A magnitude is spelled by its own fold over its classed operand. `h(i + j)` and `h((j + i) + 0)` are two spellings of one call of two shapes, which rank apart, and `e(n)` is picked so that they rank on the two sides of it: `sign(h(i + j) - e(n))` folds to a `sign`, `sign(h((j + i) + 0) - e(n))` to the negation of one, and each `abs` leads its operand the way its `sign` does. Classed, the second call is spelled as the first, and the fold taken again over it leads both sides alike.
///
/// Mutation-checked: with no magnitude's fold taken again, the second `sign` stays the negation of a `sign` over the other orientation, and the second `abs` stays oriented apart.
#[test]
fn a_magnitude_is_spelled_by_its_fold_over_its_classed_operand() {
    let (i, j) = (sym(1, "i"), sym(2, "j"));
    let zero = Term::intrinsic(Intrinsic::Int(0i32.into()));
    let first = applied(10, "h", int_add(i.clone(), j.clone()));
    let second = applied(10, "h", int_add(int_add(j, i), zero));
    let leads = |term: &Term| matches!(&**term, Subterm::Intrinsic(Intrinsic::IntSign(_)));
    let sign = |call: &Term, other: &Term| {
        folded(Intrinsic::IntSign(int_sub(call.clone(), other.clone())))
    };
    let other = (0..64)
        .map(|n| applied(11, "e", lit(n)))
        .find(|other| leads(&sign(&first, other)) != leads(&sign(&second, other)))
        .expect("some literal ranks a call of it between the two spellings of the call");

    let classed_pair = |this: &Term, that: &Term| {
        let Ok(mut classes) = Classes::of(&atoms(this, that), None, |_| {
            Ok::<_, Infallible>(ClassFound::One)
        });
        classed(&mut Inert, this, that, &mut classes)
            .expect("the inert reducer spends nothing")
            .expect("the second call is spelled as the first")
    };

    let (this, that) = classed_pair(&sign(&first, &other), &sign(&second, &other));
    assert!(int_same(&this, &that), "{this:?} against {that:?}");

    let magnitude = |call: &Term| folded(Intrinsic::IntAbs(int_sub(call.clone(), other.clone())));
    let (this, that) = classed_pair(&magnitude(&first), &magnitude(&second));
    assert_eq!(this, that);
}

/// An operation the table leaves an operand out of is its checker's: a quotient is handed out as an atom after its dividend and its divisor, and two quotients a judge holds one are spelled as the first is, over the first's operands.
#[test]
fn an_operation_holding_a_proof_is_handed_out_once_its_operands_are_walked() {
    let (a, b, c, d) = (sym(1, "a"), sym(2, "b"), sym(3, "c"), sym(4, "d"));
    let (p, q) = (sym(5, "p"), sym(6, "q"));
    let first = applied(10, "f", add(a.clone(), b.clone()));
    let second = applied(10, "f", add(b, a));
    let this = quotient(first.clone(), c.clone(), p);
    let that = quotient(second.clone(), c.clone(), q);
    let pair = (add(this.clone(), d.clone()), add(d.clone(), that.clone()));

    let handed = atoms(&pair.0, &pair.1);
    assert_eq!(handed, vec![first, c, this.clone(), d, second, that]);

    let Ok(mut classes) = Classes::of(&handed, None, |_| Ok::<_, Infallible>(ClassFound::One));
    let (classed_this, classed_that) = classed(&mut Inert, &pair.0, &pair.1, &mut classes)
        .expect("the inert reducer spends nothing")
        .expect("the second quotient joined the first's class");
    assert_eq!(classed_this, pair.0);
    assert!(Nat::same(&classed_this, &classed_that));
    assert!(classed_that.mentions_term(&this));
}

/// Operations over different atoms are told apart with nothing read: each of four `Nat/and`s over two variables of its own is kept in a bucket of its own, so the same four written backwards with their operands swapped are each read against their twin alone.
///
/// Mutation-checked: with every operation kept by its operation alone, the four stand in one bucket.
#[test]
fn an_operation_is_read_only_against_operations_over_its_atoms() {
    let pairs = [(1, 2), (3, 4), (5, 6), (7, 8)].map(|(x, y)| (sym(x, "x"), sym(y, "y")));
    let summed = |operations: Vec<Term>| operations.into_iter().reduce(add).expect("a summand");
    let this = summed(
        pairs
            .iter()
            .map(|(x, y)| nat_and(x.clone(), y.clone()))
            .collect(),
    );
    let that = summed(
        pairs
            .iter()
            .rev()
            .map(|(x, y)| nat_and(y.clone(), x.clone()))
            .collect(),
    );

    let mut classes = Classes::default();
    let (classed_this, classed_that) = classed(&mut Inert, &this, &that, &mut classes)
        .expect("the inert reducer spends nothing")
        .expect("each operation is spelled as its twin");
    assert!(Nat::same(&classed_this, &classed_that));

    let buckets = classes
        .nodes
        .iter()
        .filter(|((kind, _), _)| kind.1 == Operation::And)
        .collect::<Vec<_>>();
    assert_eq!(buckets.len(), 4);
    assert!(buckets.iter().all(|(_, nodes)| nodes.len() == 1));
}

/// The decision diagram holds two formulas one over two sets of atoms, so an operation over truth values is read against every earlier one of its operation: `p && (p || q)` is `p && (p || r)`, and an equality of the two is `true` once its fold is taken again.
///
/// Mutation-checked: with a formula kept by its atoms, as every other operation is, the two are never read against each other and the equality stays stuck.
#[test]
fn a_formula_is_read_against_every_formula_of_its_operation() {
    let (p, q, r) = (sym(1, "p"), sym(2, "q"), sym(3, "r"));
    let absorbing = |other: &Term| {
        Term::intrinsic(Intrinsic::BoolAnd(
            p.clone(),
            Term::intrinsic(Intrinsic::BoolOr(p.clone(), other.clone())),
        ))
    };
    let equal = taken_again(Intrinsic::BoolEql(absorbing(&q), absorbing(&r)));
    assert_eq!(equal.and_then(|term| term.as_bool()), Some(true));
}

/// A node under a node of its own operation is held where the law table does not declare that operation associative, and not where it does: the inner sum of `(a + b) + c` is no atom of the outer sum's reader, which flattens it, where the inner `Nat/and` of `Nat/and(Nat/and(a, b), c)` is one of the outer's.
///
/// Mutation-checked: with every node held the inner sum is held too, and with no node held under its own operation the inner `Nat/and` is not.
#[test]
fn an_operation_under_its_own_is_held_where_its_reader_does_not_flatten_it() {
    let (a, b, c) = (sym(1, "a"), sym(2, "b"), sym(3, "c"));
    let held = |term: &Term, operation: Operation| {
        let mut classes = Classes::default();
        classed_in(&mut Inert, term, &mut classes).expect("the inert reducer spends nothing");
        classes
            .nodes
            .iter()
            .filter(|((kind, _), _)| kind.1 == operation)
            .map(|(_, nodes)| nodes.len())
            .sum::<usize>()
    };
    assert_eq!(
        held(&add(add(a.clone(), b.clone()), c.clone()), Operation::Sum),
        1
    );
    assert_eq!(held(&nat_and(nat_and(a, b), c), Operation::And), 2);
}

/// A call of one universe-polymorphic name at a level of its own, over one argument.
fn applied_at(level: u32, argument: Term) -> Term {
    Term::apply(
        Term::instance(
            Global::Authored(Qualifier::from(["f"])),
            vec![Level::constant(level)],
        ),
        [argument],
    )
}

/// A judge whose store holds the level of each call in `open` open and every other decided, over calls of `f` at a level each: two calls at one level are one where their arguments are one sum, two at two decided levels are apart, and two of which one is open are withheld as they stand and one once joined where their arguments are.
fn leveled(open: Vec<Term>) -> impl FnMut(ClassAsked<'_>) -> Result<ClassFound, Infallible> {
    let called = |term: &Term| match &**term {
        Subterm::Apply(apply) => (apply.head.clone(), apply.arguments[0].term.clone()),
        _ => panic!("a call: {term:?}"),
    };
    move |asked| {
        let open = |term: &Term| open.contains(term);
        let joinable = |this: &Term, that: &Term| {
            let ((this_head, this_sum), (that_head, that_sum)) = (called(this), called(that));
            (this_head == that_head || open(this) || open(that)) && one_sum(&this_sum, &that_sum)
        };
        Ok(match asked {
            ClassAsked::One(this, that) if called(this).0 == called(that).0 => {
                ClassFound::from(joinable(this, that))
            }
            ClassAsked::One(this, that) if open(this) || open(that) => ClassFound::Withheld,
            ClassAsked::One(..) => ClassFound::Apart,
            ClassAsked::OnceJoined(this, that) => ClassFound::from(joinable(this, that)),
            ClassAsked::Joined(first, others) => {
                ClassFound::from(others.iter().all(|other| joinable(first, other)))
            }
        })
    }
}

/// What `asked` asks, by its kind and the atoms it names, as a test reads back the questions a classing put.
fn recorded(asked: ClassAsked<'_>) -> (&'static str, Vec<Term>) {
    match asked {
        ClassAsked::One(this, that) => ("one", vec![this.clone(), that.clone()]),
        ClassAsked::OnceJoined(this, that) => ("once joined", vec![this.clone(), that.clone()]),
        ClassAsked::Joined(first, others) => {
            ("joined", iter::once(first).chain(others).cloned().collect())
        }
    }
}

/// Every order of three atoms.
const ORDERS: [[usize; 3]; 6] = [
    [0, 1, 2],
    [0, 2, 1],
    [1, 0, 2],
    [1, 2, 0],
    [2, 0, 1],
    [2, 1, 0],
];

/// `atoms` classed by `leveled(open)`, and what each of `atoms` reads as under the classes, with the questions put.
fn leveled_classes(atoms: &[Term], open: Vec<Term>) -> (Vec<Term>, Vec<(&'static str, Vec<Term>)>) {
    let mut asked = Vec::new();
    let mut judge = leveled(open);
    let Ok(mut classes) = Classes::of(atoms, None, |question| {
        asked.push(recorded(question));
        judge(question)
    });
    let read = atoms
        .iter()
        .map(|atom| {
            classed_in(&mut Inert, atom, &mut classes).expect("the inert reducer spends nothing")
        })
        .collect();
    (read, asked)
}

/// A call at an open level that is one with no class as the two stand joins the one class it would be one with once joined. `f.{2}(b + a)`, its level open, and `f.{3}(a)`, its level open too, are withheld from `f.{0}(a + b)` and from each other, and of the three classes only the first two would be one once joined, a group joined whole; the third stays a class of its own.
#[test]
fn an_atom_withheld_from_one_class_joins_it_where_joining_makes_them_one() {
    let (a, b) = (sym(1, "a"), sym(2, "b"));
    let this = applied_at(0, add(a.clone(), b.clone()));
    let that = applied_at(2, add(b.clone(), a.clone()));
    let other = applied_at(3, a.clone());

    let (read, asked) = leveled_classes(
        &[this.clone(), that.clone(), other.clone()],
        vec![that.clone(), other.clone()],
    );
    assert_eq!(
        asked,
        vec![
            ("one", vec![this.clone(), that.clone()]),
            ("one", vec![this.clone(), other.clone()]),
            ("one", vec![that.clone(), other.clone()]),
            ("once joined", vec![this.clone(), that.clone()]),
            ("once joined", vec![this.clone(), other.clone()]),
            ("once joined", vec![that.clone(), other.clone()]),
            ("joined", vec![this.clone(), that.clone()]),
        ]
    );
    assert_eq!(read, vec![this.clone(), this, other]);
}

/// A call at an open level withheld from two classes apart, each of which would take it once joined, joins neither, in whichever order the walk meets the three: `f.{0}(a)` and `f.{1}(a)` stand at two decided levels, and `f.{2}(a)` would be one with either, so the three make one group two of whose classes are apart, and nothing of it is joined, where joining the open call to the class met first would part it from the other.
#[test]
fn an_atom_that_two_classes_apart_would_take_once_joined_joins_neither() {
    let a = sym(1, "a");
    let calls = [
        applied_at(0, a.clone()),
        applied_at(1, a.clone()),
        applied_at(2, a.clone()),
    ];

    for order in ORDERS {
        let atoms = order.map(|at| calls[at].clone());
        let (read, asked) = leveled_classes(&atoms, vec![calls[2].clone()]);
        assert_eq!(read, atoms, "{order:?}");
        assert!(
            asked.iter().all(|(kind, _)| *kind != "joined"),
            "{order:?}: {asked:?}"
        );
    }
}

/// A group every two of whose classes would be one once joined is joined whole, under the class the walk met first, in whichever order it meets them: `f.{2}(a + b)`, `f.{3}(b + a)` and `f.{4}(a + b)`, each at an open level, are withheld from one another as they stand, and asked joined at once.
#[test]
fn a_group_every_two_of_whose_classes_are_one_once_joined_is_joined_whole() {
    let (a, b) = (sym(1, "a"), sym(2, "b"));
    let calls = [
        applied_at(2, add(a.clone(), b.clone())),
        applied_at(3, add(b.clone(), a.clone())),
        applied_at(4, add(a.clone(), b.clone())),
    ];

    for order in ORDERS {
        let atoms = order.map(|at| calls[at].clone());
        let (read, asked) = leveled_classes(&atoms, calls.to_vec());
        assert_eq!(read, vec![atoms[0].clone(); 3], "{order:?}");
        assert_eq!(
            asked.last(),
            Some(&("joined", atoms.to_vec())),
            "{order:?}: {asked:?}"
        );
    }
}
