//! Two applications of one operation through a real checker: compared operand by operand, each in its place, and a term beside the scrutinee an arm's equation is about.

use {
    super::test_support::*,
    curios_analysis::{Answered, answers},
    curios_cert::{Certifier, convert},
    curios_common::Qualifier,
    curios_core::{Build, Free, Global, Intrinsic, Level, Nat, Reducer, Term},
};

/// A type, and one operation over it.
type Applied = (Intrinsic, fn(Term, Term) -> Intrinsic);

/// `(v => v)(term)`, a spelling of `term` conversion computes away.
fn respelled(term: Term, type_: &Term) -> Term {
    let v = Free::local(900, Some("v"));

    Term::apply(Term::func([(v, type_.clone())], Term::free_var(&v)), [term])
}

/// Two applications of one operation are one where each operand is the other's in its place, whatever the operation is: two operands that compute to one term meet, and the same two exchanged do not, which for a sum or a product is a law of `/std`'s and none of conversion's.
///
/// The operands are calls of two locals, so nothing takes either apart and the operation alone decides.
#[test]
fn two_applications_of_one_operation_are_compared_operand_by_operand() {
    let operations: [Applied; 9] = [
        (Intrinsic::NatType, Intrinsic::nat_add),
        (Intrinsic::NatType, Intrinsic::nat_mul),
        (Intrinsic::NatType, Intrinsic::nat_sub),
        (Intrinsic::IntType, Intrinsic::IntAdd),
        (Intrinsic::IntType, Intrinsic::IntMul),
        (Intrinsic::IntType, Intrinsic::IntSub),
        (Intrinsic::IntType, Intrinsic::IntAnd),
        (Intrinsic::FltType, Intrinsic::FltAdd),
        (Intrinsic::FltType, Intrinsic::FltMul),
    ];

    for (carrier, operation) in operations {
        let carrier = Term::intrinsic(carrier);
        let mut certifier = certifier();
        let [x, y, h, e] = [1, 2, 3, 4].map(|index| Free::local(index, None));
        let function = Term::func_type([(Free::local(99, None), carrier.clone())], carrier.clone());
        for (binder, type_) in [(x, &carrier), (y, &carrier), (h, &function), (e, &function)] {
            certifier.assume(&binder, type_);
        }
        let call = |head: &Free, argument: Term| Term::apply(Term::free_var(head), [argument]);
        let of = |left: Term, right: Term| Term::intrinsic(operation(left, right));
        let plain = |binder: &Free| Term::free_var(binder);

        let written = of(call(&h, plain(&x)), call(&e, plain(&y)));
        let same = of(
            call(&h, respelled(plain(&x), &carrier)),
            call(&e, respelled(plain(&y), &carrier)),
        );
        let exchanged = of(call(&e, plain(&y)), call(&h, plain(&x)));
        let apart = of(call(&h, plain(&x)), call(&e, plain(&x)));

        for (other, one) in [(&same, true), (&exchanged, false), (&apart, false)] {
            assert_eq!(
                convert(&mut certifier, &carrier, &written, other),
                Ok(one),
                "{written:?} against {other:?}"
            );
        }
    }
}

/// `term` as the certifier leaves it, the form a reducer puts beside an equation's key.
fn stuck(certifier: &mut Certifier, term: Term) -> Term {
    certifier
        .reduce_forced(term)
        .expect("the certifier forces it")
}

/// One rule says what an arm's equation is asked of, and both reducers ask it: the scrutinee itself is the key, a term conversion would refuse on sight is not, and every other is the checker's own conversion's to judge.
///
/// What it answers `Silent` of is refused by the two terms' forms: another operation, the same one at another literal, a value, and a call through another local. A sum with its summands exchanged and a comparison read the other way are asked about, as any pair of one operation is, and conversion refuses both.
#[test]
fn an_equation_is_asked_of_the_terms_its_scrutinee_may_be() {
    let mut certifier = certifier();
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let [a, b, f, g, x] = [1, 2, 3, 4, 5].map(|index| Free::local(index, None));
    for binder in [&a, &b] {
        certifier.assume(binder, &nat_type);
    }
    let unary = Term::func_type([(x, nat_type.clone())], nat_type.clone());
    for binder in [&f, &g] {
        certifier.assume(binder, &unary);
    }
    let nat = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let sum = |left: &Free, right: &Free| {
        Term::intrinsic(Intrinsic::nat_add(
            Term::free_var(left),
            Term::free_var(right),
        ))
    };
    let below = |left: Term, bound: usize| Term::intrinsic(Intrinsic::nat_le(left, nat(bound)));
    let call = |head: &Free, argument: Term| Term::apply(Term::free_var(head), [argument]);
    let defined = |name: &'static str, level: u32, argument: Term| {
        Term::apply(
            Term::instance(
                Global::Authored(Qualifier::from([name])),
                vec![Level::constant(level)],
            ),
            [argument],
        )
    };

    let rows = [
        (below(sum(&a, &b), 9), below(sum(&a, &b), 9), Answered::Key),
        (
            below(sum(&a, &b), 9),
            below(sum(&b, &a), 9),
            Answered::Asked,
        ),
        (
            below(call(&f, sum(&a, &b)), 9),
            below(call(&f, respelled(sum(&a, &b), &nat_type)), 9),
            Answered::Asked,
        ),
        (
            below(sum(&a, &b), 9),
            below(sum(&a, &b), 8),
            Answered::Silent,
        ),
        (
            below(sum(&a, &b), 9),
            Term::intrinsic(Intrinsic::nat_le(nat(9), sum(&a, &b))),
            Answered::Asked,
        ),
        (
            below(sum(&a, &b), 9),
            Term::intrinsic(Intrinsic::nat_eql(sum(&a, &b), nat(9))),
            Answered::Silent,
        ),
        (
            call(&f, sum(&a, &b)),
            call(&f, sum(&b, &a)),
            Answered::Asked,
        ),
        (
            call(&f, sum(&a, &b)),
            call(&g, sum(&a, &b)),
            Answered::Silent,
        ),
        (call(&f, Term::free_var(&a)), nat(3), Answered::Silent),
        (
            call(&f, Term::free_var(&a)),
            Term::free_var(&a),
            Answered::Silent,
        ),
        // Two calls of two definitions may unfold to one term, at two instances as at one.
        (
            defined("f", 0, Term::free_var(&a)),
            defined("g", 0, Term::free_var(&a)),
            Answered::Asked,
        ),
        (
            defined("f", 0, Term::free_var(&a)),
            defined("f", 1, Term::free_var(&a)),
            Answered::Asked,
        ),
        // No unfolding reaches a local's field.
        (
            defined("f", 0, Term::free_var(&a)),
            Term::proj(Term::free_var(&b), 0),
            Answered::Silent,
        ),
    ];
    for (key, term, answer) in rows {
        let key = stuck(&mut certifier, key);
        let term = stuck(&mut certifier, term);
        assert_eq!(answers(&term, &key), answer, "{term:?} beside {key:?}");
    }
}
