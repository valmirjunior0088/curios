//! What two calls of one head agree on, asked of a pair with spines held: what a step takes of an operation's operands, and what it leaves.

use {
    crate::convert::test_support::*,
    crate::*,
    curios_core::{Build, Intrinsic, MetavarId, MetavarOrigin, Term},
};

/// `?0` and `?1` against `x` and `y` under `operation`, asked for an agreement.
fn agreed(operation: impl Fn(Term, Term) -> Intrinsic) -> Option<HeldConversion> {
    let mut context = context();
    let locals = ["x", "y"].map(|name| context.fresh(Some(name)));
    for local in &locals {
        context.assume(local, &nat_type());
    }
    let [x, y] = locals.map(|local| Term::free_var(&local));
    let [first, second] = [0, 1].map(|id| {
        let telescope = ["a", "b"].map(|name| (context.fresh(Some(name)), nat_type()));
        context.birth_metavar(MetavarId(id), telescope.to_vec(), nat_type());
        Term::metavar_birthed(id, MetavarOrigin::Hole, vec![x.clone(), y.clone()])
    });
    let problem = posed(
        &Term::intrinsic(operation(first, second)),
        &Term::intrinsic(operation(x, y)),
    );

    hold_spines(&mut context, &problem, Sought::Agreement, Spines::Offered)
        .expect("the question fits its budget")
}

// An operation's operands are each compared in its place, a product's and a sum's as a comparison's, so two applications of one agree on what stands in each.
#[test]
fn two_applications_of_an_operation_agree_on_each_operand() {
    for operation in [
        Intrinsic::nat_mul,
        Intrinsic::nat_add,
        Intrinsic::nat_le,
        Intrinsic::nat_eql,
    ] {
        let compared = agreed(operation).expect("two applications agree");
        assert_eq!(
            compared
                .solved
                .iter()
                .map(|(id, _)| *id)
                .collect::<Vec<_>>(),
            [MetavarId(0), MetavarId(1)]
        );
    }
}
