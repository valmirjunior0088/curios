//! What two calls of one head agree on, asked of a pair with spines held: what a step takes of an operation's operands, and what it leaves.

use {
    crate::convert::test_support::*,
    crate::*,
    curios_analysis::By,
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
    let problem = Problem {
        by: By::Lookup,
        this: Term::intrinsic(operation(first, second)),
        that: Term::intrinsic(operation(x, y)),
        binders: Binders::default(),
        pairs: Pairs::default(),
        relation: Relation::Equal,
        flow: None,
    };

    hold_spines(&mut context, &problem, Sought::Agreement, Spines::Offered)
        .expect("the question fits its budget")
}

// A product holds its operands in an order that is a hash once it is reduced, so their places say nothing of which is whose. A comparison's are in their places by what it means.
#[test]
fn an_operation_that_commutes_agrees_on_no_operand() {
    assert_eq!(agreed(Intrinsic::nat_mul), None);

    let compared = agreed(Intrinsic::nat_le).expect("two comparisons agree");
    assert_eq!(
        compared
            .solved
            .iter()
            .map(|(id, _)| *id)
            .collect::<Vec<_>>(),
        [MetavarId(0), MetavarId(1)]
    );
}
