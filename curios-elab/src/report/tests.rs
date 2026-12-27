use {
    crate::*,
    curios_analysis::By,
    curios_common::{Qualifier, test_support::*},
    curios_core::{
        Build, DefinitionKind, Free, Global, Intrinsic, Nat, Subterm, Term, Universes,
        test_support::BuildMatch,
    },
    curios_surface::embed,
};

fn nat(value: usize) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(value)))
}

/// A function type whose result is `result`.
fn returning(result: Term) -> Term {
    let n = Free::local(0, Some("n"));

    Term::func_type([(n, Term::intrinsic(Intrinsic::NatType))], result)
}

/// A function type whose result is a sum: the report of a mismatch over it reads its shape by reduction and writes it under its binder, spending the budget and minting an identity, and shows the sum as it is held.
fn under_a_binder() -> Term {
    returning(Term::intrinsic(Intrinsic::nat_add(nat(2), nat(3))))
}

/// Each level sums the one below with itself, sixty over, around a hole at the base: a tree past anything a walk per path finishes, and a graph of sixty-one nodes.
fn doubled_around_a_hole() -> Term {
    let mut term = Term::hole(0);
    for _ in 0..60 {
        term = Term::intrinsic(Intrinsic::nat_add(term.clone(), term));
    }
    term
}

/// Whether both operands of a sum at the root are one node — what a walk that kept the graph hands back.
fn root_operands_shared(term: &Term) -> bool {
    let Subterm::Intrinsic(Intrinsic::NatAdd(left, right)) = &**term else {
        panic!("the walk changed the root: {term:?}");
    };
    std::ptr::eq::<Subterm>(&**left, &**right)
}

/// What `context` will mint next, minted.
fn next_identity(context: &mut Context) -> Option<u64> {
    Some(context.fresh(None).index())
}

#[test]
fn a_mismatch_thrown_away_spends_and_mints_nothing() {
    let mut context = Context::with_default_budget(SYNTAX);
    let side = under_a_binder();
    let before = next_identity(&mut context);
    let spent = context.consumed().units();

    let raised = mismatch(
        &mut context,
        &embed(&side),
        None,
        &side,
        &Term::intrinsic(Intrinsic::BoolType),
        None,
    );
    drop(raised);

    assert_eq!(context.consumed().units(), spent);
    assert_eq!(next_identity(&mut context), before.map(|index| index + 1));
}

/// A report is built where it is shown, which mints what it writes, and on a budget of its own: its declaration's is as it was.
#[test]
fn a_mismatch_shown_builds_its_report_where_it_is_shown() {
    let mut context = Context::with_default_budget(SYNTAX);
    let side = under_a_binder();
    let raised = mismatch(
        &mut context,
        &embed(&side),
        None,
        &side,
        &Term::intrinsic(Intrinsic::BoolType),
        None,
    );
    let before = next_identity(&mut context);
    let spent = context.consumed().units();

    let Error::TypeMismatch { inferred, .. } = raised.shown(&mut context) else {
        panic!("a mismatch between a function type and Bool is reported as one");
    };

    assert_eq!(context.consumed().units(), spent);
    assert!(next_identity(&mut context) > before.map(|index| index + 1));
    assert_eq!(*inferred.held(), under_a_binder());
}

/// Blanking a stranded region's metavariables for its report costs the type's graph, not its tree, and keeps the graph.
#[test]
fn a_required_region_type_blanks_once_per_node() {
    let mut context = Context::new(100_000, SYNTAX);
    // The type's own hole is the first the context mints, so the one hole that stands for it afterwards is another.
    let written = context.mint_metavar();

    let blanked = super::required_region_type(&mut context, &doubled_around_a_hole())
        .expect("the monad is not itself a hole");

    let holes = blanked.metavars();
    assert_eq!(holes.len(), 1);
    assert!(!holes.contains(&written));
    assert!(root_operands_shared(&blanked));
}

fn nat_type() -> Term {
    Term::intrinsic(Intrinsic::NatType)
}

/// A declaration's name, from the path a test writes.
fn named(path: &str) -> Global {
    Global::Authored(Qualifier::from([path]))
}

/// A local of `Nat` named `name`, assumed in `context`.
fn local(context: &mut Context, name: &str) -> Free {
    let local = context.fresh(Some(name));
    context.assume(&local, &nat_type());

    local
}

/// What the report of `raised`, a refused comparison, states of where it parted: the pair, held, and the definitions unfolded on the way there.
fn parted_at(context: &mut Context, raised: Error) -> ([Term; 2], Vec<Term>) {
    let Error::TypeMismatch {
        parted: Some(parted),
        ..
    } = raised.shown(context)
    else {
        panic!("the comparison parted nowhere its reader writes");
    };

    (
        parted.pair.each_ref().map(|side| side.held().clone()),
        parted
            .unfolded
            .iter()
            .map(|name| name.held().clone())
            .collect(),
    )
}

/// The refusal of a comparison of two types that asking again parts nowhere, `this` against `that` being the part of it that waited.
fn waited(context: &mut Context, this: Term, that: Term) -> Error {
    let problem = Problem {
        by: By::Lookup,
        this,
        that,
        binders: Binders::default(),
        pairs: Pairs::default(),
        relation: Relation::Equal,
        flow: None,
    };
    let types = Sides {
        inferred: nat_type(),
        expected: nat_type(),
        annotation: false,
    };

    mismatch_waited(context, &embed(&nat(0)), &types, &problem, None)
}

#[test]
fn a_sum_folded_on_both_sides_parts_on_its_operands() {
    // `a + 1` against `c + 1`: two successors, apart where `a` and `c` are.
    let mut context = Context::with_default_budget(SYNTAX);
    let [a, c] = ["a", "c"].map(|name| local(&mut context, name));
    let successor =
        |local: &Free| Term::intrinsic(Intrinsic::nat_add(Term::free_var(local), nat(1)));
    let raised = waited(&mut context, successor(&a), successor(&c));

    assert_eq!(
        parted_at(&mut context, raised),
        ([Term::free_var(&a), Term::free_var(&c)], Vec::new())
    );
}

#[test]
fn a_sum_parts_where_a_call_beneath_it_does() {
    // `f(a) + f(b)` against `f(c) + f(b)`: the sums are compared operand by operand, and part on `a` and `c`, the arguments of the first operands' calls.
    let mut context = Context::with_default_budget(SYNTAX);
    let [a, b, c] = ["a", "b", "c"].map(|name| local(&mut context, name));
    let f = context.fresh(Some("f"));
    let x = context.fresh(Some("x"));
    context.assume(&f, &Term::func_type([(x, nat_type())], nat_type()));
    let applied = |local: &Free| Term::apply(Term::free_var(&f), [Term::free_var(local)]);
    let sum = |first: &Free| Term::intrinsic(Intrinsic::nat_add(applied(first), applied(&b)));
    let raised = waited(&mut context, sum(&a), sum(&c));

    assert_eq!(
        parted_at(&mut context, raised),
        ([Term::free_var(&a), Term::free_var(&c)], Vec::new())
    );
}

#[test]
fn an_alias_beneath_a_former_parts_on_what_it_unfolds_to() {
    // `Table` against `List(List(Bool))`, where `Table` is `List(Names)` and `Names` is `List(Nat)`: apart where `Nat` and `Bool` are, with both unfolded on the way.
    let mut context = Context::with_default_budget(SYNTAX);
    let (names, table) = (named("Names"), named("Table"));
    let alias = |name: Global| Term::instance(name, Universes::default());
    let list = |element: Term| Term::intrinsic(Intrinsic::list_type(element));
    context.define_declaration(&names, &list(nat_type()), &DefinitionKind::Authored);
    context.define_declaration(&table, &list(alias(names)), &DefinitionKind::Authored);
    let expected = list(list(Term::intrinsic(Intrinsic::BoolType)));
    let raised = mismatch(
        &mut context,
        &embed(&alias(table)),
        None,
        &alias(table),
        &expected,
        None,
    );

    assert_eq!(
        parted_at(&mut context, raised),
        (
            [nat_type(), Term::intrinsic(Intrinsic::BoolType)],
            vec![alias(table), alias(names)]
        )
    );
}

#[test]
fn two_stuck_matches_give_way_to_the_calls_written() {
    // `f(a)` against `f(c)`, where `f` takes its argument apart: unfolded, the two are matches stuck on `a` and `c`, which nobody wrote, so the pair is the two calls.
    let mut context = Context::with_default_budget(SYNTAX);
    let [a, c] = ["a", "c"].map(|name| local(&mut context, name));
    let f = named("f");
    let (x, k) = (context.fresh(Some("x")), context.fresh(Some("k")));
    let body = Term::nat_match(
        Term::free_var(&x),
        nat_type(),
        nat(0),
        &k,
        Term::free_var(&k),
    );
    context.define_declaration(
        &f,
        &Term::func([(x, nat_type())], body),
        &DefinitionKind::Authored,
    );
    let call = |local: &Free| {
        Term::apply(
            Term::instance(f, Universes::default()),
            [Term::free_var(local)],
        )
    };
    let raised = waited(&mut context, call(&a), call(&c));

    assert_eq!(
        parted_at(&mut context, raised),
        ([call(&a), call(&c)], Vec::new())
    );
}
