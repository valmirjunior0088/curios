//! Every walk this crate runs over whole terms, over one doubling term: sixty levels that each sum the one below with itself around a local's application to a metavariable, a tree no walk per path finishes and a graph of sixty-one nodes — and, for the sort of a type, a record of two fields at the level below, and for the reduction table's second door, a pair of the level below with itself. A walk the crate adds joins the table here, so one a change makes per-path again stalls its row rather than waiting for a profile; a walk private to its module keeps its fixture beside it — `denoise`'s, `typing`'s, `report`'s and `convert::occurrence`'s — since reaching it from here would widen it for a test.

use {
    crate::*,
    curios_common::test_support::*,
    curios_core::{
        Build, Free, Intrinsic, Level, MetavarId, Nat, Sort, Subterm, Term, UniverseMetaId,
    },
    curios_surface::{Lowered, Node},
};

/// A pair of `base` with itself, sixty levels deep: a value no reduction looks inside.
fn doubled_pair(base: Term) -> Term {
    (0..60).fold(base, |below, _| Term::tuple([below.clone(), below]))
}

fn doubled(base: Term) -> Term {
    let mut term = base;
    for _ in 0..60 {
        term = Term::intrinsic(Intrinsic::nat_add(term.clone(), term));
    }
    term
}

/// A record of two fields at `base`, sixty levels deep.
fn doubled_record(base: Term) -> Term {
    (0..60u64).fold(base, |type_, level| {
        let first = Free::local(2 * level + 100, None);
        let second = Free::local(2 * level + 101, None);

        Term::tuple_type([(first, type_.clone()), (second, type_)])
    })
}

/// `n` under sixty levels that each hand the one below to two lambdas through a redex, `((t) => v((x) => t, (x) => t))(below)`, with a call of `w` around the level below where `called`: contracted, a tree past anything a walk per path finishes.
fn doubled_redex(context: &mut Context, called: bool) -> Term {
    let [v, w, n, t, x] = ["v", "w", "n", "t", "x"].map(|name| context.fresh(Some(name)));
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let held = || Term::func([(x, nat())], Term::free_var(&t));
    let twice = Term::func(
        [(t, nat())],
        Term::apply(Term::free_var(&v), [held(), held()]),
    );

    (0..60).fold(Term::free_var(&n), |below, _| {
        let below = match called {
            true => Term::apply(Term::free_var(&w), [below]),
            false => below,
        };

        Term::apply(twice.clone(), [below])
    })
}

/// `n` under sixty levels that each hold the one below in two lambdas over a proof of `fact`.
fn doubled_under_a_fact(context: &mut Context, fact: &Term) -> Term {
    let [v, n, p] = ["v", "n", "p"].map(|name| context.fresh(Some(name)));

    (0..60).fold(Term::free_var(&n), |below, _| {
        let under = || Term::func([(p, fact.clone())], below.clone());
        Term::apply(Term::free_var(&v), [under(), under()])
    })
}

/// `term` as a report built where it is reported shows it.
fn displayed(context: &mut Context, term: &Term) -> Term {
    let raised = pending(context, [term], |reporting, [term]| {
        Error::type_mismatch(resolved_for_display(reporting, &term), Term::type_ground())
    });
    match raised.shown(context) {
        Error::TypeMismatch { inferred, .. } => inferred.held().clone(),
        other => panic!("a mismatch was reported as {other:?}"),
    }
}

/// Whether both operands of the sum at the root are one node — what a walk that kept the graph hands back.
fn root_operands_shared(term: &Term) -> bool {
    let Subterm::Intrinsic(Intrinsic::NatAdd(left, right)) = &**term else {
        panic!("the walk changed the root: {term:?}");
    };
    std::ptr::eq::<Subterm>(&**left, &**right)
}

/// As [`root_operands_shared`], of a term a report writes.
fn written_root_operands_shared(term: &Lowered) -> bool {
    let Node::Core(Subterm::Intrinsic(Intrinsic::NatAdd(left, right))) = &**term else {
        panic!("the walk changed the root: {term:?}");
    };
    std::ptr::eq::<Node>(&**left, &**right)
}

#[test]
fn every_walk_answers_a_doubling_term_in_its_own_size() {
    let mut context = Context::with_default_budget(SYNTAX);
    context.birth_metavar(
        MetavarId(0),
        Vec::new(),
        Term::intrinsic(Intrinsic::NatType),
    );
    context.solve_metavar(
        MetavarId(0),
        Term::intrinsic(Intrinsic::Nat(Nat::new(7usize))),
    );
    // Under a local's application, so no walk that evaluates folds the sums away.
    let f = Free::local(0, Some("f"));
    let solved = doubled(Term::apply(Term::free_var(&f), [Term::hole(0)]));
    let unsolved = doubled(Term::apply(Term::free_var(&f), [Term::hole(1)]));

    // A redex handing back a tower at a universe metavariable, reduced at one and then asked at another: the second is the reduction table's second door, aligning two spellings of the tower and served for nothing.
    let a = context.fresh(Some("a"));
    let b = context.fresh(Some("b"));
    let first = Term::func(
        [(a, Term::type_ground()), (b, Term::type_ground())],
        Term::free_var(&a),
    );
    let tower = |meta| doubled_pair(Term::type_at(Level::meta(UniverseMetaId(meta))));
    let stored = reduce(
        &mut context,
        Term::apply(first.clone(), [tower(7), Term::type_ground()]),
    );
    let spent = context.consumed().units();
    let asked = reduce(
        &mut context,
        Term::apply(first, [tower(8), Term::type_ground()]),
    );
    let served_across = stored.is_ok()
        && asked.is_ok_and(|reduct| reduct.universe_metas().contains(&UniverseMetaId(8)))
        && context.consumed().units() == spent;

    let redex = doubled_redex(&mut context, true);
    let bare = doubled_redex(&mut context, false);
    let fact = context.fresh(Some("P"));
    let stated = doubled_under_a_fact(&mut context, &Term::free_var(&fact));

    let rows: Vec<(&str, bool)> = vec![
        ("the second door's alignment", served_across),
        (
            "the strict zonk",
            root_operands_shared(&zonk(&context, &solved).expect("the hole is solved")),
        ),
        (
            "the zonk of solved metavariables",
            root_operands_shared(&zonk_solved_term_metas(&context, &solved)),
        ),
        (
            "reading metavariable origins",
            metavar_origins(&[&unsolved])
                .keys()
                .copied()
                .collect::<Vec<_>>()
                == [MetavarId(1)],
        ),
        // A report reduces what it shows, so the sums fold into one product, and looks through each for what the refusal stopped at, which holds both operands of each: that it answered at all is the row.
        (
            "the display rendering",
            displayed(&mut context, &solved).mentions_free(&f),
        ),
        (
            "the contraction of redexes",
            contracted_redexes(&mut context, &redex)
                .is_ok_and(|contracted| matches!(&*contracted, Subterm::Apply(_))),
        ),
        (
            "the contraction of a redex put at two places",
            contracted_redexes(&mut context, &bare)
                .is_ok_and(|contracted| matches!(&*contracted, Subterm::Apply(_))),
        ),
        // And a type that reduces to nothing smaller is normalized position by position, each of its sixty-one nodes once.
        (
            "the display rendering of a type",
            matches!(
                &*displayed(
                    &mut context,
                    &doubled_record(Term::intrinsic(Intrinsic::NatType)),
                ),
                Subterm::TupleType(_),
            ),
        ),
        (
            "the sort of a type",
            sort_of(
                &mut context,
                &doubled_record(Term::intrinsic(Intrinsic::NatType)),
            )
            .is_ok_and(|sort| sort == Some(Sort::type_at(Level::zero()))),
        ),
        // A report writes what it shows as a program writes it, entering every binder a type opens; a term with no witness in it comes back as it was.
        (
            "the written form",
            written_root_operands_shared(&written(&mut context, &solved)),
        ),
        (
            "the written form of a type",
            matches!(
                &*written(
                    &mut context,
                    &doubled_record(Term::intrinsic(Intrinsic::NatType)),
                ),
                Node::Core(Subterm::TupleType(_)),
            ),
        ),
        // A binder that states a fact changes which proofs a report leaves out, so what is written under one is kept for the facts in scope there, and each level states the same.
        (
            "the written form under a fact",
            context.with_frame(|context| {
                context.assume(&fact, &Term::prop());
                matches!(&*written(context, &stated), Node::Core(Subterm::Apply(_)))
            }),
        ),
    ];

    for (walk, answered) in rows {
        assert!(answered, "{walk} over a doubling term lost its graph");
    }
}
