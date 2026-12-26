//! What invalidates a cached reduct, and what one served across universe spellings states.

use {
    super::test_support::*,
    crate::*,
    curios_core::{
        Build, DefinitionKind, Intrinsic, Level, MetavarId, Quality, QualityMetaId, QualityParam,
        Term, UniverseContext, UniverseMetaId, UniverseParam, Universes, test_support::BuildMatch,
    },
};

#[test]
fn define_invalidates_cached_reduction() {
    let mut context = context();
    let x_binder = context.fresh(Some("x"));
    let x: Term = Term::free_var(&x_binder);

    // No definition yet: x reduces to itself and the result is cached.
    assert_eq!(reduce(&mut context, x.clone()), Ok(x.clone()));

    // Defining x must clear the cache so the next reduce unfolds.
    context.define(&x_binder, &nat(3), None);
    assert_eq!(reduce(&mut context, x), Ok(nat(3)));
}

#[test]
fn refining_a_projection_invalidates_its_cached_reduction() {
    let mut context = context();
    let r = context.fresh(Some("r"));
    let proj: Term = Term::proj(Term::free_var(&r), 0);

    // No projection refinement yet: proj reduces to itself and is cached.
    assert_eq!(reduce(&mut context, proj.clone()), Ok(proj.clone()));

    // Refining the projection must clear the cache.
    refine_head(&mut context, &proj, &nat(1)).expect("the equation registers");
    assert_eq!(reduce(&mut context, proj), Ok(nat(1)));
}

#[test]
fn redefine_invalidates_reduction_cached_under_the_old_value() {
    let mut context = context();
    let x_binder = context.fresh(Some("x"));
    let x: Term = Term::free_var(&x_binder);

    // First definition: x reduces to 4 and the reduct — which no longer mentions `x` — is cached.
    context.define(&x_binder, &nat(4), None);
    assert_eq!(reduce(&mut context, x.clone()), Ok(nat(4)));

    // Rebinding the same label must evict that entry even though a selective retain keyed on mentions of `x` cannot see it.
    context.define(&x_binder, &nat(5), None);
    assert_eq!(reduce(&mut context, x), Ok(nat(5)));
}

#[test]
fn leave_frame_with_definitions_invalidates_cached_reduction() {
    let mut context = context();
    let x_binder = context.fresh(Some("x"));
    let x: Term = Term::free_var(&x_binder);

    // Inside a frame, define x and reduce — the cache will hold x → "inner".
    context.with_frame(|context| {
        context.define(&x_binder, &nat(4), None);
        assert_eq!(reduce(context, x.clone()), Ok(nat(4)));
    });

    // After the frame pops, x has no definition again. A stale cache entry would still return "inner"; the cache clear on leave_frame prevents that.
    assert_eq!(reduce(&mut context, x.clone()), Ok(x));
}

/// `?0 % 7`, `depth` deep, over a hole no solution has reached, and a context it stands in.
fn remainders(depth: usize) -> (Context<'static>, Term) {
    let mut context = context();
    context.birth_metavar(
        MetavarId(0),
        Vec::new(),
        Term::intrinsic(Intrinsic::NatType),
    );
    let nested = (0..depth).fold(Term::hole(0), |inner, _| {
        Term::intrinsic(Intrinsic::nat_rem(inner, nat(7), nat(0)))
    });

    (context, nested)
}

/// A form a hole holds stuck is taken once for each level of it. A remainder reduces its dividend and then asks whether the divisor fits it, which reduces the dividend again, so without a memory of the first each level takes the ones below it twice.
#[test]
fn a_form_a_hole_holds_stuck_is_taken_once_for_each_level() {
    let spent = |depth| {
        let (mut context, nested) = remainders(depth);
        let before = context.consumed().units();
        assert_eq!(reduce(&mut context, nested.clone()), Ok(nested));

        context.consumed().units() - before
    };

    let (few, many) = (spent(8), spent(16));
    assert!(
        many < 3 * few,
        "twice the levels took {many} where half took {few}"
    );
}

/// A form that only names a hole is not remembered, where one a hole holds stuck is: its reduction asked nothing of the hole, so taking it again is its own steps, and remembered it would be compared whole with every equal form built since.
#[test]
fn a_form_that_only_names_a_hole_is_not_remembered() {
    let (mut context, stuck) = remainders(1);
    context.birth_metavar(MetavarId(1), Vec::new(), Term::type_ground());
    let named = (0..2).fold(Term::hole(1), |element, _| {
        Term::intrinsic(Intrinsic::ListType(element))
    });

    for (form, remembered) in [(stuck, true), (named, false)] {
        assert_eq!(reduce(&mut context, form.clone()), Ok(form.clone()));
        assert_eq!(context.cached_reduced(&form).is_some(), remembered);
    }
}

/// A reduct that waits on a hole answers until a solution lands and no longer, and what was taken through it and names no hole is kept past one.
#[test]
fn a_reduct_that_waits_on_a_hole_answers_until_a_solution_lands() {
    let (mut context, open) = remainders(2);
    let nought = Term::intrinsic(Intrinsic::nat_mul(open.clone(), nat(0)));

    assert_eq!(reduce(&mut context, open.clone()), Ok(open.clone()));
    assert_eq!(context.cached_reduced(&open), Some(open.clone()));
    assert_eq!(reduce(&mut context, nought.clone()), Ok(nat(0)));

    context.solve_metavar(MetavarId(0), nat(9));
    assert_eq!(context.cached_reduced(&open), None);
    assert_eq!(context.cached_reduced(&nought), Some(nat(0)));
    assert_eq!(reduce(&mut context, open), Ok(nat(2)));
}

/// A reduct that waits on a hole goes with the rollback of what it was taken under: the solution it saw is taken back, and the hole itself is solved in its place.
#[test]
fn a_rollback_takes_back_a_reduct_that_waited_on_a_hole() {
    let (mut context, open) = remainders(1);
    context.birth_metavar(
        MetavarId(1),
        Vec::new(),
        Term::intrinsic(Intrinsic::NatType),
    );

    let mark = context.solution_mark();
    context.solve_metavar(MetavarId(1), nat(2));
    assert_eq!(reduce(&mut context, open.clone()), Ok(open.clone()));
    context.rollback_solutions(mark);
    context.end_solutions(mark);

    context.solve_metavar(MetavarId(0), nat(9));
    assert_eq!(reduce(&mut context, open), Ok(nat(2)));
}

/// An equation recorded after a form was found to wait on a hole answers the form, and goes with its frame.
#[test]
fn an_equation_answers_a_form_whose_reduct_waited_on_a_hole() {
    let mut context = context();
    let natural = Term::intrinsic(Intrinsic::NatType);
    let x = context.fresh(Some("x"));
    context.assume(&x, &natural);
    context.birth_metavar(MetavarId(0), Vec::new(), natural);
    let guard = Term::intrinsic(Intrinsic::nat_le(Term::free_var(&x), Term::hole(0)));
    let truth = Term::intrinsic(Intrinsic::Bool(true));

    assert_eq!(reduce(&mut context, guard.clone()), Ok(guard.clone()));
    context.with_frame(|context| {
        refine_head(context, &guard, &truth).expect("the equation registers");
        assert_eq!(reduce(context, guard.clone()), Ok(truth.clone()));
    });
    assert_eq!(reduce(&mut context, guard.clone()), Ok(guard));
}

/// Writing the universe scheme a name already has rewrites nothing, so the reduction cache keeps its reducts: the second reduction of a closed term across such a write costs no steps. A scheme that does change still clears, since a reduct through the old scheme is unsound.
#[test]
fn an_unchanged_universe_scheme_keeps_the_reduction_cache_warm() {
    let mut context = context();
    let poly = nominal("poly");
    let scheme = UniverseContext {
        parameter_count: 1,
        quality_count: 0,
        constraints: Vec::new(),
    };
    context.declare(
        &poly,
        &Term::type_at(Level::param(UniverseParam(0)).succ().unwrap()),
    );
    context.define_declaration(
        &poly,
        &Term::type_at(Level::param(UniverseParam(0))),
        &DefinitionKind::Authored,
    );
    context.set_universe_context(&poly, scheme.clone());

    let term = Term::intrinsic(Intrinsic::nat_add(
        nat(3),
        Term::intrinsic(Intrinsic::nat_add(nat(2), nat(2))),
    ));
    assert_eq!(reduce(&mut context, term.clone()), Ok(nat(7)));
    let spent = context.consumed().units();

    context.set_universe_context(&poly, scheme.clone());
    assert_eq!(reduce(&mut context, term.clone()), Ok(nat(7)));
    assert_eq!(
        context.consumed().units(),
        spent,
        "an unchanged scheme leaves the reduct cached, so the second reduction is a hit"
    );

    context.set_universe_context(
        &poly,
        UniverseContext {
            parameter_count: 2,
            quality_count: 0,
            constraints: Vec::new(),
        },
    );
    assert_eq!(reduce(&mut context, term), Ok(nat(7)));
    assert!(
        context.consumed().units() > spent,
        "a changed scheme clears the cache, so the third reduction is paid again"
    );
}

/// A closed reduct is served across universe spellings: a definition unfolded at a universe metavariable and then at a constant is one computation, the second answered from the first through the cache's erased second key with the reduct's level rewritten to the asking spelling. Checking writes a term with metavariables and totality reads it with them solved, so without the second key every fold over a literal would run once per phase and per mention.
#[test]
fn a_closed_reduct_is_served_across_universe_spellings() {
    let mut context = context();
    // A global rather than a minted local: the second door serves closed terms alone, since a local-bearing reduct dies with its declaration.
    let poly = nominal("poly");
    let parameter = Level::param(UniverseParam(0));
    context.declare(&poly, &Term::type_at(parameter.succ().unwrap()));
    context.define_declaration(&poly, &Term::type_at(parameter), &DefinitionKind::Authored);
    context.set_universe_context(
        &poly,
        UniverseContext {
            parameter_count: 1,
            quality_count: 0,
            constraints: Vec::new(),
        },
    );

    let meta = Level::meta(UniverseMetaId(7));
    assert_eq!(
        reduce(&mut context, Term::instance(poly, vec![meta.clone()])),
        Ok(Term::type_at(meta.clone()))
    );
    let spent = context.consumed().units();
    assert_eq!(
        reduce(&mut context, Term::instance(poly, vec![Level::constant(3)])),
        Ok(Term::type_at(Level::constant(3))),
        "the reduct is rewritten to the asking spelling's level"
    );
    assert_eq!(
        context.consumed().units(),
        spent,
        "and served without a step, since the two spellings share one hash up to their universes"
    );
}

/// A stored spelling that holds one level metavariable at two positions answers for no spelling asking it for itself at one and for another level at the other: the map the two determine sends one metavariable to two levels, and the reduct rewritten through either would state the wrong level at one of them.
#[test]
fn a_level_metavariable_asked_for_itself_and_for_another_level_is_reduced_afresh() {
    let mut context = context();
    let poly = nominal("poly");
    let x = context.fresh(Some("x"));
    let (first, second) = (
        Level::param(UniverseParam(0)),
        Level::param(UniverseParam(1)),
    );
    context.declare(&poly, &Term::type_at(first.succ().unwrap()));
    context.define_declaration(
        &poly,
        &Term::func_type([(x, Term::type_at(first))], Term::type_at(second)),
        &DefinitionKind::Authored,
    );
    context.set_universe_context(
        &poly,
        UniverseContext {
            parameter_count: 2,
            quality_count: 0,
            constraints: Vec::new(),
        },
    );
    let arrow = |domain: &Level, codomain: &Level| {
        Term::func_type(
            [(x, Term::type_at(domain.clone()))],
            Term::type_at(codomain.clone()),
        )
    };

    let (kept, other) = (
        Level::meta(UniverseMetaId(7)),
        Level::meta(UniverseMetaId(8)),
    );
    assert_eq!(
        reduce(
            &mut context,
            Term::instance(poly, vec![kept.clone(), kept.clone()])
        ),
        Ok(arrow(&kept, &kept))
    );
    assert_eq!(
        reduce(
            &mut context,
            Term::instance(poly, vec![kept.clone(), other.clone()])
        ),
        Ok(arrow(&kept, &other)),
        "the first position keeps the metavariable the second is asked to leave"
    );
}

/// A closed reduct served across universe spellings states the asking spelling's sorts: an instance's sorts are passed over by the door's hash with its levels, so a definition unfolded at one sort metavariable answers for it at another sort, and the reduct is rewritten to that sort as it is to the level. Served as stored, a family's occurrence at one sort would be read at the sort of the occurrence before it.
#[test]
fn a_closed_reduct_served_across_spellings_states_the_asking_sorts() {
    let mut context = context();
    let poly = nominal("poly");
    let level = Level::param(UniverseParam(0));
    let left = Quality::Param(QualityParam(0));
    context.declare(&poly, &Term::type_at(level.succ().unwrap()));
    context.define_declaration(
        &poly,
        &Term::sort_at(left, level),
        &DefinitionKind::Authored,
    );
    context.set_universe_context(
        &poly,
        UniverseContext {
            parameter_count: 1,
            quality_count: 1,
            constraints: Vec::new(),
        },
    );
    let at = |level: Level, quality: Quality| {
        Term::instance(
            poly,
            Universes {
                levels: vec![level],
                qualities: vec![quality],
            },
        )
    };

    let meta = Level::meta(UniverseMetaId(7));
    let open = Quality::Meta(QualityMetaId(2));
    assert_eq!(
        reduce(&mut context, at(meta.clone(), open)),
        Ok(Term::sort_at(open, meta))
    );
    let spent = context.consumed().units();

    let other = Quality::Meta(QualityMetaId(3));
    assert_eq!(
        reduce(&mut context, at(Level::constant(3), other)),
        Ok(Term::sort_at(other, Level::constant(3))),
        "the reduct is rewritten to the asking spelling's sort"
    );
    assert_eq!(
        context.consumed().units(),
        spent,
        "and served without a step, since the two spellings share one hash up to their universes"
    );
}

/// A sort an instance states outright is no metavariable to map: a reduct stored for an occurrence at `Prop` is declined for one at `Type`, which is reduced as itself.
#[test]
fn a_reduct_stored_at_one_stated_sort_is_not_served_at_another() {
    let mut context = context();
    let poly = nominal("poly");
    let level = Level::param(UniverseParam(0));
    context.declare(&poly, &Term::type_at(level.succ().unwrap()));
    context.define_declaration(
        &poly,
        &Term::sort_at(Quality::Param(QualityParam(0)), level),
        &DefinitionKind::Authored,
    );
    context.set_universe_context(
        &poly,
        UniverseContext {
            parameter_count: 1,
            quality_count: 1,
            constraints: Vec::new(),
        },
    );
    let at = |quality: Quality| {
        Term::instance(
            poly,
            Universes {
                levels: vec![Level::constant(3)],
                qualities: vec![quality],
            },
        )
    };

    assert_eq!(
        reduce(&mut context, at(Quality::Prop)),
        Ok(Term::sort_at(Quality::Prop, Level::constant(3)))
    );
    assert_eq!(
        reduce(&mut context, at(Quality::Type)),
        Ok(Term::sort_at(Quality::Type, Level::constant(3)))
    );
}

/// `λ(a, b). a`, the closed redex the door's fixtures reduce: its reduct is its first argument as it stands.
fn first_of(context: &mut Context<'static>) -> Term {
    let a = context.fresh(Some("a"));
    let b = context.fresh(Some("b"));
    let at_five = Term::type_at(Level::constant(5));
    Term::func([(a, at_five.clone()), (b, at_five)], Term::free_var(&a))
}

/// A ground sort is a position like any other. Once `first(Type 1, Type 0)` is stored, `first(Type 0, Type 1)` is no instance of it, nor `first(Type 0, Type ?8)` of a stored `first(Type ?7, Type 0)`, and each is reduced as itself: a walk over universe data alone passed over the ground `Type 0` on both sides, and served the first's reduct or carried `?7` to `?8` across positions that do not correspond.
#[test]
fn a_ground_sort_at_another_position_is_reduced_afresh() {
    let applied = |first: &Term, left: Level, right: Level| {
        Term::apply(first.clone(), [Term::type_at(left), Term::type_at(right)])
    };

    let mut context = context();
    let first = first_of(&mut context);
    let one = Level::constant(1);
    assert_eq!(
        reduce(&mut context, applied(&first, one.clone(), Level::zero())),
        Ok(Term::type_at(one.clone()))
    );
    assert_eq!(
        reduce(&mut context, applied(&first, Level::zero(), one)),
        Ok(Term::type_ground())
    );

    let mut context = super::test_support::context();
    let first = first_of(&mut context);
    let stored = Level::meta(UniverseMetaId(7));
    assert_eq!(
        reduce(&mut context, applied(&first, stored.clone(), Level::zero())),
        Ok(Term::type_at(stored))
    );
    assert_eq!(
        reduce(
            &mut context,
            applied(&first, Level::zero(), Level::meta(UniverseMetaId(8)))
        ),
        Ok(Term::type_ground())
    );
}

/// A spelling holding a term metavariable is no instance its key's levels can be carried to: the solution holds a universe metavariable the key holds too, which carrying would move in the key and not in the solution. Once `second(poly.{?7}, ?0)` is stored, `?0` solved to `Type ?7`, `second(poly.{?8}, ?0)` is the solution as it stands, and so is the spelling with the solution written in, which the stored key carried to `?8` is not.
#[test]
fn a_universe_metavariable_a_solution_holds_is_not_carried() {
    let mut context = context();
    let poly = nominal("poly");
    let stored = Level::meta(UniverseMetaId(7));
    context.birth_metavar(
        MetavarId(0),
        Vec::new(),
        Term::type_at(stored.succ().unwrap()),
    );
    context.solve_metavar(MetavarId(0), Term::type_at(stored.clone()));
    let a = context.fresh(Some("a"));
    let b = context.fresh(Some("b"));
    let at_five = Term::type_at(Level::constant(5));
    let second = Term::func([(a, at_five.clone()), (b, at_five)], Term::free_var(&b));
    let at = |level: Level| {
        Term::apply(
            second.clone(),
            [Term::instance(poly, vec![level]), Term::hole(0)],
        )
    };

    assert_eq!(
        reduce(&mut context, at(stored.clone())),
        Ok(Term::type_at(stored.clone()))
    );
    assert_eq!(
        reduce(&mut context, at(Level::meta(UniverseMetaId(8)))),
        Ok(Term::type_at(stored))
    );
}

fn pred_over_a_solution_still_open() -> (Context<'static>, Term, MetavarId) {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let p = context.fresh(Some("p"));
    let pred = nominal("pred");
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let pred_type = Term::func_type([(x, nat_type.clone())], nat_type.clone());
    let pred_body = Term::func(
        [(x, nat_type.clone())],
        Term::nat_match(
            Term::free_var(&x),
            nat_type.clone(),
            nat(0),
            &p,
            Term::free_var(&p),
        ),
    );
    context.define_declaring(&pred, &pred_type, &pred_body, &DefinitionKind::Authored);
    let [solved, inner] = [MetavarId(0), MetavarId(1)];
    for id in [solved, inner] {
        context.birth_metavar(id, Vec::new(), nat_type.clone());
    }
    context.solve_metavar(solved, Term::hole(inner));
    let call = Term::apply(
        Term::instance(pred, Universes::default()),
        [Term::hole(solved)],
    );
    (context, call, inner)
}

/// A reduct waits on what the metavariables it names are solved to: `pred(?a)`, kept whole because its unfolding is stuck on `?a`, solved to the open `?b`, is remembered only until a solution lands, so once `?b` is solved the call computes.
#[test]
fn a_call_stuck_on_a_solution_still_open_computes_once_it_is_solved() {
    let (mut context, call, inner) = pred_over_a_solution_still_open();
    assert_eq!(reduce(&mut context, call.clone()), Ok(call.clone()));

    context.solve_metavar(inner, nat(4));

    assert_eq!(reduce(&mut context, call), Ok(nat(3)));
}

/// The same call first reduced once the solution it waits on is whole computes: what the test above holds the remembered reduct to.
#[test]
fn a_call_first_reduced_once_its_solution_is_whole_computes() {
    let (mut context, call, inner) = pred_over_a_solution_still_open();
    context.solve_metavar(inner, nat(4));

    assert_eq!(reduce(&mut context, call), Ok(nat(3)));
}
