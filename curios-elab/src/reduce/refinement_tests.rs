//! The refinements an arm installs: read at the universe instances they hold to one, and not where their frame is set aside.

use {
    super::test_support::*,
    crate::*,
    curios_common::test_support::*,
    curios_core::{
        Build, Cost, Exhaustion, Free, Intrinsic, Level, Term, UniverseConstraintOrigin,
        UniverseMetaId, UniverseRole,
    },
};

#[test]
fn proj_refinement_lookup() {
    let mut context = context();
    let r = context.fresh(Some("r"));
    let term: Term = Term::proj(Term::free_var(&r), 0);

    refine_head(&mut context, &term, &nat(1)).expect("the equation registers");

    assert_eq!(reduce(&mut context, term.clone()), Ok(nat(1)));
}

/// Two occurrences of one scrutinee mint an instance each, and the key meets them while both are open. The hit holds the two to one instance, since the arm's value is the scrutinee's as the arm recorded it: left apart, they close wherever their own bounds put them, and the certifier's key, which keeps its levels, answers no term at another.
#[test]
fn scrutinee_refinement_holds_fresh_universe_instances_to_one() {
    let mut context = context();
    let classify = nominal("classify");
    // Applied to a local, as a scrutinee an arm refines is: a closed term takes the machine, which reads no refinement.
    let x = context.fresh(Some("x"));
    let (registered_at, probed_at) = fresh_instances(&mut context);
    let registered = Term::apply(
        Term::instance(classify, vec![Level::meta(registered_at)]),
        [Term::free_var(&x)],
    );
    let probe = Term::apply(
        Term::instance(classify, vec![Level::meta(probed_at)]),
        [Term::free_var(&x)],
    );
    let canonical = key_spelling(&context, &registered);
    context.refine_scrutinee_spellings(vec![(canonical, registered, false)], &nat(1));
    assert_ne!(
        instance(&context, registered_at),
        instance(&context, probed_at)
    );

    assert_eq!(reduce(&mut context, probe), Ok(nat(1)));
    assert_eq!(
        instance(&context, registered_at),
        instance(&context, probed_at)
    );
}

/// Two levels still open, as two occurrences of one polymorphic name mint them.
fn fresh_instances(context: &mut Context) -> (UniverseMetaId, UniverseMetaId) {
    let mut fresh = || {
        context
            .universes_mut()
            .fresh(UniverseRole::Generalizable, None)
    };

    (fresh(), fresh())
}

/// The level `meta` stands for now.
fn instance(context: &Context, meta: UniverseMetaId) -> Level {
    context
        .universes()
        .zonk(&Level::meta(meta))
        .expect("a level the test minted")
}

/// The pair the key must keep apart, and the one it does not: two occurrences of one definition at *ground* instances.
///
/// A fresh instance is undecided and is held to the recorded one — the test above is that rule, and it is what the prelude needs — but `Type u` embeds a level in a *term*, so a definition carrying its parameter into a constructor payload reduces to genuinely different values at two ground instances. A key that held them one for being one up to their levels would identify them, and the arm's equation would then refine a stuck term it was never shown to be about. The certifier refuses the coercion this forges (`curios-cert`'s `recheck::universes_tests::a_case_equation_does_not_refine_an_occurrence_at_another_universe_instance`, over the whole module); this is the elaborator's own store, asked directly.
///
/// The probe is checker-level rather than a source program on purpose: the surface has no spelling for an instance, so a program arranges two ground instances only through what bounds them, where this states them.
#[test]
fn scrutinee_refinement_does_not_fire_at_another_ground_universe_instance() {
    let mut context = context();
    let classify = nominal("classify");
    let at = |level: Level| Term::apply(Term::instance(classify, vec![level]), [nat(0)]);
    let registered = at(Level::zero());
    let probe = at(Level::zero().succ().expect("level zero has a successor"));
    let canonical = key_spelling(&context, &registered);
    context.refine_scrutinee_spellings(vec![(canonical, registered, false)], &nat(1));

    assert_eq!(reduce(&mut context, probe.clone()), Ok(probe));
}

/// [`scrutinee_refinement_does_not_fire_at_another_ground_universe_instance`] over a projection, whose key is found past the universes of its base.
#[test]
fn projection_refinement_does_not_fire_at_another_ground_universe_instance() {
    let mut context = context();
    let record_binder = nominal("record");
    // Applied to a local, for the reason the scrutinee case below is.
    let x = context.fresh(Some("x"));
    let at = |level: Level| {
        let base = Term::apply(
            Term::instance(record_binder, vec![level]),
            [Term::free_var(&x)],
        );
        Term::proj(base, 0)
    };
    let registered = at(Level::zero());
    let probe = at(Level::zero().succ().expect("level zero has a successor"));
    let canonical = key_spelling(&context, &registered);
    context.refine_scrutinee_spellings(vec![(canonical, registered, false)], &nat(1));

    assert_eq!(reduce(&mut context, probe.clone()), Ok(probe));
}

/// [`scrutinee_refinement_holds_fresh_universe_instances_to_one`] over a projection.
#[test]
fn projection_refinement_holds_fresh_universe_instances_to_one() {
    let mut context = context();
    let record_binder = nominal("record");
    // Applied to a local, for the reason the scrutinee case is.
    let x = context.fresh(Some("x"));
    let (registered_at, probed_at) = fresh_instances(&mut context);
    let at = |level: UniverseMetaId| {
        let base = Term::apply(
            Term::instance(record_binder, vec![Level::meta(level)]),
            [Term::free_var(&x)],
        );
        Term::proj(base, 0)
    };
    let registered = at(registered_at);
    let canonical = key_spelling(&context, &registered);
    context.refine_scrutinee_spellings(vec![(canonical, registered, false)], &nat(1));

    assert_eq!(reduce(&mut context, at(probed_at)), Ok(nat(1)));
    assert_eq!(
        instance(&context, registered_at),
        instance(&context, probed_at)
    );
}

/// A hit passes over a candidate it cannot hold at the probe's instance and asks the next: under two arms over one call at two ground instances, the inner at `1` and the outer at `0`, a probe at each instance is answered by its own arm. The certifier's key, which keeps its levels, meets the same arm, since the inner one is apart from the probe at every instance; a lookup that stopped at the innermost candidate left the probe at `0` stuck where the certifier answers it.
#[test]
fn a_hit_passes_over_a_candidate_at_another_ground_instance() {
    let mut context = context();
    let classify = nominal("classify");
    let x = context.fresh(Some("x"));
    let at =
        |level: Level| Term::apply(Term::instance(classify, vec![level]), [Term::free_var(&x)]);
    let one = Level::zero().succ().expect("level zero has a successor");

    context.with_frame(|context| {
        let outer = at(Level::zero());
        context.refine_scrutinee_spellings(
            vec![(key_spelling(context, &outer), outer, false)],
            &nat(1),
        );

        context.with_frame(|context| {
            let inner = at(one.clone());
            context.refine_scrutinee_spellings(
                vec![(key_spelling(context, &inner), inner, false)],
                &nat(2),
            );

            assert_eq!(
                reduce(context, at(one.clone())),
                Ok(nat(2)),
                "the inner arm answers at its own instance"
            );
            assert_eq!(
                reduce(context, at(Level::zero())),
                Ok(nat(1)),
                "and the outer one past it, at its own"
            );
        });
    });
}

/// A probe whose level is open is answered by the nearest guard, in an arm that solves a variable as outside it: such an arm holds every guard in its own frame, and the nearest is the newest there.
#[test]
fn an_open_probe_meets_the_nearest_guard_in_an_arm_that_solves_a_variable() {
    let mut context = context();
    let classify = nominal("classify");
    let x = context.fresh(Some("x"));
    let n = natural(&mut context, "n");
    let at =
        |level: Level| Term::apply(Term::instance(classify, vec![level]), [Term::free_var(&x)]);
    let one = Level::zero().succ().expect("level zero has a successor");
    let (open, _) = fresh_instances(&mut context);

    context.with_frame(|context| {
        let outer = at(Level::zero());
        let key = key_spelling(context, &outer);
        context.refine_scrutinee_spellings(vec![(key, outer, false)], &nat(1));

        context.with_frame(|context| {
            let inner = at(one);
            let key = key_spelling(context, &inner);
            context.refine_scrutinee_spellings(vec![(key, inner, false)], &nat(2));

            context.with_frame(|context| {
                context.refine(&n, &nat(5));

                assert_eq!(reduce(context, at(Level::meta(open))), Ok(nat(2)));
            });
        });
    });
}

/// Two spellings of one equation that are one now are one entry; one the solver keeps apart takes a place of its own, and registering it joins no levels: an identity read off a commitment would join levels no program asked to join. Another equation under the same key is another entry, and the newest.
#[test]
fn two_spellings_of_one_equation_that_are_one_now_are_one_entry() {
    let mut context = context();
    let classify = nominal("classify");
    let x = context.fresh(Some("x"));
    let at = |level: UniverseMetaId| {
        Term::apply(
            Term::instance(classify, vec![Level::meta(level)]),
            [Term::free_var(&x)],
        )
    };
    let (first, apart) = fresh_instances(&mut context);
    let (joined, _) = fresh_instances(&mut context);
    context
        .universes_mut()
        .add_eq(
            Level::meta(joined),
            Level::meta(first),
            UniverseConstraintOrigin::Converted,
        )
        .expect("two open levels join");

    let keys = |context: &Context| {
        context
            .visible_scrutinee_entries()
            .map(|(_, entry)| entry.key.clone())
            .collect::<Vec<_>>()
    };

    context.with_frame(|context| {
        let spellings = [first, apart, joined].map(|level| {
            let guard = at(level);
            (key_spelling(context, &guard), guard, false)
        });
        context.refine_scrutinee_spellings(spellings.to_vec(), &nat(1));
        assert_eq!(keys(context), [at(first), at(apart)]);

        let again = at(joined);
        let key = key_spelling(context, &again);
        context.refine_scrutinee_spellings(vec![(key, again, false)], &nat(1));
        assert_eq!(keys(context), [at(joined), at(first), at(apart)]);
        assert_ne!(instance(context, first), instance(context, apart));
    });
}

#[test]
fn a_refinement_is_not_read_where_its_frame_is_set_aside() {
    let mut context = context();
    let b_binder = context.fresh(Some("b"));
    let b = Term::free_var(&b_binder);
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    let outside = context.hold_frames();

    context.with_frame(|context| {
        context.refine(&b_binder, &truth);

        // With the refinement in view, `b` reduces to its counterfactual value.
        assert_eq!(reduce(context, b.clone()), Ok(truth));

        // Judged where a metavariable born outside the arm was born (as in re-validation), `b` is abstract again.
        let reduced = context.at_birth(&outside, |context| reduce(context, b.clone()));
        assert_eq!(reduced, Ok(b));
    });
}

/// An equation in force follows the solution an arm is checked under: under the guard `f(n) < 5`, an arm that refines `n` to `0` holds `f(0) < 5`, the recorded spelling stepping aside for that instance, and gives both back when it is left. The certifier's `whnf::equation_scope_tests` holds this proposition under this name, by substituting the solution through the arm; here the variable stays spelled, so a term of the arm that still names it — the guard as written, or `f(n + 0) < 5`, which is no key — is read as the arm spells it.
///
/// `context::tests::retry` holds an instance that names no local withheld.
#[test]
fn a_case_equation_follows_the_solution_an_arm_is_checked_under() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let f = context.fresh(Some("f"));
    let x = context.fresh(Some("x"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    context.assume(&n, &nat_type);
    context.assume(&f, &Term::func_type([(x, nat_type.clone())], nat_type));
    let guard = |argument: Term| {
        Term::intrinsic(Intrinsic::nat_lt(
            Term::apply(Term::free_var(&f), [argument]),
            nat(5),
        ))
    };
    let written = guard(Term::free_var(&n));
    let at_zero = guard(nat(0));
    let respelled = guard(Term::intrinsic(Intrinsic::nat_add(
        Term::free_var(&n),
        nat(0),
    )));
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    let decided = |context: &mut Context, term: &Term| {
        reduce(context, term.clone()).map(|reduct| reduct.as_bool())
    };

    context.with_frame(|context| {
        let recorded = key_spelling(context, &written);
        context
            .refine_scrutinee_spellings(vec![(recorded.clone(), written.clone(), false)], &truth);
        assert_eq!(
            decided(context, &at_zero),
            Ok(None),
            "the instance is no term the guard was written as, or the arm below proves nothing"
        );

        context.with_frame(|context| {
            context.refine(&n, &nat(0));

            assert_eq!(
                decided(context, &at_zero),
                Ok(Some(true)),
                "the equation answers at the arm's solution"
            );
            assert_eq!(
                context.scrutinee_reduct(&recorded),
                None,
                "and the recorded spelling steps aside for it"
            );
            assert_eq!(
                key_spelling(context, &written),
                key_spelling(context, &at_zero),
                "a key is spelled as the arm spells it, so the guard as written meets the instance for one lookup"
            );
            assert_eq!(
                decided(context, &written),
                Ok(Some(true)),
                "a term that still names the variable is read as the arm spells it"
            );
            assert_eq!(
                decided(context, &respelled),
                Ok(Some(true)),
                "and so is one that is no key, where it reaches the reduced spellings"
            );
        });

        assert_eq!(
            decided(context, &at_zero),
            Ok(None),
            "the restatement does not outlive the arm"
        );
        assert_eq!(
            decided(context, &written),
            Ok(Some(true)),
            "and the recorded equation answers again"
        );
    });
}

/// A solution may name a variable an arm inside solves in turn: under the guard `f(n) < 5`, the arm that solves `n` as `k + 1` holds the equation at `f(k + 1) < 5`, and the arm inside it that solves `k` as `0` holds it at that instance again. The certifier has substituted both solutions by then; here both variables stay spelled, so a term is spelled as refined until no refined variable is left in it.
#[test]
fn a_case_equation_follows_a_solution_naming_a_variable_solved_in_turn() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let k = context.fresh(Some("k"));
    let f = context.fresh(Some("f"));
    let x = context.fresh(Some("x"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    context.assume(&n, &nat_type);
    context.assume(&k, &nat_type);
    context.assume(&f, &Term::func_type([(x, nat_type.clone())], nat_type));
    let guard = |argument: Term| {
        Term::intrinsic(Intrinsic::nat_lt(
            Term::apply(Term::free_var(&f), [argument]),
            nat(5),
        ))
    };
    let written = guard(Term::free_var(&n));
    let successor = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&k), nat(1)));
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    let decided = |context: &mut Context, term: &Term| {
        reduce(context, term.clone()).map(|reduct| reduct.as_bool())
    };

    context.with_frame(|context| {
        let recorded = key_spelling(context, &written);
        context.refine_scrutinee_spellings(vec![(recorded, written.clone(), false)], &truth);

        context.with_frame(|context| {
            context.refine(&n, &successor);
            assert_eq!(decided(context, &guard(successor.clone())), Ok(Some(true)));

            context.with_frame(|context| {
                context.refine(&k, &nat(0));
                assert_eq!(
                    decided(context, &guard(nat(1))),
                    Ok(Some(true)),
                    "the equation followed both solutions"
                );
                assert_eq!(
                    decided(context, &written),
                    Ok(Some(true)),
                    "and the guard as written is read under both"
                );
            });

            assert_eq!(decided(context, &written), Ok(Some(true)));
        });
    });
}

/// Two equations a case makes one are answered by the inner, whichever variable it solves first: over `f(y)` at `1` and, inside it, `f(x)` at `0`, a case that solves `x` and `y` as `z` reads `f(z)` as `0`. The certifier restates a case's equations at once, in the order they were assumed in.
#[test]
fn the_inner_of_two_equations_a_case_makes_one_answers() {
    for swapped in [false, true] {
        let mut context = context();
        let [x, y, z] = ["x", "y", "z"].map(|hint| natural(&mut context, hint));
        let f = function(&mut context, "f");
        let at = |name: &Free| applied(&f, Term::free_var(name));
        let mut solutions = vec![(x, Term::free_var(&z)), (y, Term::free_var(&z))];
        if swapped {
            solutions.reverse();
        }

        context.with_frame(|context| {
            refine_head(context, &at(&y), &nat(1)).expect("the outer equation registers");
            context.with_frame(|context| {
                refine_head(context, &at(&x), &nat(0)).expect("the inner equation registers");
                context.with_frame(|context| {
                    context.refine_solved(&solutions);
                    assert_eq!(reduce(context, at(&z)), Ok(nat(0)), "swapped: {swapped}");
                });
            });
        });
    }
}

/// `head(argument)`, `head` a local assumed a function from `Nat`.
fn applied(head: &Free, argument: Term) -> Term {
    Term::apply(Term::free_var(head), [argument])
}

/// A local assumed at `Nat` in `context`.
fn natural(context: &mut Context, hint: &str) -> Free {
    let name = context.fresh(Some(hint));
    context.assume(&name, &Term::intrinsic(Intrinsic::NatType));
    name
}

/// A local assumed at `(Nat) -> Nat` in `context`.
fn function(context: &mut Context, hint: &str) -> Free {
    let name = context.fresh(Some(hint));
    let x = context.fresh(Some("x"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    context.assume(&name, &Term::func_type([(x, nat_type.clone())], nat_type));
    name
}

/// What an equation's reduced spelling answers with is folded over its atoms as conversion classes them, as any stuck form is: the answer is put to no reduced spelling again, and a fold is none. `n + (30 + 34)` is assumed `h(a + b) - h(b + a)`, whose sides conversion holds one. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn what_a_reduced_spelling_answers_is_folded_over_classed_atoms() {
    let mut context = context();
    let [n, a, b] = ["n", "a", "b"].map(|hint| natural(&mut context, hint));
    let h = function(&mut context, "h");
    let sum = |left: Term, right: Term| Term::intrinsic(Intrinsic::nat_add(left, right));
    let written = sum(Term::free_var(&n), sum(nat(30), nat(34)));
    let answer = Term::intrinsic(Intrinsic::nat_sub(
        applied(&h, sum(Term::free_var(&a), Term::free_var(&b))),
        applied(&h, sum(Term::free_var(&b), Term::free_var(&a))),
    ));
    let reduct = reduce(&mut context, written.clone()).expect("reduces");
    assert_ne!(
        reduct, written,
        "the written spelling has to fold, or the probe below is the written spelling's"
    );

    context.with_frame(|context| {
        let canonical = key_spelling(context, &written);
        context.refine_scrutinee_spellings(vec![(canonical, written.clone(), false)], &answer);

        assert_eq!(reduce(context, reduct.clone()), Ok(nat(0)));
    });
}

/// What an equation's reduced spelling answers with is asked about as written where reduction stops at it, though it is put to no reduced spelling again. `n + (30 + 34) < b` is assumed `0 + a < b`, which is no key and folds to the key `a < b`, assumed `true`, only where reduction stops. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn what_a_reduced_spelling_answers_is_asked_about_as_written_where_it_stops() {
    let mut context = context();
    let [n, a, b] = ["n", "a", "b"].map(|hint| natural(&mut context, hint));
    let sum = |left: Term, right: Term| Term::intrinsic(Intrinsic::nat_add(left, right));
    let below_b = |left: Term| Term::intrinsic(Intrinsic::nat_lt(left, Term::free_var(&b)));
    let written = below_b(sum(Term::free_var(&n), sum(nat(30), nat(34))));
    let answer = below_b(sum(nat(0), Term::free_var(&a)));
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    let reduct = reduce(&mut context, written.clone()).expect("reduces");
    assert_ne!(
        reduct, written,
        "the written spelling has to fold, or the probe below is the written spelling's"
    );

    context.with_frame(|context| {
        refine_head(context, &below_b(Term::free_var(&a)), &truth).expect("the guard registers");
        let canonical = key_spelling(context, &written);
        context.refine_scrutinee_spellings(vec![(canonical, written.clone(), false)], &answer);

        assert_eq!(reduce(context, reduct.clone()), Ok(truth.clone()));
    });
}

/// An equation on a projection follows the solution an arm is checked under, as one on a call does: under `f(n).0` assumed `3`, an arm that refines `n` to `0` holds `f(0).0`. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn a_projections_equation_follows_the_solution_an_arm_is_checked_under() {
    let mut context = context();
    let n = natural(&mut context, "n");
    let f = function(&mut context, "f");
    let at = |argument: Term| Term::proj(applied(&f, argument), 0);

    context.with_frame(|context| {
        refine_head(context, &at(Term::free_var(&n)), &nat(3)).expect("the equation registers");
        assert_ne!(
            reduce(context, at(nat(0))),
            Ok(nat(3)),
            "the instance is no term the arm was written on, or the arm below proves nothing"
        );

        context.with_frame(|context| {
            context.refine(&n, &nat(0));
            assert_eq!(reduce(context, at(nat(0))), Ok(nat(3)));
        });
    });
}

/// An equation on a projection answers a projection of another spelling of its base, which conversion holds one with it. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn a_projections_equation_answers_another_spelling_of_its_base() {
    let mut context = context();
    let n = natural(&mut context, "n");
    let f = function(&mut context, "f");
    let at = |argument: Term| Term::proj(applied(&f, argument), 0);
    let respelled = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&n), nat(0)));

    context.with_frame(|context| {
        refine_head(context, &at(Term::free_var(&n)), &nat(3)).expect("the equation registers");
        assert_eq!(reduce(context, at(respelled)), Ok(nat(3)));
    });
}

/// An equation's filter reads with no equation on a projection in force. Under `p(n).0` assumed `0` and then `f(b)` assumed `1`, the form `f(b + p(n).0 * c)` names `c` to the filter, which drops it only by the first, so the second is not asked of it. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn an_equations_filter_reads_with_no_projections_equation_in_force() {
    let mut context = context();
    let [n, b, c] = ["n", "b", "c"].map(|hint| natural(&mut context, hint));
    let [p, f] = ["p", "f"].map(|hint| function(&mut context, hint));
    let projection = Term::proj(applied(&p, Term::free_var(&n)), 0);
    let dropped = Term::intrinsic(Intrinsic::nat_mul(projection.clone(), Term::free_var(&c)));
    let form = applied(
        &f,
        Term::intrinsic(Intrinsic::nat_add(Term::free_var(&b), dropped)),
    );

    context.with_frame(|context| {
        refine_head(context, &projection, &nat(0)).expect("the outer equation registers");
        context.with_frame(|context| {
            refine_head(context, &applied(&f, Term::free_var(&b)), &nat(1))
                .expect("the inner equation registers");
            assert_ne!(reduce(context, form.clone()), Ok(nat(1)));
        });
    });
}

/// A filter asked inside a settlement again reads with no equation in force, the one settled again included, though it stands beneath every other: the settlement withholds that equation alone, and shows the one inside it.
#[test]
fn a_filter_inside_a_settlement_again_reads_with_the_settled_equation_withheld() {
    let mut context = context();
    let n = natural(&mut context, "n");
    let [f, g] = ["f", "g"].map(|hint| function(&mut context, hint));
    let registering = |context: &mut Context| {
        context
            .visible_scrutinee_entries()
            .map(|(name, _)| name.depth())
            .collect::<Vec<_>>()
    };

    context.with_frame(|context| {
        refine_head(context, &applied(&f, Term::free_var(&n)), &nat(0))
            .expect("the outer equation registers");
        let outer = context
            .visible_scrutinee_entries()
            .map(|(name, _)| name)
            .next()
            .expect("the outer equation is in view");
        context.with_frame(|context| {
            refine_head(context, &applied(&g, Term::free_var(&n)), &nat(1))
                .expect("the inner equation registers");
            let height = context.scrutinee_height();
            let (settling, filtering) = context.settling(&outer, height, |context| {
                (
                    registering(context),
                    context.with_every_equation_withheld(registering),
                )
            });
            assert_eq!(
                settling,
                [outer.depth() + 1],
                "the settled equation alone is withheld"
            );
            assert!(
                filtering.is_empty(),
                "the filter's view shows {filtering:?}"
            );
        });
    });
}

/// An equation on a projection that an arm's solution leaves naming no local is not in force, as none is: under `v.0` assumed `5`, an arm that refines `v` to `(3, 4)` reads `v.0` as `(3, 4).0`, which computes. The certifier's `whnf::equation_scope_tests` holds this proposition under this name, by substituting the solution.
#[test]
fn a_projections_equation_an_arm_closes_is_not_in_force() {
    let mut context = context();
    let v = natural(&mut context, "v");
    let projection = Term::proj(Term::free_var(&v), 0);

    context.with_frame(|context| {
        refine_head(context, &projection, &nat(5)).expect("the equation registers");
        context.with_frame(|context| {
            context.refine(&v, &Term::tuple([nat(3), nat(4)]));
            assert_eq!(reduce(context, projection.clone()), Ok(nat(3)));
        });
    });
}

/// An equation on a projection answers before the base is reduced, as one on a call answers before the call is, so it answers a projection whose base the budget cannot reduce. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn a_projections_equation_answers_a_term_the_budget_cannot_reduce() {
    let unaffordable = || {
        let mut context = Context::new(Cost::FRAME.get() * 4, SYNTAX);
        let n = natural(&mut context, "n");
        let chain = (0..100_000).fold(nat(0), |sum, _| {
            Term::intrinsic(Intrinsic::nat_add(sum, nat(1)))
        });
        let base = Term::intrinsic(Intrinsic::nat_add(chain, Term::free_var(&n)));

        (context, Term::proj(base, 0))
    };

    let (mut control, projection) = unaffordable();
    assert!(
        reduce(&mut control, projection).is_err_and(|spent| spent.is_exhausted()),
        "the base has to be unaffordable, or the subject's answer proves nothing"
    );

    let (mut subject, projection) = unaffordable();
    subject.with_frame(|context| {
        refine_head(context, &projection, &nat(3)).expect("the equation registers");
        assert_eq!(reduce(context, projection.clone()), Ok(nat(3)));
    });
}
