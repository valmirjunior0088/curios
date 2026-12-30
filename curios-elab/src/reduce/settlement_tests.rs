//! A scrutinee entry's reduced spelling: what leaves a settled one alone, and what forgets it.

use {
    super::test_support::*,
    crate::*,
    curios_core::{Build, Free, Intrinsic, MetavarId, MetavarOrigin, Term},
};

/// What every fixture here reduces under: `small(x) = x < 10` and `n: Nat`.
struct Guarded {
    context: Context<'static>,
    small: Free,
    n: Free,
}

fn guarded() -> Guarded {
    let mut context = context();
    let small = context.fresh(Some("small"));
    let n = context.fresh(Some("n"));
    let (small_type, small_body) = below_ten(&mut context);

    context.assume(&small, &small_type);
    context.define(&small, &small_body, None);
    context.assume(&n, &Term::intrinsic(Intrinsic::NatType));

    Guarded { context, small, n }
}

/// `(x: Nat) -> Bool` and `(x) => match true | true => x < 10 | false => false end`: a guard through it reaches the comparison only by reducing, where a body that *is* the comparison would be met by the spelling its dispatch resolves to, and no reduced spelling would be asked for.
fn below_ten(context: &mut Context) -> (Term, Term) {
    let x = context.fresh(Some("x"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let bool_type = Term::intrinsic(Intrinsic::BoolType);

    (
        Term::func_type([(x, nat_type.clone())], bool_type.clone()),
        Term::func(
            [(x, nat_type)],
            Term::bool_match(
                truth(),
                bool_type,
                Term::intrinsic(Intrinsic::Bool(false)),
                Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&x), nat(10))),
            ),
        ),
    )
}

/// `match subject < 10 | true => Nat | false => Bool`: a term whose reduction presents `subject < 10` stuck, the guard `small(subject)` one unfolding down.
fn carrier(subject: Term) -> Term {
    Term::bool_match(
        Term::intrinsic(Intrinsic::nat_lt(subject, nat(10))),
        Term::type_ground(),
        Term::intrinsic(Intrinsic::BoolType),
        Term::intrinsic(Intrinsic::NatType),
    )
}

fn truth() -> Term {
    Term::intrinsic(Intrinsic::Bool(true))
}

/// The innermost scrutinee entry in sight, as the frames name it.
fn entry(context: &Context) -> EntryName {
    context
        .visible_scrutinee_entries()
        .map(|(name, _)| name)
        .next()
        .expect("an entry is registered")
}

/// Whether the entry at `at` has its own spelling settled: what its key reduces to with nothing inside its frame in view, which a probe at any height starts from.
fn settled(context: &Context, at: &EntryName) -> bool {
    context.settled_own_key(at).is_some()
}

/// Whether the entry at `at` has a spelling settled at the height in view, which a probe there reads: past its own height, its spelling settled again.
fn settled_here(context: &Context, at: &EntryName) -> bool {
    context.settled_key(at).is_some()
}

/// Register `guard` as true in the frame `context` is in, and reduce `probed` so that a probe asks for the entry's reduced spelling.
fn settle(context: &mut Context, guard: &Term, probed: Term) -> EntryName {
    refine_head(context, guard, &truth()).expect("the arm's equation registers");
    let at = entry(context);
    assert!(!settled(context, &at), "nothing has asked for it yet");
    super::reduce(context, probed).expect("reduces");
    assert!(settled(context, &at), "the probe settled it");

    at
}

/// A stuck form read against a spelling settled over an unsolved metavariable is reduced again once a solution lands, since the spelling settled again may answer it. Under the guard `small(n + ?0)`, `n < 10` is no spelling of it while `?0` is open, and is the guard's once `?0` is `0`. The form holds no metavariable of its own, so a stuck reduct remembered from the first reading would hide the answer.
#[test]
fn a_form_read_against_a_spelling_over_an_unsolved_metavariable_is_reduced_again_after_a_solution()
{
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    context.birth_metavar(
        MetavarId(0),
        Vec::new(),
        Term::intrinsic(Intrinsic::NatType),
    );
    let open = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&n), Term::hole(0)));
    let below = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), nat(10)));

    context.with_frame(|context| {
        settle(
            context,
            &Term::apply(Term::free_var(&small), [open.clone()]),
            carrier(open),
        );
        assert_eq!(
            super::reduce(context, below.clone()),
            Ok(below.clone()),
            "no spelling of the guard while the hole is open"
        );

        context.solve_metavar(MetavarId(0), nat(0));
        assert_eq!(super::reduce(context, below), Ok(truth()));
    });
}

/// A stuck form read beside a spelling still open is remembered for as long as no solution lands, and no longer: served again while the hole is open, asked again once one lands, and served again where a rollback takes that solution back. Under the guard `small(n + ?0)`, `n < 5` is the guard's where `?0` is `5` and no other's.
#[test]
fn a_form_read_beside_an_open_spelling_is_remembered_until_a_solution_lands() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    for hole in 0..2 {
        context.birth_metavar(
            MetavarId(hole),
            Vec::new(),
            Term::intrinsic(Intrinsic::NatType),
        );
    }
    let open = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&n), Term::hole(0)));
    let below = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), nat(5)));

    context.with_frame(|context| {
        settle(
            context,
            &Term::apply(Term::free_var(&small), [open.clone()]),
            carrier(open),
        );
        assert_eq!(super::reduce(context, below.clone()), Ok(below.clone()));
        assert_eq!(
            context.cached_reduced(&below),
            Some(below.clone()),
            "remembered while nothing lands"
        );

        // A solution of another hole moves nothing of the spelling, and is not told apart.
        context.retracting(|context| {
            context.solve_metavar(MetavarId(1), nat(7));
            assert_eq!(context.cached_reduced(&below), None, "a solution landed");
            assert_eq!(super::reduce(context, below.clone()), Ok(below.clone()));
        });

        context.retracting(|context| {
            context.solve_metavar(MetavarId(0), nat(5));
            assert_eq!(super::reduce(context, below.clone()), Ok(truth()));
        });
        assert_eq!(
            super::reduce(context, below.clone()),
            Ok(below.clone()),
            "the solution that answered it was taken back"
        );

        context.solve_metavar(MetavarId(0), nat(0));
        assert_eq!(super::reduce(context, below.clone()), Ok(below));
    });
}

/// A form an older equation answered through a newer one still open is asked again once a solution lands. The older, `match n < ?0 | false => false | true => n < 10 end` at `false`, is spelled `n < 10` under the newer, `n < ?0` at `true`, and answers that form while the hole is open. Once the hole is `10` the newer is that form itself and answers first, as it does where the form was not asked before. The two contradict, so the answer tells which of them gave it. `n < 7` is asked first in both rows, so that the older is settled before the form is asked.
#[test]
fn a_form_answered_through_an_equation_still_open_is_asked_again_after_a_solution() {
    for asked_first in [false, true] {
        let Guarded { mut context, n, .. } = guarded();
        context.birth_metavar(
            MetavarId(0),
            Vec::new(),
            Term::intrinsic(Intrinsic::NatType),
        );
        let under = |bound: Term| Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), bound));
        let refuted = Term::intrinsic(Intrinsic::Bool(false));
        let older = Term::bool_match(
            under(Term::hole(0)),
            Term::intrinsic(Intrinsic::BoolType),
            refuted.clone(),
            under(nat(10)),
        );

        context.with_frame(|context| {
            refine_head(context, &older, &refuted).expect("the older equation registers");
            context.with_frame(|context| {
                refine_head(context, &under(Term::hole(0)), &truth())
                    .expect("the newer equation registers");
                context.plainly(|context| {
                    super::reduce(context, under(nat(7))).expect("reduces");
                    if asked_first {
                        assert_eq!(
                            super::reduce(context, under(nat(10))),
                            Ok(refuted.clone()),
                            "the older answers through the newer"
                        );
                    }
                    context.solve_metavar(MetavarId(0), nat(10));
                    assert_eq!(
                        super::reduce(context, under(nat(10))),
                        Ok(truth()),
                        "asked first: {asked_first}"
                    );
                });
            });
        });
    }
}

/// A settled spelling is left alone by what cannot change what its key reduces to: a refinement registered in a frame inside its entry's, that frame's exit, a judgment standing on its frame, and a rewrite of levels where it holds no universe metavariable, since reduction reads no level. The first three cleared every spelling while they were kept in a table beside the reducts, and settling again after them was most of what the probe at a stuck reduct cost.
#[test]
fn a_settled_spelling_outlives_what_cannot_change_it() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);

    context.with_frame(|context| {
        let at = settle(context, &guard, carrier(Term::free_var(&n)));

        context.with_frame(|context| {
            let other = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), nat(3)));
            refine_head(context, &other, &truth()).expect("the arm's equation registers");
            assert!(settled(context, &at), "a registration inside its frame");
        });
        assert!(settled(context, &at), "an inner frame's exit");

        let held = context.hold_frames();
        context.standing_on(&held, |_| ());
        assert!(settled(context, &at), "a judgment standing on its frame");

        context.default_universes(&[]).expect("no level to default");
        assert!(
            settled(context, &at),
            "a rewrite of levels it holds none of"
        );
    });
}

/// And it is forgotten by what can: its key registered again, which is another entry; a redefinition, which may change what any key reduces to; and the declaration's boundary, which nothing a budget paid for outlives.
#[test]
fn a_settled_spelling_is_forgotten_where_its_key_may_reduce_otherwise() {
    type Forget = fn(&mut Context, &Free, &Term);
    let registered_again: Forget = |context, _, guard| {
        refine_head(context, guard, &Term::intrinsic(Intrinsic::Bool(false)))
            .expect("the arm's equation registers");
    };
    let redefined: Forget = |context, small, _| {
        let (_, body) = below_ten(context);
        context.define(small, &body, None);
    };
    let restored: Forget = |context, _, _| context.restore_budget();

    for (what, forget) in [
        ("its key registered again", registered_again),
        ("a redefinition", redefined),
        ("the declaration's boundary", restored),
    ] {
        let Guarded {
            mut context,
            small,
            n,
        } = guarded();
        let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);

        context.with_frame(|context| {
            settle(context, &guard, carrier(Term::free_var(&n)));
            forget(context, &small, &guard);
            // Read by the name the entry in sight has now: its key registered again is another entry, which the name made before it is none of.
            let at = entry(context);
            assert!(!settled(context, &at), "{what} left the spelling standing");
        });
    }
}

// A name is read while the frame that registers its entry stands, and one read after its frame has left is refused, where a lookup that went on would answer for an entry that is not there: a spelling nobody asked for, and a bound taken off no equation.
#[test]
#[should_panic(
    expected = "an entry is read while the frame that registers it holds it as it was named"
)]
fn a_name_read_after_its_frame_has_left_is_refused() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);

    let at = context.with_frame(|context| settle(context, &guard, carrier(Term::free_var(&n))));
    settled(&context, &at);
}

// A frame's depth is taken again once the frame has left, where its number never is: another frame entered at the depth, registering the same key at the same equation, holds another entry, and the name of the first is refused there.
#[test]
#[should_panic(
    expected = "an entry is read while the frame that registers it holds it as it was named"
)]
fn a_name_read_in_another_frame_at_its_depth_is_refused() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);

    let at = context.with_frame(|context| settle(context, &guard, carrier(Term::free_var(&n))));
    context.with_frame(|context| {
        refine_head(context, &guard, &truth()).expect("the arm's equation registers");
        assert_eq!(entry(context).depth(), at.depth());
        settled(context, &at);
    });
}

// A key registered again in one frame is another entry, of a later equation: the first stands beside it, and its name reads its own spelling still.
#[test]
fn a_name_is_its_entrys_still_where_its_key_is_registered_again() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);

    context.with_frame(|context| {
        let at = settle(context, &guard, carrier(Term::free_var(&n)));
        refine_head(context, &guard, &Term::intrinsic(Intrinsic::Bool(false)))
            .expect("the arm's equation registers");
        assert_ne!(entry(context).equation(), at.equation());
        assert!(settled(context, &at));
    });
}

// An equation the frame restates steps aside at the place it held, and the name made of it before is refused.
#[test]
#[should_panic(
    expected = "an entry is read while the frame that registers it holds it as it was named"
)]
fn a_name_read_after_its_equation_is_restated_in_its_frame_is_refused() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);

    context.with_frame(|context| {
        let at = settle(context, &guard, carrier(Term::free_var(&n)));
        context.refine(&n, &nat(5));
        settled(context, &at);
    });
}

// A height names frames too, and a spelling read at a height whose frame has left is refused as a name is: the height taken inside an inner arm ends at that arm's frame, and outside it nothing stands there to hold what was settled at it.
#[test]
#[should_panic(expected = "a frame a height names stands while the height is read")]
fn a_spelling_read_at_a_height_whose_frame_has_left_is_refused() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);

    context.with_frame(|context| {
        let at = settle(context, &guard, carrier(Term::free_var(&n)));
        let inside = context.with_frame(|context| {
            let other = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), nat(3)));
            refine_head(context, &other, &truth()).expect("the arm's equation registers");
            context.scrutinee_height()
        });
        context.settled_key_at(&at, inside);
    });
}

/// A fresh definition forgets the spellings that were stuck on the name it defines, as it forgets the reducts naming it, and leaves the others.
#[test]
fn a_fresh_definition_forgets_the_spellings_stuck_on_it() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let later = context.fresh(Some("later"));
    let (later_type, later_body) = below_ten(&mut context);
    context.assume(&later, &later_type);
    let defined = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);
    let stuck = Term::apply(Term::free_var(&later), [Term::free_var(&n)]);

    context.with_frame(|context| {
        let defined_at = settle(context, &defined, carrier(Term::free_var(&n)));
        context.with_frame(|context| {
            let stuck_at = settle(context, &stuck, carrier(Term::free_var(&n)));

            context.define(&later, &later_body, None);

            assert!(!settled(context, &stuck_at));
            assert!(settled(context, &defined_at));
        });
    });
}

/// A form naming a local only inside an unsolved metavariable's spine is put to no equation: the metavariable is the unifier's to solve and no reduct of any key, and the certifier, handed its solution, never meets the form. So an open metavariable whose spine names the guard's local settles nothing, and neither does a sum stuck on one, though the filter in front of every entry reads no binder of either the key does not. A stuck form over the local itself settles the entry after them.
#[test]
fn a_form_naming_a_local_only_in_an_unsolved_metavariable_is_put_to_no_equation() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    context.birth_metavar(MetavarId(0), vec![(n, nat_type.clone())], nat_type);
    let open = Term::metavar_birthed(0, MetavarOrigin::Hole, vec![Term::free_var(&n)]);
    let stuck = Term::intrinsic(Intrinsic::nat_add(open.clone(), nat(1)));
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);

    context.with_frame(|context| {
        refine_head(context, &guard, &truth()).expect("the arm's equation registers");
        let at = entry(context);

        super::reduce(context, open).expect("reduces");
        assert!(!settled(context, &at), "the metavariable settled the entry");
        super::reduce(context, stuck).expect("reduces");
        assert!(
            !settled(context, &at),
            "the sum stuck on it settled the entry"
        );

        super::reduce(context, carrier(Term::free_var(&n))).expect("reduces");
        assert!(settled(context, &at), "the stuck form settled it");
    });
}

/// A form naming a local only inside a solved metavariable's spine names none once the solution is read, and is put to no equation, as the certifier puts none that names none. So `g(?m)` over a `g` with no definition, its `?m` born under the guard's local and solved to `2`, settles nothing, though the filter in front of every entry reads no binder of it the key does not. A stuck form over the local itself settles the entry after it.
#[test]
fn a_form_naming_a_local_only_in_a_solved_metavariable_is_put_to_no_equation() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    context.birth_metavar(MetavarId(0), vec![(n, nat_type.clone())], nat_type);
    let solved_to_two = Term::metavar_birthed(0, MetavarOrigin::Hole, vec![Term::free_var(&n)]);
    let form = Term::apply(Term::instance(nominal("g"), Vec::new()), [solved_to_two]);
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);
    context.solve_metavar(MetavarId(0), nat(2));

    context.with_frame(|context| {
        refine_head(context, &guard, &truth()).expect("the arm's equation registers");
        let at = entry(context);

        assert!(form.has_local_free(), "the spine names the guard's local");
        super::reduce(context, form).expect("reduces");
        assert!(!settled(context, &at), "the form settled the entry");

        super::reduce(context, carrier(Term::free_var(&n))).expect("reduces");
        assert!(settled(context, &at), "the stuck form settled it");
    });
}

/// A spelling settled while its key held an unsolved metavariable is asked for again once a solution has landed, since the solution may be what its key was stuck on; one that held none is not.
#[test]
fn a_spelling_that_held_an_unsolved_metavariable_is_settled_again_after_a_solution() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    context.birth_metavar(
        MetavarId(0),
        Vec::new(),
        Term::intrinsic(Intrinsic::NatType),
    );
    let ground = Term::free_var(&n);
    let open = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&n), Term::hole(0)));

    context.with_frame(|context| {
        let ground_at = settle(
            context,
            &Term::apply(Term::free_var(&small), [ground.clone()]),
            carrier(ground),
        );
        context.with_frame(|context| {
            let open_at = settle(
                context,
                &Term::apply(Term::free_var(&small), [open.clone()]),
                carrier(open),
            );

            context.solve_metavar(MetavarId(0), nat(1));

            assert!(!settled(context, &open_at));
            assert!(settled(context, &ground_at));
        });
    });
}

/// A rollback forgets a spelling settled after a solution it unwinds, which may be what its key reduced through, and leaves one settled before its mark: what a spelling read of the solutions is the ones committed when it settled.
#[test]
fn a_rollback_forgets_only_the_spellings_settled_past_what_it_unwinds() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    context.birth_metavar(
        MetavarId(0),
        Vec::new(),
        Term::intrinsic(Intrinsic::NatType),
    );
    let later = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&n), nat(1)));

    context.with_frame(|context| {
        let before = settle(
            context,
            &Term::apply(Term::free_var(&small), [Term::free_var(&n)]),
            carrier(Term::free_var(&n)),
        );
        context.with_frame(|context| {
            let after = context.retracting(|context| {
                context.solve_metavar(MetavarId(0), nat(1));

                settle(
                    context,
                    &Term::apply(Term::free_var(&small), [later.clone()]),
                    carrier(later),
                )
            });

            assert!(settled(context, &before), "settled before the mark");
            assert!(
                !settled(context, &after),
                "settled after an unwound solution"
            );
        });
    });
}

/// A spelling dies with its entry's frame: the same key registered in a frame entered at the same depth is another entry, with nothing settled.
#[test]
fn a_settled_spelling_dies_with_its_frame() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);

    context.with_frame(|context| {
        settle(context, &guard, carrier(Term::free_var(&n)));
    });
    context.with_frame(|context| {
        refine_head(context, &guard, &truth()).expect("the arm's equation registers");
        let at = entry(context);

        assert!(!settled(context, &at));
    });
}

/// A spelling settled again under an arm is read at its height while that height's view holds still, and is forgotten where the frame it ends at registers another equation, which it was not settled with in view. Its own spelling stays.
#[test]
fn a_spelling_settled_again_is_forgotten_where_its_height_registers_another() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);

    context.with_frame(|context| {
        let at = settle(context, &guard, carrier(Term::free_var(&n)));

        context.with_frame(|context| {
            let other = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), nat(3)));
            refine_head(context, &other, &truth()).expect("the arm's equation registers");
            assert!(!settled_here(context, &at), "nothing asked for it here yet");
            super::reduce(context, carrier(Term::free_var(&n))).expect("reduces");
            assert!(settled_here(context, &at), "the probe settled it again");

            let another = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), nat(5)));
            refine_head(context, &another, &truth()).expect("the arm's equation registers");
            assert!(
                !settled_here(context, &at),
                "another registration at its height"
            );
            assert!(settled(context, &at), "its own spelling stays");
        });
    });
}

/// A spelling settled again answers only beside the own spelling it was reduced on from: where the entry's own is settled anew to another term, what was reduced on from the one before is no reduct of it.
#[test]
fn a_spelling_settled_again_answers_only_beside_the_own_spelling_it_came_from() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);

    context.with_frame(|context| {
        let at = settle(context, &guard, carrier(Term::free_var(&n)));

        context.with_frame(|context| {
            let other = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), nat(3)));
            refine_head(context, &other, &truth()).expect("the arm's equation registers");
            super::reduce(context, carrier(Term::free_var(&n))).expect("reduces");
            assert!(settled_here(context, &at), "the probe settled it again");

            let anew = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), nat(7)));
            let footing = context.footing(false, None, false, false);
            context.record_settled_key(&at, Some(Settled { reduct: anew }), footing);
            assert!(
                !settled_here(context, &at),
                "its own spelling settled anew to another term"
            );
        });
    });
}

/// A spelling is kept, not reduced, across a height whose equation answers none of the forms it asks. Under a catch-all's `n` tests `n == k` at `false`, registered in one frame as a catch-all registers them, the probe `n == 0`, which the filter admits for each and none answers, settles each test a few times, its own spelling, its first spelling again and wherever the scan reaches a height before the one below it is asked, and keeps it at every other height: twice as many spend less than five times as much. Settled again at each height, each test read every other one height down, and what the probe spent grew with the cube. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn a_spelling_is_kept_across_a_height_whose_equation_answers_none_of_its_probes() {
    let few = catch_all_spent(8);
    let many = catch_all_spent(16);

    assert!(
        many < 5 * few,
        "eight tests spent {few} units and sixteen {many}"
    );
}

/// A stuck form is put to no settled spelling whose threshold it does not meet. Under a catch-all's `n` tests `n == k` at `false`, the probe `n == 0` meets none of their thresholds, each test's constant being its own, so the shared rule is asked of none of them, in the probe's scan or in the test that keeps a spelling, and what the probe spends grows with the tests: twice as many spend less than two and a half times as much. Each read, it grew with their square. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn a_stuck_form_is_put_to_no_settled_spelling_whose_threshold_it_does_not_meet() {
    let few = catch_all_spent(16);
    let many = catch_all_spent(32);

    assert!(
        2 * many < 5 * few,
        "sixteen tests spent {few} units and thirty-two {many}"
    );
}

/// What the probe `n == 0` spends under `tests` tests `n == k` at `false`, registered in one frame.
fn catch_all_spent(tests: usize) -> u64 {
    let Guarded { mut context, n, .. } = guarded();
    let test = |k: usize| Term::intrinsic(Intrinsic::nat_eql(Term::free_var(&n), nat(k)));

    context.with_frame(|context| {
        for k in 1..=tests {
            refine_head(context, &test(k), &Term::intrinsic(Intrinsic::Bool(false)))
                .expect("the test registers");
        }
        let before = context.consumed().units();
        super::reduce(context, test(0)).expect("reduces");
        context.consumed().units() - before
    })
}

/// What the settled-again fixtures reduce under: `b` and `c` at `Nat`, and `e`, `k`, `s`, `u` and `y` at `(Nat) -> Bool`.
struct Calls {
    context: Context<'static>,
    b: Free,
    c: Free,
    e: Free,
    k: Free,
    s: Free,
    u: Free,
    y: Free,
}

fn calls() -> Calls {
    let mut context = context();
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let x = context.fresh(Some("x"));
    let predicate = Term::func_type(
        [(x, nat_type.clone())],
        Term::intrinsic(Intrinsic::BoolType),
    );
    let [b, c] = ["b", "c"].map(|name| {
        let local = context.fresh(Some(name));
        context.assume(&local, &nat_type);
        local
    });
    let [e, k, s, u, y] = ["e", "k", "s", "u", "y"].map(|name| {
        let local = context.fresh(Some(name));
        context.assume(&local, &predicate);
        local
    });

    Calls {
        context,
        b,
        c,
        e,
        k,
        s,
        u,
        y,
    }
}

/// `f(argument)`.
fn call(f: &Free, argument: Term) -> Term {
    Term::apply(Term::free_var(f), [argument])
}

/// `match head | false => f(1) | true => f(0) end`, at `Bool`.
fn guard_over(head: Term, f: &Free) -> Term {
    Term::bool_match(
        head,
        Term::intrinsic(Intrinsic::BoolType),
        call(f, nat(1)),
        call(f, nat(0)),
    )
}

/// A spelling is settled again where the equation a height adds answers a form it asked. The guard `match e(c) | false => k(1) | true => k(0) end` is spelled again past an equation on `u(b)`, which moves nothing of it; one height up, an arm on `e(c)` answers the scrutinee its spelling is stuck on, so it is settled again, to `k(0)`, and answers `k(0)` there. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn a_spelling_is_settled_again_where_the_equation_a_height_adds_answers_a_probe() {
    let Calls {
        mut context,
        b,
        c,
        e,
        k,
        u,
        ..
    } = calls();
    let at_true = call(&k, nat(0));

    context.with_frame(|context| {
        refine_head(
            context,
            &guard_over(call(&e, Term::free_var(&c)), &k),
            &truth(),
        )
        .expect("the guard registers");
        context.with_frame(|context| {
            refine_head(context, &call(&u, Term::free_var(&b)), &truth())
                .expect("the unrelated equation registers");
            assert_eq!(
                super::reduce(context, at_true.clone()).expect("reduces"),
                at_true,
                "the guard is the stuck match past an equation on `u(b)`"
            );
            context.with_frame(|context| {
                refine_head(context, &call(&e, Term::free_var(&c)), &truth())
                    .expect("the arm's equation registers");
                assert_eq!(super::reduce(context, at_true).expect("reduces"), truth());
            });
        });
    });
}

/// A spelling is settled again where a spelling it reads has moved, though the equation a height adds answers none of its forms. The guard `match k(0) | false => s(1) | true => s(0) end` reads the guard `match e(c) | false => k(1) | true => k(0) end` at its scrutinee, one height down; an arm on `e(c)` moves that one to `k(0)` where it is read a height past the arm, so there the first takes its `true` arm, `s(0)`, and answers `s(0)`. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn a_spelling_is_settled_again_where_a_spelling_it_reads_has_moved() {
    let Calls {
        mut context,
        b,
        c,
        e,
        k,
        s,
        u,
        y,
    } = calls();
    let at_true = call(&s, nat(0));

    context.with_frame(|context| {
        refine_head(
            context,
            &guard_over(call(&e, Term::free_var(&c)), &k),
            &truth(),
        )
        .expect("the guard read registers");
        context.with_frame(|context| {
            refine_head(context, &guard_over(call(&k, nat(0)), &s), &truth())
                .expect("the guard reading it registers");
            context.with_frame(|context| {
                refine_head(context, &call(&u, Term::free_var(&b)), &truth())
                    .expect("the unrelated equation registers");
                context.with_frame(|context| {
                    refine_head(context, &call(&e, Term::free_var(&c)), &truth())
                        .expect("the arm's equation registers");
                    assert_eq!(
                        super::reduce(context, at_true.clone()).expect("reduces"),
                        at_true,
                        "the guard read is read one height down, past no arm on `e(c)`"
                    );
                    context.with_frame(|context| {
                        refine_head(context, &call(&y, Term::free_var(&b)), &truth())
                            .expect("the last equation registers");
                        assert_eq!(super::reduce(context, at_true).expect("reduces"), truth());
                    });
                });
            });
        });
    });
}

/// A frame's newest equation is asked before an older one is settled for the probe. Under `n < 20` and then `(n, 0).0`, registered in one frame, the probe `n` is the newer one's reduced spelling and nothing the older one answers, and it leaves the older one unsettled at the height in view. The probe is a local because a form's parts are probes of their own, and one that nothing answers settles every equation its filter admits. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn a_frames_newest_equation_answers_before_an_older_one_is_settled() {
    let Guarded { mut context, n, .. } = guarded();
    let held = Term::proj(Term::tuple([Term::free_var(&n), nat(0)]), 0);

    context.with_frame(|context| {
        let bound = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), nat(20)));
        refine_head(context, &bound, &truth()).expect("the older equation registers");
        let older = entry(context);
        refine_head(context, &held, &nat(3)).expect("the newer equation registers");

        assert_eq!(
            super::reduce(context, Term::free_var(&n)),
            Ok(nat(3)),
            "the newer equation answers the probe"
        );
        assert!(
            !settled_here(context, &older),
            "and the older one is not settled for it"
        );
    });
}

/// A settlement settles, at the height in view, its own equation and no other but the newest. Each of three equations is a match on `e(c)`, over `k`, `s` and `y`, oldest first, and the probe `k(0)` is admitted for the first alone. Settling that one again reduces `e(c)`, which is put to the other two one height down, where each reads its own spelling; at the height in view the newest reads its own still, and the one between them another. So a scan that read that one before this settlement reads it as it stands. The certifier's `whnf::equation_scope_tests` holds this proposition under this name.
#[test]
fn a_settlement_settles_only_itself_and_the_newest_at_the_height_in_view() {
    let Calls {
        mut context,
        c,
        e,
        k,
        s,
        y,
        ..
    } = calls();
    let probe = call(&k, nat(0));
    let head = call(&e, Term::free_var(&c));

    context.with_frame(|context| {
        refine_head(context, &guard_over(head.clone(), &k), &truth())
            .expect("the oldest registers");
        let oldest = entry(context);
        context.with_frame(|context| {
            refine_head(context, &guard_over(head.clone(), &s), &truth())
                .expect("the one between registers");
            let between = entry(context);
            context.with_frame(|context| {
                refine_head(context, &guard_over(head, &y), &truth())
                    .expect("the newest registers");
                let newest = entry(context);

                assert_eq!(super::reduce(context, probe.clone()), Ok(probe));
                assert!(
                    settled_here(context, &oldest),
                    "the probe settles the oldest"
                );
                assert!(
                    settled(context, &between) && settled(context, &newest),
                    "and that settlement settles the other two's own spellings"
                );
                assert!(
                    settled_here(context, &newest) && !settled_here(context, &between),
                    "of which the height in view reads the newest's alone"
                );
            });
        });
    });
}

/// A settlement records what is asked in its own view. What a judgment made on the way asks, standing on frames of its own, is no part of the record: it would name entries of frames the settlement does not stand on.
#[test]
fn a_settlement_records_nothing_asked_on_the_frames_a_judgment_stands_on() {
    let Guarded {
        mut context,
        small,
        n,
    } = guarded();
    let guard = Term::apply(Term::free_var(&small), [Term::free_var(&n)]);
    let probed = carrier(Term::free_var(&n));
    let held = context.with_frame(|context| {
        refine_head(context, &guard, &truth()).expect("the arm's equation registers");
        context.hold_frames()
    });

    context.begin_probes();
    context
        .standing_on(&held, |context| super::reduce(context, probed.clone()))
        .expect("reduces");
    let stood = context.end_probes();
    assert!(stood.asked().is_empty() && stood.stopped().is_empty());

    context.begin_probes();
    context
        .with_frame(|context| {
            refine_head(context, &guard, &truth()).expect("the arm's equation registers");
            super::reduce(context, probed)
        })
        .expect("reduces");
    assert!(!context.end_probes().stopped().is_empty());
}

/// A spelling is settled again where the equation a height adds answers a form over a binder another arm brings in, which no name of its key tells: under `f(c)` at `j + 1`, a guard stuck on `j + 1 < 10` is `k(0)` in an arm on `f(c) < 10`.
#[test]
fn a_spelling_is_settled_again_where_the_equation_added_answers_through_a_binder_brought_in() {
    let Calls {
        mut context,
        b,
        c,
        k,
        u,
        ..
    } = calls();
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let [x, f, j] = ["x", "f", "j"].map(|name| context.fresh(Some(name)));
    context.assume(
        &f,
        &Term::func_type([(x, nat_type.clone())], nat_type.clone()),
    );
    context.assume(&j, &nat_type);
    let brought = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&j), nat(1)));
    let under_ten = |term: Term| Term::intrinsic(Intrinsic::nat_lt(term, nat(10)));
    let at_true = call(&k, nat(0));

    context.with_frame(|context| {
        refine_head(context, &call(&f, Term::free_var(&c)), &brought)
            .expect("the arm that brings `j` in registers");
        context.with_frame(|context| {
            refine_head(
                context,
                &guard_over(under_ten(brought.clone()), &k),
                &truth(),
            )
            .expect("the guard registers");
            context.with_frame(|context| {
                refine_head(context, &call(&u, Term::free_var(&b)), &truth())
                    .expect("the unrelated equation registers");
                assert_eq!(
                    super::reduce(context, at_true.clone()).expect("reduces"),
                    at_true,
                    "the guard is the stuck match past an equation on `u(b)`"
                );
                context.with_frame(|context| {
                    refine_head(context, &under_ten(call(&f, Term::free_var(&c))), &truth())
                        .expect("the arm's equation registers");
                    assert_eq!(super::reduce(context, at_true).expect("reduces"), truth());
                });
            });
        });
    });
}
