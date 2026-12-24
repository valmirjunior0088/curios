//! A retry stands on the frames its problem holds: its locals, refinements, witnesses and guards, and an equation withheld for an arm.

use {
    crate::context::test_support::*,
    crate::*,
    curios_core::{Build, Free, Intrinsic, MetavarId, Nat, Term},
};

fn bool_type() -> Term {
    Term::intrinsic(Intrinsic::BoolType)
}

/// An arm re-types `x` under its own name; a problem parked there is retried where `x` is live at its unspecialized type — the enclosing frame, where a drain or a turnaround after the arm runs it. The retry sees the arm's type, because it stands on the frames the problem holds, the arm's among them.
#[test]
fn a_retry_sees_a_local_at_the_type_its_problem_holds() {
    let mut context = context();
    let x = context.fresh(Some("x"));

    context.with_frame(|context| {
        context.assume(&x, &nat());
        let held = context.with_frame(|context| {
            context.assume(&x, &bool_type());
            context.hold_frames()
        });

        assert_eq!(context.assumption(&x), Some(&nat()));
        let seen = context.standing_on(&held, |context| context.assumption(&x).cloned());
        assert_eq!(seen, Some(bool_type()));
        assert_eq!(context.assumption(&x), Some(&nat()));
    });
}

/// A refinement of the context a retry happens to run in is none of the problem's: the problem parked before the arm registering it was entered, so the retry, which sets that arm's frame aside, decides it without the equation, and the arm has it again once the retry is over.
#[test]
fn a_retry_does_not_see_a_refinement_of_the_context_it_runs_in() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let zero = Term::intrinsic(Intrinsic::Nat(Nat::new(0_usize)));

    context.with_frame(|context| {
        context.assume(&x, &nat());
        let held = context.hold_frames();

        context.with_frame(|context| {
            context.refine(&x, &zero);
            assert_eq!(context.var_reduct(&x), Some(&zero));

            let seen = context.standing_on(&held, |context| context.var_reduct(&x).cloned());
            assert_eq!(seen, None);
            assert_eq!(context.var_reduct(&x), Some(&zero));
        });
    });
}

/// A frame's guards are read back newest first, by the context and by a judgment standing on the frame alike. A proof the elaborator writes admits its guards as it meets them, so their order is the proof's; a hash map's own order differs from one run to the next, and eight keys agreeing with it by chance is one run in forty thousand.
#[test]
fn a_frames_guards_are_read_back_newest_first() {
    let mut context = context();
    let f = context.fresh(Some("f"));
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    let guards = (0..8_usize)
        .map(|n| {
            Term::apply(
                Term::free_var(&f),
                [Term::intrinsic(Intrinsic::Nat(Nat::new(n)))],
            )
        })
        .collect::<Vec<_>>();
    let recorded = |context: &Context| {
        context
            .visible_scrutinee_entries()
            .map(|(_, entry)| entry.key.clone())
            .collect::<Vec<_>>()
    };

    let newest_first = guards.iter().rev().cloned().collect::<Vec<_>>();
    context.with_frame(|context| {
        for guard in &guards {
            context.refine_scrutinee_spellings(vec![(guard.clone(), guard.clone(), false)], &truth);
        }
        assert_eq!(recorded(context), newest_first);

        let held = context.hold_frames();
        let stood = context.standing_on(&held, |context| recorded(context));
        assert_eq!(stood, newest_first);
    });
}

/// A frame's definitions are read back in the order they were defined: a report names an unfolded `rec` group by the first definition of its structure it finds, and what holds the frame reads them in that order too. Eight names agreeing with a hash map's own order by chance is one run in forty thousand.
#[test]
fn a_frames_definitions_are_read_back_in_the_order_they_were_defined() {
    let mut context = context();
    let names = (0..8_usize)
        .map(|n| context.fresh(Some(&format!("d{n}"))))
        .collect::<Vec<_>>();

    let held = context.with_frame(|context| {
        for (n, name) in names.iter().enumerate() {
            context.define(name, &Term::intrinsic(Intrinsic::Nat(Nat::new(n))), None);
        }

        context.hold_frames()
    });

    // Where the frame has left, no frame in view defines any of them, so a judgment standing on it reads every one.
    let defined = context
        .typing
        .frames
        .held_definitions_apart(&held)
        .into_iter()
        .map(|(name, _)| name)
        .collect::<Vec<_>>();
    assert_eq!(defined, names);
}

/// A metavariable born in a retry is born in the problem's context: its telescope holds the locals of the frames the problem holds, and none of the live context's, which its spine would otherwise carry into a term that never bound them.
#[test]
fn a_metavariable_born_in_a_retry_has_exactly_the_locals_its_problem_holds() {
    let mut context = context();
    let a = context.fresh(Some("a"));
    let b = context.fresh(Some("b"));

    let held = context.with_frame(|context| {
        context.assume(&a, &nat());
        context.hold_frames()
    });

    context.with_frame(|context| {
        context.assume(&b, &nat());
        let names = context.standing_on(&held, |context| {
            context
                .birth_telescope()
                .iter()
                .map(|(name, _)| *name)
                .collect::<Vec<_>>()
        });
        assert_eq!(names, vec![a]);
    });
}

/// A retry resolves witnesses through the `use` binders of the frames its problem holds, never through the live context's.
#[test]
fn a_retry_resolves_through_the_witness_scope_its_problem_holds() {
    let mut context = context();
    let live = context.fresh(Some("live"));

    let held = context.with_frame(|context| context.hold_frames());

    context.with_frame(|context| {
        context.assume_witness(&live, &nat());
        let scope = context.standing_on(&held, |context| {
            context.witness_scope().cloned().collect::<Vec<_>>()
        });
        assert!(scope.is_empty(), "{scope:?}");
        assert_eq!(context.witness_scope().count(), 1);
    });
}

/// A retry inside a retry sets the outer retry's frames aside in turn, and gives them back when it ends: the live context the outer retry set aside stays aside until the outer retry is over.
#[test]
fn a_retry_inside_a_retry_gives_the_outer_one_its_frames_back() {
    let mut context = context();
    let a = context.fresh(Some("a"));
    let b = context.fresh(Some("b"));
    let live = context.fresh(Some("live"));

    let outer = context.with_frame(|context| {
        context.assume(&a, &nat());
        context.hold_frames()
    });
    let inner = context.with_frame(|context| {
        context.assume(&b, &nat());
        context.hold_frames()
    });

    context.with_frame(|context| {
        context.assume(&live, &nat());
        context.standing_on(&outer, |context| {
            let (sees_a, sees_b) = context.standing_on(&inner, |context| {
                (
                    context.assumption(&a).is_some(),
                    context.assumption(&b).is_some(),
                )
            });
            assert!(!sees_a && sees_b);
            assert!(context.assumption(&a).is_some());
            assert!(
                context.assumption(&live).is_none(),
                "the outer retry's frames are back"
            );
        });
        assert!(context.assumption(&live).is_some());
    });
}

/// An equation whose scrutinee names no local once an arm refines a variable answers nothing in that arm, and answers again after it. The certifier restates the equations in force under an arm's solution and records none under a closed spelling, so an equation left answering here would accept in the arm a proof the certifier refuses.
///
/// The control is an equation that names a second variable the arm does not refine: its instance still names a local, the certifier still records it, and it answers at that instance, the recorded spelling stepping aside for the arm.
#[test]
fn an_equation_a_refinement_closes_is_withheld_for_the_arm() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let m = context.fresh(Some("m"));
    let literal = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    let closing = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), literal(3)));
    let open = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), Term::free_var(&m)));

    context.with_frame(|context| {
        context.assume(&n, &nat());
        context.assume(&m, &nat());
        for guard in [&closing, &open] {
            context.refine_scrutinee_spellings(vec![(guard.clone(), guard.clone(), false)], &truth);
        }
        assert_eq!(context.scrutinee_reduct(&closing), Some(truth.clone()));

        context.with_frame(|context| {
            context.refine(&n, &literal(5));

            assert_eq!(
                context.scrutinee_reduct(&closing),
                None,
                "the guard is about a closed term in this arm"
            );
            // The instance is the guard with `n` as the arm refines it: a successor over a literal, which an arm restates as substituted and a probe meets as reduced.
            let instance = open.substitute(&[(n, literal(5))]);
            assert_eq!(
                context.scrutinee_reduct(&instance),
                Some(truth.clone()),
                "an equation that still names a local stands, at the instance the arm is checked at"
            );
            assert_eq!(
                context.scrutinee_reduct(&open),
                None,
                "and its recorded spelling steps aside for the instance"
            );
            assert_eq!(
                context
                    .visible_scrutinee_entries()
                    .map(|(_, entry)| entry.key.clone())
                    .collect::<Vec<_>>(),
                vec![instance]
            );
        });

        assert_eq!(
            context.scrutinee_reduct(&open),
            Some(truth.clone()),
            "which answers again once the arm is left"
        );

        assert_eq!(
            context.scrutinee_reduct(&closing),
            Some(truth.clone()),
            "and the guard answers again once the arm is left"
        );
    });
}

/// An equation that names nothing an arm solves is restated under its own key in the arm's frame, and the entry there stands in for the recorded one while the arm stands: one equation is in view under the key, the arm's, and the recorded one again once the arm is left.
#[test]
fn an_equation_an_arm_restates_under_its_own_key_stands_in_for_the_recorded_one() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let bound = context.fresh(Some("bound"));
    let literal = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    // A local whose type names `n`, and a guard that names that local alone.
    let bounded = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), literal(9)));
    let guard = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&bound), literal(3)));
    let in_view = |context: &Context| {
        context
            .visible_scrutinee_entries()
            .map(|(_, entry)| (entry.key.clone(), entry.restates))
            .collect::<Vec<_>>()
    };

    context.with_frame(|context| {
        context.assume(&n, &nat());
        context.assume(&bound, &bounded);
        context.refine_scrutinee_spellings(vec![(guard.clone(), guard.clone(), false)], &truth);
        assert_eq!(in_view(context), vec![(guard.clone(), false)]);

        context.with_frame(|context| {
            context.refine(&n, &literal(5));

            assert_eq!(
                in_view(context),
                vec![(guard.clone(), true)],
                "the arm's entry alone, standing in for the recorded one"
            );
            assert_eq!(context.scrutinee_reduct(&guard), Some(truth.clone()));
        });

        assert_eq!(
            in_view(context),
            vec![(guard.clone(), false)],
            "and the recorded one again once the arm is left"
        );
    });
}

/// An arm that withholds the equation a key holds outside it and then records an equation of its own under that key keeps the recorded one aside: the arm's alone is in view, and the recorded one again once the arm is left.
#[test]
fn an_arm_that_records_under_a_key_it_withheld_keeps_it_aside() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let literal = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    let guard = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), literal(3)));
    let depths = |context: &Context| {
        context
            .visible_scrutinee_entries()
            .filter(|(_, entry)| entry.key == guard)
            .map(|(name, _)| name.depth())
            .collect::<Vec<_>>()
    };

    context.with_frame(|context| {
        context.assume(&n, &nat());
        context.refine_scrutinee_spellings(vec![(guard.clone(), guard.clone(), false)], &truth);
        let recorded = depths(context);
        assert_eq!(recorded.len(), 1);

        context.with_frame(|context| {
            context.refine(&n, &literal(5));
            assert_eq!(depths(context), Vec::<usize>::new(), "the arm withholds it");

            context.refine_scrutinee_spellings(vec![(guard.clone(), guard.clone(), false)], &truth);
            let in_view = depths(context);
            assert_eq!(in_view.len(), 1, "{in_view:?}");
            assert!(in_view[0] > recorded[0], "{in_view:?}");
        });

        assert_eq!(depths(context), recorded, "it answers again after the arm");
    });
}

/// Two equations one solution spells alike leave two in view, both the arm's: over `bound <= 3`, which reads `n` through the type of `bound` alone and is restated under its own key, and `bound <= n` inside it, whose instance at `3` is that same key, the arm that refines `n` to `3` keeps the first aside though the second is recorded under its key. The second is assumed another case, since one assumed the same says nothing the first does not and is not recorded.
#[test]
fn an_instance_spelled_as_a_restated_equation_leaves_that_one_aside() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let bound = context.fresh(Some("bound"));
    let literal = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    let bounded = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), literal(9)));
    let outer = Term::intrinsic(Intrinsic::NatLe(Term::free_var(&bound), literal(3)));
    let inner = Term::intrinsic(Intrinsic::NatLe(Term::free_var(&bound), Term::free_var(&n)));
    assert_eq!(inner.substitute(&[(n, literal(3))]), outer);
    let depths = |context: &Context| {
        context
            .visible_scrutinee_entries()
            .filter(|(_, entry)| entry.key == outer)
            .map(|(name, _)| name.depth())
            .collect::<Vec<_>>()
    };

    context.with_frame(|context| {
        context.assume(&n, &nat());
        context.assume(&bound, &bounded);
        context.refine_scrutinee_spellings(vec![(outer.clone(), outer.clone(), false)], &truth);
        let recorded = depths(context);
        assert_eq!(recorded.len(), 1);

        context.with_frame(|context| {
            let other = Term::intrinsic(Intrinsic::Bool(false));
            context.refine_scrutinee_spellings(vec![(inner.clone(), inner.clone(), false)], &other);

            context.with_frame(|context| {
                context.refine(&n, &literal(3));

                let in_view = depths(context);
                assert_eq!(in_view.len(), 2, "{in_view:?}");
                assert!(
                    in_view.iter().all(|depth| *depth > recorded[0]),
                    "{in_view:?}"
                );
            });
        });

        assert_eq!(depths(context), recorded, "it answers again after the arm");
    });
}

/// A withheld equation stays withheld for a judgment standing on the frames it was withheld in, as what is judged of a metavariable born there and a parked problem's retry do: the entry that withholds it is its arm's frame's, and shadows the equation there as it did in the arm.
#[test]
fn a_withheld_equation_stays_withheld_where_its_frames_are_stood_on() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let literal = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    let guard = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), literal(3)));

    let (outside, inside) = context.with_frame(|context| {
        context.assume(&n, &nat());
        context.refine_scrutinee_spellings(vec![(guard.clone(), guard.clone(), false)], &truth);
        let outside = context.hold_frames();

        let inside = context.with_frame(|context| {
            context.refine(&n, &literal(5));
            context.hold_frames()
        });

        (outside, inside)
    });

    assert_eq!(
        context.at_birth(&outside, |context| context.scrutinee_reduct(&guard)),
        Some(truth),
        "the guard's own arm answers"
    );
    assert_eq!(
        context.at_birth(&inside, |context| context.scrutinee_reduct(&guard)),
        None,
        "the arm that closed it does not"
    );
}

/// An arm that refines a variable restates every equation naming it into its own frame, numbered outermost frame first, the order the certifier restates them in (`Scope::restate`), so the two checkers number an arm's instances alike.
#[test]
fn an_arms_restated_equations_are_numbered_outermost_frame_first() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let m = context.fresh(Some("m"));
    let literal = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    let outer = Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), Term::free_var(&m)));
    let inner = Term::intrinsic(Intrinsic::nat_le(Term::free_var(&n), Term::free_var(&m)));

    context.with_frame(|context| {
        context.assume(&n, &nat());
        context.assume(&m, &nat());
        context.refine_scrutinee_spellings(vec![(outer.clone(), outer.clone(), false)], &truth);
        context.with_frame(|context| {
            context.refine_scrutinee_spellings(vec![(inner.clone(), inner.clone(), false)], &truth);
            context.with_frame(|context| {
                context.refine(&n, &literal(5));

                let numbered = |key: &Term| {
                    context
                        .visible_scrutinee_entries()
                        .find(|(_, entry)| entry.key == *key)
                        .map(|(_, entry)| entry.equation)
                        .expect("the arm restates the equation at its instance")
                };
                let outer_instance = outer.substitute(&[(n, literal(5))]);
                let inner_instance = inner.substitute(&[(n, literal(5))]);
                assert!(numbered(&outer_instance) < numbered(&inner_instance));
            });
        });
    });
}

/// A bound the search refused is woken by a metavariable its scope holds, wherever the scope holds it, since the refusal read all of it: in the type of a binder or of a `use` premise, in what a local definition or a refined variable stands for, and in a guard or the case it was taken at. One the search was never asked for waits on its statement alone.
#[test]
fn a_refused_bound_is_woken_by_what_its_scope_holds() {
    type Holding = fn(&mut Context, &Free, Term);
    let scopes: [(&str, Holding); 6] = [
        ("a binder", |context, name, blank| {
            context.assume(name, &blank)
        }),
        ("a premise", |context, name, blank| {
            context.assume_witness(name, &blank)
        }),
        ("a definition", |context, name, blank| {
            context.define(name, &blank, None)
        }),
        ("a refined variable", |context, name, blank| {
            context.refine(name, &blank)
        }),
        ("a guard", |context, name, blank| {
            let guard = Term::apply(Term::free_var(name), [blank]);
            let truth = Term::intrinsic(Intrinsic::Bool(true));
            context.refine_scrutinee_spellings(vec![(guard.clone(), guard, false)], &truth);
        }),
        ("a guard's case", |context, name, blank| {
            let guard = Term::apply(Term::free_var(name), [nat()]);
            context.refine_scrutinee_spellings(vec![(guard.clone(), guard, false)], &blank);
        }),
    ];

    for (part, holding) in scopes {
        for refused in [true, false] {
            let mut context = context();
            let name = context.fresh(Some("x"));
            let blank = MetavarId(0);
            context.birth_metavar(blank, Vec::new(), nat());
            context.with_frame(|context| {
                holding(context, &name, Term::hole(blank));
                park_bound(context, refused);
            });
            assert!(context.wake_parked().is_empty(), "{part}");

            context.solve_metavar(blank, Term::intrinsic(Intrinsic::Nat(Nat::new(0_usize))));

            let woken = context.wake_parked().len();
            assert_eq!(woken, usize::from(refused), "{part}, refused: {refused}");
        }
    }
}

/// What the scope holds may be solved to a term that holds another metavariable, and the bound waits on that one then.
#[test]
fn a_refused_bound_waits_on_what_its_scopes_metavariables_were_solved_to() {
    let mut context = context();
    let name = context.fresh(Some("x"));
    let [solved, inner] = [MetavarId(0), MetavarId(1)];
    for id in [solved, inner] {
        context.birth_metavar(id, Vec::new(), nat());
    }
    context.solve_metavar(solved, Term::hole(inner));
    context.wake_parked();

    let scope = context.with_frame(|context| {
        context.assume(&name, &Term::hole(solved));
        park_bound(context, true);

        context.hold_frames()
    });
    assert!(context.any_unsolved(scope.terms()));

    context.solve_metavar(inner, Term::intrinsic(Intrinsic::Nat(Nat::new(0_usize))));

    assert!(!context.any_unsolved(scope.terms()));
    assert_eq!(context.wake_parked().len(), 1);
}

/// An equation answers nothing in a frame that binds a local of a frame outside it again at another type, nor further in: what it settled to there would rest on that type and outlive the frame. One registered in that frame answers, as does every equation where the local is bound again at its own type, and the outer one answers again once the frame is left.
#[test]
fn an_equation_answers_nothing_where_a_local_is_bound_again_at_another_type() {
    let mut context = context();
    let f = context.fresh(Some("f"));
    let p = context.fresh(Some("p"));
    let truth = Term::intrinsic(Intrinsic::Bool(true));
    let applied = |argument: Term| Term::apply(Term::free_var(&f), [argument]);
    let guard = applied(Term::free_var(&p));
    let own = applied(applied(Term::free_var(&p)));

    context.with_frame(|context| {
        context.assume(&p, &nat());
        context.refine_scrutinee_spellings(vec![(guard.clone(), guard.clone(), false)], &truth);

        for (type_, answered) in [(nat(), Some(truth.clone())), (bool_type(), None)] {
            context.with_frame(|context| {
                context.assume(&p, &type_);
                context.refine_scrutinee_spellings(vec![(own.clone(), own.clone(), false)], &truth);
                assert_eq!(context.scrutinee_reduct(&guard), answered);
                assert_eq!(context.scrutinee_reduct(&own), Some(truth.clone()));

                context.with_frame(|context| {
                    assert_eq!(context.scrutinee_reduct(&guard), answered, "further in");
                    assert_eq!(context.scrutinee_reduct(&own), Some(truth.clone()));
                });
            });

            assert_eq!(context.scrutinee_reduct(&guard), Some(truth.clone()));
        }
    });
}
