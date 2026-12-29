//! Consistency: positive cycles and contradictory bounds refused with the least conflict and the origins that show it, constraints discharged at insertion, a context held to the naturals, and speculation rolled back.

use {
    crate::universes::solver::{test_support::*, *},
    curios_common::{Authored, Plicity, Symbol},
    curios_core::{
        Anchor, Anchored, ArgumentSite, CalleeId, Extent, Global, Mention, SortForm, WrittenSort,
    },
};

/// A scheme stating one constraint.
fn raised_in_a_scheme() -> UniverseContext {
    UniverseContext {
        parameter_count: 2,
        quality_count: 0,
        constraints: vec![UniverseConstraint {
            lower: Level::param(UniverseParam(0)),
            upper: Level::param(UniverseParam(1)),
        }],
    }
}

/// An instance one of whose bounds has no level to be raised at leaves nothing of the bounds raised before it, and no scope open: they are an instance's together.
#[test]
fn an_instance_a_bound_of_which_overflows_leaves_none_of_its_bounds() {
    let [first, second] = [0, 1].map(|at| Level::param(UniverseParam(at)));
    let scheme = UniverseContext {
        parameter_count: 2,
        quality_count: 0,
        constraints: vec![
            UniverseConstraint {
                lower: first.clone(),
                upper: second.clone(),
            },
            UniverseConstraint {
                lower: first.checked_add(u32::MAX).unwrap(),
                upper: second,
            },
        ],
    };
    let mut solver = UniverseSolver::new(0);
    let solved = Level::meta(solver.mint(Provenance::Occurrence, None));
    let universes = Universes {
        levels: vec![Level::constant(1), solved],
        qualities: Vec::new(),
    };

    let refused = solver.instantiate_at(&scheme, &universes, unwritten_use(), |_| (), |(), _| ());

    assert_eq!(refused, Err(UniverseError::OffsetOverflow));
    assert_eq!(solver.open_scopes(), 0);
    assert_eq!(solver.constraint_count(), 0);
}

/// A constraint an occurrence instantiates is restated where the occurrence is written and names the declaration the occurrence instantiates: the conflict it closes is reported at a term its reader wrote, with whose bound it is.
#[test]
fn a_constraint_an_occurrence_instantiates_takes_its_place_and_names_what_it_instantiates() {
    let scheme = raised_in_a_scheme();
    let used = Global::Authored(Authored::from(["app", "coerce"]));
    let written = Extent {
        anchor: Anchor::of(Anchored::Entry),
        start: 9,
        end: 15,
        stamp: 0,
    };
    let mut solver = UniverseSolver::new(0);

    solver
        .instantiate(
            &scheme,
            Occurrence {
                instantiated: used,
                extent: Some(written),
            },
            |_| (),
            |(), _| (),
        )
        .unwrap();

    let constraints = solver.raised();
    let [(_, origin)] = constraints.as_slice() else {
        panic!("one constraint, got {constraints:?}");
    };
    assert_eq!(
        **origin,
        UniverseConstraintOrigin::Restated {
            declaration: used,
            extent: Some(written),
        }
    );
}

#[test]
fn solver_rejects_direct_and_long_positive_cycles_with_paths() {
    let mut solver = UniverseSolver::new(0);
    let u = solver.fresh(UniverseRole::Generalizable, None);
    solver
        .add_leq(
            Level::meta(u).succ().unwrap(),
            Level::meta(u),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    let error = solver.check_consistent().unwrap_err();
    assert!(matches!(
        error,
        UniverseError::Inconsistency { path, .. } if path.len() == 1
    ));

    let mut solver = UniverseSolver::new(0);
    let u = solver.fresh(UniverseRole::Generalizable, None);
    let v = solver.fresh(UniverseRole::Generalizable, None);
    let w = solver.fresh(UniverseRole::Generalizable, None);
    solver
        .add_leq(
            Level::meta(u).succ().unwrap(),
            Level::meta(v),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    solver
        .add_leq(
            Level::meta(v),
            Level::meta(w),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    solver
        .add_leq(
            Level::meta(w),
            Level::meta(u),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    let error = solver.check_consistent().unwrap_err();
    assert!(
        matches!(
        error,
        UniverseError::Inconsistency { ref path, .. } if path.len() == 3
        ),
        "{error:?}"
    );
}

/// A constraint keeps where it was raised through an assignment that rewrites its inequality, and through the rollback of that rewrite: the store moves the inequality and never its origin, so a conflict found after the rewrite still names the slot the term was checked as.
#[test]
fn a_held_constraint_keeps_its_slot_through_a_rewrite_and_its_rollback() {
    let held = UniverseConstraintOrigin::Held {
        extent: None,
        proposition: false,
        site: Some(ArgumentSite {
            callee: CalleeId::Function(Mention::Declaration(Global::Authored(Authored::from([
                "app", "coerce",
            ])))),
            parameter: Some(Symbol::new("A")),
            plicity: Plicity::Explicit,
            position: 0,
        }),
    };
    let mut solver = UniverseSolver::new(0);
    let lower = solver.fresh(UniverseRole::Flexible, None);
    let upper = solver.fresh(UniverseRole::Generalizable, None);
    let chosen = solver.fresh(UniverseRole::Generalizable, None);
    solver
        .add_leq(Level::meta(lower), Level::meta(upper), held.clone())
        .unwrap();
    let raised = UniverseConstraint {
        lower: Level::meta(lower),
        upper: Level::meta(upper),
    };

    let mark = solver.mark();
    solver.assign(lower, Level::meta(chosen)).unwrap();
    let rewritten = UniverseConstraint {
        lower: Level::meta(chosen),
        upper: Level::meta(upper),
    };
    assert_eq!(solver.raised(), vec![(&rewritten, &held)]);

    solver.rollback(mark);
    solver.commit(mark);
    assert_eq!(solver.raised(), vec![(&raised, &held)]);
}

#[test]
fn a_written_type_origin_survives_into_an_inconsistency_path() {
    let written = WrittenSort {
        extent: None,
        form: SortForm::Type,
        local: false,
    };
    let mut solver = UniverseSolver::new(0);
    solver.fresh(
        UniverseRole::Generalizable,
        Some(UniverseConstraintOrigin::Written(written.clone())),
    );

    solver
        .add_leq(
            Level::meta(UniverseMetaId(0)).succ().unwrap(),
            Level::meta(UniverseMetaId(0)),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    let error = solver.check_consistent().unwrap_err();

    assert!(matches!(
        error,
        UniverseError::Inconsistency { path, .. }
            if path.contains(&UniverseConstraintOrigin::Written(written.clone()))
    ));
}

// Two levels held one are one level under whichever name the solver kept, so a conflict is told by the one its constraint was raised over, on whichever side of the equation that stood, and not by the other, which only equals it.
#[test]
fn an_inconsistency_path_names_the_level_its_constraint_was_raised_over() {
    let written = |local: bool| {
        UniverseConstraintOrigin::Written(WrittenSort {
            extent: None,
            form: SortForm::Type,
            local,
        })
    };
    for raised_first in [true, false] {
        let mut solver = UniverseSolver::new(0);
        let raised = Level::meta(solver.fresh(UniverseRole::Flexible, Some(written(true))));
        let equal = Level::meta(solver.fresh(UniverseRole::Flexible, Some(written(false))));
        let (left, right) = match raised_first {
            true => (raised.clone(), equal),
            false => (equal, raised.clone()),
        };
        solver
            .add_eq(left, right, UniverseConstraintOrigin::Converted)
            .unwrap();
        solver
            .add_leq(
                raised.clone().succ().unwrap(),
                raised,
                UniverseConstraintOrigin::Converted,
            )
            .unwrap();
        let error = solver.check_consistent().unwrap_err();

        let UniverseError::Inconsistency { path, .. } = &error else {
            panic!("raised first: {raised_first}: {error:?}");
        };
        assert!(
            path.contains(&written(true)) && !path.contains(&written(false)),
            "raised first: {raised_first}: {path:?}"
        );
    }
}

/// Two levels a conflict was raised over are one through a third that no constraint names, so the third is told as well: without its equations nothing conflicts. A fourth that only equals the third closes nothing and is not told, nor is the third once its equations are taken back.
#[test]
fn an_inconsistency_path_names_the_level_that_made_two_of_its_levels_one() {
    let written = |start: u32| {
        UniverseConstraintOrigin::Written(WrittenSort {
            extent: Some(Extent {
                anchor: Anchor::of(Anchored::Entry),
                start,
                end: start + 4,
                stamp: 0,
            }),
            form: SortForm::Type,
            local: false,
        })
    };
    let mut solver = UniverseSolver::new(0);
    let [lower, upper, joining, beside] = [1, 2, 3, 4]
        .map(|start| Level::meta(solver.fresh(UniverseRole::Flexible, Some(written(start)))));
    solver
        .add_leq(
            lower.clone().succ().unwrap(),
            upper.clone(),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    let equate = |solver: &mut UniverseSolver, left: &Level, right: &Level| {
        solver
            .add_eq(
                left.clone(),
                right.clone(),
                UniverseConstraintOrigin::Converted,
            )
            .unwrap();
    };

    let mark = solver.mark();
    equate(&mut solver, &joining, &beside);
    equate(&mut solver, &lower, &joining);
    solver.rollback(mark);
    solver.commit(mark);
    solver.check_consistent().unwrap();

    equate(&mut solver, &joining, &beside);
    equate(&mut solver, &lower, &joining);
    equate(&mut solver, &upper, &joining);
    let error = solver.check_consistent().unwrap_err();

    let UniverseError::Inconsistency { path, .. } = &error else {
        panic!("{error:?}");
    };
    for told in [1, 2, 3] {
        assert!(path.contains(&written(told)), "{told}: {path:?}");
    }
    assert!(!path.contains(&written(4)), "{path:?}");
}

#[test]
fn solver_rejects_cycles_hidden_behind_right_hand_maxima() {
    let mut solver = UniverseSolver::new(0);
    let u = solver.fresh(UniverseRole::Generalizable, None);
    let v = solver.fresh(UniverseRole::Generalizable, None);
    solver
        .add_leq(
            Level::meta(u).succ().unwrap(),
            Level::max([Level::meta(u), Level::meta(v)]),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    solver
        .add_leq(
            Level::meta(v),
            Level::meta(u),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    let error = solver.check_consistent().unwrap_err();
    // `u + 1 ≤ max(u, v)` holds alone, at `v` above `u`: the conflict needs `v ≤ u` too.
    assert!(
        matches!(&error, UniverseError::Inconsistency { path, .. } if path.len() == 2),
        "{error:?}"
    );
}

#[test]
fn solver_rejects_inconsistent_constant_bounds_through_atoms() {
    let mut solver = UniverseSolver::new(0);
    let u = solver.fresh(UniverseRole::Generalizable, None);
    solver
        .add_leq(
            Level::constant(3),
            Level::meta(u).succ().unwrap(),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    solver
        .add_leq(
            Level::meta(u).succ().unwrap(),
            Level::constant(2),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    let error = solver.check_consistent().unwrap_err();
    assert!(matches!(error, UniverseError::Inconsistency { .. }));
}

/// A refusal names the constraints its conflict needs and no other: a loop of two beside a bound on the same levels that holds alone, raised from elsewhere, names the loop's two.
#[test]
fn an_inconsistency_names_no_constraint_its_conflict_does_not_need() {
    let mut solver = UniverseSolver::new(0);
    let u = solver.fresh(UniverseRole::Generalizable, None);
    let v = solver.fresh(UniverseRole::Generalizable, None);
    solver
        .add_leq(
            Level::meta(u),
            Level::meta(v),
            UniverseConstraintOrigin::Stated,
        )
        .unwrap();
    solver
        .add_leq(
            Level::meta(u).succ().unwrap(),
            Level::meta(v),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    solver
        .add_leq(
            Level::meta(v),
            Level::meta(u),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();

    let error = solver.check_consistent().unwrap_err();
    assert!(
        matches!(
            &error,
            UniverseError::Inconsistency { path, .. }
                if *path == vec![UniverseConstraintOrigin::Converted; 2]
        ),
        "{error:?}"
    );
}

/// What may be held one is what the store has a model for once it is, which is more than that two levels be equal in some model: `max(s, a)` and `max(s, b)` are equal at `s` above both, and an equation of them holds `a` and `b` one. Pairs are held in turn, so what one holds one is read in the next, where the two levels left apart are then one pair and not two.
#[test]
fn levels_may_be_held_one_where_the_equation_leaves_a_model() {
    let below = |solver: &mut UniverseSolver, lower: &Level, upper: &Level| {
        solver
            .add_leq(
                lower.succ().unwrap(),
                upper.clone(),
                UniverseConstraintOrigin::Converted,
            )
            .unwrap();
    };
    for in_turn in [false, true] {
        for apart in [false, true] {
            let mut solver = UniverseSolver::new(0);
            let [shared, low, high, this, that] =
                [(); 5].map(|()| Level::meta(solver.fresh(UniverseRole::Flexible, None)));
            if apart {
                below(&mut solver, &low, &high);
            }
            let pairs = match in_turn {
                false => vec![(
                    Level::max([shared.clone(), low]),
                    Level::max([shared, high]),
                )],
                true => vec![
                    (this.clone(), that.clone()),
                    (
                        Level::max([shared.clone(), this, low]),
                        Level::max([shared, that, high]),
                    ),
                ],
            };

            let may = solver.may_be_one(&pairs).unwrap();
            assert!(solver.solution_log.is_empty(), "nothing is recorded");
            for (left, right) in pairs {
                solver
                    .add_eq(left, right, UniverseConstraintOrigin::Converted)
                    .unwrap();
            }

            assert_eq!(may, solver.consistent(), "in turn {in_turn}, apart {apart}");
            assert_eq!(may, !apart, "in turn {in_turn}");
        }
    }
}

/// A refusal is worded from the constraint of its conflict raised last, the one the rest refuses.
#[test]
fn an_inconsistency_is_worded_from_the_constraint_its_conflict_raised_last() {
    let mut solver = UniverseSolver::new(0);
    let u = solver.fresh(UniverseRole::Generalizable, None);
    let v = solver.fresh(UniverseRole::Generalizable, None);
    solver
        .add_leq(
            Level::meta(u).succ().unwrap(),
            Level::meta(v),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    solver
        .add_leq(
            Level::meta(v),
            Level::meta(u),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();

    let error = solver.check_consistent().unwrap_err();
    assert!(
        matches!(
            &error,
            UniverseError::Inconsistency { lower, upper, .. }
                if *lower == Level::meta(v) && *upper == Level::meta(u)
        ),
        "{error:?}"
    );
}

#[test]
fn ground_and_reflexive_constraints_discharge_at_insertion() {
    let mut solver = UniverseSolver::new(0);
    solver
        .add_leq(
            Level::zero(),
            Level::constant(1),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    let u = solver.fresh(UniverseRole::Generalizable, None);
    solver
        .add_eq(
            Level::meta(u),
            Level::meta(u),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    assert!(solver.raised().is_empty());

    assert!(matches!(
        solver.add_leq(Level::constant(1), Level::zero(), UniverseConstraintOrigin::Converted),
        Err(UniverseError::Inconsistency { path, .. }) if path.len() == 1
    ));
}

#[test]
fn rollback_restores_constraints_and_solutions() {
    let mut solver = UniverseSolver::new(0);
    let input = solver.fresh(UniverseRole::Generalizable, None);
    let output = solver.fresh(UniverseRole::Flexible, None);
    let mark = solver.mark();
    solver
        .add_leq(
            Level::meta(input),
            Level::meta(output),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    solver.solve_flexible().unwrap();
    assert!(solver.solution(output).is_some());
    solver.rollback(mark);
    assert!(solver.raised().is_empty());
    assert!(solver.solution(output).is_none());
}

/// A row a solution discharges is indexed at none of the levels the solution brings, so a rollback that drops the row leaves nothing naming it: `1 ≤ a` holds at `a = c + 1`, and `c`, which stood before the row was raised, is mentioned by no constraint once the row is gone.
#[test]
fn a_discharged_constraint_leaves_no_occurrence_once_it_is_rolled_back() {
    let mut solver = UniverseSolver::new(0);
    let brought = solver.fresh(UniverseRole::Flexible, None);
    let solved = solver.fresh(UniverseRole::Flexible, None);

    let mark = solver.mark();
    solver
        .add_leq(
            Level::constant(1),
            Level::meta(solved),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();
    solver
        .assign(solved, Level::meta(brought).succ().unwrap())
        .unwrap();
    solver.rollback(mark);
    solver.commit(mark);

    assert!(solver.raised().is_empty());
    assert_eq!(solver.connected_metas([brought]), BTreeSet::from([brought]));
}

/// Every level a two-parameter context can state within three rungs: the constants, each parameter at each offset, and the maxima that mix them: the alphabet the sweep below builds every context of one and two constraints from.
fn small_levels() -> Vec<Level> {
    let param = |index: usize| Level::param(UniverseParam(index));
    let plus = |level: Level, offset: u32| level.checked_add(offset).expect("offset");

    vec![
        Level::constant(0),
        Level::constant(1),
        Level::constant(2),
        param(0),
        plus(param(0), 1),
        plus(param(0), 2),
        param(1),
        plus(param(1), 1),
        plus(param(1), 2),
        Level::max([param(0), param(1)]),
        Level::max([plus(param(0), 1), param(1)]),
        Level::max([param(0), plus(param(1), 1)]),
        Level::max([plus(param(0), 2), param(1)]),
        Level::max([Level::constant(1), param(0)]),
        Level::max([Level::constant(2), plus(param(0), 1)]),
        Level::max([Level::constant(2), param(1)]),
        Level::max([Level::constant(1), param(0), param(1)]),
        Level::max([Level::constant(3), plus(param(0), 1), plus(param(1), 2)]),
    ]
}

/// What `level` denotes when the parameters are assigned `at`: a maximum over its constant and each atom's head plus its offset.
fn level_value(level: &Level, at: &[u64]) -> u64 {
    let mut value = u64::from(level.constant_part());
    for (head, offset) in level.atoms() {
        let base = match head {
            curios_core::LevelHead::Param(param) => at[param.0],
            curios_core::LevelHead::Meta(_) => panic!("the sweep states no metavariable"),
        };
        value = value.max(base + u64::from(offset));
    }

    value
}

/// Whether some assignment of naturals below `bound` satisfies every constraint — the ground truth a context's validity is held to.
fn satisfied_somewhere(constraints: &[UniverseConstraint], params: usize, bound: u64) -> bool {
    let mut at = vec![0u64; params];
    let total = (bound + 1).pow(params as u32);
    for index in 0..total {
        let mut rest = index;
        for slot in at.iter_mut() {
            *slot = rest % (bound + 1);
            rest /= bound + 1;
        }
        if constraints.iter().all(|constraint| {
            level_value(&constraint.lower, &at) <= level_value(&constraint.upper, &at)
        }) {
            return true;
        }
    }

    false
}

/// A context is valid exactly where an assignment of naturals satisfies it.
///
/// `curios-analysis`'s `satisfy::tests::a_set_is_satisfiable_exactly_when_it_has_a_model_in_the_naturals` holds the decision itself over single constraints and pairs. This holds the route a context takes here — its constraints raised as the store raises them, through `add_constraint`, which discharges what holds structurally and refuses what is ground and false, then the decision asked of what the store keeps — over every ordered pair of [`small_levels`] as one constraint and every set of two of those, and adds the case neither reaches: sets of **three** constraints, over the narrower alphabet a loop through a right-hand maximum needs, since a maximum read the other way is a disjunction and the set that separates a conjunctive derivation from the naturals' total order wants a clause to bound each part of one.
///
/// The unsound direction is a context called valid that no assignment satisfies: a walk assumes it, `entails` derives every level relation under it and `check_instance` discharges nothing. Both directions are asserted, and both answers must occur, or the sweep would be testing a constant.
#[test]
fn a_context_is_valid_exactly_where_an_assignment_of_naturals_satisfies_it() {
    const PARAMS: usize = 2;
    const BOUND: u64 = 12;
    let levels = small_levels();
    let constraint = |lower: &Level, upper: &Level| UniverseConstraint {
        lower: lower.clone(),
        upper: upper.clone(),
    };

    let singles = levels
        .iter()
        .flat_map(|lower| levels.iter().map(move |upper| constraint(lower, upper)))
        .collect::<Vec<_>>();

    let mut mistaken: Vec<(bool, Vec<UniverseConstraint>)> = Vec::new();
    let mut answers = [0usize; 2];
    let mut sets = 0usize;

    let mut judge = |constraints: Vec<UniverseConstraint>| {
        let truth = satisfied_somewhere(&constraints, PARAMS, BOUND);
        let context = UniverseContext {
            parameter_count: PARAMS,
            quality_count: 0,
            constraints: constraints.clone(),
        };
        let valid = universe_context_validate(&context).is_ok();

        if valid != truth {
            mistaken.push((valid, constraints));
        }
        answers[usize::from(valid)] += 1;
        sets += 1;
    };

    for one in &singles {
        judge(vec![one.clone()]);
    }
    for first in &singles {
        for second in &singles {
            judge(vec![first.clone(), second.clone()]);
        }
    }

    // Three constraints over the narrower alphabet a loop through a right-hand maximum needs: a maximum is a disjunction read the other way, so the set that separates a conjunctive derivation from the naturals' total order wants a clause to bound each part of one.
    let narrow = [
        Level::constant(0),
        Level::constant(1),
        Level::param(UniverseParam(0)),
        Level::param(UniverseParam(0)).succ().expect("successor"),
        Level::param(UniverseParam(1)),
        Level::max([
            Level::param(UniverseParam(0)),
            Level::param(UniverseParam(1)),
        ]),
        Level::max([
            Level::param(UniverseParam(0)).succ().expect("successor"),
            Level::param(UniverseParam(1)),
        ]),
    ];
    let triples = narrow
        .iter()
        .flat_map(|lower| narrow.iter().map(move |upper| constraint(lower, upper)))
        .collect::<Vec<_>>();
    for first in &triples {
        for second in &triples {
            for third in &triples {
                judge(vec![first.clone(), second.clone(), third.clone()]);
            }
        }
    }

    assert!(
        mistaken.is_empty(),
        "{} of {sets} contexts were judged against the naturals, the first (judged valid: {}) being {:?}",
        mistaken.len(),
        mistaken.first().is_some_and(|(valid, _)| *valid),
        mistaken.first().map(|(_, constraints)| constraints),
    );
    assert!(
        answers.iter().all(|count| *count > 0),
        "every one of {sets} contexts was judged alike, so the sweep compared nothing: {answers:?}",
    );
}
