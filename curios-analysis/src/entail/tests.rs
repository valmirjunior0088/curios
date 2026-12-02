use {
    super::*,
    curios_core::{LevelHead, UniverseParam},
};

fn param(index: usize) -> Level {
    Level::param(UniverseParam(index))
}

fn leq(lower: &Level, upper: &Level) -> UniverseConstraint {
    UniverseConstraint {
        lower: lower.clone(),
        upper: upper.clone(),
    }
}

#[test]
fn a_recorded_constraint_entails_itself() {
    let (u, w) = (param(0), param(1));

    assert!(entails(&[leq(&u, &w)], &u, &w));
    assert!(!entails(&[], &u, &w));
}
#[test]
fn entailment_chains_through_the_hypotheses() {
    let (u, v, w) = (param(0), param(1), param(2));
    let assumed = [leq(&u, &v), leq(&v, &w)];

    assert!(entails(&assumed, &u, &w));
    assert!(!entails(&assumed, &w, &u));
}
#[test]
fn entailment_shifts_offsets_with_the_hypothesis() {
    let (u, v) = (param(0), param(1));
    let raised = u.succ().expect("level has a successor");
    let bound = v.succ().expect("level has a successor");

    assert!(entails(&[leq(&u, &v)], &raised, &bound));
    assert!(!entails(&[leq(&u, &v)], &bound, &raised));
}
#[test]
fn a_left_maximum_needs_every_part_bounded() {
    let (u, v, w) = (param(0), param(1), param(2));
    let joined = Level::max([u.clone(), v.clone()]);

    assert!(entails(&[leq(&u, &w), leq(&v, &w)], &joined, &w));
    assert!(!entails(&[leq(&u, &w)], &joined, &w));
}
/// A hypothesis may be shifted, never *tightened*. `u ≤ v` says nothing about `u + 1 ≤ v`, and reading it as if it did would let an instance claim a bound one level below the one it holds — which is a level gained for free, and the direction the hierarchy exists to forbid.
#[test]
fn a_hypothesis_does_not_gain_an_offset() {
    let (u, v) = (param(0), param(1));
    let raised = u.succ().expect("level has a successor");

    assert!(!entails(&[leq(&u, &v)], &raised, &v));
}

/// A parameter ranges over every natural, so nothing bounds it from below. `3 ≤ u` must fail at `u`'s own offset and hold only once the upper side carries the constant itself.
#[test]
fn a_constant_is_not_bounded_by_a_bare_parameter() {
    let u = param(0);
    let three = Level::constant(3);
    let raised = u.checked_add(3).expect("level admits the offset");

    assert!(!entails(&[], &three, &u));
    assert!(entails(&[], &three, &raised));
}

/// **A hypothesis is what puts a floor under a parameter**, and the rule above is the no-hypothesis case rather than the whole relation.
///
/// A recursive group states exactly this constraint about its own levels: a member calling itself at `Type` — `pick(@Type, …)` for `pick(@A: Type, …)` — needs the group's `u` strictly above zero, and the elaborator records `1 ≤ u` in the scheme it generalizes. Deciding the constant part structurally, *before* the hypotheses are reached, would leave the premise sitting in `assumed` with nothing consulting it, and the certifier would refuse a declaration the elaborator's solver accepts — a two-checker disagreement on a program with nothing adversarial in it.
#[test]
fn a_hypothesis_bounds_a_constant_where_a_bare_parameter_does_not() {
    let u = param(0);
    let one = Level::constant(1);

    assert!(!entails(&[], &one, &u), "a bare parameter bounds nothing");
    assert!(entails(&[leq(&one, &u)], &one, &u));
}

/// The floor travels the same leg the atoms' side travels: `1 ≤ u` and `u ≤ v` bound the constant at `v`.
#[test]
fn a_constant_floor_chains_through_the_hypotheses() {
    let (u, v) = (param(0), param(1));
    let one = Level::constant(1);

    assert!(entails(&[leq(&one, &u), leq(&u, &v)], &one, &v));
    assert!(!entails(&[leq(&one, &u)], &one, &v));
}

/// A premise is read at its own floor, so one carrying atoms bounds a constant: `u + 1 ≤ v` says `v` is at least one, `u` being a natural whose offset is carried whatever it is assigned. The premise's *constant* is zero there, and reading that instead of its floor would be an incompleteness.
#[test]
fn a_premise_carrying_atoms_bounds_a_constant_at_its_floor() {
    let (u, v) = (param(0), param(1));
    let one = Level::constant(1);
    let two = Level::constant(2);
    let raised = u.checked_add(1).expect("level admits the offset");

    assert!(entails(&[leq(&raised, &v)], &one, &v));
    // And no further than the floor reaches: `u + 1` carries one, not two.
    assert!(!entails(&[leq(&raised, &v)], &two, &v));
}

/// Every level over two parameters with constants and offsets below three — enough to reach every clause either predicate has.
fn levels() -> Vec<Level> {
    let mut levels = Vec::new();
    for constant in 0..3u32 {
        for first in [None, Some(0), Some(1), Some(2)] {
            for second in [None, Some(0), Some(1), Some(2)] {
                let mut parts = vec![Level::constant(constant)];
                for (index, offset) in [(0usize, first), (1usize, second)] {
                    if let Some(offset) = offset {
                        parts.push(
                            param(index)
                                .checked_add(offset)
                                .expect("the offset is small"),
                        );
                    }
                }
                levels.push(Level::max(parts));
            }
        }
    }
    levels
}

/// `Certifier::level_leq` is `structurally_leq(..) || entails(..)`, and the fast path runs first on every goal — so where the two diverge, the answer is decided by which one is asked. Only one divergence can admit: the structural test accepting a goal the oracle refuses.
///
/// It cannot happen, and the reason is structural rather than empirical: the oracle's model starts from exactly the facts `structurally_leq` reads — `upper`'s atoms at their offsets, and its floor under the constant — and asks the goal of that model before firing any hypothesis, and firing only raises it. So the oracle contains the fast path whatever the hypotheses are, and the disjunction is `entails`. This sweeps the claim over every pair of levels above, under four hypothesis sets including a cyclic one and one that gains an offset.
///
/// The second assertion is what keeps this from being vacuous: the two predicates really do differ, so the containment is a fact about the pair rather than about them being the same function. That is the same guard `a_binder_forced_twice_survives_only_when_its_forcings_convert` needs for the same reason — a differential over two predicates that never disagree establishes nothing.
#[test]
fn the_structural_fast_path_never_outruns_the_oracle() {
    let (u, v) = (param(0), param(1));
    let raised = u.checked_add(1).expect("the offset is small");
    let hypotheses = [
        Vec::new(),
        vec![leq(&u, &v)],
        vec![leq(&u, &v), leq(&v, &u)],
        vec![leq(&raised, &v)],
    ];

    let mut oracle_reaches_further = 0usize;
    for assumed in &hypotheses {
        for lower in levels() {
            for upper in levels() {
                let fast = lower.structurally_leq(&upper);
                let oracle = entails(assumed, &lower, &upper);

                assert!(
                    !fast || oracle,
                    "the fast path accepted {lower:?} <= {upper:?} where the oracle refused it",
                );
                if oracle && !fast {
                    oracle_reaches_further += 1;
                }
            }
        }
    }

    assert!(
        oracle_reaches_further > 0,
        "the two predicates never disagreed, so the containment above establishes nothing",
    );
}

/// The least model below a level answers every relation into it at once: how far a level stands below the top is the widest step `entails` grants, over every pair of levels above and the hypothesis sets the fast path is swept under. The elaborator's weak join reads a held level's relations so; an `admits` off by one, or a model kept short of its least, reads a gap otherwise than the oracle answers it.
#[test]
fn the_model_below_a_level_reads_each_gap_as_entailment_answers_it() {
    let (u, v) = (param(0), param(1));
    let raised = u.checked_add(1).expect("the offset is small");
    let hypotheses = [
        Vec::new(),
        vec![leq(&u, &v)],
        vec![leq(&u, &v), leq(&v, &u)],
        vec![leq(&raised, &v)],
    ];

    for assumed in &hypotheses {
        for upper in levels() {
            let model = LevelModel::below(&upper, assumed).expect("the hypotheses hold no loop");
            for lower in levels() {
                let gap = model.admits(&lower);
                for step in 0..=3 {
                    let stepped = lower.checked_add(step).expect("the offset is small");
                    assert_eq!(
                        gap.is_some_and(|gap| gap >= u64::from(step)),
                        entails(assumed, &stepped, &upper),
                        "{lower:?} + {step} <= {upper:?} under {assumed:?}",
                    );
                }
            }
        }
    }
}

#[test]
fn cyclic_hypotheses_terminate_and_refuse_the_unrelated() {
    let (u, v, w) = (param(0), param(1), param(2));
    let assumed = [leq(&u, &v), leq(&v, &u)];

    assert!(entails(&assumed, &u, &v));
    assert!(!entails(&assumed, &u, &w));
}

/// A set holding a loop — `u + 1 ≤ v` and `v ≤ u` say `u + 1 ≤ u` — raises its values without end, and a least model does not exist to reach. The walk refuses such a context before assuming it; asked anyway, the oracle stops at the bound past which a value can only be climbing, and refuses.
#[test]
fn a_looping_hypothesis_set_is_refused_rather_than_chased() {
    let (u, v) = (param(0), param(1));
    let raised = u.succ().expect("level has a successor");
    let far = u.checked_add(8).expect("level admits the offset");

    assert!(!entails(&[leq(&raised, &v), leq(&v, &u)], &far, &u));
    assert!(LevelModel::below(&u, &[leq(&raised, &v), leq(&v, &u)]).is_none());
}

/// The maximum of the parameters at `indices`, or zero when there are none.
fn over(indices: &[usize]) -> Level {
    Level::max(indices.iter().map(|&index| param(index)))
}

/// The hypotheses `/std/Try`'s lift between two `Try`s is checked under, as the certifier's profile recorded them: 27 constraints over 29 parameters, among them two equalities spelled as opposing pairs and six parameters pinned to zero.
fn try_lift_hypotheses() -> Vec<UniverseConstraint> {
    let equal_left: &[usize] = &[0, 20, 21, 22, 23, 28];
    let equal_right: &[usize] = &[1, 20, 24, 25, 26, 28];
    let mut assumed = vec![
        leq(
            &over(&[
                0, 1, 6, 7, 8, 11, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 28,
            ]),
            &over(&[1, 6, 7, 8, 11, 17, 18, 19, 20, 24, 25, 26, 28]),
        ),
        leq(
            &over(&[0, 1, 20, 21, 22, 23, 24, 25, 26]),
            &over(&[0, 20, 21, 22, 23]),
        ),
        leq(
            &over(&[0, 1, 20, 21, 22, 23, 24, 25, 26]),
            &over(&[1, 20, 24, 25, 26]),
        ),
        leq(
            &over(&[0, 1, 20, 21, 22, 23, 24, 25, 26, 28]),
            &over(equal_left),
        ),
    ];
    for bound in [3, 4, 5, 11] {
        assumed.push(leq(&over(equal_left), &param(bound)));
    }
    for bound in [6, 7, 8] {
        assumed.push(leq(&over(equal_right), &param(bound)));
    }
    assumed.push(leq(&param(2), &param(9)));
    for bounded in [3, 4, 5] {
        assumed.push(leq(&param(bounded), &over(equal_left)));
    }
    for bounded in [6, 7, 8] {
        assumed.push(leq(&param(bounded), &over(equal_right)));
    }
    assumed.push(leq(&param(9), &param(12)));
    assumed.push(leq(&param(10), &param(16)));
    for pinned in 21..=26 {
        assumed.push(leq(&param(pinned), &Level::zero()));
    }
    assumed.push(leq(&param(27), &param(10)));

    assumed
}

/// The four questions a backward search spends seconds on for this witness, each a bound one hypothesis states verbatim: forward, that hypothesis fires in the first pass. The model is driven here pass by pass, and the work is the figure held, because a regression to a search would show as work long before it showed as a wrong answer.
#[test]
fn the_try_lift_s_questions_are_answered_in_one_pass() {
    let assumed = try_lift_hypotheses();
    assert_eq!(assumed.len(), 27);

    for (lower, upper) in [
        (&[1, 20, 24, 25, 26, 28][..], 8),
        (&[1, 20, 24, 25, 26, 28][..], 7),
        (&[1, 20, 24, 25, 26, 28][..], 6),
        (&[0, 20, 21, 22, 23, 28][..], 11),
    ] {
        let (lower, upper) = (over(lower), param(upper));
        let mut model = LevelModel::of(&upper);
        assert!(
            !model.bounds(&lower),
            "{lower:?} <= {upper:?} is not structural"
        );

        model.pass(assumed.iter());
        assert!(
            model.bounds(&lower),
            "{lower:?} <= {upper:?} after one pass"
        );
        assert!(entails(&assumed, &lower, &upper));
    }
}

/// `level` under `assignment`, with every parameter the assignment does not name at zero.
fn value(level: &Level, assignment: &[u32]) -> u32 {
    level
        .atoms()
        .map(|(head, offset)| match head {
            LevelHead::Param(param) => assignment.get(param.0).copied().unwrap_or(0) + offset,
            LevelHead::Meta(_) => unreachable!("the sweep writes parameters only"),
        })
        .chain([level.constant_part()])
        .max()
        .unwrap_or(0)
}

/// Soundness against the naturals themselves, by brute force: every goal the oracle accepts holds under every assignment of the parameters to `0..=3` that satisfies the hypotheses. A finite range cannot prove a goal, but one assignment refutes it, so an unsound rule has nowhere to hide among small levels — and the sets reach every rule the oracle has: a chain, a cycle, a gained offset, a constant floor, a premise carrying atoms, a pinned parameter, a maximum on each side, and a loop.
///
/// The count at the end keeps it from being vacuous: the oracle must accept goals the fast path does not, or the sweep would be testing the fast path.
#[test]
fn every_goal_the_oracle_accepts_holds_in_every_small_instance() {
    let (u, v) = (param(0), param(1));
    let one = Level::constant(1);
    let two = Level::constant(2);
    let raised = u.succ().expect("level has a successor");
    let raised_v = v.succ().expect("level has a successor");
    let hypotheses = [
        Vec::new(),
        vec![leq(&u, &v)],
        vec![leq(&u, &v), leq(&v, &u)],
        vec![leq(&raised, &v)],
        vec![leq(&one, &u)],
        vec![leq(&one, &u), leq(&u, &v)],
        vec![leq(&v, &Level::zero())],
        vec![leq(&Level::max([u.clone(), one.clone()]), &v)],
        vec![leq(&u, &Level::max([v.clone(), one.clone()]))],
        vec![leq(&raised, &v), leq(&v, &u)],
        vec![leq(&two, &Level::max([u.clone(), v.clone()]))],
        vec![
            leq(&raised, &raised_v),
            leq(&v, &Level::max([u.clone(), two.clone()])),
        ],
        vec![leq(&Level::max([u.clone(), v.clone()]), &one)],
    ];

    let mut beyond_the_fast_path = 0usize;
    for assumed in &hypotheses {
        for lower in levels() {
            for upper in levels() {
                if !entails(assumed, &lower, &upper) {
                    continue;
                }
                if !lower.structurally_leq(&upper) {
                    beyond_the_fast_path += 1;
                }
                for first in 0..=3 {
                    for second in 0..=3 {
                        let assignment = [first, second];
                        let holds = assumed.iter().all(|constraint| {
                            value(&constraint.lower, &assignment)
                                <= value(&constraint.upper, &assignment)
                        });
                        assert!(
                            !holds || value(&lower, &assignment) <= value(&upper, &assignment),
                            "{lower:?} <= {upper:?} was entailed under {assumed:?}, and fails at {assignment:?}",
                        );
                    }
                }
            }
        }
    }

    assert!(
        beyond_the_fast_path > 0,
        "the oracle never reached past the fast path, so this swept the fast path alone",
    );
}

/// A hypothesis is read with the offset every part of both its sides shares cancelled: `v + 2 ≤ u + 2` is `v ≤ u` over the naturals, so it gives `v + 1 ≤ u + 1` and `v ≤ u`, which a clause shifted up and never down would not; a constant a side rests on is a part, `2 ≤ u + 2` saying nothing of `u`; and the other direction is refused as it was. Mutation-checked: with a constraint fired as it is written, neither bound below the stated one follows.
#[test]
fn a_hypothesis_is_read_with_the_offset_its_sides_share_cancelled() {
    let (u, v) = (param(0), param(1));
    let up = |level: &Level, by: u32| level.checked_add(by).expect("a level this small is raised");
    let stated = [leq(&up(&v, 2), &up(&u, 2))];

    assert!(entails(&stated, &up(&v, 1), &up(&u, 1)));
    assert!(entails(&stated, &v, &u));
    assert!(!entails(&stated, &u, &v));
    assert!(!entails(&stated, &up(&v, 1), &u));
    assert!(!entails(
        &[leq(&Level::constant(2), &up(&u, 2))],
        &Level::constant(1),
        &u
    ));
}

/// What is cancelled is what every part shares, and no more: `v + 2 ≤ u + 1` comes down by one to `v + 1 ≤ u`, which gives `v ≤ u` and not `v + 2 ≤ u`; a side resting on its constant shares that constant at most, `max(3, v + 2) ≤ u + 2` coming down by two to `max(1, v) ≤ u`; and where one part could come down and another stands at nought nothing is cancelled, so `max(v + 1, w) ≤ u + 1` gives its own shifts and not `v ≤ u`, which the entailment does not see.
#[test]
fn a_hypothesis_comes_down_by_what_every_part_of_it_shares() {
    let (u, v, w) = (param(0), param(1), param(2));
    let up = |level: &Level, by: u32| level.checked_add(by).expect("a level this small is raised");

    let uneven = [leq(&up(&v, 2), &up(&u, 1))];
    assert!(entails(&uneven, &up(&v, 1), &u));
    assert!(entails(&uneven, &v, &u));
    assert!(!entails(&uneven, &up(&v, 2), &u));

    let resting = [leq(
        &Level::max([Level::constant(3), up(&v, 2)]),
        &up(&u, 2),
    )];
    assert!(entails(
        &resting,
        &Level::max([Level::constant(1), v.clone()]),
        &u
    ));
    assert!(!entails(&resting, &Level::constant(2), &u));

    let apart = [leq(&Level::max([up(&v, 1), w.clone()]), &up(&u, 1))];
    assert!(entails(&apart, &up(&v, 2), &up(&u, 2)));
    assert!(entails(&apart, &w, &up(&u, 1)));
    assert!(!entails(&apart, &v, &u));
}
