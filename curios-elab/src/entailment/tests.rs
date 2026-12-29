//! The search, over forms built directly: what it refutes and with which multipliers, what it satisfies and with which assignment, the bound that assignment breaks over the integers, what exhausts it, and that it answers alike every time; where it opens a case split and what that costs; and the rationals its assignments are written in. Then what a bound's report says of a proof the procedure wrote that its check refused, handed to the check directly.

use {
    super::*,
    crate::{ArgumentSlot, Atom, Callee, Integral},
    curios_common::{DEFECT_LINE, Plicity},
    curios_core::Intrinsic,
    curios_num::{Integer, Natural},
    curios_surface::SYNTAX,
    std::slice,
};

/// `Σ coefficient · atom + constant <= 0` over atoms `0..`.
fn form(terms: &[(i64, usize)], constant: i64) -> LinearForm {
    LinearForm {
        constant: Integer::from(constant),
        terms: terms
            .iter()
            .map(|&(coefficient, atom)| {
                (
                    Integer::from(coefficient),
                    Monomial::of(vec![Atom::new(atom, Integral::Integer)]),
                )
            })
            .collect(),
    }
}

/// A case that adds `forms` and stands over no split of its own.
fn branch(forms: Vec<LinearForm>) -> Branch {
    Branch {
        forms,
        splits: Vec::new(),
    }
}

fn search(forms: &[LinearForm]) -> Search {
    let mut budget = DERIVED_ROWS;
    refute(forms, &mut budget)
}

fn multipliers(values: &[u32]) -> Vec<Natural> {
    values.iter().map(|&value| Natural::from(value)).collect()
}

/// Whether the combination of `forms` by `multipliers` has no monomial left and a positive constant.
fn is_false_constant(forms: &[LinearForm], multipliers: &[Natural]) -> bool {
    let mut constant = Integer::from(0);
    let mut terms: Vec<(Monomial, Integer)> = Vec::new();
    for (form, multiplier) in forms.iter().zip(multipliers) {
        let multiplier = Integer::from(multiplier.clone());
        constant = constant + form.constant.clone() * multiplier.clone();
        for (coefficient, monomial) in &form.terms {
            let scaled = coefficient.clone() * multiplier.clone();
            match terms.iter_mut().find(|(known, _)| known == monomial) {
                Some((_, sum)) => *sum = sum.clone() + scaled,
                None => terms.push((monomial.clone(), scaled)),
            }
        }
    }
    terms.iter().all(|(_, coefficient)| coefficient.is_zero()) && constant > Integer::from(0)
}

#[test]
fn a_chain_of_bounds_against_its_negation_is_refuted_by_each_once() {
    // x <= y, y <= z, and z + 1 <= x.
    let forms = [
        form(&[(1, 0), (-1, 1)], 0),
        form(&[(1, 1), (-1, 2)], 0),
        form(&[(1, 2), (-1, 0)], 1),
    ];
    match search(&forms) {
        Search::Refuted(found) => assert_eq!(found, multipliers(&[1, 1, 1])),
        _ => panic!("the chain is contradictory"),
    }
}

#[test]
fn a_fact_scaled_by_a_literal_enters_the_certificate_with_that_multiplier() {
    // a <= 15, b <= 15, and the negated goal 256 <= 16a + b.
    let forms = [
        form(&[(1, 0)], -15),
        form(&[(1, 1)], -15),
        form(&[(-16, 0), (-1, 1)], 256),
    ];
    match search(&forms) {
        Search::Refuted(found) => assert_eq!(found, multipliers(&[16, 1, 1])),
        _ => panic!("two hex digits stay under a byte"),
    }
}

/// A refutation says of every form it was handed how many times it takes it: here none of the bound on the other unknown, and none of the weaker of two bounds on one side.
#[test]
fn a_form_a_refutation_takes_nothing_of_has_the_multiplier_nought() {
    // x <= 0, y <= 5, 1 <= x, and x <= 3.
    let forms = [
        form(&[(1, 0)], 0),
        form(&[(1, 1)], -5),
        form(&[(-1, 0)], 1),
        form(&[(1, 0)], -3),
    ];
    match search(&forms) {
        Search::Refuted(found) => assert_eq!(found, multipliers(&[1, 0, 1, 0])),
        _ => panic!("no number is at most nought and at least one"),
    }
}

#[test]
fn every_multiplier_of_a_certificate_is_needed() {
    // The byte certificate, each multiplier lowered by one in turn: the combination is no longer a false constant. The grid checks that both checkers refuse the proof a corrupted certificate stands for.
    let forms = [
        form(&[(1, 0)], -15),
        form(&[(1, 1)], -15),
        form(&[(-16, 0), (-1, 1)], 256),
    ];
    let Search::Refuted(found) = search(&forms) else {
        panic!("refuted");
    };
    assert!(is_false_constant(&forms, &found));
    for index in 0..found.len() {
        let mut corrupted = found.clone();
        corrupted[index] = corrupted[index].clone() - Natural::from(1u32);
        assert!(
            !is_false_constant(&forms, &corrupted),
            "multiplier {index} lowered still refutes"
        );
    }
}

#[test]
fn a_consistent_system_is_satisfied_by_an_assignment_that_holds_every_row() {
    // 1 <= x and x <= y.
    let forms = [form(&[(-1, 0)], 1), form(&[(1, 0), (-1, 1)], 0)];
    let Search::Satisfied(assignment) = search(&forms) else {
        panic!("the system has solutions");
    };
    for form in &forms {
        assert!(
            keeps(&assignment.values, form),
            "the assignment satisfies every row"
        );
    }
}

/// An unknown no row is left to bound is named among the values, at the zero the others were found at.
#[test]
fn an_unknown_nothing_bounds_is_given_its_value_among_the_others() {
    // 4 <= x + y, whose elimination of either leaves no row to bound the other.
    let forms = [form(&[(-1, 0), (-1, 1)], 4)];
    let Search::Satisfied(assignment) = search(&forms) else {
        panic!("the system has solutions");
    };
    assert_eq!(assignment.values.len(), 2, "{:?}", assignment.values);
    assert!(keeps(&assignment.values, &forms[0]));
}

/// The bound over the integers a search of `forms` hands back beside the values that break it.
fn rounded(forms: &[LinearForm]) -> Option<LinearForm> {
    let Search::Satisfied(assignment) = search(forms) else {
        panic!("the rationals satisfy it");
    };
    assignment.rounded
}

#[test]
fn a_search_hands_back_the_bound_its_values_break_over_the_integers() {
    // 2x <= 3 and 3 <= 2x: x = 3/2 over the rationals, which `x <= 1` refuses.
    let forms = [form(&[(2, 0)], -3), form(&[(-2, 0)], 3)];
    assert_eq!(rounded(&forms), Some(form(&[(1, 0)], -1)));
    // x + y <= 3, 3 <= x + y and x = y: no row as stated shares a factor, and the sums that eliminate an unknown do.
    let summed = [
        form(&[(1, 0), (1, 1)], -3),
        form(&[(-1, 0), (-1, 1)], 3),
        form(&[(1, 0), (-1, 1)], 0),
        form(&[(-1, 0), (1, 1)], 0),
    ];
    let bound = rounded(&summed).expect("the values are halves");
    assert_eq!(bound.terms.len(), 1);
    assert_eq!(bound.constant.magnitude(), Natural::from(1u32));
    // 5 <= 2x: x = 3 is past the half already, so nothing is broken and nothing is handed back.
    assert_eq!(rounded(&[form(&[(-2, 0)], 5)]), None);
}

#[test]
fn a_split_on_a_bound_handed_back_refutes_what_only_the_integers_do() {
    let forms = [form(&[(2, 0)], -3), form(&[(-2, 0)], 3)];
    let bound = rounded(&forms).expect("the values are halves");
    // The bound, and its failure: `x <= 1`, and `2 <= x`.
    let arms = Arms {
        holds: branch(vec![bound]),
        fails: branch(vec![form(&[(-1, 0)], 2)]),
    };
    let mut budget = DERIVED_ROWS;
    let Plan::Certified(certificate) = plan(&forms, &[], &[], &[arms], &mut budget) else {
        panic!("each case is refuted");
    };
    let leaf = |values: &[u32]| Box::new(Certificate::Leaf(multipliers(values)));
    assert_eq!(
        certificate,
        Certificate::Split {
            holds: leaf(&[0, 1, 2]),
            fails: leaf(&[1, 0, 2]),
        }
    );
}

#[test]
fn exhausting_the_cap_selects_nothing() {
    // `±x ± i·y <= 0` for `i` in `1..=35`: seventy rows bound each unknown above and seventy below, no two alike, so eliminating either first derives 4 900 rows — past the cap, on a system `x = y = 0` satisfies. An unknown bounded on one side only is dropped for free, and two rows with one left side are merged, so neither shape would exhaust anything.
    let mut forms = Vec::new();
    for i in 1..=35 {
        for (x, y) in [(1, i), (-1, i), (1, -i), (-1, -i)] {
            forms.push(form(&[(x, 0), (y, 1)], 0));
        }
    }
    assert!(matches!(search(&forms), Search::Exhausted));
}

#[test]
fn the_same_rows_give_the_same_certificate_every_time() {
    let forms = [
        form(&[(1, 0), (-1, 1)], 0),
        form(&[(1, 1), (-1, 2)], 0),
        form(&[(2, 2), (-2, 0)], 1),
    ];
    let Search::Refuted(first) = search(&forms) else {
        panic!("contradictory");
    };
    for _ in 0..8 {
        let Search::Refuted(again) = search(&forms) else {
            panic!("contradictory");
        };
        assert_eq!(again, first);
    }
}

/// `b + (a - b) <= a` from `b <= a`, over `a`, `b` and the truncated difference `t`: the facts, the negated goal `a + 1 <= b + t`, and the cases `a - b` defines — `b <= a` with `b + t = a`, and `a < b` with `t <= 0`.
fn truncated() -> (Vec<LinearForm>, LinearForm, Vec<Arms>) {
    let facts = vec![form(&[(-1, 0), (1, 1)], 0)];
    let negated = form(&[(1, 0), (-1, 1), (-1, 2)], 1);
    let arms = Arms {
        holds: branch(vec![
            form(&[(-1, 0), (1, 1)], 0),
            form(&[(-1, 0), (1, 1), (1, 2)], 0),
            form(&[(1, 0), (-1, 1), (-1, 2)], 0),
        ]),
        fails: branch(vec![form(&[(1, 0), (-1, 1)], 1), form(&[(1, 2)], 0)]),
    };
    (facts, negated, vec![arms])
}

#[test]
fn a_split_is_opened_only_where_the_search_without_it_found_an_assignment() {
    let (facts, negated, splits) = truncated();
    let mut budget = DERIVED_ROWS;
    assert!(matches!(
        plan(&facts, slice::from_ref(&negated), &[], &[], &mut budget),
        Plan::Satisfied(_)
    ));

    let mut budget = DERIVED_ROWS;
    let Plan::Certified(Certificate::Split { holds, fails }) =
        plan(&facts, slice::from_ref(&negated), &[], &splits, &mut budget)
    else {
        panic!("each case refutes the negated goal");
    };
    for (certificate, arm) in [
        (holds, &splits[0].holds.forms),
        (fails, &splits[0].fails.forms),
    ] {
        let Certificate::Leaf(multipliers) = *certificate else {
            panic!("one split is enough");
        };
        let forms = facts
            .iter()
            .chain(arm)
            .chain([&negated])
            .cloned()
            .collect::<Vec<_>>();
        assert!(is_false_constant(&forms, &multipliers));
    }

    // Facts that refute the negated goal without a case open none.
    let refuting = vec![facts[0].clone(), form(&[(1, 0), (-1, 1)], 1)];
    let mut budget = DERIVED_ROWS;
    assert!(matches!(
        plan(
            &refuting,
            slice::from_ref(&negated),
            &[],
            &splits,
            &mut budget
        ),
        Plan::Certified(Certificate::Leaf(_))
    ));
}

/// A case's own split is opened in that case alone, ahead of the splits after the case's, and a case that adds nothing but one is not searched before it is: `x` is one of three values and `x <= 0`, a search a value beside the first.
#[test]
fn a_cases_own_split_is_opened_in_that_case_alone() {
    let is = |value: i64| vec![form(&[(1, 0)], -value), form(&[(-1, 0)], value)];
    let one_of = |values: [i64; 3]| Arms {
        holds: branch(is(values[0])),
        fails: Branch {
            forms: Vec::new(),
            splits: vec![Arms {
                holds: branch(is(values[1])),
                fails: branch(is(values[2])),
            }],
        },
    };
    let least = [form(&[(1, 0)], 0)];
    let mut budget = DERIVED_ROWS;
    let Plan::Certified(Certificate::Split { holds, fails }) =
        plan(&least, &[], &[], &[one_of([3, 5, 7])], &mut budget)
    else {
        panic!("no value of the three is at most nought");
    };
    assert!(matches!(*holds, Certificate::Leaf(_)));
    let Certificate::Split { holds, fails } = *fails else {
        panic!("the second split stands where the first fails");
    };
    assert!(matches!(
        (*holds, *fails),
        (Certificate::Leaf(_), Certificate::Leaf(_))
    ));

    let mut budget = DERIVED_ROWS;
    assert!(matches!(
        plan(&least, &[], &[], &[one_of([3, 5, 0])], &mut budget),
        Plan::Satisfied(_)
    ));
}

/// A split the refutation takes nothing of is left unopened, and costs the one search that found it so: its other case is not searched, and what stands after it is written over the forms without it.
#[test]
fn a_split_that_refutes_nothing_is_left_unopened() {
    let (facts, negated, mut splits) = truncated();
    let spent = |splits: &[Arms]| {
        let mut budget = DERIVED_ROWS;
        let Plan::Certified(certificate) =
            plan(&facts, slice::from_ref(&negated), &[], splits, &mut budget)
        else {
            panic!("each case refutes the negated goal");
        };
        (certificate, DERIVED_ROWS - budget)
    };
    let (alone, _) = spent(&splits);

    // An order of two unknowns nothing else names, ahead of the split that refutes.
    let idle = |at: usize| Arms {
        holds: branch(vec![form(&[(1, at), (-1, at + 1)], 1)]),
        fails: branch(vec![form(&[(-1, at), (1, at + 1)], 0)]),
    };
    splits.insert(0, idle(3));
    let (beside_one, once) = spent(&splits);
    assert_eq!(beside_one, Certificate::Unopened(Box::new(alone)));

    // Twelve would be 4 096 cases, were each opened in both of its own.
    for at in 0..11 {
        splits.insert(0, idle(5 + 2 * at));
    }
    let (_, twelve) = spent(&splits);
    assert!(twelve <= 12 * once, "{twelve} rows beside {once}");
}

#[test]
fn what_every_case_states_is_asked_after_the_forms_alone_and_before_a_case() {
    let (facts, negated, splits) = truncated();
    // `t <= a`, which both cases of `a - b` state.
    let common = vec![form(&[(-1, 0), (1, 2)], 0)];

    // A goal that turns on no case, `t <= a + 1`, negated `a + 2 <= t`: one combination, with what every case states and no case opened.
    let loose = form(&[(1, 0), (-1, 2)], 2);
    let mut budget = DERIVED_ROWS;
    let Plan::Certified(Certificate::Common(multipliers)) = plan(
        &facts,
        slice::from_ref(&loose),
        &common,
        &splits,
        &mut budget,
    ) else {
        panic!("what both cases state refutes the negated goal");
    };
    let forms = facts
        .iter()
        .chain(&common)
        .chain([&loose])
        .cloned()
        .collect::<Vec<_>>();
    assert!(is_false_constant(&forms, &multipliers));

    // A goal that turns on the case is refuted case by case, by the combinations that refute it where nothing is stated of both.
    let certified = |common: &[LinearForm]| {
        let mut budget = DERIVED_ROWS;
        match plan(
            &facts,
            slice::from_ref(&negated),
            common,
            &splits,
            &mut budget,
        ) {
            Plan::Certified(certificate) => certificate,
            _ => panic!("each case refutes the negated goal"),
        }
    };
    assert!(matches!(certified(&common), Certificate::Split { .. }));
    assert_eq!(certified(&common), certified(&[]));

    // And one the forms alone refute is refuted by them.
    let refuting = vec![facts[0].clone(), form(&[(1, 0), (-1, 1)], 1)];
    let mut budget = DERIVED_ROWS;
    assert!(matches!(
        plan(
            &refuting,
            slice::from_ref(&negated),
            &common,
            &splits,
            &mut budget
        ),
        Plan::Certified(Certificate::Leaf(_))
    ));
}

#[test]
fn a_budget_runs_across_every_case() {
    let (facts, negated, splits) = truncated();
    let spent = |extra: &[LinearForm]| {
        let forms = facts
            .iter()
            .chain(extra)
            .chain([&negated])
            .cloned()
            .collect::<Vec<_>>();
        let mut budget = DERIVED_ROWS;
        refute(&forms, &mut budget);
        DERIVED_ROWS - budget
    };
    let each = spent(&[]) + spent(&splits[0].holds.forms) + spent(&splits[0].fails.forms);
    assert!(each > 0, "every case derives rows");

    let mut budget = DERIVED_ROWS;
    plan(&facts, slice::from_ref(&negated), &[], &splits, &mut budget);
    assert_eq!(DERIVED_ROWS - budget, each);
}

#[test]
fn a_rational_is_kept_in_lowest_terms_with_a_positive_denominator() {
    assert_eq!(Rational::of(6, -4), Rational::of(-3, 2));
    assert_eq!(Rational::of(6, -4).to_string(), "-3/2");
    assert_eq!(Rational::of(4, 2).to_string(), "2");
}

#[test]
fn a_rational_rounds_toward_the_side_asked() {
    assert_eq!(Rational::of(-3, 2).floor(), Integer::from(-2));
    assert_eq!(Rational::of(-3, 2).ceil(), Integer::from(-1));
    assert_eq!(Rational::of(3, 2).floor(), Integer::from(1));
    assert_eq!(Rational::of(3, 2).ceil(), Integer::from(2));
}

#[test]
fn the_value_chosen_is_zero_where_it_fits_and_the_nearest_integer_where_one_does() {
    let (minus_one, one) = (Rational::of(-1, 1), Rational::of(1, 1));
    assert_eq!(
        Rational::choose(Some(minus_one), Some(one)),
        Rational::default()
    );
    assert_eq!(
        Rational::choose(Some(Rational::of(3, 2)), None),
        Rational::of(2, 1)
    );
    assert_eq!(
        Rational::choose(None, Some(Rational::of(-3, 2))),
        Rational::of(-2, 1)
    );
    let tight = Rational::of(3, 2);
    assert_eq!(
        Rational::choose(Some(tight.clone()), Some(tight)),
        Rational::of(3, 2)
    );
}

/// A slot of a function no name reaches, itself unnamed.
fn unnamed_slot() -> ArgumentSlot {
    ArgumentSlot {
        callee: Callee::Anonymous,
        binder: None,
        mark: Plicity::Implicit,
    }
}

/// A proof the procedure wrote that its check refuses is the compiler's fault, and the bound's report says what the check said beneath it: written where the check stood, in Curios/Core proper. Here the proof is a type where the bound wants a number.
#[test]
fn a_written_proof_its_check_refuses_is_reported_with_what_the_check_said() {
    let mut context = Context::with_default_budget(SYNTAX);
    let bound = Term::intrinsic(Intrinsic::NatType);
    let Ok(Err(checked)) = check(&mut context, &embed(&Term::type_ground()), &bound) else {
        panic!("a type checks as no number");
    };
    let report = Error::undischarged_bound(
        unnamed_slot(),
        bound,
        None,
        false,
        false,
        Some(Refusal::rejected(checked)),
    );

    assert_eq!(
        report.faithful(&SYNTAX).to_string(),
        format!(
            "undischarged bound\n  the bound of the function called here was not discharged\n  nothing discharged `Nat`\n  a proof was found and did not check\n  type mismatch\n    inferred: `Type.{{1}}`\n    expected: `Nat`\n  {DEFECT_LINE}\n  supply it explicitly at the call site"
        )
    );
}

/// A proof the search goes on without, one that carries another, is the procedure's mistake as well where its check refuses it: the refusal the search ends in says so beside what it concluded, and so does that of the search it was made inside of. One that proves its bound all the same leaves nothing said.
#[test]
fn a_proof_the_search_goes_on_without_is_told_where_nothing_else_proves_the_bound() {
    let mut context = Context::with_default_budget(SYNTAX);
    let bound = Term::intrinsic(Intrinsic::NatType);
    let mut searched = |outcome: Entailed| {
        let around = context.set_noted(Noted::default());
        let proof = submit(&mut context, &embed(&Term::type_ground()), &bound);
        assert!(matches!(proof, Ok(None)), "a type checks as no number");
        let mut entailed = Ok(outcome);
        leave_noted(&context, around, &mut entailed);

        (entailed, context.set_noted(Noted::default()).unchecked)
    };

    let (refused, outside) = searched(Entailed::Refused(Box::default()));
    assert!(outside.is_some());
    let Ok(Entailed::Refused(refusal)) = refused else {
        panic!("a search that was refused is refused");
    };
    let report = Error::undischarged_bound(
        unnamed_slot(),
        bound.clone(),
        None,
        false,
        false,
        Some(*refusal),
    )
    .faithful(&SYNTAX)
    .to_string();
    assert!(
        report.contains("a proof was found and did not check") && report.contains(DEFECT_LINE),
        "{report}"
    );

    let (_, outside) = searched(Entailed::Proved(bound.clone()));
    assert!(outside.is_none());
}

/// A fact that states a bound outright and whose proof its check refuses is the procedure's mistake, answered with what the check said as a certificate's is, and no later fact is asked in its place: a defect to report, where no two arms say something of a call of the function being defined. Here the fact states `Nat` and its proof is a type.
#[test]
fn a_fact_that_states_a_bound_and_does_not_check_is_answered_rejected() {
    let mut context = Context::with_default_budget(SYNTAX);
    let bound = Term::intrinsic(Intrinsic::NatType);
    let statement = Statement {
        stated: bound.clone(),
        proof: embed(&Term::type_ground()),
        origin: Origin::Natural,
    };
    let about = truth_value_of(&mut context, &bound).expect("the bound is read");
    let Ok(Some(Entailed::Refused(refusal))) =
        stating(&mut context, &statement, &bound, about.as_ref())
    else {
        panic!("a type checks as no number");
    };
    let report =
        Error::undischarged_bound(unnamed_slot(), bound, None, false, false, Some(*refusal))
            .faithful(&SYNTAX)
            .to_string();

    assert!(
        report.contains("a proof was found and did not check") && report.contains(DEFECT_LINE),
        "{report}"
    );
}
