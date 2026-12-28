//! What erasure computes and keeps: a bound value where it is written and no bound type, a top-level value where its unit is erased, the totality a record marks, and a unit erased over a baseline.

use {
    crate::test_support::*,
    crate::*,
    curios_abi::test_report,
    curios_cert::{Alongside, Globals, certify_declarations, certify_program},
    curios_common::Qualifier,
    curios_core::{Build, DEFAULT_BUDGET},
    curios_surface::SYNTAX,
    std::{collections::BTreeSet, sync::Arc},
};

/// What certifying `unit` with nothing in scope records: what a part of the unit is digested under, by an erasure over it and by one of it.
fn certified(unit: &curios_core::Declarations) -> curios_core::Certification {
    let globals = Globals::default();

    accepted(
        certify_declarations(
            unit,
            DEFAULT_BUDGET,
            None,
            &globals,
            None,
            Alongside::default(),
        )
        .0,
    )
    .into_parts()
    .1
}

/// [`erase_alone`] over `baseline`.
fn erase_over(
    unit: &curios_core::Declarations,
    baseline: ErasedBaseline<'_>,
) -> Result<ErasedUnit, Error> {
    let globals = Globals::default();
    let (rechecked, mut certifier) = certify_declarations(
        unit,
        DEFAULT_BUDGET,
        None,
        &globals,
        None,
        Alongside::default(),
    );
    let accepted = accepted(rechecked);

    erase_unit(
        &mut certifier,
        Erasures::nothing(),
        &accepted,
        Some(baseline),
        SYNTAX,
    )
}

/// Where [`a_bound_call`] binds its call: a local `let` opening the entry, or a top-level item.
#[derive(Clone, Copy)]
enum Binder {
    Let,
    Item,
}

/// `callee(4)` bound and never used, before an entry that answers `7`: `callee` is a function of one `Nat`, returning a type where `returns_a_type` and a `Nat` otherwise, so the two readings differ only in whether the binding's type is a sort.
fn a_bound_call(binder: Binder, returns_a_type: bool) -> curios_anf::Module {
    let n = fresh(Some("n"));
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let (result_type, result) = match returns_a_type {
        true => (curios_core::Term::type_ground(), nat.clone()),
        false => (
            nat.clone(),
            curios_core::Term::intrinsic(curios_core::Intrinsic::nat_add(
                curios_core::Term::free_var(&n),
                nat_lit(1),
            )),
        ),
    };
    let mut items = vec![definition(
        "callee",
        curios_core::Term::func_type([(n, nat.clone())], result_type.clone()),
        curios_core::Term::func([(n, nat.clone())], result),
    )];
    let call = curios_core::Term::apply(reference("callee"), [nat_lit(4)]);
    let body = match binder {
        Binder::Let => {
            let bound = fresh(Some("bound"));
            curios_core::Term::let_(&bound, result_type, call, nat_lit(7))
        }
        Binder::Item => {
            items.push(definition("bound", result_type, call));
            nat_lit(7)
        }
    };
    erase(&module(items, body), nat)
}

fn calls(erased: &curios_anf::Module) -> usize {
    bound(erased)
        .filter(|rhs| matches!(rhs, curios_anf::Rhs::Apply { .. }))
        .count()
}

/// `identity : (Nat) -> Nat` and an entry applying it — erased through the path production takes, as the program it links to.
fn identity_arena() -> ErasedProgram {
    let x = fresh(Some("x"));
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let items = vec![definition(
        "identity",
        curios_core::Term::func_type([(x, nat.clone())], nat.clone()),
        curios_core::Term::func([(x, nat.clone())], curios_core::Term::free_var(&x)),
    )];
    let body = curios_core::Term::apply(reference("identity"), [nat_lit(4)]);

    let program = stating(&module(items, body), nat);
    let globals = Globals::default();
    let (rechecked, mut certifier) = certify_program(&program, DEFAULT_BUDGET, None, &globals);
    erase_program(
        &mut certifier,
        Erasures::nothing(),
        &accepted(rechecked),
        None,
        SYNTAX,
    )
    .expect("the program erases")
}

/// Every erased function's termination flag.
fn totals(erased: &curios_anf::Module) -> Vec<bool> {
    erased
        .functions()
        .iter()
        .flatten()
        .map(|function| function.total)
        .collect()
}

/// Erasure marks nothing total by itself: the flag is the certifier's record's to set, where the sealed program meets it.
#[test]
fn erasure_marks_no_function_total_by_itself() {
    assert_eq!(totals(&identity_arena().into_module()), [false]);
}

/// A record marks exactly the functions its `Total` definitions erased to — found through the binding erasure made — and nothing it classifies otherwise or does not name.
#[test]
fn a_record_marks_the_functions_its_total_definitions_erased_to() {
    let identity = nominal("identity");
    let cases = [
        (
            curios_core::Certification::of(
                [(
                    identity,
                    curios_core::Certified {
                        totality: curios_core::Totality::Total,
                        ..curios_core::Certified::default()
                    },
                )],
                [],
                [],
                curios_core::Abroad::default(),
            ),
            true,
        ),
        (
            curios_core::Certification::of(
                [(
                    identity,
                    curios_core::Certified {
                        totality: curios_core::Totality::Partial,
                        ..curios_core::Certified::default()
                    },
                )],
                [],
                [],
                curios_core::Abroad::default(),
            ),
            false,
        ),
        (curios_core::Certification::default(), false),
    ];

    for (record, marked) in cases {
        let mut arena = identity_arena();
        arena.mark_total(&record);

        assert_eq!(
            totals(&arena.into_module()),
            [marked],
            "recorded {record:?}"
        );
    }
}

#[test]
fn a_bound_type_is_not_computed() {
    // A binding is a kept slot and a type fills it with a stand-in, so the call that would have computed the type is never emitted.
    for binder in [Binder::Let, Binder::Item] {
        let erased = a_bound_call(binder, true);
        assert_eq!(
            calls(&erased),
            0,
            "{}",
            curios_anf::test_support::shape(&erased)
        );
    }
}

#[test]
fn a_bound_value_is_computed_where_it_is_written() {
    // The control: the same binding at a `Nat` is evaluated under call-by-value, used or not. A local one is the call it was written as; a top-level one is what the call computes, computed where its item is erased.
    let erased = a_bound_call(Binder::Let, false);
    assert_eq!(
        calls(&erased),
        1,
        "{}",
        curios_anf::test_support::shape(&erased)
    );

    let erased = a_bound_call(Binder::Item, false);
    assert_eq!(
        calls(&erased),
        0,
        "{}",
        curios_anf::test_support::shape(&erased)
    );
    assert!(
        bound(&erased).any(|rhs| matches!(rhs, curios_anf::Rhs::Alias(_))),
        "{}",
        curios_anf::test_support::shape(&erased)
    );
}

/// A unit of `step`, a function adding `by` to its argument, and `stepped`, which is `step(4)`, with the unit erased whole.
fn stepping(by: usize) -> (curios_core::Declarations, ErasedUnit) {
    let n = fresh(Some("n"));
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let unit = module(
        vec![
            definition(
                "step",
                curios_core::Term::func_type([(n, nat.clone())], nat.clone()),
                curios_core::Term::func(
                    [(n, nat.clone())],
                    curios_core::Term::intrinsic(curios_core::Intrinsic::nat_add(
                        curios_core::Term::free_var(&n),
                        nat_lit(by),
                    )),
                ),
            ),
            definition(
                "stepped",
                nat,
                curios_core::Term::apply(reference("step"), [nat_lit(4)]),
            ),
        ],
        nat_lit(0),
    )
    .declarations;
    let erased = erase_alone(&unit).expect("the unit erases whole");

    (unit, erased)
}

/// A top-level value is computed where its unit is erased: `stepped` is `step(4)`, and its erased form is the `5` that comes to, naming nothing of `step`. So a program links `stepped` where it names it and `step` where it applies it.
#[test]
fn a_top_level_value_is_computed_where_its_unit_is_erased() {
    let (_, unit) = stepping(1);
    let stepped = unit
        .find(&nominal("stepped"), Sorts::NONE)
        .expect("the unit declares it");

    assert!(stepped.functions().is_empty() && stepped.values().is_empty());
    assert_eq!(
        curios_anf::test_support::shape(stepped.module()),
        "\
items
  Let ~v0$/stepped = Alias Nat(5)
no entry
"
    );
}

/// A value computed where it is erased ran the erased form of what it applied, whole, so it is computed again where that form is another: `step` is elaborated again to add `2`, under the signature and the interface `stepped` read it by, and `stepped`, whose declaration is the baseline's, holds the `6` a whole erasure computes.
#[test]
fn a_value_is_computed_again_where_a_form_its_evaluation_ran_is_another() {
    let (before, baseline) = stepping(1);
    let (edited, whole) = stepping(2);

    let over = erase_over(
        &edited,
        ErasedBaseline {
            core: &before,
            places: &curios_core::Places::of(&before),
            certification: &certified(&before),
            erased: &baseline,
            dropped: &BTreeSet::new(),
            moved: &[],
            now: &curios_core::Places::of(&edited),
            recorded: &certified(&edited),
            candidates: None,
        },
    )
    .expect("the unit erases over its baseline");

    assert_ne!(form(&whole, "stepped"), form(&baseline, "stepped"));
    assert_eq!(form(&over, "stepped"), form(&whole, "stepped"));
}

/// A value computed where it is erased is kept where every form its evaluation ran is the one it ran: `step` is elaborated again to what it was, so its erased form is stored as the bytes it was, and `stepped` holds the baseline's own erased form.
#[test]
fn a_computed_value_is_kept_where_what_it_ran_was_erased_again_to_what_it_was() {
    let (before, baseline) = stepping(1);
    let (edited, _) = stepping(1);

    let over = erase_over(
        &edited,
        ErasedBaseline {
            core: &before,
            places: &curios_core::Places::of(&before),
            certification: &certified(&before),
            erased: &baseline,
            dropped: &BTreeSet::new(),
            moved: &[],
            now: &curios_core::Places::of(&edited),
            recorded: &certified(&edited),
            candidates: None,
        },
    )
    .expect("the unit erases over its baseline");
    let held = |unit: &ErasedUnit| {
        std::ptr::from_ref(
            unit.find(&nominal("stepped"), Sorts::NONE)
                .expect("the unit declares it"),
        )
    };

    assert_eq!(held(&over), held(&baseline), "`stepped` was erased again");
}

/// A unit of two definitions, `callee` and `caller`, which is `callee` by name, and the same unit erased whole.
fn calling(callee: usize) -> (curios_core::Declarations, ErasedUnit) {
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let unit = module(
        vec![
            definition("callee", nat.clone(), nat_lit(callee)),
            definition("caller", nat, reference("callee")),
        ],
        nat_lit(0),
    )
    .declarations;
    let erased = erase_alone(&unit).expect("the unit erases whole");

    (unit, erased)
}

/// How a unit holds the item declaring `name`, as its printed erased form.
fn form(unit: &ErasedUnit, name: &str) -> String {
    format!(
        "{:?}",
        unit.find(&nominal(name), Sorts::NONE)
            .expect("the unit declares it")
    )
}

/// A unit erased over a baseline erases the items it holds otherwise than the baseline's and keeps the others, whatever a stage before it made again: `kept` is built again as the declaration it was and holds the baseline's own erased form, and `redone`, given another body, is erased again.
#[test]
fn a_unit_erased_over_a_baseline_erases_what_it_holds_otherwise_and_no_other() {
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let unit = |kept: usize, redone: usize| {
        module(
            vec![
                definition("kept", nat.clone(), nat_lit(kept)),
                definition("redone", nat.clone(), nat_lit(redone)),
            ],
            nat_lit(0),
        )
        .declarations
    };

    let before = unit(1, 2);
    let baseline = erase_alone(&before).expect("the baseline erases");
    let edited = unit(1, 4);
    let whole = erase_alone(&edited).expect("the unit erases whole");
    let over = erase_over(
        &edited,
        ErasedBaseline {
            core: &before,
            places: &curios_core::Places::of(&before),
            certification: &certified(&before),
            erased: &baseline,
            dropped: &BTreeSet::new(),
            moved: &[],
            now: &curios_core::Places::of(&edited),
            recorded: &certified(&edited),
            candidates: None,
        },
    )
    .expect("the unit erases over its baseline");
    let held = |unit: &ErasedUnit| {
        std::ptr::from_ref(
            unit.find(&nominal("kept"), Sorts::NONE)
                .expect("the unit declares it"),
        )
    };

    assert_eq!(held(&over), held(&baseline), "`kept` was erased again");
    assert_ne!(form(&over, "redone"), form(&baseline, "redone"));
    assert_eq!(form(&over, "redone"), form(&whole, "redone"));
}

/// An erased form of a declaration that is the baseline's is erased again where a name it uses is bound another way: `caller` reads `callee` as the constant it is bound to, so with `callee` elaborated again to another constant, `caller`'s erased form is the one a whole erasure makes, though its declaration is the baseline's.
#[test]
fn an_erased_form_is_erased_again_where_a_name_it_uses_is_bound_another_way() {
    let (before, baseline) = calling(1);
    let (edited, whole) = calling(2);

    let over = erase_over(
        &edited,
        ErasedBaseline {
            core: &before,
            places: &curios_core::Places::of(&before),
            certification: &certified(&before),
            erased: &baseline,
            dropped: &BTreeSet::new(),
            moved: &[],
            now: &curios_core::Places::of(&edited),
            recorded: &certified(&edited),
            candidates: None,
        },
    )
    .expect("the unit erases over its baseline");

    assert_ne!(form(&whole, "caller"), form(&baseline, "caller"));
    assert_eq!(form(&over, "caller"), form(&whole, "caller"));
}

/// An erased form of a declaration that is the baseline's is kept where everything its erasure read digests as it did, whatever was elaborated again beside it: `callee` is elaborated again to the constant it was, so `caller`, which read that binding, holds the baseline's own erased form.
#[test]
fn an_erased_form_is_kept_where_what_it_read_came_out_as_it_was() {
    let (before, baseline) = calling(1);
    let (edited, _) = calling(1);

    let over = erase_over(
        &edited,
        ErasedBaseline {
            core: &before,
            places: &curios_core::Places::of(&before),
            certification: &certified(&before),
            erased: &baseline,
            dropped: &BTreeSet::new(),
            moved: &[],
            now: &curios_core::Places::of(&edited),
            recorded: &certified(&edited),
            candidates: None,
        },
    )
    .expect("the unit erases over its baseline");
    let held = |unit: &ErasedUnit| {
        std::ptr::from_ref(
            unit.find(&nominal("caller"), Sorts::NONE)
                .expect("the unit declares it"),
        )
    };

    assert_eq!(held(&over), held(&baseline), "`caller` was erased again");
}

/// An item elaborated again to the declaration it was still hands what the walk finds of it on to its readers. `callee` is bound to another constant and `middle`, which is `callee`, is elaborated again to what it was: its erased form read the constant, so it is erased again, and `caller`, which is `middle` and which no stage before erasure made again, is reached through it and erased again too. The unit is certified over its baseline, as a recompile certifies one, so `caller` is held as the baseline holds it.
#[test]
fn an_item_elaborated_again_to_what_it_was_is_read_through_by_its_readers() {
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let item = |name, body| definition(name, nat.clone(), body);
    let globals = Globals::default();

    let mut before = module(
        vec![
            item("callee", nat_lit(1)),
            item("middle", reference("callee")),
            item("caller", reference("middle")),
        ],
        nat_lit(0),
    )
    .declarations;
    before.items = before.items.version();
    let (rechecked, mut certifier) = certify_declarations(
        &before,
        DEFAULT_BUDGET,
        None,
        &globals,
        None,
        Alongside::default(),
    );
    let earlier = accepted(rechecked);
    let baseline = erase_unit(&mut certifier, Erasures::nothing(), &earlier, None, SYNTAX)
        .expect("the baseline erases");
    let (before, certification) = earlier.into_parts();
    let then = curios_core::Places::of(&before);

    let places = before.items.places().collect::<Vec<_>>();
    let mut edited = before.clone();
    edited.items.replace(places[0], item("callee", nat_lit(2)));
    edited
        .items
        .replace(places[1], item("middle", reference("callee")));
    let now = curios_core::Places::of(&edited);
    let whole = erase_alone(&edited).expect("the unit erases whole");
    let (rechecked, mut certifier) = certify_declarations(
        &edited,
        DEFAULT_BUDGET,
        None,
        &globals,
        Some(curios_cert::CertifiedBaseline {
            baseline: curios_cert::Filed {
                declarations: &before,
                places: &then,
                certification: &certification,
            },
            places: &now,
        }),
        Alongside::default(),
    );
    let later = accepted(rechecked);
    let changes = later
        .as_declarations()
        .items
        .changed_since(&before.items)
        .expect("the unit is a version of its baseline's");
    assert_eq!(changes.replaced, places[..2], "`caller` is held anew");

    let over = erase_unit(
        &mut certifier,
        Erasures::nothing(),
        &later,
        Some(ErasedBaseline {
            core: &before,
            places: &then,
            certification: &certification,
            erased: &baseline,
            dropped: &BTreeSet::new(),
            moved: &[],
            now: &now,
            recorded: later.certification(),
            candidates: None,
        }),
        SYNTAX,
    )
    .expect("the unit erases over its baseline");

    assert_ne!(form(&whole, "caller"), form(&baseline, "caller"));
    assert_eq!(form(&over, "middle"), form(&whole, "middle"));
    assert_eq!(form(&over, "caller"), form(&whole, "caller"));
}

#[test]
fn a_computed_only_evaluation_cycle_is_rejected_as_an_error() {
    let a = fresh(Some("a"));
    let b = fresh(Some("b"));
    // rec a = b; b = a — a mutual value-level cycle no forcing order satisfies, each stating the zero a recursion not shown to end owes. The verifier rejects it; erasure surfaces the diagnostic as an error, never a panic.
    let type_ = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let member = |name: &str, body| curios_core::Definition {
        name: curios_core::Global::Authored(Qualifier::from([name])),
        kind: curios_core::DefinitionKind::Authored,
        universe_context: curios_core::UniverseContext::empty(),
        proof: false,
        value_sort: None,
        type_: type_.clone(),
        body,
    };
    let cycle = curios_core::RecItem::new(vec![
        (a, member("a", curios_core::Term::free_var(&b))),
        (b, member("b", curios_core::Term::free_var(&a))),
    ])
    .with_inhabitants(&[a, b], vec![stated(nat_lit(0)), stated(nat_lit(0))]);
    let items = vec![curios_core::Item::Rec(cycle)];
    let error = try_erase(&module(items, reference("a")), type_.clone())
        .expect_err("the value-level cycle is rejected");
    assert!(matches!(error, Error::EvaluationCycle { .. }), "{error:?}");
}

/// A program's entry stands under no scheme, so it is sealed under the empty context, as the certifier judged it. `held.{u, v | u + 1 ≤ v} : Type v = Type u` is the item erased last, under its own constraint, and once the program is erased the certifier assumes none.
#[test]
fn a_programs_entry_is_sealed_under_the_empty_context() {
    let parameter = |index| curios_core::Level::param(curios_core::UniverseParam(index));
    let nat = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let mut held = definition(
        "held",
        curios_core::Term::type_at(parameter(1)),
        curios_core::Term::type_at(parameter(0)),
    );
    let curios_core::Item::Def(definition) = &mut held else {
        unreachable!("a definition is a `let`");
    };
    definition.universe_context = curios_core::UniverseContext {
        parameter_count: 2,
        quality_count: 0,
        constraints: vec![curios_core::UniverseConstraint {
            lower: parameter(0).succ().expect("a parameter has a successor"),
            upper: parameter(1),
        }],
    };

    let program = stating(&module(vec![held], nat_lit(4)), nat);
    let globals = Globals::default();
    let (rechecked, mut certifier) = certify_program(&program, DEFAULT_BUDGET, None, &globals);
    erase_program(
        &mut certifier,
        Erasures::nothing(),
        &accepted(rechecked),
        None,
        SYNTAX,
    )
    .expect("the program erases");

    assert_eq!(certifier.assumed_universes(), []);
}

/// Erase the program that closes with `entry` at `type_`, handed a host call.
fn erase_handed(entry: curios_core::Term, type_: curios_core::Term) {
    let program = stating(&module(Vec::new(), entry), type_);
    let globals = Globals::default();
    let (rechecked, mut certifier) = certify_program(&program, DEFAULT_BUDGET, None, &globals);

    let _ = erase_program(
        &mut certifier,
        Erasures::nothing(),
        &accepted(rechecked),
        Some(&Arc::new(test_report())),
        SYNTAX,
    );
}

/// An entry handed a host call is a function of it: one that is none is stopped where it is erased, never performed as though it had been handed nothing.
#[test]
#[should_panic(expected = "an entry handed a host call is a function of it")]
fn an_entry_that_takes_no_call_is_handed_none() {
    erase_handed(
        nat_lit(4),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
}

/// What the entry answers of the call is what the program performs: an entry that answers no description is stopped where it is erased, never built into a program that does nothing.
#[test]
#[should_panic(expected = "what an entry answers of the call it is handed is a description")]
fn an_entry_that_answers_no_description_is_handed_none() {
    let nat = || curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let call = curios_core::Free::local(0, Some("call"));

    erase_handed(
        curios_core::Term::func([(call, nat())], nat_lit(4)),
        curios_core::Term::func_type([(call, nat())], nat()),
    );
}

/// `recorded`, a record of [`calling`]'s unit, saying of `caller` alone that judging it withdrew a refused arm.
fn noting_caller(recorded: &curios_core::Certification) -> curios_core::Certification {
    let mut noted = recorded.revised();
    noted.judged(
        nominal("caller"),
        curios_core::Certified {
            totality: curios_core::Totality::Total,
            withdrew: true,
            ..curios_core::Certified::default()
        },
    );

    noted.filed()
}

/// Where `caller`'s erased form is held, by which a form kept is told from one made again.
fn callers_form(unit: &ErasedUnit) -> *const ErasedItem {
    std::ptr::from_ref(
        unit.find(&nominal("caller"), Sorts::NONE)
            .expect("the unit declares it"),
    )
}

/// An erased form is erased again where the two walks do not agree on whether judging its item withdrew a refused arm, by which erasure asks its arms: `caller` is the baseline's and so is everything it read, and the baseline's record says of it alone that an arm was withdrawn.
#[test]
fn an_erased_form_is_erased_again_where_only_one_walk_withdrew_an_arm_of_it() {
    let (before, baseline) = calling(1);
    let (edited, _) = calling(1);
    let recorded = certified(&edited);
    let noted = noting_caller(&recorded);

    for (certification, kept) in [(&noted, false), (&recorded, true)] {
        let over = erase_over(
            &edited,
            ErasedBaseline {
                core: &before,
                places: &curios_core::Places::of(&before),
                certification,
                erased: &baseline,
                dropped: &BTreeSet::new(),
                moved: &[],
                now: &curios_core::Places::of(&edited),
                recorded: &recorded,
                candidates: None,
            },
        )
        .expect("the unit erases over its baseline");

        assert_eq!(callers_form(&over) == callers_form(&baseline), kept);
    }
}

/// The same where nothing was edited, the module being a version of the baseline's with every item its own: what one walk alone noted is all that brings the erasure to `caller`.
#[test]
fn an_item_only_one_walk_withdrew_an_arm_of_is_reached_where_nothing_was_edited() {
    let globals = Globals::default();
    let (mut before, _) = calling(1);
    before.items = before.items.version();
    let (rechecked, mut certifier) = certify_declarations(
        &before,
        DEFAULT_BUDGET,
        None,
        &globals,
        None,
        Alongside::default(),
    );
    let earlier = accepted(rechecked);
    let baseline = erase_unit(&mut certifier, Erasures::nothing(), &earlier, None, SYNTAX)
        .expect("the baseline erases");
    let (before, recorded) = earlier.into_parts();
    let places = curios_core::Places::of(&before);
    let noted = noting_caller(&recorded);

    for (certification, kept) in [(&noted, false), (&recorded, true)] {
        let (rechecked, mut certifier) = certify_declarations(
            &before,
            DEFAULT_BUDGET,
            None,
            &globals,
            Some(curios_cert::CertifiedBaseline {
                baseline: curios_cert::Filed {
                    declarations: &before,
                    places: &places,
                    certification: &recorded,
                },
                places: &places,
            }),
            Alongside::default(),
        );
        let later = accepted(rechecked);
        let changes = later
            .as_declarations()
            .items
            .changed_since(&before.items)
            .expect("the unit is a version of its baseline's");
        assert!(changes.replaced.is_empty(), "an item is held anew");

        let over = erase_unit(
            &mut certifier,
            Erasures::nothing(),
            &later,
            Some(ErasedBaseline {
                core: &before,
                places: &places,
                certification,
                erased: &baseline,
                dropped: &BTreeSet::new(),
                moved: &[],
                now: &places,
                recorded: later.certification(),
                candidates: None,
            }),
            SYNTAX,
        )
        .expect("the unit erases over its baseline");

        assert_eq!(callers_form(&over) == callers_form(&baseline), kept);
    }
}
