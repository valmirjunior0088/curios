//! What a declaration under way needs of its unit: a read of one not yet elaborated, a witness at the key it is spelled at, and a name a proof applies.

use {
    crate::context::test_support::*,
    crate::*,
    curios_common::{Authored, InfixOp, Qualifier},
    curios_core::{
        Build, CalleeId, ConceptDecl, Constructors, Cost, DefinitionKind, Free, Global, GroundSort,
        HeadKey, InductDecl, Instance, Intrinsic, Level, ReduceError, StructDecl, Subterm,
        Telescope, Term, UniverseContext, Universes, WitnessKey, WitnessOrigin, WitnessRole,
    },
    curios_surface::{ConceptMethod, Lowered, SYNTAX, SyntaxName, embed},
    std::{
        collections::{BTreeMap, BTreeSet},
        sync::{
            Arc,
            atomic::{AtomicBool, Ordering},
        },
    },
};

/// The names of the declarations the attempt under way needed, taken.
fn needed(context: &mut Context) -> BTreeSet<Global> {
    context.take_needs().into_keys().collect()
}

#[test]
fn removing_a_witness_hands_back_every_key_it_held() {
    let mut context = context();
    let concept = Global::Authored(Authored::from(["Show"]));
    let name = Global::Authored(Authored::from(["show"]));
    let witness = || Witness {
        name,
        module: Qualifier::empty(),
        universe_context: UniverseContext::empty(),
        signature: Term::type_ground(),
    };
    let nat = WitnessKey::from([HeadKey::Nat]);
    let bool_ = WitnessKey::from([HeadKey::Bool]);
    assert!(context.insert_witness(concept, nat, witness()).is_none());
    assert!(context.insert_witness(concept, bool_, witness()).is_none());

    let removed = context
        .remove_witness(&name)
        .into_iter()
        .collect::<BTreeSet<_>>();

    assert_eq!(
        removed,
        BTreeSet::from([
            (concept, nat, Qualifier::empty()),
            (concept, bool_, Qualifier::empty())
        ])
    );
    assert!(context.witness(&concept, &nat).is_none());
    assert!(context.witness(&concept, &bool_).is_none());
    assert!(context.remove_witness(&name).is_empty());
}

#[test]
fn a_read_of_a_declaration_that_has_not_elaborated_is_a_need() {
    let mut context = context();
    let [a, b] = unit_of_two(&mut context);
    context.attempt(&[b]);

    assert!(context.declared_type(&a).is_none());

    assert_eq!(needed(&mut context), BTreeSet::from([a]));
}

/// A unit that writes a family, a record, a concept and then `reader`, none elaborated, the three entries registered as a unit's are before its first item: with no constructor, no field, and neither parameter nor field.
fn unit_of_entries(context: &mut Context) -> [Global; 4] {
    let names = [
        named("Family"),
        named("Record"),
        named("Concept"),
        named("reader"),
    ];
    let [family, record, concept, _] = names;
    context.begin_unit(declarations(&names), BTreeSet::from(names));
    context
        .register_induct(
            &family,
            InductDecl::new(
                UniverseContext::default(),
                Telescope::done(Telescope::done(())),
                Constructors::default(),
                GroundSort::Type(Level::zero()),
                true,
            ),
        )
        .expect("a name is registered once");
    context
        .register_struct(
            &record,
            StructDecl {
                universe_context: UniverseContext::default(),
                arity: Telescope::done(Telescope::done(())),
                result_sort: GroundSort::Type(Level::zero()),
                rep_public: true,
                polarities: Vec::new(),
                variances: Vec::new(),
            },
        )
        .expect("a name is registered once");
    context
        .register_concept(&concept, ConceptDecl { supers: Vec::new() })
        .expect("a name is registered once");

    names
}

/// A registry entry read before its declaration has elaborated is the lowered one, so the read is a need, in each registry, as a missed name is.
#[test]
fn a_registry_entry_read_before_its_declaration_has_finished_is_a_need() {
    let mut context = context();
    let [family, record, concept, reader] = unit_of_entries(&mut context);

    context.attempt(&[reader]);
    assert!(context.induct_decl(&family).is_some());
    assert_eq!(needed(&mut context), BTreeSet::from([family]));

    context.attempt(&[reader]);
    assert!(context.struct_decl(&record).is_some());
    assert_eq!(needed(&mut context), BTreeSet::from([record]));

    context.attempt(&[reader]);
    assert!(context.concept(&concept).is_some());
    assert_eq!(needed(&mut context), BTreeSet::from([concept]));
}

/// A call the compiler writes of a method its concept does not declare is refused by the method's name once the concept is in hand, and is a need of the concept until then: a derivation's, which asks what the concept's parameters are, and one written as the method itself, a `!`'s, a numeral's or a lift's.
#[test]
fn a_method_a_concept_in_hand_does_not_declare_is_refused_by_its_name() {
    let mut context = context();
    let [_, _, concept, reader] = unit_of_entries(&mut context);
    context
        .register_struct(
            &concept,
            StructDecl {
                universe_context: UniverseContext::default(),
                arity: Telescope::done(Telescope::done(())),
                result_sort: GroundSort::Type(Level::zero()),
                rep_public: true,
                polarities: Vec::new(),
                variances: Vec::new(),
            },
        )
        .expect("a name is registered once");
    let field = ConceptMethod {
        concept: SyntaxName::new(&["Concept"]),
        field: "ord",
    };

    context.attempt(&[reader]);
    assert!(matches!(
        concept_parameters(&context, field),
        Err(Error::ConceptWithoutMethod { .. })
    ));
    assert_eq!(needed(&mut context), BTreeSet::from([concept]));

    context.attempt(&[concept]);
    let refused = concept_parameters(&context, field);

    assert!(matches!(
        refused,
        Err(Error::ConceptWithoutMethod { concept: refused, method }) if refused == concept && method == "ord"
    ));

    let written = elaborate(
        &mut context,
        &Lowered::registered_method(field),
        Mode::Infer,
    );

    assert!(matches!(
        written,
        Err(Error::ConceptWithoutMethod { concept: refused, method }) if refused == concept && method == "ord"
    ));
}

/// An operator whose concept is in hand and declares no method of the name it dispatches through is refused by that name.
#[test]
fn an_operator_over_a_concept_without_its_method_is_refused_by_the_methods_name() {
    let mut context = context();
    let add = Global::Authored(SYNTAX.operator.add.concept.authored());
    context
        .register_struct(
            &add,
            StructDecl {
                universe_context: UniverseContext::default(),
                arity: Telescope::done(Telescope::done(())),
                result_sort: GroundSort::Type(Level::zero()),
                rep_public: true,
                polarities: Vec::new(),
                variances: Vec::new(),
            },
        )
        .expect("a name is registered once");
    context
        .register_concept(&add, ConceptDecl { supers: Vec::new() })
        .expect("a name is registered once");
    let operand = || embed(&Term::type_ground());

    let refused = elaborate(
        &mut context,
        &Lowered::infix(InfixOp::Add, operand(), operand()),
        Mode::Infer,
    );

    assert!(matches!(
        refused,
        Err(Error::ConceptWithoutMethod { concept, method }) if concept == add && method == "add"
    ));
}

/// An operator's method is called as a call written out is: read as far as its head, refused by its type where that is no function type, and by its count where it takes other than the operator's two operands. One over both operands, its type written as itself or as a call that computes it, is refused neither way.
#[test]
fn an_operators_method_is_refused_as_a_call_of_it_is() {
    let add = Global::Authored(SYNTAX.operator.add.concept.authored());
    let a = Free::local(900, Some("A"));
    let binary = |over: &Term| {
        Term::func_type(
            [
                (Free::local(901, Some("a")), over.clone()),
                (Free::local(902, Some("b")), over.clone()),
            ],
            over.clone(),
        )
    };
    let refused = |method: Term| {
        let mut context = context();
        context
            .register_struct(
                &add,
                StructDecl {
                    universe_context: UniverseContext::default(),
                    arity: Telescope::build(
                        [(a, Term::type_ground())],
                        Telescope::build([(Free::local(903, Some("add")), method)], ()),
                    ),
                    result_sort: GroundSort::Type(Level::zero()),
                    rep_public: true,
                    polarities: Vec::new(),
                    variances: Vec::new(),
                },
            )
            .expect("a name is registered once");
        context
            .register_concept(&add, ConceptDecl { supers: Vec::new() })
            .expect("a name is registered once");
        let operand = || embed(&Term::type_ground());

        elaborate(
            &mut context,
            &Lowered::infix(InfixOp::Add, operand(), operand()),
            Mode::Infer,
        )
        .map_err(|error| error.shown(&mut context))
        .err()
    };
    let over_a = Term::free_var(&a);
    let x = Free::local(904, Some("X"));

    assert!(matches!(
        refused(Term::intrinsic(Intrinsic::NatType)),
        Some(Error::NotAFunction { .. })
    ));
    assert!(matches!(
        refused(Term::func_type(
            [(Free::local(901, Some("a")), over_a.clone())],
            over_a.clone(),
        )),
        Some(Error::WrongNumberOfArguments {
            expected: 1,
            got: 2,
            ..
        })
    ));
    for method in [
        binary(&over_a),
        Term::apply(
            Term::func([(x, Term::type_ground())], binary(&Term::free_var(&x))),
            [over_a.clone()],
        ),
    ] {
        assert!(!matches!(
            refused(method),
            Some(Error::NotAFunction { .. } | Error::WrongNumberOfArguments { .. })
        ));
    }
}

/// A declaration reads its own entries without a need, and so does any declaration once the one that declares them has finished.
#[test]
fn a_declarations_own_entry_and_a_finished_one_are_read_without_a_need() {
    let mut context = context();
    let [family, record, concept, reader] = unit_of_entries(&mut context);
    let read = |context: &Context| {
        assert!(context.induct_decl(&family).is_some());
        assert!(context.struct_decl(&record).is_some());
        assert!(context.concept(&concept).is_some());
    };

    context.attempt(&[family, record, concept]);
    read(&context);
    assert!(context.take_needs().is_empty());

    context.finish(&[family, record, concept]);
    context.attempt(&[reader]);
    read(&context);
    assert!(context.take_needs().is_empty());
}

/// A body asked for of a declaration that has not elaborated is a need, by each way a reduction asks: the name would reduce once its declaration has finished, so a reduction that goes stuck on it has read it.
#[test]
fn a_body_read_of_a_declaration_that_has_not_elaborated_is_a_need() {
    let mut context = context();
    let [a, b] = unit_of_two(&mut context);

    context.attempt(&[b]);
    assert!(context.declaration_body(&a).is_none());
    assert_eq!(needed(&mut context), BTreeSet::from([a]));

    context.attempt(&[b]);
    assert!(context.value_at(&a, &Universes::default()).is_none());
    assert_eq!(needed(&mut context), BTreeSet::from([a]));

    // Its own body, and one that is missing for good once its declaration has finished, are no read of another.
    context.attempt(&[a]);
    assert!(context.declaration_body(&a).is_none());
    assert!(context.take_needs().is_empty());
    context.finish(&[a]);
    context.attempt(&[b]);
    assert!(context.declaration_body(&a).is_none());
    assert!(context.value_at(&a, &Universes::default()).is_none());
    assert!(context.take_needs().is_empty());
}

/// A declaration's own name is bound by the group it becomes, so missing it is no read of another.
#[test]
fn a_declaration_reads_its_own_name_without_a_need() {
    let mut context = context();
    let [_, b] = unit_of_two(&mut context);
    context.attempt(&[b]);

    assert!(context.declared_type(&b).is_none());

    assert!(context.take_needs().is_empty());
}

#[test]
fn a_finished_declaration_is_no_need_whatever_became_of_it() {
    let mut context = context();
    let [a, b] = unit_of_two(&mut context);
    context.finish(&[a]);
    context.attempt(&[b]);

    assert!(context.declared_type(&a).is_none());

    assert!(context.take_needs().is_empty());
}

/// An attempt begins with nothing needed, so what a void attempt read does not void the next.
#[test]
fn an_attempt_begins_with_nothing_needed() {
    let mut context = context();
    let [a, b] = unit_of_two(&mut context);
    context.attempt(&[b]);
    context.need(a, None);

    context.attempt(&[b]);

    assert!(context.take_needs().is_empty());
}

/// The first need is the one the attempt read first, whatever the names' order, and a judgment run beside the attempt leaves it as it was, where the attempt had one and where it had none: up to its first need an attempt is the one that will stand, so what is asked for by it alone follows no schedule.
#[test]
fn an_attempts_first_need_is_the_one_it_read_first() {
    let mut context = context();
    let [a, b] = unit_of_two(&mut context);
    context.attempt(&[named("user")]);
    assert_eq!(context.first_need(), None);

    context.reporting(|context| context.need(a, None));
    assert_eq!(context.first_need(), None);

    context.need(b, None);
    context.need(a, None);
    context.reporting(|context| context.need(a, None));
    assert_eq!(context.first_need(), Some(b));

    context.attempt(&[named("user")]);
    assert_eq!(context.first_need(), None);
}

/// A report made in an attempt has a whole budget and takes nothing of the attempt's, which goes on with what it had left and says that a charge the report made was refused.
#[test]
fn a_report_leaves_the_attempt_the_budget_it_had() {
    let mut context = context();
    let step = |context: &mut Context| {
        context
            .spend(Cost::STEP)
            .expect("a step is within the budget");
        context.remaining_budget()
    };
    let whole = context.remaining_budget();
    step(&mut context);
    let left = step(&mut context);
    assert!(left < whole);

    let within = context.reporting(|context| context.remaining_budget());
    assert_eq!([within, context.remaining_budget()], [whole, left]);
    assert!(!context.is_spent());

    context.reporting(|context| while context.spend(Cost::STEP).is_ok() {});
    assert_eq!(context.remaining_budget(), left);
    assert!(context.is_spent());
}

/// What a judgment unfolds is a read of its attempt, though a report made before it unfolded the same: an attempt that did not record it would stand once the definition moved.
#[test]
fn what_a_report_unfolded_first_is_a_read_of_the_judgment_after_it() {
    let mut context = context();
    let alias = named("alias");
    context.define_declaring(
        &alias,
        &Term::type_ground(),
        &nat(),
        &DefinitionKind::Authored,
    );
    let unfold = |context: &mut Context| {
        let read = Term::from(Subterm::Instance(Instance {
            name: alias,
            universes: Universes::levels(Vec::new()),
        }));
        let reduct = reduce(context, read).expect("one step is within the budget");
        assert_eq!(reduct, nat());
    };

    for reported in [false, true] {
        context.attempt(&[named("user")]);
        if reported {
            context.reporting(unfold);
        }
        unfold(&mut context);

        let body = (Question::Body(alias), Answered::Part);
        assert!(context.take_trace().asked().contains(&body), "{reported}");
    }
}

/// A guard whose reading ran out in a report is read by the judgment after it: passed over, what the reading asks of the declarations around it would be in no trace. The judgment's own reading is noted, and the next one passes the guard over.
#[test]
fn a_guard_that_ran_out_in_a_report_is_read_by_the_judgment_after_it() {
    let mut context = context();
    let function = context.fresh(Some("f"));
    let guard = Term::apply(Term::free_var(&function), [nat()]);

    context.with_frame(|context| {
        let truth = Term::intrinsic(Intrinsic::Bool(true));
        context.refine_scrutinee_spellings(vec![(guard.clone(), guard.clone())], &truth);
        let entry = context
            .visible_scrutinee_entries()
            .map(|(entry, _)| entry)
            .next()
            .expect("the guard is in view");
        let height = context.own_bound(&entry);
        let read = |context: &mut Context| {
            let mut runs = 0;
            let answered = context.reading_guard(&entry, height, false, &guard, |_| {
                runs += 1;
                let refusal = ReduceError::exhausted(1, Cost::STEP);
                Err::<(), _>(Error::reduce_exhausted(guard.clone(), refusal))
            });
            assert!(matches!(answered, Err(Error::ReduceExhausted { .. })));

            runs
        };

        let runs = [context.reporting(read), read(context), read(context)];
        assert_eq!(runs, [1, 1, 0]);
    });
}

/// An operand that takes more than it is given is asked once by a declaration, and again by a judgment after a report that asked it, whose trace would hold nothing of what it reads otherwise. Control: one that is answered is asked each time.
#[test]
fn an_operand_that_ran_out_is_asked_once_by_a_declaration() {
    let mut context = context();
    let operand = Term::intrinsic(Intrinsic::Bool(true));
    let asked = |context: &mut Context, runs_out: bool| {
        let mut runs = 0;
        let answered = context.within_first_allowance(&operand, |_| {
            runs += 1;
            let refusal = ReduceError::exhausted(1, Cost::STEP);
            match runs_out {
                true => Err(Error::reduce_exhausted(operand.clone(), refusal)),
                false => Ok(()),
            }
        });
        assert_eq!(
            answered.expect("a run out is no error"),
            (!runs_out).then_some(())
        );

        runs
    };

    let answered = [asked(&mut context, false), asked(&mut context, false)];
    assert_eq!(answered, [1, 1]);
    let ran_out = [
        context.reporting(|context| asked(context, true)),
        asked(&mut context, true),
        asked(&mut context, true),
    ];
    assert_eq!(ran_out, [1, 1, 0]);
}

/// An attempt another overtook affords nothing from then on, on a budget restored for a judgment of its own too, and may not stand though it needed nothing. The next begins as any does.
#[test]
fn an_overtaken_attempt_is_cut_short_and_does_not_stand() {
    let mut context = context();
    let [a, _] = unit_of_two(&mut context);
    let overtaken = Arc::new(AtomicBool::new(false));
    context.attempt(&[a]);
    context.race(Some(Arc::clone(&overtaken)));
    assert!(context.spend(Cost::STEP).is_ok());
    assert!(context.needs_nothing());

    overtaken.store(true, Ordering::Relaxed);
    assert!(context.needs_nothing(), "it stands until it is cut short");
    assert!(matches!(
        context.spend(Cost::STEP),
        Err(ReduceError::Exhausted { .. })
    ));
    context.restore_budget();
    assert!(matches!(
        context.spend(Cost::STEP),
        Err(ReduceError::Exhausted { .. })
    ));
    assert!(!context.needs_nothing());
    assert_eq!(context.first_need(), None);

    context.race(None);
    context.restore_budget();
    assert!(context.spend(Cost::STEP).is_ok());
    assert!(context.needs_nothing());
}

/// What is asked on a budget of its own is cut short with the attempt it is asked in, and the attempt with it, though it spends nothing afterwards. The control, overtaken by nobody, is neither.
#[test]
fn what_an_overtaken_attempt_asks_aside_is_cut_short_with_it() {
    let mut context = context();
    let [a, _] = unit_of_two(&mut context);
    let overtaken = Arc::new(AtomicBool::new(false));
    context.attempt(&[a]);
    context.race(Some(Arc::clone(&overtaken)));
    assert!(
        context
            .aside(8, |context| context.spend(Cost::STEP))
            .is_ok()
    );
    assert!(context.needs_nothing());

    overtaken.store(true, Ordering::Relaxed);
    assert!(matches!(
        context.aside(8, |context| context.spend(Cost::STEP)),
        Err(ReduceError::Exhausted { .. })
    ));
    assert!(!context.needs_nothing());
}

/// A recursion's calls that are not seen to end are each given half of what the last was, so any number of them takes less than twice what the first does, and one asked before is given nothing. Another recursion's call is given as much as the first, and one that ends takes nothing from the next.
#[test]
fn a_call_not_seen_to_end_is_given_half_of_what_the_last_was() {
    let mut context = context();
    let [endless, other] = unit_of_two(&mut context);
    let calls = [(); 20].map(|()| Term::free_var(&context.fresh(None)));
    let given = |context: &mut Context, member: Global, call: &Term, ends: bool| {
        let mut given = None;
        context
            .within_one_reading(member, call, (false, call), |context| {
                given = Some(context.remaining_budget());
                if ends {
                    return Ok(());
                }
                loop {
                    context.spend(Cost::STEP).map_err(|error| {
                        Error::from_reduce(error, |refusal| {
                            Error::reduce_exhausted(call.clone(), refusal)
                        })
                    })?;
                }
            })
            .expect("a call that ran out is no error");

        given
    };
    let first = context.first_allowance();

    assert_eq!(given(&mut context, endless, &calls[0], true), Some(first));
    let mut taken = 0;
    for (before, call) in calls.iter().enumerate() {
        let allowance = given(&mut context, endless, call, false);
        assert_eq!(allowance, Some(first >> before));
        assert_eq!(given(&mut context, endless, call, false), None);
        taken += first >> before;
    }
    assert!(taken < 2 * first);
    assert_eq!(given(&mut context, other, &calls[0], false), Some(first));
}

/// Each claim proved by cases has an allowance of its own, a part of the budget and beside it, so none takes from the next, with one for asking again that is a part of that. What it took is told, for its proof to be charged for.
#[test]
fn what_proving_by_cases_may_spend_is_an_allowance_a_claim() {
    let mut context = context();
    let (budget, before) = (context.budget(), context.remaining_budget());
    let whole = |context: &mut Context| {
        let allowances =
            |context: &mut Context| [context.remaining_budget(), context.hypotheses_allowance()];

        context.on_cases(allowances)
    };
    let allowance = budget / CASES_PART;
    let untouched = ([allowance, allowance / HYPOTHESES_PART], 0);
    assert_eq!(whole(&mut context), untouched);

    let (step, took) = context.on_cases(|context| context.spend(Cost::STEP));
    assert!(step.is_ok());
    assert_eq!(took, Cost::STEP.get());
    assert_eq!(context.remaining_budget(), before);
    assert_eq!(whole(&mut context), untouched);
}

/// What asking a refused bound again may spend goes with the budget it is a part of: what is asked aside, a report among it, asks again on the part of its own allowance and leaves the attempt's as it was, and an attempt overtaken while it asks a bound again is cut short there and stays so.
#[test]
fn what_asking_again_may_spend_is_set_aside_and_overtaken_with_the_budget() {
    let mut context = context();
    let [a, _] = unit_of_two(&mut context);
    let left = |context: &mut Context| context.on_hypotheses(|context| context.remaining_budget());
    let step = |context: &mut Context| context.on_hypotheses(|context| context.spend(Cost::STEP));
    let overtaken = Arc::new(AtomicBool::new(false));
    context.attempt(&[a]);
    context.race(Some(Arc::clone(&overtaken)));
    let whole = context.hypotheses_allowance();
    assert_eq!(left(&mut context), whole);
    assert!(step(&mut context).is_ok());
    let after = left(&mut context);
    assert!(after < whole);

    assert_eq!(context.reporting(left), whole);
    assert_eq!(context.aside(8 * HYPOTHESES_PART, left), 8);
    context.reporting(|context| while step(context).is_ok() {});
    assert_eq!(left(&mut context), after);

    overtaken.store(true, Ordering::Relaxed);
    assert!(context.needs_nothing());
    assert!(matches!(
        step(&mut context),
        Err(ReduceError::Exhausted { .. })
    ));
    assert!(!context.needs_nothing());
}

/// A proof the elaborator writes applies no name of its own unit until the unit's walk offers them, and then every one that elaborated, wherever each is written.
#[test]
fn a_proof_applies_a_name_of_its_unit_once_the_walk_offers_them() {
    let mut context = context();
    let [a, b] = unit_of_two(&mut context);
    for name in [&a, &b] {
        context.define_declaring(
            name,
            &Term::type_ground(),
            &Term::type_ground(),
            &DefinitionKind::Authored,
        );
    }
    context.finish(&[a, b]);

    for declaration in [a, b] {
        context.enter_item(Some(declaration));
        assert!(!context.proof_may_apply(&a));
        assert!(!context.proof_may_apply(&b));
    }

    context.offer_lemmas();
    for declaration in [a, b] {
        context.enter_item(Some(declaration));
        assert!(context.proof_may_apply(&a));
        assert!(context.proof_may_apply(&b));
    }
}

/// A name of the unit that is not in scope is applied by no proof and needed by none, offered or not: one that finished and is not in scope was refused.
#[test]
fn a_proof_needs_no_name_of_its_unit() {
    let mut context = context();
    let [a, b] = unit_of_two(&mut context);
    context.attempt(&[b]);
    context.enter_item(Some(b));
    assert!(!context.proof_may_apply(&a));
    assert!(context.take_needs().is_empty());

    context.finish(&[a]);
    context.offer_lemmas();
    context.attempt(&[b]);
    context.enter_item(Some(b));
    assert!(!context.proof_may_apply(&a));
    assert!(context.take_needs().is_empty());
}

/// A name of the unit that has not finished once its lemmas are on offer is one the vocabulary leaves out, and the proof that asks for it is told so and not that there is none.
#[test]
#[should_panic(expected = "`EntailmentSyntax::targets` leaves it out")]
fn a_proof_that_asks_for_a_name_the_vocabulary_leaves_out_stops() {
    let mut context = context();
    let [a, b] = unit_of_two(&mut context);
    context.offer_lemmas();
    context.attempt(&[b]);
    context.enter_item(Some(b));

    context.proof_may_apply(&a);
}

/// Whether a witness stands at a key is asked of every witness the unit declares, so the answer is one whichever of them has elaborated.
#[test]
fn a_declared_witness_stands_at_the_key_it_is_spelled_at_before_it_elaborates() {
    let mut context = context();
    let show = named("Show");
    declare(&mut context, "w", 0);

    assert!(context.witness_declared(&show, &WitnessKey::from([HeadKey::Nat])));
    assert!(!context.witness_declared(&show, &WitnessKey::from([HeadKey::Bool])));
    assert_eq!(
        context.witness_keys(&show),
        [(WitnessKey::from([HeadKey::Nat]), Qualifier::empty())]
    );
    assert!(context.take_needs().is_empty());
}

#[test]
fn a_goal_at_the_key_of_a_witness_that_has_not_elaborated_needs_it() {
    let mut context = context();
    let show = named("Show");
    let key = WitnessKey::from([HeadKey::Nat]);
    let witness = declare(&mut context, "w", 0);
    context.attempt(&[named("user")]);

    assert!(context.witness_unfinished(&show, &key, None));
    assert_eq!(needed(&mut context), BTreeSet::from([witness]));
    assert!(!context.witness_unfinished(&show, &WitnessKey::from([HeadKey::Bool]), None));
    assert!(context.take_needs().is_empty());
}

/// A need keeps the first slot whose goal read it, which is what a cycle through it is told by.
#[test]
fn a_need_keeps_the_first_goal_that_read_it() {
    let mut context = context();
    let show = named("Show");
    let key = WitnessKey::from([HeadKey::Nat]);
    let witness = declare(&mut context, "w", 0);
    context.attempt(&[named("user")]);
    let [first, second] = [0, 1].map(|position| WitnessOrigin {
        func: CalleeId::Anonymous,
        role: Some(WitnessRole::Premise(position)),
    });

    for why in [&first, &second] {
        assert!(context.witness_unfinished(&show, &key, Some(why)));
    }

    assert_eq!(
        context.take_needs(),
        BTreeMap::from([(witness, Some(first))])
    );
}

/// A witness registers on its signature, so a miss on its own key is its signature asking for itself: no witness, and nothing to wait for.
#[test]
fn a_witness_does_not_need_itself() {
    let mut context = context();
    let witness = declare(&mut context, "w", 0);
    context.attempt(&[witness]);

    assert!(!context.witness_unfinished(&named("Show"), &WitnessKey::from([HeadKey::Nat]), None));
    assert!(context.take_needs().is_empty());
}

/// The second of two witnesses spelled alike is the duplicate, whichever of them a goal reaches first.
#[test]
fn of_two_witnesses_spelled_alike_a_goal_needs_the_first_as_written() {
    let mut context = context();
    declare(&mut context, "a", 7);
    let first = declare(&mut context, "b", 2);
    context.attempt(&[named("user")]);

    assert!(context.witness_unfinished(&named("Show"), &WitnessKey::from([HeadKey::Nat]), None));
    assert_eq!(needed(&mut context), BTreeSet::from([first]));
}

/// A part is asked after its declaration, and a goal after the witness it found, reading nothing of the concept it is keyed under. Whether a witness is declared at a key and whether lemmas are on offer are asked of the unit as it stands, whatever has finished.
#[test]
fn a_question_waits_for_what_its_answer_read() {
    let [read, concept, witness] = ["read", "Show", "shown"].map(named);
    let key = WitnessKey::from([HeadKey::Nat]);
    let found = |found| (Question::Witness(concept, key), Answered::Witness(found));

    for ((question, answered), awaited) in [
        ((Question::Signature(read), Answered::Part), Some(read)),
        ((Question::Body(read), Answered::Part), Some(read)),
        ((Question::Concept(concept), Answered::Part), Some(concept)),
        ((Question::Laws(read), Answered::Part), Some(read)),
        (found(Some(witness)), Some(witness)),
        (found(None), None),
        (
            (
                Question::WitnessDeclared(concept, key),
                Answered::Whether(true),
            ),
            None,
        ),
        ((Question::Lemmas, Answered::Whether(true)), None),
    ] {
        assert_eq!(
            question.awaited(&answered),
            awaited.as_ref(),
            "{question:?}"
        );
    }
}

/// A refused or withheld witness leaves its key poisoned whether or not it had registered, declared there still, and a finished one leaves it to the table.
#[test]
fn a_withdrawn_witness_poisons_the_key_it_is_spelled_at() {
    let mut context = context();
    let show = named("Show");
    let key = WitnessKey::from([HeadKey::Nat]);
    let refused = declare(&mut context, "w", 0);

    context.withdraw_declared_witness(&refused);

    assert!(context.is_poisoned_witness(&show, &key));
    assert!(context.witness_declared(&show, &key));

    let mut context = self::context();
    let kept = declare(&mut context, "w", 0);
    context.finish(&[kept]);

    assert!(!context.is_poisoned_witness(&show, &key));
    assert!(!context.witness_declared(&show, &key));
}

/// A survey of the keys a concept's witnesses stand under lists a refused witness's as it listed it before the refusal, so a report that reads it says the same wherever the refused witness is written.
#[test]
fn a_withdrawn_witness_is_listed_at_its_key_still() {
    let mut context = context();
    let show = named("Show");
    let refused = declare(&mut context, "w", 0);
    let listed = context.witness_keys(&show);

    context.withdraw_declared_witness(&refused);

    assert_eq!(context.witness_keys(&show), listed);
    assert_eq!(listed.len(), 1);
}

/// A name no declaration of the unit writes is another unit's, and is applied wherever it is in scope, before the unit's own are offered as after.
#[test]
fn a_proof_applies_another_units_name_wherever_it_is_in_scope() {
    let mut context = context();
    let [_, b] = unit_of_two(&mut context);
    let lemma = named("lemma");
    context.enter_item(Some(b));

    assert!(!context.proof_may_apply(&lemma));
    context.define_declaring(
        &lemma,
        &Term::type_ground(),
        &Term::type_ground(),
        &DefinitionKind::Authored,
    );
    assert!(context.proof_may_apply(&lemma));
    assert!(context.take_needs().is_empty());
}

#[test]
fn a_forgotten_declaration_is_bound_nowhere() {
    let mut context = context();
    let name = Global::Authored(Authored::from(["gone"]));
    context.define_declaring(
        &name,
        &Term::type_ground(),
        &Term::type_ground(),
        &DefinitionKind::Authored,
    );

    context.forget(&name);

    assert!(context.declared_type(&name).is_none());
    assert!(context.declaration_body(&name).is_none());
}
