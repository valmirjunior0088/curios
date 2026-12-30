//! An attempt and its rollback: what a state set aside keeps, what is minted, what an oracle records, and the reducts and memos a rollback clears or keeps.

use {
    crate::context::test_support::*,
    crate::*,
    curios_common::{Authored, Plicity, Qualifier},
    curios_core::{
        Build, CalleeId, ConceptDecl, DefinitionKind, Free, Global, GroundSort, HeadKey, Intrinsic,
        Level, MetavarId, Nat, One, Quality, Scope, Sort, StructDecl, Subterm, Telescope, Term,
        UniverseConstraintOrigin, UniverseContext, UniverseMetaId, UniverseRole, Universes,
        WitnessKey, WitnessOrigin,
    },
    curios_surface::{Lowered, Minted, Mints, WrittenPlace, embed},
    std::{collections::BTreeSet, rc::Rc},
};

/// Register `concept`, of one parameter, with no method and no superclass.
fn register_show(context: &mut Context, concept: &Global, parameter: Free) {
    context
        .register_struct(
            concept,
            StructDecl {
                universe_context: UniverseContext::default(),
                arity: Telescope::build([(parameter, Term::type_ground())], Telescope::done(())),
                result_sort: GroundSort::Type(Level::zero()),
                rep_public: true,
                polarities: Vec::new(),
                variances: Vec::new(),
            },
        )
        .expect("a name is registered once");
    context
        .register_concept(concept, ConceptDecl { supers: Vec::new() })
        .expect("a name is registered once");
}

#[test]
fn universe_dependencies_of_a_solved_meta_follow_only_its_materialized_solution() {
    let mut context = context();
    let result = UniverseMetaId(0);
    let telescope = UniverseMetaId(1);
    let solution = UniverseMetaId(2);

    let x = context.fresh(Some("x"));
    context.birth_metavar(
        MetavarId(0),
        vec![(x, Term::type_at(Level::meta(telescope)))],
        Term::type_at(Level::meta(result)),
    );
    context.solve_metavar(MetavarId(0), Term::type_at(Level::meta(solution)));

    assert_eq!(context.universe_metas_in(&Term::hole(0)), [solution].into());
}

/// An attempt that ends in an error leaves nothing it solved and no scope open, though its answer would have stood: a `?` is a way out as any other is.
#[test]
fn an_attempt_that_ends_in_an_error_leaves_nothing_behind_it() {
    let solved = |ends: Result<(), ()>| {
        let mut context = context();
        context.birth_metavar(
            MetavarId(0),
            Vec::new(),
            Term::intrinsic(Intrinsic::NatType),
        );
        let answered = context.kept_where(
            |context| {
                let zero = Term::intrinsic(Intrinsic::Nat(Nat::new(0usize)));
                context.solve_metavar(MetavarId(0), zero);

                ends
            },
            |_| true,
        );
        assert_eq!(answered, ends, "the attempt's own answer is handed back");
        assert_eq!(
            context.universes().open_scopes(),
            0,
            "the attempt closed what it opened"
        );

        context.metavar_solution(MetavarId(0)).is_some()
    };

    assert!(solved(Ok(())));
    assert!(!solved(Err(())));
}

/// A rolled-back bracket withdraws the terms it recorded with their types, and what was recorded before it stands: a term settled inside belonged to a candidate that is discarded.
#[test]
fn a_rollback_forgets_the_terms_settled_inside_it() {
    let mut context = context();
    let nat = Term::intrinsic(Intrinsic::NatType);
    let literal = |n: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(n)));
    context.record_checked(&literal(0), &nat);

    let mark = context.solution_mark();
    // The type a candidate's subterm settled at, while the metavariable standing for it was solved.
    context.record_checked(&literal(1), &Term::hole(0));
    context.rollback_solutions(mark);
    context.end_solutions(mark);

    let recorded = context.split_checked(0);
    assert_eq!(recorded.len(), 1);
    assert_eq!(recorded[0].0, literal(0));
}

#[test]
fn universe_dependencies_of_an_unsolved_meta_keep_its_birth_context() {
    let mut context = context();
    let result = UniverseMetaId(0);
    let telescope = UniverseMetaId(1);

    let x = context.fresh(Some("x"));
    context.birth_metavar(
        MetavarId(0),
        vec![(x, Term::type_at(Level::meta(telescope)))],
        Term::type_at(Level::meta(result)),
    );

    assert_eq!(
        context.universe_metas_in(&Term::hole(0)),
        [result, telescope].into()
    );
}

/// A declaration's state starts above what its own lowering minted, so the identities it mints are the ones it would mint elaborated alone, whatever was elaborated before it.
#[test]
fn an_attempt_mints_above_what_its_own_declaration_lowered() {
    let mut context = context();
    let [a, b] = unit_of_two(&mut context);
    let lowered = |binders| Mints {
        binders,
        ..Mints::default()
    };
    let mut seeded = Minted {
        entry: lowered(9),
        ..Minted::default()
    };
    seeded.declare(&Rc::new(lowered(2)), [a]);
    seeded.declare(&Rc::new(lowered(5)), [b]);
    context.seed(&Rc::new(seeded));
    let minted = |context: &mut Context, names: &[Global]| {
        context.attempt(names);
        [context.fresh(None), context.fresh(None)]
    };

    let alone = minted(&mut context, &[b]);
    let [in_a, _] = minted(&mut context, &[a]);
    let [in_entry, _] = minted(&mut context, &[]);

    assert_eq!(alone, [Free::local(5, None), Free::local(6, None)]);
    assert_eq!(in_a, Free::local(2, None));
    assert_eq!(in_entry, Free::local(9, None));
    assert_eq!(minted(&mut context, &[b]), alone);
}

/// A state set aside takes what its attempt solved with it, and holds it wherever it is put back: the next attempt mints the same identity and reads nothing of it.
#[test]
fn a_state_set_aside_keeps_what_its_attempt_solved() {
    let mut context = context();
    context.attempt(&[]);
    context.birth_metavar(
        MetavarId(0),
        Vec::new(),
        Term::intrinsic(Intrinsic::NatType),
    );
    context.solve_metavar(
        MetavarId(0),
        Term::intrinsic(Intrinsic::Nat(Nat::new(1usize))),
    );

    let state = context.set_aside();
    context.attempt(&[]);

    assert!(context.metavar_solution(MetavarId(0)).is_none());
    assert!(context.within(state, |context| {
        context.metavar_solution(MetavarId(0)).is_some()
    }));
    assert!(context.metavar_solution(MetavarId(0)).is_none());
}

/// A metavariable born at an id the counter has not reached is never minted again: the next fresh id lies past it. A fixture states its metavariables that way, and a mint landing on one births a second metavariable over its record — which is how a candidate's re-validation, minting while it checks, would replace a test's solved hole with its own.
#[test]
fn a_metavariable_born_ahead_of_the_counter_is_never_minted_again() {
    let mut context = context();
    context.birth_metavar(MetavarId(3), Vec::new(), Term::type_ground());

    let minted = context.mint_metavar();

    assert!(minted.0 > 3, "minted ?{} at or below a born id", minted.0);
}

/// Inside an oracle bracket, a term whose elaboration writes is elaborated once and answered from the bracket's table after: the verdict is all an oracle hands back, and a second run would repeat the first one's writes and reach it again. Outside a bracket nothing is remembered, and each ask runs — the control.
#[test]
fn an_oracle_elaborates_a_term_that_writes_once() {
    let mut context = context();
    let term = Term::intrinsic(Intrinsic::nat_add(nat(), nat()));
    let elaborate_writing = |context: &mut Context, runs: &mut usize| {
        context
            .get_or_init_elaborated(&embed(&term), None, |context| {
                *runs += 1;
                let hole = context.mint_metavar();
                context.birth_metavar(hole, Vec::new(), nat());
                Ok::<_, ()>((term.clone(), Term::type_ground()))
            })
            .expect("the run succeeds");
    };

    let mut outside = 0;
    elaborate_writing(&mut context, &mut outside);
    elaborate_writing(&mut context, &mut outside);
    let inside = context.with_oracle(|context| {
        let mut inside = 0;
        elaborate_writing(context, &mut inside);
        elaborate_writing(context, &mut inside);
        Ok(inside)
    });

    assert_eq!(outside, 2);
    assert_eq!(inside.unwrap(), 1);
}

/// Inside an oracle bracket a term that names no local is elaborated once an occurrence while its answer waits on a metavariable nothing has solved, which each occurrence's own surroundings decide, and once where what its answer holds is solved.
#[test]
fn an_oracle_elaborates_a_term_again_where_its_answer_is_open() {
    let mut context = context();
    let term = Term::intrinsic(Intrinsic::nat_add(nat(), nat()));
    let elaborate = |context: &mut Context, solution: Option<Term>, runs: &mut usize| {
        context
            .get_or_init_elaborated(&embed(&term), None, |context| {
                *runs += 1;
                let hole = context.mint_metavar();
                context.birth_metavar(hole, Vec::new(), Term::type_ground());
                if let Some(solution) = solution {
                    context.solve_metavar(hole, solution);
                }
                Ok::<_, ()>((term.clone(), Term::hole(hole)))
            })
            .expect("the run succeeds")
    };

    let runs = context.with_oracle(|context| {
        let (mut open, mut solved) = (0, 0);
        let (_, one) = elaborate(context, None, &mut open);
        let (_, another) = elaborate(context, None, &mut open);
        assert_ne!(
            one, another,
            "each occurrence has a metavariable of its own"
        );
        elaborate(context, Some(nat()), &mut solved);
        elaborate(context, Some(nat()), &mut solved);
        Ok((open, solved))
    });

    assert_eq!(runs.unwrap(), (2, 1));
}

/// Inside an oracle bracket a term that names a local is elaborated once where its answer holds no metavariable, and once an occurrence where it holds one its run left open: a metavariable is born under the binders its run opened, and another occurrence may stand outside one of them. A local given another type empties the table, so what read it at the type it had is asked again.
#[test]
fn an_oracle_elaborates_a_term_over_a_local_once_where_its_answer_is_settled() {
    let mut context = context();
    let local = context.fresh(None);
    context.assume(&local, &nat());
    let term = Term::intrinsic(Intrinsic::nat_add(
        Term::free_var(&local),
        Term::free_var(&local),
    ));
    let elaborate = |context: &mut Context, type_: Option<&Term>, runs: &mut usize| {
        context
            .get_or_init_elaborated(&embed(&term), None, |context| {
                *runs += 1;
                let hole = context.mint_metavar();
                context.birth_metavar(hole, Vec::new(), Term::type_ground());
                let type_ = type_.cloned().unwrap_or_else(|| Term::hole(hole));
                Ok::<_, ()>((term.clone(), type_))
            })
            .expect("the run succeeds");
    };

    let runs = context.with_oracle(|context| {
        let (mut settled, mut open, mut retyped) = (0, 0, 0);
        elaborate(context, None, &mut open);
        elaborate(context, None, &mut open);
        elaborate(context, Some(&nat()), &mut settled);
        elaborate(context, Some(&nat()), &mut settled);
        context.assume_all(vec![(local, Term::intrinsic(Intrinsic::IntType))]);
        elaborate(context, Some(&nat()), &mut retyped);
        Ok((settled, open, retyped))
    });

    assert_eq!(runs.unwrap(), (1, 2, 1));
}

/// Inside an oracle bracket an answer that leaves open what stood open before it, of a term over that metavariable or of one over a local whose type holds it, is given to every occurrence, and is asked again once a solution has landed.
#[test]
fn an_oracle_elaborates_a_term_over_what_stood_open_once_until_a_solution_lands() {
    let mut context = context();
    let hole = context.mint_metavar();
    context.birth_metavar(hole, Vec::new(), Term::type_ground());
    let local = context.fresh(None);
    context.assume(&local, &Term::hole(hole));

    for term in [Term::hole(hole), Term::free_var(&local)] {
        let term = Term::intrinsic(Intrinsic::NatMul(term.clone(), term));
        let elaborate = |context: &mut Context, runs: &mut usize| {
            context
                .get_or_init_elaborated(&embed(&term), None, |_| {
                    *runs += 1;
                    Ok::<_, ()>((term.clone(), Term::hole(hole)))
                })
                .expect("the run succeeds");
        };
        let runs = context.asking(|context| {
            let (mut open, mut solved) = (0, 0);
            elaborate(context, &mut open);
            elaborate(context, &mut open);
            context.solve_metavar(hole, nat());
            elaborate(context, &mut solved);
            elaborate(context, &mut solved);
            Ok((open, solved))
        });

        assert_eq!(runs.unwrap(), (1, 1), "{term:?}");
    }
}

/// Inside an oracle bracket a term whose run leaves a problem waiting is elaborated at each occurrence, its answer open or not: a rollback could withdraw the problem and leave the answer.
#[test]
fn an_oracle_elaborates_a_term_again_where_its_run_left_a_problem_waiting() {
    let mut context = context();
    let hole = context.mint_metavar();
    context.birth_metavar(hole, Vec::new(), Term::type_ground());

    for type_ in [Term::hole(hole), nat()] {
        let term = Term::intrinsic(Intrinsic::nat_add(nat(), nat()));
        let mut runs = 0;
        let mut elaborate = |context: &mut Context| {
            context
                .get_or_init_elaborated(&embed(&term), None, |context| {
                    runs += 1;
                    let bound = ParkedWork::Discharge {
                        slot: hole,
                        bound: Term::hole(hole),
                        at: BoundAt::Argument,
                    };
                    context.park(bound, embed(&term));
                    Ok::<_, ()>((term.clone(), type_.clone()))
                })
                .expect("the run succeeds");
        };
        let undecided = context.with_oracle(|context| {
            elaborate(context);
            elaborate(context);
            Ok(())
        });

        assert!(undecided.is_err_and(|error| error.is_undecided()));
        assert_eq!(runs, 2);
    }
}

/// Inside an oracle bracket the type of a record over two open sorts is read again once one of them is decided, no metavariable of a term being solved with it: over two types that wait to be solved, and over two locals. Undecided, it is read once.
#[test]
fn an_oracle_reads_a_record_again_once_a_sort_it_is_sized_by_is_decided() {
    let mut context = context();
    let sorts = [(); 2].map(|()| context.universes_mut().fresh_sort());
    let Subterm::Sort(Sort { quality: first, .. }) = &*sorts[0] else {
        panic!("a fresh sort is one");
    };
    let holes = [(); 2].map(|()| context.mint_metavar());
    let locals = [(); 2].map(|()| context.fresh(None));
    for ((hole, local), sort) in holes.iter().zip(&locals).zip(&sorts) {
        context.birth_metavar(*hole, Vec::new(), sort.clone());
        context.assume(local, sort);
    }

    for fields in [
        holes.map(Term::hole),
        [Term::free_var(&locals[0]), Term::free_var(&locals[1])],
    ] {
        let [this, that] = fields;
        let labels = [(); 2].map(|()| context.fresh(None));
        let record = embed(&Term::tuple_type([(labels[0], this), (labels[1], that)]));
        let read = |context: &mut Context| {
            elaborate(context, &record, Mode::Infer).map(|(_, type_)| type_)
        };
        let [once, again, decided] = context
            .asking(|context| {
                let once = read(context)?;
                let again = read(context)?;
                context
                    .universes_mut()
                    .unify_qualities(*first, Quality::Prop, None);

                Ok([once, again, read(context)?])
            })
            .expect("the record is read");

        assert_eq!(once, again);
        assert_ne!(again, decided);
    }
}

/// A witness goal whose key is still a metavariable waits for it: posed inside an oracle it goes with the oracle, whose question is undecided, so nothing is left parked to be answered against solutions the rollback took back. Outside every oracle the same goal stands parked.
#[test]
fn a_witness_goal_on_a_flexible_key_leaves_an_oracle_undecided_and_parks_outside_it() {
    let mut context = context();
    let key = MetavarId(0);
    let slot = MetavarId(1);
    context.birth_metavar(key, Vec::<(Free, Term)>::new(), Term::type_ground());
    context.birth_metavar(slot, Vec::<(Free, Term)>::new(), Term::hole(key));
    let provenance = WitnessOrigin {
        func: CalleeId::Anonymous,
        role: None,
    };
    let origin = Term::hole(slot);
    let pose = |context: &mut Context| {
        resolve_witness_goal(
            context,
            slot,
            &Term::hole(key),
            provenance.clone(),
            &embed(&origin),
        )
    };

    let inside = context.asking(pose);

    assert!(inside.is_err_and(|error| error.is_undecided()));
    assert_eq!(context.parked_len(), 0);
    pose(&mut context).expect("a goal on a flexible key parks outside an oracle");
    assert_eq!(context.parked_len(), 1);
}

/// A witness found with a bound of its own that still waits leaves an answer not yet known, as a goal on a flexible key does: `Show(List(t))` stands under `P(t)`, and is asked for at a list of lists, whose element is a metavariable. Inside an oracle the bound goes with the oracle, whose question is undecided, and outside one it stands parked.
#[test]
fn a_witness_whose_bound_waits_leaves_an_oracle_undecided_and_parks_outside_it() {
    let mut context = context();
    let concept = named("Show");
    let [element, proof, parameter, decided] =
        ["t", "ok", "A", "P"].map(|name| context.fresh(Some(name)));
    let list = |of: Term| Term::intrinsic(Intrinsic::list_type(of));
    let shown = |of: Term| Term::struct_type(concept, [list(of)]);
    register_show(&mut context, &concept, parameter);
    let bound = Term::apply(Term::free_var(&decided), [Term::free_var(&element)]);
    let signature = Term::func_type_marked(
        [
            (Plicity::Implicit, element, Term::type_ground()),
            (Plicity::Implicit, proof, bound),
        ],
        shown(Term::free_var(&element)),
    );
    let witness = Witness {
        name: named("show"),
        module: Qualifier::empty(),
        universe_context: UniverseContext::empty(),
        signature,
    };
    assert!(
        context
            .insert_witness(concept, WitnessKey::from([HeadKey::List]), witness)
            .is_none()
    );
    let family = Term::func_type([(context.fresh(None), Term::type_ground())], Term::prop());
    context.assume(&decided, &family);
    let blank = MetavarId(0);
    context.birth_metavar(blank, Vec::<(Free, Term)>::new(), Term::type_ground());
    let goal = shown(list(Term::hole(blank)));
    let found = |context: &mut Context| {
        matches!(
            resolve_witness(context, &goal, None, &embed(&goal)),
            Ok(Resolution::Solved(_))
        )
    };

    let inside = context.asking(|context| Ok(found(context)));

    assert!(inside.is_err_and(|error| error.is_undecided()));
    assert_eq!(context.parked_len(), 0);
    assert!(found(&mut context));
    assert_eq!(context.parked_len(), 1);
}

/// A witness that matches and whose own premise no witness answers is refused with the match undone, by both of the search's entries: `Show(List(Nat))` where lists show their elements and `Nat` has no `Show`.
#[test]
fn a_witness_whose_premise_has_none_leaves_nothing_behind_it() {
    let mut context = context();
    let concept = named("Show");
    let [element, shown, parameter] = ["t", "s", "A"].map(|name| context.fresh(Some(name)));
    let list = |of: Term| Term::intrinsic(Intrinsic::list_type(of));
    let show = |of: Term| Term::struct_type(concept, [of]);
    register_show(&mut context, &concept, parameter);
    let signature = Term::func_type_marked(
        [
            (Plicity::Implicit, element, Term::type_ground()),
            (Plicity::Witness, shown, show(Term::free_var(&element))),
        ],
        show(list(Term::free_var(&element))),
    );
    let witness = Witness {
        name: named("show"),
        module: Qualifier::empty(),
        universe_context: UniverseContext::empty(),
        signature,
    };
    assert!(
        context
            .insert_witness(concept, WitnessKey::from([HeadKey::List]), witness)
            .is_none()
    );
    let goal = show(list(Term::intrinsic(Intrinsic::NatType)));
    let slot = MetavarId(0);
    context.birth_metavar(slot, Vec::<(Free, Term)>::new(), goal.clone());
    let provenance = WitnessOrigin {
        func: CalleeId::Anonymous,
        role: None,
    };

    let found = resolve_witness(&mut context, &goal, None, &embed(&goal));
    assert!(found.is_err());
    assert_eq!(context.solutions_committed(), 0);

    let answered = resolve_witness_goal(&mut context, slot, &goal, provenance, &embed(&goal));
    assert!(answered.is_err());
    assert_eq!(context.solutions_committed(), 0);
    assert_eq!(context.universes().open_scopes(), 0);
}

/// A rollback invalidates what can rest on what it undid. One that unwound nothing keeps the cached reducts — a witness probe rolls back after every trial, and a clear at each would throw away the reducts the next node needs — and one that unwound a solution keeps what was filed before its mark, which read nothing it unwound, and drops what was filed since, which may have read what it unwound.
#[test]
fn a_rollback_keeps_the_reducts_filed_before_its_mark() {
    let mut context = context();
    let literal = |n: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(n)));
    let sum = Term::intrinsic(Intrinsic::nat_add(literal(1), literal(2)));
    context.reduce(sum.clone(), &literal(3));

    let mark = context.solution_mark();
    context.rollback_solutions(mark);
    context.end_solutions(mark);
    assert_eq!(context.cached_reduced(&sum), Some(literal(3)));

    let mark = context.solution_mark();
    context.birth_metavar(MetavarId(0), Vec::new(), nat());
    context.solve_metavar(MetavarId(0), literal(0));
    let since = Term::intrinsic(Intrinsic::nat_add(literal(2), literal(2)));
    context.reduce(since.clone(), &literal(4));
    context.rollback_solutions(mark);
    context.end_solutions(mark);
    assert_eq!(context.cached_reduced(&sum), Some(literal(3)));
    assert_eq!(context.cached_reduced(&since), None);
}

/// What the closed machine answered before a mark is kept by a rollback to it, as a reduct is: a doubling run again after one spends nothing on what it was worth. A run between the two takes the machine's answers with it, that one's own and all.
#[test]
fn a_rollback_keeps_what_closed_runs_answered_before_its_mark() {
    let literal = |n: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(n)));
    let sum = |of: usize| {
        (0..64).fold(literal(of), |sum, _| {
            Term::intrinsic(Intrinsic::nat_add(sum, literal(1)))
        })
    };
    let answered = |context: &mut Context, inside: bool| {
        let first = sum(0);
        reduce(context, first.clone()).expect("reduces");
        let filed = context.closed_memo_mut().filed();
        assert!(filed > 0, "a closed sum is the machine's");

        let mark = context.solution_mark();
        context.birth_metavar(MetavarId(0), Vec::new(), nat());
        context.solve_metavar(MetavarId(0), literal(0));
        if inside {
            reduce(context, sum(1)).expect("reduces");
        }
        context.rollback_solutions(mark);
        context.end_solutions(mark);

        // Asked over a term nothing remembers whole, so what is spent is what the machine has forgotten of its operand.
        let before = context.consumed().units();
        let over = Term::intrinsic(Intrinsic::nat_add(first, literal(5)));
        reduce(context, over).expect("reduces");
        context.consumed().units() - before
    };

    let kept = answered(&mut context(), false);
    let forgotten = answered(&mut context(), true);
    assert!(
        kept * 4 < forgotten,
        "a rollback nothing ran in costs {kept} units after it, and one a run stood in {forgotten}"
    );
}

/// A reduct is remembered for the declaration that computed it and no longer. A hit on it is free, so an entry that outlived its declaration would let the declarations compiled first decide what a later one can afford.
#[test]
fn a_closed_reduct_does_not_outlive_its_declaration() {
    let mut context = context();
    let literal = |n: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(n)));
    let sum = Term::intrinsic(Intrinsic::nat_add(literal(1), literal(2)));
    context.reduce(sum.clone(), &literal(3));
    assert_eq!(context.cached_reduced(&sum), Some(literal(3)));

    context.restore_budget();
    assert_eq!(context.cached_reduced(&sum), None);
}

/// What a declaration spends does not depend on what the declarations before it reduced. The first declaration here reduces a definition's body and then the definition's name, and the second reduces the name again: the second spends exactly what reducing it costs a context that reduced nothing before it — `curios-cert`'s test of the same name, put to the elaborator.
#[test]
fn what_a_declaration_spends_does_not_depend_on_what_was_reduced_before_it() {
    let literal = |n: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(n)));
    let chain = Global::Authored(Authored::from(["chain"]));
    let body = (0..64).fold(literal(0), |sum, _| {
        Term::intrinsic(Intrinsic::nat_add(sum, literal(1)))
    });
    let occurrence = Term::instance(chain, Universes::default());
    let defining = || {
        let mut context = context();
        context.define_declaration(&chain, &body, &DefinitionKind::Authored);
        context
    };
    let spent = |context: &mut Context, term: Term| {
        let before = context.consumed().units();
        reduce(context, term).expect("reduces");
        context.consumed().units() - before
    };

    let alone = spent(&mut defining(), occurrence.clone());

    let mut after = defining();
    spent(&mut after, body.clone());
    spent(&mut after, occurrence.clone());
    after.restore_budget();
    let again = spent(&mut after, occurrence);

    assert!(alone > 1, "reducing the name reduces its body");
    assert_eq!(
        again, alone,
        "the name costs what it costs a context that reduced nothing first"
    );
}

#[test]
fn a_proof_credits_the_written_binder_a_local_was_opened_from_and_a_rollback_withdraws_it() {
    let mut context = context();
    let declaration = Global::Authored(Authored::from(["f"]));
    context.enter_item(Some(declaration));
    // A scope over a binder the lowering wrote third among the declaration's, whose label carries that place.
    let written = Free::local(0, Some("p"));
    let scope = Scope::close(
        One,
        &[&(written, WrittenPlace(Some(2)))],
        Lowered::free_var(&written),
    );
    let opened = context.fresh_from(scope.label(0));
    let unrelated = context.fresh(Some("q"));

    let mark = context.solution_mark();
    context.credit(&Term::free_var(&opened));
    context.rollback_solutions(mark);
    context.end_solutions(mark);
    assert!(
        context.credited().is_empty(),
        "a proof written inside what is rolled back reads nothing that stands"
    );

    context.credit(&Term::free_var(&opened));
    context.credit(&Term::free_var(&unrelated));
    assert_eq!(context.credited(), BTreeSet::from([(Some(declaration), 2)]));
}

/// An elaboration is remembered by the reduction it ran under, in an oracle's table: a run under plain reduction, which asks the elaborator's conversion nothing, is not answered from what a judgment's run remembered, nor a judgment's from plain reduction's. A judgment's run may rest on a fold or an equation its conversion decided, which plain reduction refuses.
#[test]
fn an_elaboration_is_remembered_by_the_reduction_it_ran_under() {
    let mut context = context();
    let term = Term::intrinsic(Intrinsic::NatMul(nat(), nat()));
    let elaborate = |context: &mut Context, runs: &mut usize| {
        context
            .get_or_init_elaborated(&embed(&term), None, |_| {
                *runs += 1;
                Ok::<_, ()>((term.clone(), Term::type_ground()))
            })
            .expect("the run succeeds");
    };

    // A judgment's run, plain reduction's twice, and a judgment's again: one run each where each keeps its own.
    let runs = context.with_oracle(|context| {
        let (mut judged, mut plain) = (0, 0);
        elaborate(context, &mut judged);
        context.plainly(|context| {
            elaborate(context, &mut plain);
            elaborate(context, &mut plain);
        });
        elaborate(context, &mut judged);
        Ok((judged, plain))
    });

    assert_eq!(runs.unwrap(), (1, 1));
}

/// A sort is remembered by the reduction that read it, as an elaboration is: what plain reduction classified is not answered where a judgment asks, nor a judgment's where plain reduction does.
#[test]
fn a_sort_is_remembered_by_the_reduction_that_read_it() {
    let mut context = context();
    let read = Term::intrinsic(Intrinsic::BoolType);
    let judged = Term::prop();

    context
        .plainly(|context| sort_of(context, &read))
        .expect("classifies");
    assert!(context.cached_sort(&read).is_none());
    assert!(
        context
            .plainly(|context| context.cached_sort(&read))
            .is_some()
    );

    sort_of(&mut context, &judged).expect("classifies");
    assert!(
        context
            .plainly(|context| context.cached_sort(&judged))
            .is_none()
    );
    assert!(context.cached_sort(&judged).is_some());
}

/// A rollback that withdrew level constraints clears the reducts where a judgment's reduction put a question to conversion inside the scope, and only there. A question is answered on the constraints that stand, so a reduct taken inside may rest on one the rollback withdraws; a scope that asked nothing leaves the reducts alone, no rule of reduction reading a level. A reduct over a term that names no local is kept either way: reduction asks conversion nothing about one.
#[test]
fn a_rollback_that_withdrew_a_level_constraint_clears_what_a_question_may_rest_on() {
    let mut context = context();
    let literal = |n: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(n)));
    let x = context.fresh(Some("x"));
    context.assume(&x, &nat());
    let sum = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&x), literal(2)));
    let closed = Term::intrinsic(Intrinsic::nat_add(literal(1), literal(2)));
    context.reduce(closed.clone(), &literal(3));
    let this = Level::meta(context.universes_mut().fresh(UniverseRole::Flexible, None));
    let that = Level::meta(context.universes_mut().fresh(UniverseRole::Flexible, None));
    let equate = |context: &mut Context| {
        context
            .universes_mut()
            .add_eq(
                this.clone(),
                that.clone(),
                UniverseConstraintOrigin::Converted,
            )
            .expect("two fresh levels may be one");
    };

    context.reduce(sum.clone(), &sum);
    let mark = context.solution_mark();
    equate(&mut context);
    context.rollback_solutions(mark);
    context.end_solutions(mark);
    assert_eq!(
        context.cached_reduced(&sum),
        Some(sum.clone()),
        "no question was asked inside the scope"
    );

    let mark = context.solution_mark();
    equate(&mut context);
    context.note_question();
    context.rollback_solutions(mark);
    context.end_solutions(mark);
    assert_eq!(context.cached_reduced(&sum), None);
    assert_eq!(context.cached_reduced(&closed), Some(literal(3)));
}

/// Two calls refused one instance are refused it for what the solver holds of their levels or their sorts, so a call left standing for it rests on that as one answered rests on the equations: what was reduced inside the scope goes with what kept the two apart.
#[test]
fn a_rollback_that_withdrew_what_kept_two_instances_apart_clears_what_was_left_standing() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    context.assume(&x, &nat());
    let two = Term::intrinsic(Intrinsic::Nat(Nat::new(2usize)));
    let sum = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&x), two));
    let [low, high] =
        [(); 2].map(|()| Level::meta(context.universes_mut().fresh(UniverseRole::Flexible, None)));
    let sort = context.universes_mut().fresh_sort();
    let Subterm::Sort(Sort { quality: open, .. }) = &*sort else {
        panic!("a sort is made a sort: {sort:?}");
    };
    let open = *open;

    for by_sorts in [false, true] {
        let mark = context.solution_mark();
        let (this, that) = match by_sorts {
            true => {
                let solved = context
                    .universes_mut()
                    .unify_qualities(open, Quality::Prop, None);
                assert!(solved, "an open sort may be `Prop`");

                (
                    Term::sort_at(open, low.clone()),
                    Term::sort_at(Quality::Type, low.clone()),
                )
            }
            false => {
                context
                    .universes_mut()
                    .add_leq(
                        low.succ().expect("a level has one above it"),
                        high.clone(),
                        UniverseConstraintOrigin::Converted,
                    )
                    .expect("one fresh level may be below another");

                (Term::type_at(low.clone()), Term::type_at(high.clone()))
            }
        };
        assert_eq!(hold_at_one_instance(&mut context, &this, &that), Ok(false));
        context.reduce(sum.clone(), &sum);
        context.rollback_solutions(mark);
        context.end_solutions(mark);

        assert_eq!(context.cached_reduced(&sum), None, "by sorts: {by_sorts}");
        assert_eq!(
            hold_at_one_instance(&mut context, &this, &that),
            Ok(true),
            "by sorts: {by_sorts}"
        );
    }
}

/// Whether a binder is a proof is read off its type under the solutions in force, so an answer is kept as a reduct is: a rollback that unwound nothing keeps it, and one that unwound a solution keeps what was filed before its mark and drops what was filed since, which may have read the solution and is asked again.
#[test]
fn a_rollback_keeps_the_proof_binders_asked_before_its_mark() {
    let mut context = context();
    let literal = |n: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(n)));
    let (before, since) = (context.fresh(Some("before")), context.fresh(Some("since")));
    context.remember_proof(before, true);

    let mark = context.solution_mark();
    context.rollback_solutions(mark);
    context.end_solutions(mark);
    assert_eq!(context.cached_proof(&before), Some(true));

    let mark = context.solution_mark();
    context.birth_metavar(MetavarId(0), Vec::new(), nat());
    context.solve_metavar(MetavarId(0), literal(0));
    context.remember_proof(since, true);
    context.rollback_solutions(mark);
    context.end_solutions(mark);
    assert_eq!(context.cached_proof(&before), Some(true));
    assert_eq!(context.cached_proof(&since), None);
}
