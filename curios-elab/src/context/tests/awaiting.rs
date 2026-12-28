//! Which term awaits a metavariable: where the relation is written, where it moves, and that it ends with the term.

use {
    crate::context::test_support::park_bound,
    crate::*,
    curios_common::test_support::*,
    curios_core::{
        Build, CalleeId, Free, Intrinsic, Mention, MetavarId, Nat, Term, WitnessOrigin, WitnessRole,
    },
    curios_surface::{Lowered, LoweredNumLit, Matrix, embed},
    std::collections::BTreeSet,
};

fn context() -> Context<'static> {
    Context::with_default_budget(SYNTAX)
}

fn birth(context: &mut Context, id: usize) {
    context.birth_metavar(
        MetavarId(id),
        Vec::<(Free, Term)>::new(),
        Term::type_ground(),
    );
}

fn awaited(context: &Context, id: usize) -> bool {
    context.awaits_any(&Term::hole(id))
}

/// Where a fixture's witness goal says it came from.
fn premise() -> WitnessOrigin {
    WitnessOrigin {
        func: CalleeId::Function(Mention::Local(Free::local(0, None))),
        role: Some(WitnessRole::Premise(0)),
    }
}

/// A check parked on a type that mentions each of `ids`, so that the problem watches them together.
fn park_on(context: &mut Context, ids: &[usize]) {
    let literal = Term::intrinsic(Intrinsic::Nat(Nat::new(0usize)));
    let expected = Term::tuple(ids.iter().map(|id| Term::hole(*id)).collect::<Vec<_>>());
    let (placeholder, _) = context.fresh_placeholder(expected.clone(), None);
    context.park(
        ParkedWork::Checking {
            term: embed(&literal),
            expected: Expectation::own(expected),
            placeholder,
        },
        embed(&literal),
    );
}

#[test]
fn a_metavariable_is_awaited_by_the_term_it_is_born_in_until_that_term_completes() {
    let mut context = context();
    birth(&mut context, 0);

    context
        .awaiting(|context| {
            birth(context, 1);
            assert!(awaited(context, 1));
            assert!(!awaited(context, 0), "born outside any term");
            Ok(())
        })
        .unwrap();

    assert!(!awaited(&context, 1), "its term has completed");
}

// The inner term's metavariable is held to the outer's by the solution that mentions it, so the outer term awaits it once the inner has completed; one no solution mentions ends with its term.
#[test]
fn a_solution_hands_what_it_mentions_to_the_outer_term() {
    let mut context = context();

    context
        .awaiting(|context| {
            birth(context, 0);
            context.awaiting(|context| {
                birth(context, 1);
                birth(context, 2);
                context.solve_metavar(MetavarId(0), Term::tuple(vec![Term::hole(1)]));
                Ok(())
            })?;
            assert!(
                awaited(context, 1),
                "held to the outer term's by a solution"
            );
            assert!(!awaited(context, 2), "held to nothing");
            Ok(())
        })
        .unwrap();

    assert!(!awaited(&context, 1));
}

#[test]
fn a_parked_problem_hands_what_it_watches_to_the_outer_term() {
    let mut context = context();

    context
        .awaiting(|context| {
            birth(context, 0);
            context.awaiting(|context| {
                birth(context, 1);
                park_on(context, &[0, 1]);
                Ok(())
            })?;
            assert!(awaited(context, 1));
            Ok(())
        })
        .unwrap();
}

// A link has no direction: a lambda's unannotated domain, born under no term, waits with the call's implicit its body holds it to.
#[test]
fn one_no_term_awaits_is_awaited_once_linked_to_one_a_term_does() {
    let mut context = context();
    birth(&mut context, 0);

    context
        .awaiting(|context| {
            birth(context, 1);
            park_on(context, &[0, 1]);
            assert!(awaited(context, 0));
            Ok(())
        })
        .unwrap();

    assert!(!awaited(&context, 0));
}

// The term an oracle reads is read inside its asker's, so a link between a metavariable of each leaves both to the asker's: the oracle's term completes first, and would leave them to none.
#[test]
fn a_metavariable_linked_inside_an_oracle_stays_with_the_term_that_asked() {
    let mut context = context();

    context
        .awaiting(|context| {
            context.awaiting(|context| {
                birth(context, 0);
                context.with_oracle(|context| {
                    context.awaiting(|context| {
                        birth(context, 1);
                        context.solve_metavar(MetavarId(1), Term::tuple(vec![Term::hole(0)]));
                        Ok(())
                    })
                })?;
                assert!(awaited(context, 0));
                Ok(())
            })
        })
        .unwrap();
}

#[test]
fn a_rollback_returns_a_metavariable_to_the_term_that_awaited_it() {
    let mut context = context();

    context
        .awaiting(|context| {
            birth(context, 0);
            context.awaiting(|context| {
                birth(context, 1);
                let mark = context.solution_mark();
                context.solve_metavar(MetavarId(0), Term::tuple(vec![Term::hole(1)]));
                context.rollback_solutions(mark);
                context.end_solutions(mark);
                Ok(())
            })?;
            assert!(
                !awaited(context, 1),
                "the solution that held it was unwound"
            );
            Ok(())
        })
        .unwrap();
}

// A wake finds a problem wherever a solution lands, inside terms that are not the problem's: what its retry mints is the awaiting term's that awaits what it watched, and no term's that happened to be read.
#[test]
fn a_retried_problem_reads_under_the_term_that_awaits_what_it_watched() {
    let mut context = context();

    context
        .awaiting(|context| {
            birth(context, 0);
            context.awaiting(|context| {
                context.retried_under(&BTreeSet::from([MetavarId(0)]), |context| {
                    birth(context, 1);
                });
                Ok(())
            })?;
            assert!(
                awaited(context, 1),
                "awaited by the term the problem is awaited by"
            );
            Ok(())
        })
        .unwrap();
}

#[test]
fn a_term_adopts_the_holes_it_reads_its_parts_against() {
    let mut context = context();
    birth(&mut context, 0);

    context
        .awaiting(|context| {
            context.adopt(&Term::hole(0));
            assert!(awaited(context, 0));
            Ok(())
        })
        .unwrap();

    assert!(!awaited(&context, 0));
}

// A metavariable re-expressed in another's context is solved to a stand-in, and a problem parked under the first's spelling waits on the stand-in: read by mention alone it would watch nothing, and nothing would wake it or await it.
#[test]
fn a_problem_waits_on_what_its_metavariables_were_solved_to() {
    let mut context = context();
    birth(&mut context, 0);
    birth(&mut context, 1);
    context.solve_metavar(MetavarId(0), Term::hole(1));
    park_on(&mut context, &[0]);

    context.solve_metavar(MetavarId(1), Term::type_ground());

    assert_eq!(context.wake_parked().len(), 1);
}

// A parked check's term states what waits in it for a choice, with the literal the choice works on: a tuple literal with a field, a numeral, a lambda or a match. An empty tuple and a realized number wait for none.
#[test]
fn a_parked_check_states_what_waits_for_its_choice() {
    let number = Term::intrinsic(Intrinsic::Nat(Nat::new(0usize)));
    let binder = Free::local(0, None);
    let lambda = Term::func([(binder, Term::type_ground())], Term::free_var(&binder));
    let shape = Term::tuple(vec![number.clone()]);
    let numeral = Lowered::num_lit_char('a');

    assert!(matches!(
        Waiting::of(&embed(&shape)),
        Some(Waiting::Shape(tuple)) if tuple.fields == [embed(&number)]
    ));
    assert!(matches!(
        Waiting::of(&numeral),
        Some(Waiting::Numeral(LoweredNumLit::Character('a')))
    ));
    assert!(matches!(
        Waiting::of(&embed(&lambda)),
        Some(Waiting::Lambda(func)) if func.telescope.len() == 1
    ));
    assert!(matches!(
        Waiting::of(&Lowered::matrix(Matrix {
            head: embed(&number),
            arms: Vec::new(),
        })),
        Some(Waiting::Match)
    ));
    assert!(
        Waiting::of(&embed(&Term::tuple(Vec::<Term>::new()))).is_none(),
        "an empty tuple is its own type's"
    );
    assert!(
        Waiting::of(&embed(&number)).is_none(),
        "a realized number is no literal"
    );
}

// A goal watches its slot as well as what its key mentions: over a closed key it is awaited as its slot is, by the term being read where one is and by the item where none is, and the solution that names a dictionary for the slot wakes it.
#[test]
fn a_witness_goal_is_awaited_as_its_slot_is() {
    let mut context = context();
    let pose = |context: &mut Context, slot: usize| {
        birth(context, slot);
        context.park(
            ParkedWork::Witness {
                slot: MetavarId(slot),
                goal: Term::type_ground(),
                provenance: premise(),
                ahead: false,
            },
            embed(&Term::type_ground()),
        );
    };
    pose(&mut context, 0);
    assert_eq!(context.witnesses_awaited_by(None), vec![MetavarId(0)]);

    context
        .awaiting(|context| {
            pose(context, 1);
            assert_eq!(
                context.witnesses_awaited_by(None),
                vec![MetavarId(0)],
                "the second is its slot's term's, and not the item's"
            );
            context.solve_metavar(MetavarId(1), Term::type_ground());
            assert_eq!(context.wake_parked().len(), 1);
            Ok(())
        })
        .unwrap();
}

// What links hold together is one class, so a chain of them holds its ends: what the innermost of three terms parked is held by one link to the middle term's metavariable, and by another that one is held to the outer term's, so the problem is retried as awaited by the outer term, which neither link says of it.
#[test]
fn a_chain_of_parked_problems_holds_its_ends_to_the_outer_term() {
    let mut context = context();

    context
        .awaiting(|context| {
            birth(context, 0);
            context.awaiting(|context| {
                birth(context, 1);
                context.awaiting(|context| {
                    birth(context, 2);
                    park_on(context, &[2, 1]);
                    Ok(())
                })?;
                park_on(context, &[1, 0]);
                context.retried_under(&BTreeSet::from([MetavarId(2)]), |context| {
                    birth(context, 3);
                });
                Ok(())
            })?;
            assert!(
                awaited(context, 3),
                "held to the outer term through two links"
            );
            Ok(())
        })
        .unwrap();

    assert!(!awaited(&context, 3));
}

// A rollback puts what waits back as it stood: a problem taken since its mark waits again, and wakes by the solution that had woken it where that stands, and one parked since is gone.
#[test]
fn a_rollback_puts_back_what_waited() {
    let mut context = context();
    for id in 0..3 {
        birth(&mut context, id);
    }
    park_on(&mut context, &[0]);
    park_on(&mut context, &[1]);
    context.solve_metavar(MetavarId(0), Term::type_ground());
    let mark = context.solution_mark();

    context.solve_metavar(MetavarId(1), Term::type_ground());
    assert_eq!(context.wake_parked().len(), 2);
    park_on(&mut context, &[2]);
    context.rollback_solutions(mark);
    context.end_solutions(mark);

    assert_eq!(context.parked_len(), 2, "the two that stood, and no third");
    assert_eq!(
        context.wake_parked().len(),
        1,
        "the one solved before the mark"
    );
    context.solve_metavar(MetavarId(2), Term::type_ground());
    assert!(
        context.wake_parked().is_empty(),
        "nothing waits on the third"
    );
    context.solve_metavar(MetavarId(1), Term::type_ground());
    assert_eq!(context.wake_parked().len(), 1);
}

// A scope closed inside another keeps what it did, and the outer one undoes it all the same.
#[test]
fn a_rollback_puts_back_what_a_scope_closed_inside_it_took() {
    let mut context = context();
    birth(&mut context, 0);
    park_on(&mut context, &[0]);
    let outer = context.solution_mark();
    let inner = context.solution_mark();

    context.solve_metavar(MetavarId(0), Term::type_ground());
    assert_eq!(context.wake_parked().len(), 1);
    context.end_solutions(inner);
    assert_eq!(context.parked_len(), 0);
    context.rollback_solutions(outer);
    context.end_solutions(outer);

    assert_eq!(context.parked_len(), 1);
}

// What an oracle leaves waiting is its own: it goes with the oracle, whose question is undecided, and an oracle entered within it leaves its own question undecided and no other. What waited before is neither woken nor taken inside, and wakes by what the oracle solved once it is left.
#[test]
fn an_oracle_is_undecided_where_something_of_its_own_waits_and_wakes_nothing_else() {
    let mut context = context();
    for id in 0..3 {
        birth(&mut context, id);
    }
    park_on(&mut context, &[0]);

    let outer = context.with_oracle(|context| {
        let inner = context.with_oracle(|context| {
            park_on(context, &[1]);
            Ok(())
        });
        assert!(inner.is_err_and(|error| error.is_undecided()));

        context.solve_metavar(MetavarId(0), Term::type_ground());
        assert!(
            context.wake_parked().is_empty(),
            "it waited before the oracle"
        );
        Ok(())
    });
    assert!(
        outer.is_ok(),
        "the inner question's wait is not the outer's"
    );
    assert_eq!(context.wake_parked().len(), 1);

    let waited = context.with_oracle(|context| {
        park_on(context, &[2]);
        Ok(())
    });
    assert!(waited.is_err_and(|error| error.is_undecided()));
    assert_eq!(context.parked_len(), 0);
}

// A rollback unwinds the links made since its mark and no other: a problem parked ahead of the mark, with no solution committed between the two, still holds together what it watches.
#[test]
fn a_rollback_keeps_what_was_linked_before_its_mark() {
    let mut context = context();

    context
        .awaiting(|context| {
            birth(context, 0);
            context.awaiting(|context| {
                birth(context, 1);
                park_on(context, &[0, 1]);
                let mark = context.solution_mark();
                context.rollback_solutions(mark);
                context.end_solutions(mark);
                Ok(())
            })?;
            assert!(awaited(context, 1), "the problem is parked still");
            Ok(())
        })
        .unwrap();
}

// A class is awaited whole: a term that adopts a hole no term awaits takes what an earlier link held to it.
#[test]
fn a_term_that_adopts_a_hole_awaits_what_is_linked_to_it() {
    let mut context = context();
    birth(&mut context, 0);
    birth(&mut context, 1);
    park_on(&mut context, &[0, 1]);

    context
        .awaiting(|context| {
            context.adopt(&Term::hole(0));
            assert!(awaited(context, 1));
            Ok(())
        })
        .unwrap();

    assert!(!awaited(&context, 1));
}

// A discharge fills its own hole alone, so no solution for one metavariable of a bound's scope comes by another through it. Held together, as a problem's own are, what no term awaits would wait for the whole of a term that awaits another, and so would every choice made where it completes.
#[test]
fn a_refused_bound_links_nothing_its_scope_holds() {
    let mut context = context();
    birth(&mut context, 0);

    context
        .awaiting(|context| {
            birth(context, 1);
            let binders = [0, 1].map(|id| (context.fresh(None), id));
            context.with_frame(|context| {
                for (name, id) in &binders {
                    context.assume(name, &Term::hole(*id));
                }
                park_bound(context, true);
            });
            assert!(!awaited(context, 0));
            Ok(())
        })
        .unwrap();
}
