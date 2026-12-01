//! Frames held: what a parked problem and a metavariable hold of the context, and what a judgment standing on it reads.
//!
//! What parks takes the frames above the base as they stand, shared with the context, and so does a metavariable where it is born: what is judged of it runs where it stands while those frames do, and stands on them otherwise. A frame written to since is copied for its writer, and a retry stands on the frames held with nothing assumed, defined or registered again: each guard stands in the frame it was registered in, and what a frame settled of its guards is read wherever the frame is held.

use {
    crate::*,
    curios_analysis::test_support::*,
    curios_core::{Intrinsic, Nat, Term, looks},
};

fn context() -> Context<'static> {
    Context::with_default_budget(SYNTAX)
}

fn nat_type() -> Term {
    Term::intrinsic(Intrinsic::NatType)
}

/// A guard: `f` applied to `n`, assumed true.
fn guard(context: &mut Context, n: usize) -> Term {
    let f = context.fresh(Some("f"));
    Term::apply(
        Term::free_var(&f),
        [Term::intrinsic(Intrinsic::Nat(Nat::new(n)))],
    )
}

fn truth() -> Term {
    Term::intrinsic(Intrinsic::Bool(true))
}

/// A frame written to while something holds it is copied for the writer: what parked before the write holds the frame as it stood, and a retry standing on it reads nothing written since.
#[test]
fn a_held_frame_keeps_what_stood_where_it_is_written_to_after() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let y = context.fresh(Some("y"));

    context.with_frame(|context| {
        context.assume(&x, &nat_type());
        let held = context.hold_frames();
        context.assume(&y, &nat_type());

        let (sees_x, sees_y) = context.standing_on(&held, |context| {
            (
                context.assumption(&x).is_some(),
                context.assumption(&y).is_some(),
            )
        });
        assert!(sees_x && !sees_y);
        assert!(context.assumption(&y).is_some());
    });
}

/// Two guards, one registered under the other, stand one under the other for a retry: each in the frame it was registered in, the inner one's inside the outer one's. Registered again side by side in one frame, the inner guard's reduced spelling would rest on nothing of the outer.
#[test]
fn a_retry_reads_each_guard_in_the_frame_it_was_registered_in() {
    let mut context = context();
    let (outer, inner) = (guard(&mut context, 0), guard(&mut context, 1));

    let held = context.with_frame(|context| {
        context.refine_scrutinee_spellings(vec![(outer.clone(), outer.clone(), false)], &truth());
        context.with_frame(|context| {
            context
                .refine_scrutinee_spellings(vec![(inner.clone(), inner.clone(), false)], &truth());
            context.hold_frames()
        })
    });

    let frames = context.standing_on(&held, |context| {
        context
            .visible_scrutinee_entries()
            .map(|(frame, guard, _)| (frame, guard.clone()))
            .collect::<Vec<_>>()
    });
    let [(inner_frame, inner_guard), (outer_frame, outer_guard)] = frames.as_slice() else {
        panic!("the retry reads both guards: {frames:?}");
    };
    assert_eq!((inner_guard, outer_guard), (&inner, &outer));
    assert_eq!(*inner_frame, outer_frame + 1);
}

/// A guard's settled spelling is its frame's: settled where the frame is live, it is read by a retry standing on the frame with no second settlement, and forgotten there as it is in the live context where what a key reduces to may have changed everywhere.
#[test]
fn a_settled_spelling_is_read_wherever_its_frame_is_held() {
    let mut context = context();
    let guard = guard(&mut context, 0);
    let settled = Settled {
        compared: truth(),
        unerased: truth(),
        threshold: None,
    };
    let entry = |context: &Context| {
        context
            .visible_scrutinee_entries()
            .map(|(frame, key, _)| (frame, key.clone()))
            .next()
            .expect("the guard is registered")
    };

    let held = context.with_frame(|context| {
        context.refine_scrutinee_spellings(vec![(guard.clone(), guard.clone(), false)], &truth());
        let (frame, key) = entry(context);
        let footing = context.footing(false, None, false, false);
        context.record_settled_key(frame, key, Some(settled), footing);
        context.hold_frames()
    });

    let read = context.standing_on(&held, |context| {
        let (frame, key) = entry(context);
        context.settled_key(frame, &key).is_some()
    });
    assert!(read, "the retry reads what the frame settled");

    context.typing.caches.invalidate_for_redefinition();
    let read = context.standing_on(&held, |context| {
        let (frame, key) = entry(context);
        context.settled_key(frame, &key).is_some()
    });
    assert!(
        !read,
        "a frame only a parked problem holds forgets with the rest"
    );
}

/// A judgment of a metavariable runs where it stands while the frames the metavariable was born under still stand and nothing refines what they do not: the live context is then the birth's with binders added, which the judgment reads as it reads anything in view.
#[test]
fn a_judgment_runs_in_place_where_the_births_frames_stand() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let y = context.fresh(Some("y"));

    context.with_frame(|context| {
        context.assume(&x, &nat_type());
        let born = context.hold_frames();

        context.with_frame(|context| {
            context.assume(&y, &nat_type());
            let sees_y = context.at_birth(&born, |context| context.assumption(&y).is_some());
            assert!(sees_y, "the judgment ran where it stood");
        });
    });
}

/// A judgment of a metavariable stands on the frames it was born under where the live context refines what they do not: the arm's equation is none of the birth's, and the judgment reads nothing of it.
#[test]
fn a_judgment_stands_on_the_births_frames_where_an_arm_refines_since() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let zero = Term::intrinsic(Intrinsic::Nat(Nat::new(0_usize)));

    context.with_frame(|context| {
        context.assume(&x, &nat_type());
        let born = context.hold_frames();

        context.with_frame(|context| {
            context.refine(&x, &zero);
            let refined = context.at_birth(&born, |context| context.var_reduct(&x).cloned());
            assert_eq!(refined, None);
            assert_eq!(context.var_reduct(&x), Some(&zero));
        });
    });
}

/// A birth holds its definitions with its frames: a local defined where a metavariable was born is defined for what is judged of the metavariable once its frame has left the context, where a copy of the birth's telescope alone left it a name nothing binds.
#[test]
fn a_judgment_reads_the_definitions_of_the_frames_its_metavariable_was_born_under() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let two = Term::intrinsic(Intrinsic::Nat(Nat::new(2_usize)));

    let born = context.with_frame(|context| {
        context.define_assuming(&n, &nat_type(), &two, None);
        context.hold_frames()
    });

    assert_eq!(context.definition_body(&n), None);
    let defined = context.at_birth(&born, |context| context.definition_body(&n).cloned());
    assert_eq!(defined, Some(two));
}

/// A scope of any depth drops on a bounded stack. Each frame is an arm and refines a variable, so its links to the nearest frames beneath that register a refinement, are arms and refine a variable all name the one directly beneath, and one left standing would drop that frame inside the drop of the one above.
///
/// Mutation-checked: with a frame's drop leaving any one of those three links standing, the test overflows its stack. Its jump left standing is not caught: it drops one frame inside another a jump at a time, and a logarithm of the depth reaches the base frame.
#[test]
fn a_deep_scope_drops_on_a_bounded_stack() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let nought = Term::intrinsic(Intrinsic::Nat(Nat::new(0usize)));

    for _ in 0..50_000 {
        let frames = &mut context.typing.frames;
        frames.enter();
        frames.refine(&n, &nought);
        frames.open_arm(Term::free_var(&n), nought.clone());
    }
    drop(context);
}

/// A judgment standing on held frames from within the filter's view reads the equations they register, and the view withholds each again once it ends.
///
/// Mutation-checked: with `Frames::install` leaving the equations withheld, the judgment reads none.
#[test]
fn a_judgment_on_held_frames_reads_their_equations_from_within_the_filters_view() {
    let mut context = context();
    let guard = guard(&mut context, 0);
    let in_view = |context: &mut Context| context.visible_scrutinee_entries().count();

    context.with_frame(|context| {
        context.refine_scrutinee_spellings(vec![(guard.clone(), guard.clone(), false)], &truth());
        let held = context.hold_frames();
        assert_eq!(in_view(context), 1);

        let seen = context.with_every_equation_withheld(|context| {
            [
                in_view(context),
                context.standing_on(&held, in_view),
                in_view(context),
            ]
        });
        assert_eq!(seen, [0, 1, 0]);
        assert_eq!(in_view(context), 1);
    });
}

/// A key's head is refined where a frame that registers the key stands, in the frames inside it, and where a judgment standing on held frames has set it aside, and no longer once the frame has left; one the base frame registers is everywhere. A projection is told by its slot. A head of no key is refined nowhere.
///
/// Mutation-checked: with a key registered without its head, a frame carrying none of the heads beneath it, or the gate passing over the base frame or the frames set aside, a head of a key in force is not refined; with a head kept past its frame, one of no key is.
#[test]
fn a_head_is_refined_wherever_a_frame_that_registers_a_key_of_it_is_in_force() {
    let mut context = context();
    let based = guard(&mut context, 0);
    let outer = guard(&mut context, 0);
    let absent = guard(&mut context, 0);
    let record = Term::free_var(&context.fresh(Some("r")));
    let (first, second) = (Term::proj(record.clone(), 0), Term::proj(record, 1));
    let register = |context: &mut Context, key: &Term| {
        context.refine_scrutinee_spellings(vec![(key.clone(), key.clone(), false)], &truth());
    };
    let refined = |context: &mut Context| {
        [&based, &outer, &first, &second, &absent].map(|key| {
            context.scrutinee_head_refined(KeyHead::of(key).expect("a key is told apart"))
        })
    };
    let none = context.hold_frames();

    assert_eq!(refined(&mut context), [false; 5]);
    register(&mut context, &based);
    context.with_frame(|context| {
        register(context, &outer);
        context.with_frame(|context| {
            register(context, &first);
            let in_force = [true, true, true, false, false];
            assert_eq!(refined(context), in_force, "in the frame inside");
            let aside = context.standing_on(&none, refined);
            assert_eq!(aside, in_force, "where both frames are set aside");
        });
        assert_eq!(refined(context), [true, true, false, false, false]);
    });
    assert_eq!(refined(&mut context), [true, false, false, false, false]);
}

/// The gate before a written lookup looks at no term, however many keys are in force.
///
/// Mutation-checked: with each key in force asked what it is told apart by, the gate looks at every one.
#[test]
fn the_gate_before_a_written_lookup_looks_at_no_key() {
    let asked = |registered: usize| {
        let mut context = context();
        let absent = guard(&mut context, 0);
        let keys = (0..registered)
            .map(|n| guard(&mut context, n))
            .collect::<Vec<_>>();

        context.with_frame(|context| {
            for key in keys {
                context
                    .refine_scrutinee_spellings(vec![(key.clone(), key.clone(), false)], &truth());
            }
            let head = KeyHead::of(&absent).expect("a guard is told apart");
            let before = looks();
            assert!(!context.scrutinee_head_refined(head));
            looks() - before
        })
    };

    assert_eq!([1, 50].map(asked), [0, 0]);
}
