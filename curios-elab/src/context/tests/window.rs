//! Kept windows: what a settlement remembered is kept for the next settlement made under the same refinements, and what the filter in front of the entries did for its next reading under the same refined variables, for as long as the deepest frame it read still stands.
//!
//! A frame the settlement opened and left by its end is no part of what it rests on: what read that frame's refinements went at its exit, and what read its bindings names its locals, which nothing asks again.

use {
    crate::*,
    curios_analysis::test_support::*,
    curios_core::{Build, Free, Intrinsic, Nat, Term},
};

fn context() -> Context<'static> {
    Context::with_default_budget(SYNTAX)
}

fn nat_type() -> Term {
    Term::intrinsic(Intrinsic::NatType)
}

fn number(n: usize) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(n)))
}

fn two() -> Term {
    number(2)
}

/// A settlement under the frame assuming `x` reads a binding of a frame it opens and leaves, and remembers a reduct of `x`: the next settlement under that frame starts from what it remembered.
#[test]
fn a_window_whose_settlement_read_a_frame_it_left_answers_the_next_settlement() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let y = context.fresh(Some("y"));

    context.with_frame(|context| {
        context.assume(&x, &nat_type());
        let reduced = Term::free_var(&x);
        context.with_refinements_withheld_from(1, |context| {
            context.with_frame(|context| {
                context.assume(&y, &nat_type());
                assert!(context.assumption(&y).is_some());
            });
            context.reduce(reduced.clone(), &two());
        });

        let kept =
            context.with_refinements_withheld_from(1, |context| context.cached_reduced(&reduced));
        assert_eq!(kept, Some(two()));
    });
}

/// Whether `factor * z` reads as `0` in the filter's view, which it does exactly where `factor` is refined to `0`.
fn vanishes(context: &mut Context, factor: &Free, z: &Free) -> bool {
    let product = Term::intrinsic(Intrinsic::nat_mul(
        Term::free_var(factor),
        Term::free_var(z),
    ));
    let read = context.with_every_equation_withheld(|context| {
        context.plainly(|context| reduce(context, product))
    });

    read == Ok(number(0))
}

/// Register the equation of a guard nothing else names, in the frame the context is in.
fn register_a_guard(context: &mut Context) {
    let f = context.fresh(Some("f"));
    let b = context.fresh(Some("b"));
    let guard = Term::apply(Term::free_var(&f), [Term::free_var(&b)]);
    refine_head(context, &guard, &Term::intrinsic(Intrinsic::Bool(true)))
        .expect("the guard registers");
}

/// The filter reads a term anew where a frame refines a variable it names, and as it read it before once that frame has left: what it remembered is the refined variables', and the equation around both frames is none of it.
///
/// Mutation-checked: with the base frame keeping what the filter remembers whatever is refined, `n` reads as it did unrefined.
#[test]
fn the_filter_reads_a_term_anew_in_a_frame_that_refines_its_variable() {
    let mut context = context();
    let [n, z] = ["n", "z"].map(|hint| context.fresh(Some(hint)));

    context.with_frame(|context| {
        context.assume(&n, &nat_type());
        context.assume(&z, &nat_type());
        register_a_guard(context);
        assert!(!vanishes(context, &n, &z), "`n` is not refined");
        context.with_frame(|context| {
            context.refine(&n, &number(0));
            assert!(vanishes(context, &n, &z), "`n` is refined");
            assert!(vanishes(context, &n, &z), "and is where it is read again");
        });
        assert!(!vanishes(context, &n, &z), "`n` is refined no longer");
    });
}

/// A frame that refines another variable forgets what the filter remembered under those it refined before.
///
/// Mutation-checked: with `Frames::refine` leaving the filter's windows alone, `n` reads as it did unrefined.
#[test]
fn a_frame_that_refines_another_variable_forgets_what_the_filter_read_there() {
    let mut context = context();
    let [m, n, z] = ["m", "n", "z"].map(|hint| context.fresh(Some(hint)));

    context.with_frame(|context| {
        for local in [&m, &n, &z] {
            context.assume(local, &nat_type());
        }
        context.refine(&m, &number(0));
        assert!(!vanishes(context, &n, &z), "`m` is refined and `n` is not");
        context.refine(&n, &number(0));
        assert!(vanishes(context, &n, &z), "`n` is refined beside it");
    });
}

/// What the filter remembers is kept by the innermost frame in view that refines a variable, as a walk of the frames would find it. Each such frame files another reduct for `x`, so what is read back says which frame it was: a frame that registers a guard alone answers for the one beneath it, one that refines a variable for itself, and a settlement's view for the innermost frame it leaves in view, where what it withholds refines a variable.
///
/// Mutation-checked: with a frame's link passing over the frame beneath, the frame over the one refining `m` reads the base frame's; with the link lost past a frame that refines none, the second such frame does; and with the innermost frame that stands asked in place of the innermost in view, a settlement's view reads what the frame refining `n` keeps.
#[test]
fn what_the_filter_remembers_is_kept_by_the_innermost_frame_that_refines_a_variable() {
    let mut context = context();
    let [x, m, n] = ["x", "m", "n"].map(|hint| context.fresh(Some(hint)));
    let named = Term::free_var(&x);
    let file = |context: &mut Context, reduct: usize| {
        context.with_every_equation_withheld(|context| {
            context.reduce(named.clone(), &number(reduct));
        });
    };
    let read = |context: &mut Context| {
        context.with_every_equation_withheld(|context| context.cached_reduced(&named))
    };

    context.with_frame(|context| {
        for local in [&x, &m, &n] {
            context.assume(local, &nat_type());
        }
        file(context, 1);
        context.with_frame(|context| {
            register_a_guard(context);
            assert_eq!(read(context), Some(number(1)), "the base frame's");
            context.with_frame(|context| {
                context.refine(&m, &number(0));
                assert_eq!(read(context), None, "this frame has none yet");
                file(context, 2);
                context.with_frame(|context| {
                    register_a_guard(context);
                    assert_eq!(read(context), Some(number(2)), "the frame refining `m`'s");
                    context.with_frame(|context| {
                        register_a_guard(context);
                        assert_eq!(read(context), Some(number(2)), "past two that refine none");
                        context.with_frame(|context| {
                            context.refine(&n, &number(0));
                            assert_eq!(read(context), None, "this frame has none yet");
                            file(context, 3);
                            assert_eq!(read(context), Some(number(3)), "the frame refining `n`'s");
                            // The frames are numbered by their depth: this one is the sixth, and the frame refining `m` the third.
                            for (withheld, kept) in [(6, 2), (5, 2), (4, 2), (3, 1), (2, 1)] {
                                let found = context.with_refinements_withheld_from(withheld, read);
                                assert_eq!(found, Some(number(kept)), "withheld from {withheld}");
                            }
                        });
                    });
                    assert_eq!(
                        read(context),
                        Some(number(2)),
                        "the frame refining `m`'s again"
                    );
                });
            });
            assert_eq!(read(context), Some(number(1)), "the base frame's again");
        });
    });
}

/// What the filter remembers where a judgment stands on held frames answers nothing where they are live, and what it remembers there nothing on the held ones, though the frames it is kept by are the same.
///
/// Mutation-checked: with `Frames::take_window` taking a window whether or not what it read stands, what was filed on the live frames answers on the held ones.
#[test]
fn what_the_filter_remembers_on_held_frames_answers_nothing_on_the_live_ones() {
    let mut context = context();
    let [x, n] = ["x", "n"].map(|hint| context.fresh(Some(hint)));
    let named = Term::free_var(&x);
    let file = |context: &mut Context, reduct: usize| {
        context.with_every_equation_withheld(|context| {
            context.reduce(named.clone(), &number(reduct));
        });
    };
    let read = |context: &mut Context| {
        context.with_every_equation_withheld(|context| context.cached_reduced(&named))
    };

    context.with_frame(|context| {
        context.assume(&x, &nat_type());
        context.assume(&n, &nat_type());
        context.refine(&n, &number(0));
        let held = context.hold_frames();
        file(context, 1);
        let on_held = context.standing_on(&held, |context| {
            let found = read(context);
            file(context, 2);
            (found, read(context))
        });
        assert_eq!(on_held, (None, Some(number(2))));
        assert_eq!(
            read(context),
            None,
            "nor does what was filed on them answer here"
        );
    });
}

/// A fresh definition forgets what the filter remembers stuck on the name it defines, where the base frame keeps it and where a frame that refines a variable does.
///
/// Mutation-checked: with `Frames::forget_spellings_naming` passing over the base frame's windows, the local frames' or the filter's, the product stays stuck on `later`.
#[test]
fn a_fresh_definition_forgets_what_the_filter_read_stuck_on_it() {
    for refining in [false, true] {
        let mut context = context();
        let [m, later, z] = ["m", "later", "z"].map(|hint| context.fresh(Some(hint)));

        context.with_frame(|context| {
            for local in [&m, &later, &z] {
                context.assume(local, &nat_type());
            }
            if refining {
                context.refine(&m, &number(0));
            }
            assert!(!vanishes(context, &later, &z), "`later` is not defined");
            context.define(&later, &number(0), None);
            assert!(
                vanishes(context, &later, &z),
                "`later` is defined, with `m` refined: {refining}"
            );
        });
    }
}
