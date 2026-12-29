//! Kept windows: what a settlement remembered is kept for the next settlement made under the same refinements, and what the filter in front of the entries did for its next reading under the same refined variables, for as long as the deepest frame it read still stands.
//!
//! A frame the settlement opened and left by its end is no part of what it rests on: what read that frame's refinements went at its exit, and what read its bindings names its locals, which nothing asks again.

use {
    crate::*,
    curios_core::{Build, Free, Intrinsic, Nat, Term},
    curios_surface::SYNTAX,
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

/// A reduct filed in a frame that binds a local again at another type goes with the frame: a question put to conversion on the way to it read that type. One filed where the local is bound again at its own type stays.
#[test]
fn a_reduct_goes_with_the_frame_that_bound_a_local_again_at_another_type() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let named = Term::free_var(&x);

    context.with_frame(|context| {
        context.assume(&x, &nat_type());

        for (type_, kept) in [(nat_type(), Some(two())), (Term::type_ground(), None)] {
            context.with_frame(|context| {
                context.assume(&x, &type_);
                context.reduce(named.clone(), &two());
            });
            assert_eq!(context.cached_reduced(&named), kept);
        }
    });
}

/// A settlement of an equation whose frame binds a local again at another type starts from nothing the settlements before it kept, and keeps nothing for the ones after: each would answer at the other's types. The settlements on either side of it, whose frames bind the local at its own type, hand on what they remembered.
#[test]
fn a_settlement_where_a_local_is_bound_again_at_another_type_takes_and_leaves_nothing() {
    let mut context = context();
    let x = context.fresh(Some("x"));
    let named = Term::free_var(&x);
    // What a settlement of a guard starts from in a frame that binds `x` at `type_`, which then files `reduct` for `x`.
    let settled = |context: &mut Context, type_: &Term, reduct: usize| {
        context.with_frame(|context| {
            context.assume(&x, type_);
            register_a_guard(context);
            let entry = context
                .visible_scrutinee_entries()
                .next()
                .map(|(entry, _)| entry)
                .expect("the guard registers");
            let height = context.typing.frames.own_bound(&entry);

            context.settling(&entry, height, |context| {
                let found = context.cached_reduced(&named);
                context.reduce(named.clone(), &number(reduct));
                found
            })
        })
    };

    context.with_frame(|context| {
        context.assume(&x, &nat_type());

        let first = settled(context, &nat_type(), 1);
        let apart = settled(context, &Term::type_ground(), 2);
        let last = settled(context, &nat_type(), 3);
        assert_eq!([first, apart, last], [None, None, Some(number(1))]);
    });
}

/// A local bound again stands behind every other, at its new type, and those that were not keep their order, in the telescope and in the spine over it. The frame around is as it was.
#[test]
fn a_local_bound_again_stands_behind_the_others() {
    let mut context = context();
    let [a, b, c, d] = [(); 4].map(|()| context.fresh(None));
    let int = Term::intrinsic(Intrinsic::IntType);
    let scope = |context: &Context| {
        let (telescope, spine) = context.identity_snapshot();
        let names = telescope
            .iter()
            .map(|(name, _)| Term::free_var(name))
            .collect::<Vec<_>>();
        assert!(spine.is_identity() && spine.iter().eq(&names));

        telescope.iter().cloned().collect::<Vec<_>>()
    };

    context.with_frame(|context| {
        for local in [&a, &b, &c, &d] {
            context.assume(local, &nat_type());
        }
        let around = scope(context);
        context.with_frame(|context| {
            context.assume_all(vec![(d, int.clone()), (b, int.clone())]);
            assert_eq!(
                scope(context),
                [
                    (a, nat_type()),
                    (c, nat_type()),
                    (d, int.clone()),
                    (b, int.clone())
                ]
            );
            context.assume(&c, &int);
            assert_eq!(
                scope(context),
                [
                    (a, nat_type()),
                    (d, int.clone()),
                    (b, int.clone()),
                    (c, int.clone())
                ]
            );
        });
        assert_eq!(scope(context), around);
    });
}
