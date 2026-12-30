//! Values apart in a level or a sort: each step of a chain through two instances and its ends, compared alone, inside a sum and inside a sum at `0`, are one where conversion holds them one and nowhere else.

use {
    crate::convert::test_support::*,
    crate::*,
    curios_core::{
        Build, Constructors, DefinitionKind, Free, GroundSort, InductDecl, Intrinsic, Level,
        MetavarId, Quality, QualityParam, Sort, Subterm, Telescope, Term, UniverseConstraint,
        UniverseConstraintOrigin, UniverseContext, UniverseParam, UniverseRole, Universes,
        Variance,
    },
};

/// The scheme of one level parameter and one sort parameter, under `constraints`.
fn scheme(quality_count: usize, constraints: Vec<UniverseConstraint>) -> UniverseContext {
    UniverseContext {
        parameter_count: 1,
        quality_count,
        constraints,
    }
}

/// The level parameter `u` of a scheme of one.
fn level() -> Level {
    Level::param(UniverseParam(0))
}

/// The sort parameter of a scheme of one.
fn quality() -> Quality {
    Quality::Param(QualityParam(0))
}

/// `Sort q u` at the scheme's parameters.
fn sort() -> Term {
    Term::sort_at(quality(), level())
}

/// `(A: Sort q u, x: A, y: A)` at fresh binders, and the three.
fn picking(context: &mut Context) -> ([(Free, Term); 3], [Free; 3]) {
    let [carrier, x, y] = ["A", "x", "y"].map(|hint| context.fresh(Some(hint)));
    let telescope = [
        (carrier, sort()),
        (x, Term::free_var(&carrier)),
        (y, Term::free_var(&carrier)),
    ];

    (telescope, [carrier, x, y])
}

/// `(A: Sort q u, x: A, y: A) -> A`, the type `tt` and `ff` share.
fn picker(context: &mut Context) -> Term {
    let (telescope, [carrier, ..]) = picking(context);

    Term::func_type(telescope, Term::free_var(&carrier))
}

/// `name` declared at `type_` and defined as `body` under `universe_context`.
fn define(
    context: &mut Context,
    name: &str,
    type_: &Term,
    body: &Term,
    universe_context: UniverseContext,
) {
    context.define_declaring(&nominal(name), type_, body, &DefinitionKind::Authored);
    context.set_universe_context(&nominal(name), universe_context);
}

/// `name` at level `0` and sort `quality`.
fn at(name: &str, quality: Quality) -> Term {
    Term::instance(
        nominal(name),
        Universes {
            levels: vec![Level::zero()],
            qualities: vec![quality],
        },
    )
}

/// `tt` and `ff`, giving back their first and their second; `Same(A)(x, y)`, a proposition over two values of a type of any sort; and `says(p) = Same(p, tt)`, each at one level parameter and one sort parameter: the certifier's `SORTS`.
fn declare_sorts(context: &mut Context) {
    let (carrier, left, right) = (
        context.fresh(Some("A")),
        context.fresh(Some("x")),
        context.fresh(Some("y")),
    );
    context
        .register_induct(
            &nominal("Same"),
            InductDecl::new(
                scheme(1, Vec::new()),
                Telescope::build(
                    [(carrier, sort())],
                    Telescope::build(
                        [
                            (left, Term::free_var(&carrier)),
                            (right, Term::free_var(&carrier)),
                        ],
                        (),
                    ),
                ),
                Constructors::default(),
                GroundSort::Prop(level()),
                true,
            ),
        )
        .unwrap();

    for (name, picked) in [("tt", 1), ("ff", 2)] {
        let (telescope, binders) = picking(context);
        let type_ = picker(context);
        define(
            context,
            name,
            &type_,
            &Term::func(telescope, Term::free_var(&binders[picked])),
            scheme(1, Vec::new()),
        );
    }

    let p = context.fresh(Some("p"));
    let above = level().succ().expect("a level has a successor");
    let picked = picker(context);
    let at_scheme = |name: &str, level: Level| {
        Term::instance(
            nominal(name),
            Universes {
                levels: vec![level],
                qualities: vec![quality()],
            },
        )
    };
    define(
        context,
        "says",
        &Term::func_type([(p, picked.clone())], Term::prop_at(above.clone())),
        &Term::func(
            [(p, picked.clone())],
            Term::induct_type_at(
                nominal("Same"),
                Universes {
                    levels: vec![above],
                    qualities: vec![quality()],
                },
                [picked],
                [Term::free_var(&p), at_scheme("tt", level())],
            ),
        ),
        scheme(1, Vec::new()),
    );
}

/// A local `g` from `domain` to a number and a local `x: Nat`, assumed in `context`.
fn reader(context: &mut Context, domain: Term) -> (Term, Term) {
    let [g, z, x] = ["g", "z", "x"].map(|hint| context.fresh(Some(hint)));
    context.assume(&g, &Term::func_type([(z, domain)], nat_type()));
    context.assume(&x, &nat_type());

    (Term::free_var(&g), Term::free_var(&x))
}

/// Whether `this` and `that` are one number to the elaborator alone, as a sum's operand beside `x`, and as one beside `0`: the certifier's `PLACES`.
fn one_number(context: &mut Context, x: &Term, this: &Term, that: &Term) -> [bool; 3] {
    let places: [&dyn Fn(&Term) -> Term; 3] = [
        &|side| side.clone(),
        &|side| Term::intrinsic(Intrinsic::nat_add(side.clone(), x.clone())),
        &|side| Term::intrinsic(Intrinsic::nat_add(side.clone(), nat(0))),
    ];

    places.map(|place| conv(context, &place(this), &place(that)) == Ok(true))
}

/// The chain through two sorts: `g(says(tt))` at `Type`, the same at `Prop`, `g(says(ff))` at `Prop`, and the same at `Type`. The middle step is one number, `tt` and `ff` being proofs at `Prop`; the steps across a sort and the ends are not, alone or inside a sum, where a reader that left the sorts out held every step one and conversion refused the ends. The certifier's twin of this proposition shares the name.
#[test]
fn a_chain_through_two_sorts_holds_its_one_true_step_and_refuses_the_rest() {
    let mut context = context();
    declare_sorts(&mut context);
    let (g, x) = reader(&mut context, Term::prop_at(Level::constant(1)));
    let said = |quality: Quality, which: &str| {
        Term::apply(
            g.clone(),
            [Term::apply(at("says", quality), [at(which, quality)])],
        )
    };

    for (this, that, one) in [
        (said(Quality::Type, "tt"), said(Quality::Prop, "tt"), false),
        (said(Quality::Prop, "tt"), said(Quality::Prop, "ff"), true),
        (said(Quality::Prop, "ff"), said(Quality::Type, "ff"), false),
        (said(Quality::Type, "tt"), said(Quality::Type, "ff"), false),
    ] {
        assert_eq!(
            one_number(&mut context, &x, &this, &that),
            [one; 3],
            "{this:?} against {that:?}"
        );
    }
}

/// The chain through two levels: `g(Univ)` at `0`, the same at `1`, and `g(Type 1)`. The second step is one number, `Univ` at `1` being `Type 1`; the first and the ends are not, alone or inside a sum, where a reader that left the levels out held both steps one and conversion refused the ends. The certifier's twin of this proposition shares the name.
#[test]
fn a_chain_through_two_levels_holds_its_one_true_step_and_refuses_the_rest() {
    let mut context = context();
    define(
        &mut context,
        "Univ",
        &Term::type_at(Level::constant(2)),
        &Term::type_at(level()),
        scheme(
            0,
            vec![UniverseConstraint {
                lower: level(),
                upper: Level::constant(1),
            }],
        ),
    );
    let (g, x) = reader(&mut context, Term::type_at(Level::constant(2)));
    let univ = |at: u32| {
        Term::apply(
            g.clone(),
            [Term::instance(nominal("Univ"), vec![Level::constant(at)])],
        )
    };
    let lifted = Term::apply(g.clone(), [Term::type_at(Level::constant(1))]);

    for (this, that, one) in [
        (univ(0), univ(1), false),
        (univ(1), lifted.clone(), true),
        (univ(0), lifted, false),
    ] {
        assert_eq!(
            one_number(&mut context, &x, &this, &that),
            [one; 3],
            "{this:?} against {that:?}"
        );
    }
}

/// Whether `this` and `that` are one once their open levels are joined, asked with nothing kept.
fn once_joined(context: &mut Context, this: &Term, that: &Term) -> ClassFound {
    asked_of_atoms(context, ClassAsked::OnceJoined(this, that)).expect("the question answers")
}

/// `Wrap(held)` at an open level of its own.
fn wrapped(context: &mut Context, held: Term) -> Term {
    let level = Level::meta(context.universes_mut().fresh(UniverseRole::Flexible, None));

    Term::induct_type_at(nominal("Wrap"), [level], [held], Vec::<Term>::new())
}

/// The type of truth values.
fn bool_type() -> Term {
    Term::intrinsic(Intrinsic::BoolType)
}

/// Two uses told apart with their open levels joined are known apart from then on, on either side, though the context is written to since, which empties the table of comparisons. Two the join makes one are not known apart: `w(Wrap(Nat))` against `w(Wrap(Bool))`, and against itself at another level.
#[test]
fn two_uses_told_apart_once_joined_are_asked_about_no_more() {
    let mut context = context();
    declare_wrap(&mut context, Variance::Invariant);
    let (w, _) = reader(&mut context, Term::type_at(Level::constant(1)));
    let [this, that, alike] = [nat_type(), bool_type(), nat_type()]
        .map(|held| Term::apply(w.clone(), [wrapped(&mut context, held)]));

    assert_eq!(once_joined(&mut context, &this, &that), ClassFound::Apart);
    assert!(context.known_apart(&this, &that) && context.known_apart(&that, &this));
    let binder = context.fresh(None);
    context.assume(&binder, &nat_type());
    assert!(context.known_apart(&this, &that));
    assert_eq!(one_once_joined(&mut context, &that, &this, true), Ok(false));

    assert_eq!(once_joined(&mut context, &this, &alike), ClassFound::One);
    assert!(!context.known_apart(&this, &alike));
}

/// A use told apart from a number by a fact at another level is asked about again: the fact further in is met first, and takes the open level for its own. With `w(Wrap.{0}(Nat))` assumed `3` and, inside, `w(Wrap.{1}(Nat))` assumed `4`, a use at an open level is `4` and no `3`, and once the level is solved to `0` it is `3`.
#[test]
fn a_use_a_fact_at_another_level_told_apart_is_asked_about_again() {
    let mut context = context();
    declare_wrap(&mut context, Variance::Invariant);
    let (w, _) = reader(&mut context, Term::type_at(Level::constant(1)));
    let open = Level::meta(context.universes_mut().fresh(UniverseRole::Flexible, None));
    let [around, inside, used] =
        [Level::constant(0), Level::constant(1), open.clone()].map(|level| {
            Term::apply(
                w.clone(),
                [Term::induct_type_at(
                    nominal("Wrap"),
                    [level],
                    [nat_type()],
                    Vec::<Term>::new(),
                )],
            )
        });

    context.with_frame(|context| {
        context.refine_scrutinee_spellings(vec![(around.clone(), around)], &nat(3));
        context.with_frame(|context| {
            context.refine_scrutinee_spellings(vec![(inside.clone(), inside)], &nat(4));
            assert_eq!(once_joined(context, &used, &nat(3)), ClassFound::Apart);

            context
                .universes_mut()
                .add_eq(
                    open,
                    Level::constant(0),
                    UniverseConstraintOrigin::Converted,
                )
                .expect("a fresh level may be the least");
            assert_eq!(one_once_joined(context, &used, &nat(3), false), Ok(true));
        });
    });
}

/// What two uses were told apart by may be taken back, and the answer goes with it: `w(Wrap(?0))` is apart from `w(Wrap(Bool))` while `?0` is `Nat`, and once that is rolled back the two are asked about again and made one by a solution.
#[test]
fn a_rollback_forgets_two_uses_told_apart_since_its_mark() {
    let mut context = context();
    declare_wrap(&mut context, Variance::Invariant);
    let (w, _) = reader(&mut context, Term::type_at(Level::constant(1)));
    context.birth_metavar(MetavarId(0), Vec::new(), Term::type_at(Level::constant(0)));
    let [this, that] = [Term::hole(0), bool_type()]
        .map(|held| Term::apply(w.clone(), [wrapped(&mut context, held)]));

    context.retracting(|context| {
        context.solve_metavar(MetavarId(0), nat_type());
        assert_eq!(once_joined(context, &this, &that), ClassFound::Apart);
        assert!(context.knows_apart());
    });
    assert!(!context.knows_apart());

    assert_eq!(conv(&mut context, &this, &that), Ok(true));
    assert_eq!(context.metavar_solution(MetavarId(0)), Some(&bool_type()));
}

/// Two uses in which a hole is left are asked about each time, told apart or not: what is compared there may be what fills the hole. `v(Wrap(Nat), ?0)` against `v(Wrap(Bool), Bool)` is apart by its first argument, and against `v(Wrap(Nat), Bool)` by no more than the hole, which conversion fills.
#[test]
fn two_uses_that_hold_a_hole_are_asked_about_each_time() {
    let mut context = context();
    declare_wrap(&mut context, Variance::Invariant);
    let types = Term::type_at(Level::constant(1));
    let [v, first, second] = ["v", "first", "second"].map(|hint| context.fresh(Some(hint)));
    context.assume(
        &v,
        &Term::func_type([(first, types.clone()), (second, types)], nat_type()),
    );
    context.birth_metavar(MetavarId(0), Vec::new(), Term::type_at(Level::constant(0)));
    let [this, unlike, alike] = [
        (nat_type(), Term::hole(0)),
        (bool_type(), bool_type()),
        (nat_type(), bool_type()),
    ]
    .map(|(held, beside)| Term::apply(Term::free_var(&v), [wrapped(&mut context, held), beside]));

    for that in [&unlike, &alike] {
        assert_eq!(once_joined(&mut context, &this, that), ClassFound::Apart);
        assert!(!context.knows_apart());
    }
    assert_eq!(conv(&mut context, &this, &alike), Ok(true));
    assert_eq!(context.metavar_solution(MetavarId(0)), Some(&bool_type()));
}

/// Two uses apart in an open level each are one once the two are joined, and the join is kept; where what is required so far puts one level over the other, joining them would leave the levels no model, so the two are not one and nothing of the attempt stands: neither level is solved to the other, and the order between them is required as it was. Under `w`, over `Wrap` invariant in its level.
#[test]
fn a_join_that_leaves_the_levels_no_model_is_no_join() {
    for apart in [false, true] {
        let mut context = context();
        declare_wrap(&mut context, Variance::Invariant);
        let (w, _) = reader(&mut context, Term::type_at(Level::constant(1)));
        let [low, high] = [(); 2]
            .map(|()| Level::meta(context.universes_mut().fresh(UniverseRole::Flexible, None)));
        if apart {
            context
                .universes_mut()
                .add_leq(
                    low.succ().expect("a level has one above it"),
                    high.clone(),
                    UniverseConstraintOrigin::Converted,
                )
                .expect("one fresh level may be below another");
        }
        let [this, that] = [&low, &high].map(|level| {
            Term::apply(
                w.clone(),
                [Term::induct_type_at(
                    nominal("Wrap"),
                    [level.clone()],
                    [nat_type()],
                    Vec::<Term>::new(),
                )],
            )
        });

        assert_eq!(
            one_once_joined(&mut context, &this, &that, true),
            Ok(!apart),
            "apart: {apart}"
        );
        let universes = context.universes();
        assert_eq!(
            universes.reads_as_one(&low, &high),
            Ok(!apart),
            "apart: {apart}"
        );
        assert!(universes.consistent(), "apart: {apart}");
        assert_eq!(
            universes.may_be_one(&[(low, high)]),
            Ok(!apart),
            "apart: {apart}"
        );
    }
}

/// Two values of a type at a sort nothing has decided, assumed in `context`: the type, the two, and that sort's quality.
fn at_an_open_sort(context: &mut Context) -> (Term, [Term; 2], Quality) {
    let sort = context.universes_mut().fresh_sort();
    let Subterm::Sort(Sort { quality: open, .. }) = &*sort else {
        panic!("a sort is made a sort: {sort:?}");
    };
    let [claim, p, q] = ["P", "p", "q"].map(|hint| context.fresh(Some(hint)));
    context.assume(&claim, &sort);
    let claim = Term::free_var(&claim);
    for value in [&p, &q] {
        context.assume(value, &claim);
    }

    (claim, [p, q].map(|value| Term::free_var(&value)), *open)
}

/// Two values told apart while the sort of their type is open are one once it is `Prop`, wherever that is decided: with nothing around it, and inside a settlement, which hands back what was answered before it.
#[test]
fn two_values_at_an_open_sort_are_asked_about_again_once_it_is_decided() {
    for settling in [false, true] {
        let mut context = context();
        let (claim, values, open) = at_an_open_sort(&mut context);
        let (g, _) = reader(&mut context, claim);
        let [this, that] = values.map(|value| Term::apply(g.clone(), [value]));
        assert_eq!(same_uncommitted(&mut context, &this, &that), Ok(false));

        let decide = |context: &mut Context| {
            context
                .universes_mut()
                .unify_qualities(open, Quality::Prop, None)
        };
        let decided = match settling {
            true => context.with_every_equation_withheld(decide),
            false => decide(&mut context),
        };
        assert!(decided, "an open sort may be `Prop`");
        assert_eq!(
            same_uncommitted(&mut context, &this, &that),
            Ok(true),
            "settling: {settling}"
        );
    }
}

/// Two uses told apart once joined are asked about again where a sort in them was open: joining the levels between the two decides no sort of a type they hold values of. The two are one once that sort is `Prop`, whether or not they were asked about before.
#[test]
fn two_uses_told_apart_at_an_open_sort_are_not_apart_for_good() {
    for asked in [false, true] {
        let mut context = context();
        declare_wrap(&mut context, Variance::Invariant);
        let (claim, values, open) = at_an_open_sort(&mut context);
        let [w, z, held] = ["w", "z", "held"].map(|hint| context.fresh(Some(hint)));
        let domains = [(z, Term::type_at(Level::constant(1))), (held, claim)];
        context.assume(&w, &Term::func_type(domains, nat_type()));
        let [this, that] = values.map(|value| {
            let nested = wrapped(&mut context, nat_type());

            Term::apply(Term::free_var(&w), [nested, value])
        });
        if asked {
            assert_eq!(once_joined(&mut context, &this, &that), ClassFound::Apart);
        }

        let decided = context
            .universes_mut()
            .unify_qualities(open, Quality::Prop, None);
        assert!(decided, "an open sort may be `Prop`");
        assert_eq!(
            one_once_joined(&mut context, &this, &that, false),
            Ok(true),
            "asked: {asked}"
        );
    }
}
