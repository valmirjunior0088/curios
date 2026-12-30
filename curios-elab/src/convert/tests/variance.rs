//! A nominal type's levels and a definition's paired by variance: what conversion requires of two instances, and what it records without requiring.

use {
    crate::convert::{convert_under, test_support::*},
    crate::*,
    curios_common::{Keyed, Plicity},
    curios_core::{
        Atom, Build, Definition, DefinitionKind, Free, GroundSort, InductDecl, Level, Telescope,
        Term, UniverseConstraintOrigin, UniverseContext, UniverseMetaId, UniverseParam,
        UniverseRole, Variance,
    },
    curios_rules::By,
    curios_surface::SYNTAX,
    std::collections::BTreeSet,
};

/// `induct Held.{u}: Type u | hold(Drop.{u}(Nat))` over `let Drop.{u}(X: Type u) -> Type = Nat`: the payload holds `u` as it is written and no level once `Drop` is unfolded, which the walk does to read it.
fn declare_held(context: &mut Context) {
    let level = || Level::param(UniverseParam(0));
    let scheme = UniverseContext {
        parameter_count: 1,
        quality_count: 0,
        constraints: Vec::new(),
    };

    let drop = nominal("Drop");
    let dropped = context.fresh(Some("X"));
    context.define_declaring(
        &drop,
        &Term::func_type([(dropped, Term::type_at(level()))], Term::type_ground()),
        &Term::func([(dropped, Term::type_at(level()))], nat_type()),
        &DefinitionKind::Authored,
    );
    context.set_universe_context(&drop, scheme.clone());

    let held = context.fresh(Some("held"));
    let payload = Term::apply(Term::instance(drop, vec![level()]), [nat_type()]);
    context
        .register_induct(
            &nominal("Held"),
            InductDecl::new(
                scheme,
                Telescope::done(Telescope::done(())),
                vec![(
                    Atom::from("hold"),
                    curios_core::test_support::case(
                        0,
                        Telescope::build([(held, payload)], Vec::new()),
                        vec![Plicity::Explicit],
                    ),
                )]
                .try_into()
                .unwrap(),
                GroundSort::Type(level()),
                true,
            ),
        )
        .unwrap();
}

/// `Wrap.{level}(parameter)`, as the node reduction hands conversion.
fn wrap(level: Level, parameter: Term) -> Term {
    Term::induct_type_at(nominal("Wrap"), [level], [parameter], Vec::<Term>::new())
}

/// `let pick.{u}(A: Type u) -> Nat = 3`, published carrying `variance` for its one level, which its value does not hold.
fn define_pick(context: &mut Context, variance: Variance) {
    let carrier = context.fresh(Some("A"));
    let sort = Term::type_at(Level::param(UniverseParam(0)));
    let definition = Definition {
        name: nominal("pick"),
        kind: DefinitionKind::Authored,
        universe_context: UniverseContext {
            parameter_count: 1,
            quality_count: 0,
            constraints: Vec::new(),
        },
        proof: false,
        value_sort: None,
        type_: Term::func_type([(carrier, sort.clone())], nat_type()),
        body: Term::func([(carrier, sort)], nat(3)),
    };

    context.define_declaring(
        &definition.name,
        &definition.type_,
        &definition.body,
        &definition.kind,
    );
    context.set_universe_context(&definition.name, definition.universe_context.clone());
    context.record_vectors(
        &definition.name,
        &Vectors {
            variances: vec![variance],
            applied_by: 1,
            ..Vectors::default()
        },
    );
}

/// `pick.{level}`, passed bare.
fn pick(level: Level) -> Term {
    Term::instance(nominal("pick"), vec![level])
}

/// A level bounded away from zero, which an equation with zero refuses where the declaration closes.
fn bounded(context: &mut Context) -> UniverseMetaId {
    let bounded = open(context);
    context
        .universes_mut()
        .add_leq(
            Level::constant(1),
            Level::meta(bounded),
            UniverseConstraintOrigin::Converted,
        )
        .unwrap();

    bounded
}

/// `Nat`, as written or as a redex that reduces to it. Two nodes over one spelling differ in levels alone, which the levels-only shortcut decides; over two spellings they are not one term up to levels, and the node's own arm compares them.
fn parameter(context: &mut Context, redex: bool) -> Term {
    match redex {
        true => {
            let carrier = context.fresh(Some("X"));
            Term::apply(
                Term::func([(carrier, Term::type_ground())], Term::free_var(&carrier)),
                [nat_type()],
            )
        }
        false => nat_type(),
    }
}

/// A level a declaration leaves open, which its closing makes a parameter unless something joins it to another.
fn open(context: &mut Context) -> UniverseMetaId {
    context
        .universes_mut()
        .fresh(UniverseRole::Generalizable, None)
}

// Two instances apart in a level the family is irrelevant in are one type whatever the two levels are, and the pair is recorded where an equation used to be required: two open levels are joined when the declaration closes, as the equation joined them, and a level bounded away from the other side is left where its bound puts it, which the equation refused. Carried invariant, the pair is the equation. Both sites that meet such a pair record it: the levels-only shortcut, over two spellings of one term, and the node's arm, over two that differ in a parameter's spelling.
#[test]
fn an_irrelevant_level_is_joined_where_it_can_be_and_never_required() {
    for redex in [false, true] {
        for (variance, required) in [(Variance::Irrelevant, false), (Variance::Invariant, true)] {
            let mut context = context();
            declare_wrap(&mut context, variance);
            let this = open(&mut context);
            let that = open(&mut context);
            let other = parameter(&mut context, redex);
            assert_eq!(
                conv(
                    &mut context,
                    &wrap(Level::meta(this), nat_type()),
                    &wrap(Level::meta(that), other)
                ),
                Ok(true)
            );
            let scheme = context
                .finalize_universe_metas(
                    &BTreeSet::new(),
                    BTreeSet::from([this, that]),
                    BTreeSet::new(),
                    BTreeSet::new(),
                )
                .unwrap();
            assert_eq!(scheme.parameter_count, 1, "{variance:?}, redex: {redex}");

            let mut context = self::context();
            declare_wrap(&mut context, variance);
            let bounded = open(&mut context);
            let other = parameter(&mut context, redex);
            context
                .universes_mut()
                .add_leq(
                    Level::constant(1),
                    Level::meta(bounded),
                    UniverseConstraintOrigin::Converted,
                )
                .unwrap();
            assert_eq!(
                conv(
                    &mut context,
                    &wrap(Level::meta(bounded), nat_type()),
                    &wrap(Level::zero(), other)
                ),
                Ok(true)
            );
            assert_eq!(
                closes(&mut context, BTreeSet::from([bounded])),
                !required,
                "{variance:?}, redex: {redex}"
            );
        }
    }
}

// Two decided instances hold nothing to join: one type where the level is irrelevant, two where it is invariant.
#[test]
fn two_decided_instances_apart_in_an_irrelevant_level_convert() {
    for (variance, converts) in [(Variance::Irrelevant, true), (Variance::Invariant, false)] {
        let mut context = context();
        declare_wrap(&mut context, variance);

        assert_eq!(
            conv(
                &mut context,
                &wrap(Level::zero(), nat_type()),
                &wrap(Level::constant(1), nat_type())
            ) == Ok(true),
            converts,
            "{variance:?}"
        );
    }
}

// A definition applied by the one spine its type asks for is its value at those arguments, so two instances apart in a level the value does not hold are one term: two open levels are joined when the declaration closes and a level bounded away from the other side is left where its bound puts it. Carried invariant, the pair is the equation it was.
#[test]
fn a_definition_applied_in_full_is_joined_where_it_can_be_and_never_required() {
    for (variance, required) in [(Variance::Irrelevant, false), (Variance::Invariant, true)] {
        let mut context = context();
        define_pick(&mut context, variance);
        let this = open(&mut context);
        let that = open(&mut context);
        assert_eq!(
            conv(
                &mut context,
                &Term::apply(pick(Level::meta(this)), [nat_type()]),
                &Term::apply(pick(Level::meta(that)), [nat_type()])
            ),
            Ok(true)
        );
        let scheme = context
            .finalize_universe_metas(
                &BTreeSet::new(),
                BTreeSet::from([this, that]),
                BTreeSet::new(),
                BTreeSet::new(),
            )
            .unwrap();
        assert_eq!(scheme.parameter_count, 1, "{variance:?}");

        let mut context = self::context();
        define_pick(&mut context, variance);
        let bounded = bounded(&mut context);
        assert_eq!(
            conv(
                &mut context,
                &Term::apply(pick(Level::meta(bounded)), [nat_type()]),
                &Term::apply(pick(Level::zero()), [nat_type()])
            ),
            Ok(true)
        );
        assert_eq!(
            closes(&mut context, BTreeSet::from([bounded])),
            !required,
            "{variance:?}"
        );
    }
}

// Unfolded, a definition passed bare is a lambda, and the level its instance held is the level its binder is annotated at. Two lambdas apart there are read as the two instances are, with nothing required, at their function type and where a position hands conversion none.
#[test]
fn two_lambdas_apart_in_a_binders_annotation_are_left_to_their_function_type() {
    let carrier = Free::local(7_100, Some("A"));
    let lambda = |level: Level| Term::func([(carrier, Term::type_at(level))], nat(3));
    let at = Term::func_type([(carrier, Term::type_ground())], nat_type());

    for by in [By::Type(at), By::Lookup] {
        let mut context = context();
        let bounded = bounded(&mut context);
        assert_eq!(
            convert_by(
                &mut context,
                &by,
                &lambda(Level::meta(bounded)),
                &lambda(Level::zero())
            ),
            Ok(true)
        );
        assert!(
            context
                .finalize_universe_metas(
                    &BTreeSet::new(),
                    BTreeSet::from([bounded]),
                    BTreeSet::new(),
                    BTreeSet::new()
                )
                .is_ok()
        );

        let mut context = self::context();
        let this = open(&mut context);
        let that = open(&mut context);
        assert_eq!(
            convert_by(
                &mut context,
                &by,
                &lambda(Level::meta(this)),
                &lambda(Level::meta(that))
            ),
            Ok(true)
        );
        let scheme = context
            .finalize_universe_metas(
                &BTreeSet::new(),
                BTreeSet::from([this, that]),
                BTreeSet::new(),
                BTreeSet::new(),
            )
            .unwrap();
        assert_eq!(scheme.parameter_count, 1);
    }
}

// Passed bare the definition is a function, and two instances of it meet at a function type, where both sides are applied before either is read. So the pair is left to that type with nothing required, and recorded where an equation used to be: two open levels are joined when the declaration closes, and a level bounded away from the other side stays where its bound puts it. Carried invariant, the pair is the equation it was.
#[test]
fn a_definition_passed_bare_is_left_to_its_function_type() {
    for (variance, required) in [(Variance::Irrelevant, false), (Variance::Invariant, true)] {
        let carrier = Free::local(7_000, Some("A"));
        let at = Term::func_type([(carrier, Term::type_ground())], nat_type());

        let mut context = context();
        define_pick(&mut context, variance);
        let this = open(&mut context);
        let that = open(&mut context);
        assert_eq!(
            convert(
                &mut context,
                &at,
                &pick(Level::meta(this)),
                &pick(Level::meta(that))
            ),
            Ok(true)
        );
        let scheme = context
            .finalize_universe_metas(
                &BTreeSet::new(),
                BTreeSet::from([this, that]),
                BTreeSet::new(),
                BTreeSet::new(),
            )
            .unwrap();
        assert_eq!(scheme.parameter_count, 1, "{variance:?}");

        let mut context = self::context();
        define_pick(&mut context, variance);
        let bounded = bounded(&mut context);
        assert_eq!(
            convert(
                &mut context,
                &at,
                &pick(Level::meta(bounded)),
                &pick(Level::zero())
            ),
            Ok(true)
        );
        assert_eq!(
            closes(&mut context, BTreeSet::from([bounded])),
            !required,
            "{variance:?}"
        );
    }
}

// A group whose walk the budget cuts short is refused for the budget and files no vector: a reduction the budget refuses reads its term as holding every level it carries, so the vector left claims less than the family's own, and on record it would refuse two instances a later item compares, with no word of the budget.
#[test]
fn a_family_whose_walk_the_budget_cuts_short_files_no_vector() {
    for budget in [0, 100_000] {
        let mut context = Context::new(budget, SYNTAX);
        declare_held(&mut context);

        let recorded = record_variances(&mut context, &[nominal("Held")]);
        let filed = context
            .induct_decl(&nominal("Held"))
            .map(|declaration| declaration.variances().to_vec());
        match budget {
            0 => {
                let refused = recorded.expect_err("with no budget the group is refused");
                assert!(
                    matches!(refused.raised(), Error::ReduceExhausted { .. }),
                    "{refused:?}"
                );
                assert_eq!(filed, Some(Vec::new()), "and its entry keeps no vector");
            }
            _ => {
                recorded.expect("with the budget to unfold `Drop` the group is read whole");
                assert_eq!(filed, Some(vec![Variance::Irrelevant]));
            }
        }
    }
}

/// `let pair.{u}: {Type u, Nat} = (Nat, 3)` and `let held.{u}: {Type (u + 1)} = (Type u,)`, published with the vectors their values give them: the field a projection of `pair` reads holds no level, the one a projection of `held` reads holds its one.
fn define_records(context: &mut Context) {
    let level = || Level::param(UniverseParam(0));
    let scheme = UniverseContext {
        parameter_count: 1,
        quality_count: 0,
        constraints: Vec::new(),
    };
    let records = [
        (
            "pair",
            Term::tuple_type([
                (context.fresh(Some("first")), Term::type_at(level())),
                (context.fresh(Some("second")), nat_type()),
            ]),
            Term::tuple([nat_type(), nat(3)]),
        ),
        (
            "held",
            Term::tuple_type([(
                context.fresh(Some("first")),
                Term::type_at(level().succ().expect("a parameter has a successor")),
            )]),
            Term::tuple([Term::type_at(level())]),
        ),
    ];

    for (name, type_, body) in records {
        let vectors = definition_vectors(context, &scheme, &type_, &body)
            .expect("a record's value reads within the budget");
        let definition = Definition {
            name: nominal(name),
            kind: DefinitionKind::Authored,
            universe_context: scheme.clone(),
            proof: false,
            value_sort: None,
            type_,
            body,
        };
        context.define_declaring(
            &definition.name,
            &definition.type_,
            &definition.body,
            &definition.kind,
        );
        context.set_universe_context(&definition.name, scheme.clone());
        context.record_vectors(&definition.name, &vectors);
    }
}

/// The first field of the record `name` at `level`.
fn first(name: &str, level: Level) -> Term {
    Term::proj(Term::instance(nominal(name), vec![level]), 0)
}

// A field of a definition applied in full is that field's value once the definition unfolds: two projections apart in a level the value drops are one term, and two apart in a level it holds are two. The certifier's twin of this proposition shares the name.
#[test]
fn a_field_that_drops_a_level_is_one_term_at_two_instances() {
    for (record, converts) in [("pair", true), ("held", false)] {
        let mut context = context();
        define_records(&mut context);

        assert_eq!(
            conv(
                &mut context,
                &first(record, Level::zero()),
                &first(record, Level::constant(1))
            ) == Ok(true),
            converts,
            "{record}"
        );
    }
}

// Two projections apart in a level their field does not hold are one term, so a level bounded away from the other side is left where its bound puts it. Where the field holds the level, the pair is the equation it was, which the bound refuses where the declaration closes.
#[test]
fn a_field_of_a_definition_is_joined_where_it_can_be_and_never_required() {
    for (record, required) in [("pair", false), ("held", true)] {
        let mut context = context();
        define_records(&mut context);
        let bounded = bounded(&mut context);

        assert_eq!(
            conv(
                &mut context,
                &first(record, Level::meta(bounded)),
                &first(record, Level::zero())
            ),
            Ok(true),
            "{record}"
        );
        assert_eq!(
            closes(&mut context, BTreeSet::from([bounded])),
            !required,
            "{record}"
        );
    }
}

// A question asked with nothing committed passes a weak equation over, so what it answered is remembered. The same pair asked where it may commit is not answered from there: it records the equation, and the declaration closes the two levels as one.
#[test]
fn an_answer_reached_past_a_weak_equation_is_given_to_a_question_alone() {
    let mut context = context();
    declare_wrap(&mut context, Variance::Irrelevant);
    let this = open(&mut context);
    let that = open(&mut context);
    let [left, right] = [this, that].map(|level| wrap(Level::meta(level), nat_type()));

    assert_eq!(same_uncommitted(&mut context, &left, &right), Ok(true));
    let asked = Keyed::new(Conversion {
        by: By::Lookup,
        this: left.clone(),
        that: right.clone(),
        relation: Relation::Equal,
    });
    assert!(
        context.remembered_same(&asked).is_some(),
        "the question wrote nothing, so its answer is kept"
    );

    let committing = convert_under(
        &mut context,
        &Binders::default(),
        &Pairs::default(),
        &By::Lookup,
        &left,
        &right,
    );
    assert!(matches!(committing, Ok(Outcome::Converts)));
    let scheme = context
        .finalize_universe_metas(
            &BTreeSet::new(),
            BTreeSet::from([this, that]),
            BTreeSet::new(),
            BTreeSet::new(),
        )
        .unwrap();
    assert_eq!(scheme.parameter_count, 1, "the equation was recorded");
}

// Two uses apart in a level their value does not hold are one to a question, by that value, past the equation it withholds. The same pair asked where it may commit joins the two levels, whether or not a question met it first, so a declaration's levels do not follow who asked.
#[test]
fn an_answer_reached_past_a_withheld_equation_is_given_to_a_question_alone() {
    for questioned in [false, true] {
        let mut context = context();
        define_pick(&mut context, Variance::Invariant);
        let this = open(&mut context);
        let that = open(&mut context);
        let [left, right] =
            [this, that].map(|level| Term::apply(pick(Level::meta(level)), [nat_type()]));
        if questioned {
            assert_eq!(same_uncommitted(&mut context, &left, &right), Ok(true));
        }

        assert_eq!(conv(&mut context, &left, &right), Ok(true));
        let scheme = context
            .finalize_universe_metas(
                &BTreeSet::new(),
                BTreeSet::from([this, that]),
                BTreeSet::new(),
                BTreeSet::new(),
            )
            .unwrap();
        assert_eq!(scheme.parameter_count, 1, "questioned: {questioned}");
    }
}

/// `let keep(w: (Type) -> Type, n: Type) -> Type = w(n)`, and the type of its first parameter.
fn define_keep(context: &mut Context) -> Term {
    let [given, w, n] = ["given", "w", "n"].map(|hint| context.fresh(Some(hint)));
    let over = Term::func_type([(given, Term::type_ground())], Term::type_ground());
    let telescope = [(w, over.clone()), (n, Term::type_ground())];
    let body = Term::apply(Term::free_var(&w), [Term::free_var(&n)]);
    context.define_declaring(
        &nominal("keep"),
        &Term::func_type(telescope.clone(), Term::type_ground()),
        &Term::func(telescope, body),
        &DefinitionKind::Authored,
    );
    context.set_universe_context(&nominal("keep"), UniverseContext::empty());

    over
}

/// Two calls are compared by their arguments, and then by what they unfold to, which holds the same arguments, so a no that is not kept is worked out twice as often at each call further in. Two nests of forty calls over one family at two open levels are told apart within the budget, since a question keeps the no it reached past the equation it withheld. A run that may commit is not answered by that no: it joins the two levels, and the nests are one.
#[test]
fn a_no_reached_past_a_withheld_equation_is_worked_out_once() {
    let mut context = context();
    declare_wrap(&mut context, Variance::Invariant);
    let over = define_keep(&mut context);
    let w = context.fresh(Some("w"));
    context.assume(&w, &over);
    let [left, right] = [(); 2].map(|()| {
        let foot = wrap(Level::meta(open(&mut context)), nat_type());

        (0..40).fold(foot, |inner, _| {
            Term::apply(
                Term::instance(nominal("keep"), Vec::<Level>::new()),
                [Term::free_var(&w), inner],
            )
        })
    });

    assert_eq!(same_uncommitted(&mut context, &left, &right), Ok(false));
    assert_eq!(conv(&mut context, &left, &right), Ok(true));
}
