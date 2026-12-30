//! An inductive match: its coverage and default, its goal over an indexed family, and the hidden payloads an arm leaves out or names under their mark.

use {
    crate::elaborate::test_support::*,
    crate::*,
    curios_common::Plicity,
    curios_core::{
        Atom, Build, Carrier, Cases, Exhaustion, Free, GroundSort, InductArm, InductDecl,
        Intrinsic, Level, Many, Match, Scope, Subterm, Telescope, Term, Two,
        UniverseConstraintOrigin, UniverseContext, UniverseRole, test_support::BuildMatch,
    },
    curios_surface::embed,
};

#[test]
fn inductive_match_default_relaxes_coverage() {
    let mut context = context();
    register_opt(&mut context);

    // `#{goal = Nat, cases = {family = /Opt}} match some(5) | none() => 0 | _ => 99 end` — only `none` is enumerated; the un-written `some` constructor is covered by the catch-all, so this otherwise-incomplete match elaborates, at its goal.
    let term = Term::induct_match_default(
        nominal("Opt"),
        Term::variant(nominal("Opt"), Vec::<Term>::new(), "some", [nat_lit(5)]),
        nat(),
        [("none", Vec::<Free>::new(), nat_lit(0))],
        nat_lit(99),
    );

    let (_, type_) = elaborate(&mut context, &embed(&term), Mode::Infer).unwrap();
    assert_eq!(type_, nat());
}

#[test]
fn inductive_match_missing_arm_without_default_is_rejected() {
    let mut context = context();
    register_opt(&mut context);

    // The same match without the catch-all: `some` is genuinely missing from an unindexed inductive, so coverage fails.
    let term = Term::induct_match(
        nominal("Opt"),
        Term::variant(nominal("Opt"), Vec::<Term>::new(), "some", [nat_lit(5)]),
        nat(),
        [("none", Vec::<Free>::new(), nat_lit(0))],
    );

    let refused = elaborate(&mut context, &embed(&term), Mode::Infer).unwrap_err();
    assert!(
        matches!(refused.raised(), Error::MatchCaseMissing { tag, .. } if tag == "some"),
        "{refused:?}"
    );
}

// induct Tagged : Type | tag(@n : Nat, x : Nat) end — a hidden payload ahead of a plain one, the least telescope an arm's binders are aligned against — and a variable of it, the scrutinee: a match on a value written out would be the arm it takes.
fn register_tagged(context: &mut Context) -> Free {
    let hidden = context.fresh(Some("n"));
    let plain = context.fresh(Some("x"));
    context
        .register_induct(
            &nominal("Tagged"),
            InductDecl::new(
                UniverseContext::empty(),
                Telescope::done(Telescope::done(())),
                Vec::from([(
                    Atom::from("tag"),
                    curios_core::test_support::case(
                        0,
                        Telescope::build([(hidden, nat()), (plain, nat())], Vec::new()),
                        vec![Plicity::Implicit, Plicity::Explicit],
                    ),
                )])
                .try_into()
                .unwrap(),
                GroundSort::Type(Level::zero()),
                true,
            ),
        )
        .unwrap();
    let tagged = context.fresh(Some("t"));
    context.assume(
        &tagged,
        &Term::induct_type(nominal("Tagged"), Vec::<Term>::new(), Vec::<Term>::new()),
    );

    tagged
}

// `match <tagged> | tag(<binders>) => <body> end` as lowering writes it, its goal a hole and the arm's binders under the marks written. A match that states its goal is one elaboration built, whose arms bind every payload.
fn match_tagged(tagged: &Free, binders: &[(Plicity, &Free)], body: Term) -> Term {
    let names = binders.iter().map(|(_, name)| *name).collect::<Vec<_>>();
    Subterm::Match(Match {
        head: Term::free_var(tagged),
        goal: Term::hole(0),
        cases: Cases::Induct {
            family: nominal("Tagged"),
            cases: Vec::from([(
                Atom::from("tag"),
                InductArm::new(
                    Scope::close(Many(names.len()), &names, body),
                    binders.iter().map(|(mark, _)| *mark).collect(),
                ),
            )]),
            default: None,
            stated: None,
        },
    })
    .into()
}

// The marks of the one arm an elaborated match over `Tagged` holds.
fn arm_marks(term: &Term) -> Vec<Plicity> {
    let Subterm::Match(Match {
        cases: Cases::Induct { cases, .. },
        ..
    }) = &**term
    else {
        panic!("expected an inductive match, got {term:?}");
    };
    cases[0].1.plicities().to_vec()
}

// An arm writes the plain payloads and leaves the hidden one out, as the call that builds the value does. The elaborated arm binds every payload under the constructor's marks, so it is elaborated again unchanged.
#[test]
fn an_arm_leaves_a_hidden_payload_out() {
    let mut context = context();
    let tagged = register_tagged(&mut context);
    let x = context.fresh(Some("x"));
    let term = match_tagged(&tagged, &[(Plicity::Explicit, &x)], Term::free_var(&x));

    let due = Mode::Check(Expectation::own(nat()));
    let (elaborated, type_) = elaborate(&mut context, &embed(&term), due).unwrap();
    assert_eq!(type_, nat());
    assert_eq!(
        arm_marks(&elaborated),
        [Plicity::Implicit, Plicity::Explicit]
    );

    let (again, _) = elaborate(&mut context, &embed(&elaborated), Mode::Infer).unwrap();
    assert_eq!(again, elaborated);
}

// A hidden payload is written under its mark, ahead of the plain payload it precedes, where the arm names it.
#[test]
fn an_arm_names_a_hidden_payload_under_its_mark() {
    let mut context = context();
    let tagged = register_tagged(&mut context);
    let n = context.fresh(Some("n"));
    let x = context.fresh(Some("x"));
    let term = match_tagged(
        &tagged,
        &[(Plicity::Implicit, &n), (Plicity::Explicit, &x)],
        Term::free_var(&n),
    );

    let due = Mode::Check(Expectation::own(nat()));
    let (elaborated, type_) = elaborate(&mut context, &embed(&term), due).unwrap();
    assert_eq!(type_, nat());
    assert_eq!(
        arm_marks(&elaborated),
        [Plicity::Implicit, Plicity::Explicit]
    );
}

// An arm's refusals are a lambda's: plain binders are counted against plain payloads, a mark of the other kind is out of order, and a marked binder with no hidden payload left stands at a plain payload or at nothing.
#[test]
fn an_arm_that_misaligns_is_refused_as_a_lambda_is() {
    let mut context = context();
    let tagged = register_tagged(&mut context);
    let n = context.fresh(Some("n"));
    let x = context.fresh(Some("x"));
    let mut refusal = |binders: &[(Plicity, &Free)]| {
        let term = match_tagged(&tagged, binders, nat_lit(0));
        let due = Mode::Check(Expectation::own(nat()));
        elaborate(&mut context, &embed(&term), due).unwrap_err()
    };

    assert!(matches!(
        refusal(&[(Plicity::Explicit, &n), (Plicity::Explicit, &x)]),
        Error::CtorArityMismatch {
            expected: 1,
            got: 2,
            ..
        }
    ));
    assert!(matches!(
        refusal(&[]),
        Error::CtorArityMismatch {
            expected: 1,
            got: 0,
            ..
        }
    ));
    assert!(matches!(
        refusal(&[(Plicity::Witness, &n), (Plicity::Explicit, &x)]),
        Error::HiddenMemberOutOfOrder {
            written: Plicity::Witness,
            slot: Plicity::Implicit,
            ..
        }
    ));
    assert!(matches!(
        refusal(&[(Plicity::Implicit, &n), (Plicity::Implicit, &x)]),
        Error::BinderPlicityMismatch {
            site: BinderSite::Payload { .. },
            position: 2,
            expected: Plicity::Explicit,
            written: Plicity::Implicit,
            ..
        }
    ));
    assert!(matches!(
        refusal(&[(Plicity::Explicit, &x), (Plicity::Implicit, &n)]),
        Error::HiddenMemberWithoutSlot {
            written: Plicity::Implicit
        }
    ));
}

// induct Flag : (b : Nat) -> Type | off() : (0) | on() : (1) end — the minimal indexed family, for the indices a catch-all is checked at.
fn register_flag(context: &mut Context) {
    let index = context.fresh(Some("b"));
    context
        .register_induct(
            &nominal("Flag"),
            InductDecl::new(
                UniverseContext::empty(),
                Telescope::done(Telescope::build([(index, nat())], ())),
                Vec::from([
                    (
                        Atom::from("off"),
                        curios_core::test_support::case(
                            0,
                            Telescope::done(vec![nat_lit(0)]),
                            vec![],
                        ),
                    ),
                    (
                        Atom::from("on"),
                        curios_core::test_support::case(
                            0,
                            Telescope::done(vec![nat_lit(1)]),
                            vec![],
                        ),
                    ),
                ])
                .try_into()
                .unwrap(),
                GroundSort::Type(Level::zero()),
                true,
            ),
        )
        .unwrap();
}

#[test]
fn inductive_match_default_is_allowed_on_an_indexed_family() {
    let mut context = context();
    register_flag(&mut context);

    // A `| _ =>` catch-all over an indexed family: the enumerated arm is checked at its own case target index and the default at the scrutinee's actual one.
    let term: Term = Subterm::Match(Match {
        head: Term::variant(
            nominal("Flag"),
            Vec::<Term>::new(),
            "on",
            Vec::<Term>::new(),
        ),
        goal: nat(),
        cases: Cases::Induct {
            family: nominal("Flag"),
            cases: Vec::from([(
                Atom::from("on"),
                InductArm::new(Scope::close::<Term, Free>(Many(0), &[], nat_lit(0)), vec![]),
            )]),
            default: Some(nat_lit(1)),
            stated: None,
        },
    })
    .into();

    let (_, type_) = elaborate(&mut context, &embed(&term), Mode::Infer).unwrap();
    assert_eq!(type_, nat());
}

fn truth(value: bool) -> Term {
    Term::intrinsic(Intrinsic::Bool(value))
}

// A match that states its goal is one elaboration built: an arm its scrutinee never takes is left as it stands, and one it takes, or may take, is refused. The arm refused is a truth value where a `Nat` is due. A scrutinee whose case is known leaves of the match the arm it takes, and the other is not refused for that. A payload that is an expression leaves the match standing, its dead arm as it was built.
#[test]
fn an_arm_of_a_built_match_is_left_where_its_scrutinee_is_another_case() {
    let mut context = context();
    register_opt(&mut context);
    let [flag, count, bound, atom, tail] =
        ["b", "c", "n", "a", "t"].map(|name| context.fresh(Some(name)));
    context.assume(&flag, &Term::intrinsic(Intrinsic::BoolType));
    context.assume(&count, &nat());

    let on_bool = |head: Term, goal: Term| Term::bool_match(head, goal, nat_lit(0), truth(true));
    let on_nat = |head| Term::nat_match(nat_lit(head), nat(), truth(true), &bound, nat_lit(1));
    let on_opt = |tag: &str, payload: Vec<Term>| {
        Term::induct_match(
            nominal("Opt"),
            Term::variant(nominal("Opt"), Vec::<Term>::new(), tag, payload),
            nat(),
            [
                ("none", Vec::<Free>::new(), nat_lit(0)),
                ("some", vec![bound], truth(true)),
            ],
        )
    };
    let on_list = |items: Vec<Term>| -> Term {
        Subterm::Match(Match {
            head: Term::intrinsic(Intrinsic::List {
                element: nat(),
                items: items.into(),
            }),
            goal: nat(),
            cases: Cases::FreeMonoid {
                carrier: Carrier::List {
                    elem: nat(),
                    empty_case: nat_lit(0),
                    cons_case: Scope::close(Two, &[&atom, &tail], truth(true)),
                },
            },
        })
        .into()
    };
    let past = Term::intrinsic(Intrinsic::nat_add(Term::free_var(&count), nat_lit(1)));
    let standing = Term::induct_match(
        nominal("Opt"),
        Term::variant(nominal("Opt"), Vec::<Term>::new(), "some", [past]),
        nat(),
        [
            ("none", Vec::<Free>::new(), truth(true)),
            ("some", vec![bound], nat_lit(1)),
        ],
    );
    let mut elaborated = |term: &Term| {
        elaborate(
            &mut context,
            &embed(term),
            Mode::Check(Expectation::own(nat())),
        )
        .map_err(|error| error.shown(&mut context))
    };

    for never_taken in [
        on_bool(truth(false), nat()),
        on_opt("none", vec![]),
        on_list(vec![]),
    ] {
        assert_eq!(elaborated(&never_taken).unwrap().0, nat_lit(0));
    }
    assert_eq!(elaborated(&on_nat(3)).unwrap().0, nat_lit(1));
    assert_eq!(elaborated(&standing).unwrap().0, standing);
    for taken in [
        on_bool(truth(true), nat()),
        on_bool(Term::free_var(&flag), nat()),
        on_nat(0),
        on_opt("some", vec![nat_lit(5)]),
        on_list(vec![nat_lit(5)]),
    ] {
        let refused = elaborated(&taken).unwrap_err();
        assert!(
            matches!(refused.raised(), Error::TypeMismatch { .. }),
            "{refused:?}"
        );
    }
    // The same dead arm under a goal nothing states is an arm somebody wrote.
    assert!(matches!(
        elaborated(&on_bool(truth(false), Term::hole(0))),
        Err(Error::InArms { arms, .. }) if matches!(arms.as_slice(), [EnclosingArm::Dead(..)])
    ));
}

// Whether a guard rules its arm out is no answer where the guard was not computed to its end: a budget spent asking is handed up as spent, and never as a guard that says nothing. The control computes the same guard on the declaration's budget.
#[test]
fn a_guard_the_budget_does_not_reach_hands_the_spent_budget_up() {
    let mut context = context();
    let guard = Term::intrinsic(Intrinsic::nat_le(nat_lit(3), nat_lit(2)));

    let spent = context.aside(1, |context| refuted_guard(context, &guard, &truth(true)));
    assert!(matches!(spent, Err(error) if error.is_exhausted()));

    let asked = refuted_guard(&mut context, &guard, &truth(true));
    assert!(matches!(asked, Ok(Some(DeadArm::Guard { .. }))));
}

// A match elaboration built, on a value whose case an arm around it says, is given back as it was built where elaboration built that arm too: outside the arm conversion tells the two apart. Under an arm a program wrote it is the arm it takes, which conversion holds one with it there.
#[test]
fn a_built_match_is_the_arm_it_takes_where_an_arm_a_program_wrote_says_its_case() {
    let mut context = context();
    let [number, outer, inner] = ["n", "k", "j"].map(|name| context.fresh(Some(name)));
    context.assume(&number, &nat());
    let on_number = |goal: Term, predecessor: &Free, successor: Term| {
        Term::nat_match(
            Term::free_var(&number),
            goal,
            nat_lit(0),
            predecessor,
            successor,
        )
    };
    let within = on_number(nat(), &inner, Term::free_var(&inner));
    let mut elaborated = |term: &Term| {
        let mode = Mode::Check(Expectation::own(nat()));
        elaborate(&mut context, &embed(term), mode).unwrap().0
    };

    let built = on_number(nat(), &outer, within.clone());
    assert_eq!(elaborated(&built), built);

    let written = on_number(Term::hole(0), &outer, within);
    let taken = on_number(nat(), &outer, Term::free_var(&outer));
    assert_eq!(elaborated(&written), taken);
}

// A match elaboration built stands where a type above its own is asked of it, as any term does: it is the same match, every goal in it as it was typed, and the levels are held to that. A type a call copies fills an argument at a universe of that argument's own. Below its own type it is a term of none, so it is checked there: each goal is restated, and the second match is the arm it takes.
#[test]
fn a_built_match_stands_as_it_was_built_at_a_type_above_its_own() {
    let mut context = context();
    let [number, outer, inner] = ["n", "k", "j"].map(|name| context.fresh(Some(name)));
    context.assume(&number, &nat());
    let on_number = |goal: &Term, predecessor: &Free, successor: Term| {
        Term::nat_match(
            Term::free_var(&number),
            goal.clone(),
            nat(),
            predecessor,
            successor,
        )
    };
    let taken = Term::intrinsic(Intrinsic::BoolType);
    let built = |goal: &Term| on_number(goal, &outer, on_number(goal, &inner, taken.clone()));
    let checked = |context: &mut Context, term: &Term, at: &Term| {
        let mode = Mode::Check(Expectation::own(at.clone()));
        elaborate(context, &embed(term), mode).unwrap().0
    };
    let [low, high] = [Level::zero(), Level::zero().succ().unwrap()].map(Term::type_at);

    for at in [&low, &high] {
        assert_eq!(checked(&mut context, &built(&low), at), built(&low));
    }
    assert_eq!(
        checked(&mut context, &built(&high), &low),
        on_number(&low, &outer, taken.clone())
    );

    let open = Level::meta(context.universes_mut().fresh(UniverseRole::Flexible, None));
    let at = Term::type_at(open.clone());
    assert_eq!(checked(&mut context, &built(&high), &at), built(&high));
    assert!(context.universes().consistent());
    context
        .universes_mut()
        .add_leq(open, Level::zero(), UniverseConstraintOrigin::Converted)
        .unwrap();
    assert!(!context.universes().consistent());
}

// A match elaboration built on a proof states the instance the proof was at. In an arm that is read again the proof may be at another, the arm's steps having made it so, and neither the match nor one around it is a term as it was built: what its check rebuilds states the proof's own instance.
#[test]
fn a_built_match_in_an_arm_read_again_states_the_instance_its_proof_is_at() {
    let mut context = context();
    let family = nominal("Nought");
    let index = context.fresh(None);
    context
        .register_induct(
            &family,
            InductDecl::new(
                UniverseContext::empty(),
                Telescope::done(Telescope::build([(index, nat())], ())),
                Vec::from([(
                    Atom::from("nought"),
                    curios_core::test_support::case(0, Telescope::done(vec![nat_lit(0)]), vec![]),
                )])
                .try_into()
                .unwrap(),
                GroundSort::Prop(Level::zero()),
                true,
            ),
        )
        .unwrap();
    let [here, there, proof, flag] = ["n", "m", "p", "b"].map(|name| context.fresh(Some(name)));
    let at =
        |index: &Free| Term::induct_type(family, Vec::<Term>::new(), vec![Term::free_var(index)]);
    context.assume(&here, &nat());
    context.assume(&there, &nat());
    context.assume(&proof, &at(&here));
    context.assume(&flag, &Term::intrinsic(Intrinsic::BoolType));
    let arm = InductArm::new(Scope::close::<Term, Free>(Many(0), &[], nat_lit(1)), vec![]);
    let built = |index: &Free| -> Term {
        Subterm::Match(Match {
            head: Term::free_var(&proof),
            goal: nat(),
            cases: Cases::Induct {
                family,
                cases: vec![(Atom::from("nought"), arm.clone())],
                default: None,
                stated: Some(at(index)),
            },
        })
        .into()
    };
    let around =
        |matched: Term| Term::bool_match(Term::free_var(&flag), nat(), matched, nat_lit(2));
    let mut read_again = |term: Term| {
        context.reading_again(|context| {
            let mode = Mode::Check(Expectation::own(nat()));
            elaborate(context, &embed(&term), mode).unwrap().0
        })
    };

    for index in [&here, &there] {
        assert_eq!(read_again(built(index)), built(&here));
        assert_eq!(read_again(around(built(index))), around(built(&here)));
    }
}

// Outside an oracle an arm that holds an unsolved metavariable is refused though it is never taken: left unchecked, nothing would solve it.
#[test]
fn an_arm_of_a_built_match_that_holds_a_metavariable_is_left_in_an_oracle_alone() {
    let mut context = context();
    let open = Term::intrinsic(Intrinsic::nat_add(truth(true), Term::hole(0)));
    let term = embed(&Term::bool_match(truth(false), nat(), nat_lit(0), open));
    let check =
        |context: &mut Context| elaborate(context, &term, Mode::Check(Expectation::own(nat())));

    let refused = check(&mut context).unwrap_err().shown(&mut context);
    assert!(
        matches!(refused.raised(), Error::TypeMismatch { .. }),
        "{refused:?}"
    );
    assert!(context.with_oracle(check).is_ok());
}
