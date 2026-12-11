//! Beta, zeta, iota, projection and eta, and the metavariable arms.

use {
    super::test_support::*,
    crate::*,
    curios_analysis::{test_support::*, unfold_rec, unfold_rec_apply},
    curios_common::Qualifier,
    curios_core::{
        Apply, Atom, Bound, Build, Cost, DefinitionKind, Exhaustion, Free, Global, InductDecl,
        Intrinsic, Level, MetavarId, MetavarOrigin, Nat, RecGroup, RecMember, Subterm, Telescope,
        Term, UniverseContext, UniverseParam, Universes, looks, test_support::BuildMatch,
    },
};

#[test]
fn apply_beta_reduces() {
    let mut context = context();
    let x = context.fresh(Some("x"));

    let term: Term = Term::apply(
        Term::func([(x, Term::type_ground())], Term::free_var(&x)),
        [nat(1)],
    );

    assert_eq!(reduce(&mut context, term.clone()), Ok(nat(1)));
}

/// A chain is charged the two handles of a group's entry where it first enters the group, and nothing where it calls in the group again, as the certifier charges it.
///
/// Mutation-checked: with the charge left out, the first call of a group costs what the next does.
#[test]
fn a_chain_is_charged_for_each_group_it_enters_once() {
    let mut context = context();
    let [n, one, other] = ["n", "one", "other"].map(|hint| context.fresh(Some(hint)));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let call = |member: Free, answered: usize, argument: usize| {
        let group = RecGroup::closing(vec![RecMember {
            label: member,
            type_: Term::func_type([(n, nat_type.clone())], nat_type.clone()),
            body: Term::func([(n, nat_type.clone())], nat(answered)),
        }]);

        Term::apply(Term::rec_proj(group, 0), [nat(argument)])
    };

    let mut calls = super::Unfolded::forced(None, &nat(0));
    let [entered, stayed, left] =
        [call(one, 1, 0), call(one, 1, 1), call(other, 2, 0)].map(|call| {
            let before = context.consumed().units();
            calls.record(&context, call).expect("the entry is afforded");

            context.consumed().units() - before
        });
    assert_eq!([entered, stayed, left], [Cost::buffer(2).get(), 0, entered]);
}

/// A call nothing unfolds is handed back as the term forced, an application's and a projection's alike, and never as an equal term built again from its parts.
///
/// Mutation-checked: with either built again where nothing unfolds it, another allocation is handed back.
#[test]
fn a_call_nothing_unfolds_is_handed_back_as_the_term_forced() {
    let mut context = context();
    let [n, second, pred, held, pair, x] =
        ["n", "second", "pred", "held", "pair", "x"].map(|hint| context.fresh(Some(hint)));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let member = |name: Free, type_: Term, known: Term| {
        let body = Term::nat_match(
            Term::free_var(&x),
            type_.clone(),
            known,
            &pred,
            Term::free_var(&name),
        );

        Term::rec_proj(
            RecGroup::closing(vec![RecMember {
                label: name,
                type_,
                body,
            }]),
            0,
        )
    };
    let function = member(
        held,
        Term::func_type([(n, nat_type.clone())], nat_type.clone()),
        Term::func([(n, nat_type.clone())], Term::free_var(&n)),
    );
    let record = member(
        pair,
        Term::tuple_type([(n, nat_type.clone()), (second, nat_type)]),
        Term::tuple([nat(0), nat(1)]),
    );

    for call in [Term::apply(function, [nat(0)]), Term::proj(record, 0)] {
        let kept = super::force_rec(&mut context, call.clone()).expect("the call forces");
        assert_eq!(kept.identity(), call.identity(), "{kept:?}");
    }
}

/// A stuck form is kept unwalked where its chain recorded no call, and walked where it recorded one the form does not name.
///
/// Mutation-checked: with the form walked whatever was recorded, the first costs the looks the second does.
#[test]
fn a_stuck_form_no_call_led_to_is_not_walked() {
    const SIZE: usize = 1_000;
    let mut context = context();
    let [n, pred, member, tip] =
        ["n", "pred", "member", "tip"].map(|hint| context.fresh(Some(hint)));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let added = (0..SIZE).fold(Term::free_var(&tip), |sum, _| {
        Term::intrinsic(Intrinsic::nat_add(sum, nat(1)))
    });
    let form = Term::nat_match(Term::free_var(&tip), nat_type.clone(), added, &pred, nat(0));
    let group = RecGroup::closing(vec![RecMember {
        label: member,
        type_: Term::func_type([(n, nat_type.clone())], nat_type.clone()),
        body: Term::func([(n, nat_type)], nat(0)),
    }]);
    let call = Term::apply(Term::rec_proj(group.clone(), 0), [nat(0)]);

    let looked = |calls: super::Unfolded| {
        let before = looks();
        let kept = calls.kept(form.clone());
        let looked = looks() - before;
        assert_eq!(kept, form);

        looked
    };
    let walked = looked(super::Unfolded::forced(Some(group), &call));
    assert!(
        walked >= SIZE as u64,
        "the form is walked, and {walked} looks are too few for it"
    );
    assert_eq!(looked(super::Unfolded::forced(None, &form)), 0);
}

/// Asking which of the groups a chain entered its stuck form names is one walk of that form, however many they are: what more groups add to the looks is the same over a form of any size, where a walk for each would add the form's size each time. The chain is `count` functions, each a group that calls the next at zero and the last of which answers its second argument, a stuck form of `size` additions that names none of them.
///
/// Mutation-checked: with the form walked once for each group, what the groups add grows with the form.
#[test]
fn a_stuck_form_is_walked_once_however_many_groups_its_chain_entered() {
    const SIZES: [usize; 2] = [1_000, 4_000];
    let looked = |count: usize, size: usize| {
        let mut context = context();
        let [n, value, pred, member, tip] =
            ["n", "value", "pred", "member", "tip"].map(|hint| context.fresh(Some(hint)));
        let nat_type = Term::intrinsic(Intrinsic::NatType);
        let type_ = Term::func_type(
            [(n, nat_type.clone()), (value, nat_type.clone())],
            nat_type.clone(),
        );
        let passing = |at: usize| Global::Authored(Qualifier::from([format!("pass{at}").as_str()]));
        for at in 0..count {
            let answered = match at + 1 == count {
                true => Term::free_var(&value),
                false => Term::apply(
                    Term::instance(passing(at + 1), Universes::default()),
                    [nat(0), Term::free_var(&value)],
                ),
            };
            let body = Term::func(
                [(n, nat_type.clone()), (value, nat_type.clone())],
                Term::nat_match(
                    Term::free_var(&n),
                    nat_type.clone(),
                    answered,
                    &pred,
                    Term::apply(
                        Term::free_var(&member),
                        [Term::free_var(&pred), Term::free_var(&value)],
                    ),
                ),
            );
            let group = RecGroup::closing(vec![RecMember {
                label: member,
                type_: type_.clone(),
                body,
            }]);
            context.define_declaring(
                &passing(at),
                &type_,
                &Term::rec_proj(group, 0),
                &DefinitionKind::Authored,
            );
        }
        context.assume(&tip, &nat_type);
        let added = (0..size).fold(Term::free_var(&tip), |sum, _| {
            Term::intrinsic(Intrinsic::nat_add(sum, nat(1)))
        });
        let form = Term::nat_match(Term::free_var(&tip), nat_type, added, &pred, nat(0));
        let chain = Term::apply(
            Term::instance(passing(0), Universes::default()),
            [nat(0), form],
        );

        let before = looks();
        let answer = reduce_forced(&mut context, chain).expect("the chain forces");
        let looked = looks() - before;
        assert!(
            answer.called_member().is_none(),
            "the chain ends on its answer"
        );
        assert!(
            looked >= size as u64,
            "the form is walked, and {looked} looks are too few for it"
        );

        looked
    };

    let [small, large] = SIZES.map(|size| looked(32, size) - looked(4, size));
    let further = (SIZES[1] - SIZES[0]) as u64;
    assert!(
        large < small + further,
        "28 groups more add {small} looks over the small form and {large} over the large one, where one walk more of what the large one adds is over {further}"
    );
}

#[test]
fn recursive_application_stays_folded_until_its_result_is_demanded() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let pred = context.fresh(Some("pred"));
    let countdown = context.fresh(Some("countdown"));
    let x = context.fresh(Some("x"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let body = Term::func(
        [(n, nat_type.clone())],
        Term::nat_match(
            Term::free_var(&n),
            nat_type.clone(),
            nat(0),
            &pred,
            Term::apply(Term::free_var(&countdown), [Term::free_var(&pred)]),
        ),
    );

    let neutral = Term::rec(
        [RecMember {
            label: countdown,
            type_: Term::func_type([(n, nat_type.clone())], nat_type.clone()),
            body: body.clone(),
        }],
        Term::apply(Term::free_var(&countdown), [Term::free_var(&x)]),
    );
    let Subterm::Rec(rec) = Term::unwrap_or_clone(neutral) else {
        unreachable!()
    };
    let opened = unfold_rec(&mut context, rec).expect("opening a group's tail is affordable");
    let reduced = reduce(&mut context, opened).expect("ordinary reduction should terminate");
    assert!(matches!(
        &*reduced,
        Subterm::Apply(Apply { head, .. }) if head.as_rec_proj().is_some()
    ));

    let concrete = Term::rec(
        [RecMember {
            label: countdown,
            type_: Term::func_type([(n, nat_type.clone())], nat_type),
            body,
        }],
        Term::apply(Term::free_var(&countdown), [nat(2)]),
    );
    assert_eq!(reduce_forced(&mut context, concrete), Ok(nat(0)));
}

/// A member whose result is a function, forced where it is applied past its own parameters: `f(2)(y)` is the call `f(2)` applied to `y`, so the force reaches through the outer application to the call, and `y`, symbolic, rides along to the answer. Read one level deep, the outer application would be a neutral the force hands back folded.
#[test]
fn a_recursive_call_applied_past_its_parameters_unfolds_when_forced() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let pred = context.fresh(Some("pred"));
    let f = context.fresh(Some("f"));
    let x = context.fresh(Some("x"));
    let y = context.fresh(Some("y"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let arrow = Term::func_type([(x, nat_type.clone())], nat_type.clone());
    let called = |on: &Free, argument: Term| {
        Term::apply(
            Term::apply(Term::free_var(&f), [Term::free_var(on)]),
            [argument],
        )
    };
    let body = Term::func(
        [(n, nat_type.clone())],
        Term::nat_match(
            Term::free_var(&n),
            arrow.clone(),
            Term::func([(x, nat_type.clone())], Term::free_var(&x)),
            &pred,
            Term::func([(x, nat_type.clone())], called(&pred, Term::free_var(&x))),
        ),
    );

    let term = Term::rec(
        [RecMember {
            label: f,
            type_: Term::func_type([(n, nat_type)], arrow),
            body,
        }],
        Term::apply(
            Term::apply(Term::free_var(&f), [nat(2)]),
            [Term::free_var(&y)],
        ),
    );

    assert_eq!(reduce_forced(&mut context, term), Ok(Term::free_var(&y)));
}

#[test]
fn an_application_whose_group_dissolved_to_its_member_still_unfolds() {
    let mut context = context();
    let n = context.fresh(Some("n"));
    let unused = context.fresh(Some("unused"));
    let value = context.fresh(Some("value"));
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let identity = Term::func([(n, nat_type.clone())], Term::free_var(&n));

    // A group whose member never mentions itself has no fixed point to keep, so opening its tail reduces past the projection to the member's own value and `expose_rec_tail` leaves a `Func`. Taking the step only on a projection would decline here with that `Func` in hand, and the caller would keep the folded spelling — which the positivity walk reads at `Mixed`, so an `induct`'s type constructor reached through this spelling would stop composing.
    let term: Term = Term::apply(
        Term::rec(
            [RecMember {
                label: unused,
                type_: Term::func_type([(n, nat_type)], Term::intrinsic(Intrinsic::NatType)),
                body: identity.clone(),
            }],
            identity,
        ),
        [Term::free_var(&value)],
    );
    let Subterm::Apply(apply) = Term::unwrap_or_clone(term) else {
        unreachable!()
    };

    assert_eq!(
        unfold_rec_apply(&mut context, apply),
        Ok(Some(Term::free_var(&value)))
    );
}

#[test]
fn inductive_match_selects_case_and_projects_payload() {
    let mut context = context();
    let x = context.fresh(Some("x"));

    // Dispatch inspects the reduced head's `Variant`; the arm's binder is bound call-by-name to the flat projection `head.1`, which then reduces to the payload component.
    let term: Term = Term::induct_match(
        nominal("E"),
        Term::variant(nominal("E"), Vec::<Term>::new(), "some", [nat(42)]),
        Term::intrinsic(Intrinsic::NatType),
        [
            ("none", Vec::<Free>::new(), nat(0)),
            ("some", vec![x], Term::free_var(&x)),
        ],
    );

    assert_eq!(reduce(&mut context, term), Ok(nat(42)));
}

#[test]
fn inductive_match_absent_tag_takes_default() {
    let mut context = context();

    // The scrutinee is `some(42)`, but only `none` has an explicit arm; the `some` tag is absent from the cases, so dispatch falls through to the binding-free `| _ =>` default (no payload projected).
    let term: Term = Term::induct_match_default(
        nominal("E"),
        Term::variant(nominal("E"), Vec::<Term>::new(), "some", [nat(42)]),
        Term::intrinsic(Intrinsic::NatType),
        [("none", Vec::<Free>::new(), nat(0))],
        nat(99),
    );

    assert_eq!(reduce(&mut context, term), Ok(nat(99)));
}

#[test]
fn inductive_match_present_tag_ignores_default() {
    let mut context = context();
    let x = context.fresh(Some("x"));

    // With the `some` arm present, dispatch selects it (binding the payload) rather than the default — the default is only for absent tags.
    let term: Term = Term::induct_match_default(
        nominal("E"),
        Term::variant(nominal("E"), Vec::<Term>::new(), "some", [nat(42)]),
        Term::intrinsic(Intrinsic::NatType),
        [
            ("none", Vec::<Free>::new(), nat(0)),
            ("some", vec![x], Term::free_var(&x)),
        ],
        nat(99),
    );

    assert_eq!(reduce(&mut context, term), Ok(nat(42)));
}

/// A match taking a proof into data stands while the instance it states holds a metavariable no solution has landed for, and fires on that instance once one has. Over `induct Zero : (n : Nat) -> Prop | zero() : (0)`, `match p | zero() => 7 end` stating `Zero(?m)` is left as it is, whether `p` is a variable or the constructor's own value, whose arm the ordinary rule would take; with `?m` solved to `0` each is `7`, the variable unread.
///
/// Mutation-checked: with an open instance answered as one that says nothing, the match on the constructor's value fires before the solution lands.
#[test]
fn a_proofs_match_stands_while_the_instance_it_states_is_open() {
    let mut context = context();
    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let index = context.fresh(Some("n"));
    let zero = nominal("Zero");
    context
        .register_induct(
            &zero,
            InductDecl::new(
                UniverseContext::empty(),
                Telescope::done(Telescope::build([(index, nat_type.clone())], ())),
                vec![(
                    Atom::from("zero"),
                    curios_core::test_support::case(0, Telescope::done(vec![nat(0)]), Vec::new()),
                )]
                .try_into()
                .unwrap(),
                Term::prop(),
                true,
            ),
        )
        .unwrap();
    context.birth_metavar(MetavarId(0), Vec::new(), nat_type.clone());

    let stated = Term::induct_type(zero, Vec::<Term>::new(), [Term::hole(0)]);
    let eliminated = |proof: Term| {
        Term::induct_match(
            zero,
            proof,
            nat_type.clone(),
            [("zero", Vec::<Free>::new(), nat(7))],
        )
        .stating(stated.clone())
    };
    let variable = context.fresh(Some("p"));
    let of_a_variable = eliminated(Term::free_var(&variable));
    let of_a_value = eliminated(Term::variant(
        zero,
        Vec::<Term>::new(),
        "zero",
        Vec::<Term>::new(),
    ));

    assert_eq!(
        reduce(&mut context, of_a_variable.clone()),
        Ok(of_a_variable.clone())
    );
    assert_eq!(
        reduce(&mut context, of_a_value.clone()),
        Ok(of_a_value.clone())
    );

    context.solve_metavar(MetavarId(0), nat(0));

    assert_eq!(reduce(&mut context, of_a_variable), Ok(nat(7)));
    assert_eq!(reduce(&mut context, of_a_value), Ok(nat(7)));
}

#[test]
fn nat_fold_zero_takes_the_zero_case() {
    let mut context = context();
    let pred = context.fresh(Some("pred"));

    let term: Term = Term::nat_match(
        Subterm::Intrinsic(Intrinsic::Nat(Nat::new(0usize))),
        Term::intrinsic(Intrinsic::BoolType),
        Term::intrinsic(Intrinsic::Bool(false)),
        &pred,
        Term::intrinsic(Intrinsic::Bool(true)),
    );

    assert_eq!(
        reduce(&mut context, term),
        Ok(Term::intrinsic(Intrinsic::Bool(false)))
    );
}

#[test]
fn let_then_var_unfolds_definition() {
    let mut context = context();
    let y = context.fresh(Some("y"));
    let x = context.fresh(Some("x"));

    context.define(&y, &nat(7), None);

    let term: Term = Term::let_(
        &x,
        Term::type_ground(),
        Term::free_var(&y),
        Term::free_var(&x),
    );

    assert_eq!(reduce(&mut context, term.clone()), Ok(nat(7)));
}

#[test]
fn polymorphic_definition_unfolds_only_through_an_explicit_universe_instance() {
    let mut context = context();
    let poly = nominal("poly");
    let parameter = Level::param(UniverseParam(0));
    context.declare(&poly, &Term::type_at(parameter.succ().unwrap()));
    context.define_declaration(&poly, &Term::type_at(parameter), &DefinitionKind::Authored);
    context.set_universe_context(
        &poly,
        UniverseContext {
            parameter_count: 1,
            quality_count: 0,
            constraints: Vec::new(),
        },
    );

    // In one context, so the bare name's stuck reduct is remembered before the instance is asked: the cache's second door finds the two spellings by one hash up to their universes and may serve neither for the other.
    let raw = Term::instance(poly, Universes::default());
    assert_eq!(reduce(&mut context, raw.clone()), Ok(raw));
    assert_eq!(
        reduce(&mut context, Term::instance(poly, vec![Level::constant(3)])),
        Ok(Term::type_at(Level::constant(3)))
    );
}

#[test]
fn let_binds_each_value_to_its_own_slot() {
    // Two distinct bindings referenced together in the tail: pins the positional correctness of `reduce_let`'s substitution. The tail is `(λ p q. q) a b`, so the result is `b`'s value — and only if `a`/`b` land in the right slots. A transposed open would beta-reduce to `a`'s value instead.
    let mut context = context();
    let p = context.fresh(Some("p"));
    let q = context.fresh(Some("q"));
    let a = context.fresh(Some("a"));
    let b = context.fresh(Some("b"));

    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let pick_second = Term::apply(
        Term::func(
            [(p, nat_type.clone()), (q, nat_type.clone())],
            Term::free_var(&q),
        ),
        [Term::free_var(&a), Term::free_var(&b)],
    );

    let term = Term::let_(
        &a,
        nat_type.clone(),
        nat(3),
        Term::let_(&b, nat_type, nat(7), pick_second),
    );

    assert_eq!(reduce(&mut context, term), Ok(nat(7)));
}

#[test]
fn let_shadowing_tail_picks_innermost() {
    // `let x = 3; let x = 7; x` — two bindings share the name `x`. The flat block is built by name-based `capture`, so the tail's `x` must bind to the *innermost* binding (7), not the shadowed outer one (3).
    let mut context = context();
    let x_binder = context.fresh(Some("x"));

    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let term = Term::let_(
        &x_binder,
        nat_type.clone(),
        nat(3),
        Term::let_(&x_binder, nat_type, nat(7), Term::free_var(&x_binder)),
    );

    assert_eq!(reduce(&mut context, term), Ok(nat(7)));
}

#[test]
fn let_shadowing_value_sees_the_outer_binding() {
    // `let x = 5; let x = x; x` — the middle binding's value is the *outer* `x`, since a `let` is non-recursive. Merging must leave that reference free so the enclosing binder captures it to the first binding, not to itself: a self-capture would define `x := x` and diverge instead of yielding 5.
    let mut context = context();
    let x_binder = context.fresh(Some("x"));

    let nat_type = Term::intrinsic(Intrinsic::NatType);
    let term = Term::let_(
        &x_binder,
        nat_type.clone(),
        nat(5),
        Term::let_(
            &x_binder,
            nat_type,
            Term::free_var(&x_binder),
            Term::free_var(&x_binder),
        ),
    );

    assert_eq!(reduce(&mut context, term), Ok(nat(5)));
}

#[test]
fn deep_let_chain_is_one_flat_block_reducing_without_native_recursion() {
    // A long straight-line `let` sequence must lower to a single flat `Let` block, not a nest: `Term::let_` merges each binding into the block already built for its tail, so folding the chain bottom-up (as `into_core` and the elaborator's rebuild both do) yields one node. That flatness is what bounds every walk over it — `reduce` here, and `traverse` via `reach` — to a loop instead of one native stack frame per binding.
    let depth = 1000;
    let mut context = Context::with_default_budget(SYNTAX);
    let binders = (0..depth)
        .map(|i| context.fresh(Some(&format!("x{i}"))))
        .collect::<Vec<_>>();
    let base = Term::free_var(&binders[depth - 1]);

    // `let x0 = 0; let x1 = x0; …; let x{n-1} = x{n-2}; x{n-1}`.
    let term = (0..depth).rev().fold(base, |tail, i| {
        let value = match i {
            0 => nat(0),
            _ => Term::free_var(&binders[i - 1]),
        };

        Term::let_(
            &binders[i],
            Term::intrinsic(Intrinsic::NatType),
            value,
            tail,
        )
    });

    match &*term {
        Subterm::Let(let_) => {
            assert_eq!(
                let_.bindings().len(),
                depth,
                "the chain must collapse to one flat block"
            )
        }
        other => panic!("expected a single flat `Let` block, got {other:?}"),
    }

    // Every reference is internal (no free variables escape), and both `reach` and `reduce` compute over the whole depth without recursing per binding.
    assert_eq!(term.reach(), 0);
    assert_eq!(reduce(&mut context, term), Ok(nat(0)));
}

#[test]
fn a_match_tower_reduces_without_overflowing() {
    // Each level's scrutinee is the level below it, so reducing the top costs one nested `reduce` per link. That depth is what `recurse` carries, and it is data-shaped: a tower this tall is generated rather than written.
    //
    // Deep enough that a regression is a stack overflow rather than a slow test, and under a budget large enough that the budget is not what decides it — which is the property `reduce`'s own documentation claims.
    //
    // **The stated budget is not incidental.** A guarded level charges `Cost::FRAME` when it is a new peak, so depth is a priced resource and a budget could decide this test rather than the stack: ten thousand levels cost about 10.2 million units of frames alone. A test whose subject is the stack has to take the budget out of the answer, and stating one is how.
    const DEEP: usize = 10_000;

    let mut context = Context::new(100_000_000, SYNTAX);
    let bool_type = Term::intrinsic(Intrinsic::BoolType);
    let true_ = || Term::intrinsic(Intrinsic::Bool(true));

    let mut term = true_();
    for _ in 0..DEEP {
        term = Term::bool_match(
            term,
            bool_type.clone(),
            Term::intrinsic(Intrinsic::Bool(false)),
            true_(),
        );
    }

    assert_eq!(reduce(&mut context, term), Ok(true_()));
}

#[test]
fn var_cycle_times_out() {
    let mut context = context();
    let loop_ = context.fresh(Some("loop"));

    context.define(&loop_, &Term::free_var(&loop_), None);

    assert!(reduce(&mut context, Term::free_var(&loop_)).is_err_and(|spent| spent.is_exhausted()));
}

#[test]
fn proj_beta_reduces() {
    let mut context = context();

    let term: Term = Term::proj(Term::tuple([nat(1), nat(2)]), 1);

    assert_eq!(reduce(&mut context, term.clone()), Ok(nat(2)));
}

#[test]
fn does_not_eta_reduce_tuple() {
    let mut context = context();
    let r = context.fresh(Some("r"));

    // Tuple η is type-directed and lives in `convert`, not `reduce`: `reduce` cannot verify `r`'s arity without type info, so collapsing `(r.0, r.1)` to `r` would widen the tuple whenever `r` has more fields than the tuple does.
    let term: Term = Term::tuple([
        Term::proj(Term::free_var(&r), 0),
        Term::proj(Term::free_var(&r), 1),
    ]);

    assert_eq!(reduce(&mut context, term.clone()), Ok(term));
}

#[test]
fn eta_reduce_func_fires() {
    let mut context = context();
    let y = context.fresh(Some("y"));
    let f = context.fresh(Some("f"));

    let term: Term = Term::func(
        [(y, Term::type_ground())],
        Term::apply(Term::free_var(&f), [Term::free_var(&y)]),
    );

    assert_eq!(reduce(&mut context, term.clone()), Ok(Term::free_var(&f)));
}

#[test]
fn unsolved_metavar_is_neutral() {
    let mut context = context();
    let m = Term::hole(0);

    // No store entry, or an unsolved one, both reduce to the metavariable itself.
    assert_eq!(reduce(&mut context, m.clone()), Ok(m.clone()));

    context.birth_metavar(MetavarId(0), Vec::new(), Term::type_ground());
    assert_eq!(reduce(&mut context, m.clone()), Ok(m));
}

#[test]
fn solved_metavar_yields_solution() {
    let mut context = context();
    let m = Term::hole(0);

    context.birth_metavar(MetavarId(0), Vec::new(), Term::type_ground());

    // An unsolved metavariable reduces to itself, but that reduct names an unsolved metavariable, so it is deliberately not memoized.
    assert_eq!(reduce(&mut context, m.clone()), Ok(m.clone()));

    let solution = nat(1);
    context.solve_metavar(MetavarId(0), solution.clone());

    // Nothing stale was cached, so the reduct now follows the solution — `solve_metavar` needs no cache clear.
    assert_eq!(reduce(&mut context, m), Ok(solution));
}

// A solution that reaches its own metavariable sends the display walk round forever: reducing `?0` unfolds it to `f(?0)`, whose argument is `?0` again. The walk is display-only, and on the native stack with no bound a diagnostic about such a term would abort the process instead of rendering. Charged per level, the declaration's budget refuses it, and the caller falls back to the un-normalized spelling as its contract says.
#[test]
fn normalizing_a_solution_that_reaches_itself_is_refused_rather_than_overflowing() {
    let mut context = context();
    let f = context.fresh(Some("f"));
    context.birth_metavar(MetavarId(0), Vec::new(), Term::type_ground());
    let hole = Term::metavar_birthed(0, MetavarOrigin::Hole, Vec::new());
    context.solve_metavar(
        MetavarId(0),
        Term::apply(Term::free_var(&f), [hole.clone()]),
    );

    assert!(normalize(&mut context, hole).is_err());
}
