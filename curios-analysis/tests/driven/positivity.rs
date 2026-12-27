//! Strict positivity through a real checker: a negative or strict self-occurrence, a payload the driver cannot read refused, a group that may not terminate read as written, and the polarity vectors recomputed rather than believed.

use {
    super::test_support::*,
    curios_analysis::{Declarations, Driver, PositivityRefusal, positivity_vectors},
    curios_cert::{Certifier, test_support::*},
    curios_common::{Qualifier, fill},
    curios_core::{
        Atom, Build, Constructors, Free, Global, GroundSort, InductDecl, InductParam, Intrinsic,
        Level, Polarity, Telescope, Term, UniverseContext, Universes,
    },
    std::collections::BTreeMap,
};

/// The four-line route to `False`, refused by the certifier running the shared analysis: `Bad`'s constructor takes `(Bad) -> False`, a negative self-occurrence.
#[test]
fn a_negative_self_occurrence_is_refused() {
    let mut certifier = certifier();

    let false_name = Global::Authored(Qualifier::from(["False"]));
    let bad_name = Global::Authored(Qualifier::from(["Bad"]));
    let false_type = Term::induct_type(false_name, Vec::<Term>::new(), Vec::<Term>::new());
    let bad_type = Term::induct_type(bad_name, Vec::<Term>::new(), Vec::<Term>::new());

    let mut inducts = BTreeMap::new();
    inducts.insert(false_name, no_constructors(GroundSort::Prop(Level::zero())));
    inducts.insert(
        bad_name,
        single_payload(
            Term::func_type([(Free::local(1, Some("x")), bad_type)], false_type),
            GroundSort::Type(Level::zero()),
        ),
    );
    for (name, entry) in &inducts {
        certifier
            .declare_induct(name, entry)
            .expect("a name is declared once");
    }

    let refusal = positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()))
        .expect_err("a negative self-occurrence must be refused");
    assert!(
        matches!(&refusal, PositivityRefusal::NotPositive(refusal) if refusal.name == bad_name),
        "refused by the rule, at `Bad`: {refusal:?}",
    );
}

/// The same route to `False` with the negative occurrence spelled through an indirection: an identity lambda applied to the family, a `let` bound to it, and the first component of a tuple of it. Each is a shape the walk cannot read as a type former until it has reduced it, and each must leave `Bad` reaching itself at a non-accepting polarity — an occurrence a reduction loses stays at the `Unused` the fixpoint seeds a target at, which admits the declaration outright.
///
/// An instance names a declaration, so no parameter can be named through one and no case here is an instance. The alias cases below exercise the same arm through delta; these exercise it through beta, zeta and iota.
#[test]
fn a_negative_occurrence_through_an_indirection_is_refused() {
    let false_name = Global::Authored(Qualifier::from(["False"]));
    let bad_name = Global::Authored(Qualifier::from(["Bad"]));
    let false_type = Term::induct_type(false_name, Vec::<Term>::new(), Vec::<Term>::new());
    let bad_type = || Term::induct_type(bad_name, Vec::<Term>::new(), Vec::<Term>::new());
    let bound = Free::local(2, Some("X"));

    for (label, devoured) in [
        (
            "an identity lambda applied to the family",
            Term::apply(
                Term::func([(bound, Term::type_ground())], Term::free_var(&bound)),
                [bad_type()],
            ),
        ),
        (
            "a `let` bound to the family",
            Term::let_(
                &bound,
                Term::type_ground(),
                bad_type(),
                Term::free_var(&bound),
            ),
        ),
        (
            "the first component of a tuple of the family",
            Term::proj(Term::tuple([bad_type(), Term::type_ground()]), 0),
        ),
    ] {
        let mut certifier = certifier();

        let mut inducts = BTreeMap::new();
        inducts.insert(false_name, no_constructors(GroundSort::Prop(Level::zero())));
        inducts.insert(
            bad_name,
            single_payload(
                Term::func_type([(Free::local(1, Some("x")), devoured)], false_type.clone()),
                GroundSort::Type(Level::zero()),
            ),
        );
        for (name, entry) in &inducts {
            certifier
                .declare_induct(name, entry)
                .expect("a name is declared once");
        }

        let refusal =
            positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()))
                .expect_err("a negative self-occurrence must be refused however it is spelled");
        assert!(
            matches!(&refusal, PositivityRefusal::NotPositive(refusal) if refusal.name == bad_name),
            "{label}: refused by the rule, at `Bad`: {refusal:?}",
        );
    }
}

/// The same route to `False` behind an alias the driver cannot unfold: `Bad`'s constructor takes `D`, a definition standing for `(Bad) -> False`, and the certifier is given no budget to unfold it. A refused reduction has to leave the analysis in the refusing direction — the walk follows what the name defines at `Mixed` — where a bare name recording nothing would admit the declaration outright. The refusal is the budget's: the alias was never read, so the analysis has no verdict of its own to give.
#[test]
fn a_payload_type_the_driver_cannot_reduce_is_refused_not_admitted() {
    let mut certifier = Certifier::new(0);

    let false_name = Global::Authored(Qualifier::from(["False"]));
    let bad_name = Global::Authored(Qualifier::from(["Bad"]));
    let false_type = Term::induct_type(false_name, Vec::<Term>::new(), Vec::<Term>::new());
    let bad_type = Term::induct_type(bad_name, Vec::<Term>::new(), Vec::<Term>::new());

    let alias = Global::Authored(Qualifier::from(["D"]));
    certifier
        .define(
            &alias,
            &Term::type_ground(),
            &Term::func_type([(Free::local(2, Some("x")), bad_type)], false_type),
            &UniverseContext::default(),
        )
        .expect("a name is declared once");

    let mut inducts = BTreeMap::new();
    inducts.insert(false_name, no_constructors(GroundSort::Prop(Level::zero())));
    inducts.insert(
        bad_name,
        single_payload(
            Term::instance(alias, Universes::default()),
            GroundSort::Type(Level::zero()),
        ),
    );
    for (name, entry) in &inducts {
        certifier
            .declare_induct(name, entry)
            .expect("a name is declared once");
    }

    let refusal = positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()))
        .expect_err("an alias the driver cannot unfold is followed, not admitted");
    assert!(
        matches!(&refusal, PositivityRefusal::Unfinished { name, .. } if *name == bad_name),
        "refused for the budget `Bad`'s walk ran out of: {refusal:?}",
    );
}

/// The same route to `False` behind an alias named as a universe instance: `Bad`'s constructor takes `D@{0}`, an instance of a definition generic in one level whose value is `(Bad) -> False`. An instance names a declaration at levels, which the walk records nothing at unless it forces the instance to the value it stands for, as it forces a bare name, and the instance of a definition is its value. With the budget to unfold it the set is refused by the rule, at `Bad`.
#[test]
fn a_payload_behind_a_universe_instance_of_an_alias_is_refused_by_the_rule() {
    let mut certifier = certifier();

    let false_name = Global::Authored(Qualifier::from(["False"]));
    let bad_name = Global::Authored(Qualifier::from(["Bad"]));
    let false_type = Term::induct_type(false_name, Vec::<Term>::new(), Vec::<Term>::new());
    let bad_type = Term::induct_type(bad_name, Vec::<Term>::new(), Vec::<Term>::new());

    let alias = Global::Authored(Qualifier::from(["D"]));
    certifier
        .define(
            &alias,
            &Term::type_ground(),
            &Term::func_type([(Free::local(2, Some("x")), bad_type)], false_type),
            &UniverseContext {
                parameter_count: 1,
                ..UniverseContext::default()
            },
        )
        .expect("a name is declared once");

    let mut inducts = BTreeMap::new();
    inducts.insert(false_name, no_constructors(GroundSort::Prop(Level::zero())));
    inducts.insert(
        bad_name,
        single_payload(
            Term::instance(alias, vec![Level::zero()]),
            GroundSort::Type(Level::zero()),
        ),
    );
    for (name, entry) in &inducts {
        certifier
            .declare_induct(name, entry)
            .expect("a name is declared once");
    }

    let refusal = positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()))
        .expect_err("an alias named as a universe instance is read through, not admitted");
    assert!(
        matches!(&refusal, PositivityRefusal::NotPositive(refusal) if refusal.name == bad_name),
        "refused by the rule, at `Bad`: {refusal:?}",
    );
}

/// An alias standing for the declaration itself is a strict occurrence, and with no budget to unfold it the set is still refused — the alias is read at `Mixed`, a non-strict path back to `Good` — but for the budget, which is all the verdict rests on. With the budget to unfold it the same set is admitted, and that control is what says the refusal was the budget's.
///
/// Reporting it as not strictly positive would have a certifier out of budget blame a sound declaration, as it would `/std/Toml/Toml`, whose recursion reaches the walk through `Map`.
#[test]
fn a_strict_payload_the_driver_cannot_reduce_is_refused_for_the_budget() {
    let good_name = Global::Authored(Qualifier::from(["Good"]));

    for budget in [0, 100_000] {
        let mut certifier = Certifier::new(budget);

        let alias = Global::Authored(Qualifier::from(["D"]));
        certifier
            .define(
                &alias,
                &Term::type_ground(),
                &Term::induct_type(good_name, Vec::<Term>::new(), Vec::<Term>::new()),
                &UniverseContext::default(),
            )
            .expect("a name is declared once");

        let mut inducts = BTreeMap::new();
        inducts.insert(
            good_name,
            single_payload(
                Term::instance(alias, Universes::default()),
                GroundSort::Type(Level::zero()),
            ),
        );
        for (name, entry) in &inducts {
            certifier
                .declare_induct(name, entry)
                .expect("a name is declared once");
        }

        let verdict =
            positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()));
        match budget {
            0 => assert!(
                matches!(&verdict, Err(PositivityRefusal::Unfinished { name, .. }) if *name == good_name),
                "with no budget, refused for the budget rather than by the rule: {verdict:?}",
            ),
            _ => assert!(
                verdict.is_ok(),
                "with the budget to unfold the alias, `Good` is strictly positive: {verdict:?}",
            ),
        }
    }
}

/// A set the driver cannot finish reading is refused for the budget though nothing read reaches back: `Wrap`'s constructor takes `D(Wrap)`, where `D` is a definition discarding its argument for `Nat`, which the certifier has no budget to unfold, so the walk reads `Wrap` under a head it cannot see through. Accepted, the set would file a vector computed past that reading, and one of a parameter standing under the alias holds a `Mixed` no declaration put there, which a family declared later and stored in that parameter is refused by with no word of the budget.
#[test]
fn a_set_the_driver_cannot_finish_reading_is_refused_for_the_budget() {
    let wrap_name = Global::Authored(Qualifier::from(["Wrap"]));

    for budget in [0, 100_000] {
        let mut certifier = Certifier::new(budget);

        let alias = Global::Authored(Qualifier::from(["D"]));
        let discarded = Free::local(1, Some("x"));
        certifier
            .define(
                &alias,
                &Term::func_type([(discarded, Term::type_ground())], Term::type_ground()),
                &Term::func(
                    [(discarded, Term::type_ground())],
                    Term::intrinsic(Intrinsic::NatType),
                ),
                &UniverseContext::default(),
            )
            .expect("a name is declared once");

        let wrap_type = Term::induct_type(wrap_name, Vec::<Term>::new(), Vec::<Term>::new());
        let mut inducts = BTreeMap::new();
        inducts.insert(
            wrap_name,
            single_payload(
                Term::apply(Term::instance(alias, Universes::default()), [wrap_type]),
                GroundSort::Type(Level::zero()),
            ),
        );
        for (name, entry) in &inducts {
            certifier
                .declare_induct(name, entry)
                .expect("a name is declared once");
        }

        let verdict =
            positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()));
        match budget {
            0 => assert!(
                matches!(&verdict, Err(PositivityRefusal::Unfinished { name, .. }) if *name == wrap_name),
                "with no budget, the set is refused for it and files no vector: {verdict:?}",
            ),
            _ => assert_eq!(
                verdict
                    .ok()
                    .and_then(|vectors| vectors.get(&wrap_name).cloned()),
                Some(Vec::new()),
                "with the budget to unfold the alias, `Wrap` is accepted",
            ),
        }
    }
}

/// A strictly positive self-occurrence — the payload *is* the family — is the ordinary recursive datatype and is admitted.
#[test]
fn a_strict_self_occurrence_is_admitted() {
    let mut certifier = certifier();

    let name = Global::Authored(Qualifier::from(["Chain"]));
    let self_type = Term::induct_type(name, Vec::<Term>::new(), Vec::<Term>::new());
    let mut inducts = BTreeMap::new();
    inducts.insert(
        name,
        single_payload(self_type, GroundSort::Type(Level::zero())),
    );
    for (entry_name, entry) in &inducts {
        certifier
            .declare_induct(entry_name, entry)
            .expect("a name is declared once");
    }

    let vectors = positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()))
        .expect("a strictly positive declaration is admitted");
    assert_eq!(vectors.get(&name), Some(&Vec::new()));
}

/// What a payload of [`what_a_group_is_judged_is_what_its_equations_say`] holds: the family's parameter, a number, a family of the group at what fills its parameter, a function out of something, or a list of it.
#[derive(Debug)]
enum Holds {
    Parameter,
    Number,
    Member(usize, Box<Holds>),
    From(Box<Holds>),
    List(Box<Holds>),
}

impl Holds {
    /// One drawn over a group of `members`, no deeper than `depth`.
    fn drawn(draw: &mut impl FnMut(usize) -> usize, members: usize, depth: usize) -> Self {
        let inner = |draw: &mut _| Box::new(Self::drawn(draw, members, depth - 1));
        match draw(if depth == 0 { 3 } else { 9 }) {
            0 => Self::Number,
            1 | 2 => Self::Parameter,
            3 => Self::From(inner(draw)),
            4 => Self::List(inner(draw)),
            _ => Self::Member(draw(members), inner(draw)),
        }
    }

    fn term(&self, names: &[Global], parameter: &Free) -> Term {
        match self {
            Self::Parameter => Term::free_var(parameter),
            Self::Number => Term::intrinsic(Intrinsic::NatType),
            Self::Member(member, held) => Term::induct_type(
                names[*member],
                [held.term(names, parameter)],
                Vec::<Term>::new(),
            ),
            Self::From(held) => Term::func_type(
                [(Free::local(1, Some("x")), held.term(names, parameter))],
                Term::intrinsic(Intrinsic::NatType),
            ),
            Self::List(held) => Term::intrinsic(Intrinsic::ListType(held.term(names, parameter))),
        }
    }

    /// What it holds at `polarity` under each member's `vectors`, joined into `parameter`, what the family's parameter stands at, and `members`, what each of the group occurs at.
    fn read(
        &self,
        polarity: Polarity,
        vectors: &[Polarity],
        parameter: &mut Polarity,
        members: &mut [Polarity],
    ) {
        if polarity == Polarity::Unused {
            return;
        }
        match self {
            Self::Parameter => *parameter = parameter.join(polarity),
            Self::Number => {}
            Self::Member(member, held) => {
                members[*member] = members[*member].join(polarity);
                held.read(
                    polarity.compose(vectors[*member]),
                    vectors,
                    parameter,
                    members,
                );
            }
            Self::From(held) => held.read(polarity.flip(), vectors, parameter, members),
            Self::List(held) => held.read(polarity, vectors, parameter, members),
        }
    }
}

/// A group is judged as its equations say, whichever of its members are read again and however its relation is asked. Four hundred groups are drawn, of one to five families over one type parameter, each of two payloads; the equations are solved here by reading every payload in every round and closing the relation whole. The first family that reaches itself through a path that is not strict is the one refused, and where none does the vectors are the equations'.
#[test]
fn what_a_group_is_judged_is_what_its_equations_say() {
    let mut state = 1_u64;
    let mut draw = |below: usize| {
        state = state
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);
        (state >> 33) as usize % below
    };

    let (mut accepted, mut refused) = (0, 0);
    for _ in 0..400 {
        let members = 1 + draw(5);
        let group = (0..members)
            .map(|_| [(); 2].map(|()| Holds::drawn(&mut draw, members, 3)))
            .collect::<Vec<_>>();
        let names = (0..members)
            .map(|member| Global::Authored(Qualifier::from([format!("G{member}").as_str()])))
            .collect::<Vec<_>>();

        let mut vectors = vec![Polarity::Unused; members];
        let mut reached;
        loop {
            let mut next = vec![Polarity::Unused; members];
            reached = vec![vec![Polarity::Unused; members]; members];
            for (member, payloads) in group.iter().enumerate() {
                for held in payloads {
                    held.read(
                        Polarity::Strict,
                        &vectors,
                        &mut next[member],
                        &mut reached[member],
                    );
                }
            }
            if next == vectors {
                break;
            }
            vectors = next;
        }
        // Each pass finds paths twice as long, and as many as there are members find every one that decides.
        for _ in 0..members {
            for (owner, middle, target) in (0..members.pow(3)).map(|step| {
                (
                    step / members.pow(2),
                    step / members % members,
                    step % members,
                )
            }) {
                let through = reached[owner][middle].compose(reached[middle][target]);
                reached[owner][target] = reached[owner][target].join(through);
            }
        }
        let expected = (0..members).find(|&member| !reached[member][member].accepting());

        let mut certifier = certifier();
        let parameter = Free::local(100, Some("X"));
        let inducts = names
            .iter()
            .zip(&group)
            .map(|(name, [first, second])| {
                let payload = [(101, first), (102, second)].map(|(binder, held)| {
                    (Free::local(binder, None), held.term(&names, &parameter))
                });
                let declaration = InductDecl::new(
                    UniverseContext::default(),
                    Telescope::build([(parameter, Term::type_ground())], Telescope::done(())),
                    Constructors::try_from(vec![(
                        Atom::from("c"),
                        InductParam::over(&[&parameter], Telescope::build(payload, Vec::new())),
                    )])
                    .expect("one constructor"),
                    GroundSort::Type(Level::zero()),
                    true,
                );
                (*name, declaration)
            })
            .collect::<BTreeMap<_, _>>();
        for (name, entry) in &inducts {
            certifier
                .declare_induct(name, entry)
                .expect("a name is declared once");
        }

        let judged =
            positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()));
        match (expected, judged) {
            (Some(member), Err(PositivityRefusal::NotPositive(refusal))) => {
                assert_eq!(refusal.name, names[member], "{group:?}");
                refused += 1;
            }
            (None, Ok(judged)) => {
                let stated = names
                    .iter()
                    .copied()
                    .zip(vectors.iter().map(|vector| vec![*vector]))
                    .collect::<BTreeMap<_, _>>();
                assert_eq!(judged, stated, "{group:?}");
                accepted += 1;
            }
            (expected, judged) => panic!("{expected:?}, {judged:?}: {group:?}"),
        }
    }
    assert!(
        accepted > 0 && refused > 0,
        "{accepted} accepted, {refused} refused"
    );
}

/// `/${held}`, whose payload holds its parameter as `${payload}`; a recursion of types that answers it one arm down and calls itself in the other; and `/${holder}`, whose payload is a call of that recursion on a number no reduction reads.
const HELD: &str = r#"
induct /${held}(X: Type): pub Type
| held(x: ${payload})
end
"#;
const ANSWERED: &str = r#"
#{rec = /answered}
let /answered: (X: Type, n: #NatType) -> Type =
    (X: Type, n: #NatType) =>
        #{goal = Type}
        match n
        | 0 => #{node = InductType} /${held}(X)
        | m + 1 => {#NatType, /answered(X, m)}
        end;
"#;
const HOLDER: &str = r#"
induct /${holder}(X: Type): pub Type
| holder(n: #NatType, x: /answered(X, n))
end
"#;

/// A family is judged again where the vector that moved is of one it meets through a recursion alone: `x: answered(X, n)` names no family, and holds `X` as the one the recursion's body answers does. The two are named either way round, so the one that holds the other is read before it once and after it once.
#[test]
fn a_family_met_through_a_recursion_is_followed_as_one_met_by_name() {
    for [held, holder] in [["A", "B"], ["B", "A"]] {
        for (payload, polarity) in [
            ("X", Polarity::Strict),
            ("(x: X) -> #NatType", Polarity::Strict.flip()),
        ] {
            let mut certifier = certifier();
            declared(&mut certifier, &fill!(HELD, held, payload));
            checked(&mut certifier, &fill!(ANSWERED, held)).expect("the recursion ends");
            declared(&mut certifier, &fill!(HOLDER, holder));
            let inducts = [held, holder]
                .map(|name| {
                    let name = Global::Authored(Qualifier::from([name]));
                    let declaration = Driver::induct_decl(&certifier, &name)
                        .cloned()
                        .expect("each family is declared");
                    (name, declaration)
                })
                .into_iter()
                .collect::<BTreeMap<_, _>>();

            let vectors =
                positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()))
                    .expect("neither reaches itself");
            assert!(
                vectors.values().eq([&vec![polarity], &vec![polarity]]),
                "{holder} of {held}, {payload}: {vectors:?}"
            );
        }
    }
}

/// A declaration's carried polarity vector is not evidence.
///
/// `InductDecl::polarities` is computed by `curios-elab` after elaboration and rides the prelude archive, so believing it would make this crate's positivity check a restatement of the other's. Here the vector *lies* — it claims the parameter is used strictly while the constructor stores a function out of it, which is the negative occurrence Cantor forbids — and the analysis must reach its own verdict from the telescopes regardless.
#[test]
fn a_carried_polarity_vector_is_recomputed_rather_than_believed() {
    let mut certifier = certifier();

    let false_name = Global::Authored(Qualifier::from(["False"]));
    let bad_name = Global::Authored(Qualifier::from(["Bad"]));
    let false_type = Term::induct_type(false_name, Vec::<Term>::new(), Vec::<Term>::new());
    let bad_type = Term::induct_type(bad_name, Vec::<Term>::new(), Vec::<Term>::new());

    let mut inducts = BTreeMap::new();
    inducts.insert(false_name, no_constructors(GroundSort::Prop(Level::zero())));
    inducts.insert(
        bad_name,
        // The lie: every parameter claimed strictly positive, while the payload below is a function *out of* the family.
        single_payload(
            Term::func_type([(Free::local(0, Some("f")), bad_type)], false_type),
            GroundSort::Type(Level::zero()),
        )
        .with_polarities(vec![Polarity::Strict]),
    );

    for (name, entry) in &inducts {
        certifier
            .declare_induct(name, entry)
            .expect("a name is declared once");
    }

    assert!(
        positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()),).is_err(),
        "the carried vector was believed instead of recomputed",
    );
}

/// The same claim at the branch that actually decides it, which the fixture above does not reach: there `Bad` is *inside* the analyzed set, so its polarity comes from the fixpoint and the carried vector is never consulted by any rule. A family *outside* the set answers from the entry the certifier holds, and the certifier holding no vector it did not compute is the whole of its not inheriting an elaborator-computed one.
///
/// So `Wrapper` is declared to the certifier and withheld from the analyzed map, and the vector its entry carries in lies — `Strict` in a parameter its constructor would use negatively. `Outer` stores a `Wrapper(Outer)`. The certifier keeps an entry it is handed without the vector, which is elaboration's, so the lookup answers `Mixed`, `Outer` reaches itself at `Mixed`, and the set is refused.
///
/// A certifier that kept the stamp with the entry would admit `Outer` on it, and pass every test that analyzes a family with the families it mentions, since those resolve from the computed map.
#[test]
fn a_vector_an_entry_is_handed_in_with_is_not_the_certifiers() {
    let mut certifier = certifier();

    let wrapper_name = Global::Authored(Qualifier::from(["Wrapper"]));
    let outer_name = Global::Authored(Qualifier::from(["Outer"]));
    let outer_type = Term::induct_type(outer_name, Vec::<Term>::new(), Vec::<Term>::new());

    // Registered, never analyzed: the lie rides on `polarities` and only a registry lookup can read it.
    certifier
        .declare_induct(
            &wrapper_name,
            &no_constructors(GroundSort::Type(Level::zero()))
                .with_arity(Telescope::build(
                    [(Free::local(2, Some("A")), Term::type_ground())],
                    Telescope::done(()),
                ))
                .with_polarities(vec![Polarity::Strict]),
        )
        .expect("a name is declared once");

    let mut inducts = BTreeMap::new();
    inducts.insert(
        outer_name,
        single_payload(
            Term::induct_type(wrapper_name, [outer_type], Vec::<Term>::new()),
            GroundSort::Type(Level::zero()),
        ),
    );
    for (name, entry) in &inducts {
        certifier
            .declare_induct(name, entry)
            .expect("a name is declared once");
    }

    assert!(
        positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()),).is_err(),
        "a family the certifier has filed no vector for must read `Mixed`, not the vector its entry was handed in with",
    );
}

/// Depth is bought with stack: a payload type that is a tower of negations five thousand deep is analysed on the default test-thread stack, where the walk descends into each arrow's domain and nothing between the levels is a loop.
///
/// What this guards is the shape `.claude/rules/rust.md` asks of every walk over data-shaped depth. The tower holds no family of the analysed set, so the analysis has an answer to give — `Bad` reaches nothing and the fixpoint closes at once — and the only question is whether the walk survives to give it. Dying instead is no refusal, and the soundness board requires the implementation to fail closed.
#[test]
fn a_tower_of_negations_is_analysed_on_the_default_stack() {
    let mut certifier = certifier();

    let false_name = Global::Authored(Qualifier::from(["False"]));
    let bad_name = Global::Authored(Qualifier::from(["Bad"]));
    let false_type = || Term::induct_type(false_name, Vec::<Term>::new(), Vec::<Term>::new());

    let mut tower = false_type();
    for level in 0..5_000 {
        tower = Term::func_type([(Free::local(level, Some("x")), tower)], false_type());
    }

    let mut inducts = BTreeMap::new();
    inducts.insert(false_name, no_constructors(GroundSort::Prop(Level::zero())));
    inducts.insert(
        bad_name,
        single_payload(tower, GroundSort::Type(Level::zero())),
    );
    for (name, entry) in &inducts {
        certifier
            .declare_induct(name, entry)
            .expect("a name is declared once");
    }

    assert!(
        positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new())).is_ok(),
        "a payload that mentions no family of the analysed set is strictly positive at every depth",
    );
}

/// A family to recurse on, and a definition whose addition forces what it is handed.
const A_FAMILY_TO_RECURSE_ON: &str = r#"
induct /N: pub Type
| z()
| s(p: #{node = InductType} /N())
end
let /next : (a: #NatType) -> #NatType =
    (a: #NatType) => #NatAdd(a, 1);
"#;

/// A recursion over [`A_FAMILY_TO_RECURSE_ON`] whose call on `s(p)` hands itself `s(p)` again, so it does not terminate, under the definition whose addition forces it.
const A_RECURSION_THAT_MAY_NOT_TERMINATE: &str = r#"
#{rec = /m}
let /m: (k: #{node = InductType} /N()) -> #NatType =
    (k2: #{node = InductType} /N()) =>
        #{goal = #NatType, cases = {family = /N}}
        match k2
        | z() => 0
        | s(p) => /next(/m(/N/s(p)))
        end;
"#;

/// `/W`'s payload is indexed by `/f(k)`, a call of [`A_RECURSION_THAT_MAY_NOT_TERMINATE`] the walk meets folded on `k`.
const A_PAYLOAD_INDEXED_BY_IT: &str = r#"
let /f : (k: #{node = InductType} /N()) -> #NatType =
    /m;
induct /Zero: (n: #NatType) -> pub Type
| here(): (0)
end
induct /W(k: #{node = InductType} /N()): pub Type
| w(x: #{node = InductType} /Zero()(/f(k)))
end
"#;

/// A group that may not terminate is read as written, never by its unfolding: neither checker unfolds it, and the walk opening it would spend the set's budget before the set is refused for reaching it, by name. A call of a member is met by the estimate where the walk meets it, but forcing the definition its arm applies reduces the addition beneath, which unfolds the call inside the reduction, so read by its unfolding, the set is refused for the budget.
#[test]
fn a_group_that_may_not_terminate_is_read_as_written() {
    let mut certifier = certifier();
    declared(&mut certifier, A_FAMILY_TO_RECURSE_ON);
    checked(&mut certifier, A_RECURSION_THAT_MAY_NOT_TERMINATE).expect("a number need not end");
    declared(&mut certifier, A_PAYLOAD_INDEXED_BY_IT);
    // The three families are one set, since a family outside it the driver has not judged reaches back at `Mixed`.
    let inducts = ["N", "Zero", "W"]
        .map(|name| {
            let name = Global::Authored(Qualifier::from([name]));
            let declaration = Driver::induct_decl(&certifier, &name)
                .cloned()
                .expect("each family is declared");
            (name, declaration)
        })
        .into_iter()
        .collect::<BTreeMap<_, _>>();

    let verdict = positivity_vectors(&mut certifier, Declarations::of(&inducts, &BTreeMap::new()));
    assert!(verdict.is_ok(), "{verdict:?}");
}
