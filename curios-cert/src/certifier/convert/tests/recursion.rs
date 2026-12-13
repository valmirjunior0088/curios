//! Recursive heads: alpha-variant groups, two groups compared as binders, a folded call compared against its unfolding, the pair unfolded against itself once, a method read off two instances of a witness, and one read off a recursive witness of no parameter.

use {
    crate::certifier::convert::{Pairs, convert_intrinsic, test_support::*},
    crate::{test_support::*, *},
    curios_analysis::{By, test_support::*},
    curios_common::{Qualifier, fill},
    curios_core::{
        Free, Global, Intrinsic, Level, Subterm, Term, UniverseConstraint, UniverseContext,
        UniverseParam, Variance,
    },
};

/// `lower ≤ upper` between two of the item's own universe parameters, as `assume_universes` takes it.
fn between(lower: usize, upper: usize) -> UniverseConstraint {
    UniverseConstraint {
        lower: Level::param(UniverseParam(lower)),
        upper: Level::param(UniverseParam(upper)),
    }
}

/// The intrinsic node `term` is, for the rule that compares two of them.
fn intrinsic(term: &Term) -> Intrinsic {
    match &**term {
        Subterm::Intrinsic(node) => node.clone(),
        _ => panic!("an intrinsic: {term:?}"),
    }
}

/// `countdown`, a group descending from its argument to `0`, at a word `${n}` and its predecessor's `${pred}`, called at `x`: one recursion under any words.
const COUNTDOWN: &str = "#{node = Rec, descends = true} (let ${member}: (${n}: #NatType) -> #NatType = (${n}: #NatType) => #{goal = #NatType} match ${n} | 0 => 0 | ${pred} + 1 => ${member}(${pred}) end; ${member}(${argument}))";

/// Binder *identity* must not leak into conversion. Two `rec` groups written with different minted names are the same group: binder names are display hints, and the bodies are de Bruijn-indexed under their scopes.
///
/// This is the property that lets a folded recursive call be compared structurally at all — see the projection arm, which requires the groups to be equal.
#[test]
fn two_alpha_variant_recursive_groups_convert() {
    let mut certifier = certifier();
    let [left, right] = terms(&fill!(
        "(${left}, ${right})",
        left = fill!(
            COUNTDOWN,
            member = "countdown",
            n = "n",
            pred = "pred",
            argument = "x"
        ),
        right = fill!(
            COUNTDOWN,
            member = "loop",
            n = "k",
            pred = "p",
            argument = "x"
        )
    ));

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &left, &right),
        Ok(true)
    );
}

/// A recursive call applied to a symbolic argument stays folded, and comparing it with itself terminates rather than unfolding in lockstep forever.
#[test]
fn a_folded_recursive_call_converts_without_unfolding_forever() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    let called = |argument: &str| {
        fill!(
            COUNTDOWN,
            member = "countdown",
            n = "n",
            pred = "pred",
            argument
        )
    };
    let [folded, same_shape_other_argument] =
        terms(&fill!("(${x}, ${y})", x = called("x"), y = called("y")));
    let nat = term("#NatType");

    assert_eq!(
        convert(&mut certifier, &nat, &folded, &folded.clone()),
        Ok(true),
    );
    assert_eq!(
        convert(&mut certifier, &nat, &folded, &same_shape_other_argument),
        Ok(false),
    );
}

/// `rec f : (n: Nat) -> Nat = (n) => match n | 0 => base | pred + 1 => f(pred) + by; f`, its step's sum written `f(pred) + by` or, commuted, `by + f(pred)`: one recursion in two spellings no rename relates.
fn stepping(base: usize, by: usize, commuted: bool) -> String {
    let step = match commuted {
        false => fill!("#NatAdd(f(pred), ${by})", by),
        true => fill!("#NatAdd(${by}, f(pred))", by),
    };

    fill!(
        "#{node = Rec, descends = true} (let f: (n: #NatType) -> #NatType = (n: #NatType) => #{goal = #NatType} match n | 0 => ${base} | pred + 1 => ${step} end; f)",
        base,
        step
    )
}

/// The two groups `left` and `right` written, bare and called at an assumed `x`, opened in `certifier`.
fn bare_and_called(certifier: &mut Certifier, left: &str, right: &str) -> [Term; 4] {
    under(
        certifier,
        "x: #NatType",
        &fill!(
            "${left}, ${right}, (${left})(x), (${right})(x)",
            left,
            right
        ),
    )
}

/// Two recursive groups are compared as the binders they are: the same member of two groups is one where, member for member, their types and their bodies convert under one shared set of binders. The two here are one recursion whose step is `f(pred) + 2` in one and `2 + f(pred)` in the other, so no spelling relates them, and an unfolding of both poses the same two calls under fresh binders without end. They are compared bare, at their function type, and as two calls, whose heads are compared before their spines. The elaborator's twin shares the name.
///
/// Mutation-checked: with the comparison removed the budget, small here, runs out on both; with it holding any two groups of one shape, `two_groups_whose_bodies_part_are_apart` fails.
#[test]
fn two_groups_whose_bodies_convert_are_one() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    let [left, right, left_called, right_called] = bare_and_called(
        &mut certifier,
        &stepping(0, 2, false),
        &stepping(0, 2, true),
    );
    let function = term("(n: #NatType) -> #NatType");

    assert_eq!(convert(&mut certifier, &function, &left, &right), Ok(true));
    assert_eq!(
        convert(
            &mut certifier,
            &term("#NatType"),
            &left_called,
            &right_called
        ),
        Ok(true),
    );
}

/// The control: two groups of one shape whose base cases part are two functions, bare and at the head of two calls. The comparison refuses them at the base case, and so does the unfolding it leaves them to, a fold's base case being compared before its step.
#[test]
fn two_groups_whose_bodies_part_are_apart() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    let [left, right, left_called, right_called] = bare_and_called(
        &mut certifier,
        &stepping(0, 2, false),
        &stepping(1, 2, true),
    );
    let function = term("(n: #NatType) -> #NatType");

    assert_eq!(convert(&mut certifier, &function, &left, &right), Ok(false));
    assert_eq!(
        convert(
            &mut certifier,
            &term("#NatType"),
            &left_called,
            &right_called
        ),
        Ok(false),
    );
}

/// Two heads are asked no type, so no literal is opened there, and a lambda, a tuple or a struct literal beside a recursive member, or beside a folded call, is compared with what the other side unfolds to. Each is one with the literal its side stands for and apart from another. The elaborator's twin of this proposition shares the name.
///
/// Mutation-checked: with two heads neither forced nor unfolded by the retry, each side is refused beside its own literal.
#[test]
fn a_head_beside_a_literal_is_compared_with_what_it_unfolds_to() {
    let mut certifier = certifier();
    declared(&mut certifier, "struct /S: pub Type {\n    a: #NatType,\n}");
    let function = "(x: #NatType) -> #NatType";
    let lambdas = ["((x: #NatType) => 0)", "((x: #NatType) => 1)"];
    let tuples = ["(0, 0)", "(1, 0)"];
    let structs = ["/S { 0 }", "/S { 1 }"];

    let member = |type_: &str, body: &str| {
        fill!(
            "#{node = Rec, descends = true} (let f: ${type_} = ${body}; f)",
            type_,
            body
        )
    };
    // Called at `1`: folded until it is forced.
    let choosing = member(
        &fill!("(k: #NatType) -> ${function}", function),
        &fill!(
            "(k: #NatType) => #{goal = ${function}} match k | 0 => ${zero} | pred + 1 => f(pred) end",
            function,
            zero = lambdas[0]
        ),
    );
    let sides = [
        (member(function, lambdas[0]), lambdas),
        (fill!("(${choosing})(1)", choosing), lambdas),
        (member("{a: #NatType, b: #NatType}", tuples[0]), tuples),
        (member("#{node = StructType} /S()", structs[0]), structs),
    ];

    let verdicts = sides.map(|(side, [own, other])| {
        let [side, own, other] = terms(&fill!("(${side}, ${own}, ${other})", side, own, other));
        [
            (&side, &own),
            (&own, &side),
            (&side, &other),
            (&other, &side),
        ]
        .map(|(this, that)| convert_by(&mut certifier, &By::Structure, this, that).unwrap())
    });
    assert_eq!(verdicts, [[true, true, false, false]; 4]);
}

/// `rec f : (n: Nat, x: Nat) -> Nat = (n, x) => match n | 0 => x | pred + 1 => f(pred, x); f`: a recursion on `n` that hands `x` back.
const HANDING_BACK: &str = "#{node = Rec, descends = true} (let f: (n: #NatType, x: #NatType) -> #NatType = (n: #NatType, x: #NatType) => #{goal = #NatType} match n | 0 => x | pred + 1 => f(pred, x) end; f)";

/// [`HANDING_BACK`] with its two parameters in the other order: one recursion over two orders of its arguments.
const HANDING_BACK_FLIPPED: &str = "#{node = Rec, descends = true} (let f: (x: #NatType, n: #NatType) -> #NatType = (x: #NatType, n: #NatType) => #{goal = #NatType} match n | 0 => x | pred + 1 => f(x, pred) end; f)";

/// `rec g : (x: Nat, y: Nat, z: Nat) -> Nat = (x, y, z) => match z | 0 => 0 | pred + 1 => g(y, 0, pred); g`: a recursion that discards `x` at its first step and `y` at its second, so two calls apart in `x` are one after one unfolding, and two apart in `y` after two.
const SHIFTING: &str = "#{node = Rec, descends = true} (let g: (x: #NatType, y: #NatType, z: #NatType) -> #NatType = (x: #NatType, y: #NatType, z: #NatType) => #{goal = #NatType} match z | 0 => 0 | pred + 1 => g(y, 0, pred) end; g)";

/// A pair of calls is unfolded against itself once, and met again inside that unfolding it is apart. The first two are one recursion over two orders of its arguments, which no comparison as binders holds, one binder standing for both members where their calls take their arguments in two orders. Unfolded, they pose their two heads again one binder further in, and would again at every round, in a scope no round has met. The second two are two calls of one member that a second unfolding would reconcile: the first poses the same member against itself at two spines, and that is where it stops. What holds either pair is an induction, which a lemma states, and the calls one unfolding reconciles are still one. The elaborator's twin shares the name.
///
/// Mutation-checked: with a pair unfolded however often it is met, the budget, small here, runs out on the first two and the second two convert.
#[test]
fn a_pair_met_again_inside_its_own_unfolding_is_apart() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    let [handed, flipped, at_a_c, at_b_d, again_at_a_c, at_b_c] = under(
        &mut certifier,
        "a: #NatType, b: #NatType, c: #NatType, d: #NatType, n: #NatType",
        &fill!(
            "(${handing})(n, a), (${flipped})(a, n), (${shifting})(a, c, n), (${shifting})(b, d, n), (${shifting})(a, c, n), (${shifting})(b, c, n)",
            handing = HANDING_BACK,
            flipped = HANDING_BACK_FLIPPED,
            shifting = SHIFTING
        ),
    );
    let nat = term("#NatType");

    assert_eq!(convert(&mut certifier, &nat, &handed, &flipped), Ok(false));
    assert_eq!(convert(&mut certifier, &nat, &at_a_c, &at_b_d), Ok(false));
    assert_eq!(
        convert(&mut certifier, &nat, &again_at_a_c, &at_b_c),
        Ok(true)
    );
}

/// `rec a : (n: Nat) -> Nat = (n) => match n | 0 => 0 | pred + 1 => b(pred) and b : (n: Nat) -> Nat = (n) => match n | 0 => 0 | pred + 1 => a(pred); ${member}`: two members that hand each other the predecessor, so a call of one on a successor computes to a call of the other.
const ALTERNATING: &str = "#{node = Rec, descends = true} (let a: (n: #NatType) -> #NatType = (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | pred + 1 => b(pred) end and b: (n: #NatType) -> #NatType = (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | pred + 1 => a(pred) end; ${member})";

/// A pair met again inside its own unfolding is unfolded again where one call's unfolding takes its match apart. `a(m + 2)` and `b(m + 1)`, two members of one group, unfold to `b(m + 1)` and `a(m)`, the same two heads, and `b(m + 1)` takes its successor apart: a second unfolding meets `a(m)` against its own body, one term. `a(m)` and `b(m)` unfold to two matches stuck on `m` whose arms pose `b(pred)` and `a(pred)`, both re-stuck, and that pair is apart, as an induction would hold it. The elaborator's twin shares the name.
///
/// Mutation-checked: with every pair met again apart, the first two are refused; and with none, the budget, small here, runs out on the second two.
#[test]
fn a_pair_met_again_where_one_call_computes_is_unfolded_again() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    let [ahead, behind, at_a, at_b] = under(
        &mut certifier,
        "m: #NatType",
        &fill!(
            "(${a})(#NatAdd(m, 2)), (${b})(#NatAdd(m, 1)), (${a})(m), (${b})(m)",
            a = fill!(ALTERNATING, member = "a"),
            b = fill!(ALTERNATING, member = "b")
        ),
    );
    let nat = term("#NatType");

    assert_eq!(convert(&mut certifier, &nat, &ahead, &behind), Ok(true));
    assert_eq!(convert(&mut certifier, &nat, &at_a, &at_b), Ok(false));
}

/// A verdict that rested on a pair left apart is not remembered. Two calls are apart inside their own unfolding and nowhere else, so a refusal that met one is true of the path it was reached on, and it is filed nowhere — where a comparison that met none is filed, and forgotten with the budget.
///
/// Mutation-checked: with a verdict filed whatever was left apart while deciding it, the two calls are remembered apart; and with the declaration's verdicts kept across a restore, the control still answers after it.
#[test]
fn a_verdict_that_rested_on_a_pair_left_apart_is_not_remembered() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    let [left, right] = under(
        &mut certifier,
        "n: #NatType, a: #NatType",
        &fill!(
            "(${handing})(n, a), (${flipped})(a, n)",
            handing = HANDING_BACK,
            flipped = HANDING_BACK_FLIPPED
        ),
    );
    let nat = term("#NatType");

    assert_eq!(convert(&mut certifier, &nat, &left, &right), Ok(false));
    assert_eq!(
        certifier
            .reading(|certifier| certifier.convert_hit(&By::Type(nat.clone()), &left, &right))
            .map(|remembered| remembered.verdict),
        None
    );

    let ground = term("Type");
    let redex = term("((x: Type) => x)(#NatType)");
    assert_eq!(convert(&mut certifier, &ground, &redex, &nat), Ok(true));
    assert_eq!(
        certifier
            .reading(|certifier| certifier.convert_hit(&By::Type(ground.clone()), &redex, &nat))
            .map(|remembered| remembered.verdict),
        Some(true)
    );

    certifier.restore_budget();
    assert_eq!(
        certifier
            .reading(|certifier| certifier.convert_hit(&By::Type(ground.clone()), &redex, &nat))
            .map(|remembered| remembered.verdict),
        None
    );
}

/// Conversion keeps the constant function apart from the identity whatever index the local it mentions was minted at.
///
/// A positive control for capture-avoidance. Eta at a function type opens a binder that would alias a free local the certifier could mint again — `(x) => y` and `(x) => x` become the same term the moment the opened binder *is* `y` — so `y` is assumed at each of the first identities a fresh certifier hands out, one of which is the binder the comparison opens, the constant naming it by the identity the text states. `Certifier::assume` raises the counter past it, so that binder is another. Mutation-checked: an `assume` that leaves the counter alone makes the two convertible.
#[test]
fn conversion_separates_a_constant_from_the_identity_at_every_colliding_index() {
    let nat = term("#NatType");
    let identity = term("(x: #NatType) => x");
    let function = term("(x: #NatType) -> #NatType");

    for index in 0..16 {
        let mut certifier = Certifier::new(100_000, SYNTAX);
        certifier.assume(&Free::local(index, Some("y")), &nat);
        let constant = term(&fill!(
            "(x: #NatType) => #{binding = Free(${index})} y",
            index
        ));

        assert!(
            !convert(&mut certifier, &function, &constant, &identity)
                .expect("the comparison completes"),
            "the constant function over local {index} and the identity are not convertible",
        );
    }
}

/// Two recursive types of two shapes that unfold alike are apart: no goal is held for having been met before. Both sides are the type `X = (X) -> Nat`, spelled as groups of two lengths — the right carries a second, unused member — so no position pairs them as binders, and forced against each other each is a function type whose domain poses the two again. Inside their own unfolding the pair is apart. What the two spellings share is a coinduction, which no rule of conversion checks. The elaborator's twin shares the name.
///
/// Mutation-checked: with a pair unfolded however often it is met, the budget, small here, runs out.
#[test]
fn two_groups_of_two_shapes_that_unfold_alike_are_apart() {
    let mut certifier = Certifier::new(10_000, SYNTAX);

    assert_eq!(
        convert(
            &mut certifier,
            &term("Type"),
            &term("#{node = Rec, descends = true} (let a: Type = (x: a) -> #NatType; a)"),
            &term(
                "#{descends = true} (let b: Type = (y: b) -> #NatType and unused: Type = #NatType; b)"
            ),
        ),
        Ok(false),
    );
}

/// A group unfolds where it states that it descends and nowhere else, whatever carried its node here: `f(x)` and `f(x) + 1` are one term by one unfolding of `f(n) = f(n) + 1`, which equates a number with its successor. The control is `g(n, m) = match m | 0 => n | k + 1 => g(n, k)`, whose call at `1` is its argument by its unfoldings where the group states its descent, and stands where it does not. The elaborator's twin shares the name.
#[test]
fn a_group_that_states_no_descent_is_unfolded_nowhere() {
    let mut certifier = certifier();
    let call = |descends: &str| {
        fill!(
            "(#{node = Rec, descends = ${descends}} (let g: (n: #NatType, m: #NatType) -> #NatType = (n: #NatType, m: #NatType) => #{goal = #NatType} match m | 0 => n | k + 1 => g(n, k) end; g))(x, 1)",
            descends
        )
    };
    let looped = "(#{node = Rec} (let f: (n: #NatType) -> #NatType = (n: #NatType) => #NatAdd(f(n), 1); f))(x)";
    let [once, again, stated, unstated, x] = under(
        &mut certifier,
        "x: #NatType",
        &fill!(
            "${looped}, #NatAdd(${looped}, 1), ${stated}, ${unstated}, x",
            looped,
            stated = call("true"),
            unstated = call("false")
        ),
    );
    let nat = term("#NatType");

    assert_eq!(convert(&mut certifier, &nat, &once, &again), Ok(false));
    assert_eq!(convert(&mut certifier, &nat, &stated, &x), Ok(true));
    assert_eq!(convert(&mut certifier, &nat, &unstated, &x), Ok(false));
}

/// `rec f : (t: Type⟨${level}⟩, x: Nat, y: Nat) -> Nat = (t, x, y) => match y | 0 => 0 | p + 1 => f(t, Type⟨${level}⟩, p); f` — the projection of a one-member group whose only universe data is its level, so two of them differ in nothing but their instance. The recursive call keeps the body restuck, so forcing returns the folded spelling, and it discards `x`, so two calls differing only there converge after one unfolding; it hands `x` the type at its level, so every unfolding holds the level where conversion compares it, two instances apart in a level no unfolding held being one term (`curios_analysis::held_pairs`).
const POLYMORPHIC_FOLD: &str = "#{node = Rec, descends = true} (let f: (t: #{level = ${level}} Type, x: #NatType, y: #NatType) -> #NatType = (t: #{level = ${level}} Type, x: #NatType, y: #NatType) => #{goal = #NatType} match y | 0 => 0 | pred + 1 => f(t, #{level = ${level}} Type, pred) end; f)";

/// [`POLYMORPHIC_FOLD`] at `level` applied to `Nat`, a discarded argument and a symbolic count, each a word over the hypotheses the caller opens.
fn fold_call(level: &str, discarded: &str) -> String {
    fill!(
        "(${fold})(#NatType, ${discarded}, n)",
        fold = fill!(POLYMORPHIC_FOLD, level),
        discarded
    )
}

/// Two instances of one recursive group are one term when the item's hypotheses force their levels equal: the group is decided by `rec_instances` — as an applied head, and bare — with the equation every other level-bearing head already gets, rather than unfolded. The elaborator's twin of this proposition shares the name.
#[test]
fn two_instances_of_one_recursive_group_convert_when_their_levels_are_equal_under_the_hypotheses() {
    let mut certifier = certifier();
    certifier.assume_universes(&UniverseContext {
        parameter_count: 2,
        quality_count: 0,
        constraints: vec![between(0, 1), between(1, 0)],
    });
    let [at_u, at_v] = under(
        &mut certifier,
        "a: #NatType, n: #NatType",
        &fill!(
            "${u}, ${v}",
            u = fold_call("u", "a"),
            v = fold_call("v", "a")
        ),
    );

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &at_u, &at_v),
        Ok(true),
        "the same fold at two levels the hypotheses equate did not converge",
    );
    assert_eq!(
        convert_by(
            &mut certifier,
            &By::Lookup,
            &term(&fill!(POLYMORPHIC_FOLD, level = "u")),
            &term(&fill!(POLYMORPHIC_FOLD, level = "v")),
        ),
        Ok(true),
        "the bare projections were not decided before reduction opened them",
    );
}

/// Two instances of one recursive group whose levels the hypotheses do not force equal are refused at the head, without an unfolding: each unfolding reproduces the same two instances on the recursive call, so a retry could only pose them again. The elaborator's twin shares the name.
#[test]
fn two_instances_of_one_recursive_group_at_unequal_levels_are_refused_without_unfolding() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    certifier.assume_universes(&UniverseContext {
        parameter_count: 2,
        quality_count: 0,
        constraints: vec![between(0, 1)],
    });
    let [at_u, at_v] = under(
        &mut certifier,
        "a: #NatType, n: #NatType",
        &fill!(
            "${u}, ${v}",
            u = fold_call("u", "a"),
            v = fold_call("v", "a")
        ),
    );

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &at_u, &at_v),
        Ok(false),
        "two instances related only by cumulativity were not refused outright",
    );
}

/// The retry the head rule must not take away: two calls of one group at one level whose spines differ only in an argument the fold discards still converge, through the one unfolding that discards it.
#[test]
fn two_calls_of_one_recursive_group_with_different_spines_still_retry_through_an_unfolding() {
    let mut certifier = certifier();
    certifier.assume_universes(&UniverseContext {
        parameter_count: 1,
        quality_count: 0,
        constraints: Vec::new(),
    });
    let [at_a, at_b] = under(
        &mut certifier,
        "a: #NatType, n: #NatType, b: #NatType",
        &fill!(
            "${a}, ${b}",
            a = fold_call("u", "a"),
            b = fold_call("u", "b")
        ),
    );

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &at_a, &at_b),
        Ok(true),
        "a spine difference the fold discards stopped being reconciled by unfolding",
    );
}

/// **Two calls of one recursive group differing only in a proof convert by their spines, the proof compared at the member's own type.** A `rec` projection carries its member type, so `spine_telescope` reads the telescope there as it does off a variable's declaration. `tests::rules`'s `a_recursive_function_carrying_a_proof_converts_without_unfolding` is the program, reaching the group through a global it is the value of; `two_calls_of_one_recursive_group_with_different_spines_still_retry_through_an_unfolding`, whose spines differ in an argument the fold discards, is the control that a mismatch still unfolds.
///
/// Mutation-checked against the two halves of the rule, neither of which this goal holds alone: with no telescope read off a `rec` projection it still passes, the two proofs compared by a lookup and one at the proposition it types both at (`own_type`), and removing the spine attempt before forcing leaves it passing — that half is `irrelevance`'s `a_definition_applied_to_two_proofs_converts_before_unfolding`, which fails under it.
#[test]
fn two_calls_of_one_recursive_group_at_two_proofs_convert_without_unfolding() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    declared(&mut certifier, "induct /P: pub Prop\nend");
    let proposition = "#{node = InductType} /P()";
    let group = fill!(
        "#{node = Rec, descends = true} (let countdown: (n: #NatType, p: ${proposition}) -> #NatType = (n: #NatType, p: ${proposition}) => #{goal = #NatType} match n | 0 => 0 | pred + 1 => countdown(pred, p) end; countdown)",
        proposition
    );
    let [left, right] = under(
        &mut certifier,
        &fill!(
            "x: #NatType, p: ${proposition}, q: ${proposition}",
            proposition
        ),
        &fill!("(${group})(x, p), (${group})(x, q)", group),
    );

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &left, &right),
        Ok(true),
    );
}

/// `go`, curried, whose step passes `${captured}` on: called at `x` and then at `p`, the call `go(x)` is the head of the outer call, which its structure alone compares.
fn curried_group(proposition: &str, captured: &str) -> String {
    fill!(
        "#{node = Rec, descends = true} (let go: (n: #NatType) -> (w: ${proposition}) -> #NatType = (n: #NatType) => (w: ${proposition}) => #{goal = #NatType} match n | 0 => 0 | pred + 1 => go(pred)(${captured}) end; go)",
        proposition,
        captured
    )
}

/// **Two calls of two groups apart only in a proof a member's body holds are one, at a head compared by its structure.** `go(x)(p)` over a group whose step passes `p` on and over one whose step passes `q` on: the inner call is the outer call's head, which [`one_definition_by_its_spines`] compares by structure, and [`rec_instances`] does not hold the two groups one, since they differ beyond their levels, so the head is asked of the groups as binders ([`two_groups`]), where the two proofs are compared at their type and are one.
#[test]
fn two_calls_of_groups_apart_only_in_a_proof_their_bodies_hold_convert_at_a_curried_head() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    declared(&mut certifier, "induct /P: pub Prop\nend");
    let proposition = "#{node = InductType} /P()";
    let (left, right) = (
        curried_group(proposition, "p"),
        curried_group(proposition, "q"),
    );
    let [left, right] = under(
        &mut certifier,
        &fill!(
            "x: #NatType, p: ${proposition}, q: ${proposition}",
            proposition
        ),
        &fill!("(${left})(x)(p), (${right})(x)(p)", left, right),
    );

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &left, &right),
        Ok(true)
    );
}

/// The control: two groups of that shape whose steps pass on two values of a type that is no proposition are apart at the curried head too.
#[test]
fn two_calls_of_groups_apart_in_a_value_their_bodies_hold_are_apart_at_a_curried_head() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    let (left, right) = (
        curried_group("#NatType", "y"),
        curried_group("#NatType", "z"),
    );
    let [left, right] = under(
        &mut certifier,
        "x: #NatType, y: #NatType, z: #NatType",
        &fill!("(${left})(x)(y), (${right})(x)(y)", left, right),
    );

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &left, &right),
        Ok(false)
    );
}

/// `x + g(a, c, n)` and `x + g(b, c, n)`, two sums over two calls of [`SHIFTING`], opened in `certifier`.
fn sums_over_two_calls(certifier: &mut Certifier) -> [Intrinsic; 2] {
    under(
        certifier,
        "x: #NatType, a: #NatType, b: #NatType, c: #NatType, n: #NatType",
        &fill!(
            "#NatAdd(x, (${shifting})(a, c, n)), #NatAdd(x, (${shifting})(b, c, n))",
            shifting = SHIFTING
        ),
    )
    .map(|sum| intrinsic(&sum))
}

/// What the intrinsic rule hands on is compared inside the pairs of the goal that produced it, not from none. With `g` against itself already being unfolded, `x + g(a, c, n)` against `x + g(b, c, n)` comes down to the two calls, which one unfolding reconciles and which are apart inside the unfolding they stand in. Compared from no pair, the same two sums are one.
#[test]
fn what_the_intrinsic_rule_hands_on_is_compared_inside_the_pairs_of_its_goal() {
    let mut certifier = certifier();
    let [left, right] = sums_over_two_calls(&mut certifier);

    let mut pairs = Pairs::default();
    assert!(pairs.unfold(&term(SHIFTING), &term(SHIFTING)));
    assert_eq!(
        certifier.reading(|certifier| { convert_intrinsic(certifier, &mut pairs, &left, &right) }),
        Ok(false),
        "the two calls were unfolded inside their own unfolding",
    );
    assert_eq!(
        certifier.reading(|certifier| {
            convert_intrinsic(certifier, &mut Pairs::default(), &left, &right)
        }),
        Ok(true),
        "the control: from no pair, the two calls are one after one unfolding",
    );
}

/// A verdict reached across a pair left apart is no answer from no pair. `x + g(a, c, n)` against `x + g(b, c, n)`, asked first inside `g`'s unfolding against itself, where the two calls are apart, and then from no pair, where one unfolding reconciles them, is one there, with the memos on as with them off.
///
/// Mutation-checked: with `compare` filing a verdict whether or not `Pairs::apart` moved across it, the comparison from no pair answers the `false` filed inside the unfolding.
#[test]
fn a_verdict_reached_across_a_pair_left_apart_is_no_answer_from_no_pair() {
    for mut certifier in [certifier(), Certifier::uncached(100_000, SYNTAX)] {
        let [left, right] = sums_over_two_calls(&mut certifier);

        let mut pairs = Pairs::default();
        assert!(pairs.unfold(&term(SHIFTING), &term(SHIFTING)));
        assert_eq!(
            certifier
                .reading(|certifier| { convert_intrinsic(certifier, &mut pairs, &left, &right) }),
            Ok(false),
            "inside the pair's own unfolding the two calls are apart",
        );
        assert_eq!(
            certifier.reading(|certifier| {
                convert_intrinsic(certifier, &mut Pairs::default(), &left, &right)
            }),
            Ok(true),
            "from no pair, one unfolding reconciles them, whatever was asked before",
        );
    }
}

/// `Sized`, a concept of one method `size: (A) -> Nat`; `Tree(A)`, a leaf of an `A` or a node of two trees; and the witness of `Sized(Tree(A))`, `satisfy (@A: Type, use Sized(A)) -> Sized(Tree(A))`, whose method sums its two subtrees' sizes, each a call of its own method. The two families are irrelevant in their level, as the walk that accepts them files them.
const SUMMING_WITNESS: &str = r#"
#{universe_context = {parameter_count = 1}, polarities = [Neg], variances = [Irrelevant]}
concept /Sized(A: #{level = u} Type): pub #{level = u} Type {
    size: (A) -> #NatType,
}

#{universe_context = {parameter_count = 1}, polarities = [Strict], variances = [Irrelevant]}
induct /Tree(A: #{level = u} Type): pub #{level = u} Type
| leaf(A)
| node(
    #{node = InductType, universes = {levels = [u]}} /Tree(A),
    #{node = InductType, universes = {levels = [u]}} /Tree(A))
end

#{node = Rec, descends = true, universe_context = {parameter_count = 1}, kind = Witness}
let /witness~/Sized(/Tree): (
    @A: #{level = u} Type,
    use #{node = StructType, universes = {levels = [u]}} /Sized(A)) ->
    #{node = StructType, universes = {levels = [u]}}
    /Sized(#{node = InductType, universes = {levels = [u]}} /Tree(A)) =
    (@A: #{level = u} Type, use x1: #{node = StructType, universes = {levels = [u]}} /Sized(A)) =>
        #{universes = {levels = [u]}}
        /Sized(#{node = InductType, universes = {levels = [u]}} /Tree(A)) {
            (t: #{node = InductType, universes = {levels = [u]}} /Tree(A)) =>
                #{goal = #NatType, cases = {family = /Tree}}
                match t
                | leaf(a) => (#{field = Struct(/Sized, 0)} x1.0)(a)
                | node(l, r) =>
                    #NatAdd(
                        (
                            #{field = Struct(/Sized, 0)}
                            (#{universes = {levels = [u]}} /witness~/Sized(/Tree))(@A, use x1).0)(
                            l),
                        (
                            #{field = Struct(/Sized, 0)}
                            (#{universes = {levels = [u]}} /witness~/Sized(/Tree))(@A, use x1).0)(
                            r))
                end };
"#;

/// The locals [`SUMMING_WITNESS`]'s calls are written over: a type at `u`, a witness of `Sized` over it, and two trees.
const SIZED_LOCALS: &str = "A: #{level = u} Type, x0: #{node = StructType, universes = {levels = [u]}} /Sized(A), l: #{node = InductType, universes = {levels = [u]}} /Tree(A), r: #{node = InductType, universes = {levels = [u]}} /Tree(A)";

/// A call of [`SUMMING_WITNESS`]'s method at `level` on `tree`, as the surface writes `Sized/size(tree)`.
fn sized(level: &str, tree: &str) -> String {
    fill!(
        "(#{field = Struct(/Sized, 0)} (#{universes = {levels = [${level}]}} /witness~/Sized(/Tree))(@A, use x0).0)(${tree})",
        level,
        tree
    )
}

/// Whether `this` and `that`, two numbers over [`SIZED_LOCALS`], are one number to `certifier`.
fn one_size(certifier: &mut Certifier, this: &str, that: &str) -> bool {
    let [this, that] = under(
        certifier,
        SIZED_LOCALS,
        &fill!("${this}, ${that}", this, that),
    );
    convert(certifier, &term("#NatType"), &this, &that).expect("a verdict within the budget")
}

/// A method read off two calls of a recursive witness is compared through its path, never forced. Two calls of [`SUMMING_WITNESS`]'s method at `u` and at `v`, levels its group's unfolding does not hold, are one on one tree and apart on two, within a small budget: the method read off each instance is one by the instances' levels and the arguments they were applied to, and the calls part on their trees. Forced, each method would open into a lambda whose body sums the same two calls one binder further in, a round no pair records, until the budget ran out. Inside a sum, the calls on the two trees are one commuted across the two instances, and a sum that repeats one tree is apart from them. `curios`'s `a_recursive_witness_compared_through_a_definition_is_certified_within_a_small_budget` is the program.
#[test]
fn a_method_read_off_two_instances_of_a_witness_is_compared_through_its_path() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    certifier.assume_universes(&UniverseContext {
        parameter_count: 2,
        quality_count: 0,
        constraints: Vec::new(),
    });
    declared(&mut certifier, SUMMING_WITNESS);
    for family in ["Sized", "Tree"] {
        certifier.file_variances(
            &Global::Authored(Qualifier::from([family])),
            vec![Variance::Irrelevant],
        );
    }
    let sum = |this: &str, that: &str| fill!("#NatAdd(${this}, ${that})", this, that);

    assert!(one_size(&mut certifier, &sized("u", "l"), &sized("v", "l")));
    assert!(!one_size(
        &mut certifier,
        &sized("u", "r"),
        &sized("v", "l")
    ));
    assert!(one_size(
        &mut certifier,
        &sum(&sized("u", "l"), &sized("u", "r")),
        &sum(&sized("v", "r"), &sized("v", "l"))
    ));
    assert!(!one_size(
        &mut certifier,
        &sum(&sized("u", "l"), &sized("u", "r")),
        &sum(&sized("v", "l"), &sized("v", "l"))
    ));
}

/// `Walk`, a concept of one method `walk: (A, Nat) -> Nat`; `Chain`, a stop or a next of a chain; and the witness of `Walk(Chain)`, a recursive witness of no parameter whose method walks a chain to its stop, counting each step in its accumulator, so that a call stuck on a chain is kept with the accumulator its arms wrote.
const WALKING_WITNESS: &str = r#"
induct /Chain: pub Type
| stop()
| next(#{node = InductType} /Chain())
end

#{universe_context = {parameter_count = 1}, polarities = [Neg], variances = [Irrelevant]}
concept /Walk(A: #{level = u} Type): #{level = u} Type {
    walk: (A, #NatType) -> #NatType,
}

#{node = Rec, descends = true, kind = Witness}
let /witness~/Walk(/Chain):
    #{node = StructType, universes = {levels = [0]}}
    /Walk(#{node = InductType} /Chain()) =
    #{universes = {levels = [0]}}
    /Walk(#{node = InductType} /Chain()) {
        (c: #{node = InductType} /Chain(), acc: #NatType) =>
            #{goal = #NatType, cases = {family = /Chain}}
            match c
            | stop() => acc
            | next(r) => (#{field = Struct(/Walk, 0)} /witness~/Walk(/Chain).0)(r, #NatAdd(acc, 1))
            end };
"#;

/// A call of [`WALKING_WITNESS`]'s method on `chain` from `count`, as the surface writes `Walk/walk(chain, count)`.
fn walked(chain: &str, count: &str) -> String {
    fill!(
        "(#{field = Struct(/Walk, 0)} /witness~/Walk(/Chain).0)(${chain}, ${count})",
        chain,
        count
    )
}

/// A method of a recursive witness of no parameter is a field read off the group's member, which the group's rule holds one with itself, so two calls the arms of one lead to are compared by their spines once unfolded. Two steps along a chain from `n` reach the call on what is left from `n + 2`, and from `n + 1` they do not.
#[test]
fn a_method_read_off_a_recursive_witness_of_no_parameter_is_one_with_the_call_its_arms_reach() {
    let mut certifier = Certifier::new(10_000, SYNTAX);
    declared(&mut certifier, WALKING_WITNESS);
    let walked_two = walked("/Chain/next(/Chain/next(r))", "n");
    let mut one_walk = |that: &str| {
        let [this, that] = under(
            &mut certifier,
            "r: #{node = InductType} /Chain(), n: #NatType",
            &fill!("${walked_two}, ${that}", walked_two, that),
        );
        convert(&mut certifier, &term("#NatType"), &this, &that)
            .expect("a verdict within the budget")
    };

    assert!(one_walk(&walked("r", "#NatAdd(n, 2)")));
    assert!(!one_walk(&walked("r", "#NatAdd(n, 1)")));
}
