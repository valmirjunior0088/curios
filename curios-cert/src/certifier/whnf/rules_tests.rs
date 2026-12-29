//! Beta, delta, zeta, iota, projection, eta and the switch arms — one reduction rule each.

use {
    super::test_support::*,
    crate::test_support::*,
    curios_common::fill,
    curios_core::{Reducer, Subterm, Term},
};

/// `f`, a definition of `3` generalized over one universe parameter.
const POLYMORPHIC: &str = "#{universe_context = {parameter_count = 1}}\ndef /f: #NatType = 3;";

#[test]
fn beta_opens_a_function_over_its_arguments() {
    let mut certifier = certifier();

    assert_eq!(
        certifier.reduce(term("((x: #NatType) => x)(7)")),
        Ok(term("7"))
    );
}

#[test]
fn delta_unfolds_a_monomorphic_definition() {
    let mut certifier = certifier();
    declared(&mut certifier, "def /f: #NatType = 3;");

    assert_eq!(certifier.reduce(term("/f")), Ok(term("3")));
}

/// A definition generalized over universe parameters denotes no particular instance, so a reference to it stating none is a normal form. Unfolding it here would silently pick an instance nobody stated.
#[test]
fn delta_withholds_a_universe_polymorphic_definition() {
    let mut certifier = certifier();
    declared(&mut certifier, POLYMORPHIC);

    let occurrence = term("/f");
    assert_eq!(certifier.reduce(occurrence.clone()), Ok(occurrence));
}

/// The same definition *does* unfold through a stated instance, which is the one position that names which one it is.
#[test]
fn a_universe_instance_unfolds_what_a_bare_occurrence_withholds() {
    let mut certifier = certifier();
    declared(&mut certifier, POLYMORPHIC);

    assert_eq!(
        certifier.reduce(term("#{universes = {levels = [0]}} /f")),
        Ok(term("3"))
    );
}

#[test]
fn an_undefined_variable_is_its_own_normal_form() {
    let mut certifier = certifier();

    let occurrence = term("x");
    assert_eq!(certifier.reduce(occurrence.clone()), Ok(occurrence));
}

/// Zeta. The second binding refers to the first, so this also pins the left-to-right order: `y` must see `x`'s value, not `x` itself.
#[test]
fn zeta_substitutes_let_bindings_left_to_right() {
    let mut certifier = certifier();

    let block = term("(let x: #NatType = 2; let y: #NatType = #NatAdd(x, 3); y)");

    assert_eq!(certifier.reduce(block), Ok(term("5")));
}

/// The intrinsic folds are shared with the elaborator through `Reducer`; this is the certifier reaching them with its own strategy underneath.
#[test]
fn intrinsics_fold_through_the_reducer_seam() {
    let mut certifier = certifier();
    declared(&mut certifier, "def /x: #NatType = 2;");

    assert_eq!(certifier.reduce(term("#NatAdd(/x, 2)")), Ok(term("4")));
}

#[test]
fn iota_selects_an_inductive_arm_and_binds_its_payload() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "induct /E: pub Type\n| none()\n| some(a: #NatType)\nend",
    );

    let matched = term(
        "#{goal = #NatType, cases = {family = /E}} match #{node = Variant} /E/some(42) | none() => 0 | some(a) => a end",
    );

    assert_eq!(certifier.reduce(matched), Ok(term("42")));
}

#[test]
fn iota_peels_one_successor_off_a_nat() {
    let mut certifier = certifier();

    // `match 3 { 0 => 0 | succ(pred, _) => pred }` peels exactly one layer.
    let matched = term("#{goal = #NatType} match 3 | 0 => 0 | pred + 1 => pred end");

    assert_eq!(certifier.reduce(matched), Ok(term("2")));
}

/// The switch of `scrutinee` over the literals `1` and `2`, falling through to `99`.
fn switch(scrutinee: &str) -> Term {
    term(&fill!(
        "#{goal = #NatType} match ${scrutinee} | 1 => 10 | 2 => 20 | _ => 99 end",
        scrutinee
    ))
}

#[test]
fn a_switch_takes_the_case_a_literal_names() {
    let mut certifier = certifier();

    assert_eq!(certifier.reduce(switch("2")), Ok(term("20")));
}

#[test]
fn a_switch_falls_through_to_its_default() {
    let mut certifier = certifier();

    assert_eq!(certifier.reduce(switch("7")), Ok(term("99")));
}

/// A symbolic scrutinee decides nothing, so the switch rebuilds as the neutral term it is rather than guessing an arm.
#[test]
fn a_switch_on_a_symbolic_scrutinee_stays_stuck() {
    let mut certifier = certifier();

    let reduced = certifier
        .reduce(switch("n"))
        .expect("a stuck term still reduces");
    assert!(matches!(&*reduced, Subterm::Match(_)));
}

#[test]
fn a_bool_match_dispatches_on_a_literal() {
    let mut certifier = certifier();

    let matched = term("#{goal = #NatType} match true | false => 0 | true => 1 end");

    assert_eq!(certifier.reduce(matched), Ok(term("1")));
}

#[test]
fn projection_selects_a_tuple_field() {
    let mut certifier = certifier();

    assert_eq!(certifier.reduce(term("(10, 20, 30).1")), Ok(term("20")));
}

/// A constructor is projected through the flat runtime view `(tag, payload...)`, so field 1 is payload component 0 — unlike a struct, which has no tag to skip.
#[test]
fn projection_skips_a_variants_tag_but_not_a_structs() {
    let mut certifier = certifier();

    let variant = term("(#{node = Variant} /E/some(42)).1");
    assert_eq!(certifier.reduce(variant), Ok(term("42")));

    let struct_ = term("#{field = Struct(/E, 0)} /E { 42 }.0");
    assert_eq!(certifier.reduce(struct_), Ok(term("42")));
}

/// Under the binder's own mark a forwarding contracts, and across one it stays as written: `(@x) => f(x)` is a function at `(@x: Nat) -> …`, and `f` one at another type. `f` is assumed, so no binder a probe mints is `f` again.
#[test]
fn eta_contracts_a_function_that_only_forwards() {
    let mut certifier = certifier();
    let [f, forwarding, hidden, across] = under(
        &mut certifier,
        "f: (x: #NatType) -> #NatType",
        "f, (x: #NatType) => f(x), (@x: #NatType) => f(@x), (@x: #NatType) => f(x)",
    );

    assert_eq!(certifier.reduce(forwarding), Ok(f.clone()));
    assert_eq!(certifier.reduce(hidden), Ok(f));
    assert_eq!(certifier.reduce(across.clone()), Ok(across));
}

/// The side condition is load-bearing: contracting `(x) => x(x)` would move an occurrence of `x` out from under the binder that gives it meaning.
#[test]
fn eta_declines_when_the_head_mentions_the_binder() {
    let mut certifier = certifier();

    let function = term("(x: #NatType) => x(x)");

    assert_eq!(certifier.reduce(function.clone()), Ok(function));
}

/// A forwarding's argument may be an index no binder of the term binds — one the boundary refuses, which reduction takes all the same: the lambda's own binder is no identity it can be compared with, so the lambda is its own normal form rather than an abort.
#[test]
fn an_eta_probes_argument_may_be_a_bound_index() {
    let mut certifier = certifier();

    let function = term("(x: #NatType) => (#{binding = Bound(3)} _)(#{binding = Bound(2)} _)");

    assert_eq!(certifier.reduce(function.clone()), Ok(function));
}

/// Eta hands back the head as the occurrence spells it, and a reference to a declaration is its instance: `(x) => f@{3}(x)` contracts to `f@{3}`, which unfolds at level 3, where the bare `f` the contraction must not invent stays stuck.
///
/// Asked of an `Instance` head because that is the shape every reference to a declaration takes ([`curios_core::Instance`]): the node carries the levels and has no term child, so the probe's side condition that the head mentions none of the binders is vacuous on it, and the per-argument identity check is the whole of what decides. A contraction that handed back the declaration without its levels would hand every later reader a reference to no instance of the scheme — the term `delta_withholds_a_universe_polymorphic_definition` holds stuck — and one that read the levels off the wrong occurrence would be a false equation between two instances.
///
/// Across a mark it declines as it does for a local head: `(@x) => f@{3}(x)` is a function at `(@x : Nat) -> …` and `f@{3}` one at a type plicity holds apart.
///
/// Asked at both doors to the rule, `curios_core::eta_contracted`: the forwarding whose domain names an assumed local is one the closed machine's gate declines, so `step_func` takes it there, and the local-free one the machine takes itself.
#[test]
fn eta_contracts_to_the_instance_the_occurrence_states() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "#{universe_context = {parameter_count = 1}}\ndef /f: #NatType = #{level = u} Type;",
    );
    let at = |level: u32| fill!("(#{universes = {levels = [${level}]}} /f)", level);

    // The domain carries the assumed local in the open case, which is what the machine's gate reads, and neither domain is a sort or a function into one, so the rule contracts over both.
    for (label, domain) in [("open", "#ListType(y)"), ("local-free", "#NatType")] {
        let [three, one, bare, across] = under(
            &mut certifier,
            "y: #NatType",
            &fill!(
                "(x: ${domain}) => ${three}(x), (x: ${domain}) => ${one}(x), (x: ${domain}) => /f(x), (@x: ${domain}) => ${three}(x)",
                domain,
                three = at(3),
                one = at(1)
            ),
        );

        assert_eq!(
            certifier.reduce(three),
            Ok(term("#{level = 3} Type")),
            "{label}: the contraction did not keep the instance's levels",
        );
        assert_eq!(
            certifier.reduce(one),
            Ok(term("#{level = 1} Type")),
            "{label}: the contraction read another occurrence's levels",
        );
        assert_eq!(
            certifier.reduce(bare),
            Ok(term("/f")),
            "{label}: the contraction invented an instance the occurrence does not state",
        );
        assert_eq!(
            certifier.reduce(across.clone()),
            Ok(across),
            "{label}: a forwarding across a mark contracted",
        );
    }
}

/// A forwarding with a type among its parameters, or a function into types, stands as it is written, whatever it forwards to: its domain may be a sort below the one the declaration ranges over, so the declaration is a function of another type.
///
/// Asked at both doors, as the rule's other half above is.
#[test]
fn a_forwarding_over_types_is_not_contracted() {
    let mut certifier = certifier();
    declared(&mut certifier, "def /f: #NatType = #{level = 1} Type;");

    for written in [
        "(x: #{level = 0} Type) => /f(x)",
        "(n: #NatType, x: #{level = 0} Type) => /f(n, x)",
        "(x: (n: #NatType) -> #{level = 0} Type) => /f(x)",
        "(n: #ListType(t), x: #{level = 0} Type) => /f(n, x)",
        // A domain nothing says of what it comes to, a type for all this scope knows.
        "(x: z(1)) => /f(x)",
        "(x: #{level = 0} Type) => y(x)",
    ] {
        let [forwarding] = under(
            &mut certifier,
            "t: #{level = 0} Type, y: (x: #{level = 0} Type) -> #NatType, z: (n: #NatType) -> #{level = 1} Type",
            &fill!("${written},", written),
        );

        assert_eq!(
            certifier.reduce(forwarding.clone()),
            Ok(forwarding),
            "{written}"
        );
    }
}

/// A recursive call keeps its folded spelling until an eliminator demands the value, which is what stops an occurrence from unfolding forever.
#[test]
fn a_recursive_application_stays_folded_until_forced() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "#{rec = /countdown}\ndef /countdown: (n: #NatType) -> #NatType = (n: #NatType) => #{goal = #NatType} match n | 0 => 0 | pred + 1 => /countdown(pred) end;",
    );

    for call in ["/countdown(x)", "/countdown(3)"] {
        let call = term(call);
        assert_eq!(certifier.reduce(call.clone()), Ok(call));
    }
    // Applied to a literal, forcing runs it to the end.
    assert_eq!(
        certifier.reduce_forced(term("/countdown(3)")),
        Ok(term("0"))
    );
}

/// A member whose result is a function, forced where it is applied past its own parameters: `f(2)(y)` is the call `f(2)` applied to `y`, so the force reaches through the outer application to the call, and `y`, symbolic, rides along to the answer. Read one level deep, the outer application would be a neutral the force hands back folded.
#[test]
fn a_recursive_call_applied_past_its_parameters_unfolds_when_forced() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "#{rec = /f}\ndef /f: (n: #NatType) -> (x: #NatType) -> #NatType = (n: #NatType) => #{goal = (x: #NatType) -> #NatType} match n | 0 => (x: #NatType) => x | pred + 1 => (x: #NatType) => /f(pred)(x) end;",
    );
    let [y, applied] = under(&mut certifier, "y: #NatType", "y, /f(2)(y)");

    assert_eq!(certifier.reduce_forced(applied), Ok(y));
}

/// An operator of `Bool` reduces its right operand only once its left is a literal, an equality as much as a conjunction, each being a match on its left operand. The left here is a local, so the right — a fold that would answer `true` — is handed back as written; with the left `true`, the same right folds and so does the whole. This is the rule that keeps weak-head reduction of a `&&`/`||` tree from being its full normalization, which on a web of predicate definitions naming each other twice would be `2^n` under every demand.
#[test]
fn a_stuck_left_operand_leaves_the_right_as_written() {
    let mut certifier = certifier();
    let [stuck, equality, open] = under(
        &mut certifier,
        "x: #BoolType",
        &fill!(
            "${stuck}, ${equality}, ${open}",
            stuck = and("x", &and("true", "true")),
            equality = fill!(
                "#{goal = #BoolType} match x | false => ${negated} | true => ${right} end",
                negated = not(&and("true", "true")),
                right = and("true", "true")
            ),
            open = and("true", &and("true", "true"))
        ),
    );

    assert_eq!(
        certifier.reduce(stuck.clone()),
        Ok(stuck),
        "a stuck left settles the fold, and the right is not reduced for an answer it cannot change"
    );
    assert_eq!(
        certifier.reduce(equality.clone()),
        Ok(equality),
        "an equality with a stuck left is as stuck, `x == true` being no step of its definition"
    );
    assert_eq!(
        certifier.reduce(open),
        Ok(term("true")),
        "a literal left reads the right and folds"
    );
}
