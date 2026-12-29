//! How a recorded call is graded: what an arm, a guard and an inversion establish of the variable it names and where that ends, an applied lambda's binder standing for its argument, and a curried spine's lists.

use {super::test_support::*, crate::test_support::*, curios_common::fill};

/// `Same(z, z)`, a proposition whose one case says its payload by either index.
const SAME: &str =
    "induct /Same: (x: #NatType, y: #NatType) -> pub Prop\n| same(z: #NatType): (z, z)\nend";

/// A `Type`-valued recursion on its fourth argument, whose successor arm calls it at the predecessor where the match on `e : Same(h(a), ${asked})` is its one arm, and at the caller's own argument where it is not: `match (match e | same(z) => true end) | false => n | true => pred end`.
const ASKED_ARGUMENT: &str = "#{rec = /f, inhabitant = () => (h: (x: #NatType) -> #NatType, a: #NatType, e: ${instance}, n: #NatType) => {}}\ndef /f: (h: (x: #NatType) -> #NatType, a: #NatType, e: ${instance}, n: #NatType) -> Type = (h: (x: #NatType) -> #NatType, a: #NatType, e: ${instance}, n: #NatType) => #{goal = Type} match n | 0 => #NatType | pred + 1 => /f(h, a, e, #{goal = #NatType} match (#{goal = #BoolType, cases = {family = /Same, stated = ${instance}}} match e | same(z) => true end) | false => n | true => pred end) end;";

/// A step of `Deep` takes one off its index, `Eq` equates two propositions, and `True` is what the recursion over them answers.
const DEEP: &str = "induct /Deep: (n: #NatType) -> pub Prop\n| zero(): (0)\n| succ(m: #NatType, p: #{node = InductType} /Deep()(m)): (#NatAdd(m, 1))\nend\ninduct /Eq(A: #{level = 1} Type): (x: A, y: A) -> pub #{level = 1} Prop\n| refl(z: A): (z, z)\nend\ninduct /True: pub Prop\n| qed()\nend";

/// `/fall` over a proof `h` of `Deep(n)`, beside an equation of every `Deep(n)` with the next, its body `${body}`.
const FALL: &str = "#{rec = /fall, inhabitant = () => (k: (n: #NatType) -> #{node = InductType} /Eq(Prop)(#{node = InductType} /Deep()(n), #{node = InductType} /Deep()(#NatAdd(n, 1))), n: #NatType, h: #{node = InductType} /Deep()(n)) => #{node = Variant} /True/qed()}\ndef /fall: (k: (n: #NatType) -> #{node = InductType} /Eq(Prop)(#{node = InductType} /Deep()(n), #{node = InductType} /Deep()(#NatAdd(n, 1))), n: #NatType, h: #{node = InductType} /Deep()(n)) -> #{node = InductType} /True() = (k: (n: #NatType) -> #{node = InductType} /Eq(Prop)(#{node = InductType} /Deep()(n), #{node = InductType} /Deep()(#NatAdd(n, 1))), n: #NatType, h: #{node = InductType} /Deep()(n)) => ${body};";

/// Whether [`FALL`]'s calls descend with `body`, where what it names is declared.
fn falls(body: &str) -> bool {
    let mut certifier = certifier();
    declared(&mut certifier, DEEP);

    descends(&mut certifier, &fill!(FALL, body))
}

/// Typing alone keeps a proof's size where an applied lambda's binder is written at the proposition its argument proves, and at no variable: read as its argument there, `X` would be `Deep(n)`, and a proof an equation carried to `Deep(n + 1)` would hand out one below the proof it was made of.
#[test]
fn a_proof_handed_to_an_applied_lambda_descends_at_its_own_proposition_alone() {
    assert!(falls(
        "((x: #NatType, q: #{node = InductType} /Deep()(x)) => #{goal = #{node = InductType} /True(), cases = {family = /Deep}} match q | zero() => #{node = Variant} /True/qed() | succ(m, p) => /fall(k, m, p) end)(n, h)"
    ));
    assert!(!falls(
        "((X: Prop, q: X, e: #{node = InductType} /Eq(Prop)(X, #{node = InductType} /Deep()(#NatAdd(n, 1)))) => #{goal = #{node = InductType} /True(), cases = {family = /Eq}} match e | refl(z) => #{goal = #{node = InductType} /True(), cases = {family = /Deep}} match q | succ(m, p) => /fall(k, m, p) end end)(#{node = InductType} /Deep()(n), h, k(n))"
    ));
}

/// The type an applied lambda's binder is written at is read as it is written, whatever an arm around the lambda solved: `q: X` has no size where the arm solved `X` to `Deep(m)`, as the shared walk, which reads no solution, finds it none. The control writes `Deep(m)`.
#[test]
fn an_applied_lambdas_binder_is_measured_by_no_solution_of_an_arm_around_it() {
    let around = |written: &str| {
        falls(&fill!(
            "#{goal = #{node = InductType} /True(), cases = {family = /Deep}} match h | zero() => #{node = Variant} /True/qed() | succ(m, p) => ((X: Prop, e: #{node = InductType} /Eq(Prop)(X, #{node = InductType} /Deep()(m))) => #{goal = #{node = InductType} /True(), cases = {family = /Eq}} match e | refl(z) => ((q: ${written}) => /fall(k, m, q))(p) end)(#{node = InductType} /Deep()(m), #{node = Variant} /Eq/refl(@Prop, #{node = InductType} /Deep()(m))) end",
            written
        ))
    };

    assert!(around("#{node = InductType} /Deep()(m)"));
    assert!(!around("X"));
}

/// The control every descending fixture below is read against: a call at the caller's own argument is a cycle with nothing decreasing.
#[test]
fn a_type_calling_itself_at_its_own_argument_does_not_descend() {
    assert!(!descends(&mut certifier(), &group("/f(n)")));
}

/// A `Nat` arm refines its scrutinee to one successor over the predecessor it binds, so a call at the predecessor is below the caller's argument.
#[test]
fn a_type_calling_itself_at_a_nat_arms_predecessor_descends() {
    assert!(descends(&mut certifier(), &group(&split("n", "/f(pred)"))));
}

/// A lambda applied on the spot is read through its binder: `((m) => f(m))(pred)` calls `f` at what `m` stands for, which is below the caller's argument.
#[test]
fn a_descent_through_an_applied_lambda_is_read_through_its_binder() {
    let body = split("n", "((m: #NatType) => /f(m))(pred)");

    assert!(descends(&mut certifier(), &group(&body)));
}

/// A comparison behind a definition is read as a guard: the arm where `is_zero(n)` is false rules zero out for `n`, so `n - 1` is below it.
#[test]
fn a_guard_behind_a_definition_establishes_what_its_arm_descends_on() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "def /is_zero: (x: #NatType) -> #BoolType = (x: #NatType) => #NatEql(x, 0);",
    );

    let body =
        "#{goal = Type} match /is_zero(n) | false => /f(#NatSub(n, 1)) | true => #NatType end";

    assert!(descends(&mut certifier, &group(body)));
}

/// An arm that splits a lambda's binder splits what the binder stands for: in `((x) => match x | 0 => … | k + 1 => f(k) end)(n)` the lambda's body runs with `x` being `n`, so the arm's `k + 1` is `n`'s case too and `k` is below `n`.
#[test]
fn an_arm_splitting_an_applied_lambdas_binder_splits_what_the_binder_stands_for() {
    let body = fill!(
        "((x: #NatType) => ${split})(n)",
        split = split("x", "/f(pred)")
    );

    assert!(descends(&mut certifier(), &group(&body)));
}

/// What is left of a number once another is taken off it is at most that number: taken off the part an arm hands over it is below what the arm matched, and taken off the whole, by a number nothing holds above zero, it may be all of it.
#[test]
fn a_number_less_any_other_is_graded_at_most_itself() {
    assert!(descends(
        &mut certifier(),
        &group(&split("n", "/f(#NatSub(pred, n))"))
    ));

    for taken in ["n", "#NatSub(1, 1)"] {
        let body = fill!(
            "#{goal = Type} match n | 0 => #NatType | _ => /f(#NatSub(n, ${taken})) end",
            taken
        );

        assert!(!descends(&mut certifier(), &group(&body)), "{body}");
    }
}

/// Zero ruled out of a lambda's binder is ruled out of what it stands for: in `((x) => match x | 0 => … | _ => f(x - 1) end)(n)` the default runs with `x` being `n` and nonzero, so `x - 1` is below `n`, as a default over `n` itself reads it, and a boolean guard's `false` arm over `x == 0` alike.
#[test]
fn zero_ruled_out_of_an_applied_lambdas_binder_is_ruled_out_of_what_it_stands_for() {
    for body in [
        "((x: #NatType) => #{goal = Type} match x | 0 => #NatType | _ => /f(#NatSub(x, 1)) end)(n)",
        "((x: #NatType) => #{goal = Type} match #NatEql(x, 0) | false => /f(#NatSub(x, 1)) | true => #NatType end)(n)",
    ] {
        assert!(descends(&mut certifier(), &group(body)), "{body}");
    }
}

/// A lambda applied on the spot to a `let`-bound local stands for what the `let` stands for, as every graded call reads the local: in `let u = n; ((x) => match x | 0 => … | pred + 1 => f(pred) end)(u)` the arm takes `n` apart, so the call descends.
#[test]
fn a_lambda_applied_to_a_let_bound_local_stands_for_what_the_let_stands_for() {
    let body = fill!(
        "let u: #NatType = n; ((x: #NatType) => ${split})(u)",
        split = split("x", "/f(pred)")
    );

    assert!(descends(&mut certifier(), &group(&body)), "{body}");
}

/// A self-call in the type of a member's own parameter is graded as one in its body is: `t(n, n)` in `m`'s type hands `n` back whole.
#[test]
fn a_self_call_in_a_leading_binders_type_does_not_descend() {
    let group = "#{rec = /t, inhabitant = () => (n: #NatType, m: #NatType) => {}}\ndef /t: (n: #NatType, m: #NatType) -> Type = (n: #NatType, m: ((y: Type) => #NatType)(/t(n, n))) => #NatType;";

    assert!(!descends(&mut certifier(), group));
}

/// The size reader reads a call's argument by plain reduction (`Driver::reduce_graded`), which asks the certifier's conversion nothing: an argument below the caller's only to a question — a match on a proof of `Same(h(a), h((x => x)(a)))`, whose two indices are one call to conversion and two as reduction leaves them — descends on nothing. The control states the two indices alike, which the rule holds one with no question, and descends. Totality reads terms this way because conversion's proof irrelevance is sound only while acceptance waits on a totality that rests on no verdict of conversion's.
#[test]
fn a_call_below_its_caller_only_to_a_question_descends_on_nothing() {
    let group = |asked: &str| {
        let mut certifier = certifier();
        declared(&mut certifier, SAME);
        let instance = fill!("#{node = InductType} /Same()(h(a), ${asked})", asked);

        descends(&mut certifier, &fill!(ASKED_ARGUMENT, instance))
    };

    assert!(
        group("h(a)"),
        "the indices stated alike descend, or the refusal below proves nothing"
    );
    assert!(!group("h(((x: #NatType) => x)(a))"));
}

/// Zero ruled out of a lambda's binder is ruled out of what it stands for only where it stands for it bare: in `((x) => match x | 0 => … | _ => f(n - 1) end)(n + 1)` the default rules zero out of a successor, which says nothing of `n`, so `n - 1` is at most `n`, and at `0` the call hands back what it was handed.
#[test]
fn zero_ruled_out_of_a_binder_standing_for_a_successor_is_ruled_out_of_no_parameter() {
    let body = "((x: #NatType) => #{goal = Type} match x | 0 => #NatType | _ => /f(#NatSub(n, 1)) end)(#NatAdd(n, 1))";

    assert!(!descends(&mut certifier(), &group(body)));
}

/// What an arm establishes of a lambda's binder, and so of what the binder stands for, leaves with the arm: past a `let` whose value split `x`, standing for `n`, at a default or at `pred + 1`, `n` is neither nonzero nor a successor, so `n - 1` is at most `n`.
#[test]
fn what_an_arm_establishes_of_an_applied_lambdas_binder_leaves_with_the_arm() {
    for arm in ["_", "pred + 1"] {
        let body = fill!(
            "((x: #NatType) => let b: #BoolType = #{goal = #BoolType} match x | 0 => false | ${arm} => true end; #{goal = Type} match b | false => /f(#NatSub(n, 1)) | true => #NatType end)(n)",
            arm
        );

        assert!(!descends(&mut certifier(), &group(&body)), "{body}");
    }
}

/// A curried spine whose head is a lambda applied on the spot binds its later list to the lambda the head's body is, as what that binder stands for: in `((x) => (y) => f(y))(0)(n)` the call is at the caller's own argument and descends on nothing, and through a split of `y` the call is below `n` and descends.
#[test]
fn a_curried_spine_binds_its_later_list_to_the_lambda_its_head_answers() {
    assert!(!descends(
        &mut certifier(),
        &group("((x: #NatType) => (y: #NatType) => /f(y))(0)(n)")
    ));

    let body = fill!(
        "((x: #NatType) => (y: #NatType) => ${split})(0)(n)",
        split = split("y", "/f(pred)")
    );
    assert!(descends(&mut certifier(), &group(&body)));
}

/// A member handed in a curried spine's later list is named bare, a call graded unknown, whatever the lambda the head answers does with it: `((x) => (h) => h(x))(n)(f)` applies `f` at the caller's own argument.
#[test]
fn a_member_handed_in_a_later_list_is_a_call_of_unknown_grade() {
    let body = "((x: #NatType) => (h: (k: #NatType) -> Type) => h(x))(n)(/f)";

    assert!(!descends(&mut certifier(), &group(body)));
}

/// A member called across two argument lists makes one call of its two leading lambdas: `t(n)(m)` hands `t` both its parameters back.
#[test]
fn a_member_called_across_two_lists_is_one_call_of_both_its_parameters() {
    let group = "#{rec = /t, inhabitant = () => (n: #NatType) => (m: #NatType) => {}}\ndef /t: (n: #NatType) -> (m: #NatType) -> Type = (n: #NatType) => (m: #NatType) => /t(n)(m);";

    assert!(!descends(&mut certifier(), group));
}

/// An arm's case stands for the scrutinee as a graded call reads it, a variable an index inversion solved standing as written: under `q`'s arm, whose inversion solves `t` to `k`, `match t` takes `t` apart, so the call on `pred` descends.
#[test]
fn an_arm_after_an_inversion_takes_apart_the_variable_a_call_names() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "induct /Q: (i: #NatType) -> pub Type\n| c(k: #NatType): (k)\nend",
    );
    let group = "#{rec = /d, inhabitant = () => (t: #NatType, q: #{node = InductType} /Q()(t)) => {}}\ndef /d: (t: #NatType, q: #{node = InductType} /Q()(t)) -> Type = (t: #NatType, q: #{node = InductType} /Q()(t)) => #{goal = Type, cases = {family = /Q}} match q | c(k) => #{goal = Type} match t | 0 => #NatType | pred + 1 => /d(pred, #{node = Variant} /Q/c(pred)) end end;";

    assert!(descends(&mut certifier, group));
}

/// A guard rules zero out of its comparison's operand as a graded call reads it, a variable an index inversion solved standing as written: under `q`'s arm, whose inversion solves `t` to `k`, the `false` arm of `t == 0` rules zero out of `t`, so the call on `t - 1` descends.
#[test]
fn a_guard_after_an_inversion_rules_zero_out_of_the_variable_a_call_names() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "induct /Q: (i: #NatType) -> pub Type\n| c(k: #NatType): (k)\nend",
    );
    let group = "#{rec = /d, inhabitant = () => (t: #NatType, q: #{node = InductType} /Q()(t)) => {}}\ndef /d: (t: #NatType, q: #{node = InductType} /Q()(t)) -> Type = (t: #NatType, q: #{node = InductType} /Q()(t)) => #{goal = Type, cases = {family = /Q}} match q | c(k) => #{goal = Type} match #NatEql(t, 0) | false => /d(#NatSub(t, 1), #{node = Variant} /Q/c(#NatSub(t, 1))) | true => #NatType end end;";

    assert!(descends(&mut certifier, group));
}

/// The fixture of the guard above, its `false` arm a type `${built}` states: `/d(t, q)` calls itself inside a type it builds, after an inversion solved `t`.
const BUILDING: &str = "#{rec = /d, inhabitant = () => (t: #NatType, q: #{node = InductType} /Q()(t)) => {}}\ndef /d: (t: #NatType, q: #{node = InductType} /Q()(t)) -> Type = (t: #NatType, q: #{node = InductType} /Q()(t)) => #{goal = Type, cases = {family = /Q}} match q | c(k) => #{goal = Type} match #NatEql(t, 0) | false => ${built} | true => #NatType end end;";

/// Whether [`BUILDING`]'s calls descend at `built`, where `/Q` is declared.
fn building(built: &str) -> bool {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "induct /Q: (i: #NatType) -> pub Type\n| c(k: #NatType): (k)\nend",
    );

    descends(&mut certifier, &fill!(BUILDING, built))
}

/// A function type's parts are typed as they stand, so a call in its domain is graded at the variable it names and not at what an inversion solved the variable to. The control calls at the caller's own arguments.
#[test]
fn a_call_in_a_function_type_after_an_inversion_is_graded_as_it_is_written() {
    assert!(building(
        "(/d(#NatSub(t, 1), #{node = Variant} /Q/c(#NatSub(t, 1)))) -> #NatType"
    ));
    assert!(!building("(/d(t, q)) -> #NatType"));
}

/// A tuple type's fields are typed as they stand, as a function type's parts are.
#[test]
fn a_call_in_a_tuple_type_after_an_inversion_is_graded_as_it_is_written() {
    assert!(building(
        "{/d(#NatSub(t, 1), #{node = Variant} /Q/c(#NatSub(t, 1))), #NatType}"
    ));
    assert!(!building("{/d(t, q), #NatType}"));
}

/// A case of an expression takes its value apart as a case of a binder does, so the binders it opens are below the value the expression reads at: a payload of a case on `x.next` is below `x`, and the call on it descends.
#[test]
fn a_case_on_a_field_takes_apart_what_is_below_the_record() {
    let declaring = || {
        let mut certifier = certifier();
        declared(
            &mut certifier,
            "induct /Opt(A: Type): pub Type\n| none()\n| some(a: A)\nend\nstruct /S: pub Type { next: #{node = InductType} /Opt(#{node = StructType} /S()) }",
        );

        certifier
    };
    let group = |call: &str| {
        fill!(
            "#{rec = /f, inhabitant = () => (x: #{node = StructType} /S()) => {}}\ndef /f: (x: #{node = StructType} /S()) -> Type = (x: #{node = StructType} /S()) => #{goal = Type, cases = {family = /Opt}} match #{field = Struct(/S, 0)} x.0 | none() => #NatType | some(y) => ${call} end;",
            call
        )
    };

    assert!(descends(&mut declaring(), &group("/f(y)")));
    assert!(!descends(&mut declaring(), &group("/f(x)")));
}

/// A part of a case on an expression stays below the parameter the expression is at most, whichever of the two an arm inside takes apart: `pred`, of a case on `n - 1`, is below `n` under a later match on `n` and under one on `pred`, whose own part is below it in turn. A call at `n` itself descends on nothing under the same arms, and neither does one at the part of a case on `n + 1`, which is `n`.
#[test]
fn a_part_of_a_case_on_an_expression_stays_below_past_a_later_arm() {
    let body = |first: &str, second: &str, call: &str| {
        let later = fill!(
            "#{goal = Type} match ${second} | 0 => #NatType | inner + 1 => ${call} end",
            second,
            call
        );

        group(&split(first, &later))
    };

    for (second, call) in [
        ("n", "/f(pred)"),
        ("pred", "/f(pred)"),
        ("pred", "/f(inner)"),
    ] {
        let group = body("#NatSub(n, 1)", second, call);

        assert!(descends(&mut certifier(), &group), "{group}");
    }
    for (first, call) in [("#NatSub(n, 1)", "/f(n)"), ("#NatAdd(n, 1)", "/f(pred)")] {
        let group = body(first, "n", call);

        assert!(!descends(&mut certifier(), &group), "{group}");
    }
}

/// A call's argument is read as it is written, and no equation an arm assumes answers it: under the arm where `n` is not zero, an arm on `n - 1` assumes it is `pred + 1`, and the call on `id(n - 1)`, which the size order unfolds, is below `n` there as it is outside.
#[test]
fn a_call_is_read_with_no_equation_an_arm_assumes() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "def /id: (x: #NatType) -> #NatType = (x: #NatType) => x;",
    );
    let body = "#{goal = Type} match #NatEql(n, 0) | false => #{goal = Type} match #NatSub(n, 1) | 0 => #NatType | pred + 1 => /f(/id(#NatSub(n, 1))) end | true => #NatType end";

    assert!(descends(&mut certifier, &group(body)));
}

/// A field read an index inversion equated stands as written where a graded call reads it, as a variable it solved does: under the arm where `n` is not zero, `w(n - 1)`'s inversion equates `p.0` with `n - 1`, and a call on `id(p.0)`, which the size order unfolds, reads a field of `p` and nothing below `n`, so it is refused where the call on `n - 1` descends.
#[test]
fn a_field_read_an_inversion_equated_is_no_descent() {
    let declaring = || {
        let mut certifier = certifier();
        declared(
            &mut certifier,
            "struct /P: pub Type { x: #NatType }\ninduct /B: (i: #NatType, j: #NatType) -> pub Type\n| b(k: #NatType): (k, k)\nend\ndef /id: (x: #NatType) -> #NatType = (x: #NatType) => x;",
        );

        certifier
    };
    let read = "#{field = Struct(/P, 0)} p.0";
    let group = |call: &str| {
        fill!(
            "#{rec = /d, inhabitant = () => (n: #NatType, p: #{node = StructType} /P(), w: (m: #NatType) -> #{node = InductType} /B()(${read}, m)) => {}}\ndef /d: (n: #NatType, p: #{node = StructType} /P(), w: (m: #NatType) -> #{node = InductType} /B()(${read}, m)) -> Type = (n: #NatType, p: #{node = StructType} /P(), w: (m: #NatType) -> #{node = InductType} /B()(${read}, m)) => #{goal = Type} match #NatEql(n, 0) | false => #{goal = Type, cases = {family = /B}} match w(#NatSub(n, 1)) | b(k) => ${call} end | true => #NatType end;",
            read,
            call
        )
    };

    assert!(descends(
        &mut declaring(),
        &group("/d(#NatSub(n, 1), p, w)")
    ));
    assert!(!descends(
        &mut declaring(),
        &group(&fill!("/d(/id(${read}), p, w)", read))
    ));
}

/// An applied lambda's argument is read where a call names its binder, under every arm around the call: in `((x) => match n | 0 => … | pred + 1 => f(x) end)(n - 1)` the arm makes `n` a successor, so the call on `x`, which is `n - 1`, is below `n`, and not at most `n` as where the lambda is applied. The control hands `n` on.
#[test]
fn an_applied_lambdas_argument_is_read_where_a_call_names_its_binder() {
    let group = |argument: &str| {
        group(&fill!(
            "((x: #NatType) => ${split})(${argument})",
            argument,
            split = split("n", "/f(x)")
        ))
    };

    assert!(descends(&mut certifier(), &group("#NatSub(n, 1)")));
    assert!(!descends(&mut certifier(), &group("n")));
}
