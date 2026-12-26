//! A call in a callback, graded where its callee applies it: modules built by hand and put to the certifier alone, each claim beside the program `curios`'s `tests::rules::totality_callback`, `totality_callback_binder` or `totality_nested` puts to both checkers.

use {super::test_support::*, crate::*, curios_common::fill};

/// `h`, which applies `f` below `n` and hands it on in place, and `spin`, which recurs through the lambda it hands `h`: `${zero}` is `h`'s `0` arm.
const THROUGH_A_CALLBACK: &str = r#"
induct /T: pub Prop
| t()
end

#{rec = /h}
let /h: (n: #NatType, f: (#NatType) -> #{node = InductType} /T()) -> #{node = InductType} /T() =
    (n: #NatType, f: (#NatType) -> #{node = InductType} /T()) =>
        #{goal = #{node = InductType} /T()}
        match n
        | 0 => ${zero}
        | k + 1 =>
            #{goal = #{node = InductType} /T()}
            match k | 0 => /h(k, f) | j + 1 => f(j) end
        end;

#{rec = /spin}
let /spin: (n: #NatType) -> #{node = InductType} /T() =
    (n: #NatType) => /h(n, (c: #NatType) => /spin(c));
"#;

/// The certifier summarizes how a definition applies its parameters from the module it judges, with no elaborator's record beside it, and a use its walk does not follow leaves the summary empty: with `h`'s `0` arm a constructor, `h` applies `f` below `n` alone and `spin` descends through it; with the arm applying `f` at `n + 1` through a `let` alias, `h` publishes nothing for `f` and `spin`, whose `spin(1)` is `h(0, …)` applying the lambda at `1`, does not descend. Read as unseen, the alias would leave `f(j)` the summary's one application, and the certifier would admit a proof that recurs for ever. `curios`'s `tests::rules::totality_callback` puts the alias, among the other routes, to both checkers as a program.
#[test]
fn a_callback_applied_through_an_alias_at_a_value_not_below_is_not_graded_below() {
    let zero = "#{node = Variant} /T/t()";
    let control = text_refusals(&fill!(THROUGH_A_CALLBACK, zero));
    assert_eq!(
        control,
        Vec::new(),
        "a recursion through a callback its callee applies below its argument descends"
    );

    let zero = "let g: (#NatType) -> #{node = InductType} /T() = f; g(#NatAdd(n, 1))";
    let verdicts = text_refusals(&fill!(THROUGH_A_CALLBACK, zero));
    assert!(
        refuses(&verdicts, Some("spin"), |error| matches!(
            error,
            Error::NotTotal { .. }
        )),
        "a callback applied through an alias at a value not below was graded below: {verdicts:?}",
    );
}

/// `/hide` and `/relay` are one group, `/relay`'s type taking a callback at the place `/hide`'s `f` stands while its body is `${relay}`, a definition outside the group named or applied in part, which binds no parameter. `/hide` hands `/relay` `${callback}` where `n` is `0` and applies `f` to `k`, below `n`, otherwise, and `/spin` recurses through the callback it hands `/hide`.
const A_CALLBACK_HANDED_TO_A_MEMBER_WHOSE_BODY_BINDS_NONE: &str = r#"
let /apply: (m: #NatType, g: (#NatType) -> #{node = InductType} /std/Bool/True()) ->
    #{node = InductType}
    /std/Bool/True() =
    (m: #NatType, g: (#NatType) -> #{node = InductType} /std/Bool/True()) => g(0);
let /pick: (z: #NatType) ->
    (m: #NatType, g: (#NatType) -> #{node = InductType} /std/Bool/True()) ->
        #{node = InductType}
        /std/Bool/True() =
    (z: #NatType) => (m: #NatType, g: (#NatType) -> #{node = InductType} /std/Bool/True()) => g(z);
#{rec = /hide}
let /hide: (n: #NatType, f: (#NatType) -> #{node = InductType} /std/Bool/True()) ->
    #{node = InductType}
    /std/Bool/True() =
    (n: #NatType, f: (#NatType) -> #{node = InductType} /std/Bool/True()) =>
        #{goal = #{node = InductType} /std/Bool/True()}
        match n | 0 => /relay(n, ${callback}) | k + 1 => f(k) end;
#{rec = /hide}
let /relay: (m: #NatType, g: (#NatType) -> #{node = InductType} /std/Bool/True()) ->
    #{node = InductType}
    /std/Bool/True() =
    ${relay};
#{rec = /spin}
let /spin: (n: #NatType) -> #{node = InductType} /std/Bool/True() =
    (n: #NatType) => /hide(n, (c: #NatType) => /spin(c));
"#;

// A member's parameters are the ones its leading lambdas bind, whatever its type takes: `/relay` named as `/apply` or as `/pick(0)` binds none, so `/hide` handing `f` to it at its own place hands `f` to what `/relay` is, which applies it to `0`, and `/hide` publishes nothing for `f`. Counted by its type, `f` would be `/relay`'s second parameter, which no body of the group applies: `/hide`'s summary would hold `f(k)` alone, below `n`, and `/spin`, which at `0` is `/apply(0, …)`, `/spin(0)` again, would descend. No program reaches either module, since the elaborator refuses a group whose members do not all need one another. The control hands `/relay` a callback of its own, so `/hide` applies `f` below `n` alone and `/spin` descends. `curios`'s `tests::rules::totality_descent` puts a member whose body binds fewer parameters than its type takes to both checkers as `a_callback_handed_past_a_members_parameters_is_graded_as_unrelated`.
#[test]
fn a_callback_handed_to_a_member_whose_body_binds_no_parameter_is_graded_as_unrelated() {
    let verdicts = |relay: &str, callback: &str| {
        let module = fill!(
            A_CALLBACK_HANDED_TO_A_MEMBER_WHOSE_BODY_BINDS_NONE,
            relay,
            callback
        );
        text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module))
    };
    for relay in ["/apply", "/pick(0)"] {
        let refused = verdicts(relay, "f");
        assert!(
            refuses(&refused, Some("spin"), |error| matches!(
                error,
                Error::NotTotal { .. }
            )),
            "`/relay` as `{relay}`: a callback handed to a member that binds no parameter was graded below `n`: {refused:?}",
        );

        let control = verdicts(
            relay,
            "(x: #NatType) => #{node = Variant} /std/Bool/True/qed()",
        );
        assert_eq!(
            control,
            Vec::new(),
            "`/relay` as `{relay}`: the control stopped certifying, a callback `/hide` applies below `n` alone",
        );
    }
}

/// `/loop`'s type opens one list and answers `/Next`, a definition whose value is a second list, while its body binds both by leading lambdas, and calls `${call}` where `n` is a successor.
const A_SECOND_LIST_THAT_IS_A_DEFINITIONS_VALUE: &str = r#"
let /Next: Prop =
    (f: (#NatType) -> #{node = InductType} /std/Bool/True()) ->
        #{node = InductType}
        /std/Bool/True();
#{rec = /loop}
let /loop: (n: #NatType) -> /Next =
    (n: #NatType) => (f: (#NatType) -> #{node = InductType} /std/Bool/True()) =>
        #{goal = #{node = InductType} /std/Bool/True()}
        match n | 0 => f(0) | k + 1 => ${call} end;
"#;

// A member's parameters as the certifier records its calls against them are the ones the walk counts as the columns of a call to it: both are its leading lambdas, the second here checked against `/Next` reduced, so `/loop(n)(f)` grades on a square matrix and its diagonal, `n` handed back at `n`, carries no decrease. Bound by the first lambda alone, `/loop` would grade the call on one row against two columns, which composes with nothing and is no idempotent, so the group would descend on a call that hands back everything it was handed. The control descends on `k`.
#[test]
fn a_member_whose_second_list_is_a_definitions_value_is_graded_over_both_its_lambdas() {
    let verdicts = |call: &str| {
        let module = fill!(A_SECOND_LIST_THAT_IS_A_DEFINITIONS_VALUE, call);
        text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module))
    };

    let refused = verdicts("/loop(n)(f)");
    assert!(
        refuses(&refused, Some("loop"), |error| matches!(
            error,
            Error::NotTotal { .. }
        )),
        "a call handing back both of a member's lists descended: {refused:?}",
    );
    assert_eq!(
        verdicts("/loop(k)(f)"),
        Vec::new(),
        "the control stopped certifying, a call on the predecessor",
    );
}

/// `each` applies `p` to the `Never` a `more` holds and the function that answers to `r` unchanged, and `split` applies `p` to that `Never` and `q` to `r` unchanged. `Never` has no closed value, so a `spin` whose calls descend is a total function out of it; `${spin}` is what `spin` hands its callee.
const CALLBACKS_OUT_OF_AN_EMPTY_TYPE: &str = r#"
induct /Never: pub Type
| more(x: #{node = InductType} /Never())
end

#{rec = /each}
let /each: (
    n: #NatType,
    t: #{node = InductType} /Never(),
    r: #{node = InductType} /Never(),
    p: (#{node = InductType} /Never()) -> (#{node = InductType} /Never()) -> /std/Bool/False
) -> /std/Bool/False =
    (
        n: #NatType,
        t: #{node = InductType} /Never(),
        r: #{node = InductType} /Never(),
        p: (#{node = InductType} /Never()) -> (#{node = InductType} /Never()) -> /std/Bool/False
    ) =>
        #{goal = /std/Bool/False}
        match n
        | 0 => #{goal = /std/Bool/False, cases = {family = /Never}} match t | more(x) => p(x)(r) end
        | k + 1 => /each(k, t, r, p)
        end;

#{rec = /split}
let /split: (
    n: #NatType,
    t: #{node = InductType} /Never(),
    r: #{node = InductType} /Never(),
    p: (#{node = InductType} /Never()) -> /std/Bool/False,
    q: (#{node = InductType} /Never()) -> /std/Bool/False
) -> /std/Bool/False =
    (
        n: #NatType,
        t: #{node = InductType} /Never(),
        r: #{node = InductType} /Never(),
        p: (#{node = InductType} /Never()) -> /std/Bool/False,
        q: (#{node = InductType} /Never()) -> /std/Bool/False
    ) =>
        #{goal = /std/Bool/False}
        match n
        | 0 => #{goal = /std/Bool/False, cases = {family = /Never}} match t | more(x) => p(x) end
        | k + 1 => q(r)
        end;

#{rec = /spin}
let /spin: (t: #{node = InductType} /Never()) -> /std/Bool/False =
    (t: #{node = InductType} /Never()) => ${spin};
/std/Bool/True/qed()
"#;

/// The verdicts on [`CALLBACKS_OUT_OF_AN_EMPTY_TYPE`] with `spin` handing its callee `spin`.
fn spin_refusals(spin: &str) -> Vec<Refusal> {
    core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${CALLBACKS}",
        PROPOSITIONS,
        CALLBACKS = fill!(CALLBACKS_OUT_OF_AN_EMPTY_TYPE, spin)
    ))
}

/// Whether `verdicts` refuse `spin` as a proof not known to terminate, its group not descending.
fn spin_does_not_descend(verdicts: &[Refusal]) -> bool {
    refuses(verdicts, Some("spin"), |error| {
        matches!(error, Error::NoValue { .. })
    })
}

// A bound a callback is handed stays with its binders: `each` stands `c` below `t`, and the lambda the callback answers binds `e` to `r`, which `spin` hands `t` itself, so `spin(e)` is `spin(t)` again. `curios`'s `tests::rules::totality_callback_binder` puts the program to both checkers under this name. The control recurses on `c`.
#[test]
fn a_lambda_a_callback_answers_takes_none_of_the_callbacks_bounds() {
    let attack = spin_refusals(
        "/each(0, t, t, (c: #{node = InductType} /Never()) => (e: #{node = InductType} /Never()) => /spin(e))",
    );
    assert!(spin_does_not_descend(&attack), "{attack:?}");

    let control = spin_refusals(
        "/each(0, t, t, (c: #{node = InductType} /Never()) => (e: #{node = InductType} /Never()) => /spin(c))",
    );
    assert!(!refuses(&control, Some("spin"), |_| true), "{control:?}");
}

// Each argument of a call is bounded by the applications of its own parameter: `split` stands `p`'s binder below `t` and `q`'s at `r`, which `spin` hands `t` itself, so `spin(e)` is `spin(t)` again. `curios`'s `tests::rules::totality_callback_binder` puts the program to both checkers under this name. The control's `q` callback recurses on what a `more` of `t` holds.
#[test]
fn a_callbacks_sibling_is_bounded_by_its_own_applications() {
    let attack = spin_refusals(
        "/split(1, t, t, (c: #{node = InductType} /Never()) => /spin(c), (e: #{node = InductType} /Never()) => /spin(e))",
    );
    assert!(spin_does_not_descend(&attack), "{attack:?}");

    let control = spin_refusals(
        "/split(1, t, t, (c: #{node = InductType} /Never()) => /spin(c), (e: #{node = InductType} /Never()) => #{goal = /std/Bool/False, cases = {family = /Never}} match t | more(y) => /spin(y) end)",
    );
    assert!(!refuses(&control, Some("spin"), |_| true), "{control:?}");
}

/// `/g`'s leading lambdas answer a record whose field lambda applies its own `f` below `n`, and `/spin` is `${spin}`, which hands a callback to a field a projection reads.
const A_PROJECTION_BESIDE_A_SUMMARIZED_CALL: &str = r#"
let /g: (n: #NatType, u: (#NatType) -> #NatType) -> {
    #NatType,
    ((#NatType) -> #{node = InductType} /std/Bool/True()) -> #{node = InductType} /std/Bool/True()} =
    (n: #NatType, u: (#NatType) -> #NatType) =>
        (
            u(0),
            (f: (#NatType) -> #{node = InductType} /std/Bool/True()) =>
                #{goal = #{node = InductType} /std/Bool/True()}
                match n | 0 => #{node = Variant} /std/Bool/True/qed() | k + 1 => f(k) end);

#{rec = /spin}
let /spin: (n: #NatType) -> #{node = InductType} /std/Bool/True() =
    (n: #NatType) => ${spin};
"#;

// The steps after a projection belong to the application its head is and to nothing typed inside a head of another kind: a lambda applied on the spot takes them itself, binding no binder past the projected field, and a local a `let` binds types nothing, so `/g`'s call, which the tuple the projection reads holds or binds, is graded at its own path, where `/g`'s leading lambdas state nothing of the callback, and the callback the tuple applies at `n` is graded as unrelated. Handed to `/g`'s call, the steps would read `/g`'s field lambda's summary and bound `c` below `n`. The control projects `/g`'s own record, whose field applies the callback below `n`.
#[test]
fn a_projections_steps_reach_no_application_typed_inside_its_head() {
    let verdicts = |spin: &str| {
        let module = fill!(A_PROJECTION_BESIDE_A_SUMMARIZED_CALL, spin);
        text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module))
    };
    for (head, spin) in [
        (
            "a lambda applied on the spot",
            "((r: {#NatType, ((#NatType) -> #{node = InductType} /std/Bool/True()) -> #{node = InductType} /std/Bool/True()}) => (0, (f: (#NatType) -> #{node = InductType} /std/Bool/True()) => f(n)))(/g(n, (x: #NatType) => x)).1((c: #NatType) => /spin(c))",
        ),
        (
            "a local a `let` binds",
            "let t: {{#NatType, ((#NatType) -> #{node = InductType} /std/Bool/True()) -> #{node = InductType} /std/Bool/True()}, ((#NatType) -> #{node = InductType} /std/Bool/True()) -> #{node = InductType} /std/Bool/True()} = (/g(n, (x: #NatType) => x), (f: (#NatType) -> #{node = InductType} /std/Bool/True()) => f(n)); t.1((c: #NatType) => /spin(c))",
        ),
    ] {
        let refused = verdicts(spin);
        assert!(
            refuses(&refused, Some("spin"), |error| matches!(
                error,
                Error::NotTotal { .. }
            )),
            "a projection out of {head}: a callback applied at `n` was graded below it: {refused:?}",
        );
    }
    let control = verdicts("/g(n, (x: #NatType) => x).1((c: #NatType) => /spin(c))");
    assert_eq!(
        control,
        Vec::new(),
        "the control stopped certifying, a callback `/g`'s field lambda applies below `n`",
    );
}

/// `/spin`, a recursion handing back both its arguments, whose type takes them at once and answers `${answers}`, and whose body binds them by `${lambdas}`.
const A_MEMBER_WHOSE_LAMBDAS_ARE_NOT_ITS_TYPES: &str = r#"
#{rec = /spin}
let /spin: (n: #NatType, m: #NatType) -> ${answers} =
    ${lambdas} => /spin(n, m);
"#;

// A member's leading lambdas are its parameters to the call recorder only where the λ rule reads them against its type's telescope, and a body whose lambdas are not that telescope is refused before any call of it is graded: written with a mark the type does not state, or curried where the type takes both at once, the λ rule would be passed by, no parameter bound, and `/spin(n, m)` graded on no row against two columns, which composes with nothing and is no idempotent, so a recursion handing back everything it was handed would descend. Stating that it descends, `/spin` is refused for the statement, before its body is typed. Stating nothing, it is refused for the body's mismatch where it answers a natural, which owes no descent, and for the descent it does not state where it answers a type, which owes one. The control binds both as the type states, and does not descend either.
#[test]
fn a_member_whose_lambdas_are_not_its_types_telescope_is_refused_before_its_calls_are_graded() {
    const TYPE: &str = "#{level = 0} Type";
    let module = |lambdas: &str, answers: &str| {
        let module = fill!(A_MEMBER_WHOSE_LAMBDAS_ARE_NOT_ITS_TYPES, lambdas, answers);
        fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module)
    };
    let not_descending = |error: &Error| matches!(error, Error::NotDescending { .. });

    assert_eq!(
        text_refusals(&module("(n: #NatType, m: #NatType)", "#NatType")),
        Vec::new(),
        "the control, whose lambdas are its type's telescope, stopped certifying",
    );
    for lambdas in [
        "(@n: #NatType, m: #NatType)",
        "(n: #NatType) => (m: #NatType)",
    ] {
        let refused = text_refusals(&module(lambdas, "#NatType"));
        assert!(
            refuses(&refused, Some("spin"), |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "`{lambdas}`: a member whose lambdas are not its type's telescope was not refused as a mismatch: {refused:?}",
        );

        let owing = module(lambdas, TYPE);
        assert!(
            refuses(&text_refusals(&owing), Some("spin"), not_descending),
            "`{lambdas}`: a member that owes descent and makes none was not named",
        );
    }
}

/// `hold`, whose leading lambdas apply its `g` nowhere and whose field lambda applies it at its own argument, held at `a` of the record `m` answers, `m` handing it `${handed}`; closed by `m(0).a.step(0)`, which loops wherever `${handed}` calls `m`.
const HANDED_TO_A_DEFINITION_HELD_AT_ITS_FIELD: &str = r#"
struct /Inner: Type {
    step: (#NatType) -> #{node = InductType} /std/Bool/False(),
}

struct /Outer: Type {
    a: #{node = StructType} /Inner(),
}

let /hold: (g: (#NatType) -> #{node = StructType} /Outer()) -> #{node = StructType} /Inner() =
    (g: (#NatType) -> #{node = StructType} /Outer()) =>
        /Inner {
            (k: #NatType) =>
                (#{field = Struct(/Inner, 0)} (#{field = Struct(/Outer, 0)} g(k).0).0)(k) };

#{rec = /m}
let /m: (n: #NatType) -> #{node = StructType} /Outer() =
    (n: #NatType) => /Outer { /hold(${handed}) };

(#{field = Struct(/Inner, 0)} (#{field = Struct(/Outer, 0)} /m(0).0).0)(0)
"#;

// A member handed to a definition held at a field of its own record is a call of each of its parts: `hold`'s field lambda applies what it is handed where it runs, which no part of `m` grades, so the application is typed as it stands where the record is answered, `m` named bare escaping and a lambda calling it recording its call, and the closing term at `False` reaches a member that does not descend. `curios`'s `tests::rules::totality_nested` puts the program to both checkers under this name, beside a control; the term at `False` has none.
#[test]
fn a_member_handed_to_a_definition_held_at_its_field_is_a_call_of_each_of_its_parts() {
    for handed in ["/m", "(j: #NatType) => /m(j)"] {
        let module = fill!(HANDED_TO_A_DEFINITION_HELD_AT_ITS_FIELD, handed);
        let verdicts =
            core_text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module));
        assert!(
            refuses(&verdicts, None, |error| matches!(
                error,
                Error::NotTotal { .. }
            )),
            "`{handed}`: the term at `False` was not refused as reaching a member not known to terminate: {verdicts:?}",
        );
    }
}

/// `make`, which answers a function of a record whose field lambda applies `f`, and `outer`, which applies what it is handed and then calls that field; `spin` recurs through the lambda it hands `make`, where what `make` answers is `${used}`.
const A_MAKER_WHOSE_ANSWER_IS_APPLIED: &str = r#"
struct /Runner: pub Type {
    go: (#NatType) -> #BoolType,
}

let /make: (f: (x: #NatType) -> #BoolType) -> (u: #NatType) -> /Runner =
    (f: (x: #NatType) -> #BoolType) => (u: #NatType) => /Runner { (x: #NatType) => f(x) };

let /outer: (g: (u: #NatType) -> /Runner) -> #BoolType =
    (g: (u: #NatType) -> /Runner) => (#{field = Struct(/Runner, 0)} g(0).0)(5);

#{rec = /spin}
let /spin: (n: #NatType) -> #BoolType =
    (n: #NatType) => ${used};
"#;

// An application handed to a definition that applies what it answers is one nothing states the parts of, so its answer escapes and every part of it counts: `make`'s field lambda runs the lambda `spin` hands it, a recursion at an argument that does not descend, as it is where the field is called in place. The ticket is `xboard/tickets/totality/2026_12_01_an_application_whose_answer_the_definition_it_is_handed_to_applies_is_graded_by_its_leading_lambdas_alone_in_the_certifier_where_the_elaborators_walk_reads_every_part`.
#[test]
fn an_application_whose_answer_is_applied_is_a_call_of_every_part() {
    for used in [
        "/outer(/make((x: #NatType) => /spin(x)))",
        "(#{field = Struct(/Runner, 0)} /make((x: #NatType) => /spin(x))(0).0)(5)",
    ] {
        let module = fill!(A_MAKER_WHOSE_ANSWER_IS_APPLIED, used);

        assert!(does_not_end(&module, "spin"), "`{used}`");
    }
}

/// `m`, whose field `f` runs its record's `g`, and whose `g` hands `at` the field `f` of `m` called on its own call: `${parameters}` are `m`'s, and `${inner}` the arguments of the outer call.
const A_MEMBER_CALLED_ON_ITS_OWN_CALL: &str = r#"
struct /Two: pub Type {
    f: (#NatType) -> #BoolType,
    g: (#NatType) -> #BoolType,
}

let /at: (h: (u: #NatType) -> #BoolType) -> #BoolType =
    (h: (u: #NatType) -> #BoolType) => h(0);

#{rec = /m}
let /m: (${parameters}) -> /Two =
    (${parameters}) =>
        /Two {
            (u: #NatType) => (#{field = Struct(/Two, 1)} x.1)(u),
            (u: #NatType) => /at(#{field = Struct(/Two, 0)} /m(${inner}).0) };
"#;

// What a callee applies of a member's path is handed to that path and to no call inside it: `at` applies the field `f` of the outer call of `m`, and the inner call, an argument of that path's head, is a call of every part of `m`, since its record is handed on whole and its `g` runs. So the cycle through `g` is counted wherever the inner call stands among the arguments. The ticket is `xboard/tickets/totality/2026_12_01_a_members_call_typed_inside_a_projections_head_takes_what_was_handed_to_the_path_around_it_and_is_recorded_as_a_call_of_the_parts_that_path_applies_alone`.
#[test]
fn a_members_call_inside_a_path_handed_on_takes_none_of_what_the_path_is_handed() {
    for (parameters, inner) in [
        ("x: /Two, c: #BoolType", "/m(x, c), c"),
        ("c: #BoolType, x: /Two", "c, /m(c, x)"),
    ] {
        let module = fill!(A_MEMBER_CALLED_ON_ITS_OWN_CALL, parameters, inner);

        assert!(does_not_end(&module, "m"), "`{inner}`");
    }
}

/// `m`, whose field `f` runs `at` on the field `f` of `m`'s own call beside `${handed}`, where `at` applies the first to the second.
const A_MEMBERS_FIELD_HANDED_ON_PAST_ITS_ARGUMENTS: &str = r#"
struct /One: pub Type {
    f: (#NatType) -> #BoolType,
}

let /at: (h: (#NatType) -> #BoolType, v: #NatType) -> #BoolType =
    (h: (#NatType) -> #BoolType, v: #NatType) => h(v);

#{rec = /m}
let /m: (c: #BoolType) -> /One =
    (c: #BoolType) =>
        /One {
            (u: #NatType) =>
                #{goal = #BoolType}
                match u
                | 0 => true
                | k + 1 => /at(#{field = Struct(/One, 0)} /m(c).0, ${handed})
                end };
"#;

// A member's field handed on is the member at that path, whatever arguments its head holds: `at` applies the field `f` of `m(c)` to what stands beside it, so the recursion descends where that is below `u`, and does not where it is `u` itself.
#[test]
fn a_members_field_handed_on_is_graded_at_its_path_whatever_its_head_holds() {
    let loops = |handed: &str| {
        does_not_end(
            &fill!(A_MEMBERS_FIELD_HANDED_ON_PAST_ITS_ARGUMENTS, handed),
            "m",
        )
    };

    assert!(!loops("k"));
    assert!(loops("u"));
}

/// `higher`, a type for each natural, handed to `iterate`, which applies it to `seed` after `n` steps of its own: `${handed}` is the `seed` it is handed below `m + 1`.
const A_TYPE_HANDED_TO_AN_ITERATION: &str = r#"
induct /Empty: pub Type
end

#{rec = /iterate}
let /iterate: (f: (#NatType) -> Type, n: #NatType, seed: #NatType) -> Type =
    (f: (#NatType) -> Type, n: #NatType, seed: #NatType) =>
        #{goal = Type}
        match n
        | 0 => (held: f(seed)) -> #{node = InductType} /Empty()
        | m + 1 => /iterate(f, m, seed)
        end;

#{rec = /higher}
let /higher: (n: #NatType) -> Type =
    (n: #NatType) =>
        #{goal = Type}
        match n | 0 => #NatType | m + 1 => /iterate(/higher, 1, ${handed}) end;
"#;

/// `carried`, a type for each natural, handed to `relay`, which applies it to `p`: `${handed}` is what a step of `relay` puts in `p`'s place, `seed` being the `n` of `carried`'s own call.
const A_TYPE_APPLIED_PAST_A_STEP: &str = r#"
induct /Empty: pub Type
end

#{rec = /relay}
let /relay: (outer: (#NatType) -> Type, seed: #NatType, p: #NatType, m: #NatType) -> Type =
    (outer: (#NatType) -> Type, seed: #NatType, p: #NatType, m: #NatType) =>
        #{goal = Type}
        match m
        | 0 => (held: outer(p)) -> #{node = InductType} /Empty()
        | j + 1 => /relay(outer, seed, ${handed}, j)
        end;

#{rec = /carried}
let /carried: (n: #NatType) -> Type =
    (n: #NatType) =>
        #{goal = Type}
        match n | 0 => #NatType | k + 1 => /relay(/carried, n, k, k) end;
"#;

// A type-level recursion through a callback is graded where the callee applies it, after the callee's own steps: `higher` handed `m + 1`, and `carried` where a step of `relay` brings `n` back, are each a type read by unfolding itself, and the certifier refuses each off its own summary of the callee. It fails where that summary loses the application, or is not closed over the callee's calls of itself.
#[test]
fn a_type_level_recursion_through_a_callback_descends_only_where_its_callee_applies_it_below() {
    for (template, name, descending, returning) in [
        (
            A_TYPE_HANDED_TO_AN_ITERATION,
            "higher",
            "m",
            "#NatAdd(m, 1)",
        ),
        (A_TYPE_APPLIED_PAST_A_STEP, "carried", "p", "seed"),
    ] {
        let verdicts = |handed: &str| text_refusals(&fill!(template, handed));

        assert_eq!(
            verdicts(descending),
            Vec::new(),
            "the control stopped certifying, `{name}` applied below its argument",
        );
        let refused = verdicts(returning);
        assert!(
            refuses(&refused, Some(name), |error| matches!(
                error,
                Error::NotDescending { .. }
            )),
            "`{name}` applied at its own argument was graded below: {refused:?}",
        );
    }
}
