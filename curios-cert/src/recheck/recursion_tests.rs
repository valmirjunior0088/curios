//! A recursive member is certified only with its group.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_common::fill,
};

/// `Absurd`, an empty proposition, the recursion `x : Absurd` whose body is `${body}`, and `bad : Absurd`, which is `x`, closing with `bad`.
const A_PROOF_THAT_IS_A_MEMBER: &str = r#"
induct /Absurd: pub Prop
end

#{rec = /x}
def /x: #{node = InductType} /Absurd() = ${body};
def /bad: #{node = InductType} /Absurd() =
    /x;

/bad
: #{node = InductType} /Absurd()
"#;

/// Whether `verdicts` refuse `x`, the recursion `bad` is, for not descending.
fn bad_does_not_descend(verdicts: &[Refusal]) -> bool {
    refuses(verdicts, Some("x"), |error| {
        matches!(error, Error::NoValue { .. })
    })
}

/// A recursion is judged whole before anything reads one of its members: a proof that is its own value is refused for not ending, and a member whose body is not of the type it states is refused for that, though its recursion calls nothing and no rule of totality is in play. `Absurd` is a proposition with no constructors, so either module would be a closed inhabitant of one.
///
/// No surface program reaches the second, since elaboration checks a body at its type before the certifier reads it.
#[test]
fn a_recursive_member_is_certified_only_with_its_group() {
    let does_not_descend = |error: &Error| matches!(error, Error::NoValue { .. });
    let mismatched = |error: &Error| matches!(error, Error::Mismatch { .. });
    for (label, body, refusal) in [
        (
            "a non-descending proof",
            "/x",
            &does_not_descend as &dyn Fn(&Error) -> bool,
        ),
        ("a body that is not of the declared type", "()", &mismatched),
    ] {
        let verdicts = text_refusals(&fill!(A_PROOF_THAT_IS_A_MEMBER, body));

        assert!(
            refuses(&verdicts, Some("x"), refusal),
            "{label}: the certifier accepted a closed inhabitant of an empty proposition: {verdicts:?}",
        );
    }
}

/// The control: a recursion that does not end is accepted where its answer has a value.
///
/// `f(n) = f(n)` at a number does not descend, and that is legal — a program that loops is a program rather than an unsoundness. Refusing every recursion that does not end would close the witness above and take this with it.
#[test]
fn a_member_of_a_legal_group_is_still_accepted() {
    let verdicts = text_refusals(
        r#"
#{rec = /x, inhabitant = () => (n: #NatType) => 0}
def /x: (n: #NatType) -> #NatType = (n2: #NatType) => /x(n2);
def /ok: (n: #NatType) -> #NatType =
    /x;
"#,
    );

    assert_eq!(
        verdicts,
        Vec::new(),
        "general recursion at a relevant type is legal however it is spelled",
    );
}

/// Recursion is general at a relevant type: `f(n) = f(n) + 1` is a program, whose calls nothing unfolds, where unfolding one would equate a number with its successor.
#[test]
fn a_recursion_at_a_datum_that_does_not_descend_is_a_program() {
    assert_eq!(
        text_refusals(
            "#{rec = /f, inhabitant = () => (n: #NatType) => 0}\ndef /f: (n: #NatType) -> #NatType = (n: #NatType) => #NatAdd(/f(n), 1);"
        ),
        Vec::new()
    );
}

/// `Is`, a family a number indexes, and `Opt`, whose `none` is a value at every type and holds nothing of it: together what a type can say of a loop's own answer.
const AN_INDEX_BESIDE_AN_OPTION: &str = r#"
induct /Is: (#NatType) -> Type
| is(n: #NatType): (n)
end
induct /Opt(A: Type): Type
| none()
| some(a: A)
end
"#;

/// The type of a member names the members before it, and neither its own nor one after, whether or not the recursion ends. The value a recursion not shown to end states would else be made of the member it stands for: `none` is typed at the first of these types whatever `a` is, the `a` whose type it is a part of among them. Each twin writes a closed index, or its members in the other order.
#[test]
fn a_members_type_names_only_the_members_before_it() {
    for (label, early, text, twin) in [
        (
            "a loop whose type holds its own answer",
            "a",
            r#"
#{rec = /a, inhabitant = () => (u: {}) => (/Opt/none)(@#{node = InductType} /Is()(0))}
def /a: (u: {}) -> #{node = InductType} /Opt(#{node = InductType} /Is()(#{goal = #NatType, cases = {family = /Opt}} match /a(()) | none() => 0 | some(x) => 1 end)) =
    (u: {}) => /a(u);
"#,
            r#"
#{rec = /a, inhabitant = () => (u: {}) => (/Opt/none)(@#{node = InductType} /Is()(5))}
def /a: (u: {}) -> #{node = InductType} /Opt(#{node = InductType} /Is()(5)) =
    (u: {}) => /a(u);
"#,
        ),
        (
            "a loop whose type names the member after it",
            "a",
            r#"
#{rec = /b, inhabitant = () => (u: {}) => (/Opt/none)(@#{node = InductType} /Is()(0))}
def /b: (u: {}) -> #{node = InductType} /Opt(#{node = InductType} /Is()(/a(()))) =
    (u: {}) => let w: #NatType = /a(()); /b(u);
#{rec = /b, inhabitant = () => (u: {}) => 0}
def /a: (u: {}) -> #NatType =
    (u: {}) => let w: #{node = InductType} /Opt(#{node = InductType} /Is()(/a(()))) = /b(()); /a(u);
"#,
            r#"
#{rec = /a, inhabitant = () => (u: {}) => 0}
def /a: (u: {}) -> #NatType =
    (u: {}) => let w: #{node = InductType} /Opt(#{node = InductType} /Is()(/a(()))) = /b(()); /a(u);
#{rec = /a, inhabitant = () => (u: {}) => (/Opt/none)(@#{node = InductType} /Is()(/a(())))}
def /b: (u: {}) -> #{node = InductType} /Opt(#{node = InductType} /Is()(/a(()))) =
    (u: {}) => let w: #NatType = /a(()); /b(u);
"#,
        ),
        (
            "a recursion that ends, one of whose types names the member after it",
            "b",
            r#"
#{rec = /a}
def /a: (n: #NatType) -> #{node = InductType} /Opt(#{node = InductType} /Is()(/b(n))) =
    (n: #NatType) =>
        let w: #NatType = #{goal = #NatType} match n | 0 => 0 | m + 1 => /b(m) end;
        (/Opt/none)(@#{node = InductType} /Is()(/b(n)));
#{rec = /a}
def /b: (n: #NatType) -> #NatType =
    (n: #NatType) =>
        #{goal = #NatType}
        match n
        | 0 => 0
        | m + 1 => let w: #{node = InductType} /Opt(#{node = InductType} /Is()(/b(m))) = /a(m); 0
        end;
"#,
            r#"
#{rec = /b}
def /b: (n: #NatType) -> #NatType =
    (n: #NatType) =>
        #{goal = #NatType}
        match n
        | 0 => 0
        | m + 1 => let w: #{node = InductType} /Opt(#{node = InductType} /Is()(/b(m))) = /a(m); 0
        end;
#{rec = /b}
def /a: (n: #NatType) -> #{node = InductType} /Opt(#{node = InductType} /Is()(/b(n))) =
    (n: #NatType) =>
        let w: #NatType = #{goal = #NatType} match n | 0 => 0 | m + 1 => /b(m) end;
        (/Opt/none)(@#{node = InductType} /Is()(/b(n)));
"#,
        ),
    ] {
        let verdicts = |text: &str| {
            text_refusals(&fill!(
                "${AN_INDEX_BESIDE_AN_OPTION}${text}",
                AN_INDEX_BESIDE_AN_OPTION,
                text
            ))
        };
        let refused = verdicts(text);
        assert!(
            refused.iter().any(|refusal| {
                matches!(&refusal.error, Error::Undeclared(name) if *name == global(early))
            }),
            "{label}: {refused:?}"
        );
        assert_eq!(verdicts(twin), Vec::new(), "{label}, its twin");
    }
}

/// A member handed bare to an intrinsic operation is a call of it: `f : Absurd = fold([], f, (x, acc) => acc)` is `f` by one reduction, the empty list's fold handing back its initial value, so the group recurs on nothing. The fold applies no argument to the member, and the occurrence is held to descend as any call is.
#[test]
fn a_member_handed_bare_to_a_list_fold_does_not_descend() {
    let body = "#ListFold(#NatType, #{node = InductType} /Absurd(), #List(#NatType, []), /x, (y: #NatType, acc: #{node = InductType} /Absurd()) => acc)";
    let verdicts = text_refusals(&fill!(A_PROOF_THAT_IS_A_MEMBER, body));

    assert!(
        bad_does_not_descend(&verdicts),
        "the certifier accepted a closed inhabitant of an empty proposition: {verdicts:?}",
    );
}

/// A projection past a tuple's components is refused, not aborted on.
///
/// This is the shape the README names outright, and the count it is refused by at the boundary is `Counted::Components`.
#[test]
fn a_projection_past_a_tuples_components_is_refused() {
    let verdicts = text_refusals("def /bad: #NatType = (0, 1).7;");

    assert!(
        refuses(
            &verdicts,
            Some("bad"),
            miscounted(Counted::Components, 8, 2)
        ),
        "the walk must refuse a projection past the components of what it projects from: {verdicts:?}",
    );
}

/// A member whose declared type is a sort cannot both keep its folded spelling under forcing and descend.
#[test]
fn a_member_whose_projection_survives_forcing_does_not_descend() {
    assert!(does_not_end(
        r#"
#{rec = /x, inhabitant = () => (y: (t: #{level = 1} Type) -> #{level = 1} Type) => {}}
def /x: (y: (t: #{level = 1} Type) -> #{level = 1} Type) -> #{level = 1} Type = (y: (t: #{level = 1} Type) -> #{level = 1} Type) => y(/x(y));
def /held: (y: (t: #{level = 1} Type) -> #{level = 1} Type) -> #{level = 1} Type =
(y: (t: #{level = 1} Type) -> #{level = 1} Type) =>
    /x(y);
"#,
        "x"
    ));
}

/// A member named at its instance inside its own group is refused as undeclared, never read as the declaration the walk is about to define.
///
/// A group's members are locals while its bodies are checked, and an instance names a declaration ([`curios_core::Instance::name`]) — the two are the one name's two meanings here, and the group's binder captures only the first. So the second must reach no scheme: read as the declaration, the occurrence would be no call the recorder sees, the group would close with no edge, and `rec loop : Absurd = loop` spelled at its instance would certify a closed inhabitant of an empty proposition. `Error::Undeclared` is the refusal that keeps that shut, and it is what makes the spelling unavailable rather than merely unused.
///
/// The control is the same group with its member spelled by the local the group binds, refused for the value it states none of.
#[test]
fn a_member_named_at_its_instance_inside_its_group_is_undeclared() {
    let grouped = |body: &str| {
        text_refusals(&fill!(
            r#"
induct /Absurd: pub Prop
end

#{rec = /loop}
def /loop: #{node = InductType} /Absurd() =
    ${body};

/loop
: #{node = InductType} /Absurd()
"#,
            body
        ))
    };

    let verdicts = grouped("#{node = Instance} /loop");
    assert!(
        refuses(&verdicts, Some("loop"), |error| *error
            == Error::Undeclared(global("loop"))),
        "a member named at its instance inside its own group was read as something: {verdicts:?}",
    );

    let control = grouped("/loop");
    assert!(
        refuses(&control, Some("loop"), |error| matches!(
            error,
            Error::NoValue { .. }
        )),
        "the control stopped refusing: a group of one at an empty proposition must show a value: {control:?}",
    );
}

/// `loop : (Nat) -> Absurd`, whose body is `${body}`, beside `other`, which hands its argument to `loop`, closing at `loop(0)`.
const A_PROOF_CALLING_ITSELF: &str = r#"
induct /Absurd: pub Prop
end

#{rec = /loop}
def /loop: (n: #NatType) -> #{node = InductType} /Absurd() =
    (n: #NatType) => ${body};
#{rec = /loop}
def /other: (n: #NatType) -> #{node = InductType} /Absurd() =
    (n: #NatType) => /loop(n);

/loop(0)
: #{node = InductType} /Absurd()
"#;

/// Wherever a body names a member of its own recursion as a declaration, the recursion is refused for the name before any of it is typed: applied, through a sibling, under a `let`, at no argument, and in an arm no reduction takes. The members stand under those names while the bodies are typed, so read as declared one would be a call of the recursion that no grading sees, and a proof made of nothing but itself.
#[test]
fn a_recursion_naming_itself_as_a_declaration_is_refused_wherever_it_does() {
    for (body, named) in [
        ("(#{node = Instance} /loop)(n)", "loop"),
        ("(#{node = Instance} /other)(n)", "other"),
        (
            "let g: (m: #NatType) -> #{node = InductType} /Absurd() = #{node = Instance} /loop; g(n)",
            "loop",
        ),
        (
            "#{goal = #{node = InductType} /Absurd()} match 0 | 0 => (#{node = Instance} /loop)(n) | k + 1 => /loop(k) end",
            "loop",
        ),
        (
            "#{goal = #{node = InductType} /Absurd()} match n | 0 => /loop(n) | k + 1 => (#{node = Instance} /other)(k) end",
            "other",
        ),
    ] {
        let verdicts = text_refusals(&fill!(A_PROOF_CALLING_ITSELF, body));

        assert!(
            refuses(&verdicts, Some("loop"), |error| *error
                == Error::Undeclared(global(named))),
            "{body}: {verdicts:?}"
        );
    }

    // The control names the member as its group binds it, and is refused for the descent it does not make.
    let control = text_refusals(&fill!(A_PROOF_CALLING_ITSELF, body = "/loop(n)"));
    assert!(
        refuses(&control, Some("loop"), |error| matches!(
            error,
            Error::NoValue { .. }
        )),
        "{control:?}"
    );
}

/// An indirection does not launder a recursive occurrence past the call recorder: `rec f : Absurd = let g : Absurd = f; g` and `rec f : Absurd = ((g : Absurd) => g)(f)` are refused as `rec f : Absurd = f` is.
///
/// A group's calls are the ones the certifier types, and [`Calls::record_call`](crate::Certifier) takes a head that *is* a member local. Neither spelling applies one: a `let` is bound and not substituted ([`under_bindings`](crate::infer)), so the tail's head is the alias, and a lambda applied on the spot is typed with its binder standing for the argument, so the body's head is that binder. A group whose calls were all spelled this way would close with no edge at all, and a group with no edges descends — which would certify `rec f : Absurd = f` under another spelling.
///
/// What catches both is the bare occurrence the indirection has to pass through — the `let`'s value, checked where the `let` binds it, and the redex's argument, checked against its domain. `infer`'s `Var` rule records a member named anywhere but at an application's head as a call with no arguments, which grades as unknown throughout, so the verdict is the same as the direct spelling's.
#[test]
fn an_indirection_does_not_launder_a_member_past_the_call_recorder() {
    for (label, text) in [
        (
            "a `let`'s value",
            r#"
induct /Absurd: pub Prop
end

#{rec = /x}
def /x: #{node = InductType} /Absurd() =
    let g: #{node = InductType} /Absurd() = /x;
    g;
def /bad: #{node = InductType} /Absurd() =
    /x;

/bad
: #{node = InductType} /Absurd()
"#,
        ),
        (
            "a redex's argument",
            r#"
induct /Absurd: pub Prop
end

#{rec = /x}
def /x: #{node = InductType} /Absurd() = ((g: #{node = InductType} /Absurd()) => g)(/x);
def /bad: #{node = InductType} /Absurd() =
    /x;

/bad
: #{node = InductType} /Absurd()
"#,
        ),
    ] {
        let verdicts = text_refusals(text);

        assert!(
            bad_does_not_descend(&verdicts),
            "{label}: a member reached through an indirection closed its group with no call, and the certifier accepted a closed inhabitant of an empty proposition: {verdicts:?}",
        );
    }
}

/// A member named only in its own goal: `g`'s arms answer `qed` and call nothing, while the goal `Const(g(n))` names `g` at the scrutinee, a type the elimination is typed at.
const A_MEMBER_NAMED_IN_ITS_OWN_GOAL: &str = r#"
def /Const : (
    p:
        #{node = InductType}
        /std/Bool/True()
) -> Prop =
    (
        p:
            #{node = InductType}
            /std/Bool/True()
    ) =>
        #{node = InductType}
        /std/Bool/True();
#{rec = /g, inhabitant = () => (n: #NatType) => #{node = Variant} /std/Bool/True/qed()}
def /g : (n: #NatType) ->
    #{node = InductType}
    /std/Bool/True() =
    (n: #NatType) =>
        #{goal = /Const(/g(n))} match n
        | 0 =>
            #{node = Variant}
            /std/Bool/True/qed()
        | _ + 1 =>
            #{node = Variant}
            /std/Bool/True/qed()
        end;
"#;

// A type is typed as written, so the goal's `g(n)` is an application the walk types and records, at an argument nothing is below: a group whose calls were looked for in its arms alone would read none here and descend. `curios`'s `tests::rules::totality_descent` puts the program to the elaborator under this name.
#[test]
fn a_member_named_only_in_its_own_goal_is_a_call_of_it() {
    assert!(does_not_end(
        &fill!(
            "${PROPOSITIONS}\n${A_MEMBER_NAMED_IN_ITS_OWN_GOAL}",
            PROPOSITIONS,
            A_MEMBER_NAMED_IN_ITS_OWN_GOAL
        ),
        "g"
    ));
}

/// A lambda applied on the spot to the caller's own argument, whose binder an arm then splits, and whose call hands that binder back: `again(x)` is `again(n)` wherever its arm is taken.
const A_CALL_HANDING_BACK_A_LAMBDAS_BINDER: &str = r#"
#{rec = /again, inhabitant = () => (n: #NatType) => #{node = Variant} /std/Bool/True/qed()}
def /again : (n: #NatType) ->
    #{node = InductType}
    /std/Bool/True() =
    (n: #NatType) =>
        ((x: #NatType) =>
            #{
                goal = 
                    #{node = InductType}
                    /std/Bool/True()}
            match x
            | 0 =>
                #{node = Variant}
                /std/Bool/True/qed()
            | k + 1 =>
                /again(x)
            end)(n);
"#;

// The binder stands for `n` and the arm's case for the binder, so whichever of the two facts the size order holds, the call's argument is the parameter it stands at and nothing below it. `curios`'s `tests::rules::totality_descent` puts the program to the elaborator under this name.
#[test]
fn a_call_handing_back_a_lambdas_binder_does_not_descend() {
    assert!(does_not_end(
        &fill!(
            "${PROPOSITIONS}\n${A_CALL_HANDING_BACK_A_LAMBDAS_BINDER}",
            PROPOSITIONS,
            A_CALL_HANDING_BACK_A_LAMBDAS_BINDER
        ),
        "again"
    ));
}

/// `loop(0)` typed in a sibling's signature, where no body of the group is under check, and again as `loop`'s own body, where it is the one call `loop` makes, at a proposition. `W` holds the call at a parameter of `False`, so `witness`'s written domain and its folded one are one by irrelevance and nothing unfolds `loop`.
const A_CALL_TYPED_FIRST_IN_A_SIBLINGS_SIGNATURE: &str = r#"
induct /W(
    p:
        #{node = InductType}
        /std/Bool/False()
): Type
| mk()
end
#{rec = /loop}
def /loop : (n: #NatType) ->
    #{node = InductType}
    /std/Bool/False() =
    (n: #NatType) =>
        /loop(0);
#{rec = /loop}
def /witness : (
    x:
        #{node = InductType}
        /W(/loop(0))
) -> #NatType =
    (
        x:
            #{node = InductType}
            /W(/loop(0))
    ) =>
        0;
/loop(5)
"#;

// The signature's typing of `loop(0)` is remembered, the group having no body under check there, and is never the answer in `loop`'s body, where a term naming a member is typed at every occurrence: the call is recorded and `loop` does not descend.
#[test]
fn a_call_typed_first_in_a_siblings_signature_is_recorded_in_the_body() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_CALL_TYPED_FIRST_IN_A_SIBLINGS_SIGNATURE}",
        PROPOSITIONS,
        A_CALL_TYPED_FIRST_IN_A_SIBLINGS_SIGNATURE
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("loop"))
                && matches!(verdict.error, Error::NoValue { .. })),
        "{verdicts:?}"
    );
}

/// A call below its parameter only to a judgment's reduction: `match (match e | refl(z) => true end) | false => n | true => k end`, over a proof of `Same(f(p), f(q))`, is `k` where the certifier's conversion holds `f(p)` and `f(q)` one call, `{}` having one inhabitant, and stuck to plain reduction, which asks nothing. The annotation on `a` puts the argument to a judgment's reduction in the arm before the call is graded.
const A_CALL_BELOW_ITS_PARAMETER_ONLY_TO_A_JUDGMENT: &str = r#"
induct /Same: (x: #NatType, y: #NatType) -> pub Prop
| refl(z: #NatType): (z, z)
end
#{rec = /loop, inhabitant = () => (f: (z: {}) -> #NatType, p: {}, q: {}, e: #{node = InductType} /Same()(f(p), f(q)), n: #NatType) => {}}
def /loop: (f: (z: {}) -> #NatType, p: {}, q: {}, e: #{node = InductType} /Same()(f(p), f(q)), n: #NatType) -> Type =
    (f: (z: {}) -> #NatType, p: {}, q: {}, e: #{node = InductType} /Same()(f(p), f(q)), n: #NatType) =>
        #{goal = Type}
        match n
        | 0 =>
            #NatType
        | k + 1 =>
            let a: #{node = InductType} /Same()(${argument}, k) = #{node = Variant} /Same/refl(k);
            /loop(f, p, q, e, ${argument})
        end;
"#;

/// The argument of the call.
const BELOW_ONLY_TO_A_JUDGMENT: &str = "#{goal = #NatType} match (#{goal = #BoolType, cases = {family = /Same, stated = #{node = InductType} /Same()(f(p), f(q))}} match e | refl(z) => true end) | false => n | true => k end";

// A call is graded by plain reduction, whose local-bearing reducts are filed apart from a judgment's: the reduct the annotation's comparison took is no answer to the grading, the call is of no known size, and the member does not descend.
#[test]
fn a_call_below_its_parameter_only_to_a_judgment_does_not_descend() {
    assert!(does_not_end(
        &fill!(
            A_CALL_BELOW_ITS_PARAMETER_ONLY_TO_A_JUDGMENT,
            argument = BELOW_ONLY_TO_A_JUDGMENT
        ),
        "loop"
    ));
}

/// `Flip(b)` is `True` at `false` and `False` at `true`, and `claimed`, beside it in a group a definition's body holds, states `Flip(false)` in its own body; `control` states the same proof as `stated`'s type, which its body is checked at.
const A_SIBLING_READ_IN_A_BODY: &str = r#"
#{rec = /Flip}
def /Flip: (b: #BoolType) -> Prop =
    (b: #BoolType) =>
        #{goal = Prop}
        match b
        | false =>
            #{node = InductType}
            /std/Bool/True()
        | true =>
            #{node = InductType}
            /std/Bool/False()
        end;
#{rec = /Flip}
def /claimed: /std/Bool/Holds(true) =
    let p: /Flip(false) =
        #{node = Variant}
        /std/Bool/True/qed();
    #{node = Variant}
    /std/Bool/True/qed();
def /outer : /std/Bool/Holds(true) =
    /claimed;
#{rec = /Flop}
def /Flop: (b: #BoolType) -> Prop =
    (b: #BoolType) =>
        #{goal = Prop}
        match b
        | false =>
            #{node = InductType}
            /std/Bool/True()
        | true =>
            #{node = InductType}
            /std/Bool/False()
        end;
#{rec = /Flop}
def /stated: /Flop(false) =
    #{node = Variant}
    /std/Bool/True/qed();
def /control : /std/Bool/Holds(true) =
    #{node = Variant}
    /std/Bool/True/qed();
/std/Bool/False
"#;

// A member of a group that descends is read by value in the group's bodies: `Flip` calls nothing, so the group descends, and `claimed` states `Flip(false)` in its own body, which is `True` there as it is where `stated`'s body is checked, and both stand.
#[test]
fn a_member_shown_to_end_is_read_by_value_in_its_groups_bodies() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_SIBLING_READ_IN_A_BODY}",
        PROPOSITIONS,
        A_SIBLING_READ_IN_A_BODY
    ));

    assert!(
        verdicts.iter().all(|verdict| verdict.name.is_none()),
        "{verdicts:?}"
    );
}

/// `f`'s body restates its binder at `T(0)` from its signature, as the elaborator writes a lambda checked at one, and its signature reads `T(0)` folded: read as standing for nothing in the body, `T` left `T(0)` stuck there, where the signature's reduces to `Nat`.
const A_LAMBDA_TYPED_AT_A_SIBLING: &str = r#"
#{rec = /T}
def /T: (m: #NatType) -> Type =
    (m: #NatType) =>
        #{goal = Type}
        match m
        | 0 =>
            #NatType
        | k + 1 =>
            /T(k)
        end;
#{rec = /T}
def /f: (x: /T(0)) -> /T(0) = (x: /T(0)) => x;
def /outer : (n: #NatType) -> #NatType =
    (n: #NatType) =>
        /f(n);
/std/Bool/False
"#;

// A body is checked at its signature as the group's bodies read it, so a binder it restates at a sibling is the type its signature reads.
#[test]
fn a_lambda_typed_at_a_sibling_stands() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_LAMBDA_TYPED_AT_A_SIBLING}",
        PROPOSITIONS,
        A_LAMBDA_TYPED_AT_A_SIBLING
    ));

    assert!(
        verdicts.iter().all(|verdict| verdict.name.is_none()),
        "{verdicts:?}"
    );
}

/// `c`'s body states `Holds(b)`, and `b` calls nothing, so the recursion ends.
const A_VALUE_READING_A_SIBLING: &str = r#"
#{rec = /b}
def /b: #BoolType = true;
#{rec = /b}
def /c: #BoolType =
    let p: /std/Bool/Holds(/b) =
        #{node = Variant}
        /std/Bool/True/qed();
    false;
def /read : #BoolType =
    /c;
/std/Bool/False
"#;

// A group that descends reads a member by value where it states one: `b` calls nothing, so `Holds(b)` is the `True` `qed` inhabits.
#[test]
fn a_member_of_a_group_that_descends_is_read_by_value() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_VALUE_READING_A_SIBLING}",
        PROPOSITIONS,
        A_VALUE_READING_A_SIBLING
    ));

    assert!(
        verdicts.iter().all(|verdict| verdict.name.is_none()),
        "{verdicts:?}"
    );
}

/// `b(n)` calls itself at `n`, nothing below it, and `c`'s body states `Holds(b(0))`, which `b(0)`, `true`, would make `True`.
const A_MEMBER_WITHHELD: &str = r#"
#{rec = /b, inhabitant = () => (n: #NatType) => false}
def /b: (n: #NatType) -> #BoolType =
    (n: #NatType) =>
        #{goal = #BoolType}
        match n
        | 0 =>
            true
        | k + 1 =>
            /b(n)
        end;
#{rec = /b, inhabitant = () => false}
def /c: #BoolType =
    let p: /std/Bool/Holds(/b(0)) =
        #{node = Variant}
        /std/Bool/True/qed();
    false;
def /withheld : #BoolType =
    /c;
/std/Bool/False
"#;

// A member of a group that does not descend stands for nothing in the group's bodies: an equation of a member not shown to end is no fact, so `Holds(b(0))` is no `True` for `qed` to inhabit, though `b(0)` is `true`. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
#[test]
fn a_recursion_that_does_not_descend_stands_for_nothing_in_what_reads_it() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_MEMBER_WITHHELD}",
        PROPOSITIONS,
        A_MEMBER_WITHHELD
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("b"))
                && matches!(verdict.error, Error::Mismatch { .. })),
        "{verdicts:?}"
    );
}

/// `g` calls `h`, which calls itself at `k`, and `f`, outside the recursion, matches on `g(n)`.
const A_CALL_OF_A_MEMBER_WITHHELD: &str = r#"
#{rec = /g, inhabitant = () => (k: #NatType) => 0}
def /g: (k: #NatType) -> #NatType = (k: #NatType) => /h(k);
#{rec = /g, inhabitant = () => (k: #NatType) => 0}
def /h: (k: #NatType) -> #NatType = (k: #NatType) => /h(k);
def /f: (n: #NatType) -> #NatType =
    (n: #NatType) =>
        #{goal = #NatType} match /g(n) | 0 => 0 | _ + 1 => 1 end;
/std/Bool/True/qed()
"#;

// A call of a member that descends and calls one that does not is a neutral where it is read: the members of a recursion end together or not at all, so `g` stands for nothing beside `h`. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
#[test]
fn a_call_of_a_recursion_withheld_is_no_redex_where_it_is_read() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_CALL_OF_A_MEMBER_WITHHELD}",
        PROPOSITIONS,
        A_CALL_OF_A_MEMBER_WITHHELD
    ));

    // The closing term proves `True` and not `False`, so it is all that is refused.
    assert!(
        verdicts.iter().all(|verdict| verdict.name.is_none()),
        "{verdicts:?}"
    );
}

/// `b` is a list of itself, and `c` a value of `b`.
const A_GROUP_LISTING_ITSELF: &str = r#"
#{rec = /b, inhabitant = () => {}}
def /b: Type = #ListType(/b);
#{rec = /b}
def /c: /b = #List(/b, []);
#{rec = /b, inhabitant = () => 0}
def /n: #NatType = 0;
def /listing : #NatType =
    /n;
"#;

// A group that does not descend unfolds to nothing, so `b` is a type nothing is known of, and `c`, which can state no value of it, states none, rather than a list the budget is spent unfolding. The elaborator refuses the program before the certifier reads it, as `curios`'s `tests::rules::group` holds.
#[test]
fn a_value_of_a_type_listing_itself_is_refused_for_having_none() {
    let verdicts = text_refusals(&fill!(
        "${PROPOSITIONS}\n${GROUP}",
        PROPOSITIONS,
        GROUP = A_GROUP_LISTING_ITSELF
    ));

    assert!(
        refuses(&verdicts, Some("b"), |error| matches!(
            error,
            Error::NoValue { member, .. } if *member == global("c")
        )),
        "{verdicts:?}"
    );
}

/// `g` and `h` each state `h(0)` in a match's goal, a call at an argument nothing is below, so `h`'s own keeps the group from descending.
const A_CALL_TWO_GOALS_STATE: &str = r#"
def /Const : (
    p:
        #{node = InductType}
        /std/Bool/True()
) -> Prop =
    (
        p:
            #{node = InductType}
            /std/Bool/True()
    ) =>
        #{node = InductType}
        /std/Bool/True();
#{rec = /g, inhabitant = () => (n: #NatType) => #{node = Variant} /std/Bool/True/qed()}
def /g : (n: #NatType) ->
    #{node = InductType}
    /std/Bool/True() =
    (n: #NatType) =>
        #{goal = /Const(/h(0))} match n
        | 0 =>
            #{node = Variant}
            /std/Bool/True/qed()
        | _ + 1 =>
            #{node = Variant}
            /std/Bool/True/qed()
        end;
#{rec = /g, inhabitant = () => (n: #NatType) => #{node = Variant} /std/Bool/True/qed()}
def /h : (n: #NatType) ->
    #{node = InductType}
    /std/Bool/True() =
    (n: #NatType) =>
        #{goal = /Const(/h(0))} match n
        | 0 =>
            #{node = Variant}
            /std/Bool/True/qed()
        | _ + 1 =>
            #{node = Variant}
            /std/Bool/True/qed()
        end;
"#;

// A group whose members are read by value in its bodies still spells every term it types with its members' locals, so a call two bodies state is typed, and recorded, in each: no remembered typing answers for a term naming a member. `h`'s own call keeps the group from descending.
#[test]
fn a_call_two_goals_state_is_recorded_in_each_body() {
    assert!(does_not_end(
        &fill!(
            "${PROPOSITIONS}\n${A_CALL_TWO_GOALS_STATE}",
            PROPOSITIONS,
            A_CALL_TWO_GOALS_STATE
        ),
        "g"
    ));
}

/// `S` is indexed by a proof of `W`, and its one payload is its index, so a match on an `S` proof fires with the proof unreduced and reads `v` off the index, and the size order grades `v` below `s` though it is `i` and no part of `s`. `h`'s `base` arm hands `g` the base again with a proof built of it, so `h(base)` is `h(base)` for ever.
const A_PAYLOAD_A_CAST_READS_OFF_A_PROOFS_INDEX: &str = r#"
induct /W: pub Prop
| base()
end
induct /S: (
    w:
        #{node = InductType}
        /W()
) -> pub Prop
| mk(
    v:
        #{node = InductType}
        /W()
): (v)
end
#{rec = /g, proof = true}
def /g : (
    i:
        #{node = InductType}
        /W(),
    s:
        #{node = InductType}
        /S()(i)
) ->
    #{node = InductType}
    /std/Bool/False() =
    (
        i:
            #{node = InductType}
            /W(),
        s:
            #{node = InductType}
            /S()(i)
    ) =>
        #{
            goal = 
                #{node = InductType}
                /std/Bool/False(), cases = {family = /S}}
        match s
        | mk(v) =>
            /h(v)
        end;
#{rec = /g}
def /h : (
    w:
        #{node = InductType}
        /W()
) ->
    #{node = InductType}
    /std/Bool/False() =
    (
        w:
            #{node = InductType}
            /W()
    ) =>
        #{
            goal = 
                #{node = InductType}
                /std/Bool/False(), cases = {family = /W}}
        match w
        | base() =>
            /g(w, /S/mk(w))
        end;
/h(/W/base())
"#;

// Reading the cast's payload below the proof is sound — a proof of `S(i)` ranks above `i` at its least derivation, `mk` over a derivation of `i`'s proposition — so what refuses the loop is the other half: nothing in the size order reads `S/mk(w)` at or below `w`, so the base arm's call starts no thread back to `s` and the group does not descend. `curios`'s `tests::rules::totality` puts the program to both checkers under this name.
#[test]
fn a_payload_a_cast_reads_off_a_proofs_index_is_no_descent() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_PAYLOAD_A_CAST_READS_OFF_A_PROOFS_INDEX}",
        PROPOSITIONS,
        A_PAYLOAD_A_CAST_READS_OFF_A_PROOFS_INDEX
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("g"))
                && matches!(verdict.error, Error::NoValue { .. })),
        "{verdicts:?}"
    );
}

/// `S` is wholly pinned, so a match on a proof of it into `Type` fires with the proof unreduced and reads `m` off the index: `m` is `n`, graded below `p`, and the call hands `X` back a proof at the same index, which a type reaching `X` would unfold for ever.
const A_TYPE_RECURSING_THROUGH_A_CAST_ON_THE_INDEX_IT_READS: &str = r#"
induct /S: (#NatType) -> pub Prop
| mk(n: #NatType): (n)
end
#{rec = /X, inhabitant = () => (n: #NatType, p: #{node = InductType} /S()(n)) => {}}
def /X : (
    n: #NatType,
    p:
        #{node = InductType}
        /S()(n)
) -> Type =
    (
        n: #NatType,
        p:
            #{node = InductType}
            /S()(n)
    ) =>
        #{goal = Type, cases = {family = /S, stated = #{node = InductType} /S()(n)}}
        match p
        | mk(m) =>
            /X(m, /S/mk(m))
        end;
"#;

// The one way a proof reaches a type is the cast, and a recursion graded below the proof it casts along does not descend by it: `m` is below `p`, `S/mk(m)` is nothing below `p`, and `m` stands for `n` only by the arm's index solution, which refines for typing alone. `curios`'s `tests::rules::totality` puts the program to the elaborator under this name.
#[test]
fn a_type_recursing_through_a_cast_on_the_index_it_reads_does_not_descend() {
    assert!(does_not_end(
        &fill!(
            "${PROPOSITIONS}\n${A_TYPE_RECURSING_THROUGH_A_CAST_ON_THE_INDEX_IT_READS}",
            PROPOSITIONS,
            A_TYPE_RECURSING_THROUGH_A_CAST_ON_THE_INDEX_IT_READS
        ),
        "X"
    ));
}

/// `f` splits `x`, a lambda's binder applied on the spot to `w2`, inside the arm that refined `w2` to `up(u)`: the split refines `w2` again through what `x` stands for, and its `base` case is the dead `base` of a value known to be `up(u)`. `${dead}` is that case's body and `${live}` the `up(j)` case's.
const A_GROUP_SPLITTING_AN_APPLIED_LAMBDAS_BINDER: &str = r#"
induct /W: pub Prop
| base()
| up(w: #{node = InductType} /W())
end

#{rec = /f, inhabitant = () => (w: #{node = InductType} /W(), b: /std/Bool/Holds(false)) => #{goal = /std/Bool/False, cases = {family = /std/Bool/False}} match b end}
def /f: (w: #{node = InductType} /W(), b: /std/Bool/Holds(false)) -> /std/Bool/False =
    (w2: #{node = InductType} /W(), b2: /std/Bool/Holds(false)) =>
        ((x: #{node = InductType} /W()) =>
            #{goal = /std/Bool/False, cases = {family = /W}} match w2
            | base() => #{goal = /std/Bool/False, cases = {family = /std/Bool/False}} match b2 end
            | up(u) =>
                #{goal = /std/Bool/False, cases = {family = /W}} match x
                | base() => ${dead}
                | up(j) => ${live}
                end
            end)(w2);
"#;

// A dead case of an applied lambda's binder is no descent: what the split makes of `w2` there is a shape of the value the outer arm already knew, so the repeating `/f(w2, b2)` is graded at `w2` itself. The control hands the live case's payload on, `/f(j, b2)`, and its group descends.
#[test]
fn a_dead_case_of_an_applied_lambdas_binder_is_no_descent() {
    let loops = |dead: &str, live: &str| {
        does_not_end(
            &fill!(
                "${PROPOSITIONS}\n${GROUP}",
                PROPOSITIONS,
                GROUP = fill!(A_GROUP_SPLITTING_AN_APPLIED_LAMBDAS_BINDER, dead, live)
            ),
            "f",
        )
    };
    let refuted = "#{goal = /std/Bool/False, cases = {family = /std/Bool/False}} match b2 end";

    assert!(loops("/f(w2, b2)", refuted));
    assert!(!loops(refuted, "/f(j, b2)"));
}

/// `q` calls itself at `n` through `g`, which hands back the `n` it was handed and counts its own `m` down.
const A_CALL_THROUGH_A_SIBLING: &str = r#"
#{rec = /q}
def /q: (n: #NatType) -> /std/Bool/False =
    (n: #NatType) => /g(n, 0);
#{rec = /q}
def /g: (n: #NatType, m: #NatType) -> /std/Bool/False =
    (n: #NatType, m: #NatType) =>
        #{goal = /std/Bool/False} match m | 0 => /q(n) | k + 1 => /g(n, k) end;
def /through_inner : /std/Bool/False = /q(0);
/std/Bool/False
"#;

// A loop through two members does not descend because one of them does on its own: round it `q` is called at the `n` it was given, whatever `g` counts down.
#[test]
fn a_call_round_a_sibling_that_counts_down_does_not_descend() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_CALL_THROUGH_A_SIBLING}",
        PROPOSITIONS,
        A_CALL_THROUGH_A_SIBLING
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("q"))
                && matches!(verdict.error, Error::NoValue { .. })),
        "{verdicts:?}"
    );
}

/// `A` and `B` each name the other with nothing below, though neither calls itself; `omega` reads `A` by value and applies a proof to itself.
const A_KNOT_ACROSS_MEMBERS: &str = r#"
#{rec = /A, inhabitant = () => #{node = InductType} /std/Bool/True()}
def /A: Prop = (x: /B) -> /std/Bool/False;
#{rec = /A, inhabitant = () => #{node = InductType} /std/Bool/True()}
def /B: Prop = /A;
def /omega: (a: /A) -> /std/Bool/False = (a: /A) => a(a);
def /knot : /std/Bool/False =
    /omega(/omega);
/std/Bool/False
"#;

// A group is graded whole, so a cycle no member closes alone is one it does not descend on. Each member states a value of `Prop`, so the group is accepted and unfolds nowhere: a proof of `A` is no function, and `omega`, which stands outside it, has nothing to apply.
#[test]
fn a_knot_across_members_is_refused_where_it_is_applied() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${KNOT}",
        PROPOSITIONS,
        KNOT = A_KNOT_ACROSS_MEMBERS
    ));

    assert!(
        refuses(&verdicts, Some("omega"), |error| matches!(
            error,
            Error::NotAFunction(_)
        )) && !refuses(&verdicts, Some("A"), |_| true),
        "{verdicts:?}"
    );
}

/// A call of a member of a group that descends is read as the scope stands where it is made: `m` hands `g` its `c`, and in the `true` arm of its match on `c`, `g(c, 3)` is `7`, so the arm's `Holds(g(c, 3) == 7)` holds by reduction, as the elaborator reads it.
#[test]
fn a_member_read_in_an_arm_reads_what_the_arm_bound() {
    let module = r#"
#{rec = /g}
def /g: (c: #BoolType, i: #NatType) -> #NatType = (c: #BoolType, i2: #NatType) => #{goal = #NatType} match c | false => i2 | true => 7 end;
#{rec = /g}
def /m: (c: #BoolType, u: {}) -> #NatType =
    (c: #BoolType, u2: {}) =>
        #{goal = #NatType}
        match c
        | false => 1
        | true =>
            let w: /std/Bool/Holds(#NatEql(/g(c, 3), 7)) = #{node = Variant} /std/Bool/True/qed();
            0
        end;
def /f: (c: #BoolType) -> #NatType =
    (c: #BoolType) =>
        /m(c, ());
"#;
    let verdicts = text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module));

    assert_eq!(
        verdicts,
        Vec::new(),
        "a member's call read under an arm's case"
    );
}

/// A member named inside its own group's body under an instance decorator is the member, and its call an edge of the group: `/spin` calls itself at `n` through `#{universes = …} /spin`, which does not descend. Resolved to the global its export is, the call would be no application of a member, the group would hold no edge, and a proof of `/std/Bool/False` that recurs for ever would certify.
#[test]
fn a_member_named_under_an_instance_decorator_in_its_own_body_is_a_call_of_the_member() {
    let module = r#"
#{rec = /spin}
def /spin: (n: #NatType) -> #{node = InductType} /std/Bool/False() =
    (n: #NatType) => (#{universes = {levels = [], qualities = []}} /spin)(n);
"#;
    let verdicts = text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module));
    assert!(
        refuses(&verdicts, Some("spin"), |error| matches!(
            error,
            Error::NoValue { .. }
        )),
        "a member named under an instance decorator in its own body contributed no edge: {verdicts:?}",
    );
}

/// `f : BoxP = f`, a recursion that does not end, whose type is a record holding a proof of `True`, and `/read` the proof read off it.
const A_PROOF_READ_OFF_A_GROUP_AT_A_RECORD: &str = r#"
struct /BoxP: pub Type {
    p: #{node = InductType} /std/Bool/True(),
}

#{rec = /f, inhabitant = () => /BoxP { #{node = Variant} /std/Bool/True/qed() }}
def /f: #{node = StructType} /BoxP() = /f;
def /read : #{node = InductType} /std/Bool/True() =
    #{field = Struct(/BoxP, 0)}
    (/f).0;
"#;

// A recursion at a type yielding no sort, here a record holding a proof, is asked for a value of its type alone, and the record has one, so the proof read off its member is one, whatever the member would answer.
#[test]
fn a_proof_may_be_read_off_a_recursion_at_a_record_holding_one() {
    assert!(does_not_end(
        &fill!(
            "${PROPOSITIONS}\n${A_PROOF_READ_OFF_A_GROUP_AT_A_RECORD}",
            PROPOSITIONS,
            A_PROOF_READ_OFF_A_GROUP_AT_A_RECORD
        ),
        "f"
    ));
}

/// `/f(n)` answers a type through a call of a recursion of two members, and `/same` binds a value at `/f(n)` under `n`, where the call re-sticks.
const A_BINDER_TYPED_BY_A_BLOCK: &str = r#"
#{rec = /a, universe_context = {parameter_count = 2, constraints = [v + 1 <= u]}}
def /a: (k: #NatType) -> #{level = u} Type =
    (k2: #NatType) =>
        #{goal = #{level = u} Type}
        match k2 | 0 => #NatType | s + 1 => (#{universes = {levels = [u, v]}} /b)(s) end;
#{rec = /a, universe_context = {parameter_count = 2, constraints = [v + 1 <= u]}}
def /b: (k3: #NatType) -> #{level = u} Type =
    (k4: #NatType) =>
        #{goal = #{level = u} Type}
        match k4 | 0 => #{level = v} Type | s2 + 1 => (#{universes = {levels = [u, v]}} /a)(s2) end;
#{universe_context = {parameter_count = 2, constraints = [v + 1 <= u]}}
def /f: (n: #NatType) -> #{level = u} Type =
    (n: #NatType) =>
        (#{universes = {levels = [u, v]}} /a)(n);
def /same : (n: #NatType, x: (#{universes = {levels = [2, 0]}} /f)(n)) -> (#{universes = {levels = [2, 0]}} /f)(n) =
    (n: #NatType, x: (#{universes = {levels = [2, 0]}} /f)(n)) =>
        x;
/std/Bool/True/qed()
"#;

// A definition that answers a call that sticks forces to that call, and is classified as it is: the call is neutral, and its sort is read off the member's type, so `/same`, whose binder is typed by one, stands. Read by no rule, it was refused as a type whose sort cannot be determined.
#[test]
fn a_binder_typed_by_a_group_applied_in_its_tail_is_classified() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_BINDER_TYPED_BY_A_BLOCK}",
        PROPOSITIONS,
        A_BINDER_TYPED_BY_A_BLOCK
    ));

    // The closing term proves `True` and not `False`, so it is all that is refused.
    assert!(
        verdicts.iter().all(|verdict| verdict.name.is_none()),
        "{verdicts:?}"
    );
}

/// `f` matches on its own call, `w` builds a record from a field of a call of itself at a field of another, and `h` matches on a redex that answers a call of `j`, which only calls itself.
const READINGS_OF_AN_UNDECIDED_GROUP: &str = r#"
struct /R: pub Type { v: #NatType }

#{rec = /f, inhabitant = () => (n: #NatType) => 0}
def /f: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match /f(n) | 0 => 0 | k + 1 => 1 end;

#{rec = /w, inhabitant = () => (n: #NatType) => /R { 0 }}
def /w: (n: #NatType) -> #{node = StructType} /R() =
    (n: #NatType) =>
        /R { #{field = Struct(/R, 0)} /w(#{field = Struct(/R, 0)} /w(n).0).0 };

#{rec = /j, inhabitant = () => (i: #NatType) => 0}
def /j: (i: #NatType) -> #NatType = (i2: #NatType) => /j(i2);
#{rec = /h, inhabitant = () => (n: #NatType) => 0}
def /h: (n: #NatType) -> #NatType =
    (n: #NatType) =>
        #{goal = #NatType}
        match ((x: #NatType) =>
            /j(x))(n)
        | 0 => 0
        | k + 1 => /h(n)
        end;
"#;

/// Whether the walk of [`READINGS_OF_AN_UNDECIDED_GROUP`] grades `name` as no descent, and answers for its budget nowhere.
fn graded_as_no_descent(name: &str) -> bool {
    let module = READINGS_OF_AN_UNDECIDED_GROUP;

    does_not_end(module, name)
}

// The reading that grades a group leaves a call of it where it stands: `f`'s scrutinee is no size to read, where unfolding the call spent the budget. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
#[test]
fn a_call_of_the_group_graded_is_read_as_it_stands() {
    assert!(graded_as_no_descent("f"));
}

// A field of the group's own call is read as it stands too: `w(n).v` is no size, where unfolding `w(n)` to read it built a record holding another such call without end. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
#[test]
fn a_field_of_a_call_of_the_group_graded_is_read_as_it_stands() {
    assert!(graded_as_no_descent("w"));
}

// A call of a recursion that does not end is no size the grader reads: `h`'s scrutinee, a redex that answers `j(n)`, is not read, so `h(n)` grades unread, where reading it unfolded `j`. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
#[test]
fn a_recursion_withheld_is_no_size_the_grader_reads() {
    assert!(graded_as_no_descent("h"));
}

/// `redex` matches on the identity applied to its parameter and calls itself in the successor's arm by `CALL`.
const A_CALL_BELOW_WHAT_AN_EXPRESSION_SCRUTINEE_REDUCES_TO: &str = r#"
#{rec = /redex, inhabitant = () => (n: #NatType) => #{node = Variant} /std/Bool/True/qed()}
def /redex : (n: #NatType) ->
    #{node = InductType}
    /std/Bool/True() =
    (n: #NatType) =>
        #{
            goal =
                #{node = InductType}
                /std/Bool/True()}
        match ((x: #NatType) => x)(n)
        | 0 =>
            #{node = Variant}
            /std/Bool/True/qed()
        | k + 1 =>
            ${CALL}
        end;
"#;

// The scrutinee is read where the match stands, before the arm assumes its case, so it reduces to `n` and the predecessor the case opens is below the parameter: `redex` descends. Read under the case, it would be the case itself, and the predecessor below nothing the call was made at. The control hands the parameter itself back. `curios`'s `tests::rules::totality_descent` puts the program to the elaborator under this name.
#[test]
fn a_call_below_what_an_expression_scrutinee_reduces_to_descends() {
    let loops = |call: &str| {
        does_not_end(
            &fill!(
                "${PROPOSITIONS}\n${MODULE}",
                PROPOSITIONS,
                MODULE = fill!(
                    A_CALL_BELOW_WHAT_AN_EXPRESSION_SCRUTINEE_REDUCES_TO,
                    CALL = call
                )
            ),
            "redex",
        )
    };

    assert!(!loops("/redex(k)"));
    assert!(loops("/redex(n)"));
}

/// A group of `x = 5` and `bad = ${bad}`, then `t`, whose type reads `x`: `Nat` where `x` unfolds, and a match stuck on it where `x` stands with no value.
const A_GROUP_THEN_A_READER: &str = r#"
#{rec = /x}
def /x: #NatType = 5;
#{rec = /x}
def /bad: #NatType = ${bad};

def /t: #{goal = Type} match /x | 0 => #BoolType | pred + 1 => #NatType end = 7;
"#;

/// A group whose check refused reached no verdict, and the walk takes it as not shown to end, as it takes an item it refuses before it is judged: its members stand with no value, so `x` does not unfold where `t`'s type reads it, though its own body is `5`. The control is the same group well typed, where `t` is accepted.
#[test]
fn a_refused_groups_members_stand_with_no_value() {
    let refused = text_refusals(&fill!(A_GROUP_THEN_A_READER, bad = "true"));
    // The group by its first member, for the body that is no `Nat`, then `t`, and no name of the group's refused for standing already.
    assert_eq!(
        refused
            .iter()
            .map(|refusal| refusal.name)
            .collect::<Vec<_>>(),
        [Some(global("x")), Some(global("t"))],
        "{refused:?}"
    );

    let control = text_refusals(&fill!(A_GROUP_THEN_A_READER, bad = "6"));
    assert_eq!(control, Vec::new());
}

/// `/K`, which answers `${universe}` at `0`, and its sibling `/D: /K(0) = ${member}`, a type where that is a universe; and `/held`, at `/D`.
const A_TYPE_TYPED_AT_A_SIBLING: &str = r#"
#{rec = /K}
def /K: (n: #NatType) -> #{level = 1} Type =
    (n: #NatType) => #{goal = #{level = 1} Type} match n | 0 => ${universe} | pred + 1 => /K(pred) end;
#{rec = /K}
def /D: /K(0) = ${member};
def /held: /D = 3;
"#;

/// A member whose type is a sibling's call is a type where the call comes to a universe, and none where it comes to anything else: outside the group its type is that call, which weak-head form keeps folded, so the definition typed at it is held to what the call comes to.
#[test]
fn a_definition_typed_at_a_member_is_held_to_the_universe_its_siblings_call_comes_to() {
    let judged = |universe: &str, member: &str| {
        text_refusals(&fill!(A_TYPE_TYPED_AT_A_SIBLING, universe, member))
    };

    assert_eq!(judged("Type", "#NatType"), Vec::new());

    let verdicts = judged("#NatType", "0");
    assert!(
        refuses(&verdicts, Some("held"), |error| matches!(
            error,
            Error::NotASort(reduced) if *reduced == term("#NatType")
        )),
        "{verdicts:?}"
    );
}

/// `T` answers the `answer` it is handed, a type at `${sort}`, and names `val` on the way, which takes and answers a value at `T(n, answer)`: one recursion that does not end, where the type of one member is a call of the other. Each has a value among its own parameters.
const A_MEMBER_AT_A_SIBLINGS_CALL: &str = r#"
def /hold: (A: ${sort}, x: A, answer: ${sort}) -> ${sort} =
    (A: ${sort}, x: A, answer: ${sort}) => answer;
#{rec = /T, inhabitant = () => (n: #NatType, answer: ${sort}) => answer}
def /T: (n: #NatType, answer: ${sort}) -> ${sort} =
    (n: #NatType, answer: ${sort}) =>
        /hold(
            (m: #NatType, a: /T(m, answer)) -> /T(m, answer),
            (m: #NatType, a: /T(m, answer)) => /val(m, answer, a),
            answer);
#{rec = /T, inhabitant = () => (n: #NatType, answer: ${sort}, a: /T(n, answer)) => a}
def /val: (n: #NatType, answer: ${sort}, a: /T(n, answer)) -> /T(n, answer) =
    (n: #NatType, answer: ${sort}, a: /T(n, answer)) => /val(n, answer, a);
"#;

// Whether a member is a proof is asked of its type, which may be a call of a sibling, and of a recursion that does not end the sibling unfolds nowhere: the call is classified by the sibling's signature, a proof where `T` answers a `Prop` and none where it answers a `Type`, and the recursion is accepted at both.
#[test]
fn a_member_at_a_siblings_call_is_a_proof_as_the_siblings_signature_says() {
    for (sort, proof) in [("Type", false), ("Prop", true)] {
        let module = fill!(A_MEMBER_AT_A_SIBLINGS_CALL, sort);
        assert!(does_not_end(&module, "T"), "{sort}");
        assert!(does_not_end(&module, "val"), "{sort}");

        let certified = text_certified(&module);
        let proofs = certified
            .declarations()
            .items
            .iter()
            .flat_map(|item| item.definitions())
            .filter(|definition| definition.proof)
            .map(|definition| definition.name)
            .collect::<Vec<_>>();
        assert_eq!(proofs.contains(&global("val")), proof, "{sort}");
        assert!(!proofs.contains(&global("T")), "{sort}");
    }
}
