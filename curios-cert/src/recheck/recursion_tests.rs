//! A recursive member is certified only with its group.

use {super::test_support::*, crate::*, curios_common::fill};

/// `Absurd`, an empty proposition, and `bad : Absurd` the member selection of `rec x : Absurd = ${body}`, closing with `bad`.
const SELECTION: &str = r#"
induct /Absurd: pub Prop
end

let /bad: #{node = InductType} /Absurd() =
    #{node = Rec, descends = true}
    (let x: #{node = InductType} /Absurd() = ${body};
    x);

/bad
: #{node = InductType} /Absurd()
"#;

/// Whether `verdicts` refuse the group `name` holds, which a type is read off, for not descending: stating nothing, for owing the descent it does not state, and stating that it descends, for the statement.
fn refuses_undescending(verdicts: &[Refusal], name: &str, descends: bool) -> bool {
    refuses(verdicts, Some(name), |error| match descends {
        true => matches!(error, Error::StatesDescent { .. }),
        false => matches!(error, Error::NotDescending { .. }),
    })
}

/// Whether `verdicts` refuse `bad` as a proof not known to terminate, its group not descending.
fn bad_does_not_descend(verdicts: &[Refusal]) -> bool {
    refuses(verdicts, Some("bad"), |error| {
        matches!(error, Error::StatesDescent { .. })
    })
}

/// `rec f : Absurd = f` reached as a member selection, which must be refused by the same rule the block spelling is refused by.
///
/// A `rec` group is checked by [`infer`](crate::infer)'s `Rec` arm: every member's declared type is verified to be a type, every body is checked against it, and a group with a type-yielding member must descend, a proof-typed one being held to descend by proof totality's obligation, since erasure deletes such a member wholesale and a non-descending one proves anything. A selection is that same node with a tail that picks one member ([`Term::rec_proj`]), so it reaches that arm and is held to that rule.
///
/// A selection with a node of its own — carrying its own copy of the group, well-formed standing alone and so gated by no scope — would need an arm of its own, and one answering `group.member_type(index)` outright would check nothing. The second module below is the sharper case: its group never recurses at all, so no totality rule is in play, and what would go unchecked is simply whether the body inhabits the type the group claims for it. `Absurd` is a proposition with no constructors, so either module would be a closed inhabitant of one.
///
/// Proof totality seeds from the certifier's own typing, and one node for both spellings is one node for that walk to recognize as a recursion, where a second node would present its member scopes as a bound variable.
///
/// Reachable from no surface program — `curios-elab` builds a checked node — which is why this belongs here rather than in `curios/src/tests`, and why nothing in the corpus could have found it.
///
/// The control is the same construction at a *legal* group, and it is not decoration. General recursion at a relevant type is the language's design, and the group is self-referential, so a rule that certified the group at every selection *by opening its bodies over the group itself* would re-enter the check it is already inside and never terminate. It must stay accepted, and it must stay accepted quickly.
#[test]
fn a_recursive_member_is_certified_only_with_its_group() {
    let does_not_descend = |error: &Error| matches!(error, Error::StatesDescent { .. });
    let mismatched = |error: &Error| matches!(error, Error::Mismatch { .. });
    for (label, body, refusal) in [
        (
            "a non-descending proof",
            "x",
            &does_not_descend as &dyn Fn(&Error) -> bool,
        ),
        ("a body that is not of the declared type", "()", &mismatched),
    ] {
        let verdicts = text_refusals(&fill!(SELECTION, body));

        assert!(
            refuses(&verdicts, Some("bad"), refusal),
            "{label}: the certifier accepted a closed inhabitant of an empty proposition: {verdicts:?}",
        );
    }
}

/// The control: a legal group reached through the same selection stays accepted.
///
/// `rec f : (Nat) -> Nat = (n) => f(n)` does not descend, and that is legal — a program that loops is a program rather than an unsoundness, and the obligations bite only where erasure deletes. Refusing every member selection would close the witness above and take this with it.
#[test]
fn a_member_of_a_legal_group_is_still_accepted() {
    let verdicts = text_refusals(
        r#"
let /ok: (n: #NatType) -> #NatType =
    #{node = Rec}
    (let x: (n: #NatType) -> #NatType = (n2: #NatType) => x(n2);
    x);
"#,
    );

    assert_eq!(
        verdicts,
        Vec::new(),
        "general recursion at a relevant type is legal however it is spelled",
    );
}

/// The statement is held to at every type: `f(n) = f(n) + 1` is a program where it states nothing, and refused where it states that it descends, though no judgment of the module reads it. Accepted, it would unfold wherever a later definition carried it, and equate a number with its successor.
#[test]
fn a_group_that_states_a_descent_it_does_not_make_is_refused_at_a_datum() {
    let verdicts = |descends: &str| {
        text_refusals(&fill!(
            "#{node = Rec, descends = ${descends}}\nlet /f: (n: #NatType) -> #NatType = (n: #NatType) => #NatAdd(/f(n), 1);",
            descends
        ))
    };

    assert_eq!(verdicts("false"), Vec::new());

    let stated = verdicts("true");
    assert!(
        refuses(&stated, Some("f"), |error| matches!(
            error,
            Error::StatesDescent { .. }
        )),
        "{stated:?}"
    );
}

/// A member handed bare to an intrinsic operation is a call of it: `rec f : Absurd = fold([], f, (x, acc) => acc)` is `f` by one reduction, the empty list's fold handing back its initial value, so the group recurs on nothing. The fold applies no argument to the member, and the occurrence is held to descend as a selection's is.
#[test]
fn a_member_handed_bare_to_a_list_fold_does_not_descend() {
    let body = "#ListFold(#NatType, #{node = InductType} /Absurd(), #List(#NatType, []), x, (y: #NatType, acc: #{node = InductType} /Absurd()) => acc)";
    let verdicts = text_refusals(&fill!(SELECTION, body));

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
    let verdicts = text_refusals("let /bad: #NatType = (0, 1).7;");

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
fn a_member_whose_projection_survives_forcing_is_owed_a_descent() {
    for descends in [false, true] {
        let verdicts = text_refusals(&fill!(
            r#"
let /held: (y: (t: #{level = 1} Type) -> #{level = 1} Type) -> #{level = 1} Type =
    (y: (t: #{level = 1} Type) -> #{level = 1} Type) =>
        #{node = Rec, descends = ${descends}}
        (let x: #{level = 1} Type = y(x);
        x);
"#,
            descends
        ));

        assert!(
            refuses_undescending(&verdicts, "held", descends),
            "a group whose member names itself where erasure deletes it was admitted, stating `{descends}`: {verdicts:?}",
        );
    }
}

/// A member named at its instance inside its own group is refused as undeclared, never read as the declaration the walk is about to define.
///
/// A group's members are locals while its bodies are checked, and an instance names a declaration ([`curios_core::Instance::name`]) — the two are the one name's two meanings here, and the group's binder captures only the first. So the second must reach no scheme: read as the declaration, the occurrence would be no call the recorder sees, the group would close with no edge, and `rec loop : Absurd = loop` spelled at its instance would certify a closed inhabitant of an empty proposition. `Error::Undeclared` is the refusal that keeps that shut, and it is what makes the spelling unavailable rather than merely unused.
///
/// The control is the same group with its member spelled by the local the group binds, refused for the descent proof totality owes it.
#[test]
fn a_member_named_at_its_instance_inside_its_group_is_undeclared() {
    let grouped = |body: &str| {
        text_refusals(&fill!(
            r#"
induct /Absurd: pub Prop
end

#{node = Rec, descends = true}
let /loop: #{node = InductType} /Absurd() =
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
            Error::StatesDescent { .. }
        )),
        "the control stopped refusing: a group of one at an empty proposition owes a descent: {control:?}",
    );
}

/// An indirection does not launder a recursive occurrence past the call recorder: `rec f : Absurd = let g : Absurd = f; g` and `rec f : Absurd = ((g : Absurd) => g)(f)` are refused as `rec f : Absurd = f` is.
///
/// A group's calls are the ones the certifier types, and [`Calls::record_call`](crate::Certifier) takes a head that *is* a member local. Neither spelling applies one: a `let` is bound and not substituted ([`under_bindings`](crate::infer)), so the tail's head is the alias, and a lambda applied on the spot is typed with its binder standing for the argument, so the body's head is that binder. A group whose calls were all spelled this way would close with no edge at all, and a group with no edges descends — which would certify `rec f : Absurd = f` under another spelling.
///
/// What catches both is the bare occurrence the indirection has to pass through — the `let`'s value, checked where the `let` binds it, and the redex's argument, checked against its domain. `infer`'s `Var` rule records a member named anywhere but at an application's head as a call with no arguments, which grades as unknown throughout, so the verdict is the same as the direct spelling's.
///
/// Mutation-checked: with that `record_call` removed, both modules certify a closed inhabitant of an empty proposition and this test fails — as the direct spellings' tests in this module do, which is the point: the indirection is held by the same rule and by no second one.
#[test]
fn an_indirection_does_not_launder_a_member_past_the_call_recorder() {
    for (label, text) in [
        (
            "a `let`'s value",
            r#"
induct /Absurd: pub Prop
end

let /bad: #{node = InductType} /Absurd() =
    #{node = Rec, descends = true}
    (let x: #{node = InductType} /Absurd() =
        let g: #{node = InductType} /Absurd() = x;
        g;
    x);

/bad
: #{node = InductType} /Absurd()
"#,
        ),
        (
            "a redex's argument",
            r#"
induct /Absurd: pub Prop
end

let /bad: #{node = InductType} /Absurd() =
    #{node = Rec, descends = true}
    (let x: #{node = InductType} /Absurd() = ((g: #{node = InductType} /Absurd()) => g)(x);
    x);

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
let /Const : (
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
#{node = Rec, descends = true}
let /g : (n: #NatType) ->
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
/std/Bool/False
"#;

// A type is typed as written, so the goal's `g(n)` is an application the walk types and records, at an argument nothing is below: a group whose calls were looked for in its arms alone would read none here and descend. `curios`'s `tests::rules::totality_descent` puts the program to the elaborator under this name.
//
// Mutation-checked at the `Apply` rule of `infer_within`: with no call recorded for an application whose head is a member, `g` descends and is not refused.
#[test]
fn a_member_named_only_in_its_own_goal_is_a_call_its_group_must_descend_on() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_MEMBER_NAMED_IN_ITS_OWN_GOAL}",
        PROPOSITIONS,
        A_MEMBER_NAMED_IN_ITS_OWN_GOAL
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("g"))
                && matches!(verdict.error, Error::StatesDescent { .. })),
        "{verdicts:?}"
    );
}

/// A lambda applied on the spot to the caller's own argument, whose binder an arm then splits, and whose call hands that binder back: `again(x)` is `again(n)` wherever its arm is taken.
const A_CALL_HANDING_BACK_A_LAMBDAS_BINDER: &str = r#"
#{node = Rec, descends = true}
let /again : (n: #NatType) ->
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
/std/Bool/False
"#;

// The binder stands for `n` and the arm's case for the binder, so whichever of the two facts the size order holds, the call's argument is the parameter it stands at and nothing below it. `curios`'s `tests::rules::totality_descent` puts the program to the elaborator under this name.
#[test]
fn a_call_handing_back_a_lambdas_binder_does_not_descend() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_CALL_HANDING_BACK_A_LAMBDAS_BINDER}",
        PROPOSITIONS,
        A_CALL_HANDING_BACK_A_LAMBDAS_BINDER
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("again"))
                && matches!(verdict.error, Error::StatesDescent { .. })),
        "{verdicts:?}"
    );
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
#{node = Rec, descends = true}
let /loop : (n: #NatType) ->
    #{node = InductType}
    /std/Bool/False() =
    (n: #NatType) =>
        /loop(0)
and /witness : (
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
//
// Mutation-checked at `Certifier::infer_hit` and `Certifier::check_hit`: answering a term that names a member of a group whose body is being checked, the body's `loop(0)` is answered from the signature, no call is recorded, the group closes total and `loop(5)` is admitted at `False`.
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
                && matches!(verdict.error, Error::StatesDescent { .. })),
        "{verdicts:?}"
    );
}

/// A call below its parameter only to a judgment's reduction: `k + f(p) - f(q)` is `k` where the certifier's conversion holds `f(p)` and `f(q)` one atom, `{}` having one inhabitant, and stuck to plain reduction, which asks nothing. The annotation on `a` puts the argument to a judgment's reduction in the arm before the call is graded.
const A_CALL_BELOW_ITS_PARAMETER_ONLY_TO_A_JUDGMENT: &str = r#"
((
    f: (z: {}) -> #NatType,
    p: {},
    q: {}
) =>
    #{node = Rec, descends = true}
    (let loop: (n: #NatType) -> Type =
        (n: #NatType) =>
            #{goal = Type}
            match n
            | 0 =>
                #NatType
            | k + 1 =>
                let a: /std/Bool/Holds(#NatEql(#NatSub(#NatAdd(k, f(p)), f(q)), k)) =
                    #{node = Variant}
                    /std/Bool/True/qed();
                loop(#NatSub(#NatAdd(k, f(p)), f(q)))
            end;
    loop(3)))(
    (z: {}) => 0,
    (),
    ()
)
"#;

// A call is graded by plain reduction, whose local-bearing reducts are filed apart from a judgment's: the reduct the annotation's comparison took is no answer to the grading, the call is unknown, and the member, a type, does not descend.
#[test]
fn a_call_below_its_parameter_only_to_a_judgment_does_not_descend() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_CALL_BELOW_ITS_PARAMETER_ONLY_TO_A_JUDGMENT}",
        PROPOSITIONS,
        A_CALL_BELOW_ITS_PARAMETER_ONLY_TO_A_JUDGMENT
    ));

    assert!(
        verdicts.iter().any(|verdict| verdict.name.is_none()
            && matches!(verdict.error, Error::StatesDescent { .. })),
        "{verdicts:?}"
    );
}

/// `Flip(b)` is `True` at `false` and `False` at `true`, and `claimed`, beside it in a group a definition's body holds, states `Flip(false)` in its own body; `control` states the same proof as `stated`'s type, which its body is checked at.
const A_SIBLING_READ_IN_A_BODY: &str = r#"
let /outer : /std/Bool/Holds(true) =
    #{node = Rec, descends = true}
    (let Flip: (b: #BoolType) -> Prop =
        (b: #BoolType) =>
            #{goal = Prop}
            match b
            | false =>
                #{node = InductType}
                /std/Bool/True()
            | true =>
                #{node = InductType}
                /std/Bool/False()
            end
    and claimed: /std/Bool/Holds(true) =
        let p: Flip(false) =
            #{node = Variant}
            /std/Bool/True/qed();
        #{node = Variant}
        /std/Bool/True/qed();
    claimed);
let /control : /std/Bool/Holds(true) =
    #{node = Rec, descends = true}
    (let Flop: (b: #BoolType) -> Prop =
        (b: #BoolType) =>
            #{goal = Prop}
            match b
            | false =>
                #{node = InductType}
                /std/Bool/True()
            | true =>
                #{node = InductType}
                /std/Bool/False()
            end
    and stated: Flop(false) =
        #{node = Variant}
        /std/Bool/True/qed();
    #{node = Variant}
    /std/Bool/True/qed());
/std/Bool/False
"#;

// A member of a group that descends is read by value in the group's bodies, as its tail reads it: `Flip` calls nothing and the group states its descent, and `claimed` states `Flip(false)` in its own body, which is `True` there as it is where `stated`'s body is checked, and both stand. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
//
// Mutation-checked at `check_group`: with no member read by value, `/outer` and `/control` are refused `Mismatch`.
#[test]
fn a_member_known_to_terminate_is_read_by_value_in_its_groups_bodies() {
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
let /outer : (n: #NatType) -> #NatType =
    (n: #NatType) =>
        #{node = Rec, descends = true}
        (let T: (m: #NatType) -> Type =
            (m: #NatType) =>
                #{goal = Type}
                match m
                | 0 =>
                    #NatType
                | k + 1 =>
                    T(k)
                end
        and f: (x: T(0)) -> T(0) =
            (x: T(0)) => x;
        f(n));
/std/Bool/False
"#;

// A body is checked at its signature as the group's bodies read it, so a binder it restates at a sibling is the type its signature reads. `curios`'s `tests::recursion::group::a_member_typed_at_a_sibling_reads_it_by_value` runs the program both ways it is written.
//
// Mutation-checked at `check_group`: with each member assumed, and its body checked, at its signature read through the folded group, and no member read by value, `/outer` is refused `Mismatch`, `T(0)` at the local against `T(0)` at the group.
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

/// No member of `b` and `c` yields a sort, so the group owes no descent, and `c`'s body states `Holds(b)`.
const A_VALUE_READING_A_SIBLING: &str = r#"
let /read : #BoolType =
    #{node = Rec, descends = true}
    (let b: #BoolType = true
    and c: #BoolType =
        let p: /std/Bool/Holds(b) =
            #{node = Variant}
            /std/Bool/True/qed();
        false;
    c);
/std/Bool/False
"#;

// A group that owes no descent reads a member by value where it states one: `b` calls nothing, so `Holds(b)` is the `True` `qed` inhabits. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
//
// Mutation-checked at `check_group`: with no member read by value, `/read` is refused `Mismatch`.
#[test]
fn a_member_of_a_group_that_owes_no_descent_is_read_once_known_to_terminate() {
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
let /withheld : #BoolType =
    #{node = Rec}
    (let b: (n: #NatType) -> #BoolType =
        (n: #NatType) =>
            #{goal = #BoolType}
            match n
            | 0 =>
                true
            | k + 1 =>
                b(n)
            end
    and c: #BoolType =
        let p: /std/Bool/Holds(b(0)) =
            #{node = Variant}
            /std/Bool/True/qed();
        false;
    c);
/std/Bool/False
"#;

// A member of a group that does not descend stands for nothing in the group's bodies: the group states no descent, and an equation of a member that need not terminate is no fact, so `Holds(b(0))` is no `True` for `qed` to inhabit, though `b(0)` is `true`. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
//
// Mutation-checked at `check_group`: with every member read by value whatever its group states, `/withheld` stands.
#[test]
fn a_member_on_a_cycle_that_does_not_descend_stands_for_nothing_in_its_bodies() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_MEMBER_WITHHELD}",
        PROPOSITIONS,
        A_MEMBER_WITHHELD
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("withheld"))
                && matches!(verdict.error, Error::Mismatch { .. })),
        "{verdicts:?}"
    );
}

/// `b` calls itself at `n`, which `b(1)` reaches, and the group's tail states `Holds(b(1))`.
const A_MEMBER_WITHHELD_IN_THE_TAIL: &str = r#"
let /withheld : #BoolType =
    #{node = Rec}
    (let b: (n: #NatType) -> #BoolType =
        (n: #NatType) =>
            #{goal = #BoolType}
            match n
            | 0 =>
                true
            | k + 1 =>
                b(n)
            end;
    let p: /std/Bool/Holds(b(1)) =
        #{node = Variant}
        /std/Bool/True/qed();
    false);
/std/Bool/False
"#;

// The tail reads a member as the group's bodies read it: the group states no descent, so `Holds(b(1))` reads a `b` that stands for nothing and is no `True` for `qed` to inhabit, where `b` bound to its folded selection was unfolded at `b(1)` until the budget was spent. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
#[test]
fn a_member_withheld_stands_for_nothing_in_its_groups_tail() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_MEMBER_WITHHELD_IN_THE_TAIL}",
        PROPOSITIONS,
        A_MEMBER_WITHHELD_IN_THE_TAIL
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("withheld"))
                && matches!(verdict.error, Error::Mismatch { .. })),
        "{verdicts:?}"
    );
}

/// `g` calls `h`, which calls itself at `k`, and the group's tail matches on `g(n)`.
const A_CALL_OF_A_MEMBER_WITHHELD: &str = r#"
let /f: (n: #NatType) -> #NatType =
    (n: #NatType) =>
        #{node = Rec}
        (let g: (k: #NatType) -> #NatType = (k: #NatType) => h(k)
        and h: (k: #NatType) -> #NatType = (k: #NatType) => h(k);
        #{goal = #NatType} match g(n) | 0 => 0 | _ + 1 => 1 end);
/std/Bool/True/qed()
"#;

// A call of a member that descends and calls one that does not is a neutral in the tail: a group states one descent for all of its members, so `g` stands for nothing beside `h`. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
#[test]
fn a_call_of_a_member_withheld_is_no_redex_in_its_groups_tail() {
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
let /listing : #NatType =
    #{descends = ${descends}}
    (let b: Type = #ListType(b)
    and c: b = #List(b, [])
    and n: #NatType = 0;
    n);
/std/Bool/False
"#;

// A group that owes descent is named where it does not, rather than refused for its budget: `b` calls itself with nothing below. Stating nothing, the group is refused for what it owes before `c`'s body, which reads `b` to check `[]` at it, is typed; stating that it descends, it is refused for the statement before anything unfolds `b`. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
//
// Mutation-checked at `check_group`: with the statement taken at its word, `c`'s body unfolds `b` into a list of itself without end and `/listing` is refused for its budget.
#[test]
fn a_group_listing_itself_is_refused_for_not_descending() {
    for descends in [false, true] {
        let verdicts = core_text_refusals(&fill!(
            "${PROPOSITIONS}\n${GROUP}",
            PROPOSITIONS,
            GROUP = fill!(A_GROUP_LISTING_ITSELF, descends)
        ));

        assert!(
            refuses_undescending(&verdicts, "listing", descends),
            "stating `{descends}`: {verdicts:?}"
        );
    }
}

/// `g` and `h` each state `h(0)` in a match's goal, a call at an argument nothing is below, so `h`'s own keeps the group from descending.
const A_CALL_TWO_GOALS_STATE: &str = r#"
let /Const : (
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
#{node = Rec, descends = true}
let /g : (n: #NatType) ->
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
        end
and /h : (n: #NatType) ->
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
/std/Bool/False
"#;

// A group whose members are read by value in its bodies still spells every term it types with its members' locals, so a call two bodies state is typed, and recorded, in each: no remembered typing answers for a term naming a member. `h`'s own call keeps the group from the descent it states, which the group is refused for.
//
// Mutation-checked at `Calls::names_member`: with a remembered typing answering for a term that names a member, `h`'s typing of its goal is answered by the one `g`'s filled, the call is never recorded, and the group stands.
#[test]
fn a_call_two_goals_state_is_recorded_in_each_body() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_CALL_TWO_GOALS_STATE}",
        PROPOSITIONS,
        A_CALL_TWO_GOALS_STATE
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("g"))
                && matches!(verdict.error, Error::StatesDescent { .. })),
        "{verdicts:?}"
    );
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
#{node = Rec, descends = true, proof = true}
let /g : (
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
        end
and /h : (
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
                && matches!(verdict.error, Error::StatesDescent { .. })),
        "{verdicts:?}"
    );
}

/// `S` is wholly pinned, so a match on a proof of it into `Type` fires with the proof unreduced and reads `m` off the index: `m` is `n`, graded below `p`, and the call hands `X` back a proof at the same index, which a type reaching `X` would unfold for ever.
const A_TYPE_RECURSING_THROUGH_A_CAST_ON_THE_INDEX_IT_READS: &str = r#"
induct /S: (#NatType) -> pub Prop
| mk(n: #NatType): (n)
end
#{node = Rec, descends = true}
let /X : (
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
/std/Bool/True/qed()
"#;

// The one way a proof reaches a type is the cast, and a recursion graded below the proof it casts along must still descend to pass type totality: `m` is below `p`, `S/mk(m)` is nothing below `p`, and `m` stands for `n` only by the arm's index solution, which refines for typing alone. `curios`'s `tests::rules::totality` puts the program to the elaborator under this name.
#[test]
fn a_type_recursing_through_a_cast_on_the_index_it_reads_does_not_descend() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_TYPE_RECURSING_THROUGH_A_CAST_ON_THE_INDEX_IT_READS}",
        PROPOSITIONS,
        A_TYPE_RECURSING_THROUGH_A_CAST_ON_THE_INDEX_IT_READS
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("X"))
                && matches!(verdict.error, Error::StatesDescent { .. })),
        "{verdicts:?}"
    );
}

/// `f` splits `x`, a lambda's binder applied on the spot to `w2`, inside the arm that refined `w2` to `up(u)`: the split refines `w2` again through what `x` stands for, and its `base` case is the dead `base` of a value known to be `up(u)`. `${dead}` is that case's body and `${live}` the `up(j)` case's.
const A_GROUP_SPLITTING_AN_APPLIED_LAMBDAS_BINDER: &str = r#"
induct /W: pub Prop
| base()
| up(w: #{node = InductType} /W())
end

#{node = Rec, descends = true}
let /f: (w: #{node = InductType} /W(), b: /std/Bool/Holds(false)) -> /std/Bool/False =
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

// A dead case of an applied lambda's binder is no descent: what the split makes of `w2` there is a shape of the value the outer arm already knew, so the repeating `/f(w2, b2)` is graded at `w2` itself and refused. The control hands the live case's payload on, `/f(j, b2)`, and its group stands.
#[test]
fn a_dead_case_of_an_applied_lambdas_binder_is_no_descent() {
    let group = |dead: &str, live: &str| {
        text_refusals(&fill!(
            "${PROPOSITIONS}\n${GROUP}",
            PROPOSITIONS,
            GROUP = fill!(A_GROUP_SPLITTING_AN_APPLIED_LAMBDAS_BINDER, dead, live)
        ))
    };

    let attack = group(
        "/f(w2, b2)",
        "#{goal = /std/Bool/False, cases = {family = /std/Bool/False}} match b2 end",
    );
    assert!(
        refuses(&attack, Some("f"), |error| matches!(
            error,
            Error::StatesDescent { .. }
        )),
        "{attack:?}"
    );

    let control = group(
        "#{goal = /std/Bool/False, cases = {family = /std/Bool/False}} match b2 end",
        "/f(j, b2)",
    );
    assert_eq!(control, Vec::new());
}

/// `q` calls itself at `n` from the body of a group inside its own body: an outer member's call made through an inner group.
const A_CALL_THROUGH_AN_INNER_GROUP: &str = r#"
let /through_inner : /std/Bool/False =
    #{node = Rec, descends = true}
    (let q: (n: #NatType) -> /std/Bool/False =
        (n: #NatType) =>
            #{node = Rec, descends = true}
            (let g: (m: #NatType) -> /std/Bool/False =
                (m: #NatType) =>
                    #{goal = /std/Bool/False} match m | 0 => q(n) | k + 1 => g(k) end;
            g(0));
    q(0));
/std/Bool/False
"#;

// A call an outer member's name makes from an inner group's body is recorded against the outer member and graded under its parameters: `q(n)` at `n` does not descend, whatever the inner group does.
#[test]
fn a_call_an_inner_group_makes_to_an_outer_member_does_not_descend() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_CALL_THROUGH_AN_INNER_GROUP}",
        PROPOSITIONS,
        A_CALL_THROUGH_AN_INNER_GROUP
    ));

    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("through_inner"))
                && matches!(verdict.error, Error::StatesDescent { .. })),
        "{verdicts:?}"
    );
}

/// `A` and `B` each name the other with nothing below, though neither calls itself; `omega` reads `A` by value and applies a proof to itself.
const A_KNOT_ACROSS_MEMBERS: &str = r#"
let /knot : /std/Bool/False =
    #{descends = ${descends}}
    (let A: Prop = (x: B) -> /std/Bool/False
    and B: Prop = A
    and omega: (a: A) -> /std/Bool/False = (a: A) => a(a);
    omega(omega));
/std/Bool/False
"#;

// A group is graded whole, so a cycle no member closes alone is one it does not descend on: the group is refused before `omega`'s body reads `A`, whether it states a descent or owes one it does not state.
#[test]
fn a_knot_across_members_is_refused_for_not_descending() {
    for descends in [false, true] {
        let verdicts = core_text_refusals(&fill!(
            "${PROPOSITIONS}\n${KNOT}",
            PROPOSITIONS,
            KNOT = fill!(A_KNOT_ACROSS_MEMBERS, descends)
        ));

        assert!(
            refuses_undescending(&verdicts, "knot", descends),
            "stating `{descends}`: {verdicts:?}"
        );
    }
}

/// A member of a group that descends unfolds to its selection read as the scope stands where it is unfolded: `g` reads `c`, and in `m`'s `true` arm on `c`, which binds `c` to `true`, `g(3)` is `7`, so the arm's `Holds(g(3) == 7)` holds by reduction, as the elaborator reads it. Mutation-checked: with `step_var` handing the selection on as the group's reading left it, `c` stands in it as written, `g(3) == 7` is stuck, and `/f` is refused.
#[test]
fn a_member_read_in_an_arm_reads_what_the_arm_bound() {
    let module = r#"
let /f: (c: #BoolType) -> #NatType =
    (c: #BoolType) =>
        #{node = Rec, descends = true}
        (let g: (i: #NatType) -> #NatType =
            (i2: #NatType) => #{goal = #NatType} match c | false => i2 | true => 7 end
        and m: (u: {}) -> #NatType =
            (u2: {}) =>
                #{goal = #NatType}
                match c
                | false => 1
                | true =>
                    let w: /std/Bool/Holds(#NatEql(g(3), 7)) = #{node = Variant} /std/Bool/True/qed();
                    0
                end;
        m(()));
"#;
    let verdicts = text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module));

    assert_eq!(
        verdicts,
        Vec::new(),
        "a member's selection read under an arm's solution"
    );
}

/// A member named inside its own group's body under an instance decorator is the member, and its call an edge of the group: `/spin` calls itself at `n` through `#{universes = …} /spin`, which does not descend. Resolved to the global its export is, the call would be no application of a member, the group would hold no edge, and a proof of `/std/Bool/False` that recurs for ever would certify.
#[test]
fn a_member_named_under_an_instance_decorator_in_its_own_body_is_a_call_of_the_member() {
    let module = r#"
#{node = Rec, descends = true}
let /spin: (n: #NatType) -> #{node = InductType} /std/Bool/False() =
    (n: #NatType) => (#{universes = {levels = [], qualities = []}} /spin)(n);
"#;
    let verdicts = text_refusals(&fill!("${PROPOSITIONS}\n${module}", PROPOSITIONS, module));
    assert!(
        refuses(&verdicts, Some("spin"), |error| matches!(
            error,
            Error::StatesDescent { .. }
        )),
        "a member named under an instance decorator in its own body contributed no edge: {verdicts:?}",
    );
}

/// `f : BoxP = f`, a group written inline whose member's type is a record holding a proof of `False`, closed with the proof read off it: the member's type yields no sort, so its group owes no descent of its own, and the closing term is a proof of `False` reached through a group that does not descend.
const A_PROOF_READ_OFF_A_GROUP_AT_A_RECORD: &str = r#"
struct /BoxP: pub Type {
    p: #{node = InductType} /std/Bool/False(),
}

#{field = Struct(/BoxP, 0)}
(#{node = Rec} (let f: #{node = StructType} /BoxP() = f; f)).0
"#;

// What the certifier's own descent gate leaves to proof totality: a group at a type yielding no sort, here a record holding a proof, is classified rather than refused, and the proof read off its member reaches it as reduced, so the closing term is refused for reaching a recursion that does not descend.
#[test]
fn a_proof_read_off_a_group_at_a_record_holding_one_is_refused_for_the_groups_recursion() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_PROOF_READ_OFF_A_GROUP_AT_A_RECORD}",
        PROPOSITIONS,
        A_PROOF_READ_OFF_A_GROUP_AT_A_RECORD
    ));

    assert!(
        verdicts.iter().any(
            |verdict| verdict.name.is_none() && matches!(verdict.error, Error::NotTotal { .. })
        ),
        "{verdicts:?}"
    );
}

/// `/f(n)` answers a type through a local group of two members applied in its tail, and `/same` binds a value at `/f(n)` under `n`, where the call re-sticks.
const A_BINDER_TYPED_BY_A_BLOCK: &str = r#"
#{universe_context = {parameter_count = 2, constraints = [v + 1 <= u]}}
let /f: (n: #NatType) -> #{level = u} Type =
    (n: #NatType) =>
        #{descends = true}
        (let a: (k: #NatType) -> #{level = u} Type =
            (k2: #NatType) =>
                #{goal = #{level = u} Type}
                match k2 | 0 => #NatType | s + 1 => b(s) end
        and b: (k3: #NatType) -> #{level = u} Type =
            (k4: #NatType) =>
                #{goal = #{level = u} Type}
                match k4 | 0 => #{level = v} Type | s2 + 1 => a(s2) end;
        a(n));
let /same : (n: #NatType, x: (#{universes = {levels = [2, 0]}} /f)(n)) -> (#{universes = {levels = [2, 0]}} /f)(n) =
    (n: #NatType, x: (#{universes = {levels = [2, 0]}} /f)(n)) =>
        x;
/std/Bool/True/qed()
"#;

// A group whose tail reaches a call that sticks forces to that call, and is classified as it is: the call is neutral as a projection's is, and its sort is read off the member's type, so `/same`, whose binder is typed by one, stands. Read by no rule, the block was refused as a type whose sort cannot be determined.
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

/// `f` matches on its own call, `w` builds a record from a field of a call of itself at a field of another, `g`, local to `n`'s body, matches on its own call, and `h` matches on a redex whose body declares a `j` that only calls itself.
const READINGS_OF_AN_UNDECIDED_GROUP: &str = r#"
struct /R: pub Type { v: #NatType }

#{node = Rec, descends = true}
let /f: (n: #NatType) -> #NatType =
    (n: #NatType) => #{goal = #NatType} match /f(n) | 0 => 0 | k + 1 => 1 end;

#{node = Rec, descends = true}
let /w: (n: #NatType) -> #{node = StructType} /R() =
    (n: #NatType) =>
        /R { #{field = Struct(/R, 0)} /w(#{field = Struct(/R, 0)} /w(n).0).0 };

let /n: (m: #NatType) -> #NatType =
    (m: #NatType) =>
        #{node = Rec, descends = true}
        (let g: (k: #NatType) -> #NatType =
            (k2: #NatType) => #{goal = #NatType} match g(k2) | 0 => 0 | i + 1 => 1 end;
        g(m));

#{node = Rec, descends = true}
let /h: (n: #NatType) -> #NatType =
    (n: #NatType) =>
        #{goal = #NatType}
        match ((x: #NatType) =>
            #{node = Rec, descends = true}
            (let j: (i: #NatType) -> #NatType = (i2: #NatType) => j(i2);
            j(x)))(n)
        | 0 => 0
        | k + 1 => /h(n)
        end;
"#;

/// Whether the walk of [`READINGS_OF_AN_UNDECIDED_GROUP`] grades `name` as no descent: each of its groups states that it descends, so the grader is asked of it before anything else reads it, and an answer for its budget is no grade.
fn graded_as_no_descent(name: &str) -> bool {
    refuses(
        &text_refusals(READINGS_OF_AN_UNDECIDED_GROUP),
        Some(name),
        |error| matches!(error, Error::StatesDescent { .. }),
    )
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

// A group nested in a body is graded standing for nothing as well, and `n`, which encloses `g`, with it. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
#[test]
fn a_group_nested_in_a_member_is_graded_standing_for_nothing() {
    assert!(graded_as_no_descent("n"));
}

// A group written in a term the grader reads is one nothing has classified yet: `h`'s scrutinee, a redex declaring `j`, is not read, so `h(n)` grades unread, where reading it unfolded `j`. `curios`'s `tests::rules::group` puts the program to the elaborator under this name.
#[test]
fn a_group_written_in_a_term_the_grader_reads_is_not_read() {
    assert!(graded_as_no_descent("h"));
}

/// `redex` matches on the identity applied to its parameter and calls itself in the successor's arm by `CALL`.
const A_CALL_BELOW_WHAT_AN_EXPRESSION_SCRUTINEE_REDUCES_TO: &str = r#"
#{node = Rec, descends = true}
let /redex : (n: #NatType) ->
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
/std/Bool/False
"#;

// The scrutinee is read where the match stands, before the arm assumes its case, so it reduces to `n` and the predecessor the case opens is below the parameter: `redex` descends. Read under the case, it would be the case itself, and the predecessor below nothing the call was made at. The refusal hands the parameter itself back. `curios`'s `tests::rules::totality_descent` puts the program to the elaborator under this name.
#[test]
fn a_call_below_what_an_expression_scrutinee_reduces_to_descends() {
    let verdicts = |call: &str| {
        core_text_refusals(&fill!(
            "${PROPOSITIONS}\n${MODULE}",
            PROPOSITIONS,
            MODULE = fill!(
                A_CALL_BELOW_WHAT_AN_EXPRESSION_SCRUTINEE_REDUCES_TO,
                CALL = call
            )
        ))
    };

    let descending = verdicts("/redex(k)");
    assert!(
        !refuses(&descending, Some("redex"), |_| true),
        "{descending:?}"
    );
    let refused = verdicts("/redex(n)");
    assert!(
        refuses(&refused, Some("redex"), |error| matches!(
            error,
            Error::StatesDescent { .. }
        )),
        "{refused:?}"
    );
}

/// A group of `x = 5` and `bad = ${bad}`, then `t`, whose type reads `x`: `Nat` where `x` unfolds, and a match stuck on it where `x` stands with no value.
const A_GROUP_THEN_A_READER: &str = r#"
#{node = Rec, descends = true}
let /x: #NatType = 5
and /bad: #NatType = ${bad};

let /t: #{goal = Type} match /x | 0 => #BoolType | pred + 1 => #NatType end = 7;
"#;

/// A group whose check refused reached no verdict, and the walk takes it as not known to terminate, as it takes an item it refuses before it is judged: its members stand with no value, so `x` does not unfold where `t`'s type reads it, though its own body is `5`. The control is the same group well typed, where `t` is accepted.
#[test]
fn a_refused_groups_members_stand_with_no_value() {
    let refused = text_refusals(&fill!(A_GROUP_THEN_A_READER, bad = "true"));
    assert!(
        refused
            .iter()
            .any(|refusal| refusal.name == Some(global("t"))),
        "`t` was accepted over a refused group: {refused:?}"
    );

    let control = text_refusals(&fill!(A_GROUP_THEN_A_READER, bad = "6"));
    assert_eq!(control, Vec::new());
}
