//! A recursion not shown to end, beside what each member states as its inhabitant: what one is, and each term that is none, written by hand in Curios/Core, where the elaborator would write no such thing. Beside it a decided equation, which has a proof where its decision is `true` and nowhere else.

use {super::test_support::*, crate::*, curios_common::fill};

/// `text` put beside `/E`, a family with no case, `/S`, a structure that holds a proof of `False`, and `/At`, which answers `Nat` of every number. The term the module closes with proves `True`, which is no `False`, so it is refused whatever `text` states, and is left out of the answer.
fn refusals_beside(text: &str) -> Vec<Refusal> {
    let mut verdicts = core_text_refusals(&fill!(
        r#"${PROPOSITIONS}
induct /E: pub Type
end

struct /S: pub Type { n: #NatType, ok: /sys/Bool/False }

def /At: (n: #NatType) -> Type =
    (n: #NatType) => #NatType;

${text}
/sys/Bool/True/qed()
"#,
        PROPOSITIONS,
        text
    ));
    verdicts.retain(|verdict| verdict.name.is_some());

    verdicts
}

/// `/f(k: Nat) -> ${answer}`, which only calls itself, its decorator stating `${stated}` past what makes it a recursion.
fn a_loop(answer: &str, stated: &str) -> String {
    fill!(
        r#"
#{rec = /f${stated}}
def /f: (k: #NatType) -> ${answer} =
    (k: #NatType) => /f(k);
"#,
        answer,
        stated
    )
}

/// [`a_loop`] stating `inhabitant`.
fn a_loop_stating(answer: &str, inhabitant: &str) -> String {
    a_loop(answer, &fill!(", inhabitant = ${inhabitant}", inhabitant))
}

const EMPTY: &str = "#{node = InductType} /E()";

#[test]
fn a_recursion_whose_members_each_state_a_value_is_accepted() {
    let carried = fill!("#IoType(${EMPTY})", EMPTY);
    for (told, text) in [
        (
            "a number",
            a_loop_stating("#NatType", "() => (k: #NatType) => 0"),
        ),
        (
            "a list of what has no value",
            a_loop_stating(
                &fill!("#ListType(${EMPTY})", EMPTY),
                &fill!("() => (k: #NatType) => #List(${EMPTY}, [])", EMPTY),
            ),
        ),
        (
            "a function that is handed what it answers",
            a_loop_stating(
                &fill!("(e: ${EMPTY}) -> ${EMPTY}", EMPTY),
                &fill!("() => (k: #NatType) => (e: ${EMPTY}) => e", EMPTY),
            ),
        ),
        (
            "a carrier of an effect at what has no value",
            a_loop_stating(
                &carried,
                &fill!("(c: ${carried}) => (k: #NatType) => c", carried),
            ),
        ),
        (
            "a function that ends in a carrier",
            a_loop_stating(
                &carried,
                &fill!("(c: (k: #NatType) -> ${carried}) => c", carried),
            ),
        ),
        (
            "a carrier behind a definition",
            fill!(
                "def /Held: Type = ${carried};\n${f}",
                carried,
                f = a_loop_stating("/Held", "(c: /Held) => (k: #NatType) => c")
            ),
        ),
        (
            "a member before it",
            r#"
#{rec = /f, inhabitant = () => (k: #NatType) => 0}
def /f: (k: #NatType) -> #NatType =
    (k: #NatType) => /g(k);

#{rec = /f, inhabitant = () => /f}
def /g: (k: #NatType) -> #NatType =
    (k: #NatType) => /f(k);
"#
            .to_string(),
        ),
        (
            "a definition before it",
            fill!(
                r#"
def /earlier: (k: #NatType) -> #NatType =
    (k: #NatType) => 0;
${f}"#,
                f = a_loop_stating("#NatType", "() => /earlier")
            ),
        ),
        (
            "a type at the level its declaration binds",
            r#"
#{rec = /f, universe_context = {parameter_count = 1}, inhabitant = () => (k: #NatType) => {}}
def /f: (k: #NatType) -> #{level = u} Type =
    (k: #NatType) => (#{universes = {levels = [u]}} /f)(k);
"#
            .to_string(),
        ),
    ] {
        assert_eq!(refusals_beside(&text), Vec::new(), "{told}");
    }
}

/// What an error is held to.
type Refused<'a> = &'a dyn Fn(&Error) -> bool;

/// A name nothing has declared where it is read: the member's own, one after it, or a definition after the recursion.
fn names(name: &str) -> impl Fn(&Error) -> bool {
    move |error| matches!(error, Error::Undeclared(named) if *named == global(name))
}

/// Nothing a loop at a type with no value can state makes it one, and what states nothing is refused whatever its type. Each is refused at the group, by what is wrong with it.
#[test]
fn a_recursion_a_member_of_which_states_no_value_is_refused() {
    let no_value =
        |error: &Error| matches!(error, Error::NoValue { member, .. } if *member == global("f"));
    let malformed = |error: &Error| matches!(error, Error::MalformedInhabitant);
    let mismatched = |error: &Error| matches!(error, Error::Mismatch { .. });
    let rows: [(&str, String, Refused<'_>); 20] = [
        ("nothing", a_loop("#NatType", ""), &no_value),
        ("nothing, at a type with no value", a_loop(EMPTY, ""), &no_value),
        ("no literal", a_loop_stating("#NatType", "0"), &malformed),
        (
            "a value of another type",
            a_loop_stating("#NatType", "() => (k: #NatType) => true"),
            &mismatched,
        ),
        (
            "a parameter at what it answers",
            a_loop_stating(EMPTY, &fill!("(e: ${EMPTY}) => (k: #NatType) => e", EMPTY)),
            &malformed,
        ),
        (
            "a parameter at what it answers, behind a definition",
            fill!(
                "def /Not: Type = ${EMPTY};\n${f}",
                EMPTY,
                f = a_loop_stating(EMPTY, "(c: /Not) => (k: #NatType) => c")
            ),
            &malformed,
        ),
        (
            "a function that ends in no carrier",
            a_loop_stating(EMPTY, &fill!("(c: (k: #NatType) -> ${EMPTY}) => c", EMPTY)),
            &malformed,
        ),
        (
            "a function that answers what it is handed the type of",
            a_loop_stating(
                EMPTY,
                &fill!(
                    "(c: (A: Type) -> A) => (k: #NatType) => c(${EMPTY})",
                    EMPTY
                ),
            ),
            &malformed,
        ),
        (
            "a function that ends in a carrier at one argument alone",
            a_loop_stating(
                EMPTY,
                &fill!(
                    "(c: (b: #BoolType) -> #{goal = Type} match b | false => #IoType(${EMPTY}) | true => ${EMPTY} end) => (k: #NatType) => c(true)",
                    EMPTY
                ),
            ),
            &malformed,
        ),
        (
            "its own member",
            a_loop_stating(EMPTY, "() => /f"),
            &names("f"),
        ),
        (
            "its own member, in a proof",
            a_loop_stating(
                "#{node = StructType} /S()",
                "() => (k: #NatType) => /S { 0, #{field = Struct(/S, 1)} (/f(k)).1 }",
            ),
            &names("f"),
        ),
        (
            "its own member, in a type",
            a_loop_stating(
                "#NatType",
                "() => (k: #NatType) => #{goal = /At(/f(k))} match k | 0 => 0 | _ + 1 => 0 end",
            ),
            &names("f"),
        ),
        (
            "its own member, in an arm nothing takes",
            a_loop_stating(
                "#NatType",
                "() => (k: #NatType) => #{goal = #NatType} match true | false => /f(k) | true => 0 end",
            ),
            &names("f"),
        ),
        (
            "its own member, by its declared name at another instance",
            r#"
#{rec = /f, universe_context = {parameter_count = 1}, inhabitant = () => #{universes = {levels = [0]}} /f}
def /f: (k: #NatType) -> #{level = u} Type =
    (k: #NatType) => (#{universes = {levels = [u]}} /f)(k);
"#
            .to_string(),
            &names("f"),
        ),
        (
            "a member after it",
            r#"
#{rec = /f, inhabitant = () => /g}
def /f: (k: #NatType) -> #NatType =
    (k: #NatType) => /g(k);

#{rec = /f, inhabitant = () => (k: #NatType) => 0}
def /g: (k: #NatType) -> #NatType =
    (k: #NatType) => /f(k);
"#
            .to_string(),
            &names("g"),
        ),
        (
            "the member after it, which states the one before",
            fill!(
                r#"
#{rec = /f, inhabitant = () => /g}
def /f: (k: #NatType) -> ${EMPTY} =
    (k: #NatType) => /g(k);

#{rec = /f, inhabitant = () => /f}
def /g: (k: #NatType) -> ${EMPTY} =
    (k: #NatType) => /f(k);
"#,
                EMPTY
            ),
            &names("g"),
        ),
        (
            "a definition after it",
            fill!(
                r#"${f}
def /later: (k: #NatType) -> #NatType =
    (k: #NatType) => 0;
"#,
                f = a_loop_stating("#NatType", "() => /later")
            ),
            &names("later"),
        ),
        (
            "a definition that is nowhere",
            a_loop_stating("#NatType", "() => /nowhere"),
            &names("nowhere"),
        ),
        (
            "a value at one of its caller's sorts and not at the other",
            r#"
#{rec = /f, universe_context = {parameter_count = 1, quality_count = 1}, inhabitant = () => (k: #NatType) => {}}
def /f: (k: #NatType) -> #{level = u} Sort =
    (k: #NatType) => (#{universes = {levels = [u], qualities = [Param(0)]}} /f)(k);
"#
            .to_string(),
            &|error| matches!(error, Error::AtSorts { refusal, .. } if matches!(**refusal, Error::Mismatch { .. })),
        ),
        (
            "a level its declaration binds nowhere",
            r#"
#{rec = /f, universe_context = {parameter_count = 1}, inhabitant = () => (k: #NatType) => #{level = v} Type}
def /f: (k: #NatType) -> #{level = u + 1} Type =
    (k: #NatType) => (#{universes = {levels = [u]}} /f)(k);
"#
            .to_string(),
            &|error| matches!(error, Error::UnclosedUniverses),
        ),
    ];

    for (told, text, refused) in rows {
        let verdicts = refusals_beside(&text);
        assert!(
            refuses(&verdicts, Some("f"), refused),
            "{told}: {verdicts:?}"
        );
    }
}

/// An inhabitant names `/base`, and an edit takes `/base` away or puts it at another type; and one is itself what an edit moves, to `/later` among others, which stands after the loop and is in the baseline too. The rest of the loop's text stands, and its verdict over the baseline stands with it only where a value is still stated.
#[test]
fn an_inhabitant_is_typed_again_where_it_or_what_it_names_has_changed() {
    let base = |type_: &str, body: &str| {
        fill!(
            "def /base: (k: #NatType) -> ${type_} = (k: #NatType) => ${body};",
            type_,
            body
        )
    };
    let baseline = versioned(core_text_module(&fill!(
        "${base}\n${f}\ndef /later: (k: #NatType) -> #NatType = (k: #NatType) => 0;",
        base = base("#NatType", "0"),
        f = a_loop_stating("#NatType", "() => /base")
    )));
    let certification = walked(&baseline).certification().clone();
    let undeclared = names("base");
    let later = names("later");

    for (told, replaced_name, item, name, refused) in [
        ("another body", "base", base("#NatType", "1"), "base", None),
        (
            "another type",
            "base",
            base("#BoolType", "true"),
            "base",
            Some((&|error: &Error| matches!(error, Error::Mismatch { .. })) as Refused<'_>),
        ),
        (
            "another name",
            "base",
            "def /other: (k: #NatType) -> #NatType = (k: #NatType) => 0;".to_string(),
            "other",
            Some(&undeclared as Refused<'_>),
        ),
        (
            "another inhabitant",
            "f",
            a_loop_stating("#NatType", "() => (k: #NatType) => 0"),
            "f",
            None,
        ),
        (
            "a definition after it",
            "f",
            a_loop_stating("#NatType", "() => /later"),
            "f",
            Some(&later),
        ),
        (
            "an inhabitant that is none",
            "f",
            a_loop_stating("#NatType", "() => (k: #NatType) => true"),
            "f",
            Some(&|error: &Error| matches!(error, Error::Mismatch { .. })),
        ),
    ] {
        let edited = replaced(&baseline, replaced_name, declared_item(&item, name));
        let rechecked = walked_over(&edited, &baseline, &certification);
        match refused {
            None => assert_eq!(rechecked.refusals(), Vec::new(), "{told}"),
            Some(refused) => assert!(
                refuses(rechecked.refusals(), Some("f"), refused),
                "{told}: {:?}",
                rechecked.refusals()
            ),
        }
    }
}

/// `/Decided(b)`, the equation of `b` with `true`, as the library states that a decision holds, and two claims on it at `decision`: `/proof`, the constructor of the equation at `true`; and `/empty`, a match on a proof of it with no arm, into a number.
fn asked_of_a_decided_equation(decision: &str) -> Vec<Refusal> {
    text_refusals(&fill!(
        r#"
induct /Eq(A: Type): (x: A, y: A) -> pub Prop
| refl(z: A): (z, z)
end

def /Decided: (b: #BoolType) -> Prop =
    (b: #BoolType) => #{node = InductType} /Eq(#BoolType)(b, true);

def /proof: /Decided(${decision}) =
    #{node = Variant} /Eq/refl(@#BoolType, true);

def /empty: (h: /Decided(${decision})) -> #NatType =
    (h: /Decided(${decision})) =>
        #{goal = #NatType, cases = {family = /Eq, stated = #{node = InductType} /Eq(#BoolType)(${decision}, true)}} match h end;
"#,
        decision
    ))
}

// Where the decision is `false` the equation is as empty as a family with no case, though it has a constructor in name: `refl` is no proof of it, and a match on one owes no arm. Where it is `true`, `refl` proves it, and the match owes `refl` its arm. One decided by computing it answers as the value it computes to.
#[test]
fn a_decided_equation_has_a_proof_where_its_decision_is_true_and_nowhere_else() {
    for decision in ["false", "#NatLe(3, 2)"] {
        let verdicts = asked_of_a_decided_equation(decision);
        assert!(
            verdicts.len() == 1
                && refuses(&verdicts, Some("proof"), |error| matches!(
                    error,
                    Error::Mismatch { .. }
                )),
            "{decision}: {verdicts:?}"
        );
    }

    for decision in ["true", "#NatLe(2, 3)"] {
        let verdicts = asked_of_a_decided_equation(decision);
        assert!(
            verdicts.len() == 1
                && refuses(&verdicts, Some("empty"), |error| matches!(
                    error,
                    Error::MissingArm { family, .. } if *family == global("Eq")
                )),
            "{decision}: {verdicts:?}"
        );
    }
}
