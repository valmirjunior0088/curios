//! A `foreign` is a name with a type and nothing it unfolds to. What keeps one from proving anything is that it answers a description, whatever it says it answers; and every check of what a declaration states is asked of one, which holds neither a definition nor an entry and so stands in none of the walks written for those.

use {super::test_support::*, crate::*, curios_common::fill, curios_core::Totality};

/// `False`, `/gone`, which answers whatever its caller names, as a program's `-> Never` is typed, and `/held`, a call of it at `False` claimed to be `claimed`.
fn a_call_answering_false(claimed: &str) -> Vec<Refusal> {
    text_refusals(&fill!(
        r#"
induct /False: pub Prop
end

foreign /gone(@A: Prop) -> A;

let /held: ${claimed} =
    /gone(@#{node = InductType} /False());
"#,
        claimed
    ))
}

// A declaration states what a call answers and not its type, so a call at `False` is a description of a proof of it, which nothing eliminates, and is no proof of it. That one answers anything else is written nowhere, so no rule refuses it.
#[test]
fn a_call_of_a_foreign_is_a_description_and_no_proof() {
    assert_eq!(
        a_call_answering_false("#IoType(#{node = InductType} /False())"),
        Vec::new()
    );

    let verdicts = a_call_answering_false("#{node = InductType} /False()");
    assert!(
        refuses(&verdicts, Some("held"), |error| matches!(
            error,
            Error::Mismatch { .. }
        )),
        "the certifier let a `foreign` inhabit a proposition: {verdicts:?}"
    );
}

// What keeps a declaration from being an axiom is representational rather than a check: it states what a call answers, and its type is made of that, so whatever it answers, `False` among them, the type the certifier reads ends in an `Io` of it.
#[test]
fn whatever_a_foreign_answers_its_type_ends_in_a_description_of_it() {
    for answer in [
        "#NatType",
        "#{node = InductType} /False()",
        "(#NatType) -> #{node = InductType} /False()",
        "{}",
    ] {
        let claiming = |claimed: &str| {
            text_refusals(&fill!(
                r#"
induct /False: pub Prop
end

foreign /f() -> ${answer};

let /held: ${claimed} =
    /f();
"#,
                answer,
                claimed
            ))
        };

        assert_eq!(
            claiming(&format!("#IoType({answer})")),
            Vec::new(),
            "{answer}"
        );
        let verdicts = claiming(answer);
        assert!(
            refuses(&verdicts, Some("held"), |error| matches!(
                error,
                Error::Mismatch { .. }
            )),
            "{answer}: {verdicts:?}"
        );
    }
}

// What a call takes and what it answers are types, each judged where it stands.
#[test]
fn a_foreign_states_types_alone() {
    for signature in ["(n: 0) -> #NatType", "(#NatType) -> 0"] {
        let verdicts = text_refusals(&fill!("foreign /f${signature};", signature));
        assert!(
            refuses(&verdicts, Some("f"), |_| true),
            "{signature}: {verdicts:?}"
        );
    }
}

// The constraints of a scheme are assumed while a declaration is judged, and assumed they prove any relation of levels where none satisfies them.
#[test]
fn a_foreign_under_a_scheme_nothing_satisfies_is_refused() {
    let constrained = |constraint: &str| {
        text_refusals(&fill!(
            "#{universe_context = {parameter_count = 1, constraints = [${constraint}]}}\nforeign /f(#NatType) -> #NatType;",
            constraint
        ))
    };

    assert_eq!(constrained("u <= u"), Vec::new());
    assert_eq!(
        constrained("u + 1 <= u"),
        [Refusal {
            name: Some(global("f")),
            error: Error::UnsatisfiableUniverses,
        }]
    );
}

// A level its scheme does not bind is one an occurrence states nothing of, so it would be read at the scheme of whatever unfolds or types a call.
#[test]
fn a_foreign_naming_a_level_its_scheme_does_not_bind_is_refused() {
    let levelled = |scheme: &str| {
        text_refusals(&fill!(
            "${scheme}foreign /f(@A: #{level = u} Type) -> A;",
            scheme
        ))
    };

    assert_eq!(
        levelled("#{universe_context = {parameter_count = 1}}\n"),
        Vec::new()
    );
    assert_eq!(
        levelled(""),
        [Refusal {
            name: Some(global("f")),
            error: Error::UnclosedUniverses,
        }]
    );
}

/// `/loop`, which does not descend, `/At`, a family over a number, and `/asked`, which answers a value of `/At` at `index`.
const ASKED: &str = r#"
#{rec = /loop}
let /loop: (n: #NatType) -> #NatType =
    (n: #NatType) => /loop(n);

induct /At: (n: #NatType) -> pub Type
end

foreign /asked() -> #{node = InductType} /At()(${index});
"#;

// A call returns, so a `foreign` is total whatever its host does, and one whose type names a definition not known to terminate is as total as the definition: what a proof reaches is asked of the name.
#[test]
fn a_foreign_is_as_total_as_what_its_type_names() {
    for (index, totality) in [("0", Totality::Total), ("/loop(0)", Totality::Partial)] {
        let certified = text_certified(&fill!(ASKED, index));

        assert_eq!(certified.refusals(), Vec::new(), "{index}");
        assert_eq!(
            certified.certification().totality(&global("asked")),
            Some(totality),
            "{index}"
        );
    }
}
