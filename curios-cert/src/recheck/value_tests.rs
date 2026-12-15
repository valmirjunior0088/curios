//! A recursion not shown to end answers a type of which the certifier builds a value, typed by its own check: what it builds one of, and what it refuses for building none.

use {super::test_support::*, crate::*, curios_common::fill};

/// `/E`, a family with no case, `/S`, a family whose one case holds a function answering an `/S`, and `/loop`, a recursion of one member that does not descend, answering `answer` past its natural. The term the module closes with proves `True`, which is no `False`, so it is refused whatever `/loop` is.
fn a_loop_answering(answer: &str) -> Vec<Refusal> {
    core_text_refusals(&fill!(
        r#"${PROPOSITIONS}
induct /E: pub Type
end

induct /S: pub Type
| more(rest: (u: {}) -> #{node = InductType} /S())
end

#{node = Rec}
let /loop : (k: #NatType) -> ${answer} =
    (k: #NatType) => /loop(k);
/std/Bool/True/qed()
"#,
        PROPOSITIONS,
        answer
    ))
}

#[test]
fn a_recursion_answering_a_type_of_which_a_value_is_built_is_accepted() {
    for answer in [
        "#NatType",
        "#BoolType",
        "#ListType(#{node = InductType} /E())",
        "(e: #{node = InductType} /E()) -> #{node = InductType} /E()",
        "#IoType(#{node = InductType} /E())",
    ] {
        let verdicts = a_loop_answering(answer);
        assert!(
            verdicts.iter().all(|verdict| verdict.name.is_none()),
            "{answer}: {verdicts:?}"
        );
    }
}

#[test]
fn a_recursion_answering_a_type_of_which_no_value_is_built_is_refused_by_its_name() {
    for answer in [
        "#{node = InductType} /E()",
        "#{node = InductType} /S()",
        "(n: #NatType) -> #{node = InductType} /E()",
    ] {
        let verdicts = a_loop_answering(answer);
        assert!(
            refuses(&verdicts, Some("loop"), |error| matches!(
                error,
                Error::NoValue { member: Some(member), .. } if *member == global("loop")
            )),
            "{answer}: {verdicts:?}"
        );
    }
}
