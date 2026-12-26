//! A recursion not shown to end answers a type of which the certifier builds a value, typed by its own check: what it builds one of, and what it refuses for building none. Beside it a decided equation, which has a value where its decision is `true` and nowhere else, whichever way one is asked for.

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

#{rec = /loop}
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
                Error::NoValue { member, .. } if *member == global("loop")
            )),
            "{answer}: {verdicts:?}"
        );
    }
}

/// `/Decided(b)`, the equation of `b` with `true`, as the library states that a decision holds, and three claims on it at `decision`: `/loop`, a recursion answering a proof of it that does not descend; `/proof`, the constructor of the equation at `true`; and `/empty`, a match on a proof of it with no arm, into a number.
fn asked_of_a_decided_equation(decision: &str) -> Vec<Refusal> {
    text_refusals(&fill!(
        r#"
induct /Eq(A: Type): (x: A, y: A) -> pub Prop
| refl(z: A): (z, z)
end

let /Decided: (b: #BoolType) -> Prop =
    (b: #BoolType) => #{node = InductType} /Eq(#BoolType)(b, true);

#{rec = /loop}
let /loop: (k: #NatType) -> /Decided(${decision}) =
    (k: #NatType) => /loop(k);

let /proof: /Decided(${decision}) =
    #{node = Variant} /Eq/refl(@#BoolType, true);

let /empty: (h: /Decided(${decision})) -> #NatType =
    (h: /Decided(${decision})) =>
        #{goal = #NatType, cases = {family = /Eq, stated = #{node = InductType} /Eq(#BoolType)(${decision}, true)}} match h end;
"#,
        decision
    ))
}

// Where the decision is `false` the equation is as empty as a family with no case, though it has a constructor in name: no value of it is built, `refl` is no proof of it, and a match on one owes no arm. Where it is `true` a value is built, so the recursion is refused for the proof it is, which no recursion not known to end may be, and not for having no value; `refl` proves it, and the match owes `refl` its arm. One decided by computing it answers as the value it computes to.
#[test]
fn a_decided_equation_has_a_value_where_its_decision_is_true_and_nowhere_else() {
    for decision in ["false", "#NatLe(3, 2)"] {
        let verdicts = asked_of_a_decided_equation(decision);
        assert!(
            verdicts.len() == 2
                && refuses(&verdicts, Some("loop"), |error| matches!(
                    error,
                    Error::NoValue { member, .. } if *member == global("loop")
                ))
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
            verdicts.len() == 2
                && refuses(&verdicts, Some("loop"), |error| matches!(
                    error,
                    Error::NotTotal { reached, .. } if *reached == global("loop")
                ))
                && refuses(&verdicts, Some("empty"), |error| matches!(
                    error,
                    Error::MissingArm { family, .. } if *family == global("Eq")
                )),
            "{decision}: {verdicts:?}"
        );
    }
}
