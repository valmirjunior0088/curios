//! What the search for a value costs.

use {super::*, crate::test_support::*, curios_common::test_support::*};

/// The units the search spends finding a value of `/Pair(…/Pair(#NatType, ${inner})…, ${inner})`, nested `depth` deep and written under `binders`.
fn spent(binders: &str, inner: &str, depth: usize) -> u64 {
    let mut certifier = Certifier::new(1_000_000, SYNTAX);
    declared(
        &mut certifier,
        "#{polarities = [Strict, Strict]}\nstruct /Pair(A: Type, B: Type): pub Type {\n    first: A,\n    second: B,\n}",
    );
    let nested = [
        "#{node = StructType} /Pair(".repeat(depth),
        "#NatType".to_string(),
        format!(", {inner})").repeat(depth),
    ]
    .concat();
    let [type_] = under(&mut certifier, binders, &format!("{nested},"));
    let before = certifier.consumed().units();
    let found = witness(&mut certifier, &type_).expect("the search ends");
    assert!(found.is_some(), "a value is built");

    certifier.consumed().units() - before
}

/// Each layer of a value is typed once in the search that builds it, so a structure nested twice as deep costs the search about twice the units, where typing every layer again at each layer above it would cost four times. So it does where a given is tried and refused between two layers, `n` for a value of `A`: what the search typed before the refusal stands.
#[test]
fn a_value_nested_twice_as_deep_costs_the_search_about_twice() {
    for (binders, inner) in [
        ("z: #NatType", "#NatType"),
        ("A: Type, x: A, n: #NatType", "A"),
    ] {
        let (shallow, deep) = (spent(binders, inner, 100), spent(binders, inner, 200));

        assert!(
            deep < 3 * shallow,
            "under `{binders}`: {shallow} units, then {deep}"
        );
    }
}
