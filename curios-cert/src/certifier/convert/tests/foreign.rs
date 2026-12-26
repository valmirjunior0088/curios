//! Two calls of a `foreign`: a call is its declaration and its operands, and nothing else holds two apart or one.

use {
    crate::certifier::convert::test_support::*,
    crate::{test_support::*, *},
};

/// Two calls of one declaration convert where their operands do, whatever reduction has made of the two sides; and two calls of two declarations of one type are apart whatever they are handed, neither unfolding to anything.
#[test]
fn two_calls_of_a_foreign_convert_by_their_declaration_and_their_operands() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "foreign /probe(#NatType) -> #NatType;\nforeign /other(#NatType) -> #NatType;",
    );
    let calls = term("(/probe(x), /probe(((n: #NatType) => n)(x)), /other(x))");
    let [call, respelled, other] = <[_; 3]>::try_from(components(&calls)).expect("three calls");
    let io = term("#IoType(#NatType)");

    assert_eq!(convert(&mut certifier, &io, &call, &respelled), Ok(true));
    assert_eq!(convert(&mut certifier, &io, &call, &other), Ok(false));
}
