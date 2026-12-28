//! Structural conversion: reflexivity, beta and delta, intrinsic congruence and the carriers' readers, plicity and marks, and universe levels.

use {
    crate::certifier::convert::test_support::*,
    crate::{test_support::*, *},
    curios_analysis::By,
    curios_common::fill,
};

#[test]
fn a_term_converts_with_itself() {
    let mut certifier = certifier();
    let [x, again] = terms("(x, x)");

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &x, &again),
        Ok(true)
    );
}

/// Two indices no scope binds name no binders, so neither is the other: conversion answers them apart rather than aborting on either.
#[test]
fn two_bound_indices_are_apart_rather_than_aborted_on() {
    let mut certifier = certifier();

    assert_eq!(
        convert(
            &mut certifier,
            &term("Type"),
            &term("#{binding = Bound(0)} _"),
            &term("#{binding = Bound(1)} _")
        ),
        Ok(false),
    );
}

#[test]
fn distinct_literals_do_not_convert() {
    let mut certifier = certifier();

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &term("1"), &term("2")),
        Ok(false)
    );
}

/// A product of a successor is a sum by its step, `2 * x` and `x + x`, and `x * 2` is a sum by a law, which conversion does not take. A successor against nought clashes.
#[test]
fn a_product_of_a_literal_is_the_sum_it_steps_to_and_a_successor_is_no_nought() {
    let mut certifier = certifier();
    let nat = term("#NatType");
    let [sum, scaled, scaling, stuck] =
        terms("(#NatAdd(x, x), #NatMul(2, x), #NatMul(x, 2), #NatAdd(x, 1))");

    assert_eq!(convert(&mut certifier, &nat, &sum, &scaled), Ok(true));
    assert_eq!(convert(&mut certifier, &nat, &scaled, &sum), Ok(true));
    assert_eq!(convert(&mut certifier, &nat, &sum, &scaling), Ok(false));
    assert_eq!(convert(&mut certifier, &nat, &stuck, &term("0")), Ok(false));
}

/// Conversion is up to computation, so a redex converts with its value.
#[test]
fn beta_equal_terms_convert() {
    let mut certifier = certifier();

    assert_eq!(
        convert(
            &mut certifier,
            &term("#NatType"),
            &term("((x: #NatType) => x)(4)"),
            &term("4")
        ),
        Ok(true)
    );
}

#[test]
fn a_definition_converts_with_its_value() {
    let mut certifier = certifier();
    declared(&mut certifier, "def /f: #NatType = 3;");

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &term("/f"), &term("3")),
        Ok(true),
    );
}

/// An intrinsic is congruent when it is the same operation on convertible operands — decided generically, so no operation can be omitted from the rule.
///
/// `m` is defined as a local no binder binds, which two texts name as one local by stating it.
#[test]
fn an_intrinsic_is_congruent_in_its_operands() {
    let mut certifier = certifier();
    declared(&mut certifier, "def /m: #NatType = #{binding = Free(7)} n;");
    let [left, right] = terms("(#NatMul(#{binding = Free(7)} n, 3), #NatMul(/m, 3))");

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &left, &right),
        Ok(true)
    );
}

#[test]
fn different_operations_do_not_convert() {
    let mut certifier = certifier();
    let [add, mul] = terms("(#NatAdd(n, 3), #NatMul(n, 3))");

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &add, &mul),
        Ok(false)
    );
}

/// Two stuck operations of one kind that no constructor decides are compared operand by operand, and are apart where an operand is.
#[test]
fn two_stuck_operations_on_different_operands_do_not_convert() {
    let mut certifier = certifier();
    let [left, right] = terms("(#NatSub(n, k), #NatSub(m, k))");

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &left, &right),
        Ok(false)
    );
}

/// No operation converts with its operands exchanged. That a sum's and a product's stand in either order is a law of theirs, `Nat/add/comm` and `Nat/mul/comm`, and a chain that took either as a step would be a theory; a difference's do not, `a - b` and `b - a` parting at `a := 5`, `b := 3`. The control is each beside itself respelled, whose operands convert each in its place. `tests::rules`'s twin shares the name.
#[test]
fn an_operation_does_not_convert_with_its_operands_exchanged() {
    let mut certifier = certifier();
    let nat = term("#NatType");

    for operation in ["#NatAdd", "#NatMul", "#NatSub"] {
        let [written, exchanged, respelled] = terms(&fill!(
            "(${operation}(a, b), ${operation}(b, a), ((x: #NatType) => ${operation}(x, b))(a))",
            operation
        ));

        assert_eq!(
            convert(&mut certifier, &nat, &written, &exchanged),
            Ok(false),
            "{operation}"
        );
        assert_eq!(
            convert(&mut certifier, &nat, &written, &respelled),
            Ok(true),
            "{operation}"
        );
    }
}

/// The free-monoid peel is what decides `n + 2 ≡ m + 2` by comparing `n` with `m` rather than comparing two opaque symbolic sums.
#[test]
fn a_shared_successor_floor_is_peeled_before_comparing() {
    let mut certifier = certifier();
    let nat = term("#NatType");
    let [left, right, same] = terms("(#NatAdd(n, 2), #NatAdd(m, 2), #NatAdd(n, 2))");

    // Distinct symbolic bases: the peel exposes the real disagreement.
    assert_eq!(convert(&mut certifier, &nat, &left, &right), Ok(false));

    // The same base: equal after the shared floor comes off.
    assert_eq!(convert(&mut certifier, &nat, &left, &same), Ok(true));
}

/// A concatenation computes on its first operand, so one standing last is read after the operands before it and is the flat spelling, past heads apart as they stand that conversion holds one, a call at `n + m` and one at a call that comes to it. One standing first is no part of the flat run: its regrouping is `/std`'s `List/concat/assoc`, and no step. `curios_elab`'s twin shares the name.
#[test]
fn a_concatenation_standing_last_converts_with_its_flat_spelling_past_unlike_heads() {
    let mut certifier = certifier();
    let [last, first, flat] = terms(
        "(#ListConcat(#NatType, [g(#NatAdd(n, m)), #ListConcat(#NatType, [t, #List(#NatType, [h])])]), #ListConcat(#NatType, [#ListConcat(#NatType, [g(#NatAdd(n, m)), t]), #List(#NatType, [h])]), #ListConcat(#NatType, [g(((x: #NatType) => #NatAdd(x, m))(n)), t, #List(#NatType, [h])]))",
    );

    assert_eq!(
        convert_by(&mut certifier, &By::Lookup, &last, &flat),
        Ok(true)
    );
    assert_eq!(
        convert_by(&mut certifier, &By::Lookup, &first, &flat),
        Ok(false)
    );
}

/// Plicity is part of a function type's identity: `(A) -> A` and `(@A) -> A` have different calling conventions, and conflating them would let a value be applied through the wrong one.
#[test]
fn plicity_distinguishes_two_function_types() {
    let mut certifier = certifier();

    assert_eq!(
        convert(
            &mut certifier,
            &term("Type"),
            &term("(a: #NatType) -> #NatType"),
            &term("(@a: #NatType) -> #NatType")
        ),
        Ok(false),
    );
}

/// Plicity is part of a function's identity, a literal's as a type's: two literals under one mark whose bodies differ by a β-step are one function, and two apart in a mark are two. Asked where no type directs the comparison, as a stuck match's arms are compared, where η contracting the second literal across its mark would hold the first pair apart. The elaborator's twin keeps the name.
#[test]
fn plicity_distinguishes_two_function_literals() {
    let mut certifier = certifier();
    let untyped = By::Lookup;
    let identity = term("(@n: #NatType) => n");

    assert_eq!(
        convert_by(
            &mut certifier,
            &untyped,
            &identity,
            &term("(@n: #NatType) => ((x: #NatType) => x)(n)")
        ),
        Ok(true),
    );
    assert_eq!(
        convert_by(
            &mut certifier,
            &untyped,
            &identity,
            &term("(n: #NatType) => n")
        ),
        Ok(false),
    );
}

/// Two universes convert only at the same level. Cumulativity is a *subtyping* rule and belongs to checking, not here: conversion is symmetric and levels are not.
#[test]
fn universes_convert_only_at_the_same_level() {
    let mut certifier = certifier();
    let zero = term("Type");
    let one = term("#{level = 1} Type");

    assert_eq!(convert(&mut certifier, &zero, &zero, &zero), Ok(true));
    assert_eq!(convert(&mut certifier, &zero, &zero, &one), Ok(false));
}

/// A metavariable is elaboration-only syntax, and conversion refuses it rather than comparing ids — the exclusion is the certifier's own, not an inherited guarantee of the zonk traversal. Reflexivity is the one admitted case (the syntactic fast path, sound because it decides nothing about the unknown); any comparison that would have to *look* at a metavariable refuses.
#[test]
fn a_metavariable_does_not_convert_with_anything_else() {
    let mut certifier = certifier();
    let untyped = By::Lookup;
    let left = term("#{id = 0, origin = Hole} ?");

    assert!(matches!(
        convert_by(
            &mut certifier,
            &untyped,
            &left,
            &term("#{id = 1, origin = Hole} ?")
        ),
        Err(Error::NotCore(_)),
    ));
    assert!(matches!(
        convert_by(&mut certifier, &untyped, &left, &term("0")),
        Err(Error::NotCore(_)),
    ));
}

/// A `Bool` connective steps as its definition does, a match on its first operand, and stands as written where that operand is stuck: absorption's shape is apart from the bare term it equals at every assignment, a law of `/std`'s, and a disjunction whose first operand is `false` is its second. The elaborator's twin shares the name.
#[test]
fn a_bool_tree_converts_with_the_bare_term_only_where_its_definition_steps_to_it() {
    let mut certifier = certifier();
    let bool_type = term("#BoolType");
    let [absorbed, b, stepped] = terms(&fill!(
        "(${absorbed}, b, ${stepped})",
        absorbed = or("b", &and("b", "c")),
        stepped = or("false", "b")
    ));

    assert_eq!(
        convert(&mut certifier, &bool_type, &absorbed, &b),
        Ok(false)
    );
    assert_eq!(
        convert(&mut certifier, &bool_type, &b, &absorbed),
        Ok(false)
    );
    assert_eq!(convert(&mut certifier, &bool_type, &stepped, &b), Ok(true));
}

/// A connective is one with another term only where its definition steps it to that term: `a && b` and `a || b` part at `a := true`, `b := false`, and a conjunction against its operands swapped, which agree everywhere, is apart too, commutativity being `/std`'s to prove. The control is a conjunction whose first operand is `true`, which is its second. `tests::rules`'s twin shares the name.
#[test]
fn a_conjunction_does_not_convert_with_the_disjunction_of_its_operands() {
    let mut certifier = certifier();
    let bool_type = term("#BoolType");
    let [and, swapped, or, stepped, b] = terms(&fill!(
        "(${conjunction}, ${swapped}, ${disjunction}, ${stepped}, b)",
        conjunction = and("a", "b"),
        swapped = and("b", "a"),
        disjunction = or("a", "b"),
        stepped = and("true", "b")
    ));

    assert_eq!(convert(&mut certifier, &bool_type, &and, &or), Ok(false));
    assert_eq!(
        convert(&mut certifier, &bool_type, &and, &swapped),
        Ok(false)
    );
    assert_eq!(convert(&mut certifier, &bool_type, &stepped, &b), Ok(true));
}

/// Two applications of one `Nat`-valued operation are one number where conversion holds their operands one: `len(n<0>)` and `len(n<1>)` are two, their instances decided apart, and `len(n<0>)` is one with itself. The control is two different operands at one instance, which stay apart. The elaborator's twin of this proposition shares the name.
#[test]
fn one_operation_is_one_number_where_conversion_holds_its_operands_one() {
    let mut certifier = certifier();
    let nat = term("#NatType");
    let length = |operand: &str, level: u32| {
        term(&fill!(
            "#BytesLen(#{universes = {levels = [${level}]}} /${operand})",
            level,
            operand
        ))
    };

    assert_eq!(
        convert(&mut certifier, &nat, &length("n", 0), &length("n", 1)),
        Ok(false)
    );
    assert_eq!(
        convert(&mut certifier, &nat, &length("n", 0), &length("n", 0)),
        Ok(true)
    );
    assert_eq!(
        convert(&mut certifier, &nat, &length("n", 0), &length("m", 0)),
        Ok(false)
    );
}

/// Two spines of one head converge by their arguments alone. A written mark is held to its parameter's where the application is typed, so two well-typed spines of one head cannot differ in one, and conversion reads none. Put to both checkers under this name.
#[test]
fn applications_differing_in_a_mark_alone_convert() {
    let mut certifier = certifier();
    let [plain, marked] = under(
        &mut certifier,
        "f: (x: #NatType) -> #NatType",
        "f(1), f(@1)",
    );

    assert_eq!(
        convert(&mut certifier, &term("#NatType"), &plain, &marked),
        Ok(true)
    );
}
