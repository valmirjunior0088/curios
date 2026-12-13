//! Values apart in a level or a sort: each step of a chain through two instances and its ends, compared alone, inside a sum and inside a sum at `0`, are one where conversion holds them one and nowhere else.

use {
    crate::certifier::convert::test_support::*,
    crate::{test_support::*, *},
    curios_common::fill,
};

/// `tt` and `ff`, `(A: Sort, x: A, y: A) -> A`, giving back their first and their second; `Same(A)(x, y)`, a proposition over two values of a type of any sort; and `says(p) = Same(p, tt)`, each at one level parameter and one sort parameter.
const SORTS: &str = r#"
#{universe_context = {parameter_count = 1, quality_count = 1}}
induct /Same(A: #{level = u} Sort): (A, A) -> pub #{level = u} Prop
| same(@z: A): (z, z)
end

#{universe_context = {parameter_count = 1, quality_count = 1}}
let /tt: (A: #{level = u} Sort, x: A, y: A) -> A =
    (A: #{level = u} Sort, x: A, y: A) => x;

#{universe_context = {parameter_count = 1, quality_count = 1}}
let /ff: (A: #{level = u} Sort, x: A, y: A) -> A =
    (A: #{level = u} Sort, x: A, y: A) => y;

#{universe_context = {parameter_count = 1, quality_count = 1}}
let /says: (p: (A: #{level = u} Sort, x: A, y: A) -> A) -> #{level = u + 1} Prop =
    (p: (A: #{level = u} Sort, x: A, y: A) -> A) =>
        #{node = InductType, universes = {levels = [u + 1], qualities = [Param(0)]}}
        /Same((A2: #{level = u} Sort, x2: A2, y2: A2) -> A2)(
            p,
            #{universes = {levels = [u], qualities = [Param(0)]}} /tt);
"#;

/// `Univ.{u}: Type 2 = Type u`, where `u <= 1`.
const LEVELS: &str = r#"
#{universe_context = {parameter_count = 1, constraints = [u <= 1]}}
let /Univ: #{level = 2} Type = #{level = u} Type;
"#;

/// Where a pair is compared: alone, as a sum's operand beside `x`, and as one beside `0`.
const PLACES: [&str; 3] = ["${side}", "#NatAdd(${side}, x)", "#NatAdd(${side}, 0)"];

/// Whether `this` and `that`, two numbers over the locals `binders` writes, are one number to the certifier at each of [`PLACES`].
fn one_number(certifier: &mut Certifier, binders: &str, this: &str, that: &str) -> [bool; 3] {
    PLACES.map(|place| {
        let [this, that] = under(
            certifier,
            binders,
            &fill!(
                "(${this}, ${that})",
                this = fill!(place, side = this),
                that = fill!(place, side = that)
            ),
        );

        convert(certifier, &term("#NatType"), &this, &that).expect("a verdict within the budget")
    })
}

/// The chain through two sorts: `g(says(tt))` at `Type`, the same at `Prop`, `g(says(ff))` at `Prop`, and the same at `Type`. The middle step is one number, `tt` and `ff` being proofs at `Prop`; the steps across a sort and the ends are not, alone or inside a sum, where a reader that left the sorts out held every step one and conversion refused the ends. The elaborator's twin of this proposition shares the name.
#[test]
fn a_chain_through_two_sorts_holds_its_one_true_step_and_refuses_the_rest() {
    let mut certifier = certifier();
    declared(&mut certifier, SORTS);
    let said = |quality: &str, which: &str| {
        fill!(
            "g((#{universes = {levels = [0], qualities = [${quality}]}} /says)(#{universes = {levels = [0], qualities = [${quality}]}} /${which}))",
            quality,
            which
        )
    };
    let binders = "g: (#{level = 1} Prop) -> #NatType, x: #NatType";

    for (this, that, one) in [
        (said("Type", "tt"), said("Prop", "tt"), false),
        (said("Prop", "tt"), said("Prop", "ff"), true),
        (said("Prop", "ff"), said("Type", "ff"), false),
        (said("Type", "tt"), said("Type", "ff"), false),
    ] {
        assert_eq!(
            one_number(&mut certifier, binders, &this, &that),
            [one; 3],
            "{this} against {that}"
        );
    }
}

/// The chain through two levels: `g(Univ)` at `0`, the same at `1`, and `g(Type 1)`. The second step is one number, `Univ` at `1` being `Type 1`; the first and the ends are not, alone or inside a sum, where a reader that left the levels out held both steps one and conversion refused the ends. The elaborator's twin of this proposition shares the name.
#[test]
fn a_chain_through_two_levels_holds_its_one_true_step_and_refuses_the_rest() {
    let mut certifier = certifier();
    declared(&mut certifier, LEVELS);
    let univ = |level: u32| fill!("g(#{universes = {levels = [${level}]}} /Univ)", level);
    let lifted = "g(#{level = 1} Type)".to_string();
    let binders = "g: (#{level = 2} Type) -> #NatType, x: #NatType";

    for (this, that, one) in [
        (univ(0), univ(1), false),
        (univ(1), lifted.clone(), true),
        (univ(0), lifted, false),
    ] {
        assert_eq!(
            one_number(&mut certifier, binders, &this, &that),
            [one; 3],
            "{this} against {that}"
        );
    }
}

/// `k`, `(x: (A: Sort, a: A) -> A, n: Nat) -> Nat`, over a value whose type's sort its caller chooses, recursive on its count so that a call of it stays stuck.
const AT_TWO_SORTS: &str = r#"
#{node = Rec, descends = true, universe_context = {parameter_count = 1, quality_count = 1}}
let /k: (x: (A: #{level = u} Sort, a: A) -> A, n: #NatType) -> #NatType =
    (x: (A: #{level = u} Sort, a: A) -> A, n: #NatType) =>
        #{goal = #NatType}
        match n
        | 0 => 0
        | m + 1 => (#{universes = {levels = [u], qualities = [Param(0)]}} /k)(x, m)
        end;
"#;

/// Two stuck calls whose heads differ in a sort are apart, where their arguments compared alone would be one: `k` over a lambda at `Type` and over a proof at `Prop` are not one, alone or inside a sum, while the two commuted in a sum are. Conversion holds a literal to the former of the other side's type (`own_type`), and at a proposition any two proofs are one, so read at the proof's type the lambda is one with it, and compared apart from their heads the two calls would be one; compared whole, each is taken at its own sort, where the two are apart. A `k` that discards its recursion unfolds both calls to one value, which conversion rightly holds one. The elaborator's twin of this proposition shares the name.
#[test]
fn two_calls_whose_heads_differ_in_a_sort_are_apart_a_lambda_against_a_proof() {
    let mut certifier = certifier();
    declared(&mut certifier, AT_TWO_SORTS);
    let binders = "p: (A: #{level = 0} Prop, a: A) -> A, n: #NatType, x: #NatType";
    let lambda = "(#{universes = {levels = [0], qualities = [Type]}} /k)((A2: #{level = 0} Type, a2: A2) => a2, n)";
    let proof = "(#{universes = {levels = [0], qualities = [Prop]}} /k)(p, n)";

    assert_eq!(
        one_number(&mut certifier, binders, lambda, proof),
        [false; 3]
    );
    assert_eq!(
        one_number(
            &mut certifier,
            binders,
            &fill!("#NatAdd(${lambda}, ${proof})", lambda, proof),
            &fill!("#NatAdd(${proof}, ${lambda})", lambda, proof)
        ),
        [true; 3]
    );
}
