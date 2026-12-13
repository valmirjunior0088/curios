//! Eta at a function, a pair and a type with no field or one inhabitant — by the goal's type, and by a literal where no type directs it.

use {
    crate::certifier::convert::test_support::*,
    crate::{test_support::*, *},
    curios_analysis::By,
    curios_common::{Qualifier, fill},
    curios_core::{Global, Polarity, Term},
};

/// Eta at a function type: `f` and `(x) => f(x)` are the same function, and neither side has to be written in the other's shape for conversion to see it.
#[test]
fn eta_makes_a_function_converge_with_its_expansion() {
    let mut certifier = certifier();
    let [f, expanded] = terms("(f, (x: #NatType) => f(x))");

    assert_eq!(
        convert(
            &mut certifier,
            &term("(x: #NatType) -> #NatType"),
            &f,
            &expanded
        ),
        Ok(true),
    );
}

/// Eta at a Σ type: `p` and `(p.0, p.1)` are the same pair.
#[test]
fn eta_makes_a_pair_converge_with_its_projections() {
    let mut certifier = certifier();
    let [p, expanded] = terms("(p, (p.0, p.1))");

    assert_eq!(
        convert(
            &mut certifier,
            &term("{a: #NatType, b: #NatType}"),
            &p,
            &expanded
        ),
        Ok(true),
    );
}

/// Eta by the lambda, where the position gives no type, as in a stuck elimination's arm: a lambda converges with the neutral it expands, both applied to one binder at the type a lookup gives the neutral. The lambda is no forwarder, `(x) => f(x + 0)`, so `whnf` does not contract it and the rule is what decides. The near miss drops the binder and is refused: the rule compares the body.
///
/// Mutation-checked: with no literal compared at a looked-up type the first two are refused.
#[test]
fn eta_by_the_lambda_converges_a_function_with_a_neutral_at_no_type() {
    let mut certifier = certifier();
    let [neutral, past_a_fold, dropped] = under(
        &mut certifier,
        "f: (x: #NatType) -> #NatType",
        "f, (x: #NatType) => f(#NatAdd(x, 0)), (x: #NatType) => f(0)",
    );
    let untyped = By::Lookup;

    assert_eq!(
        convert_by(&mut certifier, &untyped, &past_a_fold, &neutral),
        Ok(true)
    );
    assert_eq!(
        convert_by(&mut certifier, &untyped, &neutral, &past_a_fold),
        Ok(true)
    );
    assert_eq!(
        convert_by(&mut certifier, &untyped, &dropped, &neutral),
        Ok(false)
    );
}

/// Eta by the literal at a record, where the position gives no type: a tuple literal converges with the variable it projects, at the type a lookup gives the variable, and one with its components swapped does not.
///
/// Mutation-checked: with no literal compared at a looked-up type the first two are refused.
#[test]
fn eta_by_the_literal_converges_a_pair_with_a_neutral_at_no_type() {
    let mut certifier = certifier();
    let [neutral, expansion, swapped] = under(
        &mut certifier,
        "p: {a: #NatType, b: #NatType}",
        "p, (p.0, p.1), (p.1, p.0)",
    );
    let untyped = By::Lookup;

    assert_eq!(
        convert_by(&mut certifier, &untyped, &expansion, &neutral),
        Ok(true)
    );
    assert_eq!(
        convert_by(&mut certifier, &untyped, &neutral, &expansion),
        Ok(true)
    );
    assert_eq!(
        convert_by(&mut certifier, &untyped, &swapped, &neutral),
        Ok(false)
    );
}

/// `{}` has one inhabitant, so the unit literal and a variable at it are one: at the goal's type, and where the position gives none, at the type a lookup gives the variable. A word nothing types is at no type there, and a literal with no field, whose walk would compare nothing, is not taken for it.
///
/// Mutation-checked: with no literal compared at a looked-up type the second is refused, and with a tuple literal's eta taken by its shape the last is accepted.
#[test]
fn the_unit_literal_converges_with_a_neutral_a_lookup_types() {
    let mut certifier = certifier();
    let [neutral, unit, nothing_types] = under(&mut certifier, "u: {}", "u, (), w");

    assert_eq!(
        convert(&mut certifier, &term("{}"), &unit, &neutral),
        Ok(true)
    );
    assert_eq!(
        convert_by(&mut certifier, &By::Lookup, &neutral, &unit),
        Ok(true)
    );
    assert_eq!(
        convert_by(&mut certifier, &By::Lookup, &nothing_types, &unit),
        Ok(false)
    );
}

/// `U`, a structure that declares no field, and `S`, one of a number.
const FIELD_LESS_AND_ONE_FIELD: &str = r#"
struct /U: pub Type {}
struct /S: pub Type {
    a: #NatType,
}
"#;

/// Unit eta, by the goal's type: at the empty Σ and at a nominal struct that declares no field, any two terms converge without being read — two variables, and two stuck applications of two heads, which no structural rule equates. It composes with the eta that reaches it: two variables at a record of units converge by their projections, and two at a function into a unit by their applications.
///
/// The rule is the type's. With no type, two variables nothing is assumed of stay apart, and so do two at a record or a struct that has a relevant field.
///
/// Mutation-checked: with the empty Σ left to the structural rules the first goal is refused, without the struct's arm the field-less struct's is, and with that arm taken whatever the declaration's fields the last goal is accepted.
#[test]
fn any_two_terms_converge_at_a_type_with_no_field() {
    let mut certifier = certifier();
    declared(&mut certifier, FIELD_LESS_AND_ONE_FIELD);
    let [u, v, this, that] = terms("(u, v, f(0), g(1))");
    let mut at =
        |type_: &str, this: &Term, that: &Term| convert(&mut certifier, &term(type_), this, that);

    assert_eq!(at("{}", &u, &v), Ok(true));
    assert_eq!(at("{}", &this, &that), Ok(true));
    assert_eq!(at("#{node = StructType} /U()", &u, &v), Ok(true));
    assert_eq!(at("{a: {}, b: {}}", &u, &v), Ok(true));
    assert_eq!(at("(x: #NatType) -> {}", &u, &v), Ok(true));

    assert_eq!(at("{a: #NatType}", &u, &v), Ok(false));
    assert_eq!(at("#{node = StructType} /S()", &u, &v), Ok(false));
    assert_eq!(convert_by(&mut certifier, &By::Lookup, &u, &v), Ok(false));
}

/// The structures [`any_two_terms_converge_at_a_struct_with_one_inhabitant`] compares at: `W` of a unit, `Proved` of a proof of the proposition `P`, `N` nesting such fields, `V` and `M` with a number somewhere, `R` reaching itself, `Left` and `Right` reaching themselves through each other, and `Pair`, which names no struct.
const ONE_INHABITANT: &str = r#"
induct /P: pub Prop
end
struct /W: pub Type {
    u: {},
}
struct /Proved: pub Type {
    p: #{node = InductType} /P(),
}
struct /N: pub Type {
    w: #{node = StructType} /W(),
    f: (x: #NatType) -> {},
    r: {a: {}, b: #{node = StructType} /Proved()},
}
struct /V: pub Type {
    n: #NatType,
    u: {},
}
struct /M: pub Type {
    w: #{node = StructType} /W(),
    v: #{node = StructType} /V(),
}
struct /R(n: #NatType): pub Type {
    next: (m: #NatType) -> #{node = StructType} /R(m),
}
struct /Left(n: #NatType): pub Type {
    right: (m: #NatType) -> #{node = StructType} /Right(m),
}
struct /Right(n: #NatType): pub Type {
    left: (m: #NatType) -> #{node = StructType} /Left(m),
}
struct /Pair(n: Type): pub Type {
    a: n,
    b: n,
}
"#;

/// Any two terms converge at a struct every field of which has one inhabitant — a unit, a proof, a function into a unit, a record of such, another such struct — whatever their shapes: by eta at a struct the checker has judged, and read off the type at one not yet judged, which has no eta by its type inside its own declaration. The elaborator's twin of this proposition shares the name.
///
/// The refusals are the rule's bounds. One relevant field keeps two variables apart, at whatever depth it sits; and a struct the certifier has not judged answers no where it is met again, which is what ends the walk: `R`, and `Left` through `Right`, declared and never judged, stand for a struct whose own declaration is under way, the only one a program can have reach itself so. A judged struct nested in its own parameter is met again too, and is read again: the formation rules held its declaration to reach itself through none of the positions the walk opens, and the parameter is what bounds the walk.
///
/// Mutation-checked: with a struct not yet judged left to the structural rules the four held goals at one are refused, and with eta taken at no judged struct the goal at the struct nested in its own parameter is; with every struct counted the four refused goals are accepted; with every struct met again refused the goal at the struct nested in its own parameter is; and with none refused the last two goals spend the budget.
#[test]
fn any_two_terms_converge_at_a_struct_with_one_inhabitant() {
    let mut certifier = certifier();
    declared(&mut certifier, ONE_INHABITANT);
    certifier.file_polarities(
        &Global::Authored(Qualifier::from(["Pair"])),
        vec![Polarity::Strict],
    );
    let [u, v, this, that] = terms("(u, v, f(0), g(1))");
    let mut at = |structure: &str, this: &Term, that: &Term| {
        convert(
            &mut certifier,
            &term(&fill!("#{node = StructType} ${structure}", structure)),
            this,
            that,
        )
    };

    assert_eq!(
        [
            at("/W()", &u, &v),
            at("/W()", &this, &that),
            at("/Proved()", &u, &v),
            at("/N()", &u, &v),
            at("/Pair(#{node = StructType} /Pair({}))", &u, &v),
        ],
        [Ok(true), Ok(true), Ok(true), Ok(true), Ok(true)]
    );
    assert_eq!(
        [
            at("/V()", &u, &v),
            at("/M()", &u, &v),
            at("/Pair(#{node = StructType} /Pair(#NatType))", &u, &v),
            at("/R(0)", &u, &v),
            at("/Left(0)", &u, &v),
        ],
        [Ok(false), Ok(false), Ok(false), Ok(false), Ok(false)]
    );
}

/// `W` of a unit, `V` of a number, and `Tagged` of a unit over a parameter.
const READ_FORCED: &str = r#"
struct /W: pub Type {
    a: {},
}
struct /V: pub Type {
    a: #NatType,
}
struct /Tagged(n: #NatType): pub Type {
    a: {},
}
"#;

/// A goal's type is read forced: a member of a declaration group is folded in weak-head form, and every rule a type directs is keyed on the type's own shape. Two variables converge at a group's member that is a struct of a unit, closed or over a variable, the unit, a record of units or a function into a unit, and stay apart at one that is a struct or a record with a relevant field. The elaborator's twin of this proposition shares the name.
///
/// Mutation-checked: with the type read in weak-head form, the five held goals are refused.
#[test]
fn a_goals_type_is_read_forced() {
    let mut certifier = certifier();
    declared(&mut certifier, READ_FORCED);
    let [u, v] = terms("(u, v)");
    // `rec First : Type = <body> and Second : Type = {}; First`, the spelling a declaration in a group is referred to by.
    let mut at = |body: &str| {
        let member = term(&fill!(
            "#{descends = true} (let First: Type = ${body} and Second: Type = {}; First)",
            body
        ));

        convert(&mut certifier, &member, &u, &v)
    };

    assert_eq!(
        [
            at("#{node = StructType} /W()"),
            at("#{node = StructType} /Tagged(k)"),
            at("{}"),
            at("{a: {}, b: {}}"),
            at("(x: #NatType) -> {}"),
        ],
        [Ok(true), Ok(true), Ok(true), Ok(true), Ok(true)]
    );
    assert_eq!(
        [at("#{node = StructType} /V()"), at("{a: #NatType, b: {}}"),],
        [Ok(false), Ok(false)]
    );
}

/// Eta by the goal's type is fired ahead of every structural rule, whatever the two sides' shapes: two stuck applications of two heads converge at a record of units, by their projections, and at a function into a unit, by their applications, where a structural comparison would set head against head and refuse. At a record with a relevant field the projections are compared, and the two stay apart. The elaborator's twin of this proposition shares the name.
#[test]
fn eta_by_the_goals_type_is_fired_whatever_the_two_sides_shapes() {
    let mut certifier = certifier();
    let [this, that] = terms("(s(0), t(1))");
    let mut at = |type_: &str| convert(&mut certifier, &term(type_), &this, &that);

    assert_eq!(
        [
            at("{a: {}, b: {}}"),
            at("(a: #NatType) -> {}"),
            at("{a: #NatType, b: {}}"),
        ],
        [Ok(true), Ok(true), Ok(false)]
    );
}

/// A literal's eta is taken at the literal's own type and at no other. At another former the two sides are not of one type, and a literal with no field — whose walk compares nothing — would convert with anything: a lambda, the unit literal and a field-less struct's literal against a variable at `Nat`, and that struct's literal at another struct, are refused. Each is taken at its own type, which is the goal's, or where the position gives none the one a lookup gives the other side; the two structs are judged, as every struct a literal of which stands in an accepted module is. The elaborator's twin of this proposition shares the name.
///
/// Mutation-checked: with no literal compared at a looked-up type the last three held are refused.
#[test]
fn eta_by_a_literal_is_refused_at_a_type_former_that_is_not_its_own() {
    let mut certifier = certifier();
    declared(&mut certifier, FIELD_LESS_AND_ONE_FIELD);
    for name in ["U", "S"] {
        certifier.file_polarities(&Global::Authored(Qualifier::from([name])), vec![]);
    }
    let [
        function,
        expansion,
        unit,
        empty,
        number_at,
        unit_at,
        field_less_at,
    ] = under(
        &mut certifier,
        "f: (x: #NatType) -> #NatType, n: #NatType, u: {}, e: #{node = StructType} /U()",
        "f, (x: #NatType) => f(#NatAdd(x, 0)), (), /U {}, n, u, e",
    );
    let (untyped, number) = (By::Lookup, By::Type(term("#NatType")));
    let (unit_type, field_less, one_field) = (
        By::Type(term("{}")),
        By::Type(term("#{node = StructType} /U()")),
        By::Type(term("#{node = StructType} /S()")),
    );
    let mut at = |by: &By, this: &Term, that: &Term| convert_by(&mut certifier, by, this, that);

    assert_eq!(
        [
            at(&number, &expansion, &function),
            at(&number, &unit, &number_at),
            at(&number, &empty, &number_at),
            at(&one_field, &number_at, &empty),
        ],
        [Ok(false), Ok(false), Ok(false), Ok(false)]
    );
    assert_eq!(
        [
            at(&unit_type, &unit, &unit_at),
            at(&field_less, &empty, &field_less_at),
            at(&untyped, &expansion, &function),
            at(&untyped, &unit, &unit_at),
            at(&untyped, &field_less_at, &empty),
        ],
        [Ok(true), Ok(true), Ok(true), Ok(true), Ok(true)]
    );
}

/// `E`, a family with no constructor at `Type`, `S`, a structure of two numbers, and `D`, another family at `Type`.
const NEUTRALS: &str = r#"
induct /E: pub Type
end
struct /S: pub Type {
    a: #NatType,
    b: #NatType,
}
induct /D: pub Type
end
"#;

/// `match c end` at an ambient goal `${goal}`: an elimination of an `E` with no arm, stuck on a variable.
const STUCK: &str = "#{goal = ${goal}, cases = {family = /E}} match c end";

/// A literal's eta is taken against a neutral, at the type a lookup gives it, and against no other head. A stuck elimination is one as a variable is: a lambda, a tuple literal and a struct literal each converge with the stuck elimination they expand, where the position gives no type and at the struct's own type, `S` judged — the lambda past a fold, since one that only forwards reduces to what it forwards — and each near miss beside them — a binder dropped, two components swapped, two fields swapped — is refused. A number and a lambda no lookup types, and a constructor's value is typed at its family, so none of them is one with a literal of another former, and the unit literal, with no field to compare, is equated with nothing. The elaborator's twin of this proposition shares the name.
///
/// Mutation-checked: with no literal compared at a looked-up type the first three held goals are refused, and with a tuple literal's eta taken by its shape the unit literal converges with a number.
#[test]
fn eta_by_a_literal_is_taken_against_a_neutral_alone() {
    let mut certifier = certifier();
    declared(&mut certifier, NEUTRALS);
    certifier.file_polarities(&Global::Authored(Qualifier::from(["S"])), vec![]);
    let stuck = |goal: &str| fill!(STUCK, goal);
    let (function, pair, structure) = (
        stuck("(x: #NatType) -> #NatType"),
        stuck("{a: #NatType, b: #NatType}"),
        stuck("#{node = StructType} /S()"),
    );
    let literal = |first: usize, second: usize| {
        fill!(
            "/S { #{field = Struct(/S, ${first})} (${structure}).${first}, #{field = Struct(/S, ${second})} (${structure}).${second} }",
            first,
            second,
            structure
        )
    };
    let terms = [
        fill!("(x: #NatType) => (${function})(#NatAdd(x, 0))", function),
        function.clone(),
        fill!("((${pair}).0, (${pair}).1)", pair),
        pair.clone(),
        literal(0, 1),
        structure.clone(),
        fill!("(x: #NatType) => (${function})(0)", function),
        fill!("((${pair}).1, (${pair}).0)", pair),
        literal(1, 0),
        "(x: #NatType) => x".to_string(),
        "()".to_string(),
        "#{node = Variant} /D/mk()".to_string(),
    ];
    let [
        applied,
        function,
        projected,
        pair,
        literal,
        structure,
        dropped,
        swapped,
        crossed,
        identity,
        unit,
        constructed,
    ] = under(
        &mut certifier,
        "c: #{node = InductType} /E()",
        &terms.join(", "),
    );
    let (untyped, record, one) = (
        By::Lookup,
        By::Type(term("#{node = StructType} /S()")),
        term("1"),
    );
    let mut at = |by: &By, this: &Term, that: &Term| convert_by(&mut certifier, by, this, that);

    assert_eq!(
        [
            at(&untyped, &applied, &function),
            at(&untyped, &projected, &pair),
            at(&untyped, &literal, &structure),
            at(&record, &literal, &structure),
        ],
        [Ok(true), Ok(true), Ok(true), Ok(true)]
    );
    assert_eq!(
        [
            at(&untyped, &dropped, &function),
            at(&untyped, &swapped, &pair),
            at(&untyped, &crossed, &structure),
        ],
        [Ok(false), Ok(false), Ok(false)]
    );
    assert_eq!(
        [
            at(&untyped, &identity, &one),
            at(&untyped, &unit, &one),
            at(&untyped, &unit, &identity),
            at(&untyped, &literal, &constructed),
        ],
        [Ok(false), Ok(false), Ok(false), Ok(false)]
    );
}

/// A struct literal with fewer fields than its declaration must not convert with a neutral inhabitant.
///
/// The eta walk is driven by the literal's fields, so a short literal runs out before the declaration's telescope does, and a vacuous remainder that passed would equate a malformed literal with *any* neutral at the type, in the accepting direction. The walk answers with whether it consumed the whole telescope.
#[test]
fn a_short_struct_literal_does_not_convert_with_a_neutral() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "struct /S: pub Type {\n    a: #NatType,\n    b: #NatType,\n}",
    );
    let [literal, neutral] = terms("(/S {}, s)");

    assert_eq!(
        convert(
            &mut certifier,
            &term("#{node = StructType} /S()"),
            &literal,
            &neutral
        ),
        Ok(false)
    );
}

/// `match c | false => Nat | true => {} end`, over a `Bool` `c`: the unit by a case equation alone, which conversion does not assume.
const REVEALED: &str = "#{goal = Type} match c | false => #NatType | true => {} end";

/// A type still stuck once forced gives a pair none, and a literal is compared with a side a lookup types at that side's type or not at all. So at such a type and where the position has none alike, the unit literal and a variable at the unit are one, and a variable at the stuck type is neither of them; nor is the literal a number. The elaborator's twin of this proposition shares the name.
///
/// Mutation-checked: with a stuck type taken as given the unit literal and the variable at the unit part at it, and with a tuple literal's eta taken by its shape the literal is held one with the variable at the stuck type and with the number.
#[test]
fn a_literal_is_no_value_at_a_type_a_case_decides() {
    let mut certifier = certifier();
    let [revealed, x, u, n, unit] = under(
        &mut certifier,
        &fill!(
            "c: #BoolType, x: ${revealed}, u: {}, n: #NatType",
            revealed = REVEALED
        ),
        &fill!("${revealed}, x, u, n, ()", revealed = REVEALED),
    );
    let mut at = |by: &By, this: &Term, that: &Term| convert_by(&mut certifier, by, this, that);

    for by in [By::Type(revealed), By::Lookup] {
        assert_eq!(at(&by, &unit, &u), Ok(true), "{by:?}");
        assert_eq!(
            [
                at(&by, &x, &unit),
                at(&by, &unit, &x),
                at(&by, &x, &u),
                at(&by, &unit, &n),
            ],
            [Ok(false), Ok(false), Ok(false), Ok(false)],
            "{by:?}"
        );
    }
}
