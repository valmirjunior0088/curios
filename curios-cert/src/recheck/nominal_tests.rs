//! What a nominal item reads of itself: inside its item a member is its signature, so no payload, index target or field of the item reads a member's cases or fields, or a declaration that reads them back, where a member's former and an entry declared before the item are read as they stand.

use {super::test_support::*, crate::*, curios_common::fill};

/// Whether `verdicts` refuse `declaration` for reading the entries of its own item through `through`.
fn reads(verdicts: &[Refusal], declaration: &str, through: &str) -> bool {
    verdicts.iter().any(|verdict| {
        verdict.name == Some(global(declaration))
            && verdict.error
                == Error::ReadsItsGroup {
                    through: global(through),
                }
    })
}

/// Whether `verdicts` refuse nothing of `declaration`.
fn stands(verdicts: &[Refusal], declaration: &str) -> bool {
    verdicts
        .iter()
        .all(|verdict| verdict.name != Some(global(declaration)))
}

/// `/T`'s second case holds a `/T` and a field whose type is a match on it, which reads `/T`'s cases inside the item that declares it. `/K` holds a `/K` and a `Nat`, its own former alone, and `/L` states a field's type by a match on a `/Two`, a family declared before it.
const CASES_READ_BY_A_PAYLOAD: &str = r#"
induct /Two: pub Type
| a()
| b()
end
induct /T: pub Type
| a()
| b(
    x: #{node = InductType} /T(),
    y:
        #{goal = Type, cases = {family = /T}}
        match x | a() => #NatType | b(x0, x1) => #BoolType end)
end
induct /K: pub Type
| a()
| b(x: #{node = InductType} /K(), y: #NatType)
end
induct /L: pub Type
| mk(
    t: #{node = InductType} /Two(),
    y:
        #{goal = Type, cases = {family = /Two}}
        match t | a() => #NatType | b() => #BoolType end)
end
/std/Bool/True/qed()
"#;

#[test]
fn a_members_cases_are_read_by_no_payload_of_its_own_item() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${CASES_READ_BY_A_PAYLOAD}",
        PROPOSITIONS,
        CASES_READ_BY_A_PAYLOAD
    ));

    assert!(reads(&verdicts, "T", "T"), "{verdicts:?}");
    for control in ["Two", "K", "L"] {
        assert!(stands(&verdicts, control), "{control}: {verdicts:?}");
    }
}

/// `/A` and `/B` are one item, each holding the other, and `/A` states a field's type by a match on the `/B` it holds; `/D` and `/C` are the same pair with the one that reads written second.
const CASES_READ_BY_A_SIBLING: &str = r#"
#{rec = /A}
induct /A: pub Type
| a0()
| a1(
    b: #{node = InductType} /B(),
    y:
        #{goal = Type, cases = {family = /B}}
        match b | b0() => #NatType | b1(x0) => #BoolType end)
end
#{rec = /A}
induct /B: pub Type
| b0()
| b1(a: #{node = InductType} /A())
end
#{rec = /D}
induct /D: pub Type
| d0()
| d1(c: #{node = InductType} /C())
end
#{rec = /D}
induct /C: pub Type
| c0()
| c1(
    d: #{node = InductType} /D(),
    y:
        #{goal = Type, cases = {family = /D}}
        match d | d0() => #NatType | d1(x0) => #BoolType end)
end
/std/Bool/True/qed()
"#;

#[test]
fn a_members_cases_are_read_by_no_sibling_wherever_each_is_written() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${CASES_READ_BY_A_SIBLING}",
        PROPOSITIONS,
        CASES_READ_BY_A_SIBLING
    ));

    assert!(reads(&verdicts, "A", "B"), "{verdicts:?}");
    assert!(reads(&verdicts, "C", "D"), "{verdicts:?}");
    for control in ["B", "D"] {
        assert!(stands(&verdicts, control), "{control}: {verdicts:?}");
    }
}

/// `/S` holds a `Bool` and another `/S` or none, and a field whose type reads the `Bool` off the `/S` it holds: a projection off a record still being declared.
const FIELDS_READ_BY_A_FIELD: &str = r#"
induct /Opt(A: Type): pub Type
| none()
| some(a: A)
end
struct /S: pub Type {
    x: #BoolType,
    rest: #{node = InductType} /Opt(#{node = StructType} /S()),
    y:
        #{goal = Type, cases = {family = /Opt}}
        match rest
        | none() => #NatType
        | some(s) =>
            #{goal = Type}
            match #{field = Struct(/S, 0)} s.0 | false => #NatType | true => #BoolType end
        end,
}
/std/Bool/True/qed()
"#;

#[test]
fn a_records_fields_are_read_by_no_field_of_its_own_item() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${FIELDS_READ_BY_A_FIELD}",
        PROPOSITIONS,
        FIELDS_READ_BY_A_FIELD
    ));

    assert!(reads(&verdicts, "S", "S"), "{verdicts:?}");
    assert!(stands(&verdicts, "Opt"), "{verdicts:?}");
}

/// `/T`'s second case holds a `/T` and a field whose type applies a function to `/T/a()`, a case of the member being declared.
const A_CASE_NAMED_BY_A_PAYLOAD: &str = r#"
induct /T: pub Type
| a()
| b(
    x: #{node = InductType} /T(),
    y: ((c: #{node = InductType} /T()) => #NatType)(#{node = Variant} /T/a()))
end
/std/Bool/True/qed()
"#;

#[test]
fn a_members_case_is_named_by_no_payload_of_its_own_item() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${A_CASE_NAMED_BY_A_PAYLOAD}",
        PROPOSITIONS,
        A_CASE_NAMED_BY_A_PAYLOAD
    ));

    assert!(reads(&verdicts, "T", "T"), "{verdicts:?}");
}

/// `/decode` is written before `/T` and matches on one, and `/T`'s second case states a field's type by calling `/decoded`, which calls it: the item reads its own cases back through the two, and `/decode`, stored ahead of the family it names, finds no entry for it. `/constant` is written before `/U` and names only its former, and `/U`'s second case calls it: it too finds no entry, and `/U` reads nothing of its item back through it.
const CASES_READ_THROUGH_A_DEFINITION: &str = r#"
def /decode: (x: #{node = InductType} /T()) -> Type =
    (x: #{node = InductType} /T()) =>
        #{goal = Type, cases = {family = /T}}
        match x | a() => #NatType | _ => #BoolType end;
def /decoded: (x: #{node = InductType} /T()) -> Type =
    (x: #{node = InductType} /T()) => /decode(x);
induct /T: pub Type
| a()
| b(x: #{node = InductType} /T(), y: /decoded(x))
end
def /constant: (x: #{node = InductType} /U()) -> Type =
    (x: #{node = InductType} /U()) => #NatType;
induct /U: pub Type
| a()
| b(x: #{node = InductType} /U(), y: /constant(x))
end
/std/Bool/True/qed()
"#;

#[test]
fn a_members_cases_are_read_through_no_declaration_its_payload_calls() {
    let verdicts = core_text_refusals(&fill!(
        "${PROPOSITIONS}\n${CASES_READ_THROUGH_A_DEFINITION}",
        PROPOSITIONS,
        CASES_READ_THROUGH_A_DEFINITION
    ));

    assert!(reads(&verdicts, "T", "decoded"), "{verdicts:?}");
    for (reader, read) in [("decode", "T"), ("constant", "U")] {
        assert!(
            verdicts
                .iter()
                .any(|verdict| verdict.name == Some(global(reader))
                    && verdict.error == Error::Undeclared(global(read))),
            "{reader}: {verdicts:?}"
        );
    }
    assert!(!reads(&verdicts, "U", "constant"), "{verdicts:?}");
}
