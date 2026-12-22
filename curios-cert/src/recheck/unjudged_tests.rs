//! An item stored ahead of the family or record it reads: the walk declares an entry where it reaches the item that declares it, as it binds a definition's name, so the reader finds no entry whichever route it would read one by — an arm's target, irrelevance, a singleton's index, a run, a comparison, an instance, a descent, an occurrence — and the family is held to its own judgment all the same.

use {super::test_support::*, crate::*, curios_common::fill};

/// `text` after the propositions it names, put at `False`.
fn refusals_of(text: &str) -> Vec<Refusal> {
    core_text_refusals(&fill!("${PROPOSITIONS}\n${text}", PROPOSITIONS, text))
}

/// Whether `reader` was refused for naming `read`, which no entry stood for where it was judged.
fn undeclared(verdicts: &[Refusal], reader: &str, read: &str) -> bool {
    verdicts.iter().any(|verdict| {
        verdict.name == Some(global(reader)) && verdict.error == Error::Undeclared(global(read))
    })
}

/// Whether `name` was refused for a conversion that did not hold.
fn mismatched(verdicts: &[Refusal], name: &str) -> bool {
    verdicts.iter().any(|verdict| {
        verdict.name == Some(global(name)) && matches!(verdict.error, Error::Mismatch { .. })
    })
}

/// `E : (x: F(0)) -> False`, a match with no arm, stored before `D : Nat = 0` and `induct F : (n: Nat) -> Type | c() : (D)`, and closed with `E(c())`: the case `c` is excused only where its target `D` clashes with `0`, and `c()` stands at `F(D)`, which is `F(0)` once `D` is defined.
const A_TARGET_NAMING_A_LATER_DEFINITION: &str = r#"
let /E : (x: #{node = InductType} /F()(0)) -> /std/Bool/False =
    (x: #{node = InductType} /F()(0)) =>
        #{goal = /std/Bool/False, cases = {family = /F}}
        match x
        end;
let /D : #NatType = 0;
induct /F: (n: #NatType) -> pub Type
| c(): (/D)
end
/E(
    #{node = Variant}
    /F/c()
)
"#;

// Where `E` is judged neither `D` nor `F` is, so its type names a family no entry stands for, and `E` is refused for it alone.
#[test]
fn a_case_whose_target_names_a_family_stored_after_the_match_finds_no_entry() {
    let verdicts = refusals_of(A_TARGET_NAMING_A_LATER_DEFINITION);

    assert!(
        matches!(
            &verdicts[..],
            [Refusal { name: Some(name), error: Error::Undeclared(read) }]
                if *name == global("E") && *read == global("F")
        ),
        "{verdicts:?}"
    );
}

/// `E : (f: (S) -> Nat, a: S, b: S, h: Holds(f(a) == 0)) -> Holds(f(b) == 0) = h`, stored before `struct S : Prop { n: Nat }` and closed with `E((s) => s.0, S { 0 }, S { 1 }, qed)`, a proof of `Holds(1 == 0)`: `E` reads the sort `S` declares and holds any two of its values one by irrelevance, as an argument is compared at the type its function declares, so a fact about a function of one is a fact about that function of the other.
const IRRELEVANCE_BEFORE_A_PROP_RECORD: &str = r#"
let /E : (
    f: (s: #{node = StructType} /S()) -> #NatType,
    a: #{node = StructType} /S(),
    b: #{node = StructType} /S(),
    h: /std/Bool/Holds(#NatEql(f(a), 0))
) -> /std/Bool/Holds(#NatEql(f(b), 0)) =
    (
        f: (s: #{node = StructType} /S()) -> #NatType,
        a: #{node = StructType} /S(),
        b: #{node = StructType} /S(),
        h: /std/Bool/Holds(#NatEql(f(a), 0))
    ) => h;
struct /S: pub Prop { n: #NatType }
/E(
    (s: #{node = StructType} /S()) => #{field = Struct(/S, 0)} s.0,
    /S() { 0 },
    /S() { 1 },
    #{node = Variant} /std/Bool/True/qed()
)
"#;

// `E` reads `S` where no entry stands for it, and `S`'s own judgment holds a `Prop` record to fields that are proofs wherever the record is stored.
#[test]
fn a_prop_record_read_ahead_of_it_finds_no_entry_and_is_refused_for_its_informative_field() {
    let verdicts = refusals_of(IRRELEVANCE_BEFORE_A_PROP_RECORD);

    assert!(undeclared(&verdicts, "E", "S"), "{verdicts:?}");
    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("S"))
                && matches!(verdict.error, Error::Informative { .. })),
        "{verdicts:?}"
    );
}

/// `E : (p: P(5)) -> Bool = match p | mk(b) => b end`, the singleton rung taking a proposition apart into data, stored before `induct P : (n: Nat) -> Prop | mk(b: Bool) : (b)`: `mk`'s one payload is its own target, so the match reads it off the index, a `Nat`, where the payload is a `Bool`.
const A_SINGLETON_READ_BEFORE_ITS_TARGET_IS_TYPED: &str = r#"
let /E : (p: #{node = InductType} /P()(5)) -> #BoolType =
    (p: #{node = InductType} /P()(5)) =>
        #{goal = #BoolType, cases = {family = /P, stated = #{node = InductType} /P()(5)}}
        match p
        | mk(b) => b
        end;
induct /P: (n: #NatType) -> pub Prop
| mk(b: #BoolType): (b)
end
/E
"#;

// `E` reads `P` where no entry stands for it, and `P` is refused for a target its index does not type, which its own judgment checks wherever it is stored.
#[test]
fn a_singleton_read_ahead_of_its_family_finds_no_entry() {
    let verdicts = refusals_of(A_SINGLETON_READ_BEFORE_ITS_TARGET_IS_TYPED);

    assert!(undeclared(&verdicts, "E", "P"), "{verdicts:?}");
    assert!(mismatched(&verdicts, "P"), "{verdicts:?}");
}

/// `E : Holds((match c(2 + 3, qed) | c(n, h) => n end) == 5) = qed`, stored before `induct F : Type | c(n: Nat, h: True) end`, whose closed run takes `F`'s value apart while `F` states no payload a proof, and closed with `E`, a proof of `True`.
const A_RUN_BEFORE_THE_MARKS_ARE_STATED: &str = r#"
let /E : /std/Bool/Holds(
    #NatEql(
        #{goal = #NatType, cases = {family = /F}}
        match
            #{node = Variant}
            /F/c(#NatAdd(2, 3), #{node = Variant} /std/Bool/True/qed())
        | c(n, h) => n
        end,
        5
    )
) =
    #{node = Variant}
    /std/Bool/True/qed();
induct /F: pub Type
| c(n: #NatType, h: #{node = InductType} /std/Bool/True())
end
/E
"#;

/// [`A_RUN_BEFORE_THE_MARKS_ARE_STATED`] with `F` stored first, so its run binds the proof `h` as written.
const A_RUN_AFTER_THE_MARKS_ARE_STATED: &str = r#"
induct /F: pub Type
| c(n: #NatType, h: #{node = InductType} /std/Bool/True())
end
let /E : /std/Bool/Holds(
    #NatEql(
        #{goal = #NatType, cases = {family = /F}}
        match
            #{node = Variant}
            /F/c(#NatAdd(2, 3), #{node = Variant} /std/Bool/True/qed())
        | c(n, h) => n
        end,
        5
    )
) =
    #{node = Variant}
    /std/Bool/True/qed();
/E
"#;

// Stored before `F`, the run names a family no entry stands for, and `E` is refused for it; stored after, it binds `h` as written, and the one refusal is the closing term's, a proof of `True` put at `False`.
#[test]
fn a_run_through_a_family_stored_after_it_finds_no_entry() {
    let before = refusals_of(A_RUN_BEFORE_THE_MARKS_ARE_STATED);
    let after = refusals_of(A_RUN_AFTER_THE_MARKS_ARE_STATED);

    assert!(undeclared(&before, "E", "F"), "{before:?}");
    assert!(
        matches!(
            &after[..],
            [Refusal {
                name: None,
                error: Error::Mismatch { .. }
            }]
        ),
        "{after:?}"
    );
}

/// `Cast.{u, v} : (x: Box.{v}) -> Box.{u} = (x) => x`, stored before `induct Box.{u} : Type (u + 1) | box(T: Type u) end`, which carries a vector calling its level irrelevant: admitted, `box(Type 0) : Box.{1}` is read back at `Box.{0}`, which then holds `Type 0` among the types of `Type 0`.
const A_CAST_BEFORE_THE_VECTOR_IS_FILED: &str = r#"
#{universe_context = {parameter_count = 2}}
let /Cast : (x: #{node = InductType, universes = {levels = [v]}} /Box()) -> #{node = InductType, universes = {levels = [u]}} /Box() =
    (x: #{node = InductType, universes = {levels = [v]}} /Box()) => x;
#{universe_context = {parameter_count = 1}, variances = [Irrelevant]}
induct /Box: pub
    #{level = u + 1}
    Type
| box(
    T:
        #{level = u}
        Type
)
end
(#{universes = {levels = [0, 1]}} /Cast)
"#;

// `Cast` names `Box` where no entry stands for it, and `Box` is denied the irrelevance it carries where it is declared. `variance_tests` holds the same lie with `Box` stored first, where the vector the walk filed is what refuses the cast.
#[test]
fn a_comparison_ahead_of_a_family_finds_no_entry() {
    let verdicts = refusals_of(A_CAST_BEFORE_THE_VECTOR_IS_FILED);

    assert!(undeclared(&verdicts, "Cast", "Box"), "{verdicts:?}");
    assert!(
        verdicts.iter().any(|verdict| verdict.error
            == Error::VarianceDenied {
                name: global("Box"),
                level: 0
            }),
        "{verdicts:?}"
    );
}

/// `E : Type 1 = F.{1, 0}`, stored before `induct F.{u, v | u + 1 <= v} : Type v | mk(A: Type u) end`: admitted, `F.{1, 0}` holds a `Type 1` and stands at `Type 0`.
const AN_INSTANCE_BEFORE_ITS_SCHEME_IS_JUDGED: &str = r#"
let /E : #{level = 1} Type = #{node = InductType, universes = {levels = [1, 0]}} /F();
#{universe_context = {parameter_count = 2, constraints = [u + 1 <= v]}}
induct /F: pub
    #{level = v}
    Type
| mk(
    A:
        #{level = u}
        Type
)
end
/E
"#;

// `E` names an instance of `F` where no entry stands for it, and is refused for it.
#[test]
fn an_instance_of_a_family_stored_after_it_finds_no_entry() {
    let verdicts = refusals_of(AN_INSTANCE_BEFORE_ITS_SCHEME_IS_JUDGED);

    assert!(undeclared(&verdicts, "E", "F"), "{verdicts:?}");
}

/// `rec loop(x: F) : False = match x | c(f) => loop(f(F)(x)) end`, stored before `induct F : Prop | c(f: (A: Prop) -> (a: A) -> A) end`, and closed with `loop(c((A) => (a) => a))`: the size order reads `f(F)(x)`, an application of a payload of a proposition's case, as a child of `x`, and a payload quantifying over the sort `F` stands at may hand `x` back.
const A_DESCENT_THROUGH_A_LATER_OVERSIZED_PAYLOAD: &str = r#"
#{node = Rec, descends = true}
let /loop : (x: #{node = InductType} /F()) -> /std/Bool/False =
    (x: #{node = InductType} /F()) =>
        #{goal = /std/Bool/False, cases = {family = /F}}
        match x
        | c(f) => /loop(f(#{node = InductType} /F())(x))
        end;
induct /F: pub Prop
| c(f: (A: Prop) -> (a: A) -> A)
end
/loop(
    #{node = Variant}
    /F/c((A: Prop) => (a: A) => a)
)
"#;

// `loop` names `F` where no entry stands for it, and `F`'s own judgment sizes its payload against the sort it stands at wherever it is stored.
#[test]
fn a_descent_through_a_family_stored_after_the_group_finds_no_entry() {
    let verdicts = refusals_of(A_DESCENT_THROUGH_A_LATER_OVERSIZED_PAYLOAD);

    assert!(undeclared(&verdicts, "loop", "F"), "{verdicts:?}");
    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("F"))
                && matches!(verdict.error, Error::Oversized { .. })),
        "{verdicts:?}"
    );
}

/// `struct A { g: (x: B) -> E }`, declared before `induct B | b(x: A) end`, closed with Curry's paradox and no recursion: `sa` takes a `B` apart to the record it holds and applies the record's function to the `B` itself.
const CURRY_THROUGH_A_RECORD_DECLARED_BEFORE: &str = r#"
induct /E: pub Type
end
struct /A: pub Type { g: (x: #{node = InductType} /B()) -> #{node = InductType} /E() }
induct /B: pub Type
| b(x: #{node = StructType} /A())
end
(let sa: (x: #{node = InductType} /B()) -> #{node = InductType} /E() =
    (x: #{node = InductType} /B()) =>
        #{goal = #{node = InductType} /E(), cases = {family = /B}}
        match x
        | b(y) => (#{field = Struct(/A, 0)} y.0)(x)
        end;
    #{goal = /std/Bool/False, cases = {family = /E}}
    match sa(
        #{node = Variant}
        /B/b(/A() { sa })
    )
    end)
"#;

// The cycle the formation ticket for two families declared apart closes, through a record: `A` names `B` where no entry stands for it, and its occurrence reads as reaching `A` again at `Mixed`, so `A` is refused for its own part as well.
#[test]
fn a_record_and_a_family_declared_apart_that_hold_each_other_negatively_are_each_refused() {
    let verdicts = refusals_of(CURRY_THROUGH_A_RECORD_DECLARED_BEFORE);

    assert!(undeclared(&verdicts, "A", "B"), "{verdicts:?}");
    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("A"))
                && matches!(verdict.error, Error::NotPositive { .. })),
        "{verdicts:?}"
    );
    assert!(
        verdicts
            .iter()
            .any(|verdict| verdict.name == Some(global("B"))),
        "{verdicts:?}"
    );
}

// Two records that hold each other, declared apart: whichever is stored first names one no entry stands for, and the other is refused with it, so neither is taken as judged while the way back through it is unread.
#[test]
fn two_records_holding_each_other_declared_apart_are_refused_in_either_order() {
    for (first, second) in [("A", "B"), ("B", "A")] {
        let verdicts = refusals_of(&fill!(
            "struct /${first}: pub Type { held: #{node = StructType} /${second}() }\nstruct /${second}: pub Type { held: #{node = StructType} /${first}() }\n/std/Bool/True/qed()\n",
            first,
            second,
        ));

        assert!(undeclared(&verdicts, first, second), "{verdicts:?}");
        assert!(
            verdicts
                .iter()
                .any(|verdict| verdict.name == Some(global(second))),
            "{verdicts:?}"
        );
    }
}
