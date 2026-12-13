//! Where a proof obtains a proposition from what is no value, through a real certifier: whether a total term is known to inhabit a type, what a proof's summary says it obtains a proposition from, how the reading takes a head rooted at a local by what the checker found it to be, and what an operation handed such a head builds.

use {
    super::test_support::*,
    curios_analysis::{
        FromNoValue, LocalHead, Obtaining, definition_obtains, known_inhabited,
        obtained_from_no_value,
    },
    curios_cert::{Certifier, test_support::*},
    curios_common::fill,
    curios_core::{Build, Free, Func, Subterm, Term},
};

/// A family with no case, one holding a natural, one whose only case needs one of itself, a proposition with no case and one with a case, a family at an index, one holding a value of the family with no case, a record of two laws, and a definition whose value holds them: one that drops what it is handed and one that takes it apart.
const DECLARATIONS: &str = r#"
induct /Empty: pub Type
end

induct /Box: pub Type
| box(n: #NatType)
end

induct /W: pub Type
| sup(w: #{node = InductType} /W())
end

induct /False: pub Prop
end

induct /True: pub Prop
| qed()
end

induct /Zero: (n: #NatType) -> pub Type
| zero(): (0)
end

induct /Hold: pub Type
| hold(e: #{node = InductType} /Empty())
end

struct /Laws: pub Prop {
    held: (d: #{node = InductType} /Empty(), n: #NatType) -> #{node = InductType} /True(),
    apart: (d: #{node = InductType} /Empty()) -> #{node = InductType} /False(),
}

let /laws: #{node = StructType} /Laws() =
    /Laws {
        (d: #{node = InductType} /Empty(), n: #NatType) => /True/qed(),
        (d: #{node = InductType} /Empty()) => #{goal = #{node = InductType} /False(), cases = {family = /Empty}} match d end };
"#;

fn over_declarations() -> Certifier<'static> {
    let mut certifier = certifier();
    declared(&mut certifier, DECLARATIONS);
    certifier
}

/// Whether a total term is known to inhabit the type `text` writes.
fn inhabited(text: &str) -> bool {
    known_inhabited(&mut over_declarations(), &term(text))
        .expect("the reading is within its budget")
}

// A natural, a box of one, and a function answering one are built by a total term; a family with no case, a family whose one case needs one of itself, a proposition, and a family at an index are not known to be, so a function answering one is no value where no checker judged it.
#[test]
fn a_total_term_is_known_to_inhabit_a_type_only_through_a_case_it_builds_from_such_types() {
    assert!(inhabited("#NatType"));
    assert!(inhabited("#{node = InductType} /Box()"));
    assert!(inhabited("(n: #NatType) -> #{node = InductType} /Box()"));
    assert!(!inhabited("#{node = InductType} /Empty()"));
    assert!(!inhabited("(n: #NatType) -> #{node = InductType} /Empty()"));
    assert!(!inhabited("#{node = InductType} /W()"));
    assert!(!inhabited("#{node = InductType} /False()"));
    assert!(!inhabited("#{node = InductType} /Zero()(0)"));
}

// A carrier is inhabited whatever it is of. An operation that answers a type and stands unreduced answers whatever its operands make of it, so nothing is known of one, nor of what it answers applied.
#[test]
fn an_operation_that_answers_a_type_is_not_known_to_be_inhabited() {
    assert!(inhabited(
        "(xs: #ListType(#NatType)) -> #ListType(#{node = InductType} /Empty())"
    ));
    assert!(!inhabited(
        "(xs: #ListType(#NatType)) -> #ListFold(#NatType, Type, xs, #{node = InductType} /Empty(), (item: #NatType, answered: Type) => answered)"
    ));
    assert!(!inhabited(
        "(xs: #ListType(#NatType)) -> #ListFold(#NatType, (n: #NatType) -> Type, xs, (n: #NatType) => #{node = InductType} /Empty(), (item: #NatType, answered: (n: #NatType) -> Type) => answered)(0)"
    ));
}

// A proof that takes its first parameter apart obtains `False` from it, and one it only holds is obtained from by nothing: a caller handing the first what is no value is refused, and one handing the second is not.
#[test]
fn a_proof_obtains_from_a_parameter_it_takes_apart_and_not_from_one_it_holds() {
    let body = term(
        "(e: #{node = InductType} /Empty(), n: #NatType) => #{goal = #{node = InductType} /False(), cases = {family = /Empty}} match e end",
    );

    assert_eq!(
        definition_obtains(&mut over_declarations(), &body)
            .expect("the reading is within its budget"),
        [true, false]
    );
}

/// `f(0)`.
fn at_zero(f: &Free) -> Term {
    Term::apply(Term::free_var(f), [term("0")])
}

/// The proof the lambda `text` writes opens to, its one parameter a local `f` the checker read as `head` where it recorded the proof.
fn read_with(text: &str, head: Option<LocalHead>) -> (Free, Option<FromNoValue>) {
    let lambda = term(text);
    let Subterm::Func(Func { telescope, .. }) = &*lambda else {
        panic!("the fixture writes a lambda");
    };
    let f = Free::local(1_000_000, Some("f"));
    let mut cursor = telescope.cursor();
    cursor.advance(Term::free_var(&f));
    let proof = cursor.body().expect("the lambda has one parameter");
    let found = obtained_from_no_value(&mut over_declarations(), &proof, &|_| head)
        .expect("the reading is within its budget");

    (f, found)
}

// `f(0)` is taken apart by a match with no arm. Where the checker found `f` a function no checker judged, or said nothing of it, the proof obtains `False` from no value; where it found `f` a value's head or a law, whose application erasure deletes unevaluated, it does not.
#[test]
fn a_match_with_no_arm_obtains_from_an_application_of_a_function_no_checker_judged() {
    let proof = "(f: (n: #NatType) -> #{node = InductType} /Empty()) => #{goal = #{node = InductType} /False(), cases = {family = /Empty}} match f(0) end";
    for head in [Some(LocalHead::Unjudged), None] {
        let (f, found) = read_with(proof, head);
        assert_eq!(
            found,
            Some(FromNoValue {
                obtaining: Obtaining::NoArm,
                applied: at_zero(&f),
            }),
            "read with `f` as {head:?}"
        );
    }
    for head in [LocalHead::Value, LocalHead::Law] {
        assert_eq!(
            read_with(proof, Some(head)).1,
            None,
            "read with `f` as {head:?}"
        );
    }
}

// An arm on `f(0)` binds its payload to a part of what is no value, and a match with no arm on the payload obtains `False` from it: the reading names `f(0)`, the application the payload is a part of, and not the variable it bound.
#[test]
fn a_payload_an_arm_binds_of_what_is_no_value_is_read_as_the_function_applied() {
    let proof = "(f: (n: #NatType) -> #{node = InductType} /Hold()) => #{goal = #{node = InductType} /False(), cases = {family = /Hold}} match f(0) | hold(e) => #{goal = #{node = InductType} /False(), cases = {family = /Empty}} match e end end";
    let (f, found) = read_with(proof, Some(LocalHead::Unjudged));

    assert_eq!(
        found,
        Some(FromNoValue {
            obtaining: Obtaining::NoArm,
            applied: at_zero(&f),
        })
    );
}

// Under a lambda the proof writes, `f(n)` names the lambda's binder, which no place outside it holds: the reading names `f`, the function applied.
#[test]
fn an_application_naming_a_binder_of_the_proof_is_read_as_the_function_applied() {
    let proof = "(f: (n: #NatType) -> #{node = InductType} /Empty()) => (n: #NatType) => #{goal = #{node = InductType} /False(), cases = {family = /Empty}} match f(n) end";
    let (f, found) = read_with(proof, Some(LocalHead::Unjudged));

    assert_eq!(
        found,
        Some(FromNoValue {
            obtaining: Obtaining::NoArm,
            applied: Term::free_var(&f),
        })
    );
}

// `hold(f(0))` builds a value holding what `f(0)` is and takes nothing apart: a constructor handed what is no value obtains nothing, as a computed definition's application does, where a lemma's would obtain from it.
#[test]
fn a_constructor_handed_what_is_no_value_obtains_nothing() {
    let proof = "(f: (n: #NatType) -> #{node = InductType} /Empty()) => /Hold/hold(f(0))";

    assert_eq!(read_with(proof, Some(LocalHead::Unjudged)).1, None);
}

// `(f(0), qed()).1` reduces to `qed()`: the redex drops what `f(0)` is, so the proof obtains nothing from it, though as it stands it projects a slot out of a tuple holding it. Where the reduct still holds it, as a match with no arm on `(f(0), 0).0` does, it is obtained from.
#[test]
fn a_redex_that_drops_what_is_no_value_obtains_nothing_from_it() {
    let dropped = "(f: (n: #NatType) -> #{node = InductType} /Empty()) => ((f(0), /True/qed())).1";
    let kept = "(f: (n: #NatType) -> #{node = InductType} /Empty()) => #{goal = #{node = InductType} /False(), cases = {family = /Empty}} match ((f(0), 0)).0 end";

    assert_eq!(read_with(dropped, Some(LocalHead::Unjudged)).1, None);
    let (f, found) = read_with(kept, Some(LocalHead::Unjudged));
    assert_eq!(
        found,
        Some(FromNoValue {
            obtaining: Obtaining::NoArm,
            applied: at_zero(&f),
        })
    );
}

/// The proof the lambda `text` writes opens to over its two parameters, a list `xs` and a function `f`, with the checker having found `xs` a value's head and `f` read as `head`.
fn read_handed(text: &str, head: LocalHead) -> (Free, Option<FromNoValue>) {
    let lambda = term(text);
    let Subterm::Func(Func { telescope, .. }) = &*lambda else {
        panic!("the fixture writes a lambda");
    };
    let xs = Free::local(1_000_000, Some("xs"));
    let f = Free::local(1_000_001, Some("f"));
    let mut cursor = telescope.cursor();
    cursor.advance(Term::free_var(&xs));
    cursor.advance(Term::free_var(&f));
    let proof = cursor.body().expect("the lambda has two parameters");
    let applied = Term::free_var(&f);
    let found = obtained_from_no_value(&mut over_declarations(), &proof, &|seen| {
        Some(match *seen == applied {
            true => head,
            false => LocalHead::Value,
        })
    })
    .expect("the reading is within its budget");

    (f, found)
}

/// A proof taking apart the first element of `f` mapped over `xs`, a function answering `element` handed as `function` writes it.
fn first_mapped(element: &str, function: &str) -> String {
    fill!(
        "(xs: #ListType(#NatType), f: (n: #NatType) -> #{node = InductType} /${element}()) => #{goal = #{node = InductType} /False(), cases = {family = /${element}}} match #ListGet(#{node = InductType} /${element}(), #ListMap(#NatType, #{node = InductType} /${element}(), xs, ${function}), 0, /True/qed()) end",
        element,
        function
    )
}

// A map over a list no literal fixes applies `f` to each element where the proof reads no application of it, so an element of what it builds is no value where `f` is a function no checker judged, handed bare or inside a lambda, at a type no total term is known to inhabit, which the checker reads off the operation's signature, and a match with no arm on one obtains `False` from it. At a type a total term inhabits, what is read is that term's kind whatever `f` does, and where the checker found `f` a value's head, the map is a value.
#[test]
fn an_operation_handed_a_function_no_checker_judged_is_no_value_at_an_uninhabited_type() {
    for function in ["f", "(n: #NatType) => f(n)"] {
        let (f, found) = read_handed(&first_mapped("Empty", function), LocalHead::Unjudged);
        assert_eq!(
            found,
            Some(FromNoValue {
                obtaining: Obtaining::NoArm,
                applied: Term::free_var(&f),
            }),
            "handed {function}"
        );
        assert_eq!(
            read_handed(&first_mapped("Box", function), LocalHead::Unjudged).1,
            None,
            "handed {function} at an inhabited type"
        );
        assert_eq!(
            read_handed(&first_mapped("Empty", function), LocalHead::Value).1,
            None,
            "handed {function} as a value's head"
        );
    }
}

/// The proof the lambda `text` writes opens to over its two parameters, a function `f` the checker found one no checker judged and a law `g`.
fn read_under_a_law(text: &str) -> (Free, Option<FromNoValue>) {
    let lambda = term(text);
    let Subterm::Func(Func { telescope, .. }) = &*lambda else {
        panic!("the fixture writes a lambda");
    };
    let f = Free::local(1_000_000, Some("f"));
    let g = Free::local(1_000_001, Some("g"));
    let mut cursor = telescope.cursor();
    cursor.advance(Term::free_var(&f));
    cursor.advance(Term::free_var(&g));
    let proof = cursor.body().expect("the lambda has two parameters");
    let law = Term::free_var(&g);
    let found = obtained_from_no_value(&mut over_declarations(), &proof, &|seen| {
        Some(match *seen == law {
            true => LocalHead::Law,
            false => LocalHead::Unjudged,
        })
    })
    .expect("the reading is within its budget");

    (f, found)
}

// A law obtains from whatever it is handed, and a field of a computed definition's value applied is handed to it as it reduces. `laws.held(f(0), 0)` reduces to `qed()`, which drops what `f(0)` is, so the law is handed a value; `laws.apart(f(0))` reduces to a match with no arm on `f(0)`, which is none.
#[test]
fn a_field_of_a_definitions_value_applied_is_a_value_or_none_as_its_reduct_is() {
    let dropped = "(f: (n: #NatType) -> #{node = InductType} /Empty(), g: (p: #{node = InductType} /True()) -> #{node = InductType} /False()) => g((#{field = Struct(/Laws, 0)} /laws.0)(f(0), 0))";
    let apart = "(f: (n: #NatType) -> #{node = InductType} /Empty(), g: (p: #{node = InductType} /False()) -> #{node = InductType} /False()) => g((#{field = Struct(/Laws, 1)} /laws.1)(f(0)))";

    assert_eq!(read_under_a_law(dropped).1, None);
    let (f, found) = read_under_a_law(apart);
    assert_eq!(
        found,
        Some(FromNoValue {
            obtaining: Obtaining::Law,
            applied: at_zero(&f),
        })
    );
}
