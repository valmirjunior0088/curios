//! A binder whose producer names no carrier — a parameter, a call's result, a payload read, an elimination's result — states what its type says of every value it holds, a register, a number or a rope, read at the type the binder is checked at, and a type saying nothing states nothing.

use {
    crate::test_support::*,
    curios_anf::{BinderShape, Module},
};

const STATING: &str = r#"
    use /std/{Bytes, Flt, Bool, Nat, Option, List, Proc, Str}
    def scale(stated_flt : Flt, stated_flag : Bool) -> Flt =>
        match stated_flag | true => stated_flt * +2.0 | false => stated_flt end;
    def poly(A : Type, poly_value : A) -> A => poly_value;
    def Held(b : Bool) -> Type => match b | true => Flt | false => Str end;
    def held(b : Bool, held_value : Held(b)) -> Held(b) => held_value;
    def Scalar(_b : Bool) -> Type => Flt;
    def scalar(b : Bool, scalar_value : Scalar(b)) -> Scalar(b) => scalar_value;
    def dependent(b : Bool) -> Held(b) =>
        let dependent_matched : Held(b) = match b | true => +1.0 | false => "x" end;
        dependent_matched;
    def pick(o : Option(Flt)) -> Flt => match o | some(payload_flt) => payload_flt | none() => +0.0 end;
    def measure(stated_text : Bytes, stated_list : List(Nat)) -> Nat => Bytes/length(stated_text) + List/length(stated_list);
    def entry() -> /std/Io({}) =>
        let counted_nat = List/length(Proc/args()!);
        let matched_flt = match counted_nat % 2 == 0 | true => +1.0 | false => +2.0 end;
        let matched_flag = match List/first(Proc/args()!) | some(_) => true | none() => false end;
        let called_flt = scale(Flt/of_nat(counted_nat), counted_nat % 2 == 0);
        let instantiated_flt = poly(Flt, called_flt);
        let reduced_flt = scalar(true, instantiated_flt);
        let picked_flt = held(true, reduced_flt);
        let matched_text = match Proc/args()! | [first, ..rest] => first | [] => 0x[] end;
        let measured = measure(matched_text, [counted_nat]);
        /std/print(Flt/to_str(pick(Option/some(picked_flt + dependent(true) + Flt/of_nat(measured) + scale(matched_flt, matched_flag)))));
    entry()
    "#;

/// What each binder named `name` states.
fn stated(module: &Module, name: &str) -> Vec<Option<BinderShape>> {
    module
        .values()
        .iter()
        .flatten()
        .filter(|definition| definition.debug_name.as_deref() == Some(name))
        .map(|definition| definition.shape)
        .collect()
}

#[test]
fn a_binder_states_a_shape_only_where_its_type_names_one() {
    let module = anf(STATING);
    for (name, shape) in [
        ("stated_flt", Some(BinderShape::Flt)),
        ("stated_flag", Some(BinderShape::Immediate)),
        ("stated_text", Some(BinderShape::Bytes)),
        ("stated_list", Some(BinderShape::List)),
        ("payload_flt", Some(BinderShape::Flt)),
        ("called_flt", Some(BinderShape::Flt)),
        // A call's result is read at the caller's instance, and a computed type of one former at what it reduces to. One of several formers states nothing, though the call writes out the case that picks among them.
        ("instantiated_flt", Some(BinderShape::Flt)),
        ("reduced_flt", Some(BinderShape::Flt)),
        ("picked_flt", None),
        // A match's result is read at the type the match is checked at, which names nothing where it depends on the scrutinee: a switch on a flag, a match on a family and a match on a list each state theirs.
        ("matched_flt", Some(BinderShape::Flt)),
        ("matched_flag", Some(BinderShape::Immediate)),
        ("matched_text", Some(BinderShape::Bytes)),
        ("dependent_matched", None),
        ("poly_value", None),
        ("held_value", None),
        ("counted_nat", Some(BinderShape::Number)),
    ] {
        assert_eq!(stated(&module, name), [shape], "{name} states {shape:?}");
    }
}
