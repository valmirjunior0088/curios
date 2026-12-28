//! Data and its eliminations: variants and tuples by their registered schemas, payloads through newtypes, and each kind of match by what it erases to.

use {
    crate::{test_support::*, *},
    curios_common::Plicity,
    curios_core::{Build, test_support::BuildMatch},
    curios_num::Integer,
    std::collections::BTreeMap,
};

/// The recorded payload row — field hint and carrier shape — of the one constructor of the single-constructor family whose debug name ends in `name`. The arena is what erasure wrote; the header the printer renders from it is a second spelling, and a test that scraped that spelling would pass by matching nothing if it moved.
fn payload(module: &curios_anf::Module, name: &str) -> Vec<(&'static str, curios_anf::FieldShape)> {
    let family = module
        .families()
        .iter()
        .find(|family| {
            family
                .debug_name
                .as_deref()
                .is_some_and(|debug_name| debug_name.ends_with(name))
        })
        .unwrap_or_else(|| panic!("the fixture registers {name}"));
    let [constructor] = family.constructors[..] else {
        panic!("{name} has exactly one constructor");
    };

    module
        .constructor(constructor)
        .expect("the constructor is registered")
        .fields
        .iter()
        .map(|field| {
            let hint = match field.debug_name.as_deref() {
                Some("x") => "x",
                other => panic!("unexpected field hint {other:?}"),
            };
            (hint, field.shape)
        })
        .collect()
}

fn opt_type() -> curios_core::Term {
    curios_core::Term::induct_type(
        nominal("Opt"),
        Vec::<curios_core::Term>::new(),
        Vec::<curios_core::Term>::new(),
    )
}

// induct Opt : Type | none() | some(x : Nat) end — `none` is tag 0 and `some` tag 1, in the order the family declares them.
fn opt_induct() -> curios_core::InductDecl {
    let x = fresh(Some("x"));
    curios_core::InductDecl::new(
        curios_core::UniverseContext::empty(),
        curios_core::Telescope::done(curios_core::Telescope::done(())),
        Vec::from([
            (
                curios_core::Atom::from("none"),
                curios_core::test_support::case(
                    0,
                    curios_core::Telescope::done(Vec::new()),
                    vec![],
                ),
            ),
            (
                curios_core::Atom::from("some"),
                curios_core::test_support::case(
                    0,
                    curios_core::Telescope::build(
                        [(
                            x,
                            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
                        )],
                        Vec::new(),
                    ),
                    vec![Plicity::Explicit],
                ),
            ),
        ])
        .try_into()
        .unwrap(),
        curios_core::GroundSort::Type(curios_core::Level::zero()),
        true,
    )
}

#[test]
fn a_variant_constructs_with_its_registered_schema() {
    let mut induct_decls = BTreeMap::new();
    induct_decls.insert(nominal("Opt"), opt_induct());
    let body = curios_core::Term::variant(
        nominal("Opt"),
        Vec::<curios_core::Term>::new(),
        curios_core::Atom::from("some"),
        [nat_lit(6)],
    );
    let fixture = curios_core::Program {
        declarations: curios_core::test_support::declaring(
            curios_core::Declarations {
                items: Vec::new().into(),
            },
            induct_decls,
            [],
            [],
        ),
        entrypoint: curios_core::Entrypoint { body, type_: None },
    };
    let erased = erase(&fixture, opt_type());
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
items
  Functions
    function ~f0$/Opt/none()
      Let ~v0 = Construct ~t0 []
      Return ~v0
  Functions
    function ~f1$/Opt/some(~v1$x)
      Let ~v2 = Construct ~t1 [~v1$x]
      Return ~v2
entry
  Let ~v3 = Construct ~t1 [Nat(6)]
  Return ~v3
"
    );
    // The family the construction registered against, asked of the arena the header renders from: a nullary `none` and a `some` carrying one `Nat`, with `~t1` — the constructed one — the second.
    let [family] = erased.families() else {
        panic!("the fixture registers one family");
    };
    let [none, some] = family.constructors[..] else {
        panic!("Opt has two constructors");
    };
    assert!(
        erased
            .constructor(none)
            .expect("none is registered")
            .fields
            .is_empty()
    );
    assert_eq!(
        erased
            .constructor(some)
            .expect("some is registered")
            .fields
            .iter()
            .map(|field| field.shape)
            .collect::<Vec<_>>(),
        vec![curios_anf::FieldShape::Number]
    );
}

/// A row is its declaration's. The item declaring `Opt` registers the family, each field's shape with it; an item that constructs an `Opt` imports what it reads of the family, its count and the one constructor it builds, at its position and width and saying nothing of a field; and a program holds one family, the declaration's.
#[test]
fn a_row_is_registered_by_the_item_that_declares_it() {
    let mut induct_decls = BTreeMap::new();
    induct_decls.insert(nominal("Opt"), opt_induct());
    let former = curios_core::Item::Def(Box::new(curios_core::Definition {
        name: nominal("Opt"),
        kind: curios_core::DefinitionKind::Authored,
        universe_context: curios_core::UniverseContext::empty(),
        proof: false,
        value_sort: None,
        type_: curios_core::Term::type_ground(),
        body: opt_type(),
    }));
    let six = definition(
        "six",
        opt_type(),
        curios_core::Term::variant(
            nominal("Opt"),
            Vec::<curios_core::Term>::new(),
            curios_core::Atom::from("some"),
            [nat_lit(6)],
        ),
    );
    let fixture = curios_core::Program {
        declarations: curios_core::test_support::declaring(
            curios_core::Declarations {
                items: vec![former, six].into(),
            },
            induct_decls,
            [],
            [],
        ),
        entrypoint: curios_core::Entrypoint {
            body: reference("six"),
            type_: None,
        },
    };
    // The shapes of `some`'s payload in the one family `module` holds, the constructor at its second position.
    let payload = |module: &curios_anf::Module| {
        let [family] = module.families() else {
            panic!("the module holds one family");
        };
        let some = family
            .constructors
            .iter()
            .copied()
            .find(|&constructor| module.constructor_position(constructor) == Some(1))
            .expect("the module holds some");

        module
            .constructor(some)
            .expect("some is registered")
            .fields
            .iter()
            .map(|field| field.shape)
            .collect::<Vec<_>>()
    };

    let unit = erase_alone(&fixture.declarations.clone()).expect("the unit erases");
    let fragment = |name: &str| {
        unit.find(&nominal(name), Sorts::NONE)
            .expect("the unit declares it")
            .module()
    };
    assert_eq!(
        payload(fragment("Opt")),
        vec![curios_anf::FieldShape::Number]
    );
    assert_eq!(
        payload(fragment("six")),
        vec![curios_anf::FieldShape::Opaque]
    );
    let imported = fragment("six");
    assert_eq!(imported.families()[0].constructors.len(), 1);
    assert_eq!(
        imported.imports().families().values().collect::<Vec<_>>(),
        [&2]
    );

    assert_eq!(
        payload(&erase(&fixture, opt_type())),
        vec![curios_anf::FieldShape::Number]
    );
}

#[test]
fn a_multi_field_tuple_shares_the_width_schema() {
    let a = fresh(Some("a"));
    let b = fresh(Some("b"));
    let pair = fresh(Some("pair"));
    let tuple_type = curios_core::Term::tuple_type([
        (
            a,
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        ),
        (
            b,
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        ),
    ]);
    let body = curios_core::Term::let_(
        &pair,
        tuple_type.clone(),
        curios_core::Term::tuple([nat_lit(1), nat_lit(2)]),
        curios_core::Term::proj(curios_core::Term::free_var(&pair), 1),
    );
    let erased = erase(
        &module(Vec::new(), body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Let ~v0$pair = Product ~p0 [Nat(1), Nat(2)]
  Let ~v1 = Project ~p0.1 ~v0$pair
  Return ~v1
"
    );
    // The width row itself — that it is the interned shared one, which is the test's subject.
    let [schema] = erased.products() else {
        panic!("the fixture registers one schema");
    };
    assert!(schema.is_shared());
    assert_eq!(schema.width(), 2);
}

/// `(P : Prop, p : P) -> P`, a proposition, beside a proof of it.
fn proven() -> (curios_core::Term, curios_core::Term) {
    let p = fresh(Some("P"));
    let proof = fresh(Some("p"));
    let binders = [
        (p, curios_core::Term::prop()),
        (proof, curios_core::Term::free_var(&p)),
    ];

    (
        curios_core::Term::func_type(binders.clone(), curios_core::Term::free_var(&p)),
        curios_core::Term::func(binders, curios_core::Term::free_var(&proof)),
    )
}

// The proof is a member of the type and no field of the value, so the pair is its number.
#[test]
fn an_anonymous_tuple_has_no_field_for_its_proof() {
    let nat = || curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let (proposition, proof) = proven();
    let sub = fresh(Some("sub"));
    let body = curios_core::Term::let_(
        &sub,
        curios_core::Term::tuple_type([(fresh(Some("x")), nat()), (fresh(Some("w")), proposition)]),
        curios_core::Term::tuple([nat_lit(9), proof]),
        curios_core::Term::proj(curios_core::Term::free_var(&sub), 0),
    );
    let erased = erase(&module(Vec::new(), body), nat());
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Return Nat(9)
"
    );
}

// A member after the proof is read at the place it has among those kept.
#[test]
fn a_member_after_a_proof_is_read_at_its_place_among_those_kept() {
    let nat = || curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
    let (proposition, proof) = proven();
    let triple = fresh(Some("triple"));
    let body = curios_core::Term::let_(
        &triple,
        curios_core::Term::tuple_type([
            (fresh(Some("a")), nat()),
            (fresh(Some("w")), proposition),
            (fresh(Some("b")), nat()),
        ]),
        curios_core::Term::tuple([nat_lit(1), proof, nat_lit(2)]),
        curios_core::Term::proj(curios_core::Term::free_var(&triple), 2),
    );
    let erased = erase(&module(Vec::new(), body), nat());
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Let ~v0$triple = Product ~p0 [Nat(1), Nat(2)]
  Let ~v1 = Project ~p0.1 ~v0$triple
  Return ~v1
"
    );
}

#[test]
fn an_anonymous_tuple_keeps_a_field_for_a_type() {
    let x = fresh(Some("x"));
    let w = fresh(Some("w"));
    let sub = fresh(Some("sub"));
    let p = fresh(Some("P"));
    // `{ x : Nat, w : Prop }` holds a proposition, which is a type, beside its number, and is two fields, the type's holding the unit constant: a reader that knows `w`'s type as a variable reads two.
    let subset_type = curios_core::Term::tuple_type([
        (
            x,
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        ),
        // Quantifying over `Prop` lands a level up.
        (
            w,
            curios_core::Term::prop_at(curios_core::Level::constant(1)),
        ),
    ]);
    let body = curios_core::Term::let_(
        &sub,
        subset_type.clone(),
        curios_core::Term::tuple([
            nat_lit(9),
            curios_core::Term::func_type(
                [(p, curios_core::Term::prop())],
                curios_core::Term::free_var(&p),
            ),
        ]),
        curios_core::Term::proj(curios_core::Term::free_var(&sub), 0),
    );
    let erased = erase(
        &module(Vec::new(), body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Let ~v0$sub = Product ~p0 [Nat(9), Unit]
  Let ~v1 = Project ~p0.0 ~v0$sub
  Return ~v1
"
    );
}

// The scrutinee is read through a definition, as a program's is: a match written on `true` itself has an arm no value takes, which is erased as one nothing reaches.
#[test]
fn a_bool_match_erases_to_a_switch_bool() {
    // match b | false => 10 | true => 20
    let items = vec![definition(
        "b",
        curios_core::Term::intrinsic(curios_core::Intrinsic::BoolType),
        curios_core::Term::intrinsic(curios_core::Intrinsic::Bool(true)),
    )];
    let body = curios_core::Term::bool_match(
        reference("b"),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        nat_lit(10),
        nat_lit(20),
    );
    let erased = erase(
        &module(items, body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Let ~v0 = SwitchBool Bool(true)
    false
      Return Nat(10)
    true
      Return Nat(20)
  Return ~v0
"
    );
}

#[test]
fn a_nat_match_peels_to_a_dispatch() {
    let pred = fresh(Some("pred"));
    // match n | 0 => 0 | pred + 1 => pred
    let items = vec![definition(
        "n",
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        nat_lit(5),
    )];
    let body = curios_core::Term::nat_match(
        reference("n"),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        nat_lit(0),
        &pred,
        curios_core::Term::free_var(&pred),
    );
    let erased = erase(
        &module(items, body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Let ~v1 = Switch Nat(5)
    case 0
      Return Nat(0)
    default
      Let ~v0$pred = Operation NatSub [Nat(5), Nat(1)]
      Return ~v0$pred
  Return ~v1
"
    );
}

#[test]
fn a_list_match_erases_to_one_peel() {
    let h = fresh(Some("h"));
    let t = fresh(Some("t"));
    // match xs | [] => 0 | [h, ..t] => h
    let list_ty = curios_core::Term::intrinsic(curios_core::Intrinsic::ListType(
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    ));
    let items = vec![definition(
        "xs",
        list_ty,
        curios_core::Term::intrinsic(curios_core::Intrinsic::List {
            element: curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            items: vec![nat_lit(1)].into(),
        }),
    )];
    let body = curios_core::Term::list_match(
        reference("xs"),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        nat_lit(0),
        &[&h, &t],
        curios_core::Term::free_var(&h),
    );
    let erased = erase(
        &module(items, body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
items
  Let ~v0$/xs = Sequence ListBuild [Nat(1)]
entry
  Let ~v3 = UnconsSequence List ~v0$/xs
    empty
      Return Nat(0)
    cons(~v1$h, ~v2$t)
      Return ~v1$h
  Return ~v3
"
    );
}

// The scrutinee is read through a definition, as a program's is: a match written on `some(6)` itself has an arm no value takes, which is erased as one nothing reaches.
#[test]
fn a_variant_match_binds_payload_without_projections() {
    let x = fresh(Some("x"));
    let mut induct_decls = BTreeMap::new();
    induct_decls.insert(nominal("Opt"), opt_induct());
    let six = definition(
        "six",
        opt_type(),
        curios_core::Term::variant(
            nominal("Opt"),
            Vec::<curios_core::Term>::new(),
            curios_core::Atom::from("some"),
            [nat_lit(6)],
        ),
    );
    let body = curios_core::Term::induct_match(
        nominal("Opt"),
        reference("six"),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        [
            ("none", Vec::<curios_core::Free>::new(), nat_lit(0)),
            ("some", vec![x], curios_core::Term::free_var(&x)),
        ],
    );
    let fixture = curios_core::Program {
        declarations: curios_core::test_support::declaring(
            curios_core::Declarations {
                items: vec![six].into(),
            },
            induct_decls,
            [],
            [],
        ),
        entrypoint: curios_core::Entrypoint { body, type_: None },
    };
    let erased = erase(
        &fixture,
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
items
  Functions
    function ~f0$/Opt/none()
      Let ~v0 = Construct ~t0 []
      Return ~v0
  Functions
    function ~f1$/Opt/some(~v1$x)
      Let ~v2 = Construct ~t1 [~v1$x]
      Return ~v2
  Let ~v3$/six = Construct ~t1 [Nat(6)]
entry
  Let ~v5 = MatchVariant ~d0 ~v3$/six
    arm ~t0()
      Return Nat(0)
    arm ~t1(~v4$x)
      Return ~v4$x
  Return ~v5
"
    );
}

#[test]
fn a_compound_scrutinee_is_erased_once() {
    let x = fresh(Some("x"));
    let pred = fresh(Some("pred"));
    // The scrutinee is a call, and both the dispatch and the predecessor (`n - 1`) read it: it is erased once, and the predecessor is computed from the operand it was bound to.
    let io_read = curios_core::Term::apply(reference("read"), [nat_lit(0)]);
    let items = vec![definition(
        "read",
        curios_core::Term::func_type(
            [(
                x,
                curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            )],
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        ),
        curios_core::Term::func(
            [(
                x,
                curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            )],
            curios_core::Term::free_var(&x),
        ),
    )];
    let body = curios_core::Term::nat_match(
        io_read,
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        nat_lit(0),
        &pred,
        curios_core::Term::free_var(&pred),
    );
    let erased = erase(
        &module(items, body),
        curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
    );
    let read = erased.function_ids().next().expect("the read function");
    let applications = bound(&erased)
        .filter(|rhs| {
            matches!(
                rhs,
                curios_anf::Rhs::Apply {
                    callee: curios_anf::Atom::Function(callee),
                    ..
                } if *callee == read
            )
        })
        .count();
    assert_eq!(
        applications, 1,
        "the compound scrutinee is applied exactly once"
    );
}

/// A no-parameter family with the single unary constructor `mk(x: payload)`.
fn unary_induct(payload: curios_core::Term) -> curios_core::InductDecl {
    let x = fresh(Some("x"));
    curios_core::InductDecl::new(
        curios_core::UniverseContext::empty(),
        curios_core::Telescope::done(curios_core::Telescope::done(())),
        Vec::from([(
            curios_core::Atom::from("mk"),
            curios_core::test_support::case(
                0,
                curios_core::Telescope::build([(x, payload)], Vec::new()),
                vec![Plicity::Explicit],
            ),
        )])
        .try_into()
        .unwrap(),
        curios_core::GroundSort::Type(curios_core::Level::zero()),
        true,
    )
}

/// The payload-shape classifier chases newtype chains and terminates on cycles: a payload wrapped in two single-field structs lands on `Nat` and records `Number`; a payload whose single-constructor family names itself is `Opaque` because the visited guard cuts the cycle, a struct holding itself through its fields alone being refused where it is declared; a boxed `Flt` payload records its carrier, `Flt`.
#[test]
fn payload_shapes_chase_newtype_chains_and_terminate_on_cycles() {
    let mut struct_decls = BTreeMap::new();
    struct_decls.insert(
        nominal("Meters"),
        newtype_struct(
            "m",
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        ),
    );
    struct_decls.insert(
        nominal("Outer"),
        newtype_struct("o", struct_type_of("Meters")),
    );
    let induct_type = |family: &str| {
        curios_core::Term::induct_type(
            nominal(family),
            Vec::<curios_core::Term>::new(),
            Vec::<curios_core::Term>::new(),
        )
    };
    let mut induct_decls = BTreeMap::new();
    induct_decls.insert(nominal("Wrapped"), unary_induct(struct_type_of("Outer")));
    induct_decls.insert(
        nominal("Boxed"),
        unary_induct(curios_core::Term::intrinsic(
            curios_core::Intrinsic::FltType,
        )),
    );
    // A payload whose type is itself a single-constructor family chases through it — the collapsed encoding makes such a family *be* its payload — while a recursive single-constructor family terminates at the visited guard.
    induct_decls.insert(
        nominal("Inner"),
        unary_induct(curios_core::Term::intrinsic(
            curios_core::Intrinsic::NatType,
        )),
    );
    induct_decls.insert(nominal("Chained"), unary_induct(induct_type("Inner")));
    induct_decls.insert(nominal("Selfy"), unary_induct(induct_type("Selfy")));

    // A program holds the families its entry reaches, and the classifier reads the declared field types: each family is built by a function of its payload, so one no value inhabits is reached as readily as the others.
    let building = |family: &str, payload: curios_core::Term| {
        let value = fresh(Some("v"));
        (
            curios_core::Term::func(
                [(value, payload.clone())],
                curios_core::Term::variant(
                    nominal(family),
                    Vec::<curios_core::Term>::new(),
                    curios_core::Atom::from("mk"),
                    [curios_core::Term::free_var(&value)],
                ),
            ),
            curios_core::Term::func_type([(value, payload)], induct_type(family)),
        )
    };
    let (built, types): (Vec<_>, Vec<_>) = [
        ("Wrapped", struct_type_of("Outer")),
        (
            "Boxed",
            curios_core::Term::intrinsic(curios_core::Intrinsic::FltType),
        ),
        ("Chained", induct_type("Inner")),
        ("Selfy", induct_type("Selfy")),
    ]
    .into_iter()
    .map(|(family, payload)| building(family, payload))
    .unzip();
    let body = curios_core::Term::tuple(built);
    let expected = curios_core::Term::tuple_type(
        ["a", "b", "c", "d"]
            .into_iter()
            .map(|label| fresh(Some(label)))
            .zip(types),
    );
    let fixture = curios_core::Program {
        declarations: curios_core::test_support::declaring(
            curios_core::Declarations {
                items: Vec::new().into(),
            },
            induct_decls,
            struct_decls,
            [],
        ),
        entrypoint: curios_core::Entrypoint { body, type_: None },
    };
    let erased = erase(&fixture, expected);

    assert_eq!(
        payload(&erased, "/Wrapped"),
        vec![("x", curios_anf::FieldShape::Number)]
    );
    // `Boxed` holds a `Flt`, and the recorder names that carrier rather than merely withholding `immediate`.
    assert_eq!(
        payload(&erased, "/Boxed"),
        vec![("x", curios_anf::FieldShape::Flt)]
    );
    assert_eq!(
        payload(&erased, "/Chained"),
        vec![("x", curios_anf::FieldShape::Number)]
    );
    assert_eq!(
        payload(&erased, "/Selfy"),
        vec![("x", curios_anf::FieldShape::Opaque)]
    );
}

/// A handle is an i31 or a reference its host made, so a payload that holds one records no shape: nothing may be read off it that only one of the two has.
#[test]
fn a_payload_that_holds_a_handle_records_no_shape() {
    let handle = || curios_core::Term::intrinsic(curios_core::Intrinsic::HandleType);
    let mut induct_decls = BTreeMap::new();
    induct_decls.insert(nominal("Kept"), unary_induct(handle()));

    let value = fresh(Some("v"));
    let body = curios_core::Term::func(
        [(value, handle())],
        curios_core::Term::variant(
            nominal("Kept"),
            Vec::<curios_core::Term>::new(),
            curios_core::Atom::from("mk"),
            [curios_core::Term::free_var(&value)],
        ),
    );
    let kept = curios_core::Term::induct_type(
        nominal("Kept"),
        Vec::<curios_core::Term>::new(),
        Vec::<curios_core::Term>::new(),
    );
    let fixture = curios_core::Program {
        declarations: curios_core::test_support::declaring(
            curios_core::Declarations {
                items: Vec::new().into(),
            },
            induct_decls,
            BTreeMap::new(),
            [],
        ),
        entrypoint: curios_core::Entrypoint { body, type_: None },
    };
    let erased = erase(
        &fixture,
        curios_core::Term::func_type([(value, handle())], kept),
    );

    assert_eq!(
        payload(&erased, "/Kept"),
        vec![("x", curios_anf::FieldShape::Opaque)]
    );
}

#[test]
fn an_integers_switch_erases_to_a_switch_keyed_by_integers() {
    let keys = curios_core::Keyed::new(vec![
        (Integer::from(-1i32), nat_lit(10)),
        (Integer::from(2i32), nat_lit(20)),
    ])
    .expect("ascending keys");
    // Over a parameter, so no key is refuted by what the head is and each case erases as written.
    let i = fresh(Some("i"));
    let int_type = curios_core::Term::intrinsic(curios_core::Intrinsic::IntType);
    let body = curios_core::Term::func(
        [(i, int_type.clone())],
        curios_core::Term::from(curios_core::Subterm::Match(curios_core::Match {
            head: curios_core::Term::free_var(&i),
            goal: curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            cases: curios_core::Cases::Switch {
                keys: curios_core::Keys::Int(keys),
                default: nat_lit(99),
            },
        })),
    );
    let erased = erase(
        &module(Vec::new(), body),
        curios_core::Term::func_type(
            [(i, int_type)],
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        ),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Functions
    function ~f0$main/1(~v0$i)
      Let ~v1 = Switch ~v0$i
        case -1
          Return Nat(10)
        case +2
          Return Nat(20)
        default
          Return Nat(99)
      Return ~v1
  Return ~f0$main/1
"
    );
}

#[test]
fn a_bytes_switch_erases_to_its_codes_switch() {
    let keys = curios_core::Keyed::new(vec![(0x41u8, nat_lit(10)), (0x42u8, nat_lit(20))])
        .expect("ascending keys");
    // Over a parameter, so no key is refuted by what the head is and each case erases as written.
    let b = fresh(Some("b"));
    let byte_type = curios_core::Term::intrinsic(curios_core::Intrinsic::ByteType);
    let body = curios_core::Term::func(
        [(b, byte_type.clone())],
        curios_core::Term::from(curios_core::Subterm::Match(curios_core::Match {
            head: curios_core::Term::free_var(&b),
            goal: curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            cases: curios_core::Cases::Switch {
                keys: curios_core::Keys::Byte(keys),
                default: nat_lit(99),
            },
        })),
    );
    let erased = erase(
        &module(Vec::new(), body),
        curios_core::Term::func_type(
            [(b, byte_type)],
            curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
        ),
    );
    assert_eq!(
        curios_anf::test_support::shape(&erased),
        "\
entry
  Functions
    function ~f0$main/1(~v0$b)
      Let ~v1$code = Operation ByteToNat [~v0$b]
      Let ~v2 = Switch ~v1$code
        case 65
          Return Nat(10)
        case 66
          Return Nat(20)
        default
          Return Nat(99)
      Return ~v2
  Return ~f0$main/1
"
    );
}

/// A field of a family whose constructors all carry nothing is always an immediate, its constructor's number, where a field of a family with one that carries something names the family.
#[test]
fn a_payload_of_a_family_that_carries_nothing_is_an_immediate() {
    let family = |name: &str| {
        curios_core::Term::induct_type(
            nominal(name),
            Vec::<curios_core::Term>::new(),
            Vec::<curios_core::Term>::new(),
        )
    };
    let bare = |tag: &str| {
        (
            curios_core::Atom::from(tag),
            curios_core::test_support::case(0, curios_core::Telescope::done(Vec::new()), vec![]),
        )
    };
    let color = curios_core::InductDecl::new(
        curios_core::UniverseContext::empty(),
        curios_core::Telescope::done(curios_core::Telescope::done(())),
        Vec::from([bare("red"), bare("green")]).try_into().unwrap(),
        curios_core::GroundSort::Type(curios_core::Level::zero()),
        true,
    );
    let mut induct_decls = BTreeMap::new();
    induct_decls.insert(nominal("Color"), color);
    induct_decls.insert(nominal("Opt"), opt_induct());
    induct_decls.insert(nominal("Painted"), unary_induct(family("Color")));
    induct_decls.insert(nominal("Held"), unary_induct(family("Opt")));

    let holding = |held: &str, payload: &str| {
        let value = fresh(Some("v"));
        let built = curios_core::Term::variant(
            nominal(held),
            Vec::<curios_core::Term>::new(),
            curios_core::Atom::from("mk"),
            [curios_core::Term::free_var(&value)],
        );
        (
            curios_core::Term::func([(value, family(payload))], built),
            curios_core::Term::func_type([(value, family(payload))], family(held)),
        )
    };
    let shape = |held: &str, payload_name: &str| {
        let (body, type_) = holding(held, payload_name);
        let fixture = curios_core::Program {
            declarations: curios_core::test_support::declaring(
                curios_core::Declarations {
                    items: Vec::new().into(),
                },
                induct_decls.clone(),
                BTreeMap::new(),
                [],
            ),
            entrypoint: curios_core::Entrypoint { body, type_: None },
        };
        let erased = erase(&fixture, type_);
        let [(_, shape)] = payload(&erased, &format!("/{held}"))[..] else {
            panic!("{held} carries one payload");
        };
        shape
    };

    assert_eq!(shape("Painted", "Color"), curios_anf::FieldShape::Immediate);
    assert!(matches!(
        shape("Held", "Opt"),
        curios_anf::FieldShape::Family(_)
    ));
}
