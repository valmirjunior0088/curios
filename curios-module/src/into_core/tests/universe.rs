//! Universe levels and roles the lowering assigns, cumulativity, and the instance a concept's method is called at.

use {
    crate::into_core::test_support::*, crate::*, curios_common::Qualifier,
    curios_surface::Entrypoint, std::collections::BTreeMap,
};

#[test]
fn no_items_simple_tail() {
    assert_eq!(run("Type"), written_type(0));
}

#[test]
fn written_types_get_distinct_levels_and_lexical_roles() {
    let (program, _, _, _) = into_core(
        &"let id(@A : Type, x : A) -> A => x; Type"
            .parse::<Entrypoint>()
            .unwrap(),
        &RootSource::none(),
        syntax(),
    )
    .unwrap();

    // The declaration's written type and the entry's are each the first sort of a space of their own.
    assert_eq!(
        program.definitions.items.len(),
        1,
        "one declaration lowers to one item"
    );
    let item = &program.definitions.items[0];
    let written = sorts_in(|visit| {
        item.traverse(visit);
    })
    .into_iter()
    .chain(sorts_in(|visit| {
        program.entrypoint.traverse(visit);
    }))
    .collect::<Vec<_>>();
    assert_eq!(
        written
            .iter()
            .map(|sort| (sort.key, sort.role))
            .collect::<Vec<_>>(),
        vec![
            (
                curios_core::SortKey(0),
                curios_core::UniverseRole::Generalizable
            ),
            (curios_core::SortKey(0), curios_core::UniverseRole::Flexible),
        ],
    );
    assert!(written.iter().all(|sort| sort.written.is_some()));
}

/// A written `Sort` is one quality however many times its text is lowered, in the signature and under the lambda the definition is, and each written `Sort` is a quality of its own, counted from zero for its declaration.
#[test]
fn each_written_sort_is_one_quality_of_its_declaration() {
    let (program, _, _, _) = into_core(
        &"let first(@A : Sort, x : A) -> A => x; let both(@A : Sort, @B : Sort, x : A, y : B) -> A => x; Type"
            .parse::<Entrypoint>()
            .unwrap(),
        &RootSource::none(),
        syntax(),
    )
    .unwrap();
    let sorted = |sorts: Vec<curios_core::LoweredSort>| {
        sorts
            .into_iter()
            .filter(|sort| sort.form == curios_core::SortForm::Sort)
            .collect::<Vec<_>>()
    };

    let written = program
        .definitions
        .items
        .iter()
        .map(|item| {
            let sorts = sorted(sorts_in(|visit| {
                item.traverse(visit);
            }));
            assert!(sorts.iter().all(|sort| sort.written.is_some()));
            let keys = sorts.iter().map(|sort| sort.key.0).collect::<Vec<_>>();
            (item.declared_names()[0].faithful().to_string(), keys)
        })
        .collect::<BTreeMap<_, _>>();
    assert_eq!(
        written.into_iter().collect::<Vec<_>>(),
        vec![
            ("/both".to_string(), vec![0, 1]),
            ("/first".to_string(), vec![0])
        ]
    );
    assert!(
        sorted(sorts_in(|visit| {
            program.entrypoint.traverse(visit);
        }))
        .is_empty()
    );
}

/// A sort is left to a caller where a caller reads it: a `Sort` outside the signature of a top-level declaration is refused with what it stands in.
#[test]
fn a_sort_outside_a_signature_is_refused_with_where_it_stands() {
    for (site, source) in [
        ("a body", "let n : Type = Sort; Type"),
        ("a body", "Sort"),
        (
            "a local definition",
            "let outer(n : Type) -> Type => let inner(@A : Sort, a : A) -> A => a; n; Type",
        ),
    ] {
        let refusal = into_core(
            &source.parse::<Entrypoint>().unwrap(),
            &RootSource::none(),
            syntax(),
        )
        .map(|_| ())
        .expect_err("a `Sort` no caller states is refused");

        assert!(
            refusal
                .to_string()
                .contains(&format!("`Sort` stands in {site}")),
            "{source}: {refusal}"
        );
    }
}

/// A declaration's identities count from zero for it, so what it lowers to and how much its lowering minted are the same whatever is written before it.
#[test]
fn a_declaration_lowers_the_same_whatever_is_written_before_it() {
    let lowered = |source: &str| {
        let (program, minted, _, _) = into_core(
            &source.parse::<Entrypoint>().unwrap(),
            &RootSource::none(),
            syntax(),
        )
        .unwrap();
        let name = curios_core::Global::Authored(Qualifier::from(["id"]));
        let item = program
            .definitions
            .items
            .iter()
            .find(|item| item.declared_names().contains(&name))
            .cloned()
            .expect("the declaration lowers");
        // The item holds its holes and sorts by their keys, with the role each sort was written under.
        (item, minted.of(&name).binders)
    };
    let id = "let id(@A : Type, x : A) -> A => x;";

    let alone = lowered(&format!("{id} Type"));
    let after = lowered(&format!(
        "let first(@A : Type, @B : Type, x : A, y : B) -> A => x; {id} Type"
    ));

    assert_eq!(alone, after);
}

#[test]
fn cached_and_full_elaboration_have_identical_universe_transactions() {
    let (full, cached) = elaboration_paths(
        "let pre(@A : Type, x : A) -> A => x;\
         let user(@B : Type, x : B) -> B => pre(x);\
         user(Type)",
    );

    assert_eq!(cached, full);
}

#[test]
fn a_polymorphic_definition_instantiates_at_prop_and_type() {
    let program =
        elaborate_source_program("let id(@A : Type, x : A) -> A => x; (id(Prop), id(Type))");
    let definitions = &program.definitions;
    let definition = definitions
        .items
        .iter()
        .find_map(|item| match item {
            curios_core::Item::Let(definition)
                if definition.name.faithful().to_string() == "/id" =>
            {
                Some(definition)
            }
            _ => None,
        })
        .unwrap();
    assert_eq!(definition.universe_context.parameter_count, 1);

    let body = &program.entrypoint.body;
    let curios_core::Subterm::Tuple(tuple) = &**body else {
        panic!("the entrypoint is a tuple");
    };
    let levels = tuple
        .fields
        .iter()
        .map(|field| {
            let curios_core::Subterm::Apply(apply) = &**field else {
                panic!("each tuple field is an id application");
            };
            let curios_core::Subterm::Instance(instance) = &*apply.head else {
                panic!("each external id use is universe-instantiated");
            };
            instance.universes.levels.clone()
        })
        .collect::<Vec<_>>();
    assert_eq!(
        levels,
        vec![
            vec![curios_core::Level::constant(2)],
            vec![curios_core::Level::constant(2)],
        ]
    );
}

#[test]
fn inductive_constructor_ownership_is_explicit() {
    let definitions = elaborate_source(
        r#"
        induct Result(A : Type, E : Type) : Type
        | success(A)
        | failure(E)
        end
        Type
        "#,
    );
    // A former and a constructor by what each is made as, its entry being its own and a constructor's naming its family.
    let schemes = definitions
        .items
        .iter()
        .flat_map(|item| item.formers().into_iter().chain(item.constructors()))
        .map(|made| {
            (
                made.name,
                made.declared(),
                made.made,
                made.universe_context.parameter_count,
            )
        })
        .collect::<Vec<_>>();

    // The family, then its constructors in the order its cases are written, each made of the family's entry at its levels.
    assert_eq!(
        schemes,
        vec![
            (
                global_name("/Result"),
                curios_core::Declared::Inductive,
                curios_core::MadeKind::Former(curios_core::Declared::Inductive),
                2,
            ),
            (
                global_name("/Result/success"),
                curios_core::Declared::Constructor,
                curios_core::MadeKind::Constructor {
                    owner: Qualifier::from(["Result"]),
                    tag: curios_core::Atom::from("success"),
                },
                2,
            ),
            (
                global_name("/Result/failure"),
                curios_core::Declared::Constructor,
                curios_core::MadeKind::Constructor {
                    owner: Qualifier::from(["Result"]),
                    tag: curios_core::Atom::from("failure"),
                },
                2,
            ),
        ],
    );
}

/// `id` is applied at two different levels in one block, which a local universe scheme once served. Cumulativity carries it instead: `Prop 0 : Type 1` and `Type 0 : Type 1`, so a single monomorphic `A : Type 1` accepts both, and the level order is linear so a sup always exists. The binding therefore carries no scheme of its own — universe polymorphism belongs to declarations, which are frozen into the prelude archive and re-instantiated by later programs.
#[test]
fn cumulativity_admits_two_uses_of_a_monomorphic_local() {
    let definitions = elaborate_source(
        "let outer : {Type, Type} = let id : (@A : Type, A) -> A = (x) => x; (id(Prop), id(Type)); outer",
    );
    let definition = definitions
        .items
        .iter()
        .find_map(|item| match item {
            curios_core::Item::Let(definition)
                if definition.name.faithful().to_string() == "/outer" =>
            {
                Some(definition)
            }
            _ => None,
        })
        .unwrap();
    let curios_core::Subterm::Let(let_) = &*definition.body else {
        panic!("outer contains the local let");
    };
    assert_eq!(let_.bindings().len(), 1);
}

/// The same, one indirection further: `alias` has no annotation at all, so its type is inferred from `id` and then used at both levels.
#[test]
fn cumulativity_admits_two_uses_of_an_inferred_local_alias() {
    let definitions = elaborate_source(
        "let outer : {Type, Type} = let id : (@A : Type, A) -> A = (x) => x; let alias = id; (alias(Prop), alias(Type)); outer",
    );
    let definition = definitions
        .items
        .iter()
        .find_map(|item| match item {
            curios_core::Item::Let(definition)
                if definition.name.faithful().to_string() == "/outer" =>
            {
                Some(definition)
            }
            _ => None,
        })
        .unwrap();
    let curios_core::Subterm::Let(let_) = &*definition.body else {
        panic!("outer contains the local lets");
    };
    assert_eq!(let_.bindings().len(), 2);
}

/// A level a caller supplies stays a parameter: `@A : Type` puts the level in an argument position, so each occurrence chooses it.
#[test]
fn a_level_in_argument_position_stays_a_parameter() {
    let definitions = elaborate_source("pub let pick(@A : Type, x : A) -> A => x; pick");
    assert_eq!(universe_parameters(&definitions, "/pick"), 1);
}

/// A level occurring *only* in the result is determined, not chosen: no occurrence of `Holds` can supply it, so generalizing would mint a parameter every use site has to instantiate for nothing. Minimizing it instead is what keeps a literal's per-byte constructor applications from each minting fresh levels — see `result_sort_only_metas`.
#[test]
fn a_level_only_in_the_result_is_minimized_away() {
    let definitions = elaborate_source(
        "pub induct Unit : pub Type | only() end
         pub let Holds(x : Unit) -> Type => Unit;
         Holds",
    );
    assert_eq!(universe_parameters(&definitions, "/Unit"), 0);
    assert_eq!(universe_parameters(&definitions, "/Holds"), 0);
}

/// Superclass fields are anonymous positional slots: no namespace binding, no wrapper. Registering their empty labels would make a concept's *second* superclass collide with the first as an empty-named duplicate declaration, refusing the whole module at discovery.
#[test]
fn a_concept_with_two_superclasses_lowers() {
    run("pub concept A(T : Type) : pub Type { fa(T) -> T, }
         pub concept B(T : Type) : pub Type { fb(T) -> T, }
         pub concept C(T : Type) : pub Type {
             use A(T),
             use B(T),
             fc(T) -> T,
         }
         C");
}

/// An operator in a dependent type asks for its witness row: `probe`'s declared type only converts by unfolding `+` within `probe`'s own item, and the row satisfying it is declared *last* and referenced by no name. The read of the row's key voids the attempt at `probe`, the row elaborates, and `probe` is attempted again; nothing orders the two before elaboration.
#[test]
fn an_operator_in_a_dependent_type_elaborates_after_its_witness_row() {
    elaborate_source(
        "mod std {
             pub concept Add(A : Type) : pub Type {
                 add(A, A) -> A,
             }
         }
         use /std/{Add}
         pub induct One : pub Type
         | point()
         end
         pub induct Box : pub Type
         | box()
         end
         pub let join(a : Box, b : Box) -> Box =>
             Box/box();
         pub let Probe(b : Box) -> Type =>
             match b | box() => One end;
         pub let probe(a : Box, b : Box) -> Probe(a + b) =>
             One/point();
         satisfy Add(Box) {
             add = join,
         }
         Type",
    );
}

/// A method is called at an instance of every level of its concept, however few of them its own field names: `left` names `F`'s two levels and `right` `G`'s other two, and each is called where the concept stands at all four. A method's own `@A` is its family's domain, so a concept over one family — a monad's `pure` and `bind` — names the same levels in every method and could not tell the two readings apart.
#[test]
fn a_method_is_called_at_an_instance_of_every_level_of_its_concept() {
    let definitions = elaborate_source(
        "pub concept M(F : (Type) -> Type, G : (Type) -> Type) : pub Type {
             left(@A : Type, value : A) -> F(A),
             right(@B : Type, value : B) -> G(B),
         }
         pub let lefted(@F : (Type) -> Type, @G : (Type) -> Type, use M(F, G), @A : Type, value : A) -> F(A) =>
             M/left(@F, @G, value);
         pub let righted(@F : (Type) -> Type, @G : (Type) -> Type, use M(F, G), @B : Type, value : B) -> G(B) =>
             M/right(@F, @G, value);
         M",
    );
    // Four, against each method's own two: the point of the test is lost if the concept ever stops outrunning its methods.
    assert_eq!(universe_parameters(&definitions, "/M"), 4);
}

/// A concept's field telescope is dependent — the record pass binds each field's label for the fields after it — so a field type may name a preceding field. A call of the method states that type with every such reference projected off the witness it fills, `Eq()(w.op(w.op(x)), w.op(x))`; the field's type read in the caller's scope instead leaves `op` bound by nothing.
#[test]
fn a_concept_field_may_reference_a_preceding_field() {
    elaborate_source(
        "pub induct Eq(@A : Type) : (A, A) -> pub Prop
         | refl(@z : A) : (z, z)
         end
         pub concept Idem(A : Type) : pub Type {
             op(A) -> A,
             law(x : A) -> Eq()(op(op(x)), op(x)),
         }
         pub let lawful(@A : Type, use Idem(A), x : A) -> Eq()(Idem/op(Idem/op(x)), Idem/op(x)) =>
             Idem/law(x);
         Idem",
    );
}

/// Superclass fields occupy positions in the field telescope, with no label, and are no method. A method's call must therefore read its field type at that field's *absolute* telescope index; using its position among the non-super fields would read `law`'s type one slot early here and hand the call `op`'s.
#[test]
fn a_superclass_does_not_shift_a_dependent_field_reference() {
    elaborate_source(
        "pub induct Eq(@A : Type) : (A, A) -> pub Prop
         | refl(@z : A) : (z, z)
         end
         pub concept Base(T : Type) : pub Type { base(T) -> T, }
         pub concept Idem(A : Type) : pub Type {
             use Base(A),
             op(A) -> A,
             law(x : A) -> Eq()(op(op(x)), op(x)),
         }
         pub let lawful(@A : Type, use Idem(A), x : A) -> Eq()(Idem/op(Idem/op(x)), Idem/op(x)) =>
             Idem/law(x);
         Idem",
    );
}
