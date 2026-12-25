//! Universe levels and roles the lowering assigns, cumulativity, and the instance a concept's method is called at.

use {
    crate::into_core::test_support::*,
    crate::*,
    curios_common::Qualifier,
    curios_surface::{Entrypoint, LoweredSort, SortKey},
    std::collections::BTreeMap,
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
            (SortKey(0), curios_core::UniverseRole::Generalizable),
            (SortKey(0), curios_core::UniverseRole::Flexible),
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
    let sorted = |sorts: Vec<LoweredSort>| {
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
