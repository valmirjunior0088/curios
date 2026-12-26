//! Differential mutation of an elaborated module: the certifier must refuse a body it has no reason to accept.
//!
//! Filed among the rules because it attacks the walk every rule's verdict passes through, rather than any one rule.

use {
    curios_core::{Build, Definitions, Item, Program, Term},
    curios_module::{RootSource, SYNTAX},
    curios_pipeline::{Judging, test_support::*},
    curios_surface::Entrypoint,
    curios_surface::Faithful,
};

/// The compile path's walk over one fixture. Mutation edits bodies and sorts, never metavariables, so the zonk evidence re-projects for every mutant — and the certifier, not the wrapper, is what must catch the mutation.
fn recheck(program: &Program, budget: u64) -> Vec<curios_cert::Refusal> {
    recheck_with_prelude(
        program,
        &Judging {
            budget,
            ..Judging::default()
        },
    )
}
/// Programs whose items sit at deliberately varied types — intrinsic, propositional, functional, indexed, and nominal — so the property is exercised against more than one shape of declaration. None declares anything at a sort, which is what makes [`foreign_body`] foreign to all of them.
const SUBJECTS: &[(&str, &str)] = &[
    (
        "values and a proof",
        r#"
        use /std/{Nat, Bool, Eq}
        let count : Nat = 3;
        let flag : Bool = true;
        let same : Eq()(1, 1) = Eq/refl();
        let twice(n : Nat) -> Nat => n + n;
        /std/print(Nat/to_str(twice(count)))
        "#,
    ),
    (
        "an indexed family and its inhabitant",
        r#"
        use /std/{Nat, List}
        let pair : List/Sized(Nat, 2) = List/Sized/cons(1, List/Sized/cons(2, List/Sized/nil()));
        let length : Nat = 2;
        /std/print(Nat/to_str(length))
        "#,
    ),
    (
        "a structure and a concept witness",
        r#"
        use /std/{Nat, Str, Show}
        struct Point : pub Type { x : Nat, y : Nat }
        let origin : Point = Point { x = 0, y = 0 };
        let shown : Str = Show/show(origin.x);
        /std/print(shown)
        "#,
    ),
];

/// A term foreign to every *value* type: the sort itself.
///
/// Picking a literal would mean recognizing the declaration it belongs to, and a declared type is rarely the intrinsic it reduces to — `Nat` reaches the certifier as `/sys/Nat/Nat`, so a structural test for `Intrinsic::NatType` misses it and substitutes a `0` that is perfectly well typed. `Type` inhabits no value type at all, which needs no recognition to be sure of; the subject below accordingly declares nothing at a sort.
fn foreign_body() -> Term {
    Term::type_ground()
}

/// Where `definitions`' `let` items sit.
///
/// Every item is the entry program's own: the prelude reaches a compilation as scope rather than as items copied in front of it, so there is nothing here to filter out.
fn lets(definitions: &Definitions) -> Vec<usize> {
    definitions
        .items
        .iter()
        .enumerate()
        .filter_map(|(index, item)| match item {
            Item::Let(_) => Some(index),
            Item::Rec(_) | Item::Nominal(_) | Item::Foreign(_) => None,
        })
        .collect()
}

/// Every mutant of every subject must be refused, and each unmutated subject accepted.
#[test]
fn every_body_replaced_by_a_foreign_term_is_refused() {
    let mut mutated = 0;

    for (description, source) in SUBJECTS {
        let entrypoint = source
            .parse::<Entrypoint>()
            .unwrap_or_else(|error| panic!("{description}: the subject parses: {error:?}"));
        let Typechecked {
            program,
            obligations,
            ..
        } = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
            .unwrap_or_else(|error| panic!("{description}: the subject type-checks:\n{error}"));
        assert!(
            obligations.is_empty(),
            "{description}: the subject carries an erasure obligation, so it is the wrong control",
        );
        assert!(
            recheck(&program, curios_core::DEFAULT_BUDGET).is_empty(),
            "{description}: the unmutated subject must be accepted, or every mutant passes for the wrong reason",
        );

        for index in lets(&program.definitions) {
            let Item::Let(definition) = &program.definitions.items[index] else {
                unreachable!("the index came from a `let`");
            };

            let mut mutant: Program = program.clone();
            let Item::Let(target) = &mut mutant.definitions.items[index] else {
                unreachable!("the item was a `let` a moment ago");
            };
            target.body = foreign_body();

            assert!(
                !recheck(&mutant, curios_core::DEFAULT_BUDGET).is_empty(),
                "{description}: the certifier accepted `{}` at `{}` with a body of another type entirely",
                definition.name.faithful(),
                definition.type_.faithful(&SYNTAX),
            );
            mutated += 1;
        }
    }

    assert!(
        mutated >= 8,
        "the subjects stopped exercising the property: only {mutated} items were mutated",
    );
}

/// The same property from the other side: keep each body and give it another item's declared type.
///
/// Body substitution asks whether the certifier notices a term that cannot inhabit its type; this asks whether it notices a *type* nothing in place inhabits. The two fail differently — the first is caught where the body is checked, the second can also surface downstream, where a consumer of the retyped definition stops fitting — and a checker that tracked only one of them would pass the earlier test and fail this one.
///
/// Pairs whose declared types are structurally identical are skipped: swapping those is not a mutation at all.
#[test]
fn every_type_replaced_by_another_item_s_is_refused() {
    let mut mutated = 0;

    for (description, source) in SUBJECTS {
        let entrypoint = source
            .parse::<Entrypoint>()
            .unwrap_or_else(|error| panic!("{description}: the subject parses: {error:?}"));
        let program = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
            .unwrap_or_else(|error| panic!("{description}: the subject type-checks:\n{error}"))
            .program;

        let declared = lets(&program.definitions)
            .into_iter()
            .map(|index| match &program.definitions.items[index] {
                Item::Let(definition) => (index, definition.type_.clone()),
                Item::Rec(_) | Item::Nominal(_) | Item::Foreign(_) => {
                    unreachable!("the index came from a `let`")
                }
            })
            .collect::<Vec<_>>();

        for (index, _) in &declared {
            for (other, replacement) in &declared {
                let Item::Let(definition) = &program.definitions.items[*index] else {
                    unreachable!("the index came from a `let`");
                };
                if other == index || definition.type_ == *replacement {
                    continue;
                }

                let mut mutant: Program = program.clone();
                let Item::Let(target) = &mut mutant.definitions.items[*index] else {
                    unreachable!("the item was a `let` a moment ago");
                };
                target.type_ = replacement.clone();

                assert!(
                    !recheck(&mutant, curios_core::DEFAULT_BUDGET).is_empty(),
                    "{description}: the certifier accepted `{}` redeclared at `{replacement:?}`",
                    definition.name.faithful(),
                );
                mutated += 1;
            }
        }
    }

    assert!(
        mutated >= 12,
        "the subjects stopped exercising the property: only {mutated} pairs were swapped",
    );
}

/// Programs that differ only in an index, so a body grafted from one into the other is well formed and wrong in exactly one respect.
///
/// The two classes above substitute something obviously foreign — a sort, or an unrelated declaration's type. A checker could refuse both while tracking nothing finer than the shape of a term. These pairs remove that escape: the grafted body is a genuine, well-typed vector, built from the same constructors at the same element type, and the *only* thing wrong with it is its length. Refusing it requires the indices to be carried through the constructor telescope and compared, which is the whole of what a dependent checker is for.
const GRAFTS: &[(&str, &str, &str)] = &[
    (
        "a vector of the wrong length",
        r#"
        use /std/{Nat, List}
        let subject : List/Sized(Nat, 2) = List/Sized/cons(1, List/Sized/cons(2, List/Sized/nil()));
        /std/print("donor")
        "#,
        r#"
        use /std/{Nat, List}
        let subject : List/Sized(Nat, 3) = List/Sized/cons(1, List/Sized/cons(2, List/Sized/cons(3, List/Sized/nil())));
        /std/print("host")
        "#,
    ),
    (
        "an equation between the wrong pair",
        r#"
        use /std/{Nat, Eq}
        let subject : Eq()(1, 1) = Eq/refl();
        /std/print("donor")
        "#,
        r#"
        use /std/{Nat, Eq}
        let subject : Eq()(2, 2) = Eq/refl();
        /std/print("host")
        "#,
    ),
];

/// Elaborate `source` and return the program.
fn elaborated(description: &str, source: &str) -> Program {
    let entrypoint = source
        .parse::<Entrypoint>()
        .unwrap_or_else(|error| panic!("{description}: the subject parses: {error:?}"));
    typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
        .unwrap_or_else(|error| panic!("{description}: the subject type-checks:\n{error}"))
        .program
}

/// A body grafted from a program that differs only in an index must be refused by the host.
#[test]
fn a_body_grafted_across_an_index_is_refused() {
    for (description, donor_source, host_source) in GRAFTS {
        let donor = elaborated(description, donor_source);
        let host = elaborated(description, host_source);

        let donated = donor
            .definitions
            .items
            .iter()
            .find_map(|item| match item {
                Item::Let(definition)
                    if definition.name.faithful().to_string().ends_with("subject") =>
                {
                    Some(definition.body.clone())
                }
                _ => None,
            })
            .unwrap_or_else(|| panic!("{description}: the donor declares `subject`"));

        assert!(
            recheck(&host, curios_core::DEFAULT_BUDGET).is_empty(),
            "{description}: the host must be accepted before anything is grafted into it",
        );

        let mut grafted: Program = host.clone();
        let target = grafted
            .definitions
            .items
            .iter_mut()
            .find_map(|item| match item {
                Item::Let(definition)
                    if definition.name.faithful().to_string().ends_with("subject") =>
                {
                    Some(definition)
                }
                _ => None,
            })
            .unwrap_or_else(|| panic!("{description}: the host declares `subject`"));
        target.body = donated;

        assert!(
            !recheck(&grafted, curios_core::DEFAULT_BUDGET).is_empty(),
            "{description}: the certifier accepted a body whose index disagrees with its declaration",
        );
    }
}
