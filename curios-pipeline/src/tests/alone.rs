//! Texts elaborated with nothing before them, the library included: the levels and the instances their declarations come to, and what a declaration, a constructor and a method are made as.

use {
    curios_common::{Qualifier, test_support::*},
    curios_core::{Definitions, Global, Program},
    curios_elab::{
        Context, ElaboratedUnit, Established, Tail, elaborate_and_zonk_program,
        elaborate_and_zonk_unit,
    },
    curios_module::{LoweredEntry, RootSource, into_core_with_prelude},
    curios_surface::Entrypoint,
};

/// `src` lowered as an entry, against the registry a suite beneath the library spells.
fn lowered(src: &str) -> LoweredEntry {
    into_core_with_prelude(
        &src.parse::<Entrypoint>().unwrap(),
        &RootSource::none().tested(),
        &[],
        &SYNTAX,
    )
    .unwrap()
}

/// `src` elaborated as a program against `established`, its entry inferred.
fn elaborate_program(src: &str, established: &Established<'_>) -> Program {
    let entry = lowered(src);
    let (definitions, entrypoint) = elaborate_and_zonk_program(
        &mut Context::with_default_budget(SYNTAX),
        established,
        &entry.program.definitions,
        entry.names.mounts(),
        &entry.minted,
        Tail::Entry(&entry.program.entrypoint),
    )
    .unwrap();

    Program {
        definitions,
        entrypoint: entrypoint
            .expect("nothing here fails to parse, so nothing withholds the entry"),
    }
}

/// `src` elaborated with nothing in scope, and the term it closes with.
fn elaborate_source_program(src: &str) -> Program {
    elaborate_program(src, &Established::nothing())
}

/// The module `src` elaborates to with nothing in scope.
fn elaborate_source(src: &str) -> Definitions {
    elaborate_source_program(src).definitions
}

/// `src` elaborated whole, and again over its first item elaborated as a unit before it.
fn elaboration_paths(src: &str) -> (Program, Program) {
    let entry = lowered(src);
    assert!(entry.program.definitions.items.len() >= 2);

    let mut prefix = entry.program.definitions.clone();
    prefix.items = prefix.items.iter().take(1).cloned().collect();
    let nothing = Established::nothing();
    let mounts = entry.names.mounts();
    let ElaboratedUnit {
        definitions: before,
        traces,
        ..
    } = elaborate_and_zonk_unit(
        &mut Context::with_default_budget(SYNTAX),
        &nothing,
        None,
        &prefix,
        mounts,
        &entry.minted,
    )
    .unwrap();

    let full = elaborate_program(src, &nothing);
    let cached = elaborate_program(
        src,
        &Established::over(&[(&before, mounts, &traces.classifications())]),
    );
    (full, cached)
}

/// A top-level declaration's name, from the path a test writes.
fn global_name(path: &str) -> Global {
    Global::Authored(Qualifier::from(path.trim_start_matches('/').split('/')))
}

/// How many levels the declaration `name` leaves to its caller.
fn universe_parameters(definitions: &curios_core::Definitions, name: &str) -> usize {
    definitions
        .items
        .iter()
        .find_map(|item| match item {
            curios_core::Item::Let(definition)
                if definition.name.faithful().to_string() == name =>
            {
                Some(definition.universe_context.parameter_count)
            }
            curios_core::Item::Rec(rec) => rec
                .definitions()
                .iter()
                .find(|definition| definition.name.faithful().to_string() == name)
                .map(|definition| definition.universe_context.parameter_count),
            // A former or a constructor is made of its declaration's entry, at the entry's scheme.
            curios_core::Item::Nominal(nominals)
                if item
                    .declared_names()
                    .iter()
                    .any(|declared| declared.faithful().to_string() == name) =>
            {
                Some(nominals.universe_context().parameter_count)
            }
            _ => None,
        })
        .unwrap_or_else(|| panic!("{name} is declared"))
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

/// `id` is applied at two different levels in one block, with no universe scheme of its own. Cumulativity carries it: `Prop 0 : Type 1` and `Type 0 : Type 1`, so a single monomorphic `A : Type 1` accepts both, and the level order is linear so a sup always exists. The binding therefore carries no scheme of its own — universe polymorphism belongs to declarations, which are frozen into the prelude archive and re-instantiated by later programs.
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

// An unannotated local binding pinned through a *type alias* — `let Slot : Type = Box(Job);` — whose bare written `Type` mints a generalizable level while its value sits at one fixed level.
#[test]
fn an_unannotated_local_let_is_pinned_through_a_type_alias() {
    let definitions = elaborate_source(
        "induct Box(A : Type) : Type | empty() | wrap(A) end \
         induct Job : Type | job() end \
         let Slot : Type = Box(Job); \
         let outer(@A : Type, x : A) -> A => \
             let slot = Box/empty(); \
             let force(b : Slot) -> {} => (); \
             let _ = force(slot); \
             x; \
         outer",
    );
    assert!(
        definitions
            .items
            .iter()
            .any(|item| matches!(item, curios_core::Item::Let(d) if d.name.faithful().to_string() == "/outer")),
        "outer elaborated"
    );
}

#[test]
fn module_member_is_not_classified_as_a_generated_nominal_member() {
    let definitions = elaborate_source(
        r#"
        struct Foo(A : Type, B : Type) : pub Type { a : A, b : B }
        pub mod Foo {
            pub let bar : Type = Type;
        }
        Type
    "#,
    );
    let bar = definitions
        .items
        .iter()
        .find_map(|item| match item {
            curios_core::Item::Let(definition)
                if definition.name.faithful().to_string() == "/Foo/bar" =>
            {
                Some(definition)
            }
            _ => None,
        })
        .expect("module member definition");
    assert_eq!(bar.kind, curios_core::DefinitionKind::Authored);
}
