use {
    super::*,
    curios_common::{Authored, Qualifier},
    std::collections::HashSet,
};

fn authored(segments: [&str; 2]) -> Global {
    Global::Authored(Authored::read(Qualifier::from(segments)).expect("a declaration's path"))
}

// The case the flat `Global { qualifier, disambiguator: Option<u32> }` shape could not keep apart without reading the optional field: a witness declared *in* `/std/Nat` and the definition *named* `/std/Nat`. Under that shape both carry the same qualifier and are told apart only by whether the other field is populated — one field with two readings. The sum makes them different values outright.
#[test]
fn a_witness_is_not_the_definition_named_after_its_module() {
    let module_definition = authored(["std", "Nat"]);
    let witness_declared_there = Global::Witness(WitnessId::Unspelled {
        module: Qualifier::from(["std", "Nat"]),
        place: 0,
    });

    assert_ne!(module_definition, witness_declared_there);
}

// Two witnesses in one module are distinct without either carrying a manufactured name to tell them apart: nine whose signatures spell no key are nine names, by the place each was lowered under.
#[test]
fn witnesses_sharing_a_module_stay_distinct() {
    let module = Qualifier::from(["std", "Nat"]);
    let witnesses = (0..9).map(|n| Global::Witness(WitnessId::Unspelled { module, place: n }));

    assert_eq!(witnesses.collect::<HashSet<_>>().len(), 9);
}

// The collision the declaring module removes: two units lowered in separate compilations both count from zero, so a place alone cannot tell their witnesses apart. The declaring module is what does — and two modules of two units are disjoint by the same argument two mounts are, since a module lies within a mount.
#[test]
fn one_place_under_two_modules_is_two_witnesses() {
    let here = Global::Witness(WitnessId::Unspelled {
        module: Qualifier::from(["std", "Nat"]),
        place: 0,
    });
    let there = Global::Witness(WitnessId::Unspelled {
        module: Qualifier::from(["json", "Value"]),
        place: 0,
    });

    assert_ne!(here, there);
    assert_eq!(here.faithful().to_string(), "/std/Nat/witness~0");
    assert_eq!(there.faithful().to_string(), "/json/Value/witness~0");
}

// A declaration and a local are different kinds of thing, not two spellings — a distinction a test for a marker character would draw, and a marker collision break.
#[test]
fn a_declaration_never_equals_a_local() {
    let declaration = Mention::Declaration(authored(["std", "Nat"]));
    let local = Mention::Local(Free::local(0, Some("Nat")));

    assert_ne!(declaration, local);
    assert!(local.as_local().is_some() && local.as_declaration().is_none());
    assert!(declaration.as_declaration().is_some() && declaration.as_local().is_none());
}

// Identity is the qualifier's segments, not its rendered spelling: `/Foo/bar` and a single segment that happens to contain a slash are different names. Nothing may collapse them by comparing joined text.
#[test]
fn segment_structure_decides_identity_not_rendered_text() {
    let two_segments = Global::Authored(Authored::from(["Foo", "bar"]));
    let one_segment = Global::Authored(Authored::from(["Foo/bar"]));

    assert_ne!(two_segments, one_segment);
    assert_eq!(
        two_segments.faithful().to_string(),
        one_segment.faithful().to_string()
    );
}

// Distinct mints are distinct identities regardless of what a binder chose to call itself: the hint is display metadata, so it cannot make two identities collide or one identity split.
#[test]
fn mints_are_identities_independent_of_any_hint() {
    let mints = (0..64).map(|n| Free::local(n, Some("x")));

    assert_eq!(mints.collect::<HashSet<_>>().len(), 64);
}

// The half of that law the collection test cannot see: one identity under two hints is one binder, everywhere identity is consulted.
#[test]
fn a_hint_never_splits_one_identity() {
    let written = Mint::new(7, Some("xs"));
    let rebuilt = Mint::new(7, None);

    assert_eq!(written, rebuilt);
    assert_eq!(HashSet::from([Free(written), Free(rebuilt)]).len(), 1);
    assert_eq!(written.hint(), Some("xs"));
}
