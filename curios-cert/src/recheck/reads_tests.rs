//! What each judged definition's record says it read of other items.

use {
    super::test_support::*,
    curios_common::Qualifier,
    curios_core::{Global, Reads},
    std::collections::BTreeSet,
};

/// `alias : Type = Nat`, `three : alias = 3`, `identity : (Nat) -> Nat = (x) => x`, `five : Nat = identity(5)`, and `four : Nat = 4`.
const READING: &str = r#"
def /alias: Type =
    #NatType;

def /three: /alias =
    3;

def /identity: (x: #NatType) -> #NatType =
    (x: #NatType) => x;

def /five: #NatType =
    /identity(5);

def /four: #NatType =
    4;
"#;

/// A definition's record holds what judging it read, of the kind it read, and nothing another judgment did. `five` applies `identity`, which types the head — its signature — and unfolds nothing. `three`'s declared type is `alias`, which is typed as written, so `alias`'s signature is read, and checking `3` against it unfolds it, so its body is read too. `four` names nothing, and `alias` reads nothing of its own.
#[test]
fn a_definition_reads_the_signature_it_types_and_the_body_it_unfolds() {
    let rechecked = text_certified(READING);
    assert_eq!(rechecked.refusals(), Vec::new());
    let reads = |symbol: &str| {
        rechecked
            .certification()
            .reads(&global(symbol))
            .cloned()
            .expect("the record covers every judged definition")
    };

    assert_eq!(
        reads("five"),
        Reads {
            signatures: BTreeSet::from([global("identity")]),
            bodies: BTreeSet::new(),
        },
    );
    assert_eq!(
        reads("three"),
        Reads {
            signatures: BTreeSet::from([global("alias")]),
            bodies: BTreeSet::from([global("alias")]),
        },
    );
    assert_eq!(reads("four"), Reads::default());
    assert_eq!(reads("alias"), Reads::default());
}

/// A walk over a baseline builds the record of each declaration it judges from what its judgment read, as a whole walk does: `alias` respelled as an application that reduces to `Nat` has `three`, which unfolded it, judged again, and its record holds `alias`'s signature and body.
#[test]
fn a_definition_judged_over_a_baseline_holds_what_its_judgment_read() {
    let baseline = written();
    let certification = walked(&baseline).certification().clone();
    let edited = reading_declarations("((t: Type) => t)(#NatType)", "x");

    let rechecked = walked_over(&edited, &baseline, &certification);

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(
        rechecked.certification().reads(&global("three")),
        Some(&Reads {
            signatures: BTreeSet::from([global("alias")]),
            bodies: BTreeSet::from([global("alias")]),
        }),
    );
}

/// `alias : Type = Nat`, and `Counted : (n : alias) -> Type | one : Counted(3)`, whose one index target is checked against `alias`.
const COUNTING: &str = r#"
def /alias: Type =
    #NatType;

induct /Counted: (n: /alias) -> pub Type
| one(): (3)
end
"#;

/// A registry entry is accepted as part of its type former, so the former's record holds what accepting the entry read beside what typing the item did, and its constructor's holds only the latter: checking the index target `3` against `alias` unfolds it.
#[test]
fn a_former_holds_what_accepting_its_entry_read() {
    let rechecked = text_certified(COUNTING);
    assert_eq!(rechecked.refusals(), Vec::new());
    let reads = |name: Global| {
        rechecked
            .certification()
            .reads(&name)
            .cloned()
            .expect("the record covers every judged declaration")
    };

    assert_eq!(
        reads(global("Counted")),
        Reads {
            signatures: BTreeSet::from([global("alias")]),
            bodies: BTreeSet::from([global("alias")]),
        },
    );
    assert_eq!(
        reads(Global::Authored(Qualifier::from(["Counted", "one"]))),
        Reads {
            signatures: BTreeSet::from([global("alias")]),
            bodies: BTreeSet::new(),
        },
    );
}

/// A record holds what its item read of other items, and nothing of itself: `W`'s one constructor holds a `W`, so typing its payload reads `W`'s own entry, which is no read, the item being judged again whenever it changes.
#[test]
fn a_record_holds_no_read_of_its_own_item() {
    let rechecked = text_certified(
        r#"
induct /W: pub Type
| sup(w: #{node = InductType} /W())
end
"#,
    );
    assert_eq!(rechecked.refusals(), Vec::new());
    let w = global("W");
    let sup = Global::Authored(Qualifier::from(["W", "sup"]));

    for name in [w, sup] {
        let reads = rechecked
            .certification()
            .reads(&name)
            .cloned()
            .expect("the record covers every judged declaration");
        assert!(
            !reads.signatures.contains(&w) && !reads.bodies.contains(&w),
            "{} reads its own item: {reads:?}",
            name.faithful()
        );
    }
}
