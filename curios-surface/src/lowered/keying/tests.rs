//! What a witness signature spells before anything elaborates: the key each written shape gives, and the shapes that give none.

use {
    super::*,
    curios_common::Qualifier,
    curios_core::{Build, Free, Intrinsic, Universes},
    std::collections::BTreeMap,
};

fn named(path: &str) -> Global {
    Global::Authored(Qualifier::from([path]))
}

fn mention(path: &str) -> Lowered {
    Lowered::instance(named(path), Universes::default())
}

fn nat() -> Lowered {
    Lowered::intrinsic(Intrinsic::NatType)
}

fn local(index: u32, hint: &str) -> Free {
    Free::local(u64::from(index), Some(hint))
}

/// A function of one `Type` parameter to what `body` makes of it.
fn function(body: impl FnOnce(Lowered) -> Lowered) -> Lowered {
    let parameter = local(0, "A");
    let body = body(Lowered::free_var(&parameter));

    Lowered::func([(parameter, Lowered::type_ground())], body)
}

/// A unit that declares the formers `Option` and `State`, the one-parameter concepts `Show` and `Named`, whose parameter is implicit, the two-parameter concept `Lift`, and the concept `Lawful`, over a type and a dictionary it takes, with `definitions` bound beside them.
struct Unit {
    definitions: BTreeMap<Global, Lowered>,
}

impl Unit {
    fn with(definitions: impl IntoIterator<Item = (&'static str, Lowered)>) -> Self {
        Self {
            definitions: definitions
                .into_iter()
                .map(|(path, body)| (named(path), body))
                .collect(),
        }
    }

    /// The key the witness declared at `type_` is spelled at.
    fn key(&self, type_: &Lowered) -> Option<(Global, WitnessKey)> {
        let written = |name: &Global| match self.definitions.get(name) {
            Some(body) => KeyedAs::Defined(body.clone()),
            None if ["Option", "State", "Show", "Named", "Lift", "Lawful"]
                .map(named)
                .contains(name) =>
            {
                KeyedAs::Former
            }
            None => KeyedAs::Opaque,
        };
        let marks = |name: &Global| match name {
            name if *name == named("Show") => Some(vec![Plicity::Explicit]),
            name if *name == named("Named") => Some(vec![Plicity::Implicit]),
            name if *name == named("Lift") => Some(vec![Plicity::Explicit; 2]),
            name if *name == named("Lawful") => Some(vec![Plicity::Explicit, Plicity::Witness]),
            _ => None,
        };

        Keying {
            written: &written,
            marks: &marks,
        }
        .key(type_)
    }

    /// The head a `Show` witness of `parameter` is spelled at.
    fn head(&self, parameter: Lowered) -> Option<HeadKey> {
        let (concept, key) = self.key(&Lowered::apply(mention("Show"), [parameter]))?;
        assert_eq!(concept, named("Show"));
        let [head] = key.heads() else {
            panic!("one parameter, one head");
        };

        Some(head.clone())
    }
}

fn nominal(path: &str) -> Option<HeadKey> {
    Some(HeadKey::Nominal(named(path)))
}

#[test]
fn a_former_spells_its_own_name_applied_or_not() {
    let unit = Unit::with([]);

    assert_eq!(unit.head(mention("Option")), nominal("Option"));
    assert_eq!(
        unit.head(Lowered::apply(mention("Option"), [nat()])),
        nominal("Option")
    );
    // A family that takes its indices in a call of their own.
    assert_eq!(
        unit.head(Lowered::apply(
            Lowered::apply(mention("State"), [nat()]),
            [nat()]
        )),
        nominal("State")
    );
}

#[test]
fn a_type_written_out_spells_itself() {
    let unit = Unit::with([]);
    let pair = Lowered::tuple_type([
        (Free::local(0, None), nat()),
        (Free::local(1, Some("y")), nat()),
    ]);

    assert_eq!(unit.head(nat()), Some(HeadKey::Nat));
    assert_eq!(
        unit.head(pair),
        Some(HeadKey::TupleType(vec![String::new(), "y".to_string()]))
    );
}

/// A definition bound to a type is read through, and one that takes parameters is read through them where it is applied to every one.
#[test]
fn a_name_for_a_type_spells_the_type() {
    let unit = Unit::with([
        ("Count", nat()),
        ("Maybe", mention("Option")),
        (
            "Wrapped",
            function(|a| Lowered::apply(mention("Option"), [a])),
        ),
        (
            "Twice",
            function(|a| Lowered::apply(mention("Wrapped"), [a])),
        ),
    ]);

    assert_eq!(unit.head(mention("Count")), Some(HeadKey::Nat));
    assert_eq!(unit.head(mention("Maybe")), nominal("Option"));
    assert_eq!(
        unit.head(Lowered::apply(mention("Maybe"), [nat()])),
        nominal("Option")
    );
    assert_eq!(unit.head(mention("Wrapped")), nominal("Option"));
    assert_eq!(
        unit.head(Lowered::apply(mention("Wrapped"), [nat()])),
        nominal("Option")
    );
    assert_eq!(
        unit.head(Lowered::apply(mention("Twice"), [nat()])),
        nominal("Option")
    );
}

/// Reduction stops at a binder, so a function names the family its body applies, and a definition applied there is not read through.
#[test]
fn a_function_spells_the_former_its_body_applies() {
    let unit = Unit::with([
        (
            "Wrapped",
            function(|a| Lowered::apply(mention("Option"), [a])),
        ),
        (
            "Twice",
            function(|a| Lowered::apply(mention("Wrapped"), [a])),
        ),
    ]);

    assert_eq!(
        unit.head(function(|a| Lowered::apply(mention("State"), [nat(), a]))),
        nominal("State")
    );
    assert_eq!(unit.head(mention("Twice")), None);
    assert_eq!(
        unit.head(function(|a| Lowered::apply(mention("Wrapped"), [a]))),
        None
    );
}

#[test]
fn what_computes_or_names_nothing_declared_spells_no_head() {
    let unit = Unit::with([("Looping", mention("Looping"))]);

    assert_eq!(unit.head(mention("Unknown")), None);
    assert_eq!(unit.head(mention("Looping")), None);
    assert_eq!(unit.head(Lowered::free_var(&local(7, "T"))), None);
    assert_eq!(unit.head(Lowered::type_ground()), None);
    assert_eq!(unit.head(function(|a| a)), None);
    // Applied to every parameter it takes, a function is its body; its own parameter is no declared type.
    assert_eq!(
        unit.head(Lowered::apply(function(|_| nat()), [nat()])),
        Some(HeadKey::Nat)
    );
    assert_eq!(unit.head(Lowered::apply(function(|a| a), [nat()])), None);
}

#[test]
fn a_signature_spells_its_concept_and_every_parameter_behind_its_premises() {
    let unit = Unit::with([("Embeds", mention("Lift"))]);
    let binder = local(0, "A");
    let behind_premises = Lowered::func_type_marked(
        [(Plicity::Implicit, binder, Lowered::type_ground())],
        Lowered::apply(mention("Embeds"), [mention("Option"), nat()]),
    );

    assert_eq!(
        unit.key(&behind_premises),
        Some((
            named("Lift"),
            WitnessKey::from([HeadKey::Nominal(named("Option")), HeadKey::Nat])
        ))
    );
}

/// A concept's parameter is written under the mark the concept declares it by, `Named(@Nat)` for a `Named(@A: Type)`.
#[test]
fn a_parameter_is_spelled_under_the_mark_its_concept_declares() {
    let unit = Unit::with([]);
    let marked = |concept: &str, mark| Lowered::apply_marked(mention(concept), [(mark, nat())]);

    assert_eq!(
        unit.key(&marked("Named", Plicity::Implicit)),
        Some((named("Named"), WitnessKey::from([HeadKey::Nat])))
    );
    assert_eq!(unit.key(&marked("Named", Plicity::Explicit)), None);
    assert_eq!(unit.key(&marked("Show", Plicity::Implicit)), None);
}

/// A dictionary a concept takes has no head, so a key reads the concept's other parameters and the signature writes them alone: `Lawful(Nat)` spells `Nat` for a `Lawful(A: Type, use Same(A))`, and one that writes the dictionary spells no key.
#[test]
fn a_dictionary_a_concept_takes_is_no_part_of_its_key() {
    let unit = Unit::with([]);

    assert_eq!(
        unit.key(&Lowered::apply(mention("Lawful"), [nat()])),
        Some((named("Lawful"), WitnessKey::from([HeadKey::Nat])))
    );
    assert_eq!(
        unit.key(&Lowered::apply_marked(
            mention("Lawful"),
            [
                (Plicity::Explicit, nat()),
                (Plicity::Witness, mention("Option"))
            ]
        )),
        None
    );
}

#[test]
fn a_signature_that_applies_no_concept_at_its_arity_spells_no_key() {
    let unit = Unit::with([]);

    assert_eq!(unit.key(&mention("Show")), None);
    assert_eq!(unit.key(&Lowered::apply(mention("Option"), [nat()])), None);
    assert_eq!(unit.key(&Lowered::apply(mention("Lift"), [nat()])), None);
    assert_eq!(
        unit.key(&Lowered::apply(mention("Show"), [Lowered::type_ground()])),
        None
    );
}
