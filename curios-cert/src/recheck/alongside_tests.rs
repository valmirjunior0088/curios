//! What a walk takes of the verdicts reached beside it, what it tells of its own, and what a walk run beside another leaves it.

use {
    super::{Alongside, Settling, certify_ahead, certify_definitions, test_support::*},
    crate::*,
    curios_common::{fill, test_support::*},
    curios_core::{Certified, Definitions, Global, HeldReads, Places, Reads},
    std::{
        cell::{Cell, RefCell},
        collections::BTreeSet,
    },
};

/// An item a walk tells of: its place, and the record of each name it declares.
type Item = (usize, Vec<(Global, HeldReads)>);

/// Every item a walk tells of, once it has asked `after` times whether anyone listens.
#[derive(Default)]
struct Told {
    after: Cell<usize>,
    judged: RefCell<Vec<Item>>,
}

impl Told {
    fn after(asked: usize) -> Self {
        Self {
            after: Cell::new(asked),
            ..Self::default()
        }
    }

    fn places(&self) -> Vec<usize> {
        self.judged
            .borrow()
            .iter()
            .map(|(place, _)| *place)
            .collect()
    }

    /// What was told, as a cabinet would hold it.
    fn store(&self) -> Shelf {
        Shelf::holding(
            self.judged
                .borrow()
                .iter()
                .flat_map(|(_, records)| records.clone())
                .collect(),
        )
    }
}

impl Settling for Told {
    fn listens(&self) -> bool {
        match self.after.get() {
            0 => true,
            left => {
                self.after.set(left - 1);
                false
            }
        }
    }

    fn judged(&self, place: usize, records: Vec<(Global, HeldReads)>) {
        self.judged.borrow_mut().push((place, records));
    }
}

/// `definitions` walked with nothing in scope and no baseline, taking what it can from `store` and telling `told`.
fn walked_beside(
    definitions: &Definitions,
    store: Option<&Shelf>,
    told: &Told,
) -> Rechecked<Definitions> {
    let records = store.map(|store| |item: &_| store.records(item));

    certify_definitions(
        definitions,
        BUDGET,
        None,
        &Globals::default(),
        None,
        Alongside {
            records: records.as_ref().map(|records| records as _),
            settling: Some(told),
        },
        SYNTAX,
    )
    .0
}

/// What a walk run beside another tells of `definitions`, judging the items that declare `names` in that order.
fn judged_ahead(definitions: &Definitions, names: &[&str]) -> Told {
    let told = Told::default();
    let places = Places::of(definitions);
    let mut order = names.iter().map(|name| {
        places
            .place(&global(name))
            .expect("the module declares the name")
            .item()
    });
    certify_ahead(
        definitions,
        BUDGET,
        &Globals::default(),
        Alongside {
            records: None,
            settling: Some(&told),
        },
        &mut order,
        SYNTAX,
    );

    told
}

/// `definitions` as a walk states them.
fn stated(definitions: &Definitions) -> Definitions {
    walked(definitions).definitions().clone()
}

/// A family, a recursion of two members twice over, and a proof that reads both.
///
/// As a walk states it, so that a filing, which names an item by what was stated of it, names each as this module holds it.
fn recursions() -> Definitions {
    let recursions = fill!(TWO_RECURSIONS_OF_ONE_SHAPE, zero = "0");

    stated(&core_text_module(&fill!(
        "${recursions}${ONE_FUNCTION}",
        recursions,
        ONE_FUNCTION
    )))
}

/// A walk over no baseline takes a verdict handed to it where every part it read digests as it did, and files it as its own: `five`'s record is marked by a read no judgment of `five` makes, which a walk that judged it would leave out. It tells of nothing it took.
#[test]
fn a_verdict_whose_reads_stand_is_taken_over_no_baseline() {
    let module = stated(&written());
    let marked = marked();
    let told = Told::default();

    let rechecked = walked_beside(&module, Some(&Shelf::filed(&module, &marked)), &told);

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(rechecked.certification(), &marked);
    assert_eq!(told.places(), Vec::<usize>::new());
}

/// A verdict handed to a walk whose reads moved is passed over, and its item judged: the record of `five` says it unfolded `alias`, which the module spells otherwise.
#[test]
fn a_verdict_that_read_a_part_since_moved_is_passed_over_with_no_baseline() {
    let unfolding = doctored(walked(&written()).certification(), "five", |certified| {
        Certified {
            reads: Reads {
                bodies: BTreeSet::from([global("alias")]),
                ..certified.reads
            },
            ..certified
        }
    });
    let store = Shelf::filed(&stated(&written()), &unfolding);
    let respelled = stated(&reading_definitions("((t: Type) => t)(#NatType)", "x"));
    let five = Places::of(&respelled)
        .place(&global("five"))
        .expect("the module declares the name")
        .item();
    let told = Told::default();

    let rechecked = walked_beside(&respelled, Some(&store), &told);

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(
        rechecked.certification(),
        walked(&respelled).certification()
    );
    assert!(told.places().contains(&five), "the walk judged it");
}

/// A walk tells of each item it judges, in the order it judges them, with the records a filing would complete: told as it goes, or at once of all it judged before anyone listened.
#[test]
fn a_walk_tells_of_each_item_it_judges_as_a_filing_would_record_it() {
    let module = recursions();
    let alone = walked(&module);
    let places = Places::of(&module);
    complete(Filed {
        definitions: alone.definitions(),
        places: &places,
        certification: alone.certification(),
    });

    for asked in [0, 1, 2] {
        let told = Told::after(asked);
        let rechecked = walked_beside(&module, None, &told);

        assert_eq!(rechecked.certification(), alone.certification());
        assert_eq!(told.places(), module.items.places().collect::<Vec<_>>());
        for (_, records) in told.judged.borrow().iter() {
            for (name, record) in records {
                let (_, filed) = alone
                    .certification()
                    .records()
                    .find(|(filed, _)| *filed == name)
                    .expect("the walk filed a record of the name");
                assert_eq!(record.made(), filed.made(), "{name:?}");
                assert_eq!(record.digest(name), filed.digest(name), "{name:?}");
            }
        }
    }
}

/// What a walk leaves of a module's items, judged in another order than the module stores them, another takes whole, judging none itself, and answers as it does alone.
#[test]
fn a_walk_takes_what_another_judged_in_an_order_of_its_own() {
    let module = recursions();
    let alone = walked(&module);
    let ahead = judged_ahead(&module, &["f2", "f1", "Same", "same"]);
    assert_eq!(ahead.places().len(), module.items.len());
    let told = Told::default();

    let rechecked = walked_beside(&module, Some(&ahead.store()), &told);

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(told.places(), Vec::<usize>::new());
    assert_eq!(rechecked.certification(), alone.certification());
    assert_eq!(rechecked.definitions(), alone.definitions());
}

/// An item judged ahead of one it names is refused there, and nothing is told of it; what does not reach it is told of all the same.
#[test]
fn an_item_judged_before_what_it_names_is_told_of_to_nobody() {
    let module = written();
    let place = |name| {
        Places::of(&module)
            .place(&global(name))
            .expect("the module declares the name")
            .item()
    };

    let ahead = judged_ahead(&module, &["five", "alias", "identity", "three"]);

    assert_eq!(
        ahead.places(),
        [place("alias"), place("identity"), place("three")]
    );
}

/// An item the walk refuses is told of to nobody, and those it accepts are, what reads the refused one among them.
#[test]
fn a_refused_item_is_told_of_to_nobody() {
    let module = reading_definitions("#NatType", "/alias");
    let told = Told::default();

    let rechecked = walked_beside(&module, None, &told);

    let [
        Refusal {
            name: Some(refused),
            ..
        },
    ] = rechecked.refusals()
    else {
        panic!("one refusal: {:?}", rechecked.refusals())
    };
    assert_eq!(*refused, global("identity"));
    let identity = Places::of(&module)
        .place(refused)
        .expect("the module declares the name")
        .item();
    assert_eq!(
        told.places(),
        module
            .items
            .places()
            .filter(|place| *place != identity)
            .collect::<Vec<_>>()
    );
}

/// A module refused before any item of it is judged, here for a universe context nothing satisfies, is left whole to the walk that says so: nothing judged ahead of it is told of.
#[test]
fn a_module_refused_before_its_items_is_told_of_to_nobody() {
    let module = |context: &str| {
        core_text_module(&fill!(
            "let /sound: #NatType = 1;\n${context}\nlet /held: #NatType = 0;",
            context
        ))
    };

    let ahead = |context| judged_ahead(&module(context), &["sound", "held"]).places();

    assert_eq!(
        ahead("#{universe_context = {parameter_count = 1, constraints = [u + 1 <= u]}}"),
        Vec::<usize>::new()
    );
    assert_eq!(
        ahead("#{universe_context = {parameter_count = 1, constraints = [u <= u]}}"),
        [0, 1]
    );
}
