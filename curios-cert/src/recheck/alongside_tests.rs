//! What a walk takes of the verdicts reached beside it, what it tells of its own, and what a walk run beside another leaves it.

use {
    super::{
        Alongside, CertifiedBaseline, Settling, certify_ahead, certify_declarations,
        test_support::*,
    },
    crate::*,
    curios_common::fill,
    curios_core::{Certification, Certified, Declarations, Global, HeldReads, Places, Reads},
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
    /// The places the walk says it is to judge.
    judges: RefCell<Vec<usize>>,
    settled: RefCell<Vec<Item>>,
}

impl Told {
    fn after(asked: usize) -> Self {
        Self {
            after: Cell::new(asked),
            ..Self::default()
        }
    }

    fn places(&self) -> Vec<usize> {
        self.settled
            .borrow()
            .iter()
            .map(|(place, _)| *place)
            .collect()
    }

    /// What was told, as a cabinet would hold it.
    fn store(&self) -> Shelf {
        Shelf::holding(
            self.settled
                .borrow()
                .iter()
                .flat_map(|(_, records)| records.clone())
                .collect(),
        )
    }
}

impl Settling for Told {
    fn listens(&self, _: usize, _: usize) -> bool {
        match self.after.get() {
            0 => true,
            left => {
                self.after.set(left - 1);
                false
            }
        }
    }

    fn judges(&self, place: usize) {
        self.judges.borrow_mut().push(place);
    }

    fn settled(&self, place: usize, records: Vec<(Global, HeldReads)>) {
        self.settled.borrow_mut().push((place, records));
    }
}

/// `declarations` walked with nothing in scope and no baseline, taking what it can from `stores`, each asked in turn, and telling `told`.
fn walked_beside(
    declarations: &Declarations,
    stores: &[&Shelf],
    told: &Told,
) -> Rechecked<Declarations> {
    walked_over_beside(declarations, None, stores, told)
}

/// [`walked_beside`], over what a walk of the module a baseline holds recorded.
fn walked_over_beside(
    declarations: &Declarations,
    baseline: Option<(&Declarations, &Certification)>,
    stores: &[&Shelf],
    told: &Told,
) -> Rechecked<Declarations> {
    let records = stores
        .iter()
        .map(|store| |item: &_| store.records(item))
        .collect::<Vec<_>>();
    let places = Places::of(declarations);
    let earlier = baseline.map(|(declarations, _)| Places::of(declarations));

    certify_declarations(
        declarations,
        BUDGET,
        None,
        &Globals::default(),
        baseline
            .zip(earlier.as_ref())
            .map(
                |((declarations, certification), earlier)| CertifiedBaseline {
                    baseline: Filed {
                        declarations,
                        places: earlier,
                        certification,
                    },
                    places: &places,
                },
            ),
        Alongside {
            records: &records.iter().map(|held| held as _).collect::<Vec<_>>(),
            settling: Some(told),
        },
    )
    .0
}

/// The place `declarations` holds the item declaring `name` at.
fn place(declarations: &Declarations, name: &str) -> usize {
    Places::of(declarations)
        .place(&global(name))
        .expect("the module declares the name")
        .item()
}

/// What a walk run beside another tells of `declarations`, judging the items that declare `names` in that order.
fn judged_ahead(declarations: &Declarations, names: &[&str]) -> Told {
    let told = Told::default();
    let mut order = names.iter().map(|name| place(declarations, name));
    certify_ahead(
        declarations,
        BUDGET,
        &Globals::default(),
        Alongside {
            records: &[],
            settling: Some(&told),
        },
        &mut order,
    );

    told
}

/// `declarations` as a walk states them.
fn stated(declarations: &Declarations) -> Declarations {
    walked(declarations).declarations().clone()
}

/// A family, a recursion of two members twice over, and a proof that reads both.
///
/// As a walk states it, so that a filing, which names an item by what was stated of it, names each as this module holds it.
fn recursions() -> Declarations {
    let recursions = fill!(TWO_RECURSIONS_OF_ONE_SHAPE, zero = "0");

    stated(&core_text_module(&fill!(
        "${recursions}${ONE_FUNCTION}",
        recursions,
        ONE_FUNCTION
    )))
}

/// A walk over no baseline takes a verdict handed to it where every part it read digests as it did, and files it as its own: `five`'s record is marked by a read no judgment of `five` makes, which a walk that judged it would leave out. It tells of each item it took, as of one it judged.
#[test]
fn a_verdict_whose_reads_stand_is_taken_over_no_baseline() {
    let module = stated(&written());
    let marked = marked();
    let told = Told::default();

    let rechecked = walked_beside(&module, &[&Shelf::filed(&module, &marked)], &told);

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(rechecked.certification(), &marked);
    assert_eq!(told.places(), module.items.places().collect::<Vec<_>>());
}

/// `written` with `alias` spelled otherwise, and a cabinet holding a record of `written` that says `five` unfolded `alias`: a verdict that does not stand of the module.
fn respelled() -> (Declarations, Shelf) {
    let unfolding = doctored(walked(&written()).certification(), "five", |certified| {
        Certified {
            reads: Reads {
                bodies: BTreeSet::from([global("alias")]),
                ..certified.reads
            },
            ..certified
        }
    });

    (
        stated(&reading_declarations("((t: Type) => t)(#NatType)", "x")),
        Shelf::filed(&stated(&written()), &unfolding),
    )
}

/// A verdict handed to a walk whose reads moved is passed over, and its item judged: the walk files the reads of its own judgment of `five`.
#[test]
fn a_verdict_that_read_a_part_since_moved_is_passed_over_with_no_baseline() {
    let (respelled, stale) = respelled();

    let rechecked = walked_beside(&respelled, &[&stale], &Told::default());

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(
        rechecked.certification(),
        walked(&respelled).certification()
    );
}

/// Where a verdict does not stand another is asked for of whoever holds one next, as a cabinet's is before one a walk beside this one reached: `five`'s is taken, marked by a read no judgment of it makes.
#[test]
fn a_verdict_that_does_not_stand_leaves_the_next_to_be_asked_for() {
    let (respelled, stale) = respelled();
    let marked = marked();
    let standing = Shelf::filed(&respelled, &marked);

    let rechecked = walked_beside(&respelled, &[&stale, &standing], &Told::default());

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(
        rechecked.certification().reads(&global("five")),
        marked.reads(&global("five"))
    );
}

/// That `told` holds, of each name of `alone`'s module it was told of, the record a filing completes of `alone`.
fn assert_told_as_filed(told: &Told, alone: &Rechecked<Declarations>) {
    complete(Filed {
        declarations: alone.declarations(),
        places: &Places::of(alone.declarations()),
        certification: alone.certification(),
    });
    for (_, records) in told.settled.borrow().iter() {
        for (name, record) in records {
            let filed = alone
                .certification()
                .held(name)
                .expect("the walk filed a record of the name");
            assert_eq!(record.made(), filed.made(), "{name:?}");
            assert_eq!(record.digest(name), filed.digest(name), "{name:?}");
        }
    }
}

/// A walk tells of each item it settles, in the order it settles them, with the records a filing would complete: told as it goes, or at once of all it settled before anyone listened. It says of every item that it is to judge it.
#[test]
fn a_walk_tells_of_each_item_it_judges_as_a_filing_would_record_it() {
    let module = recursions();
    let alone = walked(&module);
    let every = module.items.places().collect::<Vec<_>>();

    for asked in [0, 1, 2] {
        let told = Told::after(asked);
        let rechecked = walked_beside(&module, &[], &told);

        assert_eq!(rechecked.certification(), alone.certification());
        assert_eq!(told.places(), every);
        assert_eq!(*told.judges.borrow(), every);
        assert_told_as_filed(&told, &alone);
    }
}

/// Over a baseline a walk tells of what it keeps as of what it judges, each with the record a filing of the whole module would complete, and says it is to judge only what is not the baseline's: `alias`, spelled otherwise, and `three`, which unfolds it, once `alias` is settled.
#[test]
fn a_walk_over_a_baseline_tells_of_what_it_keeps_and_what_it_is_to_judge() {
    let baseline = versioned(stated(&written()));
    let certification = walked(&baseline).certification().clone();
    let (respelled, _) = respelled();
    let alias = respelled.items[place(&respelled, "alias")].clone();
    let edited = replaced(&baseline, "alias", alias);
    let alone = walked(&edited);
    let [alias, three, identity, five] =
        ["alias", "three", "identity", "five"].map(|name| place(&edited, name));

    for asked in [0, 1, 2] {
        let told = Told::after(asked);
        let rechecked = walked_over_beside(&edited, Some((&baseline, &certification)), &[], &told);

        assert_eq!(rechecked.refusals(), Vec::new());
        assert_eq!(rechecked.certification(), alone.certification());
        assert_eq!(told.places(), [identity, five, alias, three]);
        assert_eq!(*told.judges.borrow(), [alias, three]);
        assert_told_as_filed(&told, &alone);
    }
}

/// What a walk leaves of a unit's declarations, judged in another order than the module stores them, another takes, and answers as it does alone.
#[test]
fn a_walk_takes_what_another_judged_in_an_order_of_its_own() {
    let module = recursions();
    let alone = walked(&module);
    let ahead = judged_ahead(&module, &["f2", "f1", "Same", "same"]);
    assert_eq!(ahead.places().len(), module.items.len());
    let told = Told::default();

    let rechecked = walked_beside(&module, &[&ahead.store()], &told);

    assert_eq!(rechecked.refusals(), Vec::new());
    assert_eq!(rechecked.certification(), alone.certification());
    assert_eq!(rechecked.declarations(), alone.declarations());
}

/// An item judged ahead of one it names is refused there, and nothing is told of it; what does not reach it is told of all the same.
#[test]
fn an_item_judged_before_what_it_names_is_told_of_to_nobody() {
    let module = written();
    let ahead = judged_ahead(&module, &["five", "alias", "identity", "three"]);

    assert_eq!(
        ahead.places(),
        ["alias", "identity", "three"].map(|name| place(&module, name))
    );
}

/// An item the walk refuses is told of to nobody, and those it accepts are, what reads the refused one among them.
#[test]
fn a_refused_item_is_told_of_to_nobody() {
    let module = reading_declarations("#NatType", "/alias");
    let told = Told::default();

    let rechecked = walked_beside(&module, &[], &told);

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
    let identity = place(&module, "identity");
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
            "def /sound: #NatType = 1;\n${context}\ndef /held: #NatType = 0;",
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
