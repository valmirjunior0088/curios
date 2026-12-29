//! The environment a walk lends each judgment: what it has judged or taken so far, the declarations of a baseline it stands on, and the units in scope.
//!
//! **What a walk reads is three layers.** What the walk settled itself, then the declarations of a baseline whose verdict it adopted or that it does not visit, each read where the baseline holds it, then the units it was seeded with. A name stands in one of the three alone, an item that declares one another holds being refused before it is judged.
//!
//! **A declaration the walk does not visit is read once the walk has passed it.** Over a baseline a walk visits what an edit could reach and no other declaration ([`Unvisited`]): each other is the baseline's, which a walk over every declaration would adopt where it stands, so it is read where the baseline holds it from the place it stands at on, its registry entries with it. A judgment reading one stored after the declaration being judged finds it undeclared, as it would in a walk that adopted each declaration in its turn.
//!
//! # The note is made of the answer
//!
//! What one judgment read of other items is filed in each definition's record as [`Reads`], and is what decides whether the verdict stands over an edit. A judgment reads another item through the environment alone, and the one it is handed notes each question where it answers it ([`Noted`]), one to a judgment, so nothing is read that is not noted, a miss included, and nothing noted is another judgment's.
//!
//! **Of other items, so not of itself.** What the item being judged reads of a name it declares — a recursive call's summary, its own family's entry — it reads of itself and asks of nobody (`curios_cert::Standing::judge`): the item is judged again whenever it changes, and a record that read its own verdict would digest itself.

use {
    super::{Concluded, Filed, Globals, Held, HeldReads, Reads, held, reached_through},
    curios_cert::{Body, Declared, Environment, Signature},
    curios_core::{Declarations, Global, Item, Places, Polarity, Variance},
    std::{
        cell::{OnceCell, RefCell},
        collections::{BTreeMap, HashMap, HashSet},
    },
};

/// The declarations of the module a walk judges over a baseline that the walk does not visit: each the baseline's, and reached by no edit, so a walk over every declaration would adopt each in its turn. See the module documentation.
pub struct Unvisited<'s> {
    /// Where the module being judged holds each name.
    places: &'s Places,
    /// The names of the declarations the walk visits, judging each or asking its reads: it answers for each once settled.
    visited: HashSet<Global>,
    /// The place in the module the walk has come to: a declaration stored there or after it is not read yet.
    at: usize,
}

impl<'s> Unvisited<'s> {
    /// The declarations of the module held at `places` but those declaring `visited`, none read yet.
    pub fn new(places: &'s Places, visited: HashSet<Global>) -> Self {
        Self {
            places,
            visited,
            at: 0,
        }
    }

    /// Whether `name` is a declaration the walk does not visit and has passed.
    fn passed(&self, name: &Global) -> bool {
        self.holds(name)
            && self
                .places
                .place(name)
                .is_some_and(|place| place.item() < self.at)
    }

    /// Whether `name` is a declaration the walk does not visit.
    fn holds(&self, name: &Global) -> bool {
        !self.visited.contains(name) && self.places.place(name).is_some()
    }
}

/// The environment one walk lends. See the module documentation.
pub struct Lender<'s> {
    /// The module the walk judges, as it was handed.
    module: &'s Declarations,
    /// Where the module holds each name, over no baseline: asked for by a verdict taken, and by nothing else.
    places: OnceCell<Places>,
    /// The units in scope when the walk began.
    scope: &'s Globals<'s>,
    /// The baseline whose verdicts the walk adopts, and the declarations of the module it does not visit, where it walks over one.
    baseline: Option<(Filed<'s>, Unvisited<'s>)>,
    /// The names whose verdict the walk adopted: each is read where the baseline holds it, which is the declaration the walk was handed under that name, term for term.
    adopted: HashSet<Global>,
    /// What the walk judged.
    settled: HashMap<Global, Declared>,
    /// The records the walk took a verdict from, by the name each is of: a name stands as the module it was handed holds it, which is as the certifier stated it, a record being filed by the item as stated.
    taken: HashMap<Global, HeldReads>,
    /// Where the module holds the item of each name the walk judged or took a verdict on.
    stands_at: HashMap<Global, usize>,
}

impl<'s> Lender<'s> {
    /// What a walk of `module` over `scope`, and over `baseline` where there is one, lends before it has settled anything.
    pub(crate) fn over(
        module: &'s Declarations,
        scope: &'s Globals<'s>,
        baseline: Option<(Filed<'s>, Unvisited<'s>)>,
    ) -> Self {
        Self {
            module,
            places: OnceCell::new(),
            scope,
            baseline,
            adopted: HashSet::new(),
            settled: HashMap::new(),
            taken: HashMap::new(),
            stands_at: HashMap::new(),
        }
    }

    /// Stand at `place` in the module being judged: every declaration the walk does not visit stored before it is read from here on.
    pub(crate) fn at(&mut self, place: usize) {
        if let Some((_, unvisited)) = &mut self.baseline {
            unvisited.at = place;
        }
    }

    /// Whether `name` is a declaration of the module the walk does not visit, passed or not: the baseline's, whatever the walk concludes of what it does visit.
    pub(crate) fn unvisited(&self, name: &Global) -> bool {
        self.baseline
            .as_ref()
            .is_some_and(|(_, unvisited)| unvisited.holds(name))
    }

    /// Whether `name` is a declaration of the module the walk does not visit and has passed: one the baseline answers for, as it does for one the walk adopted.
    pub(crate) fn passed(&self, name: &Global) -> bool {
        self.baseline
            .as_ref()
            .is_some_and(|(_, unvisited)| unvisited.passed(name))
    }

    /// Stand `item`, one of the baseline's own, on the baseline's verdict: each of its names is read, with all its record files of it, where the baseline holds it.
    pub(crate) fn adopt(&mut self, item: &Item) {
        self.adopted.extend(item.declared_names());
    }

    /// Lend `declared` from here on: what judging the item at `place` left of the names it declares.
    pub(crate) fn settle(&mut self, place: usize, declared: BTreeMap<Global, Declared>) {
        self.stands_at
            .extend(declared.keys().map(|name| (*name, place)));
        self.settled.extend(declared);
    }

    /// Stand each name of the item at `place` on the verdict `records` hold of it.
    pub(crate) fn take(&mut self, place: usize, records: &[(Global, HeldReads)]) {
        self.stands_at
            .extend(records.iter().map(|(name, _)| (*name, place)));
        self.taken
            .extend(records.iter().map(|(name, record)| (*name, record.clone())));
    }

    /// Where the module holds each name.
    fn places(&self) -> &Places {
        match &self.baseline {
            Some((_, unvisited)) => unvisited.places,
            None => self.places.get_or_init(|| Places::of(self.module)),
        }
    }

    /// What the record of `name` concluded, where the walk took the verdict of one, with what the module holds the name at.
    fn taken(&self, name: &Global) -> Option<(&Concluded, Held<'_>)> {
        let made = self
            .taken
            .get(name)?
            .made()
            .expect("a record taken is complete");
        let held = held(self.module, self.places(), name).expect("a record is taken of an item");

        Some((made, held.by(made.totality)))
    }

    /// The baseline, where `name` is a declaration whose verdict the walk adopted, or one it does not visit and has passed: what it holds and what its record files are read from there on.
    fn standing(&self, name: &Global) -> Option<Filed<'s>> {
        self.baseline
            .as_ref()
            .filter(|(_, unvisited)| self.adopted.contains(name) || unvisited.passed(name))
            .map(|(baseline, _)| *baseline)
    }

    /// The polarity and the variance vector filed for the registry entry `name`, for a record: `None` where either was refused, and for what is no former.
    pub(crate) fn vectors(&self, name: &Global) -> Option<(Vec<Polarity>, Vec<Variance>)> {
        let signature = self.signature(name)?;

        Some((
            signature.polarities?.to_vec(),
            signature.variances?.to_vec(),
        ))
    }
}

impl Environment for Lender<'_> {
    fn signature(&self, name: &Global) -> Option<Signature<'_>> {
        if let Some(settled) = self.settled.get(name) {
            return Some(settled.signature());
        }
        if let Some((made, held)) = self.taken(name) {
            return Some(Signature {
                type_: held.type_,
                universes: held.universes,
                value_sort: held.value_sort,
                family: self.module.induct_decl(self.places(), name),
                record: self.module.struct_decl(self.places(), name),
                totality: made.totality,
                polarities: made
                    .vectors
                    .as_ref()
                    .map(|(polarities, _)| polarities.as_slice()),
                variances: made
                    .vectors
                    .as_ref()
                    .map(|(_, variances)| variances.as_slice()),
                applications: (!made.applications.states_nothing()).then_some(&made.applications),
            });
        }

        match self.standing(name) {
            Some(baseline) => baseline.signature(name),
            None => self.scope.signature(name),
        }
    }

    fn body(&self, name: &Global) -> Option<Body<'_>> {
        if let Some(settled) = self.settled.get(name) {
            return Some(settled.body());
        }
        if let Some((_, held)) = self.taken(name) {
            return Some(held.unfolds());
        }

        match self.standing(name) {
            Some(baseline) => baseline.body(name),
            None => self.scope.body(name),
        }
    }

    fn believed(&self, name: &Global) -> bool {
        self.scope.in_scope(name)
    }

    fn reached(&self, name: &Global) -> Vec<Global> {
        if let Some(place) = self.stands_at.get(name) {
            return reached_through(&self.module.items, *place, name, self);
        }

        match self.standing(name) {
            Some(baseline) => baseline.reached(name, self),
            None => self.scope.reached(name),
        }
    }
}

/// An environment as one judgment is lent it, each question noted where it is answered: what the judgment read of other items.
pub struct Noted<'e> {
    environment: &'e dyn Environment,
    reads: RefCell<Reads>,
}

impl<'e> Noted<'e> {
    /// `environment`, asked nothing yet.
    pub fn over(environment: &'e dyn Environment) -> Self {
        Self {
            environment,
            reads: RefCell::new(Reads::default()),
        }
    }

    /// What the judgment read, once it is over.
    pub fn into_reads(self) -> Reads {
        self.reads.into_inner()
    }
}

/// Noted under the cell a shared borrow needs: the judgment holds the environment for as long as it reads, and nothing reads the notes until it is over.
impl Environment for Noted<'_> {
    fn signature(&self, name: &Global) -> Option<Signature<'_>> {
        self.reads.borrow_mut().signatures.insert(*name);

        self.environment.signature(name)
    }

    fn body(&self, name: &Global) -> Option<Body<'_>> {
        self.reads.borrow_mut().bodies.insert(*name);

        self.environment.body(name)
    }

    fn believed(&self, name: &Global) -> bool {
        self.environment.believed(name)
    }

    fn reached(&self, name: &Global) -> Vec<Global> {
        self.environment.reached(name)
    }
}
