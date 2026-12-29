//! The environment a walk lends each judgment: what it has judged or taken so far, the declarations of a baseline whose verdict it keeps, and the units in scope.
//!
//! **What a walk reads is three layers.** What the walk settled itself, then the declarations of a baseline whose verdict it adopted, each read where the baseline holds it, then the units it was seeded with. A name stands in one of the three alone, an item that declares one another holds being refused before it is judged.

use {
    super::{Concluded, Filed, Globals, Held, Verdict, held, reached_through},
    curios_cert::{Body, Declared, Environment, Signature},
    curios_core::{Declarations, Global, Places},
    std::{
        cell::{OnceCell, RefCell},
        collections::{BTreeMap, HashMap, HashSet},
    },
};

/// The environment one walk lends. See the module documentation.
pub struct Lender<'s> {
    /// The module the walk judges, as it was handed.
    module: &'s Declarations,
    /// Where the module holds each name, over no baseline.
    places: OnceCell<Places>,
    /// The units in scope when the walk began.
    scope: &'s Globals<'s>,
    /// The baseline whose verdicts the walk adopts, and where the module holds each name, where it walks over one.
    baseline: Option<(Filed<'s>, &'s Places)>,
    /// The names whose verdict the walk adopted: each is read where the baseline holds it, which is the declaration the walk was handed under that name, term for term.
    adopted: HashSet<Global>,
    /// What the walk judged.
    settled: HashMap<Global, Declared>,
    /// What was concluded of each name whose verdict the walk took: a name stands as the module it was handed holds it, which is as the certifier stated it, a verdict being filed under the key of the item as stated.
    taken: HashMap<Global, Concluded>,
    /// Where the module holds the item of each name the walk judged or took a verdict on.
    stands_at: HashMap<Global, usize>,
    /// What a judgment may come to through each name asked for so far that stands ([`Environment::reached`]): the same for every judgment of the walk, and an item in hand, or a type, is walked whole to say it.
    opened: RefCell<HashMap<Global, Vec<Global>>>,
}

impl<'s> Lender<'s> {
    /// What a walk of `module` over `scope`, and over `baseline` where there is one, lends before it has settled anything.
    pub(crate) fn over(
        module: &'s Declarations,
        scope: &'s Globals<'s>,
        baseline: Option<(Filed<'s>, &'s Places)>,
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
            opened: RefCell::new(HashMap::new()),
        }
    }

    /// Stand the names of an item of the baseline's own on the baseline's verdict: each is read, with all its record files of it, where the baseline holds it.
    pub(crate) fn adopt(&mut self, names: &[Global]) {
        self.adopted.extend(names);
    }

    /// Lend `declared` from here on: what judging the item at `place` left of the names it declares.
    pub(crate) fn settle(&mut self, place: usize, declared: BTreeMap<Global, Declared>) {
        self.stand(place, declared.keys().copied());
        self.settled.extend(declared);
    }

    /// Stand `names`, those the item at `place` declares, on `verdict`.
    pub(crate) fn take(&mut self, place: usize, names: &[Global], verdict: &Verdict) {
        assert_eq!(
            names.len(),
            verdict.concluded.len(),
            "a verdict concludes of each name its item declares"
        );
        self.stand(place, names.iter().copied());
        self.taken
            .extend(names.iter().copied().zip(verdict.concluded.iter().cloned()));
    }

    /// Stand each of `names` at `place`, the item of the module that declares it.
    fn stand(&mut self, place: usize, names: impl Iterator<Item = Global>) {
        self.stands_at.extend(names.map(|name| (name, place)));
    }

    /// Where the module holds each name.
    fn places(&self) -> &Places {
        match &self.baseline {
            Some((_, places)) => places,
            None => self.places.get_or_init(|| Places::of(self.module)),
        }
    }

    /// What the record of `name` concluded, where the walk took the verdict of one, with what the module holds the name at.
    fn taken(&self, name: &Global) -> Option<(&Concluded, Held<'_>)> {
        let made = self.taken.get(name)?;
        let held = held(self.module, self.places(), name).expect("a verdict is taken of an item");

        Some((made, held.by(made.totality)))
    }

    /// What a judgment may come to through `name`, gathered from whichever layer it stands in: `None` where it stands in none yet, and may come to.
    fn opens(&self, name: &Global) -> Option<Vec<Global>> {
        if let Some(place) = self.stands_at.get(name) {
            return Some(reached_through(&self.module.items, *place, name, self));
        }
        if let Some(baseline) = self.standing(name) {
            return Some(baseline.reached(name, self));
        }

        self.scope.in_scope(name).then(|| self.scope.reached(name))
    }

    /// The baseline, where `name` is a declaration whose verdict the walk adopted: what it holds and what its record files are read from there on.
    fn standing(&self, name: &Global) -> Option<Filed<'s>> {
        self.baseline
            .as_ref()
            .filter(|_| self.adopted.contains(name))
            .map(|(baseline, _)| *baseline)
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
        if let Some(opened) = self.opened.borrow().get(name) {
            return opened.clone();
        }
        let Some(opens) = self.opens(name) else {
            return Vec::new();
        };
        self.opened.borrow_mut().insert(*name, opens.clone());

        opens
    }
}
