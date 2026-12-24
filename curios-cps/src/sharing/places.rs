//! Where a function's names may stand while [`judgment`](super::judgment) walks it: each a set of places in objects, beside the holes something was lifted out of and the marks of what something else shares.
//!
//! A name, a hole and a mark are each what *may* be so, and only grow where paths join. What is known of an object goes where the object goes: a move answers, for each place, the places it becomes.

use {
    super::Asks,
    crate::{Atom, ContinuationId, Literal, NodeId, RowId, ValueId},
    std::collections::{BTreeMap, BTreeSet, btree_map},
};

/// How many steps a place keeps where a continuation is entered. Any number is sound, a place cut short standing for all below it too, and a cut is what keeps a loop's places finite. A cut at one step refused 27 right verdicts over modules drawn at random, and gained none.
const STEPS_KEPT: usize = 3;

/// An object no slot is known to hold, by what made it one.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Root {
    /// What a parameter lent to the function was handed, by its place.
    Lent(usize),
    /// What an owned parameter was given, by its place.
    Given(usize),
    /// What an owned parameter of a continuation was handed.
    Entered(ContinuationId, usize),
    /// What the node builds.
    Made(NodeId),
    /// What the node put out of the slot or the index it wrote.
    PutOut(NodeId, usize),
    /// What the call at the node answers, by its place.
    Answered(NodeId, usize),
    /// Any of what an earlier round made.
    Earlier,
    /// What the node being judged has lifted and not yet set down.
    Apart(usize),
}

/// An element's index, as the read or the write names it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Index {
    Literal(u32),
    Value(ValueId),
    Any,
}

impl Index {
    pub fn of(atom: &Atom) -> Self {
        match atom {
            // An index past a machine word is in no list, and any index is what may be said of it.
            Atom::Literal(Literal::Nat(at)) => u32::try_from(at).map_or(Index::Any, Index::Literal),
            Atom::Value(value) => Index::Value(*value),
            Atom::Literal(_) | Atom::Fun(_) | Atom::Filler => Index::Any,
        }
    }
}

/// One step into an object.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Step {
    /// The slot of a row, which names the row so that a refusal can name the slot.
    Slot(RowId, usize),
    /// The field of a tuple.
    Field(usize),
    /// The element of a list.
    At(Index),
}

impl Step {
    fn may_be(self, other: Step) -> bool {
        match (self, other) {
            (Step::Slot(_, one), Step::Slot(_, other)) => one == other,
            (Step::At(Index::Literal(one)), Step::At(Index::Literal(other))) => one == other,
            (Step::At(_), Step::At(_)) => true,
            (Step::Slot(..) | Step::Field(_) | Step::At(_), _) => self == other,
        }
    }
}

/// An object, or a part of one: a root and the steps from it. A deep one stands for the object its steps reach and for everything below it.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Place {
    pub root: Root,
    pub steps: Vec<Step>,
    pub deep: bool,
}

impl Place {
    pub fn of(root: Root) -> Self {
        Place {
            root,
            steps: Vec::new(),
            deep: false,
        }
    }

    /// The part `step` reaches in this.
    pub fn then(&self, step: Step) -> Self {
        let mut place = self.clone();
        if !place.deep {
            place.steps.push(step);
        }
        place
    }

    /// Whether what stands here may stand at `at` or below it.
    pub fn under(&self, at: &Place) -> bool {
        if self.root != at.root {
            return false;
        }
        for (index, step) in at.steps.iter().enumerate() {
            match self.steps.get(index) {
                None => return self.deep,
                Some(own) if own.may_be(*step) => {}
                Some(_) => return false,
            }
        }
        true
    }

    /// Whether one is the other or lies below it, or may.
    pub fn overlaps(&self, other: &Place) -> bool {
        self.under(other) || other.under(self)
    }

    /// Whether what stands here surely stands at `at` or below it. No two places at any index are surely one.
    fn begins_at(&self, at: &Place) -> bool {
        self.root == at.root
            && self.steps.starts_with(&at.steps)
            && !at.steps.contains(&Step::At(Index::Any))
    }

    /// Whether this names one object.
    pub fn sure(&self) -> bool {
        self.root != Root::Earlier && !self.deep && !self.steps.contains(&Step::At(Index::Any))
    }

    /// This as it stands once what stood at `at` stands at `to`; every step of `at` it has not taken is one a deep place may have.
    fn moved(&self, at: &Place, to: &Place) -> Place {
        let below = self.steps.iter().skip(at.steps.len());
        Place {
            root: to.root,
            steps: to.steps.iter().chain(below).copied().collect(),
            deep: self.deep,
        }
    }

    /// What this becomes where what stood at `at` moves to `to`: it goes along, and where it only may stand there it also stays.
    fn carried(&self, at: &Place, to: &Place) -> Option<Vec<Place>> {
        if self.begins_at(at) {
            Some(vec![self.moved(at, to)])
        } else if self.under(at) {
            Some(vec![self.clone(), self.moved(at, to)])
        } else {
            None
        }
    }

    fn cut(&self) -> Option<Vec<Place>> {
        (self.steps.len() > STEPS_KEPT).then(|| {
            vec![Place {
                root: self.root,
                steps: self.steps[..STEPS_KEPT].to_vec(),
                deep: true,
            }]
        })
    }
}

/// Where a name may stand.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Known {
    /// It may name what was given away or written over, by the lifts that asked.
    Lost(Asks),
    /// One of these places, or, where `shared`, something something else holds. With neither it is no object, or a constant.
    At {
        shared: bool,
        places: BTreeSet<Place>,
    },
}

impl Known {
    pub fn no_object() -> Self {
        Known::At {
            shared: false,
            places: BTreeSet::new(),
        }
    }

    pub fn shared() -> Self {
        Known::At {
            shared: true,
            places: BTreeSet::new(),
        }
    }

    pub fn at(root: Root) -> Self {
        Known::At {
            shared: false,
            places: BTreeSet::from([Place::of(root)]),
        }
    }

    fn places(&self) -> impl Iterator<Item = &Place> {
        match self {
            Known::At { places, .. } => Some(places),
            Known::Lost(_) => None,
        }
        .into_iter()
        .flatten()
    }

    /// Join `other` in, and whether anything was gained. A name lost on one path is lost.
    pub fn join(&mut self, other: Known) -> bool {
        match (&mut *self, other) {
            (Known::Lost(asks), Known::Lost(more)) => {
                asks.extend(more);
                false
            }
            (Known::Lost(_), Known::At { .. }) => false,
            (Known::At { .. }, lost @ Known::Lost(_)) => {
                *self = lost;
                true
            }
            (
                Known::At { shared, places },
                Known::At {
                    shared: also,
                    places: more,
                },
            ) => {
                let gained = also && !*shared || !more.is_subset(places);
                if gained {
                    *shared |= also;
                    places.extend(more);
                }
                gained
            }
        }
    }
}

/// What a place is known by.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Name {
    /// What a call or a node outside the module answers, on its way to a continuation's parameter.
    Answer(usize),
    /// What a jump hands a parameter, on its way there.
    Handed(usize),
    Of(ValueId),
}

impl Name {
    /// The least of them.
    const FIRST: Self = Name::Answer(0);

    pub fn of(atom: &Atom) -> Option<Self> {
        match atom {
            Atom::Value(value) => Some(Name::Of(*value)),
            Atom::Literal(_) | Atom::Fun(_) | Atom::Filler => None,
        }
    }
}

/// What is known of each name. What moves one object reads the names of no other, by an index a block's first move makes: a state that is only handed on or joined has none.
#[derive(Debug, Clone, Default)]
pub struct Names {
    known: BTreeMap<Name, Known>,
    /// Each root beside each name with a place under it.
    under: Option<BTreeSet<(Root, Name)>>,
}

impl Names {
    pub fn get(&self, name: &Name) -> Option<&Known> {
        self.known.get(name)
    }

    pub fn insert(&mut self, name: Name, known: Known) {
        if let Some(under) = &mut self.under {
            let before = self.known.get(&name).into_iter().flat_map(Known::places);
            for place in before {
                under.remove(&(place.root, name));
            }
            under.extend(known.places().map(|place| (place.root, name)));
        }
        self.known.insert(name, known);
    }

    /// Each name with a place under `root` becomes what `to` answers for whether it may be shared and its places, and stays where it answers nothing.
    fn change(&mut self, root: Root, to: impl Fn(bool, &BTreeSet<Place>) -> Option<Known>) {
        let known = &self.known;
        let under = self.under.get_or_insert_with(|| {
            let mut under = Vec::new();
            for (name, known) in known {
                under.extend(known.places().map(|place| (place.root, *name)));
            }
            under.into_iter().collect()
        });
        let changed = under
            .range((root, Name::FIRST)..)
            .take_while(|(of, _)| *of == root)
            .filter_map(|(_, name)| {
                let Known::At { shared, places } = &known[name] else {
                    panic!("{name:?} is lost, and stands under {root:?}");
                };
                Some((*name, to(*shared, places)?))
            });
        for (name, known) in changed.collect::<Vec<_>>() {
            self.insert(name, known);
        }
    }

    /// The places of every name become what `to` answers for each, which stays where it answers none.
    fn every(&mut self, to: impl Fn(&Place) -> Option<Vec<Place>>) {
        self.under = None;
        for known in self.known.values_mut() {
            if let Known::At { places, .. } = known
                && let Some(moved) = moved_places(places, &to)
            {
                *places = moved;
            }
        }
    }

    /// Each name by the one `to` answers for it, and those it answers none for left out.
    pub fn renamed(self, to: impl Fn(Name) -> Option<Name>) -> Self {
        let named = self.known.into_iter();
        Names {
            known: named
                .filter_map(|(name, known)| Some((to(name)?, known)))
                .collect(),
            under: None,
        }
    }

    fn join(&mut self, other: Names) -> bool {
        self.under = None;
        let mut gained = false;
        for (name, known) in other.known {
            match self.known.entry(name) {
                btree_map::Entry::Occupied(mut own) => gained |= own.get_mut().join(known),
                btree_map::Entry::Vacant(own) => {
                    own.insert(known);
                    gained = true;
                }
            }
        }
        gained
    }
}

/// What is known at one point of a function.
#[derive(Debug, Clone, Default)]
pub struct State {
    pub names: Names,
    /// The places whose object was lifted out, by the lifts that asked.
    pub holes: BTreeMap<Place, Asks>,
    /// The places whose object something else shares.
    pub marks: BTreeSet<Place>,
}

impl State {
    /// Every place becomes the places `to` answers for it, and stays where it answers none.
    pub fn every(&mut self, to: impl Fn(&Place) -> Option<Vec<Place>>) {
        self.names.every(&to);
        let (holes, marks) = (self.holes.keys().cloned(), self.marks.iter().cloned());
        let (holes, marks) = (holes.collect::<Vec<_>>(), marks.collect::<Vec<_>>());
        self.move_facts(holes, marks, to);
    }

    /// Every place under `root` becomes the places `to` answers for it, and stays where it answers none. A name's places under another root stay.
    pub fn every_under(&mut self, root: Root, to: impl Fn(&Place) -> Option<Vec<Place>>) {
        self.every_name_under(root, &to);
        self.every_fact_under(root, to);
    }

    fn every_name_under(&mut self, root: Root, to: impl Fn(&Place) -> Option<Vec<Place>>) {
        let to = |place: &Place| (place.root == root).then(|| to(place)).flatten();
        self.names.change(root, |shared, places| {
            let places = moved_places(places, to)?;
            Some(Known::At { shared, places })
        });
    }

    fn every_fact_under(&mut self, root: Root, to: impl Fn(&Place) -> Option<Vec<Place>>) {
        let holes = self.holes_under(root).map(|(hole, _)| hole.clone());
        let holes = holes.collect();
        let marks = self.marks_under(root).cloned().collect();
        self.move_facts(holes, marks, to);
    }

    /// Those of `holes` and `marks` that `to` moves are taken out before any is put where it goes.
    fn move_facts(
        &mut self,
        holes: Vec<Place>,
        marks: Vec<Place>,
        to: impl Fn(&Place) -> Option<Vec<Place>>,
    ) {
        let mut moved = Vec::new();
        for hole in holes {
            if let Some(places) = to(&hole)
                && let Some(asks) = self.holes.remove(&hole)
            {
                moved.push((places, asks));
            }
        }
        for (places, asks) in moved {
            for place in places {
                let hole = self.holes.entry(place).or_default();
                hole.extend(asks.iter().copied());
            }
        }
        let mut moved = Vec::new();
        for mark in marks {
            if let Some(places) = to(&mark) {
                self.marks.remove(&mark);
                moved.extend(places);
            }
        }
        self.marks.extend(moved);
    }

    fn holes_under(&self, root: Root) -> impl Iterator<Item = (&Place, &Asks)> {
        // A root by itself is the first of its places.
        self.holes
            .range(Place::of(root)..)
            .take_while(move |(hole, _)| hole.root == root)
    }

    pub fn marks_under(&self, root: Root) -> impl Iterator<Item = &Place> {
        self.marks
            .range(Place::of(root)..)
            .take_while(move |mark| mark.root == root)
    }

    /// What stood under `root` stands under an earlier round's.
    pub fn set_aside(&mut self, root: Root) {
        self.set_down(root, &Place::of(Root::Earlier));
    }

    /// What stands under `root` is set down at `to`.
    pub fn set_down(&mut self, root: Root, to: &Place) {
        let from = Place::of(root);
        self.every_under(root, |place| Some(vec![place.moved(&from, to)]));
    }

    /// The object at `at` is lifted out, to stand by itself under `root`: the names at it and below it go along, and the holes and the marks below it.
    pub fn lift(&mut self, at: &Place, root: Root) {
        let to = Place::of(root);
        self.every_name_under(at.root, |place| place.carried(at, &to));
        // One at `at` itself, which no lift is let past, or at another index, which a sure name is not at, is of the slot and stays there; a deep one above may be of something below.
        self.every_fact_under(at.root, |place| {
            (place.deep || place.steps.len() > at.steps.len())
                .then(|| place.carried(at, &to))
                .flatten()
        });
    }

    /// The object at `at` is written over: what stood there stands by itself, under `root`, and a hole that was there goes along, the slot being filled.
    pub fn put_out(&mut self, at: &Place, root: Root) {
        let to = Place::of(root);
        self.set_aside(root);
        self.every_under(at.root, |place| place.carried(at, &to));
    }

    /// Every name that may be the object at `root` itself is lost.
    pub fn lose(&mut self, root: Root, asks: &Asks) {
        let itself = Place::of(root);
        self.names.change(root, |_, places| {
            let may_be = places.iter().any(|place| itself.under(place));
            may_be.then(|| Known::Lost(asks.clone()))
        });
    }

    /// Every name at `root` or below it is lost, by what `asks` answers for the steps to it, and nothing is left there.
    pub fn lose_whole(&mut self, root: Root, asks: impl Fn(&[Step]) -> Asks) {
        self.names.change(root, |_, places| {
            let there = places.iter().filter(|place| place.root == root);
            let asks = there.flat_map(|place| asks(&place.steps));
            Some(Known::Lost(asks.collect()))
        });
        self.every_fact_under(root, |_| Some(Vec::new()));
    }

    /// The lifts that left a hole under `root` that `at` tells of, by a test of each.
    pub fn holes_where(&self, root: Root, at: impl Fn(&Place) -> bool) -> Asks {
        self.holes_under(root)
            .filter(|(hole, _)| at(hole))
            .flat_map(|(_, asks)| asks.iter().copied())
            .collect()
    }

    /// This as a continuation is entered with it: its places cut, and no hole or mark kept under a root no name stands under.
    pub fn entered(mut self) -> Self {
        self.every(Place::cut);
        let told = self.holes.keys().chain(&self.marks);
        let mut unnamed = told.map(|place| place.root).collect::<BTreeSet<_>>();
        for place in self.names.known.values().flat_map(Known::places) {
            if unnamed.is_empty() {
                break;
            }
            unnamed.remove(&place.root);
        }
        if !unnamed.is_empty() {
            self.holes.retain(|hole, _| !unnamed.contains(&hole.root));
            self.marks.retain(|mark| !unnamed.contains(&mark.root));
        }
        self
    }

    /// Join `other` in, and whether anything was gained.
    pub fn join(&mut self, other: State) -> bool {
        let mut gained = self.names.join(other.names);
        for (hole, asks) in other.holes {
            gained |= !self.holes.contains_key(&hole);
            self.holes.entry(hole).or_default().extend(asks);
        }
        if !other.marks.is_subset(&self.marks) {
            self.marks.extend(other.marks);
            gained = true;
        }
        gained
    }
}

/// `places` with each become what `to` answers for it; nothing where `to` moves none.
fn moved_places(
    places: &BTreeSet<Place>,
    to: impl Fn(&Place) -> Option<Vec<Place>>,
) -> Option<BTreeSet<Place>> {
    places.iter().any(|place| to(place).is_some()).then(|| {
        places
            .iter()
            .flat_map(|place| to(place).unwrap_or_else(|| vec![place.clone()]))
            .collect()
    })
}
