//! Where a function's names may stand while [`judgment`](super::judgment) walks it: each a set of places in objects, beside the holes something was lifted out of and the marks of what something else shares.
//!
//! A name, a hole and a mark are each what *may* be so, and only grow where paths join. What is known of an object goes where the object goes: a move answers, for each place, the places it becomes.

use {
    super::Asks,
    crate::{Atom, ContinuationId, Literal, NodeId, RowId, ValueId},
    std::{
        collections::{BTreeMap, BTreeSet, btree_map},
        mem,
    },
};

/// How many steps a place keeps where a continuation is entered. Any number is sound, a place cut short standing for all below it too, and a cut is what keeps a loop's places finite.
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
                let known = (*shared, places.len());
                *shared |= also;
                places.extend(more);
                known != (*shared, places.len())
            }
        }
    }
}

/// What a place is known by.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Name {
    Of(ValueId),
    /// What a call or a node outside the module answers, on its way to a continuation's parameter.
    Answer(usize),
    /// What a jump hands a parameter, on its way there.
    Handed(usize),
}

impl Name {
    pub fn of(atom: &Atom) -> Option<Self> {
        match atom {
            Atom::Value(value) => Some(Name::Of(*value)),
            Atom::Literal(_) | Atom::Fun(_) | Atom::Filler => None,
        }
    }
}

/// What is known at one point of a function.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct State {
    pub names: BTreeMap<Name, Known>,
    /// The places whose object was lifted out, by the lifts that asked.
    pub holes: BTreeMap<Place, Asks>,
    /// The places whose object something else shares.
    pub marks: BTreeSet<Place>,
}

impl State {
    /// Every place becomes the places `to` answers for it, and stays where it answers none.
    pub fn every(&mut self, to: impl Fn(&Place) -> Option<Vec<Place>>) {
        self.every_name(&to);
        self.every_fact(to);
    }

    fn every_name(&mut self, to: impl Fn(&Place) -> Option<Vec<Place>>) {
        for known in self.names.values_mut() {
            if let Known::At { places, .. } = known
                && let Some(moved) = moved_places(places, &to)
            {
                *places = moved;
            }
        }
    }

    fn every_fact(&mut self, to: impl Fn(&Place) -> Option<Vec<Place>>) {
        if self.holes.keys().any(|hole| to(hole).is_some()) {
            for (hole, asks) in mem::take(&mut self.holes) {
                for place in to(&hole).unwrap_or_else(|| vec![hole]) {
                    self.holes
                        .entry(place)
                        .or_default()
                        .extend(asks.iter().copied());
                }
            }
        }
        if let Some(moved) = moved_places(&self.marks, &to) {
            self.marks = moved;
        }
    }

    /// What stood under `root` stands under an earlier round's.
    pub fn set_aside(&mut self, root: Root) {
        let (from, to) = (Place::of(root), Place::of(Root::Earlier));
        self.every(|place| (place.root == root).then(|| vec![place.moved(&from, &to)]));
    }

    /// What stands under `root` is set down at `to`.
    pub fn set_down(&mut self, root: Root, to: &Place) {
        let from = Place::of(root);
        self.every(|place| (place.root == root).then(|| vec![place.moved(&from, to)]));
    }

    /// The object at `at` is lifted out, to stand by itself under `root`: the names at it and below it go along, and the holes and the marks below it.
    pub fn lift(&mut self, at: &Place, root: Root) {
        let to = Place::of(root);
        self.every_name(|place| place.carried(at, &to));
        // One at `at` itself, which no lift is let past, or at another index, which a sure name is not at, is of the slot and stays there; a deep one above may be of something below.
        self.every_fact(|place| {
            (place.deep || place.steps.len() > at.steps.len())
                .then(|| place.carried(at, &to))
                .flatten()
        });
    }

    /// The object at `at` is written over: what stood there stands by itself, under `root`, and the slot is filled.
    pub fn put_out(&mut self, at: &Place, root: Root) {
        let to = Place::of(root);
        self.set_aside(root);
        self.holes.remove(at);
        self.every(|place| place.carried(at, &to));
    }

    /// Every name that may be the object at `root` itself is lost.
    pub fn lose(&mut self, root: Root, asks: &Asks) {
        let itself = Place::of(root);
        for known in self.names.values_mut() {
            if let Known::At { places, .. } = known
                && places.iter().any(|place| itself.under(place))
            {
                *known = Known::Lost(asks.clone());
            }
        }
    }

    /// Every name at `root` or below it is lost, by what `asks` answers for the steps to it, and nothing is left there.
    pub fn lose_whole(&mut self, root: Root, asks: impl Fn(&[Step]) -> Asks) {
        for known in self.names.values_mut() {
            if let Known::At { places, .. } = known
                && places.iter().any(|place| place.root == root)
            {
                *known = Known::Lost(
                    places
                        .iter()
                        .filter(|place| place.root == root)
                        .flat_map(|place| asks(&place.steps))
                        .collect(),
                );
            }
        }
        self.holes.retain(|hole, _| hole.root != root);
        self.marks.retain(|mark| mark.root != root);
    }

    /// The lifts that left a hole `at` tells of, by a test of each hole.
    pub fn holes_where(&self, at: impl Fn(&Place) -> bool) -> Asks {
        self.holes
            .iter()
            .filter(|(hole, _)| at(hole))
            .flat_map(|(_, asks)| asks.iter().copied())
            .collect()
    }

    /// This as a continuation is entered with it: its places cut, and no hole or mark kept under a root no name stands under.
    pub fn entered(mut self) -> Self {
        self.every(Place::cut);
        let roots = self
            .names
            .values()
            .flat_map(|known| match known {
                Known::At { places, .. } => Some(places),
                Known::Lost(_) => None,
            })
            .flatten()
            .map(|place| place.root)
            .collect::<BTreeSet<_>>();
        self.holes.retain(|hole, _| roots.contains(&hole.root));
        self.marks.retain(|mark| roots.contains(&mark.root));
        self
    }

    /// Join `other` in, and whether anything was gained.
    pub fn join(&mut self, other: State) -> bool {
        let mut gained = false;
        for (name, known) in other.names {
            match self.names.entry(name) {
                btree_map::Entry::Occupied(mut own) => gained |= own.get_mut().join(known),
                btree_map::Entry::Vacant(own) => {
                    own.insert(known);
                    gained = true;
                }
            }
        }
        for (hole, asks) in other.holes {
            gained |= !self.holes.contains_key(&hole);
            self.holes.entry(hole).or_default().extend(asks);
        }
        for mark in other.marks {
            gained |= self.marks.insert(mark);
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
