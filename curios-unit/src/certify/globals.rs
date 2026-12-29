//! The units in scope before a walk, each read where it stands.
//!
//! [`Globals`] is how an already-certified module reaches a later walk: its definitions at their declared types with their real bodies, the entries its items hold with the formers and constructors made of them, and the certifier's record of its definitions' totality and of its families' polarity vectors. Nothing of a unit is brought in. A name is answered by reference into the unit that holds it, by the places the unit keeps for its names (`curios_core::Places`), so what a walk costs of its scope is what its judgments read. A caller that has units hands them to [`certify_declarations`](crate::certify_declarations) and the walk judges the module it is handed against them. A name is one declaration: an item is refused for a name a unit here declares, whatever it declares under it (`Globals::in_scope`), and nothing about that question identifies an item by where it sits.

use {
    super::Filed,
    curios_cert::{Body, Environment, Signature},
    curios_core::{
        Declarations, Global, Place, Places, Recursion, Sort, Term, Totality, UniverseContext,
    },
};

/// A top-level name's entry as a finished module holds it: what it is, and what it unfolds to if anything.
///
/// The universe context is not decoration: a definition unfolds only through an [`Instance`](curios_core::Instance) that states its scheme whole ([`UniverseContext::stated_by`]), which says at which levels.
#[derive(Clone, Copy)]
pub struct Held<'a> {
    pub type_: &'a Term,
    /// `None` for something with a type and no body: a definition marked a proof ([`curios_core::Definition::proof`]), whose body its own check read and no judgment after it does, a definition whose item's recursion does not descend ([`Held::withheld`]), a `foreign`, and a fixture's opaque head.
    pub value: Option<&'a Term>,
    /// The sort its value inhabits, where it is a definition whose value is a type and states it ([`curios_core::Definition::value_sort`]): checked where the definition was checked.
    pub value_sort: Option<&'a Sort>,
    /// The recursion it is a member of and its position there, where it is one whose value it has: a call of it stands under its name, and unfolds only on demand ([`curios_core::Member`]).
    pub recursion: Option<(&'a Recursion, usize)>,
    pub universes: &'a UniverseContext,
}

impl<'a> Held<'a> {
    /// The same name with nothing to unfold to: a definition the record calls `Unfounded`, which no checker unfolds, its value sort going with its value as a proof's does.
    pub fn withheld(self) -> Self {
        Self {
            value: None,
            value_sort: None,
            recursion: None,
            ..self
        }
    }

    /// What the name unfolds to.
    pub fn unfolds(self) -> Body<'a> {
        Body {
            value: self.value,
            value_sort: self.value_sort,
            recursion: self.recursion,
            universes: self.universes,
        }
    }

    /// The name as `totality` has it read: withheld where it is `Unfounded`.
    pub fn by(self, totality: Totality) -> Self {
        match totality.is_unfounded() {
            true => self.withheld(),
            false => self,
        }
    }
}

/// What `declarations` holds `name` at, where it defines it, by the place its unit keeps for the name: a `def` at its declared type with its body, a recursion's member at its type as a member of it, either with nothing to unfold to where it is marked a proof, a `foreign` at its type with nothing to unfold to, and a former or a family's constructor as its entry makes it.
///
/// One function, read wherever a finished module answers for a name — a unit in scope, a baseline — so no two readers can hold an item two ways.
pub fn held<'a>(
    declarations: &'a Declarations,
    places: &'a Places,
    name: &Global,
) -> Option<Held<'a>> {
    let place = places.place(name)?;
    match place {
        Place::Let(at) => {
            let definition = declarations.items.definition(at);
            // What a finished module publishes is `Definition::published`'s to say, the body and the sort that body inhabits going together because the mark withholds both, as `define_as_stated` writes a proof.
            let (value, value_sort) = definition.published();

            Some(Held {
                type_: &definition.type_,
                value,
                value_sort,
                recursion: None,
                universes: &definition.universe_context,
            })
        }
        Place::Member { group, member } => {
            let rec = declarations.items.group(group);
            let read = places.member(name, rec, member);
            let unfolds = !rec.exports()[member as usize].proof;

            Some(Held {
                type_: &read.type_,
                value: unfolds.then_some(&read.body),
                value_sort: None,
                recursion: unfolds.then_some((&read.recursion, read.index)),
                universes: rec.universe_context(),
            })
        }
        Place::Foreign(at) => {
            let foreign = declarations.items.foreign(at);

            Some(Held {
                type_: places.stated(foreign),
                value: None,
                value_sort: None,
                recursion: None,
                universes: &foreign.universe_context,
            })
        }
        // A former or a family's constructor, as its entry makes it: its type and what it unfolds to, at its declaration's universes.
        Place::Made { .. } => {
            let made = places.made(name, &declarations.items[place.item()]);

            Some(Held {
                type_: &made.type_,
                value: Some(&made.body),
                value_sort: made.value_sort.as_ref(),
                recursion: None,
                universes: &made.universe_context,
            })
        }
    }
}

/// One unit in scope, read where it stands: as its walk filed it, read per name ([`Filed`]).
#[derive(Clone, Copy)]
struct Mounted<'s> {
    unit: Filed<'s>,
    /// Whether the unit is the compiler's own, of which no read is recorded ([`Globals::standing`]).
    fixed: bool,
    /// Whether the unit is other than the one a baseline's walk read, as each is taken to be until something says otherwise ([`Globals::standing`]).
    moved: bool,
}

impl<'s> Mounted<'s> {
    /// Whether this unit declares `name`. An entry is held by the item that declares it, so the names a unit declares are its items'.
    fn holds(&self, name: &Global) -> bool {
        self.unit.places.place(name).is_some()
    }

    /// How many items this unit holds: what says which of two units is the smaller to ask the other of.
    fn size(&self) -> usize {
        self.unit.declarations.items.len()
    }

    /// Whether this unit and `other` hold a name in common, asked of the smaller of the two.
    fn collides(&self, other: &Self) -> bool {
        let (smaller, larger) = match self.size() <= other.size() {
            true => (self, other),
            false => (other, self),
        };
        let items = &smaller.unit.declarations.items;
        items.places().any(|place| {
            items
                .names(place)
                .into_iter()
                .any(|name| larger.holds(&name))
        })
    }
}

/// The units in scope before a walk, each read where it stands.
#[derive(Default)]
pub struct Globals<'s> {
    mounted: Vec<Mounted<'s>>,
}

impl<'s> Globals<'s> {
    /// Put `unit` in scope as its walk filed it — its definitions at their declared types with their real bodies, a proof's withheld, and the entries its items hold — read by the places its unit keeps for it, its record answering for every name it holds: each definition's totality, and each family's and record's vectors, read per name ([`Filed`]).
    ///
    /// A definition stands here exactly as a refused item stands in a walk's environment: at its declared type, with its real body, unjudged. That is deliberate and it is the whole meaning of this type — an environment records what is in scope, and whether the recording is warranted is the caller's question, answered before it ever built one: a unit is made of its walk's accepted answer whole, so what it holds is what that walk filed.
    ///
    /// Names are disjoint by mount, so no two units hold one — asserted rather than reported, where a walk's own write of a held name is reported to it: a collision here is a driver that mounted one name twice, which is a construction bug and not a program's fault.
    pub fn mount(&mut self, unit: Filed<'s>) {
        let mounted = Mounted {
            unit,
            fixed: false,
            moved: true,
        };
        assert!(
            !self
                .mounted
                .iter()
                .any(|earlier| earlier.collides(&mounted)),
            "a mounted unit redeclared a name already in scope"
        );
        self.mounted.push(mounted);
    }

    /// Say of each unit mounted so far, in the order they were mounted, whether it is the compiler's own (`fixed`), and whether it is other than the unit the walk of a baseline read (`moved`): one whose contents changed since, or one that walk was never handed.
    ///
    /// **What a walk over a baseline does with each.** A read of a unit that did not move stands as the baseline's record has it. A read of one that moved stands where the part read digests now to what that record holds of it, by the walk's own digest of the terms in its scope and of the certifier's verdict on them ([`Filed`]). Nothing is recorded of a fixed unit: a baseline is offered by the compiler that made it, so a constant of the compiler is the one every baseline's walk read.
    pub fn standing(&mut self, fixed: &[bool], moved: &[bool]) {
        assert!(
            fixed.len() == self.mounted.len() && moved.len() == self.mounted.len(),
            "what is fixed and what moved are said of each unit mounted"
        );
        for (mounted, (fixed, moved)) in self.mounted.iter_mut().zip(fixed.iter().zip(moved)) {
            mounted.fixed = *fixed;
            mounted.moved = *moved;
        }
    }

    /// The units here, in the order they were mounted, each with whether it is the compiler's own ([`Globals::standing`]): what a scope is made of again elsewhere for a walk to read as it reads this one.
    pub fn units(&self) -> impl Iterator<Item = (Filed<'s>, bool)> {
        self.mounted
            .iter()
            .map(|mounted| (mounted.unit, mounted.fixed))
    }

    /// Whether what a baseline's walk read of `name`, which a unit here declares, stands unasked: the unit is the one that walk read.
    pub(crate) fn unmoved(&self, name: &Global) -> bool {
        self.mounted
            .iter()
            .find(|mounted| mounted.holds(name))
            .is_some_and(|mounted| !mounted.moved)
    }

    /// Whether every unit here is the one a baseline's walk read, so no read of one has moved.
    pub(crate) fn settled(&self) -> bool {
        self.mounted.iter().all(|mounted| !mounted.moved)
    }

    /// Whether a read of `name`, which a unit here declares, is one a walk records: every one but a read of a fixed unit.
    pub(crate) fn recorded(&self, name: &Global) -> bool {
        self.mounted
            .iter()
            .find(|mounted| mounted.holds(name))
            .is_some_and(|mounted| !mounted.fixed)
    }

    /// The unit here that declares `name`, read as its walk filed it.
    pub(crate) fn holding(&self, name: &Global) -> Option<Filed<'s>> {
        self.mounted
            .iter()
            .find(|mounted| mounted.holds(name))
            .map(|mounted| mounted.unit)
    }

    /// Whether a unit here declares `name`.
    ///
    /// A `Global` names one declaration: a module that declares a name a unit in scope does is refused for it, whatever it declares there.
    pub(crate) fn in_scope(&self, name: &Global) -> bool {
        self.mounted.iter().any(|mounted| mounted.holds(name))
    }

    /// The signature of `name`, as the unit that defines it holds it.
    pub(crate) fn signature(&self, name: &Global) -> Option<Signature<'s>> {
        self.holding(name).and_then(|unit| unit.signature(name))
    }

    /// What `name` unfolds to, as the unit that defines it holds it.
    pub(crate) fn body(&self, name: &Global) -> Option<Body<'s>> {
        self.holding(name).and_then(|unit| unit.body(name))
    }
}

impl Environment for Globals<'_> {
    fn signature(&self, name: &Global) -> Option<Signature<'_>> {
        self.signature(name)
    }

    fn body(&self, name: &Global) -> Option<Body<'_>> {
        self.body(name)
    }

    fn believed(&self, name: &Global) -> bool {
        self.in_scope(name)
    }

    fn reached(&self, name: &Global) -> Vec<Global> {
        match self.holding(name) {
            Some(unit) => unit.reached(name, self),
            None => Vec::new(),
        }
    }
}
