//! Where a module holds each name it defines, made once for the module.
//!
//! A finished module is read by name: a later unit's elaboration asks for a definition's type, the certifier for what a name unfolds to, erasure for how one is bound. [`Places`] says where a name is held — the item that declares it and, for a group's member, which member — and is made once for a module and kept with whatever holds the module, so no reader keys a module again.
//!
//! **Looked up, never walked.** The table is a hash's, and nothing reads its order. It is persistent, so the places of a version of a module are its module's with the names of what the version changed placed again ([`Places::place_item`], [`Places::forget`]). Beside it the module's witnesses are kept in the order of their names, which state a witness's concept and key first, so the ones at one key are neighbours and are read with no other ([`Places::witnesses_at`]).
//!
//! **A place states its item's kind.** A place is made here alone, of what the item at it declares, so a definition's names the item as a definition ([`LetAt`]) and a member's as a group ([`GroupAt`]): whoever holds one reads the definition or the group and asks nothing of the item ([`Items::definition`], [`Items::group`]).
//!
//! **One place for a name.** A finished module declares each name once: lowering refuses a second declaration and the certifier a module that carries one. A table made of a module that did would hold the later declaration and say nothing of the earlier, to every reader alike, so such a module is its builder's fault and has no places — asserted, where a walk reports.

#[cfg(test)]
mod tests;

use {
    super::{
        Declared, Definitions, Foreign, Global, Item, Items, Made, MemberDefinition, RecItem,
        Shaped, Term, WitnessId, WitnessKey,
    },
    curios_common::{Persistent, Qualifier, Sorted},
    std::{cell::OnceCell, rc::Rc},
};

/// An item's place among a module's items ([`crate::Items::places`]), as a place keeps it.
fn counted(item: u64) -> usize {
    usize::try_from(item).expect("a place is counted in a usize")
}

/// Where a module holds an item that is a definition: made of what the item declares, and read as the definition it is ([`Items::definition`], [`Item::definition_at`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LetAt(u64);

impl LetAt {
    /// The definition's item, as its place among the module's items.
    pub fn item(self) -> usize {
        counted(self.0)
    }
}

/// Where a module holds an item that is a group: made of what the item declares, and read as the group it is ([`Items::group`], [`Item::group_at`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct GroupAt(u64);

impl GroupAt {
    /// The group's item, as its place among the module's items.
    pub fn item(self) -> usize {
        counted(self.0)
    }
}

/// Where a module holds an item that is a `foreign`: made of what the item declares, and read as the one it is ([`Items::foreign`], [`Item::foreign_at`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ForeignAt(u64);

impl ForeignAt {
    /// The declaration's item, as its place among the module's items.
    pub fn item(self) -> usize {
        counted(self.0)
    }
}

/// Where a module holds one name: an item that is a definition or a `foreign`, or a member of an item that is a group, each by the item's place ([`crate::Items::places`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Place {
    Let(LetAt),
    Member {
        group: GroupAt,
        member: u32,
    },
    /// A name the item makes of an entry it holds: a former of its declaration, or a constructor of a family it declares, made where it is read ([`Places::made`]).
    Made {
        item: u64,
    },
    Foreign(ForeignAt),
}

impl Place {
    /// The item that declares the name, as its place among the module's items.
    pub fn item(&self) -> usize {
        match self {
            Place::Let(at) => at.item(),
            Place::Member { group, .. } => group.item(),
            Place::Made { item } => counted(*item),
            Place::Foreign(at) => at.item(),
        }
    }

    /// Where a module holding one item alone holds its definition.
    pub(crate) fn alone() -> Self {
        Place::Let(LetAt(0))
    }

    /// Where a module holding one item alone holds the `foreign` it is.
    pub(crate) fn foreign_alone() -> Self {
        Place::Foreign(ForeignAt(0))
    }

    /// Where a module holding one item alone holds the member at `member` of the group it is.
    pub(crate) fn member_alone(member: u32) -> Self {
        Place::Member {
            group: GroupAt(0),
            member,
        }
    }
}

/// Where a module holds a name, and what it is read by where the item holds it as no definition of its own: a recursion's member by its type and its body, each other member's name in them, a family's former or constructor by the definition its family's entry makes, and a `foreign` by the type its two halves make, each made the first time the name is read.
#[derive(Debug, Clone)]
struct Held {
    place: Place,
    member: Option<Rc<OnceCell<MemberDefinition>>>,
    made: Option<Rc<OnceCell<Made>>>,
    stated: Option<Rc<OnceCell<Term>>>,
}

/// Where a module holds each name it defines.
#[derive(Debug, Clone, Default)]
pub struct Places {
    places: Persistent<Global, Held>,
    /// The names the module declares as witnesses, in their order.
    witnesses: Sorted<Global, ()>,
}

impl Places {
    /// The places of `definitions`' names: one for each definition, each member of a group and each name an entry makes, and nothing copied.
    pub fn of<T: Shaped>(definitions: &Definitions<T>) -> Self {
        let mut places = Self::default();
        // Asked of what each place declares, which a stored module knows without its item: placing a unit's names reads none of its declarations.
        for place in definitions.items.places() {
            places.place_item(&definitions.items, place);
        }

        places
    }

    /// Place the names the item at `place` of `items` declares there: what a version of a module's places is made with, of the items the version changed.
    pub fn place_item<T: Shaped>(&mut self, items: &Items<T>, place: usize) {
        const TWICE: &str = "a module declares one name twice";
        let item = u64::try_from(place).expect("a place is counted in a u64");
        let group = items.is_group(place);
        let declared = items.declared(place);
        for (name, declared) in &declared {
            if *declared == Declared::Witness {
                self.witnesses.insert(*name, ());
            }
        }
        // An item's definitions' names come first, so a member's place among them is its place among the group's members.
        for (member, (name, declared)) in declared.into_iter().enumerate() {
            let held = match (declared, group) {
                // A former and a constructor are made of the item's entries, never held as a definition.
                (declared, _) if declared.is_made() => Held {
                    place: Place::Made { item },
                    member: None,
                    made: Some(Rc::new(OnceCell::new())),
                    stated: None,
                },
                (Declared::Foreign, _) => Held {
                    place: Place::Foreign(ForeignAt(item)),
                    member: None,
                    made: None,
                    stated: Some(Rc::new(OnceCell::new())),
                },
                (_, false) => Held {
                    place: Place::Let(LetAt(item)),
                    member: None,
                    made: None,
                    stated: None,
                },
                (_, true) => Held {
                    place: Place::Member {
                        group: GroupAt(item),
                        member: u32::try_from(member)
                            .expect("a group's members are counted in a u32"),
                    },
                    member: Some(Rc::new(OnceCell::new())),
                    made: None,
                    stated: None,
                },
            };
            let earlier = self.places.get(&name).map(|earlier| earlier.place.item());
            assert!(earlier.is_none_or(|earlier| earlier == place), "{TWICE}");
            self.places.insert(name, held);
        }
    }

    /// Hold `name` nowhere: a version of a module that no longer declares it, or declares it elsewhere.
    pub fn forget(&mut self, name: &Global) {
        self.places.remove(name);
        self.witnesses.remove(name);
    }

    /// Whether the module declares `name` as a witness.
    pub fn is_witness(&self, name: &Global) -> bool {
        self.witnesses.contains_key(name)
    }

    /// The names the module declares as witnesses, in the order of their names: by concept, then by key.
    pub fn witnesses(&self) -> impl Iterator<Item = &Global> {
        self.witnesses.iter().map(|(name, ())| name)
    }

    /// The witnesses the module declares at `concept` and `key`, in the order of their names: a witness's name states its concept and its key first ([`WitnessId`]), so the ones declared at one key are neighbours, and reading them reads no other.
    pub fn witnesses_at(
        &self,
        concept: &Qualifier,
        key: &WitnessKey,
    ) -> impl Iterator<Item = &Global> {
        let from = Global::Witness(WitnessId::Spelled {
            concept: *concept,
            key: *key,
            module: Qualifier::empty(),
            place: 0,
        });
        let at = (Global::Authored(*concept), *key);

        self.witnesses
            .iter_from(&from)
            .map(|(name, ())| name)
            .take_while(move |name| match name {
                Global::Witness(id) => id.spelled() == Some(at),
                Global::Authored(_) => false,
            })
    }

    /// The place of the item that declares `name`, which is its declaration's: a declaration is one item with every name it declares, a family's constructors among them. `None` where the module declares no such name.
    pub fn declaration(&self, name: &Global) -> Option<usize> {
        self.place(name).map(|place| place.item())
    }

    /// Every name the module declares, in no stated order.
    pub fn names(&self) -> impl Iterator<Item = &Global> {
        self.places.iter().map(|(name, _)| name)
    }

    /// Where the module holds `name`, where it defines it.
    pub fn place(&self, name: &Global) -> Option<Place> {
        self.places.get(name).map(|held| held.place)
    }

    /// What `name`, the member at `member` of `rec`, is read by, kept from the first time it is asked for.
    pub fn member(&self, name: &Global, rec: &RecItem, member: u32) -> &MemberDefinition {
        let cell = self
            .places
            .get(name)
            .and_then(|held| held.member.as_deref())
            .expect("a member of a group the module holds");

        cell.get_or_init(|| rec.member(member as usize))
    }

    /// The type of the `foreign` the module declares, made of its two halves ([`Foreign::type_`]) and kept from the first time it is asked for.
    pub fn stated(&self, foreign: &Foreign) -> &Term {
        let cell = self
            .places
            .get(&foreign.name)
            .and_then(|held| held.stated.as_deref())
            .expect("a `foreign` the module declares");

        cell.get_or_init(|| foreign.type_())
    }

    /// The name `name`, which `item` makes of an entry it holds, as the entry makes it ([`Item::made`]): a former or a constructor, kept from the first time it is asked for.
    pub fn made(&self, name: &Global, item: &Item) -> &Made {
        let cell = self
            .places
            .get(name)
            .and_then(|held| held.made.as_deref())
            .expect("a name the module's item makes");

        cell.get_or_init(|| item.made(name).expect("a made name's item holds its entry"))
    }
}
