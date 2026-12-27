//! Which of a unit's declarations are one recursion.
//!
//! **Found, never written.** The lowering hands on each declaration alone, and a declaration names any other wherever either is written, so which of them need one another is what the walk that elaborates them finds: a declaration asked for while it is itself being asked for closes a cycle, and the declarations on it, with every other the texts show to be of it ([`Recursions::shown`]), are one recursion from then on ([`Recursions::tie`]), which grows where asking for it closes another.
//!
//! **A recursion's members stand in the order of their names**, a member after each its own signature names ([`in_canonical_order`]), so moving a declaration in its file changes nothing it compiles to.
//!
//! **Over a baseline, one the baseline holds stands until something of it moved.** It is read off the baseline's item the first time one of its members is asked about, and is one here while every member is as it was lowered. One that is to be made again is taken apart and found again ([`Recursions::take_apart`]): what held it together may be what was edited.
//!
//! A declaration is named here by the place its lowered item is written at, and a recursion by the first of its members' places, its leader.

use {
    super::Over,
    crate::Context,
    curios_common::{Qualifier, strongly_connected},
    curios_core::{Build, Declarations, Definitions, Global, Item, Nominals, RecItem, Shaped},
    curios_surface::Lowered,
    std::{
        cell::RefCell,
        collections::{BTreeSet, HashMap},
        rc::Rc,
    },
};

/// Several declarations that need one another.
struct Recursion {
    /// The first of its members as written.
    leader: usize,
    /// Every member, in the order the recursion holds them.
    members: Vec<usize>,
    /// The baseline's, which nothing has asked to be made again.
    inherited: bool,
}

/// Which of a unit's declarations are one recursion. See the module documentation.
pub struct Recursions<'a> {
    definitions: &'a Definitions<Lowered>,
    declarations: &'a Declarations,
    over: Option<Over<'a>>,
    /// The recursion each declaration asked about stands in, `None` where it stands alone: what the walk tied or took apart, and otherwise what the baseline holds.
    standing: RefCell<HashMap<usize, Option<Rc<Recursion>>>>,
    /// The unit's declarations each declaration asked about names, in the order they are written ([`Recursions::named`]).
    named: RefCell<HashMap<usize, Rc<[usize]>>>,
}

impl<'a> Recursions<'a> {
    pub fn new(
        definitions: &'a Definitions<Lowered>,
        declarations: &'a Declarations,
        over: Option<Over<'a>>,
    ) -> Self {
        Self {
            definitions,
            declarations,
            over,
            standing: RefCell::default(),
            named: RefCell::default(),
        }
    }

    /// The recursion `declaration` stands in, where it stands in one.
    fn of(&self, declaration: usize) -> Option<Rc<Recursion>> {
        if let Some(standing) = self.standing.borrow().get(&declaration) {
            return standing.clone();
        }

        let inherited = self.inherited(declaration).map(Rc::new);
        let mut standing = self.standing.borrow_mut();
        for member in inherited
            .as_ref()
            .map_or(&[declaration][..], |recursion| &recursion.members)
        {
            standing.insert(*member, inherited.clone());
        }

        inherited
    }

    /// The recursion the baseline holds `declaration` in, where every member of it is as it was lowered.
    fn inherited(&self, declaration: usize) -> Option<Recursion> {
        let over = self.over?;
        let first = *self.definitions.items.names(declaration).first()?;
        let place = over.places.place(&first)?;
        let names = over.baseline.items.names(place.item());
        if names
            .iter()
            .any(|name| over.dropped.contains(name) || over.relowered.contains(name))
        {
            return None;
        }
        let members = names
            .iter()
            .map(|name| {
                self.declarations
                    .declaration(name)
                    .expect("a name the baseline declares and the edit did not drop is the unit's")
            })
            .collect::<BTreeSet<_>>();

        (members.len() > 1).then(|| self.recursion(members, true))
    }

    /// The recursion of `members`.
    fn recursion(&self, members: BTreeSet<usize>, inherited: bool) -> Recursion {
        Recursion {
            leader: *members.first().expect("a recursion has a member"),
            members: in_canonical_order(self.definitions, members),
            inherited,
        }
    }

    /// The leader of the recursion `declaration` stands in: itself where it stands alone.
    pub fn leader(&self, declaration: usize) -> usize {
        self.of(declaration)
            .map_or(declaration, |recursion| recursion.leader)
    }

    /// What the unit's declaration of `name` is asked for by: its leader. `None` where the unit declares no such name.
    pub fn owner(&self, name: &Global) -> Option<usize> {
        self.declarations
            .declaration(name)
            .map(|declaration| self.leader(declaration))
    }

    /// Every declaration of the recursion `declaration` stands in, in the order it holds them: itself where it stands alone.
    pub fn members(&self, declaration: usize) -> Vec<usize> {
        self.of(declaration)
            .map_or_else(|| vec![declaration], |recursion| recursion.members.clone())
    }

    /// The lowered item of each of [`Recursions::members`].
    pub fn items(&self, declaration: usize) -> impl Iterator<Item = &'a Item<Lowered>> {
        let definitions = self.definitions;

        self.members(declaration)
            .into_iter()
            .map(move |member| &definitions.items[member])
    }

    /// Every name [`Recursions::members`] declare, as the one item they elaborate as declares them ([`Item::declared_names`]): each member's own, in their order, and then the constructors of each. The first is the one the recursion is filed under.
    pub fn names(&self, declaration: usize) -> Vec<Global> {
        let declared = self
            .items(declaration)
            .map(Item::declared_names)
            .collect::<Vec<_>>();
        if let [alone] = declared.as_slice() {
            return alone.clone();
        }
        let own = declared.iter().map(|names| names[0]);
        let constructors = declared.iter().flat_map(|names| &names[1..]).copied();

        own.chain(constructors).collect()
    }

    /// The name each of [`Recursions::members`] is written as.
    pub fn written(&self, declaration: usize) -> Vec<Global> {
        self.items(declaration)
            .map(|item| item.declared_names()[0])
            .collect()
    }

    /// Every name the lowered forms of [`Recursions::members`] reach.
    pub fn reaches(&self, declaration: usize) -> BTreeSet<Global> {
        self.items(declaration).flat_map(Item::reaches).collect()
    }

    /// The unit's declarations the lowered form of `declaration` alone reaches, in the order they are written, read off it once.
    pub fn named(&self, declaration: usize) -> Rc<[usize]> {
        if let Some(named) = self.named.borrow().get(&declaration) {
            return Rc::clone(named);
        }

        let named = self.definitions.items[declaration]
            .reaches()
            .iter()
            .filter_map(|name| self.declarations.declaration(name))
            .collect::<BTreeSet<_>>()
            .into_iter()
            .collect::<Rc<[usize]>>();
        self.named
            .borrow_mut()
            .insert(declaration, Rc::clone(&named));

        named
    }

    /// Every declaration of the unit the lowered forms of [`Recursions::members`] reach, in the order they are written.
    pub fn reached(&self, declaration: usize) -> BTreeSet<usize> {
        self.members(declaration)
            .into_iter()
            .flat_map(|member| self.named(member).to_vec())
            .collect()
    }

    /// The unit's declarations by what their texts show to be one recursion: those whose lowered forms reach one another beside each other, and each that stands so alone by itself. One `among` leaves out is not read, and reaches nothing here.
    pub fn components(&self, among: Option<&BTreeSet<usize>>) -> Vec<Vec<usize>> {
        strongly_connected(self.definitions.items.places(), |declaration| {
            match among.is_none_or(|among| among.contains(&declaration)) {
                true => self.named(declaration).to_vec(),
                false => Vec::new(),
            }
        })
    }

    /// Each declaration of a recursion the texts show ([`Recursions::components`]), beside all of it.
    pub fn shown(&self, among: Option<&BTreeSet<usize>>) -> HashMap<usize, Rc<[usize]>> {
        self.components(among)
            .into_iter()
            .filter(|members| members.len() > 1)
            .flat_map(|members| {
                let shown = Rc::<[usize]>::from(members.as_slice());

                members
                    .into_iter()
                    .map(move |member| (member, Rc::clone(&shown)))
            })
            .collect()
    }

    /// Whether `declaration` stands in a recursion of the baseline's.
    pub fn stands_inherited(&self, declaration: usize) -> bool {
        self.of(declaration)
            .is_some_and(|recursion| recursion.inherited)
    }

    /// Whether the declarations led by `leaders` can be one recursion: definitions all, or types of one kind, since Core holds no other. A `foreign` reaches nothing that reaches it back, so it leads none but itself.
    pub fn joinable(&self, leaders: &[usize]) -> bool {
        let mut kinds =
            leaders
                .iter()
                .flat_map(|leader| self.items(*leader))
                .map(|item| match item {
                    Item::Let(_) | Item::Rec(_) => None,
                    Item::Nominal(nominals) => Some(nominals.entries()[0].1.declared()),
                    Item::Foreign(_) => Some(curios_core::Declared::Foreign),
                });
        let first = kinds.next();

        kinds.all(|kind| Some(kind) == first)
    }

    /// Make one recursion of the declarations led by `leaders`, answering its leader.
    pub fn tie(&self, leaders: &[usize]) -> usize {
        let members = leaders
            .iter()
            .flat_map(|leader| self.members(*leader))
            .collect::<BTreeSet<_>>();
        let recursion = Rc::new(self.recursion(members, false));
        let mut standing = self.standing.borrow_mut();
        for member in &recursion.members {
            standing.insert(*member, Some(Rc::clone(&recursion)));
        }

        recursion.leader
    }

    /// Take the recursion `declaration` stands in apart, answering its members, each of which stands alone from here on.
    pub fn take_apart(&self, declaration: usize) -> Vec<usize> {
        let members = self.members(declaration);
        let mut standing = self.standing.borrow_mut();
        for member in &members {
            standing.insert(*member, None);
        }

        members
    }

    /// The recursion `declaration` stands in as the one item it elaborates as, opened in the attempt just begun: its own item where it stands alone.
    ///
    /// **Each member is opened alone, and only then joined**: what a lowering leaves open it numbers within its declaration, so two members' first holes are two holes.
    pub fn opened(&self, context: &mut Context, declaration: usize) -> Item<Lowered> {
        let mut items = self
            .items(declaration)
            .map(|item| context.open_item(item))
            .collect::<Vec<_>>();
        if items.len() == 1 {
            return items.remove(0);
        }

        if let Item::Nominal(_) = items[0] {
            return Item::Nominal(Nominals::new(
                items
                    .iter()
                    .flat_map(Item::nominals)
                    .map(|(name, nominal)| (*name, nominal.clone()))
                    .collect(),
            ));
        }
        let mut members = Vec::new();
        for item in items {
            match item {
                Item::Let(definition) => {
                    let local = context.fresh(definition.name.qualifier().map(Qualifier::last));
                    members.push((local, *definition));
                }
                // One that names itself is closed over itself, and closed again over them all.
                Item::Rec(rec) => {
                    let locals = rec
                        .exports()
                        .iter()
                        .map(|member| context.fresh(member.name.qualifier().map(Qualifier::last)))
                        .collect::<Vec<_>>();
                    let opened =
                        rec.opened(&locals.iter().map(Lowered::free_var).collect::<Vec<_>>());
                    members.extend(locals.into_iter().zip(opened));
                }
                Item::Nominal(_) | Item::Foreign(_) => {
                    unreachable!("a recursion's members are of one kind")
                }
            }
        }

        Item::Rec(RecItem::new(members))
    }
}

/// `members`, declarations of `definitions`, in the order their recursion holds them: by name, so where each is written moves nothing, but a member after each its own signature names, since a signature is judged before any body and reads the members ahead of it. Two signatures that name each other are refused whichever is first ([`Error::TypeNeedsItsRecursion`](crate::Error::TypeNeedsItsRecursion)).
fn in_canonical_order(definitions: &Definitions<Lowered>, members: BTreeSet<usize>) -> Vec<usize> {
    struct Member {
        place: usize,
        names: Vec<Global>,
        /// What its signature names.
        read: BTreeSet<Global>,
    }

    let mut left = members
        .into_iter()
        .map(|place| {
            let item = &definitions.items[place];

            Member {
                place,
                names: item.declared_names(),
                read: match item {
                    Item::Foreign(foreign) => foreign.reaches(),
                    Item::Let(_) | Item::Rec(_) => item
                        .definitions()
                        .iter()
                        .flat_map(|definition| definition.type_.reaches())
                        .collect(),
                    Item::Nominal(nominals) => nominals
                        .entries()
                        .iter()
                        .flat_map(|(_, entry)| entry.former_domains())
                        .flat_map(Shaped::reaches)
                        .collect(),
                },
            }
        })
        .collect::<Vec<_>>();
    left.sort_by(|this, that| this.names.cmp(&that.names));

    let mut ordered = Vec::with_capacity(left.len());
    while !left.is_empty() {
        let named_by = |member: &Member| {
            left.iter().position(|other| {
                other.place != member.place
                    && other.names.iter().any(|name| member.read.contains(name))
            })
        };
        let next = left
            .iter()
            .position(|member| named_by(member).is_none())
            // Signatures that name each other, of which the one taken here is refused: what each names, followed from the first, comes round to one that stands on their cycle.
            .unwrap_or_else(|| {
                let mut met = BTreeSet::new();
                let mut at = 0;
                while met.insert(at) {
                    at = named_by(&left[at]).expect("a member that names none was taken above");
                }
                at
            });
        ordered.push(left.remove(next).place);
    }

    ordered
}
