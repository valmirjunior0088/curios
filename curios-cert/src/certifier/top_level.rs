//! The top-level names a judgment reads: what the item in hand has written of its own, and, of every other name, what the [`Environment`] it is judged over answers.
//!
//! Everything about it is stated rather than assumed: a definition unfolds only at an instance that states its scheme whole, the registry is data no judgment in this crate types, and a name is written once, every way of writing one refusing a name already held.
//!
//! # Two ways to reach a declaration, and they are not the same question
//!
//! [`TopLevel::induct_decl`] and [`TopLevel::struct_decl`] hand back the raw entry. That is correct for the *shared analyses* — positivity walks a declaration's telescopes, inversion reads its `result_sort` — because they analyze the declaration itself and there is no occurrence involved.
//!
//! It is **not** the way a typing rule should reach one. A rule consulting a declaration *for an occurrence* is asking what that occurrence is, and the answer is only meaningful once the occurrence's universe instance and its parameter and index counts have been checked against what the declaration declares. Reading the raw entry and opening its arity at whatever the occurrence carried would let `Telescope::open` abort the walk instead of refusing the item. Those rules go through the checked handle instead.
//!
//! # The item's own names are asked of nobody
//!
//! What the item in hand has not written of a name it declares, no environment answers for: the item is being judged, so whatever another walk held under the name is another declaration ([`TopLevel::judging`]).
//!
//! # A judgment is answered of what it has come to
//!
//! What an item's judgments can read, the item says: the names it reaches, and those each answer opens in its turn ([`Environment::reached`]). That is what decides whether a verdict still stands over an edit, so a judgment that asks for any other name asks for what an edit could move with nothing to say so. It is a defect of the compiler's and ends the walk, naming the item and the name, in the first build that makes it ([`TopLevel::judging`]).
//!
//! # An answer is asked for once a judgment
//!
//! What the environment answers of a name is kept until the next judgment begins ([`TopLevel::begin_judgment`]), a miss as well as an answer. A judgment asks of the few names it holds over and over, and the environment is lent for as long as it lasts, so an answer kept is the answer asking again would give.

use {
    super::{Body, Environment, Error, Signature},
    curios_core::{
        Applications, Global, InductDecl, Item, Member, MemberDefinition, Polarity, Recursion,
        Sort, StructDecl, Term, Totality, UniverseContext, Universes, Variance,
    },
    std::{
        cell::RefCell,
        collections::{BTreeMap, HashMap, HashSet},
    },
};

/// A top-level name an item wrote: what it is, and what it unfolds to if anything.
struct Definition {
    type_: Term,
    value: Option<Term>,
    value_sort: Option<Sort>,
    recursion: Option<(Recursion, usize)>,
    universes: UniverseContext,
}

impl Definition {
    fn body(&self) -> Body<'_> {
        Body {
            value: self.value.as_ref(),
            value_sort: self.value_sort.as_ref(),
            recursion: self
                .recursion
                .as_ref()
                .map(|(recursion, index)| (recursion, *index)),
            universes: &self.universes,
        }
    }
}

/// `member`'s entry, generalized over `universes`.
fn member_entry(member: MemberDefinition, universes: &UniverseContext) -> Definition {
    let MemberDefinition {
        type_,
        body,
        recursion,
        index,
    } = member;

    Definition {
        type_,
        value: Some(body),
        value_sort: None,
        recursion: Some((recursion, index)),
        universes: universes.clone(),
    }
}

/// A name an item declares, as the item's judgment left it: what the certifier hands back of it, and what whoever keeps it lends to every judgment after.
pub struct Declared {
    definition: Definition,
    family: Option<InductDecl>,
    record: Option<StructDecl>,
    totality: Totality,
    polarities: Option<Vec<Polarity>>,
    variances: Option<Vec<Variance>>,
    applications: Option<Applications>,
}

impl Declared {
    pub fn signature(&self) -> Signature<'_> {
        Signature {
            type_: &self.definition.type_,
            universes: &self.definition.universes,
            value_sort: self.definition.value_sort.as_ref(),
            family: self.family.as_ref(),
            record: self.record.as_ref(),
            totality: self.totality,
            polarities: self.polarities.as_deref(),
            variances: self.variances.as_deref(),
            applications: self.applications.as_ref(),
        }
    }

    pub fn body(&self) -> Body<'_> {
        self.definition.body()
    }
}

/// The names the judgments of one item have come to.
struct ComeTo {
    /// The item, by the first name it declares: `None` for the term a program closes with, which declares none.
    item: Option<Global>,
    /// The names the item reaches, and those each name asked for opened.
    names: HashSet<Global>,
    /// The names asked for, each opened once.
    opened: HashSet<Global>,
}

impl ComeTo {
    /// Come to what `name`, which a judgment asks `lent` for, opens.
    ///
    /// # Panics
    ///
    /// Where the judgment has not come to `name`.
    fn open(&mut self, name: &Global, lent: &dyn Environment) {
        assert!(
            self.names.contains(name),
            "the judgment of {} asks for `{}`, which nothing it was answered of reaches",
            match &self.item {
                Some(item) => format!("`{}`", item.faithful()),
                None => "the closing term".to_string(),
            },
            name.faithful()
        );
        if self.opened.insert(*name) {
            self.names.extend(lent.reached(name));
        }
    }
}

/// What one judgment reads a top-level name from.
pub struct TopLevel<'e> {
    lent: &'e dyn Environment,
    /// The names the item being judged declares.
    judging: HashSet<Global>,
    /// What the judgments of that item have come to: `None` where no item is judged, whoever reads a finished declaration being answered of any name.
    come_to: RefCell<Option<ComeTo>>,
    definitions: HashMap<Global, Definition>,
    /// The members of the recursion whose bodies are being checked, each held under its name for that check and no longer ([`TopLevel::open_recursion`]).
    checking: HashMap<Global, Definition>,
    inducts: HashMap<Global, InductDecl>,
    structs: HashMap<Global, StructDecl>,
    /// The polarity vector filed for each registry entry the item accepted: what strict positivity composes through where a family it analyzes mentions this one. The vector an entry carries is elaboration's, which nothing here reads; an entry with no vector filed answers `Mixed`.
    polarities: HashMap<Global, Vec<Polarity>>,
    /// The registry entries of the item whose strict positivity was refused, which files no vector: told from one the item has not judged yet, whose reader takes the refusing answer until that judgment files its own.
    unpositive: HashSet<Global>,
    /// The variance vector filed for each registry entry the item accepted: what a comparison of two instances of the family reads. The vector an entry carries is elaboration's, which the certifier holds to this one and reads nowhere else.
    variances: HashMap<Global, Vec<Variance>>,
    /// How each definition of the item applies its parameters, where it applies one every use of which is seen: what a judgment grades a call in a callback the definition is handed by.
    applications: HashMap<Global, Applications>,
    /// The verdict on every name the item has settled, `Total` among them.
    verdicts: HashMap<Global, Totality>,
    /// What the environment answered of each name this judgment asked it.
    signatures: RefCell<HashMap<Global, Option<Signature<'e>>>>,
    bodies: RefCell<HashMap<Global, Option<Body<'e>>>>,
}

impl<'e> TopLevel<'e> {
    /// The names of `lent`, and of an item that has written none.
    pub fn over(lent: &'e dyn Environment) -> Self {
        Self {
            lent,
            judging: HashSet::new(),
            come_to: RefCell::new(None),
            definitions: HashMap::new(),
            checking: HashMap::new(),
            inducts: HashMap::new(),
            structs: HashMap::new(),
            polarities: HashMap::new(),
            unpositive: HashSet::new(),
            variances: HashMap::new(),
            applications: HashMap::new(),
            verdicts: HashMap::new(),
            signatures: RefCell::new(HashMap::new()),
            bodies: RefCell::new(HashMap::new()),
        }
    }

    /// Judge the item declaring `own` from here on, which reaches `reached`: the environment is asked nothing of its names, and of the others only those the item reaches and those each answer opens.
    pub fn judging(&mut self, own: &[Global], reached: impl IntoIterator<Item = Global>) {
        self.judging.clear();
        self.judging.extend(own);
        *self.come_to.get_mut() = Some(ComeTo {
            item: own.first().copied(),
            names: reached.into_iter().collect(),
            opened: HashSet::new(),
        });
        self.begin_judgment();
    }

    /// Come to `name`, which the item's judgment asks the environment for, where an item is judged.
    fn come_to(&self, name: &Global) {
        if let Some(come_to) = &mut *self.come_to.borrow_mut() {
            come_to.open(name, self.lent);
        }
    }

    /// Ask the environment again from here on.
    pub fn begin_judgment(&mut self) {
        self.signatures.get_mut().clear();
        self.bodies.get_mut().clear();
    }

    /// What the environment says of the signature of `name`, a name of another item's.
    fn lent_signature(&self, name: &Global) -> Option<Signature<'e>> {
        if self.judging.contains(name) {
            return None;
        }
        if let Some(kept) = self.signatures.borrow().get(name) {
            return *kept;
        }
        self.come_to(name);
        let answer = self.lent.signature(name);
        self.signatures.borrow_mut().insert(*name, answer);

        answer
    }

    /// What the environment says `name`, a name of another item's, unfolds to.
    fn lent_body(&self, name: &Global) -> Option<Body<'e>> {
        if self.judging.contains(name) {
            return None;
        }
        if let Some(kept) = self.bodies.borrow().get(name) {
            return *kept;
        }
        self.come_to(name);
        let answer = self.lent.body(name);
        self.bodies.borrow_mut().insert(*name, answer);

        answer
    }

    /// What the item wrote under `name`.
    fn written(&self, name: &Global) -> Option<&Definition> {
        self.definitions
            .get(name)
            .or_else(|| self.checking.get(name))
    }

    /// What `name` unfolds to, as the item wrote it or the environment lends it.
    fn unfolds(&self, name: &Global) -> Option<Body<'_>> {
        match self.written(name) {
            Some(definition) => Some(definition.body()),
            None => self.lent_body(name),
        }
    }

    /// Record `name` at `type_`, generalized over `universes`, with `value` as its body where it has one and `value_sort` as the sort that body inhabits where it is a type the certifier checked it at — or refuse it, where a definition already stands under `name`.
    ///
    /// **Written once.** A judgment reads what a name means when it is made, and a remembered reduct is a function of the definitions it unfolded. An entry written over a held name would leave both stating what the name no longer holds, so the write is refused and neither is ever revisited: the memos, a sibling component, need to know nothing of this one.
    pub fn insert(
        &mut self,
        name: &Global,
        type_: &Term,
        value: Option<&Term>,
        value_sort: Option<&Sort>,
        universes: &UniverseContext,
    ) -> Result<(), Error> {
        self.unheld(name)?;
        self.definitions.insert(
            *name,
            Definition {
                type_: type_.clone(),
                value: value.cloned(),
                value_sort: value_sort.cloned(),
                recursion: None,
                universes: universes.clone(),
            },
        );

        Ok(())
    }

    /// Record `member` under the name its recursion gives it, generalized over `universes`, or refuse it where the name is held: written once, as [`TopLevel::insert`] writes a definition.
    pub fn insert_member(
        &mut self,
        member: MemberDefinition,
        universes: &UniverseContext,
    ) -> Result<(), Error> {
        let name = member.recursion.names()[member.index];
        self.unheld(&name)?;
        self.definitions
            .insert(name, member_entry(member, universes));

        Ok(())
    }

    /// The refusal of a second definition under `name`.
    fn unheld(&self, name: &Global) -> Result<(), Error> {
        match self.scheme_of(name) {
            Some(_) => Err(Error::Redeclared(*name)),
            None => Ok(()),
        }
    }

    /// Hold `recursion`'s members under their names while its bodies are checked, once it is shown to end: a body reads a member through its local, which stands for the name. Nothing else of the item reads them, and they are held no further than [`TopLevel::close_recursion`].
    pub fn open_recursion(&mut self, recursion: &Recursion, universes: &UniverseContext) {
        for (index, name) in recursion.names().iter().enumerate() {
            let member = recursion.definition(index, universes.identity_instance());
            self.checking.insert(*name, member_entry(member, universes));
        }
    }

    /// End what [`TopLevel::open_recursion`] began.
    pub fn close_recursion(&mut self) {
        self.checking.clear();
    }

    /// Register an `induct` registry entry under `name`, or refuse it where one already stands there: written once, as [`TopLevel::insert`] writes a definition.
    pub fn declare_induct(&mut self, name: &Global, declaration: &InductDecl) -> Result<(), Error> {
        if self.induct_decl(name).is_some() {
            return Err(Error::Redeclared(*name));
        }

        self.inducts.insert(*name, declaration.clone());

        Ok(())
    }

    /// Hold `declaration` under `name` in place of the item's own entry registered there: the same family, stating what the certifier read of its payloads where the declaration that declares it was judged (`certifier::stating`).
    pub fn restate_induct(&mut self, name: &Global, declaration: &InductDecl) {
        if let Some(held) = self.inducts.get_mut(name) {
            *held = declaration.clone();
        }
    }

    /// [`TopLevel::declare_induct`] for a `struct` registry entry.
    pub fn declare_struct(&mut self, name: &Global, declaration: &StructDecl) -> Result<(), Error> {
        if self.struct_decl(name).is_some() {
            return Err(Error::Redeclared(*name));
        }

        self.structs.insert(*name, declaration.clone());

        Ok(())
    }

    /// File `vector` as the variance vector of the registry entry under `name`: written as the entry is accepted and read from then on by every comparison of two of the family's instances.
    pub fn file_variances(&mut self, name: &Global, vector: Vec<Variance>) {
        self.variances.insert(*name, vector);
    }

    /// How two instances of the family `name` compare in its `index`th universe parameter, by the vector filed for it: [`Variance::Invariant`] where none is, and past the end of one, which is the equality every level was compared at before a vector existed.
    pub fn variance(&self, name: &Global, index: usize) -> Variance {
        let filed = match self.variances.get(name) {
            Some(vector) => Some(vector.as_slice()),
            None => self
                .lent_signature(name)
                .and_then(|signature| signature.variances),
        };

        filed
            .and_then(|vector| vector.get(index).copied())
            .unwrap_or(Variance::Invariant)
    }

    /// File how the definition `name` applies its parameters: read from then on by every judgment that hands it a callback.
    pub fn file_applications(&mut self, name: &Global, applications: Applications) {
        self.applications.insert(*name, applications);
    }

    /// How the definition `name` applies its parameters, where that is filed.
    pub fn applications(&self, name: &Global) -> Option<&Applications> {
        self.applications.get(name).or_else(|| {
            self.lent_signature(name)
                .and_then(|signature| signature.applications)
        })
    }

    /// File `totality` as the verdict on `name`.
    pub fn file_totality(&mut self, name: &Global, totality: Totality) {
        self.verdicts.insert(*name, totality);
    }

    /// The verdict on `name`: `None` where nothing answers for it, as nothing does for a name of the item until the item is classified.
    pub fn totality(&self, name: &Global) -> Option<Totality> {
        self.verdicts.get(name).copied().or_else(|| {
            self.lent_signature(name)
                .map(|signature| signature.totality)
        })
    }

    /// File `vector` as the polarity vector of the registry entry under `name`: written as the entry is accepted and read from then on by every judgment that composes through the family.
    pub fn file_polarities(&mut self, name: &Global, vector: Vec<Polarity>) {
        self.polarities.insert(*name, vector);
    }

    /// Record that the strict positivity of the registry entry under `name` was refused.
    pub fn refuse_positivity(&mut self, name: &Global) {
        self.unpositive.insert(*name);
    }

    /// Whether the strict positivity of the family `name` was refused.
    pub fn positivity_refused(&self, name: &Global) -> bool {
        self.unpositive.contains(name)
            || self
                .lent_signature(name)
                .is_some_and(|signature| signature.positivity_refused())
    }

    /// How the family `name` uses its parameter at `index`, by the vector filed for it: [`Polarity::Mixed`] where none is, and past the end of one.
    pub fn polarity(&self, name: &Global, index: usize) -> Polarity {
        self.filed_polarities(name)
            .and_then(|vector| vector.get(index).copied())
            .unwrap_or(Polarity::Mixed)
    }

    /// Whether the family `name` was judged and its polarity vector filed.
    pub fn judged(&self, name: &Global) -> bool {
        self.filed_polarities(name).is_some()
    }

    fn filed_polarities(&self, name: &Global) -> Option<&[Polarity]> {
        match self.polarities.get(name) {
            Some(vector) => Some(vector),
            None => self
                .lent_signature(name)
                .and_then(|signature| signature.polarities),
        }
    }

    /// An `induct` registry entry, as data. See the module documentation on why a typing rule wants the checked handle instead.
    pub fn induct_decl(&self, name: &Global) -> Option<&InductDecl> {
        self.inducts.get(name).or_else(|| {
            self.lent_signature(name)
                .and_then(|signature| signature.family)
        })
    }

    /// A `struct` registry entry, as data. See the module documentation on why a typing rule wants the checked handle instead.
    pub fn struct_decl(&self, name: &Global) -> Option<&StructDecl> {
        self.structs.get(name).or_else(|| {
            self.lent_signature(name)
                .and_then(|signature| signature.record)
        })
    }

    /// The universe scheme `name` was generalized under, for a reference that states its instance.
    pub fn scheme_of(&self, name: &Global) -> Option<(&Term, &UniverseContext)> {
        match self.written(name) {
            Some(definition) => Some((&definition.type_, &definition.universes)),
            None => self
                .lent_signature(name)
                .map(|signature| (signature.type_, signature.universes)),
        }
    }

    /// The value `name` was defined at, under its own universe parameters: what a definition is, read as an analysis of the scheme reads it rather than at an occurrence.
    pub fn body(&self, name: &Global) -> Option<&Term> {
        self.unfolds(name).and_then(|body| body.value)
    }

    /// What `name` unfolds to at a stated universe instance, only where the instance states its scheme whole: see [`Body`].
    pub fn value_at(&self, name: &Global, universes: &Universes) -> Option<&Term> {
        self.unfolds(name)
            .filter(|body| body.recursion.is_none() && body.universes.stated_by(universes))
            .and_then(|body| body.value)
    }

    /// The member of a recursion `name` is at a stated universe instance, under the condition [`TopLevel::value_at`] unfolds a definition of any other kind.
    pub fn member_at(&self, name: &Global, universes: &Universes) -> Option<Member> {
        let body = self
            .unfolds(name)
            .filter(|body| body.universes.stated_by(universes))?;
        let (recursion, index) = body.recursion?;

        Some(recursion.at(universes.clone()).member(index))
    }

    /// The sort `name`'s value inhabits at a stated universe instance, under its own parameters, where it states one: an instance short of the scheme is withheld, as its value is.
    pub fn value_sort_at(&self, name: &Global, universes: &Universes) -> Option<&Sort> {
        self.unfolds(name)
            .filter(|body| body.universes.stated_by(universes))
            .and_then(|body| body.value_sort)
    }

    /// Take out each name `item` declares, as the item's judgment left it: what stands of it from here on.
    ///
    /// # Panics
    ///
    /// Where a name of `item` was left undefined or unclassified, which no judgment that ran to its end leaves, a refused one included.
    pub fn declared(&mut self, item: &Item) -> BTreeMap<Global, Declared> {
        item.declared_names()
            .into_iter()
            .map(|name| {
                let declared = Declared {
                    definition: self
                        .definitions
                        .remove(&name)
                        .expect("an item's judgment defines every name it declares"),
                    family: self.inducts.remove(&name),
                    record: self.structs.remove(&name),
                    totality: self
                        .verdicts
                        .remove(&name)
                        .expect("an item's judgment classifies every name it declares"),
                    polarities: self.polarities.remove(&name),
                    variances: self.variances.remove(&name),
                    applications: self.applications.remove(&name),
                };

                (name, declared)
            })
            .collect()
    }
}
