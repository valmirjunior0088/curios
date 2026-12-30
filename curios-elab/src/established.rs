//! What elaboration starts from: the units already elaborated, each declaration read through the compile's table.
//!
//! Elaboration of a compilation unit happens against everything already in scope, and that scope is not a *part* of the unit: it is a set of finished modules. [`Established`] is those modules as a declaration reads them — a name's type, its body, a registry entry, the witness at a key.
//!
//! **What is read of a scope is consed in the table the compile publishes through** (`Established::published`), as it is first read, and kept for as long as the scope is: the item that declares a name, and what a former, a constructor or a group's member is read by, which no item holds as a term. A unit compiled in this process holds what its elaboration built, under its positions, and a restored one is consed a run at a time, so read where it stands a unit would be shared as it was come by, and the elaborator's shortcuts on two terms being one allocation would file one text under two records. Consed in the one table, with every declaration the unit being compiled publishes, each structure as it is spelled is one node wherever a declaration reads it, whichever unit declares it and the compiler's own among them, under no position. A declaration reads a scope's terms here and nowhere else, as it reads its own unit's where the context publishes them; what digests a part of a scope, or surveys one for a report, reads its units as they stand.
//!
//! **A compile pays for what it reads of its scope.** A context is handed the scope and reads through to it where its own stores miss, and a declaration no one reads is neither restored nor consed: no definition is defined again, no registry entry cloned, no witness registered again by reducing a signature its own unit already keyed. A unit in scope answers for its names by the places its own unit keeps for it (`curios_core::Places`), made once for as long as the unit is held.
//!
//! **A baseline is one more layer, of names.** A unit compiled over a baseline reads a declaration it keeps where its context publishes it, consed with every declaration the unit's declarations read: the baseline is what the declaration is published from, and the layer it stands as, above the scope and beneath the unit's own stores, answers which names the declarations it keeps declare and where — the witness at a key, a group's members — and none of their terms or entries. Which it keeps is its walk's to say: the layer answers for none of them at first, then for every declaration but the ones the walk holds to decide, and for each of those from where the walk keeps it ([`Established::keeping`], [`Established::answer_but`], [`Established::keep`]). A walk that holds every declaration leaves it answering for each from where it keeps it.
//!
//! **A witness in scope is found by its name**, which states its concept and its key (`curios_core::WitnessId`): a unit's witnesses are an ordered set of names, so the witnesses at a concept and a key are the names from there on.

use {
    super::{Defined, Error, Question, laws_digest, part_digest},
    crate::{Called, Classifications, Law, Traces},
    curios_common::{Authored, Mount, OnceMap, Qualifier},
    curios_core::{
        ConceptDecl, Declarations, Global, InductDecl, Item, Made, MemberDefinition, Nominal,
        Place, Places, Sharing, StructDecl, Term, Totality, WitnessKey,
    },
    curios_rules::Graded,
    curios_surface::{Islands, island_as_named},
    std::{
        cell::RefCell,
        collections::{HashMap, HashSet},
    },
};

/// One unit handed to a scope as its unit keeps it ([`Established::placed`]): its elaborated module, the places it keeps for its names, the prefixes it claims, what its elaboration concluded of its definitions, and what its lowering recorded of each declaration, which states the module each is written in. `minted` is `None` for a unit read from Curios/Core, which no lowering wrote.
#[derive(Clone, Copy)]
pub struct Preceding<'a> {
    pub declarations: &'a Declarations,
    pub places: &'a Places,
    pub mounts: &'a [Mount],
    pub classifications: &'a Classifications,
    pub islands: Option<&'a Islands>,
}

/// The places of one unit's names: its unit's own, or made here for a module nothing keeps them with.
#[derive(Debug)]
enum Placed<'a> {
    Kept(&'a Places),
    Made(Places),
}

/// What a compile has read of one unit, each consed in the compile's table as it was first read.
#[derive(Debug, Default)]
struct Consed {
    /// The items read, each by its place among the unit's.
    items: OnceMap<usize, Item>,
    /// The formers and constructors read, each as its item's entry makes it.
    made: OnceMap<Global, Made>,
    /// The type of each `foreign` read, as its two halves make it.
    stated: OnceMap<Global, Term>,
    /// The members of groups read, each by its type and its body.
    members: OnceMap<Global, MemberDefinition>,
}

/// One unit in scope, answering for its names.
#[derive(Debug)]
struct Standing<'a> {
    declarations: &'a Declarations,
    consed: Consed,
    places: Placed<'a>,
    /// What its elaboration concluded of each of its definitions besides their terms ([`Classified`](crate::Classified)).
    classifications: &'a Classifications,
    /// What its lowering recorded of each of its declarations, where one wrote it: the module each is written in ([`Standing::island`]).
    islands: Option<&'a Islands>,
    /// Which of its items this unit answers for, where it is a baseline ([`Answering`]). `None` for a unit in scope, which answers for every name it holds.
    answering: Option<RefCell<Answering>>,
    /// What each of its declarations asked and what was concluded of it, where it is a baseline: why a recursion it keeps is not shown to end is read off them ([`Standing::graded`]).
    traces: Option<&'a Traces>,
    /// Whether this unit is other than the one the baseline was compiled after ([`Established::keeping`]).
    moved: bool,
    /// Whether this unit is the compiler's own ([`Established::fixed`]).
    fixed: bool,
}

/// Which of its items a baseline answers for, by each one's place among them.
#[derive(Debug)]
enum Answering {
    /// These alone: the items a walk has kept so far.
    Kept(HashSet<usize>),
    /// Every item but these: those of the declarations a walk holds and has not kept, and of the names the unit no longer declares.
    Withheld(HashSet<usize>),
}

impl<'a> Standing<'a> {
    /// The module `name`, which this unit declares, is declared in: what its lowering recorded, or where the name itself stands for a unit no lowering wrote ([`island_as_named`]).
    fn island(&self, name: &Global) -> Qualifier {
        self.islands
            .map_or_else(|| island_as_named(name), |islands| islands.of(name))
    }

    fn places(&self) -> &Places {
        match &self.places {
            Placed::Kept(places) => places,
            Placed::Made(places) => places,
        }
    }

    /// Whether this unit answers for `name`, where it holds it.
    fn answers(&self, name: &Global) -> bool {
        let Some(answering) = &self.answering else {
            return true;
        };

        self.places()
            .place(name)
            .is_some_and(|place| match &*answering.borrow() {
                Answering::Kept(kept) => kept.contains(&place.item()),
                Answering::Withheld(withheld) => !withheld.contains(&place.item()),
            })
    }

    /// Answer for the item declaring `name` from here on.
    fn keep(&self, name: &Global) {
        if let (Some(answering), Some(place)) = (&self.answering, self.places().place(name)) {
            match &mut *answering.borrow_mut() {
                Answering::Kept(kept) => {
                    kept.insert(place.item());
                }
                Answering::Withheld(withheld) => {
                    withheld.remove(&place.item());
                }
            }
        }
    }

    /// Whether this unit answers for `name`'s terms and entries: a unit in scope does where it holds `name`, and a baseline for none, a kept declaration being read where the context publishes it.
    fn reads(&self, name: &Global) -> bool {
        self.answering.is_none() && self.answers(name)
    }

    /// The item at `place`, consed in `table` as it is first read.
    fn item(&self, place: usize, table: &Sharing) -> &Item {
        self.consed
            .items
            .get_or_insert_with(place, || self.declarations.items[place].shared(table))
    }

    /// The entry the former `name` is made of, as [`Standing::item`] reads the item that holds it.
    fn nominal(&self, name: &Global, table: &Sharing) -> Option<&Nominal> {
        if !self.reads(name) {
            return None;
        }

        match self.places().place(name)? {
            place @ Place::Made { .. } => self.item(place.item(), table).nominal(name),
            Place::Let(_) | Place::Member { .. } | Place::Foreign(_) => None,
        }
    }

    fn definition(&self, name: &Global, table: &Sharing) -> Option<Defined<'_>> {
        if !self.reads(name) {
            return None;
        }

        let place = self.places().place(name)?;
        let item = self.item(place.item(), table);
        let classified = self.classifications.classified(name);
        // Of a definition alone: a former, a constructor and a `foreign` are total by construction, below.
        let totality = || {
            classified
                .and_then(|classified| classified.totality)
                .expect("a unit files a verdict of each definition it holds")
        };
        let applications = classified
            .map(|classified| &classified.applications)
            .filter(|applications| !applications.states_nothing());
        let vectors = classified.map(|classified| &classified.vectors);
        match place {
            Place::Let(at) => {
                let definition = item.definition_at(at);
                let totality = totality();

                Some(Defined {
                    type_: &definition.type_,
                    // What a proof's mark withholds. One that recurses is a recursion's member, below.
                    body: definition.published().0,
                    recursion: None,
                    universe_context: &definition.universe_context,
                    totality,
                    applications,
                    vectors,
                    value_sort: definition.published().1,
                })
            }
            Place::Member { group, member } => {
                let rec = item.group_at(group);
                let member = member as usize;
                let definition = &rec.exports()[member];
                let totality = totality();
                let read = self.consed.members.get_or_insert_with(*name, || {
                    let read = rec.member(member);

                    MemberDefinition {
                        type_: table.share(&read.type_),
                        body: table.share(&read.body),
                        ..read
                    }
                });
                let unfolds = !definition.proof && !totality.is_unfounded();

                Some(Defined {
                    type_: &read.type_,
                    body: unfolds.then_some(&read.body),
                    recursion: unfolds.then_some((&read.recursion, read.index)),
                    universe_context: rec.universe_context(),
                    totality,
                    applications,
                    vectors,
                    value_sort: None,
                })
            }
            // A `foreign`, at the type its two halves make and unfolding to nothing: total, a call of it being a description.
            Place::Foreign(at) => {
                let foreign = item.foreign_at(at);
                let type_ = self
                    .consed
                    .stated
                    .get_or_insert_with(*name, || table.share(&foreign.type_()));

                Some(Defined {
                    type_,
                    body: None,
                    recursion: None,
                    universe_context: &foreign.universe_context,
                    totality: Totality::Total,
                    applications: None,
                    vectors,
                    value_sort: None,
                })
            }
            // A former or a family's constructor, as its entry makes it: total by construction.
            Place::Made { .. } => {
                let made = self.consed.made.get_or_insert_with(*name, || {
                    item.made(name)
                        .expect("a made name's item holds its entry")
                        .shared(table)
                });

                Some(Defined {
                    type_: &made.type_,
                    body: Some(&made.body),
                    recursion: None,
                    universe_context: &made.universe_context,
                    totality: Totality::Total,
                    applications: None,
                    vectors,
                    value_sort: made.value_sort.as_ref(),
                })
            }
        }
    }

    /// The recursion `name` is of, as this unit's elaboration graded it, and its place in it, where this is a baseline that answers for it and it is not shown to end.
    fn graded(&self, name: &Global) -> Option<(&Graded, usize)> {
        if !self.answers(name) {
            return None;
        }
        let graded = self.traces?.graded(name)?;
        let Place::Member { member, .. } = self.places().place(name)? else {
            unreachable!("a recursion alone is graded, and each of its names is a member's");
        };

        Some((graded, member as usize))
    }

    /// The witnesses this unit answers for, in the order of their names: by concept, then by key.
    fn witnesses(&self) -> impl Iterator<Item = &Global> + '_ {
        self.places().witnesses().filter(|name| self.answers(name))
    }

    /// The first witness this unit answers for at `(concept, key)` ([`Places::witnesses_at`]).
    fn witness(&self, concept: &Authored, key: &WitnessKey) -> Option<Global> {
        self.places()
            .witnesses_at(concept, key)
            .find(|name| self.answers(name))
            .copied()
    }
}

/// The modules already elaborated, as scope for elaborating another.
#[derive(Debug, Default)]
pub struct Established<'a> {
    /// The units already elaborated, in dependency order, and last, where a unit is compiled over one, the baseline whose declarations it keeps. Empty for a from-scratch elaboration, where the unit defines every name it mentions.
    units: Vec<Standing<'a>>,
    /// The prefixes each unit in scope claims, in dependency order: what a privilege question is answered out of. Never the baseline's, which is the unit being compiled.
    mounts: Vec<&'a [Mount]>,
    /// Whether any unit in scope is other than the one the baseline was compiled after.
    moved: bool,
    /// The compile's one table ([`Established::published`]).
    published: Sharing,
}

impl<'a> Established<'a> {
    /// The compile's one table: what is read of the scope is consed in it as it is first read, and what a context that reads through this scope publishes is consed in it too (`Context::read_through`), so what a declaration reads of another is one node for each structure as it is spelled, whichever unit declares it.
    pub(crate) fn published(&self) -> &Sharing {
        &self.published
    }

    /// Nothing in scope: the unit is elaborated whole, against itself alone.
    pub fn nothing() -> Self {
        Self::default()
    }

    /// Everything `modules` established, in dependency order, as scope, each beside the prefixes its unit claims and what its elaboration concluded of its definitions: each read by places made here, for a module no unit holds.
    pub fn over(modules: &[(&'a Declarations, &'a [Mount], &'a Classifications)]) -> Self {
        Self {
            units: modules
                .iter()
                .map(|(declarations, _, classifications)| Standing {
                    declarations,
                    consed: Consed::default(),
                    places: Placed::Made(Places::of(declarations)),
                    classifications,
                    islands: None,
                    answering: None,
                    traces: None,
                    moved: false,
                    fixed: false,
                })
                .collect(),
            mounts: modules.iter().map(|(_, mounts, _)| *mounts).collect(),
            moved: false,
            published: Sharing::new(),
        }
    }

    /// Everything `units` established, in dependency order, as scope: each module read by the places its unit keeps for it, beside the prefixes its unit claims and what its elaboration concluded of its definitions.
    pub fn placed(units: &[Preceding<'a>]) -> Self {
        Self {
            units: units
                .iter()
                .map(|unit| Standing {
                    declarations: unit.declarations,
                    consed: Consed::default(),
                    places: Placed::Kept(unit.places),
                    classifications: unit.classifications,
                    islands: unit.islands,
                    answering: None,
                    traces: None,
                    moved: false,
                    fixed: false,
                })
                .collect(),
            mounts: units.iter().map(|unit| unit.mounts).collect(),
            moved: false,
            published: Sharing::new(),
        }
    }

    /// This scope with `fixed` saying of each unit, in the order they stand, whether it is the compiler's own: a constant of the executable, which is one thing under one compiler. Asked before a baseline is laid over the scope.
    ///
    /// **Nothing is recorded of a read of a fixed unit.** A baseline is offered by the compiler that made it, a cabinet's record naming it in its header and a session's entry by living in its process, so a fixed unit is the one every baseline was compiled after and no read of it is asked again.
    pub fn fixed(mut self, fixed: &[bool]) -> Self {
        assert_eq!(
            fixed.len(),
            self.units.len(),
            "what is fixed is said of each unit in scope, before a baseline is laid over them"
        );
        for (unit, fixed) in self.units.iter_mut().zip(fixed) {
            unit.fixed = *fixed;
        }

        self
    }

    /// This scope with `baseline` above it: the unit being compiled, as an earlier text of it elaborated, with the places its unit keeps and what its elaboration concluded of its definitions, answering for none of its declarations until the walk over the unit says which it answers for (`Established::answer_but`) or keeps one (`Established::keep`). It answers names alone: a kept declaration's terms and entries are read where the context publishes them, from here, as each is first read.
    ///
    /// `moved` says of each unit in scope, in the order they stand, whether it is other than the one the baseline was compiled after: one whose contents changed since, or one the baseline's compile was never handed. **A unit that did not move answers for every read of it.** What a kept declaration asked of one stands unasked. What it asked of a unit that moved, or of a name no unit in scope declares where one moved, is asked again by its digest (`Foreign`).
    pub fn keeping(
        mut self,
        baseline: &'a Declarations,
        places: &'a Places,
        classifications: &'a Classifications,
        traces: &'a Traces,
        moved: &[bool],
    ) -> Self {
        assert_eq!(
            moved.len(),
            self.units.len(),
            "what moved is said of each unit in scope"
        );
        for (unit, moved) in self.units.iter_mut().zip(moved) {
            unit.moved = *moved;
        }
        self.moved = moved.contains(&true);
        self.units.push(Standing {
            declarations: baseline,
            consed: Consed::default(),
            places: Placed::Kept(places),
            classifications,
            // Never asked of a baseline: the unit being compiled answers for its own names by what its own lowering recorded.
            islands: None,
            answering: Some(RefCell::new(Answering::Kept(HashSet::new()))),
            traces: Some(traces),
            moved: false,
            fixed: false,
        });

        self
    }

    /// Answer, of the baseline, for every declaration but those declaring `withheld`, from here on: the ones the walk holds to decide, and the ones of names the unit no longer declares. Asked by the walk once it knows what its edit could reach, before anything is asked of the unit.
    pub fn answer_but<'n>(&self, withheld: impl Iterator<Item = &'n Global>) {
        let Some(baseline) = self.units.iter().find(|unit| unit.answering.is_some()) else {
            return;
        };
        let places = baseline.places();
        let withheld = withheld
            .filter_map(|name| places.place(name))
            .map(|place| place.item())
            .collect();
        if let Some(answering) = &baseline.answering {
            *answering.borrow_mut() = Answering::Withheld(withheld);
        }
    }

    /// Keep the baseline's declaration declaring `names`: the baseline answers which names it declares and where from here on, its terms and entries read where the context publishes it. Asked by the walk, where it finds that everything the declaration read stands.
    pub fn keep(&self, names: &[Global]) {
        for unit in &self.units {
            for name in names {
                unit.keep(name);
            }
        }
    }

    /// The prefixes each unit in scope claims, in dependency order.
    pub fn mounts(&self) -> &[&'a [Mount]] {
        &self.mounts
    }

    /// The unit in scope that declares `name`: never the baseline, which is the unit being compiled.
    fn declaring(&self, name: &Global) -> Option<&Standing<'a>> {
        self.units
            .iter()
            .filter(|unit| unit.answering.is_none())
            .find(|unit| unit.places().place(name).is_some())
    }

    /// Whether every unit in scope is the one the baseline was compiled after.
    pub fn settled(&self) -> bool {
        !self.moved
    }

    /// Whether what a baseline read of `name`, which the unit being compiled does not declare, stands unasked: every unit in scope is the one the baseline was compiled after, or the one that declares `name` is. A name no unit declares stands only in the first case, since a unit that moved may have declared it.
    pub fn unmoved(&self, name: &Global) -> bool {
        !self.moved || self.declaring(name).is_some_and(|unit| !unit.moved)
    }

    /// Whether a read of `name`, which the unit being compiled does not declare, is one to record: every one but a read of a fixed unit's declaration.
    pub fn recorded(&self, name: &Global) -> bool {
        self.declaring(name).is_none_or(|unit| !unit.fixed)
    }

    /// The digest of the part `question` asks, of the declaration a unit in scope holds under its name ([`part_digest`]): `Ok(None)` where no unit declares the name, or the one that does holds no such part.
    pub(crate) fn part_digest(&self, question: &Question) -> Result<Option<String>, String> {
        let Some(unit) = question.subject().and_then(|name| self.declaring(name)) else {
            return Ok(None);
        };
        if let Question::Laws(function) = question {
            let laws = unit
                .classifications
                .laws_of(Called::Declared(*function))
                .cloned()
                .collect();

            return laws_digest(laws).map(Some);
        }

        part_digest(
            unit.declarations,
            unit.places(),
            |name| unit.classifications.classified(name),
            |name| unit.island(name),
            question,
        )
    }

    /// The module `name` is declared in, where a unit in scope declares it ([`Standing::island`]).
    pub(crate) fn island(&self, name: &Global) -> Option<Qualifier> {
        self.declaring(name).map(|unit| unit.island(name))
    }

    /// Refuse a scope two of whose units declare a witness at one concept and one key.
    ///
    /// Each unit was held to the orphan rule where it was compiled, which is what keeps two units from declaring one witness; a scope is still asked, since its units arrive from a cabinet and a program resolved through either of two would mean two things. The names say it, so nothing is reduced.
    pub fn coherent(&self) -> Result<(), Error> {
        let mut declared = HashMap::<(Global, WitnessKey), (Global, Qualifier)>::new();
        for unit in &self.units {
            for name in unit.witnesses() {
                let (Some((concept, key)), Global::Witness(id)) = (name.witness_key(), name) else {
                    continue;
                };
                if let Some(first) = declared.insert((concept, key), (*name, *id.module()))
                    && first.1 != *id.module()
                {
                    return Err(Error::duplicate_witness(concept, key, first, *id.module()));
                }
            }
        }

        Ok(())
    }

    /// The last unit answering `asked`: a later unit's answer over an earlier one's, which mount disjointness makes the only one.
    fn find<'s, T>(&'s self, asked: impl Fn(&'s Standing<'a>) -> Option<T>) -> Option<T> {
        self.units.iter().rev().find_map(asked)
    }

    /// The laws the units in scope file of the two calls `calls`, the inner one first ([`Traces::classifications`](crate::Traces::classifications)): one unit's, which declares the inner call's function or stands over the language's operations. Never the baseline's, which is the unit being compiled.
    pub(crate) fn laws(&self, calls: (Called, Called)) -> Vec<(Global, Law)> {
        self.units
            .iter()
            .filter(|unit| unit.answering.is_none())
            .flat_map(|unit| unit.classifications.laws(calls).cloned())
            .collect()
    }

    /// The definition a unit in scope declares under `name`.
    pub(crate) fn definition(&self, name: &Global) -> Option<Defined<'_>> {
        self.find(|unit| unit.definition(name, &self.published))
    }

    /// The recursion `name` is of, as it was graded, and its place in it, where the baseline keeps it and it is not shown to end. A unit in scope says nothing of why one of its own is not: its calls are written in a text its reader does not have.
    pub(crate) fn graded(&self, name: &Global) -> Option<(&Graded, usize)> {
        self.find(|unit| unit.graded(name))
    }

    pub(crate) fn induct_decl(&self, name: &Global) -> Option<&InductDecl> {
        self.find(|unit| unit.nominal(name, &self.published)?.inductive())
    }

    pub(crate) fn struct_decl(&self, name: &Global) -> Option<&StructDecl> {
        self.find(|unit| unit.nominal(name, &self.published)?.record())
    }

    pub(crate) fn concept(&self, name: &Global) -> Option<&ConceptDecl> {
        self.find(|unit| unit.nominal(name, &self.published)?.concept())
    }

    /// The witness a unit in scope declares at `(concept, key)`, by its name.
    pub(crate) fn witness(&self, concept: &Global, key: &WitnessKey) -> Option<Global> {
        let concept = concept.authored()?;

        self.find(|unit| unit.witness(concept, key))
    }

    /// Every witness the units in scope declare, each with its concept and its key: the raw material of a report's survey, never of a resolution.
    pub(crate) fn witnesses(&self) -> Vec<(Global, WitnessKey, Global)> {
        self.units
            .iter()
            .flat_map(Standing::witnesses)
            .filter_map(|name| {
                let (concept, key) = name.witness_key()?;

                Some((concept, key, *name))
            })
            .collect()
    }
}
