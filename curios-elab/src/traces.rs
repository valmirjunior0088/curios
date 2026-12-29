//! What each declaration of a unit asked of the declarations around it, kept with the unit: the record a later compile of the same unit keeps a declaration's elaboration by.
//!
//! **One trace for each declaration, under the name it is written as.** A declaration is an item with every item the lowering generated from it, attempted together in one state, so what the attempt that stood asked is the declaration's. It is filed under the first name its written item declares, which a later lowering of the same text gives it again.
//!
//! **A version of the baseline's.** A unit compiled over a baseline holds its baseline's traces with the trace of each declaration it made filed in place of the one it replaces and each declaration it dropped taken out: the table is persistent and read back in the order of its names ([`Sorted`]), so a trace kept is shared, never copied, and nothing is visited to keep it.
//!
//! **What elaboration concluded of a declaration is its record's.** What a declaration reads of a definition besides its terms — its totality, how it applies its parameters, where its universe parameters reach ([`Classified`]) — is concluded where the declaration elaborates and held by the declaration's record from then on ([`Concluded`]), so a record a recompile shares, a cabinet holds or a compile adopts carries it, and the unit reads a definition's by the record that concludes of it. So is what a question about a place reads of the declaration: the type each of its written places settled at and each of its written binders was opened at ([`SettledPlace`]).
//!
//! **Each declaration's trace a blob, stored with each name written once.** A trace is stored as a blob of its own, and the traces a filing writes are the members of one run ([`TraceTable`]). A trace names the same few declarations its neighbours do: the library's traces hold some forty names each, drawn from the few thousand the library and its scope declare. A name is archived as its segments, and read back through the process's table at an allocation a segment, so a run holds a table of the names and of the witness keys, each once, and a question holds its place there. What the unit reads of other units, the declarations settled before the offer and the stored order are the unit's own, stored with it.
//!
//! **Completed where it is filed, and found by what its declaration was made from.** A cabinet's filing completes each trace with what the declaration was made from, what each question read and what it made ([`Made`]), and names it by those ([`TraceRecord::digest`]): the one record a stage keeps of a declaration, which a later compile keeps the declaration by where it holds the baseline and takes the declaration from where it finds the record among those a cabinet holds for the same input ([`curios_common::Candidates`]). A constructive trace, which "additionally stores the resulting value", where "it makes sense to record many constructive traces per key" (Mokhov, Mitchell and Peyton Jones, [Build Systems à la Carte](https://www.microsoft.com/en-us/research/wp-content/uploads/2018/03/build-systems.pdf), section 4.2.3), the value being held by its identity in the cabinet beside it.

#[cfg(test)]
mod tests;

use {
    crate::{Answered, Called, Law, Question},
    curios_analysis::Graded,
    curios_common::{Blob, Digest, Facet, InKeyOrder, Persistent, Records, Sorted},
    curios_core::{
        Abroad, Applications, Extent, Free, Global, Order, ParameterField, ReadersOf, Sharing,
        Subterm, Task, TaskEntry, TaskRecord, Term, Totality, Trace, Traverse, Var, Variance,
        Visit, WitnessKey, WrittenBinder,
    },
    curios_surface::Lint,
    curios_tracing::profile,
    std::{
        collections::{BTreeMap, BTreeSet, HashMap},
        convert::Infallible,
        hash::Hash,
        ops::Deref,
        rc::Rc,
    },
};

/// What a question read, as a completed record holds it: `None` where it read no part a record holds — whether lemmas are on offer, whether a witness is declared, a key no witness answers, a part of the declaration's own or of a fixed unit's, which a cabinet's address names — and otherwise the digest of the part, `None` within where the name declared no such part.
pub type Read = Option<Option<[u8; 32]>>;

/// What a filing completes a declaration's trace with: what the declaration was made from, what each of its questions read and what it made. See the module documentation.
#[derive(Debug, Clone, PartialEq)]
pub struct Made {
    /// What the declaration was made from: the digest of its lowered item, or of each of a recursion's ([`declaration_input`](crate::declaration_input)).
    pub input: Digest,
    /// What each question read, in the trace's order.
    pub reads: Vec<Read>,
    /// What it made, by its identity: its elaborated item.
    pub output: Digest,
}

/// What elaboration concluded of a declaration as it made it, beside its items: what a compile that keeps the declaration — over a baseline, or from a record a cabinet held — reads of it with nothing elaborated. Made where the declaration elaborates and held by its record, so a record shared, stored or taken from a cabinet carries it.
///
/// What elaboration concluded of the term a program closes with is one as well, which no record holds: it is handed on beside the term (`Observed::closing`).
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Concluded {
    /// What elaboration concluded of each definition the declaration made, by the definition's name ([`Classified`]), its items holding none: what a declaration reads of the definition besides its terms, in this unit, over it as a baseline, or in a unit compiled after it.
    pub classified: Vec<(Global, Classified)>,
    /// The binder lints of its written sites, decided as it is filed (`site_lints`): each site the lowering found no written name reads, less every binder a proof it wrote read, worded by what each site binds. Placed by the extents of its text, which a record is reused only beside, since a lowered item's digest holds them and a declaration lowered again is elaborated again.
    pub lints: Vec<Lint>,
    /// The type each written place of its text settled at, one a place, with the written binder a local there reads ([`SettledPlace`]): what a question about a place answers a term with, as `recorded` writes it. Placed as `lints` are.
    pub settled: Vec<SettledPlace>,
    /// The type each written binder of its text was opened at, as `recorded` writes it: what a local answers where it is bound.
    pub binders: Vec<(WrittenBinder, Term)>,
    /// What each word of its text elaboration resolved names, where it is written, one a place ([`Resolved`]): a pattern's constructor, a field's label. What a question about a place answers such a word with. Placed as `lints` are.
    pub resolved: Vec<(Extent, Resolved)>,
    /// What opens a kept representation in what it states ([`Exposed`]). Placed as `lints` are.
    pub exposed: Vec<Exposed>,
    /// The recursion it is, as it was graded, where it is not shown to end: what a refusal in a later declaration of the unit that stops at one of its definitions says why by. Its calls are placed as `lints` are, so a unit compiled after this one is handed none, and is told of the recursion with no reason. Boxed, since most declarations hold none and each one's record is stored.
    pub graded: Option<Box<Graded>>,
}

/// `types` as a declaration's record keeps them ([`Concluded::settled`], [`Concluded::binders`]): their locals numbered in the order they first appear, the types read in turn, each under its hint. A local's number is how many its declaration had minted before it, so the same types read off two elaborations that minted differently are other terms, where a record kept for what it says is one.
///
/// One numbering serves them all, so a part several of them share is read once and is one node in the record: the places of an application written a group at a time settle at the tails of one type, and numbering each on its own would read, and hold, each tail whole.
pub fn recorded<'t>(types: impl IntoIterator<Item = &'t Term>) -> Vec<Term> {
    let mut numbered = HashMap::<Free, Free>::new();
    // A variable in a metavariable's spine is asked of this hook alone, so each is numbered here. Memoized on node identity, every type being borrowed until the last is read: the first visit numbers a node's locals, and every later one would answer the same.
    let mut number = |_: usize, var: &Var| {
        let local = var.as_free()?;
        let next = numbered.len() as u64;
        let local = *numbered
            .entry(*local)
            .or_insert_with(|| local.numbered(next));
        Some(Subterm::Var(Var::free(local)))
    };
    let mut visit = Visit::renaming_shared(
        &mut number,
        Box::new(|_, term: &Term| (!term.has_local_free()).then(|| term.clone())),
    );

    types
        .into_iter()
        .map(|type_| type_.traverse(&mut visit))
        .collect()
}

/// What opens a kept representation in what a declaration states to whoever sees it, as its author wrote it: in the type of `by`, in a method where `by` is a concept, or in a field or a constructor of the representation `by` opens. The compile holds each to who sees `by`.
///
/// **What was written, and not what the finished type reads.** A proof the elaborator found, or an implicit solved through a function's body, puts there a read nobody wrote, and nothing in the term tells it from a written one.
#[derive(Debug, Clone, PartialEq)]
#[curios_archive::archived]
pub struct Exposed {
    pub by: Global,
    /// Whether it is written in the representation `by` opens, which `by` may keep, and not in its type or a method, which it may not.
    pub representation: bool,
    /// The type whose representation is kept.
    pub kept: Global,
    pub opened: OpenedBy,
    /// Where it is written: `None` for a pattern's field that is written with no label.
    pub at: Option<Extent>,
    /// Where `by` is a witness, which has no name to be seen by: the declarations a reader must see to ask for it, once for each way of writing what it is at, as its author did and as that computes. Whoever sees its concept and every name of either may. Empty for any other declaration.
    pub askable: Vec<Vec<Global>>,
}

/// How a term opens a representation: each is refused outside the subtree a kept one is open in.
#[derive(Debug, Clone, PartialEq)]
#[curios_archive::archived]
pub enum OpenedBy {
    /// It reads the field so written, by a projection or a pattern.
    Field(String),
    /// It builds a value by a literal, an update of another among them. A constructor is a name, which the interface audit answers for.
    Building,
    /// It takes a value apart: a family's by its constructors, or by there being none, and a structure's by a pattern that writes no field, since one that writes some reads each ([`OpenedBy::Field`]).
    Matching,
}

/// What a word a declaration writes names, where elaboration resolved it rather than the lowering ([`Concluded::resolved`]): a declaration — the constructor a pattern's tag names, the method a concept's field label names — or a structure's field, by its label, which no declaration is.
#[derive(Debug, Clone, PartialEq)]
pub enum Resolved {
    Declaration(Global),
    Field { structure: Global, label: String },
}

/// What a word written at a place names ([`Resolved`]), as a [`TraceTable`] holds it: the declaration it names, or whose field it names, by the place of its name, and the field's label where it names one.
#[curios_archive::archived]
struct TabledResolved {
    at: Extent,
    name: u32,
    field: Option<String>,
}

/// The type a written place of a declaration's text settled at ([`Concluded::settled`]), zonked as the declaration was published, and where the place is a use of one of its written binders, which.
#[derive(Debug, Clone, PartialEq)]
#[curios_archive::archived]
pub struct SettledPlace {
    pub at: Extent,
    pub type_: Term,
    pub local: Option<WrittenBinder>,
}

/// What elaborating a declaration read, as its record holds it: what it asked, and what elaboration concluded of it.
#[derive(Debug)]
pub struct Traced {
    asked: Trace<Question, Answered>,
    concluded: Concluded,
}

impl Traced {
    /// What a declaration read that asked `asked`, of which elaboration concluded `concluded`.
    pub fn new(asked: Trace<Question, Answered>, concluded: Concluded) -> Self {
        Self { asked, concluded }
    }

    /// A member of a run of traces ([`TraceTable`]) as the declaration's record.
    fn entry((name, asked, concluded, made): TracedEntry) -> TaskEntry<Self> {
        (name, Self::new(asked, concluded), made)
    }

    /// What elaboration concluded of the declaration.
    pub fn concluded(&self) -> &Concluded {
        &self.concluded
    }
}

/// What a declaration read reads as what it asked.
impl Deref for Traced {
    type Target = Trace<Question, Answered>;

    fn deref(&self) -> &Self::Target {
        &self.asked
    }
}

impl Task for Traced {
    type Made = Made;

    const FACET: Facet = Facet::Elaboration;

    const KIND: u8 = TraceTable::KIND;

    fn input(made: &Made) -> &Digest {
        &made.input
    }

    fn run(&self, name: &Global, made: Option<&Made>) -> Result<Vec<u8>, String> {
        TraceTable::run([(name, &self.asked, &self.concluded, made)])
    }

    fn read(bytes: &[u8]) -> Result<Vec<TaskEntry<Self>>, String> {
        TraceTable::read(bytes).map(|entries| entries.into_iter().map(Self::entry).collect())
    }

    fn member(bytes: &[u8], member: u32) -> Result<TaskEntry<Self>, String> {
        TraceTable::member(bytes, member).map(Self::entry)
    }

    fn fits(&self, made: &Made) -> bool {
        made.reads.len() == self.asked.len()
    }
}

/// A declaration's trace as a unit holds it: what it asked and what elaboration concluded of it (`Concluded`), and once a filing completed it, what it was made from and made (`Made`). Shared with every version that keeps it, beside the digest it is stored under.
pub type TraceRecord = TaskRecord<Traced>;

/// A declaration's record as a unit holds it: shared with every version that keeps it.
pub type HeldTrace = Rc<TraceRecord>;

/// A declaration's record as a run holds it: the name the declaration is written as, its trace, what elaboration concluded of it, and what a filing completed it with.
pub type TracedEntry = (Global, Trace<Question, Answered>, Concluded, Option<Made>);

/// A declaration's record as a run is written from: the name the declaration is written as, its trace, what elaboration concluded of it, and what a filing completed it with, each borrowed.
pub type Entry<'t> = (
    &'t Global,
    &'t Trace<Question, Answered>,
    &'t Concluded,
    Option<&'t Made>,
);

/// Each declaration's trace, by the name it is written as. See the module documentation.
#[derive(Debug, Clone, Default)]
#[curios_archive::archived]
pub struct Traces {
    /// **Stored apart, a blob for each**, and handed back where the traces are restored ([`Records`]): what is archived with the unit is the rest.
    #[archived_skip]
    declarations: Sorted<Global, HeldTrace>,
    /// What the declarations read of declarations the unit does not hold, another unit's or no one's: each part by the question that asked it, with the digest it had (`part_digest`). See [`Abroad`].
    abroad: Rc<Abroad<Question>>,
    /// The declarations settled before the unit's lemmas were offered to a proof the elaborator writes: the prover's vocabulary and everything it reads, by the names they are written as.
    ///
    /// **What a recompile keeps the offer by.** Where an edit reaches none of them, the vocabulary reads what it read, so each declaration stands on the side of the offer it was elaborated on, and the walk over the unit asks none of them again to learn it.
    #[archived_with(curios_archive::Shared)]
    before: Rc<BTreeSet<Global>>,
    /// The order the unit's items are stored in, with what each reaches of the unit and its depth: what a unit compiled over this one gives the order again from the items it made by ([`Order::revised`]), and finds the formers a declaration it publishes names by (`Publisher::publish_formers`).
    order: Order,
    /// The name each definition a record concludes of is filed under: the declaration's whose record holds what elaboration concluded of the definition ([`Concluded`]). Never stored, being read off the records where they are filed or restored.
    #[archived_skip]
    concluding: Sorted<Global, Global>,
}

/// What elaboration concluded of one definition as it published it, beside its terms: what a declaration reads of the definition that Core holds nothing of.
///
/// **The elaborator's alone.** The certifier classifies each definition it judges for itself, and reads a unit in scope by its own record of it (`curios_unit::Certification`), so nothing here is an input to a judgment of the certifier's: a conclusion wrong here costs a certifier refusal and admits nothing ([`curios-cert`'s README](../../curios-cert/README.md)).
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Classified {
    /// Whether the definition terminates on every input that total functions build, together with everything it is closed over ([`curios_core::Definition::closed_over`]): `Partial` where something partial is in its closure, so a declaration that mentions it inherits the verdict rather than analysing what it reaches again. `None` where its verdict waits on a goal, which is so in no stored unit's record: a unit that holds a goal is refused.
    pub totality: Option<Totality>,
    /// How the definition applies its parameters, where it applies one every use of which is seen ([`Applications`]): what a recursion through a callback it is handed is graded by.
    pub applications: Applications,
    /// Where the definition's universe parameters reach its value ([`Vectors`]).
    pub vectors: Vectors,
    /// The law its type states, where it states one a search may apply ([`Law::stated`]).
    pub law: Option<Law>,
}

/// Where a definition's universe parameters reach its value, as elaboration read it off the definition's final terms: what the elaborator's level alignment compares two instances of the definition by. A vector says something only where it holds an irrelevant level, so one that holds none is filed as none.
///
/// The level alignment is its one reader. The certifier compares two instances of a definition by their spines and levels and unfolds where that decides nothing, so it reads none of this: a vector claiming an irrelevance the body denies costs a certifier refusal and admits nothing.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Vectors {
    /// Which of the definition's universe parameters its value holds, one entry per parameter of its universe context: two instances apart in an irrelevant one alone are one term, unfolding either giving the same value. Read off its body as [`curios_core::InductDecl::variances`] is read off a family's telescopes; a position it does not reach is invariant. A recursion's member's is read off its name by the least fixpoint of the group's unfolding, the positions at which the certifier compares two instances of it.
    pub variances: Vec<Variance>,
    /// Which universe parameters each field of its value holds, where that value, beneath the definition's own binders, is a struct or tuple literal: one vector per field in slot order, read off the field's value beneath its own binders as `variances` is read off a body that answers no type. A projection of the definition applied in full is the field's value, so its levels are compared where this field's vector says, not wherever the literal mentions them: a witness is polymorphic in a level its concept's sort-valued member stands at, and a method projected from it holds none of it.
    pub field_variances: Vec<Vec<Variance>>,
    /// Where its value, beneath its own binders, is a field of one of them: which binder and which slot. Applied in full, the definition is that field of the argument the binder takes, so its levels are compared where that field's are, as a projection's are by `field_variances`, and not wherever the argument's own value mentions them: an accessor such as `/std/Str/to_bytes`, whose value is its argument's field, holds of the argument what the projection holds.
    pub parameter_field: Option<ParameterField>,
    /// How many arguments one spine applies the definition in full by, which is where each of these is read: the binders of the function type its type comes to, none for a type that comes to no other. Filed with them, since a type that is a name for a function type states no binder as it is written.
    pub applied_by: usize,
}

impl Vectors {
    /// These, each that says nothing left out: a vector that holds no irrelevant level, and the count where no other says anything.
    pub fn saying(mut self) -> Self {
        let says = |vector: &Vec<Variance>| vector.contains(&Variance::Irrelevant);
        if !says(&self.variances) {
            self.variances.clear();
        }
        if !self.field_variances.iter().any(says) {
            self.field_variances.clear();
        }
        let silent = self.variances.is_empty()
            && self.field_variances.is_empty()
            && self.parameter_field.is_none();

        match silent {
            true => Self::default(),
            false => self,
        }
    }

    /// The definition's own vector with the count, where it says something ([`Vectors::saying`]).
    pub fn of_definition(&self) -> Option<(&[Variance], usize)> {
        (!self.variances.is_empty()).then_some((self.variances.as_slice(), self.applied_by))
    }

    /// The vector of field `slot` of its value with the count, where one of its fields' says something ([`Vectors::saying`]).
    pub fn of_field(&self, slot: usize) -> Option<(&[Variance], usize)> {
        Some((self.field_variances.get(slot)?.as_slice(), self.applied_by))
    }

    /// The field of one of its binders its value is, with the count.
    pub fn of_parameter_field(&self) -> Option<(ParameterField, usize)> {
        Some((self.parameter_field?, self.applied_by))
    }
}

/// What a unit's elaboration concluded of each definition it publishes ([`Classified`]), by the definition's name: all that a unit compiled after it reads of its elaboration.
///
/// **Apart from the records that conclude it.** A declaration's record is a recompile's of its own unit, a blob for each, restored where that compile first asks; what a later unit reads is gathered here where the unit is made ([`Traces::classifications`]) and stored with what the unit is for its successors, so a compile after the unit restores no record of it.
#[derive(Debug, Clone, Default)]
#[curios_archive::archived]
pub struct Classifications {
    #[archived_with(InKeyOrder)]
    concluded: Sorted<Global, Classified>,
    /// The laws the unit states for the units after it, each beside its name: in the order of the calls each is of ([`Law::calls`]), then of their names.
    laws: Vec<(Global, Law)>,
}

impl Classifications {
    /// The laws the unit states of the two calls `calls`, the inner one first, in the order of their names.
    pub fn laws(&self, calls: (Called, Called)) -> impl Iterator<Item = &(Global, Law)> {
        let from = self.laws.partition_point(|(_, law)| law.calls() < calls);

        self.laws[from..]
            .iter()
            .take_while(move |(_, law)| law.calls() == calls)
    }

    /// Whether the definition `name` is a law the unit states for the units after it.
    pub fn is_law(&self, name: &Global) -> bool {
        self.laws.iter().any(|(law, _)| law == name)
    }

    /// Every law the unit states of what `inner` calls, whatever is over it.
    pub fn laws_of(&self, inner: Called) -> impl Iterator<Item = &(Global, Law)> {
        self.laws
            .iter()
            .filter(move |(_, law)| law.calls().0 == inner)
    }

    /// What elaboration concluded of the definition `name` as it published it, where a record of the unit concludes of it.
    pub fn classified(&self, name: &Global) -> Option<&Classified> {
        self.concluded.get(name)
    }
}

impl Traces {
    /// File `record` as the declaration written as `name`'s, in place of the one filed under it: another unit's record of it, held where that unit holds it, or one a cabinet held.
    pub fn share(&mut self, name: Global, record: HeldTrace) {
        self.forget(&name);
        for (definition, _) in &record.concluded.classified {
            self.concluding.insert(*definition, name);
        }
        self.declarations.insert(name, record);
    }

    /// Take out the trace held under `name`, where one is: a declaration no longer written as it.
    pub fn forget(&mut self, name: &Global) {
        let Some(record) = self.declarations.get(name) else {
            return;
        };
        let concluded = record
            .concluded
            .classified
            .iter()
            .map(|(definition, _)| *definition)
            .filter(|definition| self.concluding.get(definition) == Some(name))
            .collect::<Vec<_>>();
        for definition in &concluded {
            self.concluding.remove(definition);
        }
        self.declarations.remove(name);
    }

    /// What the declaration written as `name` asked, where the unit holds one.
    pub fn of(&self, name: &Global) -> Option<&Trace<Question, Answered>> {
        self.held(name).map(|held| &****held)
    }

    /// The trace of the declaration written as `name`, as the unit holds it.
    pub fn held(&self, name: &Global) -> Option<&HeldTrace> {
        self.declarations.get(name)
    }

    /// Each declaration's trace as the unit holds it, in the order of the names the declarations are written as: what the unit stores a blob for.
    pub fn declarations(&self) -> impl Iterator<Item = (&Global, &HeldTrace)> {
        self.declarations.iter()
    }

    /// What the declarations read of declarations the unit does not hold.
    pub fn abroad(&self) -> &Rc<Abroad<Question>> {
        &self.abroad
    }

    /// Hold `abroad` as what the declarations read of declarations the unit does not hold.
    pub fn read(&mut self, abroad: Rc<Abroad<Question>>) {
        self.abroad = abroad;
    }

    /// The declarations settled before the unit's lemmas were offered. See the field.
    pub fn before(&self) -> &BTreeSet<Global> {
        &self.before
    }

    /// Hold `before` as the declarations settled before the unit's lemmas were offered.
    pub fn settle_before(&mut self, before: BTreeSet<Global>) {
        self.before = Rc::new(before);
    }

    /// The order the unit's items are stored in. See the field.
    pub fn order(&self) -> &Order {
        &self.order
    }

    /// Hold `order` as the order the unit's items are stored in.
    pub fn ordered(&mut self, order: Order) {
        self.order = order;
    }

    /// Every declaration's trace, in the order of the names the declarations are written as.
    pub fn each(&self) -> impl Iterator<Item = &Trace<Question, Answered>> {
        self.declarations.iter().map(|(_, trace)| &****trace)
    }

    /// What the unit's records conclude of each definition, gathered by name: what the unit hands a unit compiled after it ([`Classifications`]). `shown` answers whether whoever may name the unit sees a definition, and `supplied` says whether the unit may name the root the compiler supplies.
    ///
    /// **A law is one for others where they see it and it stands with its function**: one the unit declares, or an operation of the language, which no unit does and whose laws stand in the one unit over its root. A law of another unit's function is filed for nobody, or two packages could each have one.
    pub fn classifications(
        &self,
        shown: impl Fn(&Global) -> bool,
        supplied: bool,
    ) -> Classifications {
        let mut concluded = Sorted::new();
        let mut laws = Vec::new();
        for (definition, _) in self.concluding.iter() {
            let Some(classified) = self.classified(definition) else {
                continue;
            };
            concluded.insert(*definition, classified.clone());
            if let Some(law) = &classified.law {
                let stands = match law.calls().0 {
                    Called::Declared(function) => self.concluding.contains_key(&function),
                    Called::Operation(_) => supplied,
                };
                if stands && shown(definition) {
                    laws.push((*definition, law.clone()));
                }
            }
        }
        laws.sort_by_key(|(name, law)| (law.calls(), *name));

        Classifications { concluded, laws }
    }

    /// What elaboration concluded of the definition `name` as it published it, where a record the unit holds concludes of it.
    pub fn classified(&self, name: &Global) -> Option<&Classified> {
        let declaration = self.concluding.get(name)?;
        self.declarations
            .get(declaration)?
            .concluded
            .classified
            .iter()
            .find_map(|(definition, classified)| (definition == name).then_some(classified))
    }

    /// The recursion the definition `name` is of, as it was graded, where a record the unit holds keeps one ([`Concluded::graded`]).
    pub fn graded(&self, name: &Global) -> Option<&Graded> {
        let declaration = self.concluding.get(name)?;

        self.declarations
            .get(declaration)?
            .concluded
            .graded
            .as_deref()
    }
}

/// Which parts of a name a declaration's questions read: a set over the parts a [`Question`] can ask.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Parts(u16);

impl Parts {
    pub const SIGNATURE: Parts = Parts(1);
    pub const BODY: Parts = Parts(1 << 1);
    pub const KIND: Parts = Parts(1 << 2);
    pub const TOTALITY: Parts = Parts(1 << 3);
    pub const VARIANCES: Parts = Parts(1 << 4);
    pub const INDUCT: Parts = Parts(1 << 5);
    pub const STRUCT: Parts = Parts(1 << 6);
    pub const CONCEPT: Parts = Parts(1 << 7);
    pub const SORT: Parts = Parts(1 << 8);
    pub const APPLICATIONS: Parts = Parts(1 << 9);
    pub const LAWS: Parts = Parts(1 << 10);
    /// Every part: what a declaration made or taken away moves of what it declares.
    pub const ALL: Parts = Parts((1 << 11) - 1);

    /// The part `question` asks of the name it is about, where it asks one: a witness's key, whether one is declared and whether lemmas are on offer ask none.
    pub fn of(question: &Question) -> Option<Parts> {
        Some(match question {
            Question::Signature(_) => Parts::SIGNATURE,
            Question::Body(_) => Parts::BODY,
            Question::Kind(_) => Parts::KIND,
            Question::Totality(_) => Parts::TOTALITY,
            Question::Variances(_) => Parts::VARIANCES,
            Question::Applications(_) => Parts::APPLICATIONS,
            Question::Sort(_) => Parts::SORT,
            Question::Induct(_) => Parts::INDUCT,
            Question::Struct(_) => Parts::STRUCT,
            Question::Concept(_) => Parts::CONCEPT,
            Question::Laws(_) => Parts::LAWS,
            Question::Witness(..) | Question::WitnessDeclared(..) | Question::Lemmas => {
                return None;
            }
        })
    }

    /// The question asking each part of `name` in this set.
    pub fn questions(self, name: Global) -> impl Iterator<Item = Question> {
        [
            (Parts::SIGNATURE, Question::Signature(name)),
            (Parts::BODY, Question::Body(name)),
            (Parts::KIND, Question::Kind(name)),
            (Parts::TOTALITY, Question::Totality(name)),
            (Parts::VARIANCES, Question::Variances(name)),
            (Parts::APPLICATIONS, Question::Applications(name)),
            (Parts::SORT, Question::Sort(name)),
            (Parts::INDUCT, Question::Induct(name)),
            (Parts::STRUCT, Question::Struct(name)),
            (Parts::CONCEPT, Question::Concept(name)),
            (Parts::LAWS, Question::Laws(name)),
        ]
        .into_iter()
        .filter(move |(part, _)| self.meets(*part))
        .map(|(_, question)| question)
    }

    /// Both sets of parts.
    pub fn with(self, other: Parts) -> Parts {
        Parts(self.0 | other.0)
    }

    /// Whether the two sets share a part.
    pub fn meets(self, other: Parts) -> bool {
        self.0 & other.0 != 0
    }
}

/// Who asked what, of one stage's traces read backwards: what a recompile over the unit finds the declarations an edit could reach by, from the edit rather than by asking every declaration whether it was reached ([A compile costs what it reads](../../documentation/design/compilation/a-compile-costs-what-it-reads.md)).
///
/// **Read off the traces, never stored.** Made the first time a recompile over the unit asks, and kept with the unit as where its module holds each name is; a unit compiled over a baseline holds the baseline's readers with the edges of every declaration it made or dropped replaced, so a session inverts no trace twice.
///
/// **Looked up, never walked.** Its maps are persistent and keyed by hash, so their order follows the process, and what reads them asks after one name, one key or one declaration at a time.
#[derive(Debug, Clone, Default)]
pub struct Readers {
    /// For each name a question was about, the declarations that asked it, by the name each is written as, with the parts each asked. A witness a goal found is read by its signature.
    parts: ReadersOf<Global, (Global, Parts)>,
    /// For each witness key a goal asked at, or asked whether a witness is declared at, the declarations that asked, with what the key was answered.
    keys: Persistent<(Global, WitnessKey), Keyed>,
    /// Each declaration that asked whether the unit's lemmas were on offer, with what it was answered.
    lemmas: Persistent<Global, bool>,
}

/// The declarations that asked at one witness key, with what it was answered: the witness found standing there, where a goal asked, and whether one was declared there, where that was asked.
///
/// **One answer for the key.** A key no declaration of the unit is declared at is answered by the units in scope alone, the same to every declaration that asks; a key one of the unit's declarations is declared at is told apart by which witnesses the unit declares there.
#[derive(Debug, Clone, Default)]
pub struct Keyed {
    pub readers: Vec<Global>,
    pub answered: KeyAnswers,
}

/// What one witness key was answered: the witness found standing there, where a goal asked, and whether one was declared there, where that was asked.
#[derive(Debug, Clone, Copy, Default)]
pub struct KeyAnswers {
    pub found: Option<Option<Global>>,
    pub declared: Option<bool>,
}

/// The edges one declaration's trace adds: each name it asked about with the parts it asked, each key it asked at with what it was answered there, and what it was answered about the unit's lemmas.
struct Edges {
    parts: Vec<(Global, Parts)>,
    keys: Vec<((Global, WitnessKey), KeyAnswers)>,
    lemmas: Option<bool>,
}

impl Edges {
    fn of(trace: &Trace<Question, Answered>) -> Self {
        let mut parts = Vec::<(Global, Parts)>::new();
        let mut keys = Vec::<((Global, WitnessKey), KeyAnswers)>::new();
        let mut lemmas = None;
        let mut asked =
            |name: Global, part: Parts| match parts.iter_mut().find(|(held, _)| *held == name) {
                Some((_, held)) => *held = held.with(part),
                None => parts.push((name, part)),
            };
        for (question, answered) in trace.asked() {
            match question {
                Question::Witness(concept, key) | Question::WitnessDeclared(concept, key) => {
                    let at = match keys.iter().position(|(held, _)| *held == (*concept, *key)) {
                        Some(at) => at,
                        None => {
                            keys.push(((*concept, *key), KeyAnswers::default()));
                            keys.len() - 1
                        }
                    };
                    match (question, answered) {
                        (Question::Witness(..), Answered::Witness(found)) => {
                            keys[at].1.found = Some(*found);
                            if let Some(found) = found {
                                asked(*found, Parts::SIGNATURE);
                            }
                        }
                        (_, Answered::Whether(declared)) => keys[at].1.declared = Some(*declared),
                        _ => {}
                    }
                }
                Question::Lemmas => lemmas = Some(*answered == Answered::Whether(true)),
                part => {
                    if let (Some(name), Some(read)) = (part.subject(), Parts::of(part)) {
                        asked(*name, read);
                    }
                }
            }
        }

        Self {
            parts,
            keys,
            lemmas,
        }
    }
}

impl Keyed {
    /// This key with `reader` among those that asked, and the answers it was given held as the key's: a declaration made again was answered as the key answers now, and one that read an answer since moved was made again.
    fn asked(&mut self, reader: Global, answered: KeyAnswers) {
        if !self.readers.contains(&reader) {
            self.readers.push(reader);
        }
        if answered.found.is_some() {
            self.answered.found = answered.found;
        }
        if answered.declared.is_some() {
            self.answered.declared = answered.declared;
        }
    }
}

impl Readers {
    /// Who asked what, of `traces`.
    pub fn of(traces: &Traces) -> Self {
        profile!("readers::of", declarations = traces.declarations.len());
        let mut parts = Vec::<(Global, (Global, Parts))>::new();
        // Gathered whole first, as the parts are where their map is made, so each key's readers are built once and not copied at every reader a persistent insert would add.
        let mut keys = BTreeMap::<(Global, WitnessKey), Keyed>::new();
        let mut readers = Readers::default();
        for (reader, trace) in traces.declarations.iter() {
            let edges = Edges::of(trace);
            parts.extend(
                edges
                    .parts
                    .into_iter()
                    .map(|(name, read)| (name, (*reader, read))),
            );
            for (key, answered) in edges.keys {
                keys.entry(key).or_default().asked(*reader, answered);
            }
            if let Some(offered) = edges.lemmas {
                readers.lemmas.insert(*reader, offered);
            }
        }
        readers.parts = ReadersOf::of(parts);
        for (key, asked) in keys {
            readers.keys.insert(key, asked);
        }

        readers
    }

    /// Replace the edges of the declaration written as `reader`: those `earlier`, the trace it held, added are taken out, and those `trace`, the one it holds now, adds are put in. `None` on either side is a declaration that held, or holds, no trace.
    pub fn replace(
        &mut self,
        reader: Global,
        earlier: Option<&Trace<Question, Answered>>,
        trace: Option<&Trace<Question, Answered>>,
    ) {
        let earlier = earlier.map(Edges::of);
        let now = trace.map(Edges::of);
        self.parts.replace(
            earlier
                .iter()
                .flat_map(|edges| edges.parts.iter().map(|(name, _)| *name)),
            |(held, _)| *held == reader,
            now.iter().flat_map(|edges| {
                edges
                    .parts
                    .iter()
                    .map(move |(name, read)| (*name, (reader, *read)))
            }),
        );
        if let Some(edges) = earlier {
            for (key, _) in edges.keys {
                let Some(held) = self.keys.get(&key) else {
                    continue;
                };
                let mut held = held.clone();
                held.readers.retain(|held| *held != reader);
                match held.readers.is_empty() {
                    true => {
                        self.keys.remove(&key);
                    }
                    false => self.keys.insert(key, held),
                }
            }
            self.lemmas.remove(&reader);
        }
        if let Some(edges) = now {
            for (key, answered) in edges.keys {
                let mut asked = self.keys.get(&key).cloned().unwrap_or_default();
                asked.asked(reader, answered);
                self.keys.insert(key, asked);
            }
            if let Some(offered) = edges.lemmas {
                self.lemmas.insert(reader, offered);
            }
        }
    }

    /// The declarations that asked about `name`, each with the parts it asked.
    pub fn of_name(&self, name: &Global) -> &[(Global, Parts)] {
        self.parts.of_key(name)
    }

    /// Whether some declaration asked the part `question` asks of the name it is about.
    pub fn asks(&self, question: &Question) -> bool {
        let (Some(name), Some(asked)) = (question.subject(), Parts::of(question)) else {
            return false;
        };

        self.of_name(name).iter().any(|(_, read)| read.meets(asked))
    }

    /// The declarations that asked at `concept` and `key`: for the witness standing there, or whether one is declared there.
    pub fn at_key(&self, concept: Global, key: WitnessKey) -> &[Global] {
        self.keys
            .get(&(concept, key))
            .map_or(&[], |keyed| keyed.readers.as_slice())
    }

    /// What the declaration written as `reader` was answered about the unit's lemmas being on offer, where it asked.
    pub fn lemmas(&self, reader: &Global) -> Option<bool> {
        self.lemmas.get(reader).copied()
    }

    /// Every name a question was about, each once, in no stated order: what a unit in scope that moved is read again by.
    pub fn names(&self) -> impl Iterator<Item = &Global> {
        self.parts.keys()
    }

    /// Every witness key asked at, with what it was answered and who asked: what a unit in scope that moved may answer otherwise.
    pub fn keys(&self) -> impl Iterator<Item = (&(Global, WitnessKey), &Keyed)> {
        self.keys.iter()
    }
}

/// Declarations' traces as a run of the cabinet holds them: every name and every witness key a question holds, once, and each declaration's questions holding their places, a member of the run.
#[curios_archive::archived]
pub struct TraceTable {
    names: Vec<Global>,
    keys: Vec<WitnessKey>,
    /// Each declaration's trace, in the order of the names the declarations are written as.
    declarations: Vec<TabledTrace>,
}

/// One declaration's record as a [`TraceTable`] holds it: the place of the name it is written as, its questions holding places, and what a filing completed it with.
#[curios_archive::archived]
struct TabledTrace {
    name: u32,
    asked: Trace<Question<u32, u32>, Answered<u32>>,
    classified: Vec<(u32, Classified)>,
    lints: Vec<Lint>,
    settled: Vec<SettledPlace>,
    binders: Vec<(WrittenBinder, Term)>,
    resolved: Vec<TabledResolved>,
    exposed: Vec<Exposed>,
    graded: Option<Box<Graded>>,
    made: Option<TabledMade>,
}

/// What a filing completed a record with ([`Made`]), as a [`TraceTable`] holds it: the names of its binders holding places.
#[curios_archive::archived]
struct TabledMade {
    input: [u8; 32],
    reads: Vec<Read>,
    output: [u8; 32],
}

impl TabledTrace {
    /// The entry this holds, each place read through `name` and `key`.
    fn entry(
        self,
        name: impl Fn(u32) -> Result<Global, String>,
        key: impl Fn(u32) -> Result<WitnessKey, String>,
    ) -> Result<TracedEntry, String> {
        let mut trace = Trace::default();
        for (question, answered) in self.asked.asked() {
            trace.record(question.spelled(&name, &key)?, answered.spelled(&name)?);
        }
        let made = self
            .made
            .map(|made| {
                Ok::<_, String>(Made {
                    input: Digest::from_bytes(made.input),
                    reads: made.reads,
                    output: Digest::from_bytes(made.output),
                })
            })
            .transpose()?;
        let concluded = Concluded {
            classified: self
                .classified
                .into_iter()
                .map(|(place, classified)| Ok((name(place)?, classified)))
                .collect::<Result<_, String>>()?,
            lints: self.lints,
            settled: self.settled,
            binders: self.binders,
            resolved: self
                .resolved
                .into_iter()
                .map(|resolved| {
                    let named = name(resolved.name)?;
                    let names = match resolved.field {
                        Some(label) => Resolved::Field {
                            structure: named,
                            label,
                        },
                        None => Resolved::Declaration(named),
                    };
                    Ok((resolved.at, names))
                })
                .collect::<Result<_, String>>()?,
            exposed: self.exposed,
            graded: self.graded,
        };

        Ok((name(self.name)?, trace, concluded, made))
    }
}

/// The places a table gives its entries, each entry at the place it was first asked for.
struct Placing<T> {
    entries: Vec<T>,
    places: HashMap<T, u32>,
}

impl<T: Copy + Eq + Hash> Placing<T> {
    fn new() -> Self {
        Self {
            entries: Vec::new(),
            places: HashMap::new(),
        }
    }

    fn place(&mut self, entry: T) -> u32 {
        *self.places.entry(entry).or_insert_with(|| {
            let place = u32::try_from(self.entries.len()).expect("a table is counted in a u32");
            self.entries.push(entry);

            place
        })
    }
}

/// The entry `table` holds at `place`, or a refusal naming what the table is `of`.
fn placed<T: Copy>(table: &[T], place: u32, of: &str) -> Result<T, String> {
    usize::try_from(place)
        .ok()
        .and_then(|place| table.get(place))
        .copied()
        .ok_or_else(|| format!("a stored trace holds a {of} its table does not"))
}

impl TraceTable {
    /// The kind a pack's entry names for a member of a run of traces ([`curios_common::Member`]).
    pub const KIND: u8 = 2;

    /// The bytes of a run of `entries`, each a declaration's name, its trace and what a filing completed it with, in their order.
    pub fn run<'t>(entries: impl IntoIterator<Item = Entry<'t>>) -> Result<Vec<u8>, String> {
        curios_archive::to_bytes(&Self::of(entries)).map(|bytes| bytes.to_vec())
    }

    /// The entries of the run `bytes` holds ([`TraceTable::run`]), in their order. `Err` is bytes that hold no run of traces.
    pub fn read(bytes: &[u8]) -> Result<Vec<TracedEntry>, String> {
        let TraceTable {
            names,
            keys,
            declarations,
        } = curios_archive::from_bytes::<TraceTable>(bytes)?;

        declarations
            .into_iter()
            .map(|tabled| {
                tabled.entry(
                    |place| placed(&names, place, "name"),
                    |place| placed(&keys, place, "witness key"),
                )
            })
            .collect()
    }

    /// The entry the run `bytes` holds as its member `member`, the run checked once and nothing of it restored but the member and the names and keys it holds: what a compile reads of a record a cabinet found among those of a run.
    pub fn member(bytes: &[u8], member: u32) -> Result<TracedEntry, String> {
        let table = curios_archive::access::<ArchivedTraceTable>(bytes)?;
        let tabled = usize::try_from(member)
            .ok()
            .and_then(|member| table.declarations.get(member))
            .ok_or_else(|| format!("a run of traces holds no member {member}"))?;
        let tabled = curios_archive::deserialize::<TabledTrace>(tabled)?;
        let read = |place: u32, of: &str| {
            usize::try_from(place)
                .ok()
                .ok_or_else(|| format!("a stored trace holds a {of} its table does not"))
        };

        tabled.entry(
            |place| {
                let at = read(place, "name")?;
                let name = table
                    .names
                    .get(at)
                    .ok_or("a stored trace holds a name its table does not")?;

                curios_archive::deserialize::<Global>(name)
            },
            |place| {
                let at = read(place, "witness key")?;
                let key = table
                    .keys
                    .get(at)
                    .ok_or("a stored trace holds a witness key its table does not")?;

                curios_archive::deserialize::<WitnessKey>(key)
            },
        )
    }

    /// The table holding `entries`, every name and witness key once, at the place it was first asked for.
    fn of<'t>(entries: impl IntoIterator<Item = Entry<'t>>) -> TraceTable {
        let mut names = Placing::new();
        let mut keys = Placing::new();
        // A type each place settled at is stored as the canonical node of its spelling, so a run is the same bytes whichever compile shared its terms how.
        let sharing = Sharing::new();
        let declarations = entries
            .into_iter()
            .map(|(name, trace, concluded, made)| {
                let mut asked = Trace::default();
                for (question, answered) in trace.asked() {
                    let Ok(question) = question.spelled(
                        |name| Ok::<_, Infallible>(names.place(name)),
                        |key| Ok(keys.place(key)),
                    );
                    let Ok(answered) =
                        answered.spelled(|name| Ok::<_, Infallible>(names.place(name)));
                    asked.record(question, answered);
                }
                let made = made.map(|made| TabledMade {
                    input: *made.input.as_bytes(),
                    reads: made.reads.clone(),
                    output: *made.output.as_bytes(),
                });

                TabledTrace {
                    name: names.place(*name),
                    asked,
                    classified: concluded
                        .classified
                        .iter()
                        .map(|(name, classified)| (names.place(*name), classified.clone()))
                        .collect(),
                    lints: concluded.lints.clone(),
                    settled: concluded
                        .settled
                        .iter()
                        .map(|settled| SettledPlace {
                            type_: sharing.share(&settled.type_),
                            ..settled.clone()
                        })
                        .collect(),
                    binders: concluded
                        .binders
                        .iter()
                        .map(|(binder, type_)| (*binder, sharing.share(type_)))
                        .collect(),
                    resolved: concluded
                        .resolved
                        .iter()
                        .map(|(at, resolved)| match resolved {
                            Resolved::Declaration(declaration) => TabledResolved {
                                at: *at,
                                name: names.place(*declaration),
                                field: None,
                            },
                            Resolved::Field { structure, label } => TabledResolved {
                                at: *at,
                                name: names.place(*structure),
                                field: Some(label.clone()),
                            },
                        })
                        .collect(),
                    exposed: concluded.exposed.clone(),
                    graded: concluded.graded.clone(),
                    made,
                }
            })
            .collect();

        TraceTable {
            names: names.entries,
            keys: keys.entries,
            declarations,
        }
    }
}

/// A unit's traces restored out of what it stores of them: the rest, archived with the unit, and each declaration's trace, a member of a run ([`TraceRecord::stored`]).
impl Records for Traces {
    fn restored(table: &[u8], entries: &[Blob]) -> Result<Self, String> {
        let mut traces = curios_archive::from_bytes::<Traces>(table)?;
        for (name, record) in TraceRecord::stored(entries)? {
            traces.share(name, record);
        }

        Ok(traces)
    }
}
