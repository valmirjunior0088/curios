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
    crate::{Answered, Question},
    curios_analysis::Undescended,
    curios_common::{Blob, Digest, Facet, InKeyOrder, Persistent, Records, Sorted, candidate_name},
    curios_core::{
        Applications, Extent, Free, Global, Obtains, Order, ParameterField, Sharing, Subterm, Term,
        Totality, Trace, Traverse, Var, Variance, Visit, WitnessKey, WrittenBinder,
    },
    curios_surface::Lint,
    curios_tracing::profile,
    std::{
        cell::OnceCell,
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
    /// What the declaration was made from: the digest of its lowered items ([`declaration_input`](crate::declaration_input)).
    pub input: Digest,
    /// What each question read, in the trace's order.
    pub reads: Vec<Read>,
    /// What it made, each by its identity: its elaborated items in the order of its lowered ones.
    pub outputs: Vec<Digest>,
}

/// What elaboration concluded of a declaration as it made it, beside its items: what a compile that keeps the declaration — over a baseline, or from a record a cabinet held — reads of it with nothing elaborated. Made where the declaration elaborates and held by its record, so a record shared, stored or taken from a cabinet carries it.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Concluded {
    /// What elaboration concluded of each definition the declaration made, by the definition's name ([`Classified`]), its items holding none: what a declaration reads of the definition besides its terms, in this unit, over it as a baseline, or in a unit compiled after it.
    pub classified: Vec<(Global, Classified)>,
    /// The binder lints of its written sites, decided as it is filed ([`binder_lints`](crate::binder_lints)): each site the lowering found no written name reads, less every binder a proof it wrote read, worded by what each site binds. Placed by the extents of its text, which a record is reused only beside, since a lowered item's digest holds them and a declaration lowered again is elaborated again.
    pub lints: Vec<Lint>,
    /// The type each written place of its text settled at, one a place, with the written binder a local there reads ([`SettledPlace`]): what a question about a place answers a term with, as `recorded` writes it. Placed as `lints` are.
    pub settled: Vec<SettledPlace>,
    /// The type each written binder of its text was opened at, as `recorded` writes it: what a local answers where it is bound.
    pub binders: Vec<(WrittenBinder, Term)>,
    /// What each word of its text elaboration resolved names, where it is written, one a place ([`Resolved`]): a pattern's constructor, a field's label. What a question about a place answers such a word with. Placed as `lints` are.
    pub resolved: Vec<(Extent, Resolved)>,
}

/// `type_` as a declaration's record keeps it ([`Concluded::settled`], [`Concluded::binders`]): its locals numbered in the order they first appear in it, each under its hint. A local's number is how many its declaration had minted before it, so the same type read off two elaborations that minted differently is two terms, where a record kept for what it says is one.
pub fn recorded(type_: &Term) -> Term {
    let mut numbered = HashMap::<Free, Free>::new();
    // A variable in a metavariable's spine is asked of this hook alone, so each is numbered here. Memoized on node identity: the first visit numbers a node's locals, and every later one would answer the same.
    let mut visit = Visit::rewriting_shared(
        move |_, var| {
            let local = var.as_free()?;
            let next = numbered.len() as u64;
            let local = *numbered
                .entry(*local)
                .or_insert_with(|| local.numbered(next));
            Some(Subterm::Var(Var::free(local)))
        },
        Box::new(|_, term: &Term| (!term.has_local_free()).then(|| term.clone())),
    );

    type_.traverse(&mut visit)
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

/// What a written site binds, as far as a lint's wording reads it: decided off the type the site was opened at, reduced at its declaration's close, and absent where that type was left a metavariable, the reduction ran out of its allowance, or it is neither.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
pub enum SiteClass {
    /// `{}`, which `()` names and checks.
    Unit,
    /// An action: a value a `!` would run where the site stands — one whose type reduces to `Io`, to a struct of one field holding an action, or to an application of the monad of the region a `let` stands in.
    Action,
}

/// A declaration's trace as a unit holds it: what it asked and what elaboration concluded of it (`Concluded`), and once a filing completed it, what it was made from and made (`Made`). Shared with every version that keeps it, beside the digest it is stored under.
#[derive(Debug)]
pub struct TraceRecord {
    asked: Trace<Question, Answered>,
    concluded: Concluded,
    /// What a filing completed it with: unset until one did, `None` where nothing completes it.
    made: OnceCell<Option<Made>>,
    /// The digest it is stored under, kept once it is complete: what a record not yet completed is stored under moves where a filing completes it.
    digest: OnceCell<Digest>,
}

impl TraceRecord {
    /// The record of a declaration that asked `asked`, of which elaboration concluded `concluded`, which no filing has completed.
    pub fn new(asked: Trace<Question, Answered>, concluded: Concluded) -> Self {
        Self {
            asked,
            concluded,
            made: OnceCell::new(),
            digest: OnceCell::new(),
        }
    }

    /// The record a cabinet held under `digest`: complete where it was filed with `made`, and otherwise left for a filing to complete.
    pub fn restored(
        asked: Trace<Question, Answered>,
        concluded: Concluded,
        made: Option<Made>,
        digest: Digest,
    ) -> Self {
        let traced = Self::new(asked, concluded);
        if let Some(made) = made {
            let _ = traced.made.set(Some(made));
            let _ = traced.digest.set(digest);
        }

        traced
    }

    /// What elaboration concluded of the declaration. See the field.
    pub fn concluded(&self) -> &Concluded {
        &self.concluded
    }

    /// What the declaration made and read, where a filing completed the record with it.
    pub fn made(&self) -> Option<&Made> {
        self.made.get()?.as_ref()
    }

    /// Whether a filing has completed the record, with what the declaration made or with nothing.
    pub fn completed(&self) -> bool {
        self.made.get().is_some()
    }

    /// Complete the record with `made`, where nothing has: the record of every version that holds it. `None` is a record nothing completes.
    pub fn complete(&self, made: Option<Made>) {
        let _ = self.made.set(made);
    }

    /// The digest a cabinet names this record by, the record of the declaration written as `name` that `facet` made: where it is complete, the candidate's name, which a cabinet finds it among the records filed for its input by ([`candidate_name`]), and otherwise the digest of its run alone.
    pub fn digest(&self, facet: Facet, name: &Global) -> Result<Digest, String> {
        if let Some(digest) = self.digest.get() {
            return Ok(*digest);
        }
        let run = TraceTable::run([(name, &self.asked, &self.concluded, self.made())])?;
        let digest = match self.made() {
            Some(made) => candidate_name(facet, &made.input, &run),
            None => Digest::of(&run),
        };
        if self.completed() {
            let _ = self.digest.set(digest);
        }

        Ok(digest)
    }
}

/// A record reads as what its declaration asked.
impl Deref for TraceRecord {
    type Target = Trace<Question, Answered>;

    fn deref(&self) -> &Self::Target {
        &self.asked
    }
}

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
    /// What the declarations read of declarations the unit does not hold. See [`Foreign`].
    foreign: Rc<Foreign>,
    /// The declarations settled before the unit's lemmas were offered to a proof the elaborator writes: the prover's vocabulary and everything it reads, by the names they are written as.
    ///
    /// **What a recompile keeps the offer by.** Where an edit reaches none of them, the vocabulary reads what it read, so each declaration stands on the side of the offer it was elaborated on, and the walk over the unit asks none of them again to learn it.
    #[archived_with(curios_archive::Shared)]
    before: Rc<BTreeSet<Global>>,
    /// The order the unit's items are stored in, with what each reaches of the unit and its depth: what a unit compiled over this one gives the order again from the items it made by ([`Order::revised`]).
    order: Order,
    /// The name each definition a record concludes of is filed under: the declaration's whose record holds what elaboration concluded of the definition ([`Concluded`]). Never stored, being read off the records where they are filed or restored.
    #[archived_skip]
    concluding: Sorted<Global, Global>,
}

/// What elaboration concluded of one definition as it published it, beside its terms: what a declaration reads of the definition that Core holds nothing of.
///
/// **The elaborator's alone.** The certifier classifies each definition it judges for itself, and reads a unit in scope by its own record of it (`curios_core::Certification`), so nothing here is an input to a judgment of the certifier's: a conclusion wrong here costs a certifier refusal and admits nothing ([`curios-cert`'s README](../../curios-cert/README.md)).
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Classified {
    /// Whether the definition terminates on every input, together with everything it reaches: `Partial` where something partial is in its closure, so a declaration that mentions it inherits the verdict rather than analysing what it reaches again. What the elaborator's gates read: a written type or a proof that reaches a partial definition is refused by name. `Partial` where nothing was concluded, so a definition no one classified fails closed.
    pub totality: Totality,
    /// How the definition applies its parameters, where it applies one every use of which is seen ([`Applications`]): what a recursion through a callback it is handed is graded by.
    pub applications: Applications,
    /// What applying the definition is ([`Obtains`]), where it was published: what a proof that calls it reads the call by. `None` where nothing was concluded, which such a proof reads as obtaining a proposition from every argument.
    pub obtains: Option<Obtains>,
    /// Where the definition's universe parameters reach its value ([`Vectors`]).
    pub vectors: Vectors,
    /// Why it is not total, where it is not and elaboration found why ([`Cause`]): what a refusal reaching it follows, and nothing a judgment reads. Boxed, so the definition that files none, most of them, holds a pointer's width in the stored unit and not the widest cause's.
    pub cause: Option<Box<Cause>>,
}

/// Why a definition is not known to terminate, as elaboration concluded it where the definition was published, placed by the extents of the declaration's own text, which its item holds there and no reader of it does.
///
/// **One step a record.** A definition that reaches another not known to terminate names that one, and the record of each says the next, so a refusal follows records to what diverges ([`Divergence`]). Each names a definition filed not known to terminate before it, so the chain ends, and a step through another unit is read off that unit's own record, as it stands.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub enum Cause {
    /// The first definition not known to terminate it reaches, as it is written, and where.
    Reaches { name: Global, at: Option<Extent> },
    /// What it writes that may not return.
    Diverges(Divergence),
}

/// What a definition or a position writes that may not return: why it is not known to terminate on its own account.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub enum Divergence {
    /// A recursion that does not descend, its item's or one it writes: the circuit its calls go round, or why none is shown.
    Undescended(Undescended),
    /// A call of a host row that does not return, by the `foreign` declaration that states the row, and where it is made.
    Host {
        declared: Global,
        at: Option<Extent>,
    },
}

/// Where a definition's universe parameters reach its value, as elaboration read it off the definition's final terms: what the elaborator's level alignment compares two instances of the definition by. A vector says something only where it holds an irrelevant level, so one that holds none is filed as none.
///
/// The level alignment is its one reader. The certifier compares two instances of a definition by their spines and levels and unfolds where that decides nothing, so it reads none of this: a vector claiming an irrelevance the body denies costs a certifier refusal and admits nothing.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Vectors {
    /// Which of the definition's universe parameters its value holds, one entry per parameter of its universe context: two instances apart in an irrelevant one alone are one term, unfolding either giving the same value. Read off its body as [`curios_core::InductDecl::variances`] is read off a family's telescopes; a position it does not reach is invariant. A recursive group's member's is read off its value, its group's projection, by the least fixpoint of the group's unfolding, the positions at which the certifier compares two projections of the group.
    pub variances: Vec<Variance>,
    /// Which universe parameters each field of its value holds, where that value, beneath the definition's own binders, is a struct or tuple literal: one vector per field in slot order, read off the field's value beneath its own binders as `variances` is read off a body that answers no type. A projection of the definition applied in full is the field's value, so its levels are compared where this field's vector says, not wherever the literal mentions them: a witness is polymorphic in a level its concept's sort-valued member stands at, and a method projected from it holds none of it.
    pub field_variances: Vec<Vec<Variance>>,
    /// Where its value, beneath its own binders, is a field of one of them: which binder and which slot. Applied in full, the definition is that field of the argument the binder takes, so its levels are compared where that field's are, as a projection's are by `field_variances`, and not wherever the argument's own value mentions them: an accessor such as `/std/Str/to_bytes`, whose value is its argument's field, holds of the argument what the projection holds.
    pub parameter_field: Option<ParameterField>,
}

/// What a unit's elaboration concluded of each definition it publishes ([`Classified`]), by the definition's name: all that a unit compiled after it reads of its elaboration.
///
/// **Apart from the records that conclude it.** A declaration's record is a recompile's of its own unit, a blob for each, restored where that compile first asks; what a later unit reads is gathered here where the unit is made ([`Traces::classifications`]) and stored with what the unit is for its successors, so a compile after the unit restores no record of it.
#[derive(Debug, Clone, Default)]
#[curios_archive::archived]
pub struct Classifications {
    #[archived_with(InKeyOrder)]
    concluded: Sorted<Global, Classified>,
}

impl Classifications {
    /// What elaboration concluded of the definition `name` as it published it, where a record of the unit concludes of it.
    pub fn classified(&self, name: &Global) -> Option<&Classified> {
        self.concluded.get(name)
    }
}

/// What a unit's declarations read of declarations the unit does not hold, another unit's or no one's: each part asked of one, with the digest it had (`part_digest`), none where the name declared no such part.
///
/// **What a read of another unit stands on.** A trace's question holds no answer for a part, the declaration being the one to hold it; of a declaration in the unit that is the baseline's own, and of one in another unit it is this digest. A unit compiled over a baseline asks nothing of a unit that is the one the baseline was compiled after, and of any other asks each part again by what it digests to now.
///
/// **One table for a unit**, every declaration of one compile having read one scope: a part is digested once however many declarations asked it, and the table is read back in the order of its questions, so one made by reading every trace and one kept by the changes of a recompile's are one table.
#[derive(Debug, Clone, Default)]
#[curios_archive::archived]
pub struct Foreign {
    #[archived_with(InKeyOrder)]
    read: Sorted<Question, Option<String>>,
}

impl Foreign {
    /// The digest recorded of the part `question` asks: `None` where nothing asked it, `Some(None)` where the name declared no such part.
    pub fn digest(&self, question: &Question) -> Option<&Option<String>> {
        self.read.get(question)
    }

    /// Record `digest` as what the part `question` asks had, in place of what was recorded of it.
    pub fn record(&mut self, question: Question, digest: Option<String>) {
        self.read.insert(question, digest);
    }

    /// Take out what was recorded of the part `question` asks: no declaration reads it now.
    pub fn forget(&mut self, question: &Question) {
        self.read.remove(question);
    }

    /// This table as a walk revises it that made again or dropped some of the declarations it was read off, the table of every other standing: each part of `read` — one a declaration made again reads now — recorded, digested again where nothing was recorded of it or `moved` says the unit declaring it moved, and taken out where it will not digest; each part of `dropped` — one a declaration made again or dropped read before — taken out where `read_now` says no declaration reads it now; and each part of `declared` — one of a name the unit declares now — taken out.
    pub fn revised(
        &self,
        read: impl IntoIterator<Item = Question>,
        dropped: impl IntoIterator<Item = Question>,
        declared: impl IntoIterator<Item = Question>,
        moved: impl Fn(&Question) -> bool,
        digest: impl Fn(&Question) -> Result<Option<String>, String>,
        read_now: impl Fn(&Question) -> bool,
    ) -> Foreign {
        let mut revised = self.clone();
        for part in read {
            if revised.digest(&part).is_some() && !moved(&part) {
                continue;
            }
            match digest(&part) {
                Ok(digest) => revised.record(part, digest),
                Err(_) => revised.forget(&part),
            }
        }
        for part in dropped {
            if !read_now(&part) {
                revised.forget(&part);
            }
        }
        for part in declared {
            revised.forget(&part);
        }

        revised
    }

    /// The name each part recorded here was asked of.
    pub fn subjects(&self) -> impl Iterator<Item = &Global> {
        self.read.iter().filter_map(|(asked, _)| asked.subject())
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
        self.held(name).map(|held| &***held)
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
    pub fn foreign(&self) -> &Rc<Foreign> {
        &self.foreign
    }

    /// Hold `foreign` as what the declarations read of declarations the unit does not hold.
    pub fn read(&mut self, foreign: Rc<Foreign>) {
        self.foreign = foreign;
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
        self.declarations.iter().map(|(_, trace)| &***trace)
    }

    /// What the unit's records conclude of each definition, gathered by name: what the unit hands a unit compiled after it ([`Classifications`]).
    pub fn classifications(&self) -> Classifications {
        let mut concluded = Sorted::new();
        for (definition, _) in self.concluding.iter() {
            if let Some(classified) = self.classified(definition) {
                concluded.insert(*definition, classified.clone());
            }
        }

        Classifications { concluded }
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
    pub const OBTAINS: Parts = Parts(1 << 10);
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
            Question::Obtains(_) => Parts::OBTAINS,
            Question::Sort(_) => Parts::SORT,
            Question::Induct(_) => Parts::INDUCT,
            Question::Struct(_) => Parts::STRUCT,
            Question::Concept(_) => Parts::CONCEPT,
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
            (Parts::OBTAINS, Question::Obtains(name)),
            (Parts::SORT, Question::Sort(name)),
            (Parts::INDUCT, Question::Induct(name)),
            (Parts::STRUCT, Question::Struct(name)),
            (Parts::CONCEPT, Question::Concept(name)),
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
    parts: Persistent<Global, Vec<(Global, Parts)>>,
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
        // Gathered whole first, so each name's list is built once and not copied at every reader a persistent insert would add.
        let mut parts = BTreeMap::<Global, Vec<(Global, Parts)>>::new();
        let mut keys = BTreeMap::<(Global, WitnessKey), Keyed>::new();
        let mut readers = Readers::default();
        for (reader, trace) in traces.declarations.iter() {
            let edges = Edges::of(trace);
            for (name, read) in edges.parts {
                parts.entry(name).or_default().push((*reader, read));
            }
            for (key, answered) in edges.keys {
                keys.entry(key).or_default().asked(*reader, answered);
            }
            if let Some(offered) = edges.lemmas {
                readers.lemmas.insert(*reader, offered);
            }
        }
        for (name, asked) in parts {
            readers.parts.insert(name, asked);
        }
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
        if let Some(earlier) = earlier {
            let edges = Edges::of(earlier);
            for (name, _) in edges.parts {
                Self::drop_from(&mut self.parts, name, |(held, _)| *held == reader);
            }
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
        if let Some(trace) = trace {
            let edges = Edges::of(trace);
            for (name, read) in edges.parts {
                let mut asked = self.parts.get(&name).cloned().unwrap_or_default();
                asked.push((reader, read));
                self.parts.insert(name, asked);
            }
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

    /// `map` with every entry `drop` holds of under `key` taken out, and the key with them where none is left.
    fn drop_from<K: Hash + Eq + Clone, T: Clone>(
        map: &mut Persistent<K, Vec<T>>,
        key: K,
        drop: impl Fn(&T) -> bool,
    ) {
        let Some(held) = map.get(&key) else {
            return;
        };
        let kept = held
            .iter()
            .filter(|entry| !drop(entry))
            .cloned()
            .collect::<Vec<_>>();
        match kept.is_empty() {
            true => {
                map.remove(&key);
            }
            false => map.insert(key, kept),
        }
    }

    /// The declarations that asked about `name`, each with the parts it asked.
    pub fn of_name(&self, name: &Global) -> &[(Global, Parts)] {
        self.parts.get(name).map_or(&[], Vec::as_slice)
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
        self.parts.iter().map(|(name, _)| name)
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
    made: Option<TabledMade>,
}

/// What a filing completed a record with ([`Made`]), as a [`TraceTable`] holds it: the names of its binders holding places.
#[curios_archive::archived]
struct TabledMade {
    input: [u8; 32],
    reads: Vec<Read>,
    outputs: Vec<[u8; 32]>,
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
                    outputs: made.outputs.into_iter().map(Digest::from_bytes).collect(),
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
                    outputs: made
                        .outputs
                        .iter()
                        .map(|output| *output.as_bytes())
                        .collect(),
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

/// A unit's traces restored out of what it stores of them: the rest, archived with the unit, and each declaration's trace a member of a run ([`TraceTable`]), restored beside the digest it was found by. A run several traces lie in is read once.
impl Records for Traces {
    fn restored(table: &[u8], entries: &[Blob]) -> Result<Self, String> {
        let mut traces = curios_archive::from_bytes::<Traces>(table)?;
        let mut runs = HashMap::<(usize, usize), Vec<Option<TracedEntry>>>::new();
        for blob in entries {
            let member = blob
                .member
                .ok_or("a trace is stored as a member of a run")?;
            let bytes = blob.bytes.as_slice();
            let run = match runs.entry((bytes.as_ptr() as usize, bytes.len())) {
                std::collections::hash_map::Entry::Occupied(read) => read.into_mut(),
                std::collections::hash_map::Entry::Vacant(unread) => {
                    unread.insert(TraceTable::read(bytes)?.into_iter().map(Some).collect())
                }
            };
            let (name, trace, concluded, made) = usize::try_from(member.index)
                .ok()
                .and_then(|index| run.get_mut(index))
                .and_then(Option::take)
                .ok_or_else(|| format!("a run of traces holds no member {}", member.index))?;
            traces.share(
                name,
                Rc::new(TraceRecord::restored(trace, concluded, made, blob.digest)),
            );
        }

        Ok(traces)
    }
}
