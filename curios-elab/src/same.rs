//! Which parts of a declaration elaborated again are the parts its baseline holds, as a unit stores them.
//!
//! A declaration kept over a baseline asked parts of the declarations around it, and stands where each is as it was. Of a declaration that was itself kept, every part is. Of one elaborated again, a part is where it came out equal — which is what lets an edit stop at the declarations that read what it changed: a body respelled to the same signature moves no declaration that read the signature alone, and a proof proved another way moves none that asked what it unfolds to, which is nothing whatever its body ([`curios_core::Definition::proof`]).
//!
//! **Equal as stored, so by spelling.** A binder's name moves no judgment, and a term's equality reads none; it is in what a unit stores all the same, the declaration's own and a dependent's that was handed its signature. So a part is compared under its binders' names ([`Term::equal_as_spelled`]), and a parameter renamed is a signature changed. A position is in no comparison: a declaration moved, or respaced, has moved no part.
//!
//! **A group is compared whole.** Its members share one knot, each one's type and body scoped over all of them, so a member of a group that moved anywhere has moved.

#[cfg(test)]
mod tests;

use {
    crate::{Classified, Parts, Question},
    curios_common::{Qualifier, digest},
    curios_core::{
        Bound, ConceptDecl, Definition, DefinitionKind, Definitions, Foreign, Global, InductDecl,
        Item, Made, MadeKind, Nominal, Place, Places, RecItem, Sharing, StructDecl, Telescope,
        Term, UniverseContext,
    },
};

/// One side of a comparison ([`Same::of`]): the item, what its elaboration concluded of the definition compared, and the module the definition is declared in, which no item states (`curios_surface::Mints::island`).
#[derive(Clone, Copy)]
pub struct Compared<'a> {
    pub item: &'a Item,
    pub classified: &'a Classified,
    pub island: Qualifier,
}

/// Which parts of one name elaborated again came out as the baseline holds them: what a kept declaration's question about the name is answered by.
#[derive(Clone, Copy, Default)]
pub struct Same {
    signature: bool,
    body: bool,
    kind: bool,
    totality: bool,
    variances: bool,
    applications: bool,
    sort: bool,
    induct: bool,
    struct_: bool,
    concept: bool,
}

impl Same {
    /// The parts of the definition `name` of `made` that are those of `held`, the baseline's item under the same name, each beside what its elaboration concluded of the definition ([`Classified`]) and where the definition is declared. The registry entries the name keys are the caller's to compare ([`Same::keying`]).
    pub fn of(made: Compared<'_>, held: Compared<'_>, name: &Global) -> Self {
        // What is compared beside the items: each part an item does not hold, and of what the name is, where it stands.
        let classified = Self {
            kind: made.island == held.island,
            // A verdict that waits on a goal is no reason to elaborate its readers again: one kept beside it holds the baseline's own verdict, and what either breaks is told once the goal is filled (`awaiting_goals`).
            totality: made.classified.totality.is_none()
                || made.classified.totality == held.classified.totality,
            // A field's vector, and the field of a binder the value is, are read as a question about the definition's vectors, so all three are this one part.
            variances: made.classified.vectors == held.classified.vectors,
            applications: made.classified.applications == held.classified.applications,
            ..Self::default()
        };
        match (made.item, held.item) {
            (Item::Let(made), Item::Let(held)) => Self::of_definition(made, held, classified),
            (Item::Rec(made), Item::Rec(held)) => Self::of_member(made, held, name, classified),
            (Item::Foreign(made), Item::Foreign(held)) => Self::of_foreign(made, held, classified),
            (Item::Nominal(_), Item::Nominal(_)) => {
                Self::of_former(made.item, held.item, name, classified)
            }
            _ => Self::default(),
        }
    }

    fn of_definition(made: &Definition, held: &Definition, classified: Self) -> Self {
        let kind = classified.kind && made.name == held.name && made.kind == held.kind;
        let signature = kind
            && made.universe_context == held.universe_context
            && spelled_alike(&made.type_, &held.type_);
        let totality = classified.totality;

        Self {
            signature,
            // What a name unfolds to is read with what it is and whether it is total. A proof unfolds to nothing, so it moves with the mark and never with the body.
            body: signature
                && totality
                && made.proof == held.proof
                && (made.proof || spelled_alike(&made.body, &held.body)),
            kind,
            totality,
            variances: classified.variances,
            applications: classified.applications,
            // Read through the mark, as the body part is: a proof publishes neither, so neither part may be compared off the field alone (`curios_core::Definition::published`).
            sort: match (made.published().1, held.published().1) {
                (Some(made), Some(held)) => spelled_alike(made, held),
                (made, held) => made.is_none() && held.is_none(),
            },
            ..Self::default()
        }
    }

    /// [`Same::of_definition`] for a `foreign`, which unfolds to nothing on either side, so its body part moves with what it is and with its type.
    fn of_foreign(made: &Foreign, held: &Foreign, classified: Self) -> Self {
        let kind = classified.kind && made.name == held.name;
        let signature = kind
            && made.universe_context == held.universe_context
            && spelled_alike(&made.type_(), &held.type_());
        let totality = classified.totality;

        Self {
            signature,
            body: signature && totality,
            kind,
            totality,
            variances: classified.variances,
            applications: classified.applications,
            sort: true,
            ..Self::default()
        }
    }

    fn of_member(made: &RecItem, held: &RecItem, name: &Global, classified: Self) -> Self {
        let placed = |rec: &RecItem| rec.exports().iter().position(|member| member.name == *name);
        let (Some(place), Some(stood)) = (placed(made), placed(held)) else {
            return Self::default();
        };
        let (mine, theirs) = (&made.exports()[place], &held.exports()[stood]);
        let kind = classified.kind && mine.kind == theirs.kind;
        // A member is read by its place in the group, so a name that took another's reads another's terms.
        let group = kind && place == stood && groups_alike(made, held);
        let totality = classified.totality;

        Self {
            signature: group,
            body: group && totality && mine.proof == theirs.proof,
            kind,
            totality,
            variances: classified.variances,
            applications: classified.applications,
            // A group's member files no sort.
            sort: true,
            ..Self::default()
        }
    }

    /// [`Same::of_definition`] for the former `name` among those of `made`, a nominal declaration, and `held`'s, each as its entry makes it.
    fn of_former(made: &Item, held: &Item, name: &Global, classified: Self) -> Self {
        let (Some(mine), Some(theirs)) = (made.made(name), held.made(name)) else {
            return Self::default();
        };
        let kind = classified.kind && mine.made == theirs.made;
        let signature = kind
            && mine.universe_context == theirs.universe_context
            && spelled_alike(&mine.type_, &theirs.type_);
        let totality = classified.totality;

        Self {
            signature,
            body: signature && totality && spelled_alike(&mine.body, &theirs.body),
            kind,
            totality,
            variances: classified.variances,
            applications: classified.applications,
            sort: match (&mine.value_sort, &theirs.value_sort) {
                (Some(mine), Some(theirs)) => spelled_alike(mine, theirs),
                (mine, theirs) => mine.is_none() && theirs.is_none(),
            },
            ..Self::default()
        }
    }

    /// Every part alike where `alike` holds, and every part moved where it does not: a name whose every part is read off one entry, as a constructor's are off its family's.
    pub fn alike(alike: bool) -> Self {
        Self {
            signature: alike,
            body: alike,
            kind: alike,
            totality: alike,
            variances: alike,
            applications: alike,
            sort: alike,
            induct: alike,
            struct_: alike,
            concept: alike,
        }
    }

    /// These parts, with whether each registry entry the name keys is the baseline's.
    pub fn keying(self, induct: bool, struct_: bool, concept: bool) -> Self {
        Self {
            induct,
            struct_,
            concept,
            ..self
        }
    }

    /// The parts that did not come out as the baseline holds them: what a reader of one of them must ask again.
    pub fn moved(&self) -> Parts {
        [
            (self.signature, Parts::SIGNATURE),
            (self.body, Parts::BODY),
            (self.kind, Parts::KIND),
            (self.totality, Parts::TOTALITY),
            (self.variances, Parts::VARIANCES),
            (self.applications, Parts::APPLICATIONS),
            (self.sort, Parts::SORT),
            (self.induct, Parts::INDUCT),
            (self.struct_, Parts::STRUCT),
            (self.concept, Parts::CONCEPT),
        ]
        .into_iter()
        .filter(|(stood, _)| !stood)
        .fold(Parts::default(), |moved, (_, part)| moved.with(part))
    }

    /// Whether the part `question` asks is as the baseline holds it.
    pub fn answers(&self, question: &Question) -> bool {
        match question {
            Question::Signature(_) => self.signature,
            Question::Body(_) => self.body,
            Question::Kind(_) => self.kind,
            Question::Totality(_) => self.totality,
            Question::Variances(_) => self.variances,
            Question::Applications(_) => self.applications,
            Question::Sort(_) => self.sort,
            Question::Induct(_) => self.induct,
            Question::Struct(_) => self.struct_,
            Question::Concept(_) => self.concept,
            Question::Witness(..) | Question::WitnessDeclared(..) | Question::Lemmas => false,
        }
    }
}

/// The digest of the part of a declaration `question` asks, where `definitions` holds the declaration at the place `places` keeps for it, `classified` answers what elaboration concluded of the definition it names and `island` the module it is declared in: what a unit records of a part it read of another unit, and what the part is asked again by, once the unit it was read from is no longer the one in scope. `Ok(None)` where the name declares no such part, which is an answer as any other is; `Err` where the part will not archive.
///
/// **Two parts digest alike exactly where [`Same`] calls them one.** A part is consed alone ([`Sharing`]), which leaves one node for each structure under its binders' names and no position on any, then archived and digested, so what `spelled_alike` compares is what the bytes spell; a universe scheme is its inequalities alone ([`UniverseContext`]), so its bytes are what its equality reads. Each part holds what [`Same`] reads of it and nothing else: a signature its kind, a body its signature, and a group's member the group whole, its members' names among it, and which of them it is: whoever reads one member is handed them all.
pub fn part_digest<'c>(
    definitions: &Definitions,
    places: &Places,
    classified: impl FnOnce(&Global) -> Option<&'c Classified>,
    island: impl FnOnce(&Global) -> Qualifier,
    question: &Question,
) -> Result<Option<String>, String> {
    let Some((name, place)) = question
        .subject()
        .and_then(|name| Some((name, places.place(name)?)))
    else {
        return Ok(None);
    };
    let classified =
        classified(name).expect("a unit's records conclude of each name its module declares");

    item_part_digest(
        &definitions.items[place.item()],
        place,
        classified,
        island(name),
        question,
    )
}

/// The declaration a question asks of, as a digest reads it: its name and what it is, as written, as made, or neither for a `foreign`, whether it is a proof, and its parts.
struct Asked<'a> {
    name: Global,
    written: Option<&'a DefinitionKind>,
    made: Option<MadeKind>,
    proof: bool,
    parts: Holding<'a>,
}

/// The parts a digest reads of a declaration: held whole, a definition's or a made name's, or through the group a member is read through.
#[derive(Clone, Copy)]
enum Holding<'a> {
    Whole(Plain<'a>),
    /// The group, and which of its members the declaration is.
    Group(&'a RecItem, u32),
}

/// What a digest reads of a declaration held whole: its type, its value where it has one, its scheme, and the sort its value inhabits, where it states one. A definition's, a made name's, or a `foreign`'s.
#[derive(Clone, Copy)]
struct Plain<'a> {
    type_: &'a Term,
    body: Option<&'a Term>,
    universe_context: &'a UniverseContext,
    sort: Option<&'a Term>,
}

impl<'a> Plain<'a> {
    fn of(definition: &'a Definition) -> Self {
        Self {
            type_: &definition.type_,
            body: Some(&definition.body),
            universe_context: &definition.universe_context,
            sort: definition.published().1,
        }
    }

    fn made(made: &'a Made) -> Self {
        Self {
            type_: &made.type_,
            body: Some(&made.body),
            universe_context: &made.universe_context,
            sort: made.value_sort.as_ref(),
        }
    }
}

/// [`part_digest`] of the part `question` asks of the declaration `item` holds at `place`, beside what its elaboration concluded of the definition `classified` and the module it is declared in, `island`: what a walk asks of an item it holds in hand, before any module places it.
pub fn item_part_digest(
    item: &Item,
    place: Place,
    classified: &Classified,
    island: Qualifier,
    question: &Question,
) -> Result<Option<String>, String> {
    let sharing = Sharing::new();
    let totality = classified.totality;
    let (made, stated);
    // A definition of its own, a group's member with the group it is read through, or a former or a constructor as its entry makes it, which is no definition and states no kind.
    let asked = match place {
        Place::Let(at) => {
            let definition = item.definition_at(at);

            Asked {
                name: definition.name,
                written: Some(&definition.kind),
                made: None,
                proof: definition.proof,
                parts: Holding::Whole(Plain::of(definition)),
            }
        }
        Place::Member { group, member } => {
            let rec = item.group_at(group);
            let definition = &rec.exports()[member as usize];

            Asked {
                name: definition.name,
                written: Some(&definition.kind),
                made: None,
                proof: definition.proof,
                parts: Holding::Group(rec, member),
            }
        }
        Place::Foreign(at) => {
            let foreign = item.foreign_at(at);
            stated = foreign.type_();

            Asked {
                name: foreign.name,
                written: None,
                made: None,
                proof: false,
                parts: Holding::Whole(Plain {
                    type_: &stated,
                    body: None,
                    universe_context: &foreign.universe_context,
                    sort: None,
                }),
            }
        }
        Place::Made { .. } => {
            made = question
                .subject()
                .and_then(|name| item.made(name))
                .expect("a made name's place is its declaration's item");

            Asked {
                name: made.name,
                written: None,
                made: Some(made.made.clone()),
                proof: false,
                parts: Holding::Whole(Plain::made(&made)),
            }
        }
    };
    let Asked {
        name,
        written: held,
        made: made_as,
        proof,
        parts,
    } = asked;

    // What the name is declared as, and where: a definition what it was written as, and a made name what it is made as. A former's entry is a part of its own.
    let kind = (name, held.cloned(), made_as, island);
    let signature = || match parts {
        Holding::Whole(definition) => {
            let type_ = sharing.share(definition.type_);

            sealed(curios_archive::to_bytes(&(
                kind.clone(),
                definition.universe_context.clone(),
                type_,
            )))
        }
        Holding::Group(rec, member) => {
            let members = rec
                .exports()
                .iter()
                .zip(rec.group().iter())
                .map(|(definition, member)| {
                    (
                        definition.name,
                        member.type_.arity() as u64,
                        sharing.share(member.type_.body()),
                        member.body.arity() as u64,
                        sharing.share(member.body.body()),
                    )
                })
                .collect::<Vec<_>>();

            sealed(curios_archive::to_bytes(&(
                kind.clone(),
                member,
                rec.universe_context().clone(),
                members,
            )))
        }
    };
    let entry = item.nominal(&name);

    match question {
        Question::Kind(_) => sealed(curios_archive::to_bytes(&kind)).map(Some),
        Question::Signature(_) => signature().map(Some),
        Question::Body(_) => {
            // A proof and a `foreign` unfold to nothing, and a group's member to its place in its group, which its signature holds.
            let body = match parts {
                Holding::Whole(definition) if !proof => {
                    definition.body.map(|body| sharing.share(body))
                }
                Holding::Whole(_) | Holding::Group(..) => None,
            };
            let part = (signature()?, totality, proof, body);

            sealed(curios_archive::to_bytes(&part)).map(Some)
        }
        Question::Totality(_) => sealed(curios_archive::to_bytes(&totality)).map(Some),
        Question::Variances(_) => sealed(curios_archive::to_bytes(&classified.vectors)).map(Some),
        Question::Applications(_) => {
            sealed(curios_archive::to_bytes(&classified.applications)).map(Some)
        }
        Question::Sort(_) => {
            // A group's member files none.
            let sort = match parts {
                Holding::Whole(definition) => definition.sort.map(|sort| sharing.share(sort)),
                Holding::Group(..) => None,
            };

            sealed(curios_archive::to_bytes(&sort)).map(Some)
        }
        // An entry is read as it is stored.
        Question::Induct(_) => entry
            .and_then(Nominal::inductive)
            .map(|declaration| sealed(curios_archive::to_bytes(&declaration.shared(&sharing))))
            .transpose(),
        Question::Struct(_) => entry
            .and_then(Nominal::record)
            .map(|record| sealed(curios_archive::to_bytes(&record.shared(&sharing))))
            .transpose(),
        Question::Concept(_) => entry
            .and_then(Nominal::concept)
            .map(|concept| sealed(curios_archive::to_bytes(concept)))
            .transpose(),
        Question::Witness(..) | Question::WitnessDeclared(..) | Question::Lemmas => Ok(None),
    }
}

/// The digest of a part, of the bytes it archived as.
fn sealed(archived: Result<curios_archive::Serialized, String>) -> Result<String, String> {
    archived.map(|bytes| digest(&bytes))
}

/// Whether two finished terms are one as a unit stores them: equal, each binder under the name it was written with.
fn spelled_alike(this: &Term, that: &Term) -> bool {
    this.equal_as_spelled(that)
}

/// Whether two groups are one as a unit stores them: one declared context, the same members' names in one order, and each member's type and body spelled alike.
fn groups_alike(this: &RecItem, that: &RecItem) -> bool {
    let names = |rec: &RecItem| {
        rec.exports()
            .iter()
            .map(|member| member.name)
            .collect::<Vec<_>>()
    };

    this.universe_context() == that.universe_context()
        && names(this) == names(that)
        && this
            .group()
            .iter()
            .zip(that.group().iter())
            .all(|(this, that)| {
                this.type_.arity() == that.type_.arity()
                    && this.body.arity() == that.body.arity()
                    && spelled_alike(this.type_.body(), that.type_.body())
                    && spelled_alike(this.body.body(), that.body.body())
            })
}

/// Whether a name keys one registry entry on both sides, compared by `alike`, or none on either.
pub fn entries_alike<D>(
    this: Option<&D>,
    that: Option<&D>,
    alike: impl FnOnce(&D, &D) -> bool,
) -> bool {
    match (this, that) {
        (None, None) => true,
        (Some(this), Some(that)) => alike(this, that),
        _ => false,
    }
}

pub fn inducts_alike(this: &InductDecl, that: &InductDecl) -> bool {
    this.universe_context() == that.universe_context()
        && this.rep_public() == that.rep_public()
        && this.polarities() == that.polarities()
        && this.variances() == that.variances()
        && this.constructors().len() == that.constructors().len()
        && arities_alike(this.arity(), that.arity())
        && spelled_alike(this.result_sort(), that.result_sort())
        && this.constructors().iter().zip(that.constructors()).all(
            |((this_tag, this_payload), (that_tag, that_payload))| {
                this_tag == that_tag
                    && this_payload.payload().arity() == that_payload.payload().arity()
                    && telescopes_alike(
                        this_payload.payload().body(),
                        that_payload.payload().body(),
                        &mut |these: &Vec<Term>, those: &Vec<Term>| {
                            these.len() == those.len()
                                && these
                                    .iter()
                                    .zip(those)
                                    .all(|(this, that)| spelled_alike(this, that))
                        },
                    )
            },
        )
}

pub fn structs_alike(this: &StructDecl, that: &StructDecl) -> bool {
    this.universe_context == that.universe_context
        && this.rep_public == that.rep_public
        && this.polarities == that.polarities
        && this.variances == that.variances
        && arities_alike(&this.arity, &that.arity)
        && spelled_alike(&this.result_sort, &that.result_sort)
}

pub fn concepts_alike(this: &ConceptDecl, that: &ConceptDecl) -> bool {
    this.supers == that.supers
}

fn fields_alike(this: &Telescope<()>, that: &Telescope<()>) -> bool {
    telescopes_alike(this, that, &mut |_: &(), _: &()| true)
}

fn arities_alike(this: &Telescope<Telescope<()>>, that: &Telescope<Telescope<()>>) -> bool {
    telescopes_alike(
        this,
        that,
        &mut |these: &Telescope<()>, those: &Telescope<()>| fields_alike(these, those),
    )
}

/// Whether two telescopes agree entry by entry — each under the same mark and the same name, its type spelled alike — ending in payloads `done` agrees on. A mark is part of what an entry declares: a parameter's decides how a call writes it, and a field's what a literal leaves out and what a position counts.
fn telescopes_alike<B: Bound>(
    this: &Telescope<B>,
    that: &Telescope<B>,
    done: &mut dyn FnMut(&B, &B) -> bool,
) -> bool {
    let (mut this, mut that) = (this, that);
    loop {
        match (this, that) {
            (
                Telescope::Cons(this_mark, this_type, this_rest, ..),
                Telescope::Cons(that_mark, that_type, that_rest, ..),
            ) => {
                if this_mark != that_mark
                    || this_rest.arity() != that_rest.arity()
                    || !this_rest.spelled_as(that_rest)
                    || !spelled_alike(this_type, that_type)
                {
                    return false;
                }
                this = this_rest.body();
                that = that_rest.body();
            }
            (Telescope::Done(this), Telescope::Done(that)) => return done(this, that),
            _ => return false,
        }
    }
}
