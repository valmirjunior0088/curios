//! Running the independent certifier over a whole module.
//!
//! This is the seam where the second opinion is actually asked for. Everything upstream — elaboration, unification, zonking, witness resolution — has already decided the module is well-typed; [`certify_declarations`] decides again from the terms alone, and it lives in this crate so that deciding is something `cargo tree -p curios-cert --edges normal` can account for.
//!
//! # Reading a disagreement
//!
//! A refusal here is *not* automatically an elaborator bug, and treating it as one would be the wrong reflex. The certifier is deliberately incomplete in one place — conversion compares a stuck elimination's scrutinee, goal and arms, and a projection's or an instance's head, at `Type` rather than at their real types, forfeiting type-directed eta and goal-level irrelevance there — and that refuses valid programs. So a disagreement is a question, and the two answers are "the certifier needs strengthening here" and "the elaborator admitted something it should not have". Both are worth knowing, which is why this runs at all.
//!
//! What a disagreement is *never* is noise to be suppressed. If a rule here has to be weakened to make a real module pass, that weakening is a decision about the trusted base and belongs in a decision file of its own under `documentation/design/soundness/`, beside `an-independent-certifier-re-checks-what-the-elaborator-accepts.md`.
//!
//! # On the compile path
//!
//! Every compilation calls this. `curios-pipeline` certifies each unit it compiles — [`certify_declarations`] for a unit, over its baseline where it is compiled over one, [`certify_program`] for the entry — with the units in scope as its [`Globals`], and fails the build on a refusal, judging the unit's own items while the scope's are taken on the word of the walk that certified each of them: a unit is certified by construction, and the prelude's word is `curios-prelude`'s build script, which, where it makes the prelude's images, runs the same walk over each root, against the roots before it, and fails the build on any refusal; a build whose checkout keeps the images of its state takes those (`documentation/design/soundness/cached-verdicts.md`). An archive that exists is one whose every item the certifier accepted.
//!
//! What is *not* re-judged is the environment, and nothing of it is handed in again: an item declaring a name it holds is refused as [`Error::Redeclared`](crate::Error::Redeclared) and judged no further ([`Standing`]). So every declaration of a module the walk accepts is one it judged, or one whose verdict it adopts from a baseline. Nothing reads a length, and nothing requires the environment's units to sit anywhere in particular — which is the difference between an environment and a prefix.

#[cfg(test)]
mod adoption_tests;
#[cfg(test)]
mod alongside_tests;
#[cfg(test)]
mod assignment_tests;
#[cfg(test)]
mod budget_tests;
#[cfg(test)]
mod callback_tests;
#[cfg(test)]
mod case_tests;
#[cfg(test)]
mod closed_computation_tests;
#[cfg(any(test, feature = "test-support"))]
mod concluded;
#[cfg(test)]
mod conversion_tests;
#[cfg(test)]
mod elimination_tests;
#[cfg(test)]
mod entry_tests;
#[cfg(test)]
mod equation_tests;
#[cfg(test)]
mod foreign_tests;
#[cfg(test)]
mod identity_tests;
#[cfg(test)]
mod implied_tests;
#[cfg(test)]
mod independence_tests;
#[cfg(test)]
mod inhabitant_tests;
#[cfg(test)]
mod intrinsic_tests;
#[cfg(test)]
mod kept_call_tests;
#[cfg(test)]
mod loop_tests;
#[cfg(test)]
mod nominal_tests;
#[cfg(test)]
mod occurrence_tests;
#[cfg(test)]
mod paradox_tests;
#[cfg(test)]
mod plicity_tests;
#[cfg(test)]
mod positivity_tests;
#[cfg(test)]
mod projection_tests;
#[cfg(test)]
mod proposition_tests;
#[cfg(test)]
mod reads_tests;
#[cfg(test)]
mod recursion_tests;
#[cfg(test)]
mod registry_tests;
#[cfg(test)]
mod scope_tests;
#[cfg(test)]
mod shape_tests;
#[cfg(test)]
mod sort_tests;
#[cfg(test)]
mod standing_tests;
#[cfg(test)]
pub mod test_support;
#[cfg(test)]
mod totality_tests;
#[cfg(test)]
mod unfinished_tests;
#[cfg(test)]
mod universes_tests;
#[cfg(test)]
mod unjudged_tests;
#[cfg(test)]
mod variance_tests;

use {
    super::{
        Adopting, Certifier, Closed, Environment, Filed, Globals, Judged, Lender, Making, Noted,
        Refusal, Refused, Standing, Unvisited, complete, lent_digest, read_digest,
    },
    curios_common::{Blob, Digest, grown, part_bytes},
    curios_core::{
        Abroad, Certification, Certified, Concluded, Declarations, Entrypoint, Global, Hearing,
        HeldReads, Item, ItemRun, Places, Program, ReadRecord, Reads, Sharing, Visited,
    },
    curios_tracing::profile,
    std::{
        cell::RefCell,
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        rc::Rc,
    },
};

/// What one whole-module walk answered: the module it accepted, with the record of what it concluded, or every refusal it reached and nothing else.
#[derive(Debug)]
pub enum Rechecked<T> {
    /// The walk refused nothing of the module.
    Accepted(Box<Accepted<T>>),
    /// Every refusal the walk reached, never none. A refused walk leaves no record: a unit carrying a refusal is never filed, so nothing could read one.
    Refused(Vec<Refusal>),
}

impl<T> Rechecked<T> {
    /// Every refusal the walk reached: none where it accepted the module.
    pub fn refusals(&self) -> &[Refusal] {
        match self {
            Rechecked::Accepted(_) => &[],
            Rechecked::Refused(verdicts) => verdicts,
        }
    }

    /// [`Rechecked::refusals`], kept.
    pub fn into_refusals(self) -> Vec<Refusal> {
        match self {
            Rechecked::Accepted(_) => Vec::new(),
            Rechecked::Refused(verdicts) => verdicts,
        }
    }

    /// The module the walk accepted, where it refused nothing of it.
    pub fn accepted(&self) -> Option<&Accepted<T>> {
        match self {
            Rechecked::Accepted(accepted) => Some(accepted),
            Rechecked::Refused(_) => None,
        }
    }
}

/// A module the walk accepted, as the walk stated it, with the record of what the walk concluded about it: made by the walk alone, so what reads it — erasure, and a unit made of it — reads only what the certifier refused nothing of, which holds no metavariable, no node only elaboration builds, no unsolved level and no bound variable a scope does not bind, carries every mark the walk stated, and stands beside the record that walk filed of it and no other. The clone is cheap: items share their terms by `Rc`, and the record's tables are persistent.
#[derive(Debug, Clone)]
pub struct Accepted<T> {
    /// The module handed in, with what the walk stated of each item it judged in place of what the module said (`certifier::stating`): which binders and payloads bind a proof, which names are proofs, and the sort a type-valued definition's value inhabits. An item it did not judge is stored as one an earlier walk stated, so it says the same as it arrived, and every other part of every item is the module's. What a unit stores and erases, so the walk over a later unit reads this one by what this walk stated. For a program, the term it closes with as well, as the walk stated its binders where it checked it.
    module: T,
    /// Each judged definition's totality, closed over what it rests on ([`curios_core::Definition::closed_over`]), and each accepted registry entry's polarity and variance vectors — what a later walk reads once the unit is in its scope.
    certification: Certification,
    /// Whether judging the term a program closes with withdrew a refused arm: what [`Certification::withdrew`] files of a definition, and the closing term is none. A unit closes with no term, so no arm of one was withdrawn.
    closing_withdrew: bool,
}

impl<T> Accepted<T> {
    /// What the walk concluded about the module's definitions. See the field.
    pub fn certification(&self) -> &Certification {
        &self.certification
    }
}

impl Accepted<Declarations> {
    pub fn as_declarations(&self) -> &Declarations {
        &self.module
    }

    /// The module and its record as a unit's walk files them, the module holding each name where `places` says.
    pub fn filed<'a>(&'a self, places: &'a Places) -> Filed<'a> {
        Filed {
            declarations: &self.module,
            places,
            certification: &self.certification,
        }
    }

    /// The module and the record, as a unit holds them apart.
    pub fn into_parts(self) -> (Declarations, Certification) {
        (self.module, self.certification)
    }

    /// The same module, its nodes consed through `sharing` with whatever else the table holds: one module to every judgment, so the record stays its own.
    pub fn shared(self, sharing: &Sharing) -> Self {
        Self {
            module: self.module.shared(sharing),
            ..self
        }
    }
}

impl Accepted<Program> {
    pub fn as_program(&self) -> &Program {
        &self.module
    }

    /// The program's declarations and their record, as [`Accepted::filed`] hands a unit's.
    pub fn filed<'a>(&'a self, places: &'a Places) -> Filed<'a> {
        Filed {
            declarations: &self.module.declarations,
            places,
            certification: &self.certification,
        }
    }

    /// The term the program closes with, as the walk judged it.
    pub fn closed(&self) -> Closed {
        Closed {
            entrypoint: self.module.entrypoint.clone(),
            withdrew: self.closing_withdrew,
        }
    }
}

/// What a walk reached, before it answers: every refusal, the record of what it concluded, and the module and closing term as it stated them. Answered as the module it accepted where it refused nothing, and as its refusals alone otherwise.
pub struct Walk {
    verdicts: Vec<Refusal>,
    certification: Certification,
    declarations: Declarations,
    entrypoint: Option<Entrypoint>,
    /// Whether judging the closing term withdrew a refused arm.
    closing_withdrew: bool,
}

impl Walk {
    /// The walk's answer of its module.
    pub fn module(self) -> Rechecked<Declarations> {
        match self.verdicts.is_empty() {
            true => Rechecked::Accepted(Box::new(Accepted {
                module: self.declarations,
                certification: self.certification,
                closing_withdrew: self.closing_withdrew,
            })),
            false => Rechecked::Refused(self.verdicts),
        }
    }

    /// The walk's answer of its program, which closes with the term it checked.
    fn program(self) -> Rechecked<Program> {
        match self.verdicts.is_empty() {
            true => Rechecked::Accepted(Box::new(Accepted {
                module: Program {
                    declarations: self.declarations,
                    entrypoint: self
                        .entrypoint
                        .expect("a program's walk checks the term it closes with"),
                },
                certification: self.certification,
                closing_withdrew: self.closing_withdrew,
            })),
            false => Rechecked::Refused(self.verdicts),
        }
    }
}

/// Re-check `declarations` with the independent certifier, with `globals` already in scope: every item it refuses, rather than only the first, with the record the walk leaves of what it concluded — see [`Rechecked`] — and the environment the walk lent its judgments, which holds the unit's definitions as the walk left them over the units in scope: what the unit's erasure reads, through a certifier of its own ([`Certifier::over`]).
///
/// `budget` is the reduction allowance each item gets, the same figure the elaborator's own `Context` is built with. [`Globals::default()`] is the whole-module walk: nothing in scope, so every item is judged.
///
/// `hearing` is open while the walk judges an item declaring the declaration it asks, as the elaborator's is: its judgments are written there and nowhere else. `None` writes none.
///
/// The module is handed in as it stands, whoever built it: what elaboration left unfinished is the walk's to refuse, where it reads it, and only a module the walk refused nothing of is [`Accepted`].
///
/// # Why this is the intrinsic
///
/// The certifier is incomplete in known places, so a walk over a real module stops at the first of them and says nothing about what lies past it. Discovering those one build at a time is how a checker gets patched in the order its gaps happen to be encountered, rather than in the order they matter. This exists so the gaps can be *counted* before any of them is designed for.
///
/// # Why the verdicts are independent
///
/// `check_definition` and `check_rec_group` both return before their `Certifier::define` step, so a refused item has defined nothing. Running that same define anyway is what keeps this from degenerating into a cascade: every item judged enters the environment at its declared type with its real body whether or not it checked, so each later item is judged against exactly what it would have been judged against in a fully passing walk. An item refused before it is judged, at the boundary or for a name nothing answers for, enters nothing: what names it is refused in turn, for the name.
///
/// Nothing else survives an item: each is judged by a [`Certifier`] of its own, made over what the walk lends. So recovery here is exact rather than approximate, and a verdict late in the list is worth as much as the first.
///
/// # What it does not tell you
///
/// The count is per *item*, not per disagreement: an item stops at its own first refusal, so one item with three problems reports one. Good for classifying what is missing, wrong for estimating how much is left.
///
/// # What `globals` buys, and what it does not excuse
///
/// What `globals` holds is read where it stands and never judged again, and an item declaring a name it holds is refused unjudged, whatever it declares under the name. On the compile path that environment is the units in scope, and the faith placed in it is in each unit's *construction*, not in any per-compile claim: a unit is certified by construction, and the prelude build that makes an archive runs this same walk over each root, against the roots before it, and fails the build on any refusal, so an archive that exists is one whose items the certifier accepted. Re-judging them per compile would re-answer a settled question at the cost of walking the whole scope.
///
/// Every judgment is a declaration's own: its item's typing, its classification, and, where it declares registry entries, their sizing, their strict positivity and their variance, each read against what the environment and the declarations judged before it hold. The entrypoint is checked last.
///
/// # Over a baseline
///
/// Handed `over`, the unit is one compiled over an earlier text of itself: the walk is handed the earlier walk's module and record whole and adopts each of its verdicts that still stands, judging every other declaration — see [`Filed`]. Which declarations those are is this walk's to decide, from the reads the earlier one filed, and no caller's. Handed none, every declaration is judged.
pub fn certify_declarations<'s>(
    declarations: &'s Declarations,
    budget: u64,
    hearing: Option<Rc<Hearing>>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
) -> (Rechecked<Declarations>, Lender<'s>) {
    let certifier = heard(hearing);
    let making = Making {
        budget,
        certifier: &certifier,
    };
    let (walk, lender) = refusals_from(making, declarations, None, globals, over, alongside);

    (walk.module(), lender)
}

/// A certifier over `lent` that hears `hearing`, open while it judges an item declaring the declaration asked.
fn heard(
    hearing: Option<Rc<Hearing>>,
) -> impl for<'e> Fn(u64, &'e dyn Environment) -> Certifier<'e> {
    move |budget, lent| {
        let mut certifier = Certifier::over(budget, lent);
        certifier.hear(hearing.clone());

        certifier
    }
}

/// Judge the items of `declarations` at the places `order` gives, as [`certify_declarations`] judges them, telling `alongside` of each and saying nothing of the module: what a walk run beside another makes ahead of it. `order` is asked for a place once the last is settled, and gives each after the places of what its item reaches.
///
/// **No verdict on the module comes of it**, so none can rest on the order: the walk it runs beside judges every item as the module stores them, and takes what this one leaves by the reads recorded with it. A module refused before any item of it is judged is left to that walk whole.
pub fn certify_ahead(
    declarations: &Declarations,
    budget: u64,
    globals: &Globals<'_>,
    alongside: Alongside<'_>,
    order: &mut dyn Iterator<Item = usize>,
) {
    let making = Making::within(budget);
    let visiting = Visiting {
        order: Some(order),
        ..Visiting::default()
    };
    grown(|| {
        verdicts_visiting(
            making,
            declarations,
            None,
            globals,
            None,
            alongside,
            visiting,
        )
    });
}

/// [`certify_declarations`] for a program: its module walked as any unit's, and the term it closes with checked against the type it states.
pub fn certify_program<'s>(
    program: &'s Program,
    budget: u64,
    hearing: Option<Rc<Hearing>>,
    globals: &'s Globals<'s>,
) -> (Rechecked<Program>, Lender<'s>) {
    let certifier = heard(hearing);
    let making = Making {
        budget,
        certifier: &certifier,
    };
    let (walk, lender) = refusals_from(
        making,
        &program.declarations,
        Some(&program.entrypoint),
        globals,
        None,
        Alongside::default(),
    );

    (walk.program(), lender)
}

pub fn refusals_from<'s>(
    making: Making<'_>,
    declarations: &'s Declarations,
    entry: Option<&Entrypoint>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
) -> (Walk, Lender<'s>) {
    grown(|| verdicts_within(making, declarations, entry, globals, over, alongside))
}

/// The baseline a unit is certified over: the earlier walk, handed over whole, where the module being judged holds each name, and what a cabinet holds of verdicts filed before.
#[derive(Clone, Copy)]
pub struct CertifiedBaseline<'s> {
    pub baseline: Filed<'s>,
    /// Where the module being judged holds each name.
    pub places: &'s Places,
}

/// Where a walk finds verdicts reached elsewhere, and who hears of its own. Neither is trusted: a verdict is taken where the walk finds it standing.
#[derive(Clone, Copy, Default)]
pub struct Alongside<'a> {
    /// Who holds records of judgments of an item made elsewhere, by its identity ([`ItemRun::identity`]), each a member of a run ([`ReadTable`](curios_core::ReadTable)): a cabinet, and the walks run beside this one ([`certify_ahead`]), each asked in turn until one holds a verdict that stands. A declaration the walk would judge takes a verdict from one where every part it read digests as it did, by the certifier's own digest ([`complete`]).
    pub records: &'a [Records<'a>],
    /// Who is told of what the walk judges and settles.
    pub settling: Option<&'a dyn Settling>,
}

/// What answers with the records held of the item of an identity ([`Alongside::records`]).
pub type Records<'a> = &'a dyn Fn(&Digest) -> Vec<Blob>;

/// Who a walk tells how it goes, for the walks run beside it. Nothing it is told decides anything the walk concludes.
pub trait Settling {
    /// Whether anyone listens, of a walk that has judged `judged` of the `of` items it knows it is to. A walk nobody listens to completes no record, and once somebody does it tells of everything settled and known before.
    fn listens(&self, judged: usize, of: usize) -> bool;

    /// The walk will judge the item at `place`, unless a record of it stands ([`Alongside::records`]).
    fn judges(&self, place: usize);

    /// The item at `place` stands settled and nothing of it is refused, whether the walk judged it, took its verdict, or keeps the baseline's: the record of each name it declares, in the order it declares them, complete as a filing completes one ([`complete`]), by the identity of the item as it arrived, which is what a walk of the same module asks by.
    fn settled(&self, place: usize, records: Vec<(Global, HeldReads)>);
}

/// The span every walk of the certifier opens, a unit's or a program's.
pub const VERDICTS_WITHIN: &str = "verdicts_within";

/// The walk: `declarations`' items, then — for a program — the term `entry` closes it with. Over a baseline, the walk visits the items whose terms or registry entries are not the baseline's and the declarations whose filed reads could reach them ([`Changed`]): it judges the first, and of the others adopts each verdict that stands in its turn and judges the rest ([`Filed`]); every other declaration is the baseline's, read where the baseline holds it once the walk has passed it, as a walk that adopted it there would read it.
fn verdicts_within<'s>(
    making: Making<'_>,
    declarations: &'s Declarations,
    entry: Option<&Entrypoint>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
) -> (Walk, Lender<'s>) {
    profile!(VERDICTS_WITHIN);
    // Whether each part the baseline's walk read of a unit that moved is the part in scope now: asked once, a part being read by every declaration that names it.
    let abroad = RefCell::new(HashMap::<(Global, bool), bool>::new());
    let changed = over.map(|over| Changed::of(declarations, globals, over, &abroad));
    let visiting = Visiting {
        changed,
        abroad,
        order: None,
    };

    verdicts_visiting(
        making,
        declarations,
        entry,
        globals,
        over,
        alongside,
        visiting,
    )
}

/// What a walk visits, and what it was found by.
#[derive(Default)]
pub struct Visiting<'w> {
    /// What of the module could have changed since the baseline's walk, over one. Over none the walk visits every item.
    pub changed: Option<Changed>,
    /// Whether each part the baseline's walk read of a unit that moved is the part in scope now, as far as it was asked.
    pub abroad: RefCell<HashMap<(Global, bool), bool>>,
    /// The places of the items to judge, in the order to judge them, where whoever runs the walk gives it. Otherwise it judges what it visits as the module stores it.
    pub order: Option<&'w mut dyn Iterator<Item = usize>>,
}

/// [`verdicts_within`] over what `visiting` says to visit: the walk the certifier makes of a unit, handed the set it visits, by [`verdicts_within`], which finds it from an edit, or by a caller judging a chosen share of a unit, or a unit in an order of its own ([`certify_ahead`]).
pub fn verdicts_visiting<'s>(
    making: Making<'_>,
    declarations: &'s Declarations,
    entry: Option<&Entrypoint>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
    visiting: Visiting<'_>,
) -> (Walk, Lender<'s>) {
    let Visiting {
        changed,
        abroad,
        order,
    } = visiting;
    let mut verdicts = Vec::new();

    // The items the walk visits, by place, in the order the module stores them: every item, where it walks over no baseline.
    let walk = match &changed {
        Some(changed) => changed.visited.places().collect::<Vec<_>>(),
        None => declarations.items.places().collect(),
    };
    let visited = changed.as_ref().map(|changed| {
        changed
            .visited
            .names(&declarations.items)
            .collect::<HashSet<_>>()
    });
    // Whether the walk judges the item at a place whatever its reads say: every item over no baseline, and over one the items whose terms are not the baseline's.
    let own_terms = |place: &usize| {
        changed
            .as_ref()
            .is_none_or(|changed| changed.items.contains(place))
    };
    let mut adopting = over.map(|over| Adopting::over(over.baseline));
    let mut standing = Standing::default();
    // What each judgment is lent. An item in scope already stands exactly as a refused item does — at its declared type, with its real body — so every judged item downstream sees what a walk that judged everything would have shown it. A baseline is beneath the walk as the scope is, answering for the declarations whose verdict the walk adopts, and for every declaration it does not visit once it has passed it.
    let mut lender = Lender::over(
        declarations,
        globals,
        over.zip(visited)
            .map(|(over, visited)| (over.baseline, Unvisited::new(over.places, visited))),
    );

    // The record of each name the walk judged, built at the end of the item that settled it from what that item concluded and read, so it holds that judgment's reads alone.
    let mut certified: BTreeMap<Global, Certified> = BTreeMap::new();
    // The records the walk took a verdict from, of a cabinet, by the name each was filed under.
    let mut taken = BTreeMap::<Global, HeldReads>::new();
    // What each part read of a declaration settled digests as, which nothing settled after it changes.
    let parts = RefCell::new(HashMap::new());
    // What the walk has yet to tell of, where anybody may listen.
    let mut telling = alongside.settling.map(|settling| {
        let own = walk.iter().copied().filter(own_terms);

        Telling::new(settling, own, over, &abroad)
    });
    // The module as the walk states it, settled item by item: an item it judges as it states it, and every other as it arrived, which is as the walk that judged it stated it ([`Filed::owns`], [`stored`]). It is what the walk digests a declaration of its own unit by, so a read is told by what this certifier stated and never by what a module arriving says.
    let mut stated = declarations.clone();

    // The items as the module stores them, which is every item after the items it reaches where the module was made by the elaborator (`Declarations::ordered`). The walk sorts nothing: an item that names one stored after it finds the name unbound, and a family it stores in one accepted after it finds no vector filed, each of which refuses.
    let mut order: Box<dyn Iterator<Item = usize> + '_> = match order {
        Some(order) => Box::new(order),
        None => Box::new(declarations.items.places()),
    };
    // The item last come to, with how many refusals stood before it.
    let mut last = None;
    loop {
        // Before the next is asked for: whoever gives the walk its order may wait for what it says of this one.
        if let Some(telling) = &mut telling {
            if let Some((place, refused)) = last {
                let settled = verdicts.len() == refused;
                telling.come_to(declarations, place, settled, over, adopting.as_ref());
            }
            if telling.listened() {
                let now = Settled {
                    declarations,
                    stated: &stated,
                    globals,
                    lender: &lender,
                    parts: &parts,
                };
                telling.tell(&now, over.map(|over| over.baseline), &certified, &taken);
            }
        }
        // A declaration the walk does not visit is the baseline's own, and so is every declaration it read: its verdict is kept in its turn, and it is refused where that is not to be kept.
        let next = order.find(|place| {
            lender.at(*place);
            let Some(over) = over else {
                return true;
            };
            let names = declarations.items.names(*place);
            if !lender.unvisited(&names[0]) {
                return true;
            }
            let kept = standing.keep(&over.baseline.kept(&names), &lender);
            verdicts.extend(kept.err().map(|refusal| *refusal));

            false
        });
        let Some(place) = next else {
            break;
        };
        last = Some((place, verdicts.len()));
        let item = &declarations.items[place];

        // A declaration that is the baseline's own and whose every recorded read stands takes the baseline's verdict, and stands as the walk leaves any item it does not judge. A read of a declaration the walk does not visit stands where the walk has passed it.
        if let Some(adopting) = &mut adopting
            && !own_terms(&place)
            && adopting.adopts(item, |name, body| {
                lender.passed(name)
                    || read_stands(globals, adopting.baseline(), &abroad, name, body)
            })
            && standing
                .keep(&adopting.baseline().kept(&item.declared_names()), &lender)
                .is_ok()
        {
            lender.adopt(item);
            adopting.adopted(item);
            continue;
        }

        // A declaration the walk would judge takes the verdict of a record held of the item, where every part the record read digests as it did.
        if !alongside.records.is_empty()
            && let Some(records) = {
                let now = Settled {
                    declarations,
                    stated: &stated,
                    globals,
                    lender: &lender,
                    parts: &parts,
                };
                stored(alongside.records, &now, place, item)
            }
            && standing
                .keep(
                    &records
                        .iter()
                        .map(|(name, record)| (*name, &***record))
                        .collect::<Vec<_>>(),
                    &lender,
                )
                .is_ok()
        {
            lender.take(&records);
            for (name, record) in records {
                let made = record.made().expect("a record taken is complete");
                match over {
                    Some(_) => {
                        taken.insert(name, record);
                    }
                    // Over no baseline a filing completes every record of the walk, so a verdict taken is filed as one judged is.
                    None => {
                        certified.insert(
                            name,
                            Certified {
                                totality: made.totality,
                                applications: made.applications.clone(),
                                withdrew: made.withdrew,
                                reads: Reads::clone(&record),
                            },
                        );
                    }
                }
            }
            if let Some(adopting) = &mut adopting {
                adopting.judged(&lender, item);
            }
            continue;
        }

        // One note to a judgment, so what is noted is what judging this item read.
        let noted = Noted::over(&lender);
        let (refused, stands) = match standing.judge(item, &noted, making) {
            Ok(judged) => (Vec::new(), Some(judged)),
            Err(Refused { refusals, stands }) => (refusals, stands.map(|stands| *stands)),
        };
        verdicts.extend(refused);
        let reads = noted.into_reads();
        let Some(Judged {
            item,
            declared,
            withdrew,
        }) = stands
        else {
            continue;
        };

        // Each name's record, of what the item concluded and read: an item is judged whole, so each name it declares read what the item did.
        for (name, declared) in &declared {
            let signature = declared.signature();
            certified.insert(
                *name,
                Certified {
                    totality: signature.totality,
                    // Filed only of a name that applies something.
                    applications: signature.applications.cloned().unwrap_or_default(),
                    withdrew,
                    reads: reads.clone(),
                },
            );
        }
        lender.settle(declared);

        // How the item came out against the baseline's, for the declarations that read it.
        if let Some(adopting) = &mut adopting {
            adopting.judged(&lender, &item);
        }
        put(&mut stated, place, item);
    }
    // Past every item: the entry reads them all, and declares none of them.
    lender.at(usize::MAX);
    // A unit with no entrypoint has nothing here to judge — being the entry is what having one *means*, and a scope unit is not it.
    let closed = match entry.map(|entry| standing.close(entry, &lender, making)) {
        Some(Ok(closed)) => Some(closed),
        Some(Err(refused)) => {
            verdicts.extend(refused);

            None
        }
        None => None,
    };
    let certification = match over.zip(changed) {
        Some((over, changed)) => revised(
            &lender,
            globals,
            over.baseline,
            &changed,
            Anew {
                certified: &certified,
                taken: &taken,
            },
        ),
        // A walk over no baseline visits every item and takes no cabinet's record, so it judged every name its module declares.
        None => {
            // What the walk read of each declaration of another unit, by the digest of the part read.
            let mut read_abroad = Abroad::default();
            for Certified { reads: read, .. } in certified.values() {
                for (names, body) in [(&read.signatures, false), (&read.bodies, true)] {
                    for name in names {
                        if !globals.in_scope(name) || !globals.recorded(name) {
                            continue;
                        }
                        let part = (*name, body);
                        if read_abroad.digest(&part).is_none()
                            && let Ok(digest) = read_digest(globals, name, body)
                        {
                            read_abroad.record(part, digest);
                        }
                    }
                }
            }

            // The record of what this walk concluded: every judged definition's totality, from the set each was classified into, with what its judgment read, and every accepted entry's polarity vector — so a later walk reading it needs nothing of this one's.
            let (polarities, variances) = certified
                .keys()
                .filter_map(|name| Some((*name, lender.vectors(name)?)))
                .map(|(name, (polarities, variances))| ((name, polarities), (name, variances)))
                .unzip::<_, _, Vec<_>, Vec<_>>();
            Certification::of(certified, polarities, variances, read_abroad)
        }
    };

    let walk = Walk {
        verdicts,
        certification,
        declarations: stated,
        closing_withdrew: closed.as_ref().is_some_and(|closed| closed.withdrew),
        entrypoint: closed.map(|closed| closed.entrypoint),
    };

    (walk, lender)
}

/// What a walk over a baseline concluded of the declarations it judged: the record it built of each, and the record of a cabinet it took for each it took a verdict from.
struct Anew<'w> {
    certified: &'w BTreeMap<Global, Certified>,
    /// The records of a cabinet the walk took verdicts from, which are filed as they were taken.
    taken: &'w BTreeMap<Global, HeldReads>,
}

impl Anew<'_> {
    /// What judging each declaration read, by the record of it the walk built or took.
    fn reads(&self) -> impl Iterator<Item = (&Global, &Reads)> {
        let certified = self
            .certified
            .iter()
            .map(|(name, certified)| (name, &certified.reads));
        let taken = self.taken.iter().map(|(name, record)| (name, &***record));

        certified.chain(taken)
    }
}

/// The record a walk over `baseline` files: the baseline's, revised where the walk judged a declaration or the module no longer holds one ([`Certification::revised`]), with who read what of it.
///
/// **What was read of other units, kept by its changes.** The baseline's record holds a digest of each part its walk read of a declaration of another unit, and what reads each changed only where a declaration was judged or dropped: a part a judged declaration reads is recorded, digested again where nothing was recorded of it or the unit declaring it moved; a part a declaration judged or dropped read, which no declaration reads now, is taken out. A part an adopted or unvisited declaration reads of a unit that moved digests to what it did, or the declaration would have been judged, so its record stands.
fn revised(
    lender: &Lender<'_>,
    globals: &Globals,
    baseline: Filed<'_>,
    changed: &Changed,
    judged: Anew<'_>,
) -> Certification {
    let mut revision = baseline.certification.revised();
    for (name, certified) in judged.certified {
        revision.judged(*name, certified.clone());
    }
    for (name, record) in judged.taken {
        revision.adopted(*name, Rc::clone(record));
    }
    for (name, _) in judged.reads() {
        revision.vectors(*name, lender.vectors(name));
    }
    for name in &changed.lost {
        revision.dropped(name);
    }

    // Who read what of the record this walk files: the baseline's, with the edges of every declaration judged, or no longer held, replaced.
    let mut read_by = baseline.certification.read_by().clone();
    for (name, read) in judged.reads() {
        read_by.replace(*name, baseline.certification.reads(name), Some(read));
    }
    for name in &changed.lost {
        read_by.replace(*name, baseline.certification.reads(name), None);
    }

    // What the walk read of other units' declarations: the baseline's table, revised where a declaration was judged or is no longer held.
    //
    // **What is taken out is asked as the scope stands, and what might be is not.** A name the baseline read of another unit may be the unit's own now, or nobody's: it is looked for among all the baseline read, and found to be read of no other unit. Left standing, its digest would answer for a verdict made over the unit's own once the name is the other unit's again.
    let recorded = |name: &Global| globals.in_scope(name) && globals.recorded(name);
    let parts = |reads: &Reads| {
        [(&reads.signatures, false), (&reads.bodies, true)]
            .into_iter()
            .flat_map(|(names, body)| names.iter().map(move |name| (*name, body)))
            .collect::<Vec<_>>()
    };
    let read = judged
        .reads()
        .flat_map(|(_, reads)| parts(reads))
        .filter(|(name, _)| recorded(name))
        .collect::<BTreeSet<_>>();
    let dropped = judged
        .reads()
        .map(|(name, _)| name)
        .chain(&changed.lost)
        .filter_map(|name| baseline.certification.reads(name))
        .flat_map(parts)
        .collect::<BTreeSet<_>>();
    let abroad = revision.abroad().revised(
        read,
        dropped,
        [],
        |(name, _)| !globals.unmoved(name),
        |(name, body)| read_digest(globals, name, *body),
        |(name, body)| {
            recorded(name)
                && match body {
                    true => !read_by.body(name).is_empty(),
                    false => !read_by.signature(name).is_empty(),
                }
        },
    );
    revision.read_abroad(abroad);

    revision.filed().reading(read_by)
}

/// What a walk over a baseline finds changed of the module it judges, and what that could reach: by its own comparison of the two modules ([`Filed::owns`]) and its own record read backwards ([`ReadBy`](curios_core::ReadBy)).
///
/// **Found from the edit, by the certifier's own record.** Where the module is a version of the baseline's, the two are compared by what they do not share ([`Items::changed_since`](curios_core::Items::changed_since)), and only the items held where the baseline held another or none are asked whether they are the baseline's; otherwise every item is. An item that is not, a name the baseline declared and the module does not, and, of a unit in scope that moved, each part read whose digest moved ([`read_stands`]) are where what was read can have moved. A declaration whose filed reads name one of them is reached, and so is one whose reads name a declaration reached, and so is one held where the baseline held another or none whose filed reads name a declaration of the module stored after it, which a walk in the module's order meets before what it read is settled. A declaration none reaches reads only what stands, so asking its reads would adopt it: nothing another component computed decides that, and the record is the one this crate filed.
pub struct Changed {
    /// The places of the items that are not the baseline's own ([`Filed::owns`]).
    pub items: BTreeSet<usize>,
    /// The names the baseline declared and the module does not.
    pub lost: Vec<Global>,
    /// The declarations the walk visits: the items above, and every declaration an edit could reach.
    pub visited: Visited,
}

impl Changed {
    fn of(
        declarations: &Declarations,
        globals: &Globals,
        over: CertifiedBaseline<'_>,
        abroad: &RefCell<HashMap<(Global, bool), bool>>,
    ) -> Self {
        let (baseline, places) = (over.baseline, over.places);
        let read_by = baseline.certification.read_by();
        // The places the module holds another item at than the baseline does and the names the baseline held at the places that changed: every place and every name, where the two modules are not one a version of the other.
        let (touched, earlier) = match declarations
            .items
            .changed_since(&baseline.declarations.items)
        {
            Some(changes) => {
                let earlier = changes
                    .replaced
                    .iter()
                    .chain(&changes.removed)
                    .flat_map(|place| baseline.declarations.items.names(*place))
                    .collect::<Vec<_>>();
                let touched = changes
                    .replaced
                    .iter()
                    .chain(&changes.inserted)
                    .copied()
                    .collect::<BTreeSet<_>>();

                (touched, earlier)
            }
            None => (
                declarations.items.places().collect::<BTreeSet<_>>(),
                baseline
                    .declarations
                    .items
                    .places()
                    .flat_map(|place| baseline.declarations.items.names(place))
                    .collect(),
            ),
        };
        let items = touched
            .iter()
            .copied()
            .filter(|place| !baseline.owns(&declarations.items[*place]))
            .collect::<BTreeSet<_>>();
        let lost = earlier
            .into_iter()
            .filter(|name| places.place(name).is_none())
            .collect::<Vec<_>>();

        let mut visited = Visited::default();
        for name in &lost {
            visited.lose(*name);
        }
        for place in &items {
            visited.visit(&declarations.items, *place);
        }
        // A declaration the baseline holds, now stored ahead of one it read, is no adoption a walk in the module's order makes: in its turn what it read is not settled yet, so it is asked, as that walk would ask it. Either of the two may be the one that moved, so whoever read what stands at a place that changed is asked with it, where the item there is the baseline's own: the readers of any other are visited with it.
        let mut moved = touched.clone();
        for name in touched
            .difference(&items)
            .flat_map(|place| declarations.items.names(*place))
        {
            let readers = read_by.signature(&name).iter().chain(read_by.body(&name));
            moved.extend(
                readers
                    .filter_map(|reader| places.place(reader))
                    .map(|place| place.item()),
            );
        }
        visited.visit_ahead(&declarations.items, places, moved, |name| {
            baseline
                .certification
                .reads(name)
                .into_iter()
                .flat_map(|reads| reads.signatures.iter().chain(&reads.bodies).copied())
        });
        if !globals.settled() {
            let foreign = read_by
                .names()
                .filter(|name| {
                    places.place(name).is_none() && baseline.places.place(name).is_none()
                })
                .copied()
                .collect::<Vec<_>>();
            for name in foreign {
                for (body, readers) in [
                    (false, read_by.signature(&name)),
                    (true, read_by.body(&name)),
                ] {
                    if readers.is_empty() || read_stands(globals, baseline, abroad, &name, body) {
                        continue;
                    }
                    for reader in readers {
                        if let Some(place) = places.place(reader) {
                            visited.visit(&declarations.items, place.item());
                        }
                    }
                }
            }
        }
        visited.close(&declarations.items, places, |name| {
            read_by
                .signature(name)
                .iter()
                .chain(read_by.body(name))
                .copied()
        });

        Changed {
            items,
            lost,
            visited,
        }
    }
}

/// Whether what the baseline's walk read of `name`, which the unit being judged does not declare, stands: a unit in scope declares it, and that unit is the one the walk read, or the part read, its body where `body` and its signature otherwise, digests now to what the baseline's record holds of it (`read_digest`). Nothing digests where nothing is archived, so there a read of a unit that moved does not stand. `asked` keeps each answer for the walk.
fn read_stands(
    globals: &Globals,
    baseline: Filed<'_>,
    asked: &RefCell<HashMap<(Global, bool), bool>>,
    name: &Global,
    body: bool,
) -> bool {
    if !globals.in_scope(name) {
        return false;
    }
    if globals.unmoved(name) {
        return true;
    }
    if let Some(stands) = asked.borrow().get(&(*name, body)) {
        return *stands;
    }

    let stands = {
        let then = baseline
            .certification
            .abroad()
            .digest(&(*name, body))
            .and_then(Option::as_ref);

        matches!(
            (then, read_digest(globals, name, body)),
            (Some(then), Ok(Some(now))) if *then == now
        )
    };
    asked.borrow_mut().insert((*name, body), stands);

    stands
}

/// What a walk has settled where it asks whether a record a cabinet holds stands: its module, and what it lends as it stands.
struct Settled<'w> {
    /// The module as it arrived, whose items a cabinet files its records by.
    declarations: &'w Declarations,
    /// The module as the walk has stated it so far.
    stated: &'w Declarations,
    globals: &'w Globals<'w>,
    lender: &'w Lender<'w>,
    /// What each part digests as, by the declaration's name and whether it is the body, once it was asked.
    parts: &'w RefCell<HashMap<(Global, bool), Digested>>,
}

/// What a record holds of a part read ([`Concluded::signatures`]).
type Digested = Option<Option<[u8; 32]>>;

impl Settled<'_> {
    /// The digest of what a read reads of `read` as the walk stands, its body where `body` and its signature otherwise, by the certifier's own digest ([`lent_digest`]), as a record holds it ([`Concluded`]): of a fixed unit's, nothing. `None` where the walk has not settled `read` and no unit in scope holds it, or where it will not digest.
    fn part(&self, read: &Global, body: bool) -> Option<Digested> {
        if let Some(digest) = self.parts.borrow().get(&(*read, body)) {
            return Some(*digest);
        }
        let digest = match self.globals.in_scope(read) && !self.globals.recorded(read) {
            true => None,
            false => {
                let digest = lent_digest(self.lender, read, body).ok()??;
                Some(part_bytes(Some(&digest))?)
            }
        };
        self.parts.borrow_mut().insert((*read, body), digest);

        Some(digest)
    }
}

/// The records a cabinet holds of a judgment of `item`, at `place`, by the item's identity, one for each name it declares, where every part each read digests now as it did ([`ReadRecord`]): `None` where some name has none that stands.
///
/// **Read by the certifier's own digest, of what is settled.** A part of a declaration of the walk's unit is digested as the walk settled it, or as the baseline holds it where the walk passed it unvisited; one not settled by now is one the order does not account for, and no record that read it stands. A part of another unit is digested where it stands, and a fixed unit's is recorded nowhere. No record holds a part of the item's own, which its judgment asks of nobody (`certifier::top_level`): one that did would find it not settled, and not stand.
fn stored(
    held: &[Records<'_>],
    now: &Settled<'_>,
    place: usize,
    item: &Item,
) -> Option<Vec<(Global, HeldReads)>> {
    let names = item.declared_names();
    let identity = identity(now.declarations, place)?;
    profile!("certify::candidates");

    held.iter().find_map(|held| {
        let found = held(&identity)
            .iter()
            .filter_map(|blob| ReadRecord::candidate(blob, &identity))
            .collect::<Vec<_>>();

        names
            .iter()
            .map(|name| {
                found
                    .iter()
                    .find(|(found, record)| found == name && stands(now, record))
                    .map(|(name, record)| (*name, Rc::clone(record)))
            })
            .collect()
    })
}

/// Whether every part `record` read digests now as it did. See [`stored`].
fn stands(now: &Settled<'_>, record: &ReadRecord) -> bool {
    let Some(made) = record.made() else {
        return false;
    };
    record
        .signatures
        .iter()
        .zip(&made.signatures)
        .all(|(read, recorded)| now.part(read, false).is_some_and(|now| now == *recorded))
        && record
            .bodies
            .iter()
            .zip(&made.bodies)
            .all(|(read, recorded)| now.part(read, true).is_some_and(|now| now == *recorded))
}

/// What a walk has yet to tell whoever runs walks beside it ([`Settling`]).
struct Telling<'a> {
    settling: &'a dyn Settling,
    /// Whether anybody has listened yet.
    listened: bool,
    /// The places settled, nothing of them refused, that nobody was told of.
    settled: Vec<usize>,
    /// The places the walk knows it is to judge and has not come to: every one whose terms are its own, and each whose record read what moved.
    coming: BTreeSet<usize>,
    /// Those of them nobody was told of.
    untold: Vec<usize>,
    /// How many of those it knew of it has come to.
    judged: usize,
}

impl<'a> Telling<'a> {
    /// Of a walk that judges the items at `own`, whose terms are its own, over `over` where `abroad` says which parts of another unit moved.
    fn new(
        settling: &'a dyn Settling,
        own: impl Iterator<Item = usize>,
        over: Option<CertifiedBaseline<'_>>,
        abroad: &RefCell<HashMap<(Global, bool), bool>>,
    ) -> Self {
        let mut telling = Self {
            settling,
            listened: false,
            settled: Vec::new(),
            coming: BTreeSet::new(),
            untold: Vec::new(),
            judged: 0,
        };
        for place in own {
            telling.comes(place);
        }
        if let Some(over) = over {
            for ((name, body), _) in abroad.borrow().iter().filter(|(_, stands)| !**stands) {
                telling.moved(over, name, *body);
            }
        }

        telling
    }

    /// The walk is to judge the item at `place`.
    fn comes(&mut self, place: usize) {
        if self.coming.insert(place) {
            self.untold.push(place);
        }
    }

    /// What a read of `name` reads, its body where `body`, is not the baseline's: every item whose record there read it is to be judged.
    fn moved(&mut self, over: CertifiedBaseline<'_>, name: &Global, body: bool) {
        let read_by = over.baseline.certification.read_by();
        let readers = match body {
            true => read_by.body(name),
            false => read_by.signature(name),
        };
        for place in readers
            .iter()
            .filter_map(|reader| over.places.place(reader))
        {
            self.comes(place.item());
        }
    }

    /// The walk has come to the item at `place` and gone past it, leaving it `settled` or refused.
    fn come_to(
        &mut self,
        declarations: &Declarations,
        place: usize,
        settled: bool,
        over: Option<CertifiedBaseline<'_>>,
        adopting: Option<&Adopting<'_>>,
    ) {
        if self.coming.remove(&place) {
            self.judged += 1;
        }
        if settled {
            self.settled.push(place);
        }
        if let (Some(over), Some(adopting)) = (over, adopting) {
            for name in declarations.items.names(place) {
                for body in [false, true] {
                    if !adopting.alike(&name, body) {
                        self.moved(over, &name, body);
                    }
                }
            }
        }
    }

    /// Whether anybody listens by now.
    fn listened(&self) -> bool {
        self.settling
            .listens(self.judged, self.judged + self.coming.len())
    }

    /// Tell of everything settled and known, as the walk stands in `now` over `baseline`: with what it judged in `certified` and took from a cabinet in `taken`, and, the first time over a baseline, of every item it does not visit.
    fn tell(
        &mut self,
        now: &Settled<'_>,
        baseline: Option<Filed<'_>>,
        certified: &BTreeMap<Global, Certified>,
        taken: &BTreeMap<Global, HeldReads>,
    ) {
        if let Some(baseline) = baseline
            && !self.listened
        {
            profile!("certify::kept");
            complete(baseline);
            for place in now.declarations.items.places() {
                let names = now.declarations.items.names(place);
                if now.lender.unvisited(&names[0]) {
                    let records = names
                        .into_iter()
                        .map(|name| Some((name, Rc::clone(baseline.certification.held(&name)?))))
                        .collect::<Option<_>>();
                    if let Some(records) = records {
                        self.settling.settled(place, records);
                    }
                }
            }
        }
        self.listened = true;
        for place in self.settled.drain(..) {
            if let Some(records) = completed(now, baseline, place, certified, taken) {
                self.settling.settled(place, records);
            }
        }
        // Told last, so nobody is set to judge an item before what it rests on is there to read.
        for place in self.untold.drain(..) {
            self.settling.judges(place);
        }
    }
}

/// The record of each name the item at `place` declares, complete as a filing completes one, by the identity of the item as the walk stated it: of what the walk judged, as `certified` holds what that concluded and read, of what it took from a cabinet, in `taken`, and of what it adopted, as the baseline holds it. `None` where the item is identified by nothing or a part one read will not digest.
fn completed(
    now: &Settled<'_>,
    baseline: Option<Filed<'_>>,
    place: usize,
    certified: &BTreeMap<Global, Certified>,
    taken: &BTreeMap<Global, HeldReads>,
) -> Option<Vec<(Global, HeldReads)>> {
    profile!("certify::completed");
    let input = identity(now.stated, place)?;
    let digests = |names: &BTreeSet<Global>, body: bool| {
        names
            .iter()
            .map(|read| now.part(read, body))
            .collect::<Option<Vec<_>>>()
    };

    now.declarations
        .items
        .names(place)
        .into_iter()
        .map(|name| {
            if let Some(record) = taken.get(&name) {
                return Some((name, Rc::clone(record)));
            }
            let (reads, withdrew) = match (certified.get(&name), baseline) {
                (Some(judged), _) => (&judged.reads, judged.withdrew),
                (None, Some(baseline)) => (
                    baseline.certification.reads(&name)?,
                    baseline.certification.withdrew(&name),
                ),
                (None, None) => return None,
            };
            let signature = now.lender.signature(&name)?;
            let record = ReadRecord::new(reads.clone());
            record.complete(Some(Concluded {
                input,
                signatures: digests(&reads.signatures, false)?,
                bodies: digests(&reads.bodies, true)?,
                totality: signature.totality,
                // Filed only of a name that applies something.
                applications: signature.applications.cloned().unwrap_or_default(),
                withdrew,
                vectors: now.lender.vectors(&name),
            }));

            Some((name, Rc::new(record)))
        })
        .collect()
}

/// What the item of `declarations` at `place` is identified by: the digest it was stored under, or that of its form consed alone ([`ItemRun::identity`]).
fn identity(declarations: &Declarations, place: usize) -> Option<Digest> {
    match declarations.items.part(place) {
        Some(stored) => Some(stored.digest),
        None => ItemRun::identity(&declarations.items[place]).ok(),
    }
}

impl Filed<'_> {
    /// Whether `item` is the baseline's own: stored byte for byte as the baseline stores its ([`ItemRun::identity`]). What a stage walking a module over the baseline asks of an item the module holds where the baseline held another or none.
    ///
    /// **Every part of an item decides it**, a binder's name and what a certifier stated of a binder among them, though neither moves a judgment: a record names the item it judged by all of it, and each part read by its digest (`held_digest`), so a record kept across such an edit would name the item before it. An item stored otherwise is judged, and a part added to an item can only cost that.
    pub fn owns(&self, item: &Item) -> bool {
        item.declared_names()
            .first()
            .and_then(|name| self.places.place(name))
            .and_then(|place| identity(self.declarations, place.item()))
            .is_some_and(|held| ItemRun::identity(item) == Ok(held))
    }
}

/// `item` at `place` of `declarations`, in place of what it held there and at the place it had: a version keeps sharing its other items with the module it was made from.
fn put(declarations: &mut Declarations, place: usize, item: Item) {
    match declarations.items.is_version() {
        true => declarations.items.replace(place, item),
        false => declarations.items[place] = item,
    }
}
