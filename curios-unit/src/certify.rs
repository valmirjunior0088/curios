//! The certifier run over a unit or a program, and which verdicts of an earlier build it need not reach again.
//!
//! The certifier judges one item at a time over an environment it is lent (`curios_cert::Standing`). This is who lends it one: the walk hands it a module's items in the order they are stored, answers what it asks of the units in scope and of the items before ([`Lender`]), and files each verdict under its item's key, the digest of the item and of all it reaches ([`Keys`], [`Certification`]). Over a baseline it hands over to be kept each verdict that was reached under the key its item has now ([`Filed`]).
//!
//! # What is trusted here
//!
//! **No rule is stated here, and three things are believed of this walk**: that an item's key covers the item and all it reaches, that what it says of a name that can be come to through another is what a key covers, and that what it lends of a name is what the certifier concluded of it. The first two are one set of functions ([`Keys`], [`reached_through`]), and the certifier asks for no name past them (`curios_cert::Environment::reached`), so a name a key leaves out ends the first walk that reads it. The certifier holds the order itself: a verdict is kept only where every name its item reaches stands, so nothing kept and nothing made anew rest on each other (`curios_cert::Standing::keep`). The last is held over the library, whose images say what a judgment from nothing says (`curios_prelude`); the others by the suites that hold a recompile to the whole compile of the edited text (`curios_pipeline`'s `tests::incremental_*`), since the library's images are made over no baseline. [Cached verdicts](../../documentation/design/soundness/cached-verdicts.md) says what is believed of every other unit.
//!
//! # On the compile path
//!
//! Every compilation calls this. `curios-pipeline` certifies each unit it compiles — [`certify_declarations`] for a unit, over its baseline where it is compiled over one, [`certify_program`] for the entry — with the units in scope as its [`Globals`], and fails the build on a refusal, judging the unit's own items while the scope's are taken on the word of the walk that certified each of them: a unit is certified by construction, and the prelude's word is `curios-prelude`'s build script, which, where it makes the prelude's images, runs the same walk over each root, against the roots before it, and fails the build on any refusal; a build whose checkout keeps the images of its state takes those. An archive that exists is one whose every item the certifier accepted.
//!
//! What is *not* re-judged is the environment, and nothing of it is handed in again: an item declaring a name it holds is refused as `Redeclared` and judged no further. So every declaration of a module the walk accepts is one it judged, or one whose verdict it keeps from a baseline or takes from a cabinet. Nothing reads a length, and nothing requires the environment's units to sit anywhere in particular — which is the difference between an environment and a prefix.

mod certification;
pub use certification::{ArchivedCertification, Certification, Certified};

mod verdict;
pub use verdict::{Concluded, Verdict};

mod keys;
use keys::*;
pub use keys::{KeyTable, Keyed};

mod globals;
pub use globals::Globals;
use globals::*;

mod filed;
use filed::*;
pub use filed::{Filed, lent_digest, part_digest};

mod lender;
pub use lender::Lender;

#[cfg(any(test, feature = "test-support"))]
mod concluded;

#[cfg(test)]
mod tests;

use {
    curios_cert::{Certifier, Closed, Environment, Judged, Making, Refusal, Refused, Standing},
    curios_common::{Digest, grown},
    curios_core::{Declarations, Entrypoint, Global, Hearing, Places, Program, Sharing},
    curios_tracing::profile,
    std::{
        collections::{BTreeMap, BTreeSet, HashSet},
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
    /// The module handed in, with what the walk stated of each item it judged in place of what the module said ([`Judged::item`]): which binders and payloads bind a proof, which names are proofs, and the sort a type-valued definition's value inhabits. An item it did not judge is stored as one an earlier walk stated, so it says the same as it arrived, and every other part of every item is the module's. What a unit stores and erases, so the walk over a later unit reads this one by what this walk stated. For a program, the term it closes with as well, as the walk stated its binders where it checked it.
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
/// Handed `over`, the unit is one compiled over an earlier text of itself: the walk is handed the earlier walk's module and record whole and adopts each of its verdicts that still stands, judging every other declaration — see [`Filed`]. Which declarations those are is this walk's to decide, by the key it makes of each item, and no caller's. Handed none, every declaration is judged.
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
/// **No verdict on the module comes of it**, so none can rest on the order: the walk it runs beside judges every item as the module stores them, and takes what this one leaves by the key each verdict was reached under. A module refused before any item of it is judged is left to that walk whole.
pub fn certify_ahead(
    declarations: &Declarations,
    budget: u64,
    globals: &Globals<'_>,
    alongside: Alongside<'_>,
    order: &mut dyn Iterator<Item = usize>,
) {
    let making = Making::within(budget);
    grown(|| {
        verdicts_in_order(
            making,
            declarations,
            None,
            globals,
            None,
            alongside,
            Some(order),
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

/// Where a walk finds verdicts reached elsewhere, and who hears of its own. Neither is trusted: a verdict is taken where it was reached under the key the walk makes of the item itself.
#[derive(Clone, Copy, Default)]
pub struct Alongside<'a> {
    /// Who holds verdicts reached elsewhere: a cabinet, and the walks run beside this one (`certify_ahead`), each asked in turn until one holds the item's.
    pub holders: &'a [Holder<'a>],
    /// Who is told of what the walk judges and settles.
    pub settling: Option<&'a dyn Settling>,
}

/// What answers with the verdict held of the item at a place, reached under a key.
pub type Holder<'a> = &'a dyn Fn(usize, &Digest) -> Option<Verdict>;

/// Who a walk tells how it goes, for the walks run beside it. Nothing it is told decides anything the walk concludes.
pub trait Settling {
    /// Whether anyone listens, of a walk that has judged `judged` of the `of` items it expects to. Once somebody does, the walk tells of everything settled and expected before.
    fn listens(&self, judged: usize, of: usize) -> bool;

    /// The walk expects to judge the item at `place`.
    fn judges(&self, place: usize);

    /// The item at `place` stands settled and nothing of it is refused, whether the walk judged it, took its verdict, or keeps the baseline's.
    fn settled(&self, place: usize, verdict: Verdict);
}

/// The span every walk of the certifier opens, a unit's or a program's.
pub const VERDICTS_WITHIN: &str = "verdicts_within";

fn verdicts_within<'s>(
    making: Making<'_>,
    declarations: &'s Declarations,
    entry: Option<&Entrypoint>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
) -> (Walk, Lender<'s>) {
    profile!(VERDICTS_WITHIN);

    verdicts_in_order(making, declarations, entry, globals, over, alongside, None)
}

/// The walk: `declarations`' items, then, for a program, the term `entry` closes it with. Each item's verdict is the baseline's where that was reached under the key the item has now, or one held `alongside` that was, and is made otherwise.
fn verdicts_in_order<'s>(
    making: Making<'_>,
    declarations: &'s Declarations,
    entry: Option<&Entrypoint>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
    order: Option<&mut dyn Iterator<Item = usize>>,
) -> (Walk, Lender<'s>) {
    let baseline = over.map(|over| over.baseline);
    let mut verdicts = Vec::new();
    let mut standing = Standing::default();
    let mut lender = Lender::over(
        declarations,
        globals,
        over.map(|over| (over.baseline, over.places)),
    );
    let mut keys = Keys::over(globals, baseline);
    // What the walk concluded of each name it judged or took a verdict on: every name its record says otherwise of than the baseline's.
    let mut certified = BTreeMap::<Global, Certified>::new();
    let mut telling = alongside
        .settling
        .map(|settling| Telling::new(settling, &keys, declarations, baseline));
    // The module as the walk states it, settled item by item: an item it judges as it states it, and every other as it arrived, which is as the walk that judged it stated it.
    let mut stated = declarations.clone();
    let mut order: Box<dyn Iterator<Item = usize> + '_> = match order {
        Some(order) => Box::new(order),
        None => Box::new(declarations.items.places()),
    };
    // Whether anyone may hold a verdict to find: nobody does of a unit compiled from nothing with no helper, and an item is then keyed once, as it is stated.
    let finding = baseline.is_some() || !alongside.holders.is_empty();
    // The item last come to, and whether nothing of it is refused.
    let mut last = None;
    loop {
        // Before the next is asked for: whoever gives the walk its order may wait for what it says of this one.
        if let Some(telling) = &mut telling {
            if let Some((place, settled)) = last {
                telling.come_to(place, settled);
            }
            if telling.listened() {
                telling.tell(declarations, baseline, &certified);
            }
        }
        let Some(place) = order.next() else {
            break;
        };
        last = Some((place, true));
        let names = declarations.items.names(place);
        let key = finding
            .then(|| keys.of(&declarations.items, place, &names))
            .flatten();

        if let Some(key) = &key
            && keys.stands(&names, key)
            && standing.keep(&declarations.items, place, &lender).is_ok()
        {
            lender.adopt(&names);
            keys.keep(&names);
            continue;
        }
        if let Some(key) = &key
            && let Some(verdict) = alongside
                .holders
                .iter()
                .find_map(|held| held(place, key))
                .filter(|verdict| verdict.under(key))
            && standing.keep(&declarations.items, place, &lender).is_ok()
        {
            lender.take(place, &names, &verdict);
            for (name, concluded) in names.iter().zip(verdict.concluded) {
                certified.insert(
                    *name,
                    Certified {
                        totality: concluded.totality,
                        applications: concluded.applications,
                        withdrew: verdict.withdrew,
                        vectors: concluded.vectors,
                        keyed: keys.settle(&names, name, key, &lender),
                    },
                );
            }
            continue;
        }

        let (refused, stands) = match standing.judge(&declarations.items[place], &lender, making) {
            Ok(judged) => (Vec::new(), Some(judged)),
            Err(Refused { refusals, stands }) => (refusals, stands.map(|stands| *stands)),
        };
        last = Some((place, refused.is_empty()));
        let accepted = refused.is_empty();
        verdicts.extend(refused);
        let Some(Judged {
            item,
            declared,
            withdrew,
        }) = stands
        else {
            continue;
        };

        let concluded = declared
            .iter()
            .map(|(name, declared)| {
                let signature = declared.signature();
                let vectors = signature
                    .polarities
                    .zip(signature.variances)
                    .map(|(polarities, variances)| (polarities.to_vec(), variances.to_vec()));

                (
                    *name,
                    Certified {
                        totality: signature.totality,
                        // Filed only of a name that applies something.
                        applications: signature.applications.cloned().unwrap_or_default(),
                        withdrew,
                        vectors,
                        keyed: None,
                    },
                )
            })
            .collect::<Vec<_>>();
        certified.extend(concluded);
        lender.settle(place, declared);
        stated.items.replace(place, item);
        // Filed under the key of the item as it was stated. One refused has none, so whatever reaches it is judged, and is never kept.
        if accepted && let Some(key) = keys.restated(&stated.items, place, &names) {
            for name in &names {
                certified
                    .get_mut(name)
                    .expect("an item stands at each name it declares")
                    .keyed = keys.settle(&names, name, &key, &lender);
            }
        }
    }
    // A unit with no entrypoint has nothing here to judge — being the entry is what having one *means*, and a scope unit is not it.
    let closed = match entry.map(|entry| standing.close(entry, &lender, making)) {
        Some(Ok(closed)) => Some(closed),
        Some(Err(refused)) => {
            verdicts.extend(refused);

            None
        }
        None => None,
    };
    let certification = match over {
        Some(over) => {
            let mut revision = over.baseline.certification.revised();
            for (name, certified) in certified {
                revision.judged(name, certified);
            }
            for name in lost(declarations, over) {
                revision.dropped(&name);
            }

            revision.filed()
        }
        None => Certification::of(certified),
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

/// The names the baseline declared and `declarations` does not.
fn lost(declarations: &Declarations, over: CertifiedBaseline<'_>) -> Vec<Global> {
    let earlier = &over.baseline.declarations.items;
    let places = match declarations.items.changed_since(earlier) {
        Some(changes) => changes
            .replaced
            .into_iter()
            .chain(changes.removed)
            .collect::<Vec<_>>(),
        None => earlier.places().collect(),
    };

    places
        .into_iter()
        .flat_map(|place| earlier.names(place))
        .filter(|name| over.places.place(name).is_none())
        .collect()
}

/// What a walk has yet to tell whoever runs walks beside it ([`Settling`]).
struct Telling<'a> {
    settling: &'a dyn Settling,
    /// Whether anybody has listened yet.
    listened: bool,
    /// The places settled, nothing of them refused, that nobody was told of.
    settled: Vec<usize>,
    /// The places the walk expects to judge and has not come to.
    coming: BTreeSet<usize>,
    /// Those of them nobody was told of.
    untold: Vec<usize>,
    /// How many of those it expected it has come to.
    judged: usize,
}

impl<'a> Telling<'a> {
    /// Of a walk over `baseline`, told what it expects to judge: each item whose key is not the baseline's, and each that reaches a name of one whose body is handed on.
    fn new(
        settling: &'a dyn Settling,
        keys: &Keys<'_>,
        declarations: &Declarations,
        baseline: Option<Filed<'_>>,
    ) -> Self {
        let coming = match baseline {
            Some(baseline) => keys.expected(declarations, baseline),
            None => declarations.items.places().collect(),
        };

        Self {
            settling,
            listened: false,
            settled: Vec::new(),
            untold: coming.iter().copied().collect(),
            coming,
            judged: 0,
        }
    }

    /// The walk has come to the item at `place` and gone past it, leaving it `settled` or refused.
    fn come_to(&mut self, place: usize, settled: bool) {
        let expected = self.coming.remove(&place);
        if expected {
            self.judged += 1;
        }
        // One the walk expected to keep was told of with the rest, the first time anybody listened.
        if settled && (expected || !self.listened) {
            self.settled.push(place);
        }
    }

    /// Whether anybody listens by now.
    fn listened(&self) -> bool {
        self.settling
            .listens(self.judged, self.judged + self.coming.len())
    }

    /// Tell of everything settled, and, the first time, of what is expected: every item the walk expects to keep, and then every one it expects to judge.
    fn tell(
        &mut self,
        declarations: &Declarations,
        baseline: Option<Filed<'_>>,
        certified: &BTreeMap<Global, Certified>,
    ) {
        let first = !self.listened;
        self.listened = true;
        if first && baseline.is_some() {
            let known = self
                .settled
                .iter()
                .chain(&self.untold)
                .copied()
                .collect::<HashSet<_>>();
            let kept = declarations
                .items
                .places()
                .filter(|place| !known.contains(place));
            self.settled = kept.chain(self.settled.drain(..)).collect();
        }
        for place in self.settled.drain(..) {
            if let Some(verdict) = verdict(&declarations.items.names(place), baseline, certified) {
                self.settling.settled(place, verdict);
            }
        }
        // Told last, so nobody is set to judge an item before what it rests on is there to read.
        for place in self.untold.drain(..) {
            self.settling.judges(place);
        }
    }
}

/// The verdict on the item declaring `names`, by what the walk concluded of it, in `certified`, or by the record of `baseline`.
fn verdict(
    names: &[Global],
    baseline: Option<Filed<'_>>,
    certified: &BTreeMap<Global, Certified>,
) -> Option<Verdict> {
    let mut concluded = Vec::with_capacity(names.len());
    let mut under = None;
    for name in names {
        let certified = match certified.get(name) {
            Some(certified) => certified.clone(),
            None => baseline?.certification.certified(name)?,
        };
        under = Some((
            Digest::from_bytes(certified.keyed?.item),
            certified.withdrew,
        ));
        concluded.push(Concluded {
            totality: certified.totality,
            applications: certified.applications,
            vectors: certified.vectors,
        });
    }
    let (key, withdrew) = under?;

    Some(Verdict::new(&key, withdrew, concluded))
}

impl Certification {
    /// The verdict this record holds of the item declaring `names`.
    pub fn verdict(&self, names: &[Global]) -> Option<Verdict> {
        let certified = names
            .iter()
            .map(|name| Some((*name, self.certified(name)?)))
            .collect::<Option<BTreeMap<_, _>>>()?;

        verdict(names, None, &certified)
    }
}
