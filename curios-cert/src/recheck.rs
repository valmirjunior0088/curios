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
//! What is *not* re-judged is the environment, and nothing of it is handed in again. The walk refuses an item for a name declared before it — a name any namespace of the environment holds, whatever the item declares under it, and a name an earlier item declares — as [`Error::Redeclared`], and judges it no further, because a name is one declaration and every pass below files by name. So every declaration of a module the walk accepts is one it judged, or one whose verdict it adopts from a baseline. Nothing reads a length, and nothing requires the environment's units to sit anywhere in particular — which is the difference between an environment and a prefix.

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
mod test_support;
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
        Adopting, Certifier, CheckedGroup, Declared, Environment, Error, Filed, Globals, Lender,
        Stated, Unvisited, check_case_counts, check_definition, check_entrypoint, check_foreign,
        check_induct_decl, check_rec_group, check_struct_decl, complete, define_as_stated,
        define_member, lent_digest, read_digest, recursion_of, stated_entrypoint, stated_marks,
        universe_verdict, unstated_entry,
    },
    curios_analysis::{
        Analyzed, PositivityRefusal, definition_applications, group_applications,
        positivity_vectors, variance_vectors,
    },
    curios_common::{Blob, Digest, grown, part_bytes},
    curios_core::{
        Abroad, Bound, Build, Cases, Certification, Certified, Changes, Concluded, Declarations,
        Definition, Enter, Entrypoint, Field, Foreign, Global, Hearing, HeldReads, InductDecl,
        InductType, Instance, Item, ItemRun, Level, Made, Match, Notation, Places, Probe, Program,
        Proj, ReadRecord, Reads, Sharing, StructDecl, StructType, Subterm, Term, Unfinished,
        Variance, Visited, open_quality, rewrite_universe_levels, unfinished_of, universe_metas,
    },
    curios_tracing::profile,
    std::{
        cell::RefCell,
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        rc::Rc,
    },
};

/// One refusal the certifier reached.
///
/// **Not one per item, and not always an item.** A declaration is judged several ways, so one failing two of them yields two verdicts; and a registry entry is refused under its own name, which is no item of [`Declarations::items`]. A caller counting these against `items.len()` is comparing two different rosters.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Refusal {
    /// What failed: an item, or the registry entry a declaration pass refused — a recursive group is named by its first member, since a group is checked and refused as a unit. `None` is the entrypoint expression, which has no name to export.
    pub name: Option<Global>,
    pub error: Error,
}

impl Refusal {
    /// The refusal as a reader is told it, written by `notation` ([`Error::rendered`]), and, where the declaration was refused at one assignment of the sorts it leaves to its caller, the type `declarations` holds under the verdict's name restated at that assignment.
    pub fn rendered(&self, declarations: &Declarations, notation: &dyn Notation) -> String {
        let stated = match (&self.error, self.name) {
            (Error::AtSorts { .. }, Some(name)) => declared_type(declarations, name),
            _ => None,
        };

        self.error.rendered_stating(stated.as_ref(), notation)
    }

    /// What the refusal is about, as a reader names it, or `None` where it is about no declaration: a declaration by its path, and a witness, which has none a program writes, by the type it is declared at, written by `notation` as the elaborator's refusals name one.
    pub fn named(&self, declarations: &Declarations, notation: &dyn Notation) -> Option<String> {
        let name = self.name?;
        let witness = match name {
            Global::Witness(_) => declared_type(declarations, name),
            Global::Authored(_) => None,
        };

        Some(match witness {
            Some(type_) => format!("the witness of `{}`", notation.term(&type_)),
            None => format!("`{}`", name.faithful()),
        })
    }
}

/// The type `name` is declared at among `declarations`' items.
fn declared_type(declarations: &Declarations, name: Global) -> Option<Term> {
    declarations
        .items
        .iter()
        .flat_map(Item::definitions)
        .find(|definition| definition.name == name)
        .map(|definition| definition.type_)
}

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

    /// The term the program closes with and the type the walk checked it at.
    pub fn entry(&self) -> (&Term, &Term) {
        let entry = &self.module.entrypoint;
        let type_ = entry
            .type_
            .as_ref()
            .expect("the walk refuses a closing term that states no type");

        (&entry.body, type_)
    }

    /// Whether judging the term the program closes with withdrew a refused arm.
    pub fn entry_withdrew(&self) -> bool {
        self.closing_withdrew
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

/// Re-check `declarations` with the independent certifier, with `globals` already in scope: every item it refuses, rather than only the first, with the record the walk leaves of what it concluded — see [`Rechecked`] — and the environment the walk lent its judgments, which holds the unit's definitions as the walk left them over the units in scope: what the unit's erasure reads ([`Lender::certifier`]).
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
    declarations: &Declarations,
    budget: u64,
    hearing: Option<Rc<Hearing>>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
) -> (Rechecked<Declarations>, Lender<'s>) {
    let making = heard(hearing);
    let judging = Judging {
        budget,
        making: &making,
    };
    let (walk, lender) = refusals_from(judging, declarations, None, globals, over, alongside);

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

/// What a walk judges each item with.
#[derive(Clone, Copy)]
pub struct Judging<'m> {
    /// The reduction allowance each judgment gets.
    pub budget: u64,
    /// The certifier one judgment is made by, over the budget and the environment it is handed: one to an item, so nothing a judgment remembers outlives it.
    pub making: &'m dyn for<'e> Fn(u64, &'e dyn Environment) -> Certifier<'e>,
}

impl Judging<'static> {
    /// Each judgment within `budget`, heard by nobody.
    pub fn within(budget: u64) -> Self {
        Self {
            budget,
            making: &|budget, lent| Certifier::over(budget, lent),
        }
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
    let judging = Judging::within(budget);
    let visiting = Visiting {
        order: Some(order),
        ..Visiting::default()
    };
    grown(|| {
        verdicts_visiting(
            judging,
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
    program: &Program,
    budget: u64,
    hearing: Option<Rc<Hearing>>,
    globals: &'s Globals<'s>,
) -> (Rechecked<Program>, Lender<'s>) {
    let making = heard(hearing);
    let judging = Judging {
        budget,
        making: &making,
    };
    let (walk, lender) = refusals_from(
        judging,
        &program.declarations,
        Some(&program.entrypoint),
        globals,
        None,
        Alongside::default(),
    );

    (walk.program(), lender)
}

/// The first unsolved *universe* metavariable one of `value`'s levels holds.
///
/// A level holding one is elaboration residue exactly as a `Metavar` node is, and no judgment refuses it: `sort_of` reads `Type(?u)` and answers `Type(?u + 1)` without ever asking whether the level is ground, and [`closed`](curios_core::UniverseContext::is_closed) inspects a `UniverseContext`'s *constraints*, never a level sitting inside a term. So this is not a question of which terms the walk reaches; it is the level algebra having no opinion about an unsolved level, which is why the refusal belongs at the boundary rather than inside a judgment.
///
/// `sorts` is how many sorts `value`'s declaration leaves to its caller, which [`open_sort`] reads.
fn universe_residue<B: Bound>(value: &B, sorts: usize) -> Option<Error> {
    universe_metas(value)
        .into_iter()
        .next()
        .map(|meta| Error::NotCore(Term::type_at(Level::meta(meta))))
        .or_else(|| open_sort(value, sorts))
}

/// The first sort or instance of `value` stating a quality its declaration, which leaves `sorts` to its caller, does not bind, as the refusal of it.
///
/// A quality metavariable is residue as a level's is. A quality parameter at or past the declaration's count is one nothing binds: no assignment the declaration is judged at reaches it, so the term would be judged, and used, at a sort that states neither `Prop` nor `Type`.
fn open_sort<B: Bound>(value: &B, sorts: usize) -> Option<Error> {
    open_quality(value, sorts).map(|quality| Error::OpenSort(Term::sort_at(quality, Level::zero())))
}

/// The first universe parameter one of `value`'s levels names that a scheme of `parameter_count` parameters does not have.
///
/// A declaration's universe scheme promises that every level it mentions is ground or one of the parameters it declares, so a use site fully determines it. [`universe_residue`] above checks half of that promise — no unsolved metavariable — and this checks the other half: no parameter index past the declaration's own count. `closed` sees a `UniverseContext`'s constraints and not a level sitting in a term, so the two are the same omission at different depths.
///
/// Asked where the declaration stands and not left to its readers: `instantiate_universes` refuses a parameter the instance states no level for, since left as it stands it would name the reader's own parameter of that index. So a declaration naming one past its scheme would be accepted where it is written and refused wherever it is read.
///
/// Flat: a level names only the parameters of the declaration it stands in, so the bound is that declaration's count wherever the level stands. Metavariables are left to [`universe_residue`] so the two diagnostics stay distinct.
fn universe_escape<B: Bound>(value: &B, parameter_count: usize) -> Option<Error> {
    rewrite_universe_levels(value, move |level| {
        match level.params().any(|param| param.0 >= parameter_count) {
            true => Err(()),
            false => Ok(level.clone()),
        }
    })
    .err()
    .map(|()| Error::UnclosedUniverses)
}

/// For each former `item` carries, the first name its domains reach that the item declares: what the former is indexed by that does not stand before it.
///
/// **Of the item alone.** A name another item declares stands before this one or refuses it ([`Certifier::outside`], [`entries_stand`]), so in a module nothing is refused of no item reaches one that reaches it back.
fn indexed_by_itself(item: &Item) -> Vec<(Global, Global)> {
    let own = item.declared_names();
    let mut indexed = Vec::new();
    for (name, nominal) in item.nominals() {
        let member = nominal
            .former_domains()
            .into_iter()
            .flat_map(Term::reaches)
            .find(|reached| own.contains(reached));
        if let Some(member) = member {
            indexed.push((*name, member));
        }
    }

    indexed
}

/// For each entry `item` holds, the first member of the item that what it holds past its former's domains names at another instance than the item's own, a level or a sort away: a member is monomorphic in the item's universes, as a recursion's is, so what is decided of the item once, or at one assignment of its sorts, is decided of every member it names.
fn named_at_another_instance(item: &Item) -> Vec<(Global, Global)> {
    let own = item.declared_names();
    let mut elsewhere = Vec::new();
    for (name, nominal) in item.nominals() {
        let instance = nominal.universe_context().identity_instance();
        let mut state = (HashSet::new(), None);
        for term in nominal.held_terms() {
            term.walk(
                &mut state,
                |(entered, member): &mut (HashSet<Term>, Option<Global>), term| {
                    if member.is_some() || !entered.insert(term.clone()) {
                        return Enter::Skip(());
                    }
                    if let Subterm::InductType(InductType {
                        name, universes, ..
                    })
                    | Subterm::StructType(StructType {
                        name, universes, ..
                    })
                    | Subterm::Instance(Instance { name, universes }) = &**term
                        && own.contains(name)
                        && *universes != instance
                    {
                        *member = Some(*name);
                    }

                    Enter::Descend
                },
                |_, _, _| (),
            );
        }
        if let (_, Some(member)) = state {
            elsewhere.push((*name, member));
        }
    }

    elsewhere
}

/// For each entry `item` holds, the first name through which what it holds past its former's domains reads the item's entries: a member it takes apart, builds a case or a literal of or projects off, or a case of the item it names. A member's former is no read of it: inside its item a member is its signature, and a declaration that names only formers reads nothing the item is making.
///
/// Every read of a member's entry while its item is judged is one of these. One through a declaration of another item would be that declaration's, which names this item ahead of it and is refused for that.
fn reads_itself(item: &Item) -> Vec<(Global, Global)> {
    let entries = Entries::of(item);
    let mut reading = Vec::new();
    for (name, nominal) in item.nominals() {
        let through = nominal
            .held_terms()
            .into_iter()
            .find_map(|term| entries.first_read(&Read::of(term)));
        if let Some(through) = through {
            reading.push((*name, through));
        }
    }

    reading
}

/// What a nominal item's entries are read by: its members, which a term reads by taking one apart, building a case or a literal of one or projecting off one, and its cases, which a term reads by naming one.
struct Entries {
    members: BTreeSet<Global>,
    cases: BTreeSet<Global>,
}

impl Entries {
    fn of(item: &Item) -> Self {
        let members = item
            .nominals()
            .into_iter()
            .map(|(name, _)| *name)
            .collect::<BTreeSet<_>>();
        let cases = item
            .declared_names()
            .into_iter()
            .filter(|name| !members.contains(name))
            .collect();

        Self { members, cases }
    }

    /// The first member whose entry `read` reads, or the first case it names.
    fn first_read(&self, read: &Read) -> Option<Global> {
        read.entries
            .iter()
            .find(|name| self.members.contains(name))
            .or_else(|| read.names.iter().find(|name| self.cases.contains(name)))
            .copied()
    }
}

/// What a term reads of the declarations it names: those whose registry entry it reads ([`entry_reads`]), and every one it names.
struct Read {
    entries: BTreeSet<Global>,
    names: BTreeSet<Global>,
}

impl Read {
    fn of(term: &Term) -> Self {
        Self {
            entries: entry_reads(term),
            names: term.reaches(),
        }
    }
}

/// The declarations `term` names by a registry entry, from one visit of it.
struct Named {
    /// Those whose entry it reads ([`entry_reads`]).
    read: BTreeSet<Global>,
    /// Those it names the former of, whose entry nothing of the term reads.
    formers: BTreeSet<Global>,
}

impl Named {
    fn of(term: &Term) -> Self {
        let mut state = (
            HashSet::new(),
            Named {
                read: BTreeSet::new(),
                formers: BTreeSet::new(),
            },
        );
        term.walk(
            &mut state,
            |state: &mut (HashSet<Term>, Named), term| {
                if !state.0.insert(term.clone()) {
                    return Enter::Skip(());
                }
                match &**term {
                    Subterm::Match(Match {
                        cases: Cases::Induct { family, .. },
                        ..
                    }) => {
                        state.1.read.insert(*family);
                    }
                    Subterm::Variant(node) => {
                        state.1.read.insert(node.name);
                    }
                    Subterm::Struct(node) => {
                        state.1.read.insert(node.name);
                    }
                    Subterm::Proj(Proj {
                        field: Field::Struct(name, _),
                        ..
                    }) => {
                        state.1.read.insert(*name);
                    }
                    Subterm::InductType(node) => {
                        state.1.formers.insert(node.name);
                    }
                    Subterm::StructType(node) => {
                        state.1.formers.insert(node.name);
                    }
                    _ => {}
                }
                Enter::Descend
            },
            |_, _, _| (),
        );

        state.1
    }
}

/// The declarations whose registry entry `term` reads: the family a match takes apart, the family a case it builds is of, and the structure a literal it builds or a field it projects is of. A former names its declaration and reads nothing of its entry.
fn entry_reads(term: &Term) -> BTreeSet<Global> {
    Named::of(term).read
}

/// Hold each declaration `term` names by a registry entry to an entry that stands where the walk is: a family or a record nothing has declared yet, or nothing declares, is [`Error::Undeclared`]. A rule refuses such a name where it types it, and an arm no reduction takes, which no rule types, holds one past them, so it is asked of every term of an item its judgment accepted.
fn entries_stand(certifier: &Certifier, term: &Term) -> Result<(), Error> {
    let Named { read, formers } = Named::of(term);
    for name in read.iter().chain(&formers) {
        if certifier.induct_decl(name).is_none() && certifier.struct_decl(name).is_none() {
            return Err(Error::Undeclared(*name));
        }
    }

    Ok(())
}

/// Every kind of elaboration residue an `induct` registry entry can carry.
fn induct_residue(declaration: &InductDecl) -> Option<Error> {
    let sorts = declaration.universe_context().quality_count;
    // As a term, whose level the readers below reach.
    let landing = declaration.result_sort().clone().term();
    universe_residue(declaration.arity(), sorts)
        .or_else(|| universe_residue(&landing, sorts))
        .or_else(|| {
            declaration
                .signatures()
                .find_map(|constructor| universe_residue(constructor.payload(), sorts))
        })
        .or_else(|| {
            let count = declaration.universe_context().parameter_count;
            universe_escape(declaration.arity(), count)
                .or_else(|| universe_escape(&landing, count))
                .or_else(|| {
                    declaration
                        .signatures()
                        .find_map(|constructor| universe_escape(constructor.payload(), count))
                })
        })
}

/// [`induct_residue`] for a `struct` registry entry.
fn struct_residue(declaration: &StructDecl) -> Option<Error> {
    let sorts = declaration.universe_context.quality_count;
    let landing = declaration.result_sort.clone().term();
    universe_residue(&declaration.arity, sorts)
        .or_else(|| universe_residue(&landing, sorts))
        .or_else(|| {
            let count = declaration.universe_context.parameter_count;
            universe_escape(&declaration.arity, count).or_else(|| universe_escape(&landing, count))
        })
}

/// The refusal of `item` for a name declared before it, by an item come to before it, which `declared` holds, or by a unit of `globals`: `declared` holds the item's own names from here on.
///
/// **A name is one declaration.** The walk defines a name once, the certifier's environment holds one entry under it, and every analysis over the declaration set files a declaration under its name. A second declaration under a name is therefore never one more thing to judge: written over the first it changes what an accepted declaration states, and declaring a second nominal under it leaves one of the two unanalysed. An entry is held by its former, so a name under two entries is a name under two items.
///
/// **Whatever it declares under a held name.** What the environment holds was judged by the walk that built it and is read where it stands, so a module has no reason to carry one of its declarations, and one that does is refused as any other redeclaration is: no comparison decides that two declarations under one name are one. What names it is judged against the declaration that stood first.
fn redeclares(item: &Item, declared: &mut HashSet<Global>, globals: &Globals) -> Option<Refusal> {
    let names = item.declared_names();
    let twice = names
        .iter()
        .copied()
        .filter(|name| !declared.insert(*name))
        .collect::<Vec<_>>();
    // A group is named by its first member, as everywhere.
    let held = || {
        names
            .first()
            .copied()
            .filter(|_| names.iter().any(|name| globals.in_scope(name)))
    };

    twice.first().copied().or_else(held).map(|name| Refusal {
        name: Some(name),
        error: Error::Redeclared(name),
    })
}

/// What is refused of an item for its own terms, before it is judged.
#[derive(Default)]
struct Boundary {
    /// What leaves the item unjudged. It never enters the environment, so whatever names it finds the name undeclared.
    stops: Vec<Refusal>,
    /// What is refused of an item that is judged all the same, and stands as any refused item does.
    judged: Vec<Refusal>,
}

/// What is refused of `item` for its own terms.
///
/// **It stops at what a rule meets only where it reads it, and then answers wrongly or not at all.** A metavariable in an arm no reduction takes is read by none; a local is captured by the next binder a comparison mints, the certifier minting its own from zero; an index no scope binds denotes whatever depth a reader meets it at; and a declaration is read at each assignment of its own sorts and at its own levels, which only one that names none past them can be (`instantiate_qualities`).
///
/// **The counts are asked first, and alone where one is wrong**: every reader of a case opens its parameters at the family's, the questions after it among them.
fn at_the_boundary(item: &Item) -> Boundary {
    let refusal = |name: Global, error| Refusal {
        name: Some(name),
        error,
    };
    let nominals = item.nominals();
    let miscounted = nominals
        .iter()
        .filter_map(|(name, nominal)| Some((**name, nominal.inductive()?)))
        .filter_map(|(name, declaration)| {
            check_case_counts(declaration)
                .err()
                .map(|error| refusal(name, error))
        })
        .collect::<Vec<_>>();
    if !miscounted.is_empty() {
        return Boundary {
            stops: miscounted,
            judged: Vec::new(),
        };
    }

    let mut stops = unfinished_of([item])
        .into_iter()
        .map(|(name, held)| Refusal {
            name,
            error: unfinished(held),
        })
        .collect::<Vec<_>>();
    // A registry entry is data; what it declares — sized constructors, and each index target typed against the arity at the constructor's own parameters — is `check_induct_decl`'s to check. An unsolved level in one is refused here, since no judgment objects to one.
    for (name, nominal) in &nominals {
        let residue = nominal
            .inductive()
            .and_then(induct_residue)
            .or_else(|| nominal.record().and_then(struct_residue));
        stops.extend(residue.map(|error| refusal(**name, error)));
    }
    let schemes = item.schemes();
    // An unsolved level in an item's own terms is refused for the same reason: the walk types `Type(?u)` without objecting.
    for (name, scheme, stated) in &schemes {
        let residue = stated
            .iter()
            .find_map(|term| universe_residue(term, scheme.quality_count));
        let escape = || {
            stated
                .iter()
                .find_map(|term| universe_escape(term, scheme.parameter_count))
        };
        stops.extend(residue.or_else(escape).map(|error| refusal(*name, error)));
    }

    // Every universe context the judgment will assume, decided before any of it is assumed: an unsatisfiable one makes `entails` answer anything, so a refusal reached under it would be reported against whatever happened to ask a level question first rather than against the contradiction.
    let mut judged = Vec::new();
    let contexts = nominals
        .iter()
        .map(|(name, nominal)| (**name, nominal.universe_context()))
        .chain(schemes.iter().map(|(name, scheme, _)| (*name, scheme)));
    for (name, context) in contexts {
        judged.extend(universe_verdict(context).map(|error| refusal(name, error)));
    }
    // A former's domains, a family's parameters and indices and a record's or a concept's parameters, name no declaration that reaches it back, itself included: positivity walks no index binder type, which is sound only because nothing a declaration's own cycle declares is in scope there, and a family indexed by a family that holds it is induction-induction, which no decision admits. Termination rests on it as well: a match of a proof into data hands out a proof only where an index is that proof, so such matches go from a family to its index's type and never come round.
    for (name, member) in indexed_by_itself(item) {
        judged.push(refusal(name, Error::IndexedByItsGroup { member }));
    }
    // What an entry holds past those domains, a case's payload and targets and a record's or a concept's fields, reads no entry of its own item: inside its item a member is its signature, and the item's entries are in the registry while it is judged, so a read of one there would read what the item is still making.
    for (name, through) in reads_itself(item) {
        judged.push(refusal(name, Error::ReadsItsGroup { through }));
    }
    // An entry names its item's members at the item's own levels and sorts: at others each would be a declaration beside this one, which every judgment of the item, made of its members by name, would have to be shown to answer for.
    for (name, member) in named_at_another_instance(item) {
        judged.push(refusal(name, Error::NamedAtAnotherInstance { member }));
    }

    Boundary { stops, judged }
}

/// [`at_the_boundary`] of the term a program closes with, which stands under no scheme: every parameter index in it escapes, and every sort it states is one.
fn entry_at_the_boundary(entry: &Entrypoint) -> Vec<Refusal> {
    let terms = || entry.type_.iter().chain([&entry.body]);
    let residue = terms()
        .find_map(|term| universe_residue(term, 0))
        .or_else(|| terms().find_map(|term| universe_escape(term, 0)));

    entry
        .unfinished()
        .into_iter()
        .map(unfinished)
        .chain(residue)
        .map(|error| Refusal { name: None, error })
        .collect()
}

/// The refusal of what no finished module holds.
fn unfinished(held: Unfinished) -> Error {
    match held {
        Unfinished::Metavar(id) => Error::NotCore(Term::hole(id)),
        Unfinished::FreeLocal(local) => Error::Unbound(local),
        Unfinished::LooseIndex { reach } => Error::NotClosed { reach },
    }
}

pub fn refusals_from<'s>(
    judging: Judging<'_>,
    declarations: &Declarations,
    entry: Option<&Entrypoint>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
) -> (Walk, Lender<'s>) {
    grown(|| verdicts_within(judging, declarations, entry, globals, over, alongside))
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
    judging: Judging<'_>,
    declarations: &Declarations,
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
        judging,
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

/// The span the certifier opens over each item it judges, grouped by the item.
pub const CERTIFY_DECLARATION: &str = "certify_declaration";

/// [`verdicts_within`] over what `visiting` says to visit: the walk the certifier makes of a unit, handed the set it visits, by [`verdicts_within`], which finds it from an edit, or by a caller judging a chosen share of a unit, or a unit in an order of its own ([`certify_ahead`]).
pub fn verdicts_visiting<'s>(
    judging: Judging<'_>,
    declarations: &Declarations,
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
    // Whether the walk holds the terms of the item at a place to the rules a declaration's own terms decide ([`at_the_boundary`]): every item's over no baseline, and over one the items whose terms are not the baseline's, the walk that filed the baseline having held its own to them.
    let own_terms = |place: &usize| {
        changed
            .as_ref()
            .is_none_or(|changed| changed.items.contains(place))
    };
    let mut adopting = over.map(|over| Adopting::over(over.baseline));
    // Every name an item come to declares. Over a baseline an item the walk does not visit is asked only where one may declare a held name, and ahead of the ones it visits, which then answer for theirs.
    let mut declared = HashSet::new();
    if let Some(changed) = changed.as_ref().filter(|changed| changed.redeclares) {
        for place in declarations.items.places() {
            if !changed.visited.holds(place) {
                verdicts.extend(redeclares(
                    &declarations.items[place],
                    &mut declared,
                    globals,
                ));
            }
        }
    }

    // What each judgment is lent. An item in scope already stands exactly as a refused item does — at its declared type, with its real body — so every judged item downstream sees what a walk that judged everything would have shown it. A baseline is beneath the walk as the scope is, answering for the declarations whose verdict the walk adopts, and for every declaration it does not visit once it has passed it.
    let mut lender = Lender::over(
        judging.budget,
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
        None => Box::new(walk.iter().copied()),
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
        let Some(place) = order.next() else {
            break;
        };
        last = Some((place, verdicts.len()));
        let item = &declarations.items[place];
        lender.at(place);

        // An item stopped at the boundary never enters the environment.
        let boundary = match redeclares(item, &mut declared, globals) {
            Some(redeclared) => Boundary {
                stops: vec![redeclared],
                ..Boundary::default()
            },
            None if own_terms(&place) => at_the_boundary(item),
            None => Boundary::default(),
        };
        let stopped = !boundary.stops.is_empty();
        verdicts.extend(boundary.stops);
        verdicts.extend(boundary.judged);
        if stopped {
            continue;
        }

        // A declaration that is the baseline's own and whose every recorded read stands takes the baseline's verdict, and stands as the walk leaves any item it does not judge. A read of a declaration the walk does not visit stands where the walk has passed it.
        if let Some(adopting) = &mut adopting
            && !own_terms(&place)
            && adopting.adopts(item, |name, body| {
                lender.passed(name)
                    || read_stands(globals, adopting.baseline(), &abroad, name, body)
            })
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
        {
            let Taken { refusals, declared } =
                take((judging.making)(judging.budget, &lender), item, &records);
            verdicts.extend(refusals);
            // What taking a verdict asked is no judgment's.
            lender.take_reads();
            lender.settle(declared);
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

        // One span per judged item, grouped as the elaborator's `declaration` span is, so an item's cost in the certifier is read beside its cost in the elaborator by the same key.
        profile!(CERTIFY_DECLARATION, group = &item.keyed());

        let mut certifier = (judging.making)(judging.budget, &lender);
        certifier.judging(item.declared_names());
        let Judgment { refusals, stands } = judge(certifier, item);
        verdicts.extend(refusals);
        let reads = lender.take_reads();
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
    let (entrypoint, closing_withdrew) = match entry {
        Some(entry) => {
            let refused = entry_at_the_boundary(entry);
            match refused.is_empty() {
                true => {
                    let mut certifier = (judging.making)(judging.budget, &lender);
                    certifier.judging(Vec::new());
                    let entry = stated_entrypoint(&mut certifier, entry);
                    let judged = judge_entry(&mut certifier, &entry);
                    verdicts.extend(judged.err().map(|error| Refusal { name: None, error }));

                    (Some(entry), certifier.withdrew())
                }
                false => {
                    verdicts.extend(refused);

                    (None, false)
                }
            }
        }
        None => (None, false),
    };
    // The entrypoint is no definition, and nothing reads what it read: a later unit never names it.
    lender.take_reads();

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
        entrypoint,
        closing_withdrew,
    };

    (walk, lender)
}

/// What judging an item came to.
struct Judgment {
    refusals: Vec<Refusal>,
    /// What the item stands at from here on, refused or not: `None` where it was refused before it was judged, for a name nothing answers for, and stands at nothing.
    stands: Option<Judged>,
}

/// An item as the certifier judged it.
struct Judged {
    /// The item, with what the certifier states of it in place of what it said (`certifier::stating`).
    item: Item,
    /// What each name it declares stands at.
    declared: HashMap<Global, Declared>,
    /// Whether its judgment withdrew a refused arm, of a member or of any reading beside it: a reader of the item asks its arms where it did.
    withdrew: bool,
}

/// Judge `item`, which the certifier `made` for it was told it judges ([`Certifier::judging`]).
fn judge(mut made: Certifier<'_>, item: &Item) -> Judgment {
    let certifier = &mut made;
    let item_name = item.declared_names().first().copied();

    // What the item mentions outside itself, each declaration read for its verdict before the item is judged: one that mentions a name nothing answers for is refused here, and never enters the environment.
    let own = item.declared_names();
    let mut mentioned = BTreeSet::new();
    item.each_term(|term| mentioned.extend(term.mentions().declarations().copied()));
    let outside = match certifier.outside(&mentioned, &own) {
        Ok(outside) => outside,
        Err(error) => {
            return Judgment {
                refusals: vec![Refusal {
                    name: item_name,
                    error,
                }],
                stands: None,
            };
        }
    };

    // The nominal registry as the walk reaches each item, as a definition's name is bound: an item is stored after every declaration it reaches (`Declarations::ordered`), so an entry stands before any item that reads it is judged, and one stored ahead of the family or record it reads finds no entry.
    // Each family stating no payload a proof, until its item is judged and states its own (`certifier::stating`): the walk reads nothing a module says of a mark.
    let (inducts, structs) = carried(item);
    let unstated = inducts
        .iter()
        .map(|(name, declaration)| (*name, unstated_entry(declaration)))
        .collect::<BTreeMap<_, _>>();
    let mut verdicts = declare_entries(certifier, &unstated, &structs);

    // What the certifier states of the item's binders and of its families' payloads, before the closed machine runs on any of its terms; its families are held as stated from here on.
    let marked = stated_marks(certifier, item);
    for (name, declaration) in carried(&marked).0 {
        certifier.restate_induct(&name, &declaration);
    }

    // How each name the item declares beside its constructors applies its parameters, stated where its judgment reads it: a former and a refused definition state nothing.
    let (item, unfounded) = match marked {
        Item::Def(definition) => {
            let outcome = check_definition(
                certifier,
                &definition.name,
                &definition.kind,
                &definition.type_,
                &definition.body,
                &definition.universe_context,
            );

            let (proof, value_sort) = match outcome {
                Ok(Stated { proof, value_sort }) => {
                    // How it applies its parameters, read off the body as checked, within the item's judgment, as a group's members are: a body that states nothing of any, or a reading that fails, leaves it stating nothing, and a budget that runs out refuses the definition for it.
                    match definition_applications(certifier, &definition.body).probed() {
                        Ok(Some(Some(applied))) => {
                            certifier.file_applications(&definition.name, applied);
                        }
                        Ok(Some(None) | None) => {}
                        Err(error) => verdicts.push(Refusal {
                            name: Some(definition.name),
                            error,
                        }),
                    }

                    (proof, value_sort)
                }
                Err(error) => {
                    verdicts.push(Refusal {
                        name: Some(definition.name),
                        error,
                    });
                    // A refused definition stands at its type with its body, and unfolds.
                    if let Err(error) = define_as_stated(
                        certifier,
                        &definition.name,
                        &definition.type_,
                        &definition.body,
                        false,
                        None,
                        &definition.universe_context,
                    ) {
                        verdicts.push(Refusal {
                            name: Some(definition.name),
                            error,
                        });
                    }

                    (false, None)
                }
            };

            let item = Item::Def(Box::new(Definition {
                proof,
                value_sort,
                ..*definition
            }));

            (item, false)
        }
        Item::Rec(mut rec) => {
            let members = rec
                .exports()
                .iter()
                .map(|definition| (definition.name, &definition.kind))
                .collect::<Vec<_>>();
            let universes = rec.universe_context().clone();

            let (proofs, unfounded) =
                match check_rec_group(certifier, &members, rec.group(), &universes) {
                    Ok(CheckedGroup { proofs, unfounded }) => {
                        // How each member applies its parameters, read off the group as checked, within the item's judgment: what it reads is the item's. A reading that fails leaves the group summarizing nothing, which grades a call through it as no summary does, and a budget that runs out refuses the group for it.
                        // One that does not descend states nothing: the value it stands on may apply a parameter its text never does.
                        let read = match unfounded {
                            true => Ok(None),
                            false => group_applications(certifier, rec.group()).probed(),
                        };
                        match read {
                            Ok(Some(applied)) => {
                                for ((name, _), applied) in members.iter().zip(applied) {
                                    if !applied.states_nothing() {
                                        certifier.file_applications(name, applied);
                                    }
                                }
                            }
                            Ok(None) => {}
                            Err(error) => verdicts.push(Refusal {
                                name: item_name,
                                error,
                            }),
                        }

                        (proofs, unfounded)
                    }
                    Err(error) => {
                        verdicts.push(Refusal {
                            name: item_name,
                            error,
                        });
                        // A group whose check refused reached no verdict the walk could vouch for, and is taken as not shown to end: each export is the member it names, with no value.
                        let unfounded = true;
                        let recursion = recursion_of(&members, rec.group());
                        for member in 0..members.len() {
                            if let Err(error) =
                                define_member(certifier, &recursion, member, unfounded, &universes)
                            {
                                verdicts.push(Refusal {
                                    name: item_name,
                                    error,
                                });
                            }
                        }

                        (vec![false; members.len()], unfounded)
                    }
                };
            for (definition, proof) in rec.exports_mut().iter_mut().zip(proofs) {
                definition.proof = proof;
            }

            (Item::Rec(rec), unfounded)
        }
        // A nominal declaration defines nothing to judge: each former is made of its entry, which is judged below, and defined as made ahead of the entries that may name it.
        Item::Nominal(nominals) => {
            let item = Item::Nominal(nominals);
            verdicts.extend(define_made(certifier, &item.formers(), item_name));

            (item, false)
        }
        // A name with a type and no body: its type is all there is to judge, and it stands at it whatever was said of it, as a refused definition does.
        Item::Foreign(foreign) => {
            if let Err(error) = check_foreign(certifier, &foreign) {
                verdicts.push(Refusal {
                    name: Some(foreign.name),
                    error,
                });
            }
            if let Err(error) = declare_foreign(certifier, &foreign) {
                verdicts.push(Refusal {
                    name: Some(foreign.name),
                    error,
                });
            }

            (Item::Foreign(foreign), false)
        }
    };

    // The item's classification, what it reaches outside itself read before it was judged.
    certifier.classify(&item, &outside, unfounded, false);

    // The registry entries the item holds, accepted with it: an item follows every name its entries' telescopes mention, so each is defined by now.
    let (inducts, structs) = carried(&item);
    accept(certifier, &inducts, &structs, &mut verdicts);

    // A family's constructors are names the item declares beside its definitions, each defined as its family's entry makes it, once the entry it is made of is accepted: nothing judges one apart from that entry.
    verdicts.extend(define_made(certifier, &item.constructors(), item_name));

    // A refused judgment stands by its refusal alone.
    if verdicts.is_empty()
        && let Err(error) = {
            let mut stand = Ok(());
            item.each_term(|term| {
                if stand.is_ok() {
                    stand = entries_stand(certifier, term);
                }
            });
            stand
        }
    {
        verdicts.push(Refusal {
            name: item_name,
            error,
        });
    }
    // A refused item vouches for no proof of its own, so what names one is told of it as of any definition.
    if !verdicts.is_empty() {
        certifier.classify(&item, &outside, unfounded, true);
    }

    Judgment {
        refusals: verdicts,
        stands: Some(Judged {
            withdrew: made.withdrew(),
            declared: made.declared(&item),
            item,
        }),
    }
}

/// Judge the term a program closes with, which `certifier` stated the binders of.
fn judge_entry(certifier: &mut Certifier, entry: &Entrypoint) -> Result<(), Error> {
    let terms = || entry.type_.iter().chain([&entry.body]);
    // What the entry mentions is read as an item's is, before it is judged.
    let mut mentioned = BTreeSet::new();
    for term in terms() {
        mentioned.extend(term.mentions().declarations().copied());
    }
    certifier.outside(&mentioned, &[])?;
    match &entry.type_ {
        Some(type_) => check_entrypoint(certifier, &entry.body, type_)?,
        None => return Err(Error::UntypedEntry),
    }

    terms().try_for_each(|term| entries_stand(certifier, term))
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
    /// Whether an item the module holds where the baseline held another or none declares a name another item or a unit in scope declares, or nothing says which items those are: then every item is asked whether it redeclares a name.
    pub redeclares: bool,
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
        // The places the module holds another item at than the baseline does, the names the baseline held at the places that changed, and whether an item at one of those places may have declared a held name: every place and every name, where the two modules are not one a version of the other.
        let (touched, earlier, redeclares) = match declarations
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
                let redeclares = !globals.settled()
                    || declares_a_held_name(declarations, globals, baseline, &touched, &changes);
                (touched, earlier, redeclares)
            }
            None => (
                declarations.items.places().collect::<BTreeSet<_>>(),
                baseline
                    .declarations
                    .items
                    .places()
                    .flat_map(|place| baseline.declarations.items.names(place))
                    .collect(),
                true,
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
            redeclares,
        }
    }
}

/// Whether an item at one of `touched`, the places `declarations` holds another item at than `baseline` does, declares a name a unit in scope declares, or another item of the module does: another of those, or one the baseline holds at a place `changes` leaves as it was.
fn declares_a_held_name(
    declarations: &Declarations,
    globals: &Globals,
    baseline: Filed<'_>,
    touched: &BTreeSet<usize>,
    changes: &Changes,
) -> bool {
    let changed = changes
        .replaced
        .iter()
        .chain(&changes.removed)
        .copied()
        .collect::<HashSet<_>>();
    let mut declared = HashSet::new();

    touched.iter().any(|place| {
        declarations.items.names(*place).into_iter().any(|name| {
            !declared.insert(name)
                || globals.in_scope(&name)
                || baseline
                    .places
                    .place(&name)
                    .is_some_and(|held| !changed.contains(&held.item()))
        })
    })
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
            let signature = now.lender.held_signature(&name)?;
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

/// What taking a verdict came to: what defining a name of the item was refused, and what each stands at.
struct Taken {
    refusals: Vec<Refusal>,
    declared: HashMap<Global, Declared>,
}

/// Take the verdict `records` hold of `item`: each name stands at its type with its real body, as the walk leaves an item it does not judge, and by the verdict its record made.
///
/// **Nothing of it is stated again.** A record names the item it is of by what that item is stored as once judged ([`identity`]), so `item`, found under that name, says of its every binder and name what a certifier stated.
fn take(mut certifier: Certifier<'_>, item: &Item, records: &[(Global, HeldReads)]) -> Taken {
    certifier.judging(item.declared_names());
    let refusals = define_taken(&mut certifier, item, records);
    for (name, record) in records {
        let made = record.made().expect("a record taken is complete");
        certifier.file_totality(name, made.totality);
        if !made.applications.states_nothing() {
            certifier.file_applications(name, made.applications.clone());
        }
        if let Some((vector, variance)) = made.vectors.clone() {
            certifier.file_polarities(name, vector);
            certifier.file_variances(name, variance);
        }
    }

    Taken {
        refusals,
        declared: certifier.declared(item),
    }
}

/// Define each name of `item` in `certifier` as `records` have it read, beside what defining one is refused for.
fn define_taken(
    certifier: &mut Certifier,
    item: &Item,
    records: &[(Global, HeldReads)],
) -> Vec<Refusal> {
    let (inducts, structs) = carried(item);
    let mut refusals = declare_entries(certifier, &inducts, &structs);
    let name = item.declared_names().first().copied();

    let refused = match item {
        Item::Def(definition) => vec![define_as_stated(
            certifier,
            &definition.name,
            &definition.type_,
            &definition.body,
            definition.proof,
            definition.value_sort.as_ref(),
            &definition.universe_context,
        )],
        Item::Rec(rec) => {
            let members = rec
                .exports()
                .iter()
                .map(|definition| (definition.name, &definition.kind))
                .collect::<Vec<_>>();
            let recursion = recursion_of(&members, rec.group());
            let unfounded = records
                .iter()
                .filter_map(|(_, record)| record.made())
                .any(|made| made.totality.is_unfounded());
            rec.exports()
                .iter()
                .enumerate()
                .map(|(index, member)| {
                    let withheld = member.proof || unfounded;
                    define_member(
                        certifier,
                        &recursion,
                        index,
                        withheld,
                        rec.universe_context(),
                    )
                })
                .collect()
        }
        Item::Foreign(foreign) => vec![declare_foreign(certifier, foreign)],
        // Its names are made of its entries, and stand as made: defined here, since what is judged after it may name any of them.
        Item::Nominal(_) => {
            refusals.extend(define_made(certifier, &item.formers(), name));
            refusals.extend(define_made(certifier, &item.constructors(), name));

            return refusals;
        }
    };
    refusals.extend(
        refused
            .into_iter()
            .filter_map(Result::err)
            .map(|error| Refusal { name, error }),
    );

    refusals
}

/// Register the entries one item holds, beside what registering any is refused for: the environment refuses a name it holds, which the refusal of a redeclaration rules out for every write the walk makes, and a refusal is reported all the same, being the one thing a walk makes of a write it cannot perform.
fn declare_entries(
    certifier: &mut Certifier,
    inducts: &BTreeMap<Global, InductDecl>,
    structs: &BTreeMap<Global, StructDecl>,
) -> Vec<Refusal> {
    let mut refused = Vec::new();
    for (name, declaration) in inducts {
        refused.push((*name, certifier.declare_induct(name, declaration)));
    }
    for (name, declaration) in structs {
        refused.push((*name, certifier.declare_struct(name, declaration)));
    }

    refused
        .into_iter()
        .filter_map(|(name, declared)| Some((name, declared.err()?)))
        .map(|(name, error)| Refusal {
            name: Some(name),
            error,
        })
        .collect()
}

/// Bring `foreign` into scope at the type it states, with nothing to unfold to: how a declaration the walk judges and one whose verdict it takes both stand.
fn declare_foreign(certifier: &mut Certifier, foreign: &Foreign) -> Result<(), Error> {
    certifier.declare(&foreign.name, &foreign.type_(), &foreign.universe_context)
}

/// Define each of `made`, the formers or the constructors of a declaration, as its entry makes it, beside what any is refused for, told under `item`. Nothing judges one apart from its entry, so a declaration the walk judges and one whose verdict it takes define them alike, here.
fn define_made(certifier: &mut Certifier, made: &[Made], item: Option<Global>) -> Vec<Refusal> {
    made.iter()
        .filter_map(|made| {
            define_as_stated(
                certifier,
                &made.name,
                &made.type_,
                &made.body,
                false,
                made.value_sort.as_ref(),
                &made.universe_context,
            )
            .err()
        })
        .map(|error| Refusal { name: item, error })
        .collect()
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

/// The registry entries `item` holds, as the two maps a set of declarations is accepted as: a family's, and a record's, a structure's or the one a concept's witnesses are values of.
fn carried(item: &Item) -> (BTreeMap<Global, InductDecl>, BTreeMap<Global, StructDecl>) {
    let mut inducts = BTreeMap::new();
    let mut structs = BTreeMap::new();
    for (name, nominal) in item.nominals() {
        if let Some(declaration) = nominal.inductive() {
            inducts.insert(*name, declaration.clone());
        }
        if let Some(record) = nominal.record() {
            structs.insert(*name, record.clone());
        }
    }

    (inducts, structs)
}

/// The verdict a refused positivity analysis is reported as.
fn positivity_refusal(refusal: PositivityRefusal<Error>) -> Refusal {
    match refusal {
        PositivityRefusal::NotPositive(refusal) => Refusal {
            name: Some(refusal.name),
            error: Error::NotPositive {
                name: refusal.name,
                part: refusal.part,
                polarity: refusal.polarity,
            },
        },
        PositivityRefusal::HoldsItself(refusal) => Refusal {
            name: Some(refusal.name),
            error: Error::HoldsItself {
                name: refusal.name,
                part: refusal.part,
            },
        },
        PositivityRefusal::Unfinished { name, error } => Refusal {
            name: Some(name),
            error,
        },
    }
}

/// Accept the registry entries one declaration declares: their strict positivity, their variance and their sizing, each a judgment of its own on a budget restored for it, so whether one fits is a fact about these entries and never about what the module's others cost.
///
/// **Over these entries alone.** A group's formers are one item, so the families that mention one another arrive together; every other family the telescopes mention belongs to a declaration judged before this one — the item follows what its entries reach — or to a unit in scope, and answers from what the certifier holds of it: the vectors it filed for strict positivity and for variance.
///
/// **Strict positivity** is recomputed here and filed in the environment, for the declarations judged after this one and for the walk's record; the vector an entry carries is elaboration's and is read by nothing. An entry the analysis refuses is filed no vector, and answers `Mixed` from then on.
///
/// **Variance** is computed here and filed as strict positivity is, where every comparison of two instances judged after this one reads it. The vector an entry carries is elaboration's, which the elaborator of a later unit compares by, so an irrelevance it claims past the computed one refuses the entry, and a carried invariance the walk would have granted is denied nothing. A walk the budget cut short files nothing and is reported as the budget's. A family of a unit in scope answers from the vector its unit's record files.
///
/// **Sizing** — sized constructors, each index target typed against the arity — is the clause the item's typing cannot supply, because it computes each signature's sort and compares it to nothing.
fn accept(
    certifier: &mut Certifier,
    inducts: &BTreeMap<Global, InductDecl>,
    structs: &BTreeMap<Global, StructDecl>,
    verdicts: &mut Vec<Refusal>,
) {
    if inducts.is_empty() && structs.is_empty() {
        return;
    }

    certifier.restore_budget();
    match positivity_vectors(certifier, Analyzed::of(inducts, structs)) {
        Ok(vectors) => {
            for (name, vector) in vectors {
                certifier.file_polarities(&name, vector);
            }
        }
        Err(refusal) => {
            // No vector is filed of a declaration refused here, and what reads one of its families is told so.
            for name in inducts.keys().chain(structs.keys()) {
                certifier.refuse_positivity(name);
            }
            verdicts.push(positivity_refusal(refusal));
        }
    }

    certifier.restore_budget();
    let recomputed = variance_vectors(certifier, Analyzed::of(inducts, structs));
    match recomputed.exhausted {
        // A refused reduction read its term as invariant throughout, so what the walk computed past it may be the budget's: nothing is filed, the entries answer invariant from then on, and the budget is what is reported.
        Some((walked, error)) => verdicts.push(Refusal {
            name: Some(walked),
            error,
        }),
        None => {
            let carried = inducts
                .iter()
                .map(|(name, declaration)| (name, declaration.variances()))
                .chain(
                    structs
                        .iter()
                        .map(|(name, declaration)| (name, declaration.variances.as_slice())),
                );
            // The carried vector is the one the elaborator of a later unit reads, so an irrelevance it claims past the walk's own is refused where it is declared.
            for (name, carried) in carried {
                let granted = recomputed.vectors.get(name);
                let denied = carried.iter().enumerate().find(|(level, variance)| {
                    **variance == Variance::Irrelevant
                        && granted.and_then(|vector| vector.get(*level))
                            != Some(&Variance::Irrelevant)
                });
                if let Some((level, _)) = denied {
                    verdicts.push(Refusal {
                        name: Some(*name),
                        error: Error::VarianceDenied { name: *name, level },
                    });
                }
            }
            for (name, vector) in recomputed.vectors {
                certifier.file_variances(&name, vector);
            }
        }
    }

    certifier.restore_budget();
    for (name, declaration) in inducts {
        if let Err(error) = check_induct_decl(certifier, declaration) {
            verdicts.push(Refusal {
                name: Some(*name),
                error,
            });
        }
    }
    for (name, declaration) in structs {
        if let Err(error) = check_struct_decl(certifier, declaration) {
            verdicts.push(Refusal {
                name: Some(*name),
                error,
            });
        }
    }
}
