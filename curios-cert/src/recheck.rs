//! Running the independent certifier over a whole module.
//!
//! This is the seam where the second opinion is actually asked for. Everything upstream — elaboration, unification, zonking, witness resolution — has already decided the module is well-typed; [`certify_definitions`] decides again from the terms alone, and it lives in this crate so that deciding is something `cargo tree -p curios-cert --edges normal` can account for.
//!
//! # Reading a disagreement
//!
//! A refusal here is *not* automatically an elaborator bug, and treating it as one would be the wrong reflex. The certifier is deliberately incomplete in one place — conversion compares a stuck elimination's scrutinee, goal and arms, and a projection's or an instance's head, at `Type` rather than at their real types, forfeiting type-directed eta and goal-level irrelevance there — and that refuses valid programs. So a disagreement is a question, and the two answers are "the certifier needs strengthening here" and "the elaborator admitted something it should not have". Both are worth knowing, which is why this runs at all.
//!
//! What a disagreement is *never* is noise to be suppressed. If a rule here has to be weakened to make a real module pass, that weakening is a decision about the trusted base and belongs in a decision file of its own under `documentation/design/soundness/`, beside `an-independent-certifier-re-checks-what-the-elaborator-accepts.md`.
//!
//! # On the compile path
//!
//! Every compilation calls this. `curios-pipeline` certifies each unit it compiles — [`certify_definitions`] for a unit, over its baseline where it is compiled over one, [`certify_program`] for the entry — with the units in scope as its [`Globals`], and fails the build on a refusal, judging the unit's own items while the scope's are taken on the word of the walk that certified each of them: a unit is certified by construction, and the prelude's word is `curios-prelude`'s build script, which, where it makes the prelude's images, runs the same walk over each root, against the roots before it, and fails the build on any refusal; a build whose checkout keeps the images of its state takes those (`documentation/design/soundness/cached-verdicts.md`). An archive that exists is one whose every item the certifier accepted.
//!
//! What is *not* re-judged is the environment, and nothing of it is handed in again. Before anything is judged the walk refuses a module for every name it declares a second time — a name any namespace of the environment holds, whatever the module declares under it, and a second item under one name — whole, as [`Error::Redeclared`], because a name is one declaration and every pass below files by name. So every declaration a module carries is one this walk judges, or one whose verdict it adopts from a baseline. Nothing reads a length, and nothing requires the environment's units to sit anywhere in particular — which is the difference between an environment and a prefix.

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
mod intrinsic_tests;
#[cfg(test)]
mod kept_call_tests;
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
mod value_tests;
#[cfg(test)]
mod variance_tests;

use {
    super::{
        Adopting, Certifier, CheckedGroup, Error, Filed, Globals, Stated, Totals, Unvisited,
        carried_marks, check_case_counts, check_definition, check_entrypoint, check_induct_decl,
        check_positions, check_rec_group, check_struct_decl, complete, define_as_stated,
        define_member, held_digest, read_digest, recursion_of, state_definition, state_rec_group,
        stated_entrypoint, stated_marks, universe_verdict, unstated_entry,
    },
    curios_analysis::{
        Declarations, PositivityRefusal, definition_applications, group_applications,
        positivity_vectors, variance_vectors,
    },
    curios_common::{Blob, Digest, SyntaxRegistry, grown, part_bytes},
    curios_core::{
        Abroad, Applications, Bound, Build, Cases, Certification, Certified, Changes, Concluded,
        Definition, Definitions, Enter, Entrypoint, Field, Global, Hearing, HeldReads, InductDecl,
        Item, ItemRun, Level, Made, Match, MetavarId, Notation, Places, Polarity, Probe, Program,
        Proj, ReadRecord, ReadTable, Reads, Sharing, StructDecl, Subterm, Term, Totality, Variance,
        Visited, free_locals_of, open_positions_of, open_quality, rewrite_universe_levels,
        universe_metas,
    },
    curios_tracing::profile,
    std::{
        cell::{OnceCell, RefCell},
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        rc::Rc,
    },
};

/// One refusal the certifier reached.
///
/// **Not one per item, and not always an item.** A declaration is judged several ways, so one failing two of them yields two verdicts; and a registry entry is refused under its own name, which is no item of [`Definitions::items`]. A caller counting these against `items.len()` is comparing two different rosters.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Refusal {
    /// What failed: an item, or the registry entry a declaration pass refused — a recursive group is named by its first member, since a group is checked and refused as a unit. `None` is the entrypoint expression, which has no name to export.
    pub name: Option<Global>,
    pub error: Error,
}

impl Refusal {
    /// The refusal as a reader is told it, written by `notation` ([`Error::rendered`]), and, where the declaration was refused at one assignment of the sorts it leaves to its caller, the type `definitions` holds under the verdict's name restated at that assignment.
    pub fn rendered(&self, definitions: &Definitions, notation: &dyn Notation) -> String {
        let stated = match (&self.error, self.name) {
            (Error::AtSorts { .. }, Some(name)) => declared_type(definitions, name),
            _ => None,
        };

        self.error.rendered_stating(stated.as_ref(), notation)
    }

    /// What the refusal is about, as a reader names it, or `None` where it is about no declaration: a declaration by its path, and a witness, which has none a program writes, by the type it is declared at, written by `notation` as the elaborator's refusals name one.
    pub fn named(&self, definitions: &Definitions, notation: &dyn Notation) -> Option<String> {
        let name = self.name?;
        let witness = match name {
            Global::Witness(_) => declared_type(definitions, name),
            Global::Authored(_) => None,
        };

        Some(match witness {
            Some(type_) => format!("the witness of `{}`", notation.term(&type_)),
            None => format!("`{}`", name.faithful()),
        })
    }
}

/// The type `name` is declared at among `definitions`' items.
fn declared_type(definitions: &Definitions, name: Global) -> Option<Term> {
    definitions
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
    /// The module handed in, with what the walk stated of each item it judged or took in place of what the module said (`certifier::stating`): which binders and payloads bind a proof, which names are proofs, and the sort a type-valued definition's value inhabits. An item it did not judge again, adopted or never visited, states what the walk that filed the baseline stated of the baseline's item in its place, under its own binders' names (`certifier::stating::carried_marks`), and every other part of every item is the module's. What a unit stores and erases, so the walk over a later unit reads this one by what this walk stated. For a program, the term it closes with as well, as the walk stated its binders where it checked it.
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

impl Accepted<Definitions> {
    pub fn as_definitions(&self) -> &Definitions {
        &self.module
    }

    /// The module and the record, as a unit holds them apart.
    pub fn into_parts(self) -> (Definitions, Certification) {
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
    definitions: Definitions,
    entrypoint: Option<Entrypoint>,
    /// Whether judging the closing term withdrew a refused arm.
    closing_withdrew: bool,
}

impl Walk {
    /// The walk's answer of its module.
    pub fn module(self) -> Rechecked<Definitions> {
        match self.verdicts.is_empty() {
            true => Rechecked::Accepted(Box::new(Accepted {
                module: self.definitions,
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
                    definitions: self.definitions,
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

/// Re-check `definitions` with the independent certifier, with `globals` already in scope: every item it refuses, rather than only the first, with the record the walk leaves of what it concluded — see [`Rechecked`] — and the walk's own certifier, which holds the unit's definitions as the walk defined them, the units in scope it mounted and the vectors it filed: what the unit's erasure reads through ([`Certifier::read`]).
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
/// `check_definition` and `check_rec_group` both return before their `Certifier::define` step, so a refused item has defined nothing. Running that same define anyway is what keeps this from degenerating into a cascade: every item enters the environment at its declared type with its real body whether or not it checked, so each later item is judged against exactly what it would have been judged against in a fully passing walk.
///
/// Nothing else survives an item. [`Certifier`]'s memos are cleared at every declaration boundary, the pairs its conversion is unfolding are built fresh per comparison, and every binder it opens is retracted on the failing path as well as the succeeding one. So recovery here is exact rather than approximate, and a verdict late in the list is worth as much as the first.
///
/// # What it does not tell you
///
/// The count is per *item*, not per disagreement: an item stops at its own first refusal, so one item with three problems reports one. Good for classifying what is missing, wrong for estimating how much is left.
///
/// # What `globals` buys, and what it does not excuse
///
/// What `globals` holds is read where it stands and never judged again, and a module declaring a name it holds is refused before any of it is judged, whatever it declares under the name. On the compile path that environment is the units in scope, and the faith placed in it is in each unit's *construction*, not in any per-compile claim: a unit is certified by construction, and the prelude build that makes an archive runs this same walk over each root, against the roots before it, and fails the build on any refusal, so an archive that exists is one whose items the certifier accepted. Re-judging them per compile would re-answer a settled question at the cost of walking the whole scope.
///
/// Every judgment is a declaration's own: its item's typing, its classification, its erased positions, and, where it declares registry entries, their sizing, their strict positivity and their variance, each read against what the environment and the declarations judged before it hold. The entrypoint is checked last.
///
/// # Over a baseline
///
/// Handed `over`, the unit is one compiled over an earlier text of itself: the walk is handed the earlier walk's module and record whole and adopts each of its verdicts that still stands, judging every other declaration — see [`Filed`]. Which declarations those are is this walk's to decide, from the reads the earlier one filed, and no caller's. Handed none, every declaration is judged.
pub fn certify_definitions<'s>(
    definitions: &Definitions,
    budget: u64,
    hearing: Option<Rc<Hearing>>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
    syntax: SyntaxRegistry,
) -> (Rechecked<Definitions>, Certifier<'s>) {
    let mut certifier = Certifier::new(budget, syntax);
    certifier.hear(hearing);
    let rechecked =
        refusals_from(&mut certifier, definitions, None, globals, over, alongside).module();

    (rechecked, certifier)
}

/// Judge the items of `definitions` at the places `order` gives, as [`certify_definitions`] judges them, telling `alongside` of each and saying nothing of the module: what a walk run beside another makes ahead of it. `order` is asked for a place once the last is settled, and gives each after the places of what its item reaches.
///
/// **No verdict on the module comes of it**, so none can rest on the order: the walk it runs beside judges every item as the module stores them, and takes what this one leaves by the reads recorded with it. A module refused before any item of it is judged is left to that walk whole.
pub fn certify_ahead(
    definitions: &Definitions,
    budget: u64,
    globals: &Globals<'_>,
    alongside: Alongside<'_>,
    order: &mut dyn Iterator<Item = usize>,
    syntax: SyntaxRegistry,
) {
    let mut certifier = Certifier::new(budget, syntax);
    let visiting = Visiting {
        order: Some(order),
        ..Visiting::default()
    };
    grown(|| {
        verdicts_visiting(
            &mut certifier,
            definitions,
            None,
            globals,
            None,
            alongside,
            visiting,
        )
    });
}

/// [`certify_definitions`] for a program: its module walked as any unit's, and the term it closes with checked against the type it states.
pub fn certify_program<'s>(
    program: &Program,
    budget: u64,
    hearing: Option<Rc<Hearing>>,
    globals: &'s Globals<'s>,
    syntax: SyntaxRegistry,
) -> (Rechecked<Program>, Certifier<'s>) {
    let mut certifier = Certifier::new(budget, syntax);
    certifier.hear(hearing);
    let rechecked = refusals_from(
        &mut certifier,
        &program.definitions,
        Some(&program.entrypoint),
        globals,
        None,
        Alongside::default(),
    )
    .program();

    (rechecked, certifier)
}

fn induct_metavar(declaration: &InductDecl) -> Option<MetavarId> {
    let mut found = None;
    let mut note = |id: MetavarId| {
        found = Some(id);
        true
    };

    if !declaration.arity().any_metavar(&mut note)
        && !declaration.result_sort().any_metavar(&mut note)
    {
        for constructor in declaration.signatures() {
            if constructor.payload().body().any_metavar(&mut note) {
                break;
            }
        }
    }

    found
}

/// [`induct_metavar`] for a `struct` registry entry.
fn struct_metavar(declaration: &StructDecl) -> Option<MetavarId> {
    let mut found = None;
    let mut note = |id: MetavarId| {
        found = Some(id);
        true
    };

    if !declaration.arity.any_metavar(&mut note) {
        declaration.result_sort.any_metavar(&mut note);
    }

    found
}

/// The first unsolved *universe* metavariable one of `value`'s levels holds.
///
/// A level holding one is elaboration residue exactly as a `Metavar` node is, and no judgment refuses it: `Sort::of` reads `Type(?u)` and answers `Type(?u + 1)` without ever asking whether the level is ground, and [`closed`](curios_core::UniverseContext::is_closed) inspects a `UniverseContext`'s *constraints*, never a level sitting inside a term. So this is not a question of which terms the walk reaches; it is the level algebra having no opinion about an unsolved level, which is why the refusal belongs at the boundary rather than inside a judgment.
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
/// It is a soundness rule rather than a tidiness one because of what instantiation does with an out-of-range index: `instantiate_universes` substitutes what the instance supplies and leaves any other index as it stands, so a parameter past the scheme reaches the use site naming the use site's own parameter of that index. That is a capture: `Type.{param 1}` in a one-parameter scheme stays `Type.{param 1}` at the instance `[v]`, a level of the reader's that the scheme never had, and every cumulativity question after that is answered about it.
///
/// Flat: a level names only the parameters of the declaration it stands in, so the bound is that declaration's count wherever the level stands, as `curios-elab`'s `validate_bound_universes` reads it. Metavariables are left to [`universe_residue`] so the two diagnostics stay distinct.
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

/// For each former the item at `place` carries, the first name its domains reach that is declared by that item or by an item reaching it back: what the former is indexed by that does not stand before it.
fn indexed_by_its_cycle(reaching: &Reaching<'_>, place: usize) -> Vec<(Global, Global)> {
    let item = &reaching.definitions.items[place];
    let own = item.declared_names();
    let mut indexed = Vec::new();
    for (name, nominal) in item.nominals() {
        let member = nominal
            .former_domains()
            .into_iter()
            .flat_map(Term::reaches)
            .find(|reached| own.contains(reached) || reaching.reaches_back(reached, place));
        if let Some(member) = member {
            indexed.push((*name, member));
        }
    }

    indexed
}

/// For each entry the item at `place` holds, the first name through which what it holds past its former's domains reads the item's entries: a member it takes apart, builds a case or a literal of or projects off, a case of the item it names, or a declaration of another item that reads one of those entries or reaches one that does. A member's former is no read of it: inside its item a member is its signature, and a declaration that names only formers reads nothing the item is making.
///
/// Every read of a member's entry while its item is judged is one of these: a node of the term judged, or a node of a declaration that term reaches, through the names that reach it.
fn reads_its_cycle(reaching: &Reaching<'_>, place: usize) -> Vec<(Global, Global)> {
    let item = &reaching.definitions.items[place];
    let entries = Entries::of(item);
    let mut clean = HashSet::new();
    let mut reading = Vec::new();
    for (name, nominal) in item.nominals() {
        let through = nominal.held_terms().into_iter().find_map(|term| {
            let read = Read::of(term);

            entries
                .first_read(&read)
                .or_else(|| reaching.read_through(&read.names, place, &entries, &mut clean))
        });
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

/// What a term, or every term of an item, reads of the declarations it names: those whose registry entry it reads ([`entry_reads`]), and every one it names.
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

/// What the items of one module reach of one another, each read once and where a clause asks it: the place of the item that declares each name, and what each item reads and the places of the items it names a declaration of.
struct Reaching<'d> {
    definitions: &'d Definitions,
    places: OnceCell<HashMap<Global, usize>>,
    reached: RefCell<HashMap<usize, Rc<Reached>>>,
}

/// What the terms and registry entries of one item read ([`Read`]), and the places of the items it names a declaration of.
struct Reached {
    read: Read,
    places: BTreeSet<usize>,
}

impl<'d> Reaching<'d> {
    fn over(definitions: &'d Definitions) -> Self {
        Self {
            definitions,
            places: OnceCell::new(),
            reached: RefCell::new(HashMap::new()),
        }
    }

    /// The place of the item that declares `name`, where the module declares it.
    fn place(&self, name: &Global) -> Option<usize> {
        self.places
            .get_or_init(|| place_of(self.definitions))
            .get(name)
            .copied()
    }

    /// What the item at `place` reads, through what its terms and registry entries name.
    fn reached(&self, place: usize) -> Rc<Reached> {
        if let Some(reached) = self.reached.borrow().get(&place) {
            return Rc::clone(reached);
        }
        let item = &self.definitions.items[place];
        let mut entries = BTreeSet::new();
        item.each_term(|term| entries.extend(entry_reads(term)));
        let names = item.reaches();
        let places = names
            .iter()
            .filter_map(|name| self.place(name))
            .collect::<BTreeSet<_>>();
        let reached = Rc::new(Reached {
            read: Read { entries, names },
            places,
        });
        self.reached.borrow_mut().insert(place, Rc::clone(&reached));

        reached
    }

    /// Whether `name` is declared by an item that reaches the item at `target`.
    fn reaches_back(&self, name: &Global, target: usize) -> bool {
        let Some(from) = self.place(name) else {
            return false;
        };
        let mut seen = HashSet::from([from]);
        let mut stack = vec![from];
        while let Some(at) = stack.pop() {
            for &next in &self.reached(at).places {
                if next == target {
                    return true;
                }
                if seen.insert(next) {
                    stack.push(next);
                }
            }
        }

        false
    }

    /// The first of `names`, which a term of the item at `target` names, declared by another item that reads one of `entries`, the target's, or reaches an item that does through items other than the target. `clean` holds the items known to reach none such, which a search that finds none adds to, so a module's items are searched once a target.
    fn read_through(
        &self,
        names: &BTreeSet<Global>,
        target: usize,
        entries: &Entries,
        clean: &mut HashSet<usize>,
    ) -> Option<Global> {
        names
            .iter()
            .find(|name| {
                let Some(from) = self.place(name) else {
                    return false;
                };
                if from == target || clean.contains(&from) {
                    return false;
                }
                let mut seen = HashSet::from([from]);
                let mut stack = vec![from];
                while let Some(at) = stack.pop() {
                    let reached = self.reached(at);
                    if entries.first_read(&reached.read).is_some() {
                        return true;
                    }
                    for &next in &reached.places {
                        if next != target && !clean.contains(&next) && seen.insert(next) {
                            stack.push(next);
                        }
                    }
                }
                clean.extend(seen);

                false
            })
            .copied()
    }
}

/// The place of the item that declares each name of the module.
fn place_of(definitions: &Definitions) -> HashMap<Global, usize> {
    definitions
        .items
        .places()
        .flat_map(|place| {
            definitions
                .items
                .names(place)
                .into_iter()
                .map(move |name| (name, place))
        })
        .collect()
}

/// Every kind of elaboration residue an `induct` registry entry can carry.
fn induct_residue(declaration: &InductDecl) -> Option<Error> {
    let sorts = declaration.universe_context().quality_count;
    induct_metavar(declaration)
        .map(|id| Error::NotCore(Term::hole(id)))
        .or_else(|| universe_residue(declaration.arity(), sorts))
        .or_else(|| universe_residue(declaration.result_sort(), sorts))
        .or_else(|| {
            declaration
                .signatures()
                .find_map(|constructor| universe_residue(constructor.payload(), sorts))
        })
        .or_else(|| {
            let count = declaration.universe_context().parameter_count;
            universe_escape(declaration.arity(), count)
                .or_else(|| universe_escape(declaration.result_sort(), count))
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
    struct_metavar(declaration)
        .map(|id| Error::NotCore(Term::hole(id)))
        .or_else(|| universe_residue(&declaration.arity, sorts))
        .or_else(|| universe_residue(&declaration.result_sort, sorts))
        .or_else(|| {
            let count = declaration.universe_context.parameter_count;
            universe_escape(&declaration.arity, count)
                .or_else(|| universe_escape(&declaration.result_sort, count))
        })
}

/// Every name `definitions` declares a second time, each refused once, before anything of the module is judged.
///
/// **A name is one declaration.** The walk defines a name once, the certifier's environment holds one entry under it, and every analysis over the declaration set files a declaration under its name. A second declaration under a name is therefore never one more thing to judge: written over the first it changes what an accepted declaration states, and declaring a second nominal under it leaves one of the two unanalysed. So a module is refused for a name an earlier item or member declares and for a name a unit of `globals` declares; an entry is held by its former, so a name under two entries is a name under two items.
///
/// **Whatever it declares under a held name.** What the environment holds was judged by the walk that built it and is read where it stands, so a module has no reason to carry one of its declarations, and one that does is refused as any other redeclaration is: no comparison decides that two declarations under one name are one.
///
/// **Refused whole.** A module that redeclares offers the rest of itself no environment to be judged in, so nothing of it is: the verdicts handed back are its redeclarations and nothing else, each naming its declaration, a group by its first member as everywhere.
fn redeclarations(definitions: &Definitions, globals: &Globals) -> Vec<Refusal> {
    profile!("redeclarations");
    let mut refused: BTreeSet<Global> = BTreeSet::new();
    let mut redeclared = Vec::new();
    let mut refuse = |name: &Global| {
        if refused.insert(*name) {
            redeclared.push(Refusal {
                name: Some(*name),
                error: Error::Redeclared(*name),
            });
        }
    };

    let mut declared: HashSet<Global> = HashSet::new();
    for item in &definitions.items {
        let names = item.declared_names();
        let Some(first) = names.first().copied() else {
            continue;
        };
        if let Some(name) = names.iter().copied().find(|name| !declared.insert(*name)) {
            refuse(&name);
            continue;
        }
        if names.iter().any(|name| globals.in_scope(name)) {
            refuse(&first);
        }
    }

    redeclared
}

/// The entries of one kind a module declares, under the names `among` holds, in key order.
fn entries_among<'a, D>(
    registry: &'a BTreeMap<Global, D>,
    among: &'a BTreeSet<Global>,
) -> impl Iterator<Item = (&'a Global, &'a D)> {
    registry.iter().filter(|(name, _)| among.contains(*name))
}

pub fn refusals_from<'s>(
    certifier: &mut Certifier<'s>,
    definitions: &Definitions,
    entry: Option<&Entrypoint>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
) -> Walk {
    grown(|| verdicts_within(certifier, definitions, entry, globals, over, alongside))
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
    /// Who holds records of judgments of an item made elsewhere, by its identity ([`ItemRun::identity`]), each a member of a run ([`ReadTable`]): a cabinet, and the walks run beside this one ([`certify_ahead`]), each asked in turn until one holds a verdict that stands. A declaration the walk would judge takes a verdict from one where every part it read digests as it did, by the certifier's own digest ([`complete`]).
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

/// The walk: `definitions`' items, then — for a program — the term `entry` closes it with. Over a baseline, the walk visits the items whose terms or registry entries are not the baseline's and the declarations whose filed reads could reach them ([`Changed`]): it judges the first, and of the others adopts each verdict that stands in its turn and judges the rest ([`Filed`]); every other declaration is the baseline's, read where the baseline holds it once the walk has passed it, as a walk that adopted it there would read it.
fn verdicts_within<'s>(
    certifier: &mut Certifier<'s>,
    definitions: &Definitions,
    entry: Option<&Entrypoint>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
) -> Walk {
    profile!(VERDICTS_WITHIN);
    // Whether each part the baseline's walk read of a unit that moved is the part in scope now: asked once, a part being read by every declaration that names it.
    let abroad = RefCell::new(HashMap::<(Global, bool), bool>::new());
    let changed = over.map(|over| Changed::of(definitions, globals, over, &abroad));
    let visiting = Visiting {
        changed,
        abroad,
        order: None,
    };

    verdicts_visiting(
        certifier,
        definitions,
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
    certifier: &mut Certifier<'s>,
    definitions: &Definitions,
    entry: Option<&Entrypoint>,
    globals: &'s Globals<'s>,
    over: Option<CertifiedBaseline<'s>>,
    alongside: Alongside<'_>,
    visiting: Visiting<'_>,
) -> Walk {
    let Visiting {
        changed,
        abroad,
        order,
    } = visiting;
    // A module that declares a name twice, its environment's among them, is refused here, whole, before anything of it is judged. Over a baseline every item is asked only where an item it changed may have declared a held name.
    if changed.as_ref().is_none_or(|changed| changed.redeclares) {
        let redeclared = redeclarations(definitions, globals);
        if !redeclared.is_empty() {
            return Walk {
                verdicts: redeclared,
                certification: Certification::default(),
                definitions: definitions.clone(),
                entrypoint: entry.cloned(),
                closing_withdrew: false,
            };
        }
    }
    let mut verdicts = Vec::new();

    // The items the walk visits, by place, in the order the module stores them: every item, where it walks over no baseline.
    let walk = match &changed {
        Some(changed) => changed.visited.places().collect::<Vec<_>>(),
        None => definitions.items.places().collect(),
    };
    let visited = changed.as_ref().map(|changed| {
        changed
            .visited
            .names(&definitions.items)
            .collect::<HashSet<_>>()
    });
    // Whether the walk holds the terms of the item at a place to the rules a declaration's own terms decide — its universe contexts, the levels and binders it mentions, elaboration's residue: every item's over no baseline, and over one the items whose terms are not the baseline's, the walk that filed the baseline having held its own to them.
    let own_terms = |place: &usize| {
        changed
            .as_ref()
            .is_none_or(|changed| changed.items.contains(place))
    };
    let judged_items = || {
        walk.iter()
            .filter(|place| own_terms(place))
            .map(|place| &definitions.items[*place])
    };
    let mut adopting = over.map(|over| Adopting::over(over.baseline));
    // The registry entries the visited items hold, each under the name that declares it, and those whose terms the walk holds to their rules.
    let (mut inducts, mut structs) = (BTreeMap::new(), BTreeMap::new());
    let mut checked = BTreeSet::new();
    for place in &walk {
        for (name, nominal) in definitions.items[*place].nominals() {
            if let Some(declaration) = nominal.inductive() {
                inducts.insert(*name, declaration);
            }
            if let Some(record) = nominal.record() {
                structs.insert(*name, record);
            }
            if own_terms(place) {
                checked.insert(*name);
            }
        }
    }

    // A case whose counts are not its family's is refused here, whole, as a redeclaration is: every reader of a case opens its parameters at the family's, the family's own positivity and an arm judged before it among them, so no judgment of the module may run first.
    let miscounted = entries_among(&inducts, &checked)
        .filter_map(|(name, declaration)| {
            check_case_counts(declaration).err().map(|error| Refusal {
                name: Some(*name),
                error,
            })
        })
        .collect::<Vec<_>>();
    if !miscounted.is_empty() {
        return Walk {
            verdicts: miscounted,
            certification: Certification::default(),
            definitions: definitions.clone(),
            entrypoint: entry.cloned(),
            closing_withdrew: false,
        };
    }

    // The environment is the certifier's starting scope, not something consulted beside it: an item already in scope stands exactly as a refused item does — at its declared type, with its real body — so every judged item downstream sees what a walk that judged everything would have shown it. A baseline is beneath the walk as the scope is, answering for the declarations whose verdict the walk adopts, and for every declaration it does not visit once it has passed it.
    certifier.seed(globals);
    if let (Some(over), Some(visited)) = (over, visited) {
        certifier.over(over.baseline, Unvisited::new(over.places, visited));
    }

    // The certifier mints its binders from zero, so a free local in a term it judges is one it could mint again while comparing under a telescope or eta-contracting — a capture, after which the judgment sees a bound variable and never an unbound one. So a local is refused here, at the boundary, over every position a term can sit in but those of the declarations the baseline holds term for term, which the walk that filed the baseline held to this rule.
    for (owner, local) in free_locals_of(judged_items()) {
        verdicts.push(Refusal {
            name: owner,
            error: Error::Unbound(local),
        });
    }
    // A bound variable no scope binds is refused over the same positions, and no judgment could take the refusal instead: `Mentions` answers nothing for one, so a rule could read it only as the variable it is not — `infer`'s refuses it, and every reader past it answers as for a term it cannot type — and the index denotes whatever the depth it is read at gives it, so what a rule would judge is not what the module carries.
    for (owner, reach) in open_positions_of(judged_items()) {
        verdicts.push(Refusal {
            name: owner,
            error: Error::NotClosed { reach },
        });
    }
    if let Some(entry) = entry {
        for local in entry.free_locals() {
            verdicts.push(Refusal {
                name: None,
                error: Error::Unbound(local),
            });
        }
        let reach = entry.reach();
        if reach != 0 {
            verdicts.push(Refusal {
                name: None,
                error: Error::NotClosed { reach },
            });
        }
    }

    // Every universe context this walk will assume, decided before any of it is assumed. An unsatisfiable set makes `entails` answer anything, so a later refusal would be reported against whichever item happened to ask a level question first rather than against the declaration that carries the contradiction.
    let contexts = entries_among(&inducts, &checked)
        .map(|(name, declaration)| (*name, declaration.universe_context()))
        .chain(
            entries_among(&structs, &checked)
                .map(|(name, declaration)| (*name, &declaration.universe_context)),
        )
        .collect::<Vec<_>>();
    for (name, context) in contexts {
        if let Some(error) = universe_verdict(context) {
            verdicts.push(Refusal {
                name: Some(name),
                error,
            });
        }
    }
    for item in judged_items() {
        for definition in item.definitions() {
            if let Some(error) = universe_verdict(&definition.universe_context) {
                verdicts.push(Refusal {
                    name: Some(definition.name),
                    error,
                });
            }
        }
    }

    // The declarations refused below for residue or for a universe nothing binds, which the walk judges no further: statement and judgment read a declaration at each assignment of its own sorts and at its own levels, which only one that names none past them can be read at (`instantiate_qualities`).
    let mut residual = BTreeSet::<Global>::new();
    // A registry entry is data; what it declares — a literal result sort, sized constructors, and each index target typed against the arity at the constructor's own parameters — is `check_induct_decl`'s to check, below. `infer` and `convert` refuse an elaboration-only node wherever a judgment meets one; this is the boundary pass that decides the same thing for the positions no judgment visits, so that "no unsolved metavariable survives" is this walk's own verdict rather than the elaborator's word.
    for (name, declaration) in entries_among(&inducts, &checked) {
        if let Some(error) = induct_residue(declaration) {
            verdicts.push(Refusal {
                name: Some(*name),
                error,
            });
            residual.insert(*name);
        }
    }
    for (name, declaration) in entries_among(&structs, &checked) {
        if let Some(error) = struct_residue(declaration) {
            verdicts.push(Refusal {
                name: Some(*name),
                error,
            });
            residual.insert(*name);
        }
    }
    // A former's domains, a family's parameters and indices and a record's or a concept's parameters, name no declaration that reaches it back, itself included: positivity walks no index binder type, which is sound only because nothing a declaration's own cycle declares is in scope there, and a family indexed by a family that holds it is induction-induction, which no decision admits. Over a baseline every item the walk visits is asked, adopted or judged: whether a former's domains name a declaration that reaches it back turns on what the items around it hold, so a step that makes an unchanged family's index hold it moves the answer and not the family's terms.
    let reaching = Reaching::over(definitions);
    for place in walk.iter().copied() {
        for (name, member) in indexed_by_its_cycle(&reaching, place) {
            verdicts.push(Refusal {
                name: Some(name),
                error: Error::IndexedByItsGroup { member },
            });
        }
    }
    // What an entry holds past those domains, a case's payload and targets and a record's or a concept's fields, reads no entry of its own item: inside its item a member is its signature, and the item's entries are in the registry while it is judged, so a read of one there, or through a declaration that reads one, would read what the item is still making.
    for place in walk.iter().copied() {
        for (name, through) in reads_its_cycle(&reaching, place) {
            verdicts.push(Refusal {
                name: Some(name),
                error: Error::ReadsItsGroup { through },
            });
        }
    }
    // An item's own terms are walked, so a `Metavar` node in one is refused where a judgment meets it. A level is not: the walk types `Type(?u)` without objecting, so the same boundary decides it here.
    for item in judged_items() {
        for definition in item.definitions() {
            let count = definition.universe_context.parameter_count;
            let sorts = definition.universe_context.quality_count;
            if let Some(error) = universe_residue(&definition.type_, sorts)
                .or_else(|| universe_residue(&definition.body, sorts))
                .or_else(|| universe_escape(&definition.type_, count))
                .or_else(|| universe_escape(&definition.body, count))
            {
                verdicts.push(Refusal {
                    name: Some(definition.name),
                    error,
                });
                residual.insert(definition.name);
            }
        }
    }
    // The module's own entry stands under no scheme, so every parameter index in it escapes, and every sort it states is one.
    if let Some(entry) = entry
        && let Some(error) = entry
            .type_
            .as_ref()
            .and_then(|type_| universe_residue(type_, 0))
            .or_else(|| universe_residue(&entry.body, 0))
            .or_else(|| {
                entry
                    .type_
                    .as_ref()
                    .and_then(|type_| universe_escape(type_, 0))
            })
            .or_else(|| universe_escape(&entry.body, 0))
    {
        verdicts.push(Refusal { name: None, error });
    }

    // The record of each name the walk judged, built at the end of the item that settled it from what that item concluded and read, so it holds that judgment's reads alone.
    let mut certified: BTreeMap<Global, Certified> = BTreeMap::new();
    certifier.take_reads();
    // The definitions not known to terminate, as the walk comes to know them: the environment's, then each item's as it is judged.
    let mut totals = Totals::seeded(globals);
    // The vector the walk filed for each registry entry it accepted.
    let mut polarities: BTreeMap<Global, Vec<Polarity>> = BTreeMap::new();
    let mut variances: BTreeMap<Global, Vec<Variance>> = BTreeMap::new();
    // How each definition the walk settled applies its parameters, where it applies one every use of which is seen.
    let mut applications: BTreeMap<Global, Applications> = BTreeMap::new();
    // The records the walk took a verdict from, of a cabinet, by the name each was filed under.
    let mut taken = BTreeMap::<Global, HeldReads>::new();
    // The names of the declarations the walk has settled, judged or adopted: what a record a cabinet holds may be held to.
    let mut settled = BTreeSet::<Global>::new();
    // Where the module holds each name, for the digest of a part of it: asked for by a verdict taken or told of, and by nothing else.
    let own_places = OnceCell::new();
    let places = || match over {
        Some(over) => over.places,
        None => own_places.get_or_init(|| Places::of(definitions)),
    };
    // What each part read of a declaration settled digests as, which nothing settled after it changes.
    let parts = RefCell::new(HashMap::new());
    // What the walk has yet to tell of, where anybody may listen.
    let mut telling = alongside.settling.map(|settling| {
        let own = walk.iter().copied().filter(own_terms);

        Telling::new(settling, own, over, &abroad)
    });
    // The module as the walk states it, settled item by item: an item it judges or takes as it states it, and every other as the baseline's walk stated it. An item of the baseline's the elaborator made again arrives saying what the elaborator stated, so it takes what that walk stated of the item the baseline holds in its place, keeping its own names and places (`certifier::stating`). It is what the walk digests a declaration of its own unit by, so a read is told by what this certifier stated and never by what a module arriving says.
    let mut stated = definitions.clone();
    if let (Some(over), Some(changed)) = (over, &changed) {
        for place in changed.touched.difference(&changed.items) {
            let item = &definitions.items[*place];
            if let Some(held) = held_item(over.baseline, item) {
                put(&mut stated, *place, carried_marks(item, held));
            }
        }
    }

    // The items as the module stores them, which is every item after the items it reaches where the module was made by the elaborator (`Definitions::ordered`). The walk sorts nothing: an item that names one stored after it finds the name unbound, and a family it stores in one accepted after it finds no vector filed, each of which refuses.
    let mut order: Box<dyn Iterator<Item = usize> + '_> = match order {
        // What is refused of the module before any item of it is judged is for the walk this one runs beside to say.
        Some(_) if !verdicts.is_empty() => Box::new(std::iter::empty()),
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
                telling.come_to(definitions, place, settled, over, adopting.as_ref());
            }
            if telling.listened() {
                let now = Settled {
                    definitions,
                    stated: &stated,
                    places: places(),
                    baseline: over.map(|over| over.baseline),
                    settled: &settled,
                    totals: &totals,
                    polarities: &polarities,
                    variances: &variances,
                    applications: &applications,
                    parts: &parts,
                };
                telling.tell(globals, certifier, &now, &certified, &taken);
            }
        }
        let Some(place) = order.next() else {
            break;
        };
        last = Some((place, verdicts.len()));
        let item = &definitions.items[place];
        let item_name = item.declared_names().first().copied();
        certifier.at(place);
        certifier.judging(item.declared_names());
        // The nominal registry as the walk reaches each item, as a definition's name is bound: an item is stored after every declaration it reaches (`Definitions::ordered`), so an entry stands before any item that reads it is judged, and one stored ahead of the family or record it reads finds no entry. The environment refuses a name it holds, which the refusal before the walk rules out for every write it makes; a refusal is reported all the same, being the one thing a walk makes of a write it cannot perform. Over a baseline the entries of the declarations the walk does not visit are the baseline's, which answers for each once the walk has passed it.
        // Each family stating no payload a proof, until its item is judged and states its own (`certifier::stating`): the walk reads nothing a module says of a mark.
        for name in item.declared_names() {
            if let Some(declaration) = inducts.get(&name)
                && let Err(error) = certifier.declare_induct(&name, &unstated_entry(declaration))
            {
                verdicts.push(Refusal {
                    name: Some(name),
                    error,
                });
            }
            if let Some(declaration) = structs.get(&name)
                && let Err(error) = certifier.declare_struct(&name, declaration)
            {
                verdicts.push(Refusal {
                    name: Some(name),
                    error,
                });
            }
        }

        // A declaration whose terms are the baseline's and whose every recorded read stands takes the baseline's verdict, and stands as the walk leaves any item it does not judge. A read of a declaration the walk does not visit stands where the walk has passed it.
        if let Some(adopting) = &mut adopting
            && !own_terms(&place)
            && let Some(totalities) = adopting.adopts(item, |name, body| {
                certifier.passed(name)
                    || read_stands(globals, adopting.baseline(), &abroad, name, body)
            })
        {
            let adopted = adopt(certifier, adopting.baseline(), item, &totalities);
            verdicts.extend(adopted.refusals);
            for (name, totality) in adopted.totalities {
                totals.adopt(name, totality);
            }
            for (name, vector) in adopted.vectors {
                polarities.insert(name, vector);
            }
            for (name, vector) in adopted.variances {
                variances.insert(name, vector);
            }
            for name in item.declared_names() {
                if let Some(applied) = adopting.baseline().applications(&name) {
                    certifier.file_applications(&name, applied.clone());
                    applications.insert(name, applied.clone());
                }
            }
            adopting.adopted(item);
            // Its families stand as the baseline's walk stated them, as the item does.
            for (name, declaration) in carried(&stated.items[place]).0 {
                certifier.restate_induct(&name, &declaration);
            }
            settled.extend(item.declared_names());
            continue;
        }

        // A declaration the walk would judge takes the verdict of a record held of the item, where every part the record read digests as it did and the walk can state the item again on its budget.
        if !alongside.records.is_empty()
            && let Some(records) = {
                let now = Settled {
                    definitions,
                    stated: &stated,
                    places: places(),
                    baseline: over.map(|over| over.baseline),
                    settled: &settled,
                    totals: &totals,
                    polarities: &polarities,
                    variances: &variances,
                    applications: &applications,
                    parts: &parts,
                };
                stored(alongside.records, globals, certifier, &now, place, item)
            }
            && let Some((taken_item, refusals)) = take(certifier, item, &records)
        {
            verdicts.extend(refusals);
            put(&mut stated, place, taken_item);
            for (name, record) in records {
                let made = record.made().expect("a record taken is complete");
                totals.adopt(name, made.totality);
                if !made.applications.states_nothing() {
                    certifier.file_applications(&name, made.applications.clone());
                    applications.insert(name, made.applications.clone());
                }
                if let Some((vector, variance)) = made.vectors.clone() {
                    certifier.file_polarities(&name, vector.clone());
                    certifier.file_variances(&name, variance.clone());
                    polarities.insert(name, vector);
                    variances.insert(name, variance);
                }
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
                adopting.judged((&stated, places()), item, |name| {
                    (
                        totals.totality(certifier, name),
                        polarities.get(name).map(Vec::as_slice),
                        variances.get(name).map(Vec::as_slice),
                        applications.get(name),
                    )
                });
            }
            settled.extend(item.declared_names());
            continue;
        }

        // One span per judged item, grouped as the elaborator's `declaration` span is, so an item's cost in the certifier is read beside its cost in the elaborator by the same key.
        profile!(CERTIFY_DECLARATION, group = &item.keyed());

        // What the item mentions outside itself, each declaration read for its verdict before the item is judged: one that mentions a name nothing answers for is refused here, and one the boundary refused above for residue or a universe nothing binds is judged no further. Either is recorded as unknown and never enters the environment.
        let own = item.declared_names();
        let outside = match own.iter().any(|name| residual.contains(name)) {
            true => None,
            false => {
                let mut mentioned = BTreeSet::new();
                item.each_term(|term| mentioned.extend(term.mentions().declarations().copied()));
                match totals.outside(certifier, &mentioned, &own) {
                    Ok(outside) => Some(outside),
                    Err(error) => {
                        verdicts.push(Refusal {
                            name: item_name,
                            error,
                        });
                        None
                    }
                }
            }
        };
        let Some(outside) = outside else {
            totals.refused(item);
            // What reading the verdicts it mentions read, and no application stated, since nothing of it is judged.
            let reads = certifier.take_reads();
            for name in &own {
                certified.insert(
                    *name,
                    Certified {
                        totality: totals.totality(certifier, name),
                        applications: Applications::default(),
                        withdrew: false,
                        reads: reads.clone(),
                    },
                );
            }
            settled.extend(own);
            continue;
        };

        // What the walk states of the item's binders and of its families' payloads, before the closed machine runs on any of its terms; its families are held as stated from here on.
        certifier.restore_budget();
        let refusals = verdicts.len();
        let withdrawn = certifier.withdrawn_arms();
        let marked = stated_marks(certifier, item);
        for (name, declaration) in carried(&marked).0 {
            certifier.restate_induct(&name, &declaration);
        }

        // How each name the item declares beside its constructors applies its parameters, stated where its judgment reads it: a former and a refused definition state nothing.
        let (item, unfounded, mut applied) = match marked {
            Item::Let(definition) => {
                let outcome = check_definition(
                    certifier,
                    &definition.name,
                    &definition.kind,
                    &definition.type_,
                    &definition.body,
                    &definition.universe_context,
                );

                let (proof, value_sort, applied) = match outcome {
                    Ok(Stated { proof, value_sort }) => {
                        // How it applies its parameters, read off the body as checked, within the item's judgment, as a group's members are: a body that states nothing of any, or a reading that fails, leaves it stating nothing, and a budget that runs out refuses the definition for it.
                        let applied =
                            match definition_applications(certifier, &definition.body).probed() {
                                Ok(Some(Some(applied))) => {
                                    certifier.file_applications(&definition.name, applied.clone());
                                    applications.insert(definition.name, applied.clone());
                                    applied
                                }
                                Ok(Some(None) | None) => Applications::default(),
                                Err(error) => {
                                    verdicts.push(Refusal {
                                        name: Some(definition.name),
                                        error,
                                    });
                                    Applications::default()
                                }
                            };
                        (proof, value_sort, applied)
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

                        (false, None, Applications::default())
                    }
                };

                let applied = vec![(definition.name, applied)];
                let item = Item::Let(Box::new(Definition {
                    proof,
                    value_sort,
                    ..*definition
                }));

                (item, false, applied)
            }
            Item::Rec(mut rec) => {
                let members = rec
                    .exports()
                    .iter()
                    .map(|definition| (definition.name, &definition.kind))
                    .collect::<Vec<_>>();
                let universes = rec.universe_context().clone();

                let (proofs, applied, unfounded) =
                    match check_rec_group(certifier, &members, rec.group(), &universes) {
                        Ok(CheckedGroup { proofs, unfounded }) => {
                            // How each member applies its parameters, read off the group as checked, within the item's judgment: what it reads is the item's. A reading that fails leaves the group summarizing nothing, which grades a call through it as no summary does, and a budget that runs out refuses the group for it.
                            // One that does not descend states nothing: the value it stands on may apply a parameter its text never does.
                            let read = match unfounded {
                                true => Ok(None),
                                false => group_applications(certifier, rec.group()).probed(),
                            };
                            let applied = match read {
                                Ok(Some(applied)) => applied,
                                Ok(None) => vec![Applications::default(); members.len()],
                                Err(error) => {
                                    verdicts.push(Refusal {
                                        name: item_name,
                                        error,
                                    });
                                    vec![Applications::default(); members.len()]
                                }
                            };
                            for ((name, _), applied) in members.iter().zip(&applied) {
                                if !applied.states_nothing() {
                                    certifier.file_applications(name, applied.clone());
                                    applications.insert(*name, applied.clone());
                                }
                            }
                            (proofs, applied, unfounded)
                        }
                        Err(error) => {
                            verdicts.push(Refusal {
                                name: item_name,
                                error,
                            });
                            // A group whose check refused reached no verdict the walk could vouch for, and is taken as not known to terminate, as an item refused before it is judged is (`Totals::refused`): each export is the member it names, with no value.
                            let unfounded = true;
                            let recursion = recursion_of(&members, rec.group());
                            for member in 0..members.len() {
                                if let Err(error) = define_member(
                                    certifier, &recursion, member, unfounded, &universes,
                                ) {
                                    verdicts.push(Refusal {
                                        name: item_name,
                                        error,
                                    });
                                }
                            }

                            (
                                vec![false; members.len()],
                                vec![Applications::default(); members.len()],
                                unfounded,
                            )
                        }
                    };
                let applied = members
                    .iter()
                    .zip(applied)
                    .map(|((name, _), applied)| (*name, applied))
                    .collect::<Vec<_>>();
                for (definition, proof) in rec.exports_mut().iter_mut().zip(proofs) {
                    definition.proof = proof;
                }

                (Item::Rec(rec), unfounded, applied)
            }
            // A nominal declaration defines nothing to judge: each former is made of its entry, which is judged below, and defined as made ahead of the entries that may name it.
            Item::Nominal(nominals) => {
                let item = Item::Nominal(nominals);
                let mut applied = Vec::new();
                let formers = item.formers();
                verdicts.extend(define_made(certifier, &formers, item_name));
                for former in formers {
                    applied.push((former.name, Applications::default()));
                }

                (item, false, applied)
            }
        };
        let item = &item;

        // The item's classification, what it reaches outside itself read before it was judged, so the set its positions are read against below is closed where they are read.
        totals.classify(item, &outside, unfounded, false);

        // What the item's judgment read, its classification's reading of what it mentions among it.
        let mut read = certifier.take_reads();

        // The registry entries the item holds, accepted with it: an item follows every name its entries' telescopes mention, so each is defined by now.
        let (carried_inducts, carried_structs) = carried(item);
        let accepted = accept(
            certifier,
            &carried_inducts,
            &carried_structs,
            &mut verdicts,
            &mut polarities,
            &mut variances,
        );

        // A family's constructors are names the item declares beside its definitions, each defined as its family's entry makes it, once the entry it is made of is accepted: nothing judges one apart from that entry.
        let constructors = item.constructors();
        verdicts.extend(define_made(certifier, &constructors, item_name));
        for constructor in constructors {
            applied.push((constructor.name, Applications::default()));
        }

        // Type totality and proof totality over every position the item's judgment recorded, its entries' typings among them, so each is refused under the item that declares it rather than under the next one judged. An entry's positions reach only names declared before it, each classified by now.
        let mut drained = certifier.take_checked();
        if let Some(error) = drained.failure.take() {
            verdicts.push(Refusal {
                name: item_name,
                error,
            });
        }
        // A refused judgment stands by its refusal alone, as the elaborator settles obligations only for an item it published: what its walk recorded was taken back where `tried` held it and left half-built where a refusal stopped it.
        if verdicts.len() == refusals
            && let Err(error) = {
                let mut stand = Ok(());
                item.each_term(|term| {
                    if stand.is_ok() {
                        stand = entries_stand(certifier, term);
                    }
                });
                stand
            }
            .and_then(|()| check_positions(certifier, &drained, &totals, &item.declared_names()))
        {
            verdicts.push(Refusal {
                name: item_name,
                error,
            });
        }
        // A refused item vouches for no proof of its own, so what names one is told of it as of any definition.
        if verdicts.len() > refusals {
            totals.classify(item, &outside, unfounded, true);
        }
        // What reading a proof as reduced unfolded is read by the item, as what its judgment unfolded is.
        read.extend(certifier.take_reads());
        // Whether the item's judgment withdrew a refused arm, of a member or of any reading beside it: a reader of the item asks its arms where it did.
        let withdrew = certifier.withdrawn_arms() > withdrawn;

        // Each name's record, of what the item concluded and read: a group is judged as one item, so each of its members read what the group did, and a former read what accepting its entry did besides.
        for (name, applications) in applied {
            let mut reads = read.clone();
            if carried_inducts.contains_key(&name) || carried_structs.contains_key(&name) {
                reads.extend(accepted.clone());
            }
            certified.insert(
                name,
                Certified {
                    totality: totals.totality(certifier, &name),
                    applications,
                    withdrew,
                    reads,
                },
            );
        }

        // How the item came out against the baseline's, for the declarations that read it.
        put(&mut stated, place, item.clone());
        if let Some(adopting) = &mut adopting {
            adopting.judged((&stated, places()), item, |name| {
                (
                    totals.totality(certifier, name),
                    polarities.get(name).map(Vec::as_slice),
                    variances.get(name).map(Vec::as_slice),
                    applications.get(name),
                )
            });
        }
        settled.extend(item.declared_names());
    }
    // Past every item: the entry reads them all, and declares none of them.
    certifier.at(usize::MAX);
    certifier.judging(Vec::new());

    // A unit with no entrypoint has nothing here to judge — being the entry is what having one *means*, and a scope unit is not it.
    certifier.restore_budget();
    let refusals = verdicts.len();
    let withdrawn = certifier.withdrawn_arms();
    let entry = entry.map(|entry| stated_entrypoint(certifier, entry));
    if let Some(entry) = &entry {
        // What the entry mentions is read as an item's is, before it is judged.
        let mut mentioned = BTreeSet::new();
        for term in [Some(&entry.body), entry.type_.as_ref()]
            .into_iter()
            .flatten()
        {
            mentioned.extend(term.mentions().declarations().copied());
        }
        let checked = totals
            .outside(certifier, &mentioned, &[])
            .and_then(|_| match &entry.type_ {
                Some(type_) => check_entrypoint(certifier, &entry.body, type_),
                None => Err(Error::UntypedEntry),
            });
        if let Err(error) = checked {
            verdicts.push(Refusal { name: None, error });
        }
    }

    // The entrypoint is no definition, and nothing reads what it read: a later unit never names it.
    certifier.take_reads();
    let mut drained = certifier.take_checked();
    if let Some(error) = drained.failure.take() {
        verdicts.push(Refusal { name: None, error });
    }
    if verdicts.len() == refusals
        && let Err(error) = entry
            .iter()
            .flat_map(|entry| [Some(&entry.body), entry.type_.as_ref()])
            .flatten()
            .try_for_each(|term| entries_stand(certifier, term))
            .and_then(|()| check_positions(certifier, &drained, &totals, &[]))
    {
        verdicts.push(Refusal { name: None, error });
    }

    let certification = match over.zip(changed) {
        Some((over, changed)) => revised(
            globals,
            over.baseline,
            &changed,
            Judged {
                certified: &certified,
                taken: &taken,
                polarities: &polarities,
                variances: &variances,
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
            Certification::of(certified, polarities, variances, read_abroad)
        }
    };

    Walk {
        verdicts,
        certification,
        definitions: stated,
        entrypoint: entry,
        closing_withdrew: certifier.withdrawn_arms() > withdrawn,
    }
}

/// What a walk over a baseline concluded of the declarations it judged: the record it built of each, the record of a cabinet it took for each it took a verdict from, and the vectors of the entries it accepted.
struct Judged<'w> {
    certified: &'w BTreeMap<Global, Certified>,
    /// The records of a cabinet the walk took verdicts from, which are filed as they were taken.
    taken: &'w BTreeMap<Global, HeldReads>,
    polarities: &'w BTreeMap<Global, Vec<Polarity>>,
    variances: &'w BTreeMap<Global, Vec<Variance>>,
}

impl Judged<'_> {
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
    globals: &Globals,
    baseline: Filed<'_>,
    changed: &Changed,
    judged: Judged<'_>,
) -> Certification {
    let mut revision = baseline.certification.revised();
    for (name, certified) in judged.certified {
        revision.judged(*name, certified.clone());
    }
    for (name, record) in judged.taken {
        revision.adopted(*name, Rc::clone(record));
    }
    for (name, _) in judged.reads() {
        let vectors = judged
            .polarities
            .get(name)
            .zip(judged.variances.get(name))
            .map(|(polarities, variances)| (polarities.clone(), variances.clone()));
        revision.vectors(*name, vectors);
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

    // What the walk read of other units' declarations: the baseline's table, revised where a declaration was judged or is no longer held. No part is the unit's own to take out, a name the unit declares being no other unit's.
    let recorded = |name: &Global| globals.in_scope(name) && globals.recorded(name);
    let parts = |reads: &Reads| {
        [(&reads.signatures, false), (&reads.bodies, true)]
            .into_iter()
            .flat_map(|(names, body)| names.iter().map(move |name| (*name, body)))
            .filter(|(name, _)| recorded(name))
            .collect::<Vec<_>>()
    };
    let read = judged
        .reads()
        .flat_map(|(_, reads)| parts(reads))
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
        |(name, body)| match body {
            true => !read_by.body(name).is_empty(),
            false => !read_by.signature(name).is_empty(),
        },
    );
    revision.read_abroad(abroad);

    revision.filed().reading(read_by)
}

/// What a walk over a baseline finds changed of the module it judges, and what that could reach: by its own comparison of the two modules ([`Filed::holds`]) and its own record read backwards ([`ReadBy`](curios_core::ReadBy)).
///
/// **Found from the edit, by the certifier's own record.** Where the module is a version of the baseline's, the two are compared by what they do not share ([`Items::changed_since`](curios_core::Items::changed_since)), and only the items held where the baseline held another or none are asked whether they are the baseline's; otherwise every item is. An item that is not, a name the baseline declared and the module does not, and, of a unit in scope that moved, each part read whose digest moved ([`read_stands`]) are where what was read can have moved. A declaration whose filed reads name one of them is reached, and so is one whose reads name a declaration reached, and so is one held where the baseline held another or none whose filed reads name a declaration of the module stored after it, which a walk in the module's order meets before what it read is settled. A declaration none reaches reads only what stands, so asking its reads would adopt it: nothing another component computed decides that, and the record is the one this crate filed.
pub struct Changed {
    /// The places the module holds another item at than the baseline does, or every place where the two modules are not one a version of the other.
    pub touched: BTreeSet<usize>,
    /// The places of the items whose terms or registry entries are not the baseline's, and of those a unit stores otherwise than the baseline's, a binder's name told apart ([`stored_otherwise`]).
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
        definitions: &Definitions,
        globals: &Globals,
        over: CertifiedBaseline<'_>,
        abroad: &RefCell<HashMap<(Global, bool), bool>>,
    ) -> Self {
        let (baseline, places) = (over.baseline, over.places);
        let read_by = baseline.certification.read_by();
        // The places the module holds another item at than the baseline does, the names the baseline held at the places that changed, and whether an item at one of those places may have declared a held name: every place and every name, where the two modules are not one a version of the other.
        let (touched, earlier, redeclares) =
            match definitions.items.changed_since(&baseline.definitions.items) {
                Some(changes) => {
                    let earlier = changes
                        .replaced
                        .iter()
                        .chain(&changes.removed)
                        .flat_map(|place| baseline.definitions.items.names(*place))
                        .collect::<Vec<_>>();
                    let touched = changes
                        .replaced
                        .iter()
                        .chain(&changes.inserted)
                        .copied()
                        .collect::<BTreeSet<_>>();
                    let redeclares = !globals.settled()
                        || declares_a_held_name(definitions, globals, baseline, &touched, &changes);
                    (touched, earlier, redeclares)
                }
                None => (
                    definitions.items.places().collect::<BTreeSet<_>>(),
                    baseline
                        .definitions
                        .items
                        .places()
                        .flat_map(|place| baseline.definitions.items.names(place))
                        .collect(),
                    true,
                ),
            };
        let items = touched
            .iter()
            .copied()
            .filter(|place| !baseline.owns(&definitions.items[*place]))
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
            visited.visit(&definitions.items, *place);
        }
        // A declaration the baseline holds, now stored ahead of one it read, is no adoption a walk in the module's order makes: in its turn what it read is not settled yet, so it is asked, as that walk would ask it.
        visited.visit_ahead(
            &definitions.items,
            places,
            touched.iter().copied(),
            |name| {
                baseline
                    .certification
                    .reads(name)
                    .into_iter()
                    .flat_map(|reads| reads.signatures.iter().chain(&reads.bodies).copied())
            },
        );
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
                            visited.visit(&definitions.items, place.item());
                        }
                    }
                }
            }
        }
        visited.close(&definitions.items, places, |name| {
            read_by
                .signature(name)
                .iter()
                .chain(read_by.body(name))
                .copied()
        });

        Changed {
            touched,
            items,
            lost,
            visited,
            redeclares,
        }
    }
}

/// Whether an item at one of `touched`, the places `definitions` holds another item at than `baseline` does, declares a name a unit in scope declares, or another item of the module does: another of those, or one the baseline holds at a place `changes` leaves as it was.
fn declares_a_held_name(
    definitions: &Definitions,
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
        definitions.items.names(*place).into_iter().any(|name| {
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

/// What a walk has settled where it asks whether a record a cabinet holds stands: its module, where the module holds each name, the baseline beneath it, the names settled so far, and the verdicts and vectors it holds of them.
struct Settled<'w> {
    /// The module as it arrived, whose items a cabinet files its records by.
    definitions: &'w Definitions,
    /// The module as the walk has stated it so far, which a part of it is digested in.
    stated: &'w Definitions,
    places: &'w Places,
    baseline: Option<Filed<'w>>,
    settled: &'w BTreeSet<Global>,
    totals: &'w Totals<'w>,
    polarities: &'w BTreeMap<Global, Vec<Polarity>>,
    variances: &'w BTreeMap<Global, Vec<Variance>>,
    applications: &'w BTreeMap<Global, Applications>,
    /// What each part digests as, by the declaration's name and whether it is the body, once it was asked.
    parts: &'w RefCell<HashMap<(Global, bool), Digested>>,
}

/// What a record holds of a part read ([`Concluded::signatures`]).
type Digested = Option<Option<[u8; 32]>>;

impl Settled<'_> {
    /// The digest of what a read reads of `read` as the walk stands, its body where `body` and its signature otherwise, by the certifier's own digest ([`held_digest`]), as a record holds it ([`Concluded`]). `None` where the walk has not settled `read` and no unit in scope holds it, or where it will not digest.
    fn part(
        &self,
        globals: &Globals,
        certifier: &Certifier,
        read: &Global,
        body: bool,
    ) -> Option<Digested> {
        if let Some(digest) = self.parts.borrow().get(&(*read, body)) {
            return Some(*digest);
        }
        let digest = self.digested(globals, certifier, read, body)?;
        self.parts.borrow_mut().insert((*read, body), digest);

        Some(digest)
    }

    /// [`Settled::part`], asked for the first time.
    fn digested(
        &self,
        globals: &Globals,
        certifier: &Certifier,
        read: &Global,
        body: bool,
    ) -> Option<Digested> {
        if self.places.place(read).is_some() {
            let verdict = match (self.settled.contains(read), self.baseline) {
                (true, _) => (
                    self.totals.totality(certifier, read),
                    self.polarities.get(read).map(Vec::as_slice),
                    self.variances.get(read).map(Vec::as_slice),
                    self.applications.get(read),
                ),
                (false, Some(baseline)) if certifier.passed(read) => baseline.beside(read),
                (false, _) => return None,
            };
            return held_digest(self.stated, self.places, read, verdict, body)
                .ok()
                .and_then(|digest| part_bytes(digest.as_deref()))
                .map(Some);
        }
        if !globals.in_scope(read) {
            return None;
        }
        if !globals.recorded(read) {
            return Some(None);
        }

        read_digest(globals, read, body)
            .ok()
            .and_then(|digest| part_bytes(digest.as_deref()))
            .map(|read| read.map(Some))
    }
}

/// The records a cabinet holds of a judgment of `item`, at `place`, by the item's identity, one for each name it declares, where every part each read digests now as it did ([`ReadRecord`]): `None` where some name has none that stands.
///
/// **Read by the certifier's own digest, of what is settled.** A part of a declaration of the walk's unit is digested as the walk settled it, or as the baseline holds it where the walk passed it unvisited; one not settled by now is one the order does not account for, and no record that read it stands. A part of another unit is digested where it stands, and a fixed unit's is recorded nowhere. No record holds a part of the item's own, which its judgment notes as no read (`certifier::reads`): one that did would find it not settled, and not stand.
fn stored(
    held: &[Records<'_>],
    globals: &Globals,
    certifier: &Certifier,
    now: &Settled<'_>,
    place: usize,
    item: &Item,
) -> Option<Vec<(Global, HeldReads)>> {
    let names = item.declared_names();
    let identity = identity(now.definitions, place)?;
    profile!("certify::candidates");

    held.iter().find_map(|held| {
        let found = held(&identity)
            .into_iter()
            .filter_map(|blob| {
                let member = blob
                    .member
                    .filter(|member| member.kind == ReadTable::KIND)?;
                let (name, reads, made) =
                    ReadTable::member(blob.bytes.as_slice(), member.index).ok()?;
                let made = made.filter(|made| {
                    made.input == identity
                        && made.signatures.len() == reads.signatures.len()
                        && made.bodies.len() == reads.bodies.len()
                })?;

                Some((
                    name,
                    Rc::new(ReadRecord::restored(reads, Some(made), blob.digest)),
                ))
            })
            .collect::<Vec<_>>();

        names
            .iter()
            .map(|name| {
                found
                    .iter()
                    .find(|(found, record)| {
                        found == name && stands(globals, certifier, now, record)
                    })
                    .map(|(name, record)| (*name, Rc::clone(record)))
            })
            .collect()
    })
}

/// Whether every part `record` read digests now as it did. See [`stored`].
fn stands(
    globals: &Globals,
    certifier: &Certifier,
    now: &Settled<'_>,
    record: &ReadRecord,
) -> bool {
    let Some(made) = record.made() else {
        return false;
    };
    let digest = |read: &Global, body: bool| now.part(globals, certifier, read, body);

    record
        .signatures
        .iter()
        .zip(&made.signatures)
        .all(|(read, recorded)| digest(read, false).is_some_and(|now| now == *recorded))
        && record
            .bodies
            .iter()
            .zip(&made.bodies)
            .all(|(read, recorded)| digest(read, true).is_some_and(|now| now == *recorded))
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
        definitions: &Definitions,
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
            for name in definitions.items.names(place) {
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

    /// Tell of everything settled and known, as the walk stands in `now`: with what it judged in `certified` and took from a cabinet in `taken`, and, the first time over a baseline, of every item it does not visit.
    fn tell(
        &mut self,
        globals: &Globals,
        certifier: &Certifier,
        now: &Settled<'_>,
        certified: &BTreeMap<Global, Certified>,
        taken: &BTreeMap<Global, HeldReads>,
    ) {
        if let Some(baseline) = now.baseline
            && !self.listened
        {
            profile!("certify::kept");
            complete(baseline);
            for place in now.definitions.items.places() {
                let names = now.definitions.items.names(place);
                if certifier.unvisited(&names[0]) {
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
            if let Some(records) = completed(globals, certifier, now, place, certified, taken) {
                self.settling.settled(place, records);
            }
        }
        // Told last, so nobody is set to judge an item before what it rests on is there to read.
        for place in self.untold.drain(..) {
            self.settling.judges(place);
        }
    }
}

/// The record of each name the item at `place` declares, complete as a filing completes one, by the identity of the item as it arrived: of what the walk judged, as `certified` holds what that concluded and read, of what it took from a cabinet, in `taken`, and of what it adopted, as the baseline holds it. `None` where the item is identified by nothing or a part one read will not digest.
fn completed(
    globals: &Globals,
    certifier: &Certifier,
    now: &Settled<'_>,
    place: usize,
    certified: &BTreeMap<Global, Certified>,
    taken: &BTreeMap<Global, HeldReads>,
) -> Option<Vec<(Global, HeldReads)>> {
    profile!("certify::completed");
    let input = identity(now.definitions, place)?;
    let digests = |names: &BTreeSet<Global>, body: bool| {
        names
            .iter()
            .map(|read| now.part(globals, certifier, read, body))
            .collect::<Option<Vec<_>>>()
    };

    now.definitions
        .items
        .names(place)
        .into_iter()
        .map(|name| {
            if let Some(record) = taken.get(&name) {
                return Some((name, Rc::clone(record)));
            }
            let (reads, withdrew) = match (certified.get(&name), now.baseline) {
                (Some(judged), _) => (&judged.reads, judged.withdrew),
                (None, Some(baseline)) => (
                    baseline.certification.reads(&name)?,
                    baseline.certification.withdrew(&name),
                ),
                (None, None) => return None,
            };
            let record = ReadRecord::new(reads.clone());
            record.complete(Some(Concluded {
                input,
                signatures: digests(&reads.signatures, false)?,
                bodies: digests(&reads.bodies, true)?,
                totality: now.totals.totality(certifier, &name),
                // Filed only of a name that applies something.
                applications: now.applications.get(&name).cloned().unwrap_or_default(),
                withdrew,
                vectors: now
                    .polarities
                    .get(&name)
                    .zip(now.variances.get(&name))
                    .map(|(polarities, variances)| (polarities.clone(), variances.clone())),
            }));

            Some((name, Rc::new(record)))
        })
        .collect()
}

/// What the item of `definitions` at `place` is identified by: the digest it was stored under, or that of its form consed alone ([`ItemRun::identity`]).
fn identity(definitions: &Definitions, place: usize) -> Option<Digest> {
    match definitions.items.part(place) {
        Some(stored) => Some(stored.digest),
        None => ItemRun::identity(&definitions.items[place]).ok(),
    }
}

/// Take the verdict `records`, which a cabinet holds of `item`, hold: what the walk states of the item, as it states what it judges, with each name standing at its type with its real body, as the walk leaves an item it does not judge, and what defining a nominal declaration's names refuses handed back with it. `None` where the walk cannot state a definition or a group again on the budget, none of its names standing: the item is then judged, as one no record stands for is. What stating it read is dropped, the record vouching for what the item reads, so the item judged next files nothing of it.
fn take(
    certifier: &mut Certifier,
    item: &Item,
    records: &[(Global, HeldReads)],
) -> Option<(Item, Vec<Refusal>)> {
    let unfounded = records.iter().any(|(_, record)| {
        record
            .made()
            .is_some_and(|made| made.totality.is_unfounded())
    });
    certifier.restore_budget();
    let stated = stated_marks(certifier, item);
    for (name, declaration) in carried(&stated).0 {
        certifier.restate_induct(&name, &declaration);
    }

    let taken = match stated {
        Item::Let(definition) => state_definition(
            certifier,
            &definition.name,
            &definition.kind,
            &definition.type_,
            &definition.body,
            &definition.universe_context,
        )
        .ok()
        .map(|Stated { proof, value_sort }| {
            let item = Item::Let(Box::new(Definition {
                proof,
                value_sort,
                ..*definition
            }));

            (item, Vec::new())
        }),
        Item::Rec(mut rec) => {
            let members = rec
                .exports()
                .iter()
                .map(|definition| (definition.name, &definition.kind))
                .collect::<Vec<_>>();
            let proofs = state_rec_group(
                certifier,
                &members,
                rec.group(),
                rec.universe_context(),
                unfounded,
            )
            .ok();

            proofs.map(|proofs| {
                for (definition, proof) in rec.exports_mut().iter_mut().zip(proofs) {
                    definition.proof = proof;
                }

                (Item::Rec(rec), Vec::new())
            })
        }
        // Its names are made of its entries, and stand as made: defined here, since what is judged after it may name any of them.
        Item::Nominal(nominals) => {
            let item = Item::Nominal(nominals);
            let name = item.declared_names().first().copied();
            let mut refusals = define_made(certifier, &item.formers(), name);
            refusals.extend(define_made(certifier, &item.constructors(), name));

            Some((item, refusals))
        }
    };
    certifier.take_reads();

    taken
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

/// The item `baseline` holds where it holds the first name `item` declares: the one whose statements an item the walk does not judge takes.
fn held_item<'b>(baseline: Filed<'b>, item: &Item) -> Option<&'b Item> {
    let name = item.declared_names().into_iter().next()?;
    let place = baseline.places.place(&name)?;

    Some(&baseline.definitions.items[place.item()])
}

/// Whether `item`, whose terms are the baseline's ([`Filed::holds`]), is another item than the baseline's as a unit stores one: stated as the baseline's walk stated its own ([`carried_marks`]), it is not named as the baseline's is ([`ItemRun::identity`]).
///
/// **A binder's name decides it.** A name is no part of a term's value, so two items that differ in one are one to every judgment, and it is part of what a record names the item it judged by and of the digest of each part read ([`held_digest`]). A record kept across such an edit would name the item before it and digest what was read before it, where a walk that judged every declaration files the edited text's. So an item stored otherwise is judged, and each declaration that read a part of it is held to the digest it recorded, which are the declarations the elaborator made again.
fn stored_otherwise(baseline: Filed<'_>, item: &Item) -> bool {
    let Some(place) = item
        .declared_names()
        .first()
        .and_then(|name| baseline.places.place(name))
        .map(|place| place.item())
    else {
        return false;
    };
    let held = &baseline.definitions.items[place];
    let stored = match baseline.definitions.items.part(place) {
        Some(stored) => Some(stored.digest),
        None => ItemRun::identity(held).ok(),
    };

    ItemRun::identity(&carried_marks(item, held)).ok() != stored
}

impl Filed<'_> {
    /// Whether `item` is the baseline's own as a unit stores one: its terms the baseline's (`Filed::holds`), and stored as the baseline stores it, a binder's name told apart. What a stage walking a module over the baseline asks of an item the module holds where the baseline held another or none.
    pub fn owns(&self, item: &Item) -> bool {
        self.holds(item) && !stored_otherwise(*self, item)
    }
}

/// `item` at `place` of `definitions`, in place of what it held there and at the place it had: a version keeps sharing its other items with the module it was made from.
fn put(definitions: &mut Definitions, place: usize, item: Item) {
    match definitions.items.is_version() {
        true => definitions.items.replace(place, item),
        false => definitions.items[place] = item,
    }
}

/// What adopting one item's verdict files: the refusals met on the way, each name's verdict as the baseline's record holds it, and the polarity vector of each registry entry the item declares.
struct Adopted {
    refusals: Vec<Refusal>,
    totalities: Vec<(Global, Totality)>,
    vectors: Vec<(Global, Vec<Polarity>)>,
    variances: Vec<(Global, Vec<Variance>)>,
}

/// Take the baseline's verdict on `item`: each of its names stands as the walk leaves an item it does not judge, at its type with its real body, read where the baseline holds it; its registry entries' polarity vectors are filed in the environment; and what the baseline's record holds for it is handed back.
///
/// `totalities` is the baseline's verdict on each name `item` declares, in the order it declares them ([`Adopting::adopts`]).
fn adopt(
    certifier: &mut Certifier,
    baseline: Filed<'_>,
    item: &Item,
    totalities: &[Totality],
) -> Adopted {
    let names = item.declared_names();
    let mut adopted = Adopted {
        refusals: names
            .iter()
            .filter_map(|name| certifier.adopt(name).err())
            .map(|error| Refusal {
                name: names.first().copied(),
                error,
            })
            .collect(),
        totalities: Vec::new(),
        vectors: Vec::new(),
        variances: Vec::new(),
    };

    for (name, totality) in names.into_iter().zip(totalities) {
        adopted.totalities.push((name, *totality));
        if item.nominal(&name).is_some() {
            let vector = baseline
                .certification
                .polarities(&name)
                .expect("an adopted declaration's registry entries were filed vectors")
                .to_vec();
            certifier.file_polarities(&name, vector.clone());
            adopted.vectors.push((name, vector));
            let vector = baseline
                .certification
                .variances(&name)
                .expect("an adopted declaration's registry entries were filed vectors")
                .to_vec();
            certifier.file_variances(&name, vector.clone());
            adopted.variances.push((name, vector));
        }
    }

    adopted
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
/// **Strict positivity** is recomputed here and filed, in the environment for the declarations judged after this one and in `polarities` for the walk's record; the vector an entry carries is elaboration's and is read by nothing. An entry the analysis refuses is filed no vector, and answers `Mixed` from then on.
///
/// **Variance** is computed here and filed, as strict positivity is: in the environment, where every comparison of two instances judged after this one reads it, and in `variances` for the walk's record. The vector an entry carries is elaboration's, which the elaborator of a later unit compares by, so an irrelevance it claims past the computed one refuses the entry, and a carried invariance the walk would have granted is denied nothing. A walk the budget cut short files nothing and is reported as the budget's. A family of a unit in scope answers from the vector its unit's record files.
///
/// **Sizing** — a literal result sort, sized constructors, each index target typed against the arity — is the clause the item's typing cannot supply, because it computes each signature's sort and compares it to nothing.
///
/// What the three read is handed back, for the record of each former to hold beside what typing it did: a registry entry is accepted as part of its type former, which every declaration has under its own name.
fn accept(
    certifier: &mut Certifier,
    inducts: &BTreeMap<Global, InductDecl>,
    structs: &BTreeMap<Global, StructDecl>,
    verdicts: &mut Vec<Refusal>,
    polarities: &mut BTreeMap<Global, Vec<Polarity>>,
    variances: &mut BTreeMap<Global, Vec<Variance>>,
) -> Reads {
    if inducts.is_empty() && structs.is_empty() {
        return Reads::default();
    }

    certifier.restore_budget();
    match positivity_vectors(certifier, Declarations::of(inducts, structs)) {
        Ok(vectors) => {
            for (name, vector) in vectors {
                certifier.file_polarities(&name, vector.clone());
                polarities.insert(name, vector);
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
    let recomputed = variance_vectors(certifier, Declarations::of(inducts, structs));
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
                certifier.file_variances(&name, vector.clone());
                variances.insert(name, vector);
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

    certifier.take_reads()
}
