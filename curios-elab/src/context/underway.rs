//! What exists because a unit is being elaborated.
//!
//! Elaboration turns what an author wrote into finished terms, and while it does it holds what no finished term has: the metavariables an attempt at a declaration mints and the levels it has yet to settle, which of the unit's declarations have not finished and what the attempt read of them, the witnesses the unit declares before they elaborate, the module a use site is judged from, and what it notes on the way for a lint, an obligation or a report. [`Underway`] is all of it. A context that only reads finished terms holds one that is empty, and no judgment it makes finds anything here to read.

use {
    super::{
        Attempt, CheckedTerms, Credits, DeclaredWitnesses, EmbeddingSite, LoneArm, Needs, Posture,
        Sites,
    },
    crate::{Exposed, Helping, Resolved, SettledPlace, Traces},
    curios_common::Qualifier,
    curios_core::{ArgumentSite, Declarations, Definitions, Extent, Free, Global, Sharing},
    curios_surface::{Imports, Lint, Minted},
    std::{
        cell::Cell,
        collections::{BTreeMap, BTreeSet, HashMap},
        fmt,
        rc::Rc,
    },
};

/// Whether the unit's reader, standing in a module and inside a declaration of it (the entry's final term where `None`), writes a declaration by some name: the driver's answer, which holds the tables resolution reads a name by ([`Context::set_reader`](super::Context::set_reader)).
pub type ReaderWrites<'s> = Box<dyn Fn(&Qualifier, Option<&Global>, &Global) -> bool + 's>;

/// What stands in the module a type gives its name to ([`in_module_of`](curios_surface::in_module_of)), asked by the type's declaration: the driver's answer, out of the same tables.
pub type InModuleOf<'s> = Box<dyn Fn(&Global) -> Vec<Global> + 's>;

/// What the driver answers of the unit's reader, where one handed it in ([`ReaderWrites`], [`InModuleOf`]).
#[derive(Default)]
pub struct Reader<'s> {
    pub writes: Option<ReaderWrites<'s>>,
    pub in_module_of: Option<InModuleOf<'s>>,
}

impl fmt::Debug for Reader<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.debug_struct("Reader").finish_non_exhaustive()
    }
}

/// What the units in scope hold beside each type a report has asked of, listed at the first question: a listing walks every name of a unit, and a refused program asks it at each of its mismatches. No elaboration changes a unit in scope, so a listing stands as long as the scope and the reader it was made under, and there is one for each type asked of.
#[derive(Debug, Default)]
pub struct Listed {
    /// In the module the type is declared in ([`Context::declared_beside`](super::Context::declared_beside)).
    pub declared: HashMap<Global, Rc<[Global]>>,
    /// In the module the type gives its name to ([`Context::in_module_of`](super::Context::in_module_of)).
    pub named: HashMap<Global, Rc<[Global]>>,
}

/// How far a unit's walk over its declarations has come: `done` of the `of` declarations it holds are finished, and `on` is the one it is asking for, where it is asking for one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Walked<'a> {
    pub done: usize,
    pub of: usize,
    pub on: Option<&'a Global>,
}

/// Whoever is told how far the walk has come ([`Walked`]), installed by a driver that reports it: told as each declaration is asked for and as each finishes.
pub type WalkListener<'s> = Box<dyn FnMut(Walked<'_>) + 's>;

/// Whoever the walk tells how far it has come, where a driver installed one ([`WalkListener`]).
#[derive(Default)]
pub struct Listening<'s>(pub Option<WalkListener<'s>>);

impl fmt::Debug for Listening<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.debug_struct("Listening").finish_non_exhaustive()
    }
}

/// The half of a context that exists because a unit is being elaborated.
#[derive(Debug)]
pub struct Underway<'s> {
    // What the attempt under way mints and solves — its metavariables with their solutions, its universe levels with their solver, what it noted of its goals; flat and frame-independent. See [`Attempt`].
    pub attempt: Attempt,
    // Which of the unit's declarations have not finished, and what the attempt under way read of them; see [`Needs`].
    pub needs: Needs,
    // The witnesses the unit declares, as they are known before they elaborate; see [`DeclaredWitnesses`].
    pub witnesses: DeclaredWitnesses,
    // The written binders the proofs the elaborator wrote read, which `unused-binder` does not report; see [`Credits`].
    pub credits: Credits,
    // The written sites opened and not yet classified, each with the type it was opened at; see [`Sites`].
    pub sites: Sites,
    // The rows of matches of one arm watched and not yet decided; see [`LoneArm`].
    pub lone_arms: Vec<LoneArm>,
    /// The binder lints of every declaration the walk's traces hold — elaborated now, adopted from a cabinet or kept from a baseline — taken where the walk ends (`Context::hold_lints`), whatever it concluded: what `Context::observed` hands out beside the final term's.
    pub held: Vec<Lint>,
    /// The binder lints of the entry's final term, where its attempt stood and read it whole (`Context::hold_entry_lints`).
    pub entry: Vec<Lint>,
    /// The type each written place settled at, of the items published since the declaration they belong to was last filed ([`SettledPlace`]): taken into its record where it is filed (`Context::take_settled`).
    pub settled: Vec<SettledPlace>,
    /// What each word written in the declaration under way that elaboration resolved names, where it is written ([`Resolved`]): taken into its record where it is filed (`Context::take_resolved`), and taken back with what an item that is refused or void wrote (`ItemMark`).
    pub resolved: Vec<(Extent, Resolved)>,
    /// What opens a kept representation in what the declaration under way states ([`Exposed`]): taken into its record and taken back as `resolved` is.
    pub exposed: Vec<Exposed>,
    /// What a reader must see to ask for each witness of the declaration under way, in each way it may be written (`Context::hold_askable`): what its openings are completed with where they are taken.
    pub askable: BTreeMap<Global, [Vec<Global>; 2]>,
    /// The declarations that elaborated, where the walk refused, with the record of each, taken where it ends (`Context::hold_elaborated`): what `Context::observed` hands out beside the lints.
    pub elaborated: Option<(Definitions, Traces)>,
    // Every term elaboration settled, with the type it settled at; see [`CheckedTerms`].
    pub checked: CheckedTerms,
    // Where surface elaboration stands: the module whose item is being elaborated, and whether the prover is running; see [`Posture`].
    pub posture: Posture,
    /// The declarations the unit's items make, as the lowering hands them on, by which each name the unit declares is placed among its items — every item's, the ones a recompile keeps among them: which names are the unit's own (`Context::proof_may_apply`), and where a goal's report is placed (`Context::written_at`).
    pub declarations: Declarations,
    /// What starts the helpers that may finish the unit's declarations ahead of its walk, where the driver gave it any (`Context::beside`).
    pub helping: Option<Helping<'s>>,
    /// The table the unit's declarations are published through ([`Context::publish`](super::Context::publish)): what a declaration reads of another of its unit is consed in it, one node for each structure as it is spelled under no position, however the other was come by, so a shortcut taken on two reads being one allocation is taken alike in every compile of one text. Where the context reads through a scope it is the scope's own ([`Established::published`](crate::Established::published)), in which what is read of a unit in scope is consed too.
    pub published: Sharing,
    /// Whether the lemmas the unit being elaborated declares are on offer to the proofs the elaborator writes: not while its walk elaborates the prover's vocabulary, and from then on (`Context::offer_lemmas`). A context no unit was begun in offers whatever is in scope.
    pub offering: bool,
    /// Whether the search for a bound under way was denied a lemma the unit declares and refused (`Context::note_denied`): each search's own, which its refusal takes ([`Refusal::denied`](crate::Refusal::denied)).
    pub denied: Cell<bool>,
    /// What the unit's lowering minted, declaration by declaration: what each declaration's state starts above (`Context::begin_state`).
    pub minted: Rc<Minted>,
    /// The names whose declarations the parser could not read, handed in before elaboration so their dependents are withheld from the start. Empty until a lowering reports them.
    pub broken: BTreeSet<Global>,
    /// The modules holding a declaration the parser could not read that may have been a witness, whose key nothing says.
    pub lost_witnesses: BTreeSet<Qualifier>,
    /// The declaration being elaborated, a group's first member where the item is one (`Context::enter_item`); `None` for an entry's final term. Which member of a group is under way is its frame's (`Context::declaration`).
    pub declaration: Option<Global>,
    /// Whether the value being elaborated is one the runner performs as a function of none — a test's body (`Context::enter_value`) or a program's final term (`Context::enter_entry`) — which a `!` sequences in as it does in any function's body.
    pub performed: bool,
    /// What each auto-lift site named as written, under the extent its `lift` wrapper took — see [`EmbeddingSite`]. One entry per such site the unit elaborates, read only where a missing embedding is reported, so a scan serves.
    pub embedding_sites: Vec<(Extent, EmbeddingSite)>,
    /// The term a comparison was asked for that offered the solution being checked, and the slot of the callee it fills, where it is one ([`Context::solving_for`](super::Context::solving_for)). `None` outside the check of a solution.
    pub solving_for: Option<(Extent, Option<ArgumentSite>)>,
    /// The members of the group being elaborated, each beside the local its group names it by while it elaborates ([`Context::within_group`](super::Context::within_group)). Empty outside one.
    pub group: Vec<(Global, Free)>,
    // What the unit's `use` declarations brought into scope, where, and under which spelling — the text stage's table, installed by the driver before elaboration. Read by goal suggestions alone, as the pool a candidate may come from beyond the names the program already mentions. Empty means nothing was imported, which is also what every embedding that never installs one gets: the pools then stop at the referenced globals.
    pub imports: Imports,
    /// What the unit's reader writes, the driver's answer installed before elaboration ([`Reader`]). Asked where a report settles whether its reader writes a term, of each declaration the term names or `/sys` writes an operation of it by.
    pub reader: Reader<'s>,
    /// What a report has listed of the units in scope beside a type ([`Listed`]): emptied where the scope or the reader is set.
    pub listed: Listed,
    /// Whoever is told how far the walk over the unit's declarations has come, where a driver reports it ([`Listening`]).
    pub listening: Listening<'s>,
}

impl Default for Underway<'_> {
    /// The elaboration of nothing: no unit begun, no attempt made, standing at the root module with whatever is in scope on offer.
    fn default() -> Self {
        Self {
            helping: None,
            attempt: Attempt::default(),
            needs: Needs::default(),
            witnesses: DeclaredWitnesses::default(),
            credits: Credits::default(),
            sites: Sites::default(),
            lone_arms: Vec::new(),
            held: Vec::new(),
            entry: Vec::new(),
            settled: Vec::new(),
            resolved: Vec::new(),
            exposed: Vec::new(),
            askable: BTreeMap::new(),
            elaborated: None,
            checked: CheckedTerms::default(),
            posture: Posture::default(),
            declarations: Declarations::default(),
            published: Sharing::new(),
            offering: true,
            denied: Cell::new(false),
            minted: Rc::default(),
            broken: BTreeSet::new(),
            lost_witnesses: BTreeSet::new(),
            declaration: None,
            performed: false,
            embedding_sites: Vec::new(),
            solving_for: None,
            group: Vec::new(),
            imports: Imports::default(),
            reader: Reader::default(),
            listed: Listed::default(),
            listening: Listening::default(),
        }
    }
}
