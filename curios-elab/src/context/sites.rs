//! The written sites an elaboration opened, each with the type it was opened at: what is classified where the site's declaration files its record, which the binder lints it is filed with are worded by ([`SiteClass`], [`site_lints`]).
//!
//! **A class is a lint's question, which never changes a verdict.** It is decided under an allowance of its own ([`LINT_ALLOWANCE`]), separate from the declaration's budget, which it leaves as it found it; whatever it solves is rolled back and nothing is credited; and an allowance run out is no class. What it reads of other declarations — a struct's fields, whether a monad is one, whether one is embedded in another — joins the declaration's trace, so a record a recompile keeps is still true of what it read.
//!
//! **Where a site is opened.** A `let`'s binder where `elaborate_let` binds it, against the region its block is checked at; a lambda's parameter where its type is checked; a match pattern's binder where the matrix compiler binds it, by a `let` of its own, as a slot ([`Context::note_pattern_site`]); and a match pattern's `_` where the matrix compiler reads the column it stands at, at the type the column carries off the one it was taken out of, and otherwise at its type inferred under the allowance as a class is decided ([`Context::open_column_site`]). An arm's whole `_` holds no place and opens nothing.

use {
    super::Stating,
    crate::{
        Binders, Concluded, Context, Exposed, HeldFrames, LINT_ALLOWANCE, Mode, MonadHead,
        OpenedBy, Resolved, SettledPlace, Traces, bang_runs, elaborate, has_witness_at, is_prop,
        recorded, reduce_with, site_lints, synth_neutral, zonk_solved_term_metas,
    },
    curios_common::Plicity,
    curios_core::{
        Bound, Declarations, Extent, Free, Global, HeadKey, Proj, Subterm, Term, Unread,
        WrittenBinder,
    },
    curios_surface::{FieldLabel, Lint, Lowered, SiteClass, WrittenAt},
    curios_tracing::sample,
    std::{
        collections::{BTreeMap, BTreeSet, HashSet},
        rc::Rc,
        slice,
    },
};

/// What an elaboration that ran holds, whatever it concluded: the binder lints of every declaration its walk's traces hold — elaborated now, adopted from a cabinet or kept from a baseline — and what it concluded of an entry's final term, which no record holds, its binder lints among it, decided once it has run, the first what a unit is made with, the second told by whoever elaborated the term and held by no unit; and where the walk handed back no module, the declarations that elaborated, which a question about the unit answers them from.
#[derive(Debug, Clone, Default)]
pub struct Observed {
    pub lints: Vec<Lint>,
    pub closing: Concluded,
    /// The declarations that elaborated, where the walk handed back no module, for a refusal or a written goal: each as it was published, zonked, a refused declaration, every one reaching it and one that wrote a goal left out, and over a baseline the ones it kept beside them; with the walk's traces, which hold what elaboration concluded of each. None where the walk hands back its module, and where elaboration never ran.
    pub elaborated: Option<(Declarations, Traces)>,
}

/// The row of a match of one arm, its one alternative, which takes something apart and has no guard, as elaboration reached its body: what `site_lints` asks whether the body read the case the row states, by its frames and its binders.
#[derive(Debug, Clone)]
pub struct LoneArm {
    /// Its declaration, `None` for an entry's final term.
    pub declaration: Option<Global>,
    /// Where it is told.
    pub at: LonePlace,
    /// The frames of the cases its row states, by the numbers they were entered as (`Frames::watch_above`): none where its one case is an equation of a term with itself, which states nothing a read of its frame could be a read of.
    pub frames: Vec<u64>,
    /// The written binders its pattern writes.
    pub binders: Vec<WrittenBinder>,
    /// Its body as it is written. One that calls a declaration of its own item reads the case: whether the recursion comes to an end is read off the finished term, where the case may be what says that an argument is smaller.
    pub body: Lowered,
    /// Whether the body rests on the cases its row states in a way no lookup says: it is typed at another goal than the match stands at, which the cases moved, or it calls a recursion written around it, read as one of its own item is.
    pub rests: bool,
    /// Whether the case is an equation of a term with itself, which states nothing: no mention its body makes reads it.
    pub idle: bool,
}

/// Where a row of a match of one arm is told: at its match's head, or, where the match is one a pattern outside any match was lowered to, at the part of the pattern that holds the case, which the `let` that wrote it lists ([`Unread::Let`]) and a parameter lists nowhere.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LonePlace {
    Head(Extent),
    Held(Extent),
}

/// How many structs of one field a class reads through to the action one holds: `Try(E, A)` holds `Io(Result(E, A))` one deep.
const STRUCT_DEPTH: usize = 4;

/// One written site as it was opened: its declaration (`None` for an entry's final term), its place among the declaration's written binders, the type it binds, and what it is opened as.
#[derive(Debug, Clone)]
struct Opened {
    declaration: Option<Global>,
    place: u32,
    type_: Term,
    binding: Binding,
}

/// What a site is opened as, which says what its class is asked for.
#[derive(Debug, Clone)]
pub enum Binding {
    /// A `let`'s binder, which may hold an action: its type is reduced, through the one field of a struct and against the region its block is checked at, where it is (`Some`). `sequences` is whether a `!` may stand there ([`Context::sequences`]), read where the site opens, since the frames that say so have closed where it is classed. `premised` holds those frames where a premise stands among them, which the class is then asked on: a premise may be the witness that makes a type a monad's, or embeds one monad in another.
    Let {
        region: Option<Term>,
        sequences: bool,
        premised: Option<HeldFrames>,
    },
    /// A parameter, or a pattern's binder, which a lint asks only whether it binds `{}`: read off its type as it stands, so deciding it reads no declaration and adds nothing to what its declaration's reuse depends on. A `{}` spelled through an alias has no class.
    Slot,
}

/// Whether `type_` is, as it is spelled, a type that takes no other: a carrier such as `Nat`, or a declared type of no parameter and no index, such as `Str`.
fn takes_no_type(type_: &Term) -> bool {
    match &**type_ {
        Subterm::StructType(node) => node.params.is_empty(),
        Subterm::InductType(node) => node.params.is_empty() && node.indices.is_empty(),
        _ => matches!(
            HeadKey::of_whnf(type_),
            Some(
                HeadKey::Nat
                    | HeadKey::Byte
                    | HeadKey::Int
                    | HeadKey::Flt
                    | HeadKey::Bool
                    | HeadKey::Bytes
                    | HeadKey::Handle
                    | HeadKey::Latch
            )
        ),
    }
}

/// The written sites an elaboration opened and has not classified yet, in the order they were opened: a list, so a rollback truncates it with the solutions the sites were opened beside.
#[derive(Debug, Default)]
pub struct Sites {
    opened: Vec<Opened>,
    /// The places of a match pattern's binders, which the matrix compiler binds by `let`s of its own, or as the payloads of a case: what [`Context::site_binding`] opens as slots, and what [`Context::bound_by_a_pattern`] tells from a binder a type may be written at. A place is a pattern's or a `let`'s, never both, so nothing here is rolled back.
    patterns: BTreeSet<(Option<Global>, u32)>,
    /// The places, each in its declaration, where a `let`'s value or a match of one arm settled something of a type written outside it ([`Context::note_informing`]).
    informing: Vec<(Option<Global>, Extent)>,
}

/// How much of what [`Sites`] lists stood: the watermark a rollback takes it back to.
#[derive(Debug, Clone, Copy)]
pub struct SitesMark {
    opened: usize,
    informing: usize,
}

/// Whether deleting `site` leaves every type written outside it settled: not where `informing` holds the place of a `let`'s value or one inside its pattern, whose names alone are then given up. A place further inside the value is another term's, which may settle a type of the value's own.
fn deletable(site: &Unread, informing: &[Extent]) -> bool {
    match site {
        Unread::Let { pattern, value, .. } => !informing
            .iter()
            .any(|at| *value == Some(*at) || pattern.is_some_and(|pattern| pattern.holds(at))),
        Unread::Binder { .. } | Unread::Wildcard { .. } => true,
    }
}

impl Sites {
    /// What stands listed: the watermark a rollback takes it back to.
    pub fn mark(&self) -> SitesMark {
        SitesMark {
            opened: self.opened.len(),
            informing: self.informing.len(),
        }
    }

    /// Take back every site opened, and every place noted, since `mark`: one inside what is rolled back binds nothing that stands, and settles nothing that does.
    pub fn truncate(&mut self, mark: SitesMark) {
        self.opened.truncate(mark.opened);
        self.informing.truncate(mark.informing);
    }

    /// Take out every place noted whose declaration `of` holds of.
    fn take_informing(&mut self, of: impl Fn(&Option<Global>) -> bool) -> Vec<Extent> {
        self.informing
            .extract_if(.., |(declaration, _)| of(declaration))
            .map(|(_, at)| at)
            .collect()
    }

    /// Take out every site whose declaration `of` holds of.
    fn take(&mut self, of: impl Fn(&Option<Global>) -> bool) -> Vec<Opened> {
        let (taken, kept) = std::mem::take(&mut self.opened)
            .into_iter()
            .partition(|site| of(&site.declaration));
        self.opened = kept;
        taken
    }
}

/// The sample of what inferring the slot of a column's written `_` spent of [`LINT_ALLOWANCE`].
pub const SITES_COLUMN: &str = "sites::column";

/// The sample of what deciding a site's class spent of [`LINT_ALLOWANCE`].
pub const SITES_CLASSIFY: &str = "sites::classify";

impl Context<'_> {
    /// Watch the row of a match of one arm told at `at`, its binders written at `places`, as its body is elaborated over the frames that stand above `held`, the frames the match was entered under: those are the frames of the cases the row states ([`LoneArm`]). `goal_moved` says that the body stands at another goal than the match, and `idle` that the row's one case is an equation of a term with itself: the goal it moves is the match's own, and neither it nor what the body asks its frame rests on the case.
    pub(crate) fn watch_lone_arm(
        &mut self,
        held: &HeldFrames,
        at: LonePlace,
        places: Vec<u32>,
        body: &Lowered,
        goal_moved: bool,
        idle: bool,
    ) {
        let rests = !idle
            && (goal_moved
                || body
                    .mentions()
                    .locals()
                    .any(|name| self.is_recursive_member(name)));
        let declaration = self.declaration();
        let frames = match idle {
            true => Vec::new(),
            false => {
                // An answer remembered since the arm's last case was entered may read one, and marks none where it is met again.
                self.typing.caches.invalidate_for_refinement();
                self.typing.frames.watch_above(held)
            }
        };
        self.underway.lone_arms.push(LoneArm {
            declaration,
            at,
            frames,
            binders: places
                .into_iter()
                .map(|ordinal| WrittenBinder {
                    declaration,
                    ordinal,
                })
                .collect(),
            body: body.clone(),
            rests,
            idle,
        });
    }

    /// How many rows of matches of one arm stand watched: the watermark a refused or void attempt, and a rollback, takes them back to.
    pub(crate) fn lone_arms_mark(&self) -> usize {
        self.underway.lone_arms.len()
    }

    /// Take back every row watched since `mark`: one watched inside what is undone is no body that stands.
    pub(crate) fn truncate_lone_arms(&mut self, mark: usize) {
        self.underway.lone_arms.truncate(mark);
    }

    /// How many written sites stand opened: the watermark a refused or void attempt takes them back to, as a rollback inside an attempt does ([`Sites::mark`]).
    pub(crate) fn sites_mark(&self) -> SitesMark {
        self.underway.sites.mark()
    }

    /// Take back every site opened since `mark`: one an attempt that is undone opened was opened at a type of that attempt's state, which the next attempt counts its metavariables in again, so what a binder was opened at is read off the attempt that stands alone.
    pub(crate) fn truncate_sites(&mut self, mark: SitesMark) {
        self.underway.sites.truncate(mark);
    }

    /// Note that what is elaborated at `at` settled something of a type written outside it, which a lint that would delete it reads: without it that type may be left open, and the program refused.
    pub(crate) fn note_informing(&mut self, at: Extent) {
        let declaration = self.declaration();
        self.underway.sites.informing.push((declaration, at));
    }

    /// Take out every row watched whose declaration `of` holds of.
    fn take_lone_arms(&mut self, of: impl Fn(&Option<Global>) -> bool) -> Vec<LoneArm> {
        let (taken, kept) = std::mem::take(&mut self.underway.lone_arms)
            .into_iter()
            .partition(|arm| of(&arm.declaration));
        self.underway.lone_arms = kept;
        taken
    }

    /// Watch no frame once every row watched is decided.
    fn forget_watched_once_decided(&mut self) {
        if self.underway.lone_arms.is_empty() {
            self.typing.frames.forget_watched();
        }
    }

    /// Note that the written binder at `place` is a match pattern's, which the matrix compiler binds by a `let` of its own, or as a payload of a case.
    pub(crate) fn note_pattern_site(&mut self, place: Option<u32>) {
        if let Some(place) = place {
            self.underway
                .sites
                .patterns
                .insert((self.declaration(), place));
        }
    }

    /// Whether `local` was opened from a match pattern's binder ([`Context::note_pattern_site`]), where no type may be written.
    pub(crate) fn bound_by_a_pattern(&self, local: &Free) -> bool {
        self.written_of(local).is_some_and(|binder| {
            self.underway
                .sites
                .patterns
                .contains(&(binder.declaration, binder.ordinal))
        })
    }

    /// What the written binder at `place`, bound by a `let` in a block checked at `region`, is opened as: a slot where it is a match pattern's ([`Context::note_pattern_site`]), a `let`'s binder otherwise.
    pub(crate) fn site_binding(&mut self, place: Option<u32>, region: Option<&Term>) -> Binding {
        let patterned = place.is_some_and(|place| {
            self.underway
                .sites
                .patterns
                .contains(&(self.declaration(), place))
        });
        if patterned {
            return Binding::Slot;
        }
        let premised = self.witness_scope().next().is_some();

        Binding::Let {
            region: region.cloned(),
            sequences: self.sequences(),
            premised: premised.then(|| self.hold_frames()),
        }
    }

    /// Record the written `_` at `place` as standing at `column`, a column of a match the matrix compiler is reading, which binds nothing for it: a slot of the column's type, `carried` where the column carries it, and otherwise inferred under [`LINT_ALLOWANCE`] with the declaration's budget set aside and whatever it solved rolled back.
    pub(crate) fn open_column_site(
        &mut self,
        place: u32,
        column: &Lowered,
        carried: Option<&Term>,
    ) {
        let typed = match carried {
            Some(type_) => Ok(zonk_solved_term_metas(self, type_)),
            None => self.aside(LINT_ALLOWANCE, |context| {
                let mark = context.solution_mark();
                let typed = elaborate(context, column, Mode::Infer)
                    .map(|(_, type_)| zonk_solved_term_metas(context, &type_));
                context.rollback_solutions(mark);
                context.end_solutions(mark);
                sample!(SITES_COLUMN, context.typing.spend.consumed().units());

                typed
            }),
        };
        if let Ok(type_) = typed {
            self.open_site(Some(place), &type_, Binding::Slot);
        }
    }

    /// Record that the written site at `place`, where the lowering wrote one, was opened at `type_` as `binding`.
    pub(crate) fn open_site(&mut self, place: Option<u32>, type_: &Term, binding: Binding) {
        let Some(place) = place else {
            return;
        };
        self.underway.sites.opened.push(Opened {
            declaration: self.declaration(),
            place,
            type_: type_.clone(),
            binding,
        });
    }

    /// The class of each site of a definition `names` names, decided now and taken out, each by its definition and its place: what the binder lints of the declaration declaring them are decided and worded by. A place opened more than once — a binder in an arm of alternatives — keeps a class only where every opening agrees.
    pub(crate) fn classes_in(&mut self, names: &[Global]) -> Vec<(Global, u32, SiteClass)> {
        let opened = self.underway.sites.take(|declaration| {
            declaration.is_some_and(|declaration| names.contains(&declaration))
        });

        self.classes_of(opened)
            .into_iter()
            .filter_map(|((declaration, place), class)| Some((declaration?, place, class)))
            .collect()
    }

    /// Read each local of `values` as what it stands for in the type of every site opened and not yet taken: a local nobody named has no spelling the site's reader knows ([`Context::unnamed_labels`]).
    pub(crate) fn read_sites_through(&mut self, values: &[(Free, Term)]) {
        if values.is_empty() {
            return;
        }
        let mut opened = std::mem::take(&mut self.underway.sites.opened);
        for site in &mut opened {
            site.type_ = zonk_solved_term_metas(self, &site.type_).substitute(values);
        }
        self.underway.sites.opened = opened;
    }

    /// The type each written binder of a definition `names` names was opened at, its first opening where it was opened more than once: what its declaration's record holds of it ([`Concluded::binders`](crate::Concluded::binders)). Read before [`Context::lints_in`] takes the sites.
    pub(crate) fn binders_in(&mut self, names: &[Global]) -> Vec<(WrittenBinder, Term)> {
        self.binders_of(|declaration| declaration.is_some_and(|name| names.contains(&name)))
    }

    /// The type each written binder whose declaration `of` holds of was opened at ([`Context::binders_in`]).
    fn binders_of(&mut self, of: impl Fn(&Option<Global>) -> bool) -> Vec<(WrittenBinder, Term)> {
        let opened = self
            .underway
            .sites
            .opened
            .iter()
            .filter(|site| of(&site.declaration))
            .map(|site| {
                (
                    WrittenBinder {
                        declaration: site.declaration,
                        ordinal: site.place,
                    },
                    site.type_.clone(),
                )
            })
            .collect::<Vec<_>>();
        let mut binders = Vec::<(WrittenBinder, Term)>::new();
        for (binder, type_) in opened {
            if !binders.iter().any(|(written, _)| *written == binder) {
                let type_ = zonk_solved_term_metas(self, &type_);
                binders.push((binder, type_));
            }
        }
        // A type a written goal leaves open is none to answer with.
        binders.retain(|(_, type_)| !type_.has_metavar());
        let types = recorded(binders.iter().map(|(_, type_)| type_));

        binders
            .into_iter()
            .zip(types)
            .map(|((binder, _), type_)| (binder, type_))
            .collect()
    }

    /// Keep `settled`, what the item published now settled at its written places, for the record of the declaration it belongs to.
    pub(crate) fn keep_settled(&mut self, settled: Vec<SettledPlace>) {
        let types = recorded(settled.iter().map(|settled| &settled.type_));
        let settled = settled
            .into_iter()
            .zip(types)
            .map(|(settled, type_)| SettledPlace { type_, ..settled });
        self.underway.settled.extend(settled);
    }

    /// Take what the items published since the last record was filed settled at their written places, for the record filed now.
    pub(crate) fn take_settled(&mut self) -> Vec<SettledPlace> {
        std::mem::take(&mut self.underway.settled)
    }

    /// How many places have settled since the last record was filed: what an item that is refused or void takes back to ([`Context::truncate_settled`]).
    pub(crate) fn settled_mark(&self) -> usize {
        self.underway.settled.len()
    }

    /// Take back each place settled since `mark`.
    pub(crate) fn truncate_settled(&mut self, mark: usize) {
        self.underway.settled.truncate(mark);
    }

    /// Record that the word written at `at` names `resolved`, where the lowering placed it: what the declaration's record answers the place with.
    pub(crate) fn resolved(&mut self, at: WrittenAt, resolved: Resolved) {
        if let WrittenAt(Some(at)) = at {
            self.underway.resolved.push((at, resolved));
        }
    }

    /// Record what the written label `label` of a field of `structure` names: the method it is where `structure` is a concept, and the structure's field otherwise.
    pub(crate) fn resolved_label(&mut self, label: &FieldLabel, structure: Global) {
        let resolved = match (self.concept(&structure), structure.qualifier()) {
            (Some(_), Some(concept)) => {
                Resolved::Declaration(Global::Authored(concept.with(label)))
            }
            _ => Resolved::Field {
                structure,
                label: label.to_string(),
            },
        };
        self.resolved(label.at, resolved);
    }

    /// How many words elaboration has resolved since the last record was filed: what an item that is refused or void takes back to ([`Context::truncate_resolved`]).
    pub(crate) fn resolved_mark(&self) -> usize {
        self.underway.resolved.len()
    }

    /// Take back each word resolved since `mark`.
    pub(crate) fn truncate_resolved(&mut self, mark: usize) {
        self.underway.resolved.truncate(mark);
    }

    /// Take what the words of the declaration filed now resolved to, the last recorded at a place standing for it: an elaboration done again at a place is the one that stands.
    pub(crate) fn take_resolved(&mut self) -> Vec<(Extent, Resolved)> {
        let mut resolved = Vec::<(Extent, Resolved)>::new();
        for (at, names) in std::mem::take(&mut self.underway.resolved) {
            match resolved.iter_mut().find(|(placed, _)| *placed == at) {
                Some(placed) => placed.1 = names,
                None => resolved.push((at, names)),
            }
        }
        resolved
    }

    /// Record that the field at `slot` of `structure` is written at `at` in what a declaration states, where the structure keeps its representation. A concept's is no such read: its methods are its interface, called by their paths wherever it is seen.
    pub(crate) fn exposes(&mut self, structure: Global, slot: usize, at: Option<Extent>) {
        if self.states().is_none() || self.concept(&structure).is_some() {
            return;
        }
        let fields = self
            .struct_decl(&structure)
            .expect("a field read is a declared structure's")
            .fields();
        let (_, label) = fields
            .members()
            .nth(slot)
            .expect("a slot read is one of its structure's fields");
        // A field of no label is written by its place among the plain ones.
        let field = match label.filter(|label| !label.is_empty()) {
            Some(label) => label.to_string(),
            None => fields
                .members()
                .take(slot)
                .filter(|(mark, _)| *mark == Plicity::Explicit)
                .count()
                .to_string(),
        };
        self.opens(structure, OpenedBy::Field(field), at);
    }

    /// Record that a pattern written at `at` in what a declaration states takes a value of `structure` apart and writes no field, where the structure keeps its representation. A concept's is none, as a field of it is no read ([`Context::exposes`]).
    pub(crate) fn takes_apart(&mut self, structure: Global, at: Option<Extent>) {
        if self.concept(&structure).is_none() {
            self.opens(structure, OpenedBy::Matching, at);
        }
    }

    /// Record that what is written at `at` in what a declaration states opens the representation of `kept`, as `opened` says, where `kept` keeps it.
    pub(crate) fn opens(&mut self, kept: Global, opened: OpenedBy, at: Option<Extent>) {
        let Some((by, stating)) = self.states() else {
            return;
        };
        let open = match &opened {
            OpenedBy::Field(_) | OpenedBy::Building => {
                self.struct_decl(&kept)
                    .expect("a structure read or built is declared")
                    .rep_public
            }
            OpenedBy::Matching => match self.struct_decl(&kept) {
                Some(structure) => structure.rep_public,
                None => self
                    .induct_decl(&kept)
                    .expect("what is taken apart is a declared structure or family")
                    .rep_public(),
            },
        };
        if open {
            return;
        }
        self.underway.exposed.push(Exposed {
            by,
            representation: stating == Stating::Representation,
            kept,
            opened,
            at,
            askable: Vec::new(),
        });
    }

    /// Hold what a reader must see to ask for `witness`, the declaration under way or a member of it, in each way it may be written ([`Exposed::askable`]).
    pub(crate) fn hold_askable(&mut self, witness: Global, askable: [Vec<Global>; 2]) {
        self.underway.askable.insert(witness, askable);
    }

    /// The declaration what is being elaborated is stated by, and as what, where a declaration states it.
    fn states(&self) -> Option<(Global, Stating)> {
        let member = self.typing.frames.member()?;

        Some((member.declaration, member.stating?))
    }

    /// How many openings are recorded since the last record was filed: what an item that is refused or void takes back to ([`Context::truncate_exposed`]).
    pub(crate) fn exposed_mark(&self) -> usize {
        self.underway.exposed.len()
    }

    /// Take back each opening recorded since `mark`.
    pub(crate) fn truncate_exposed(&mut self, mark: usize) {
        self.underway.exposed.truncate(mark);
    }

    /// Take the openings of the declaration filed now, each once: a term elaborated again records it again. A witness's says who may ask for it, which is known once its signature is ([`Context::hold_askable`]).
    pub(crate) fn take_exposed(&mut self) -> Vec<Exposed> {
        let askable = std::mem::take(&mut self.underway.askable);
        let mut exposed = Vec::new();
        for mut opening in std::mem::take(&mut self.underway.exposed) {
            if opening.by.witness_key().is_some() {
                opening.askable = askable
                    .get(&opening.by)
                    .expect("a witness whose signature stands is registered")
                    .to_vec();
            }
            if !exposed.contains(&opening) {
                exposed.push(opening);
            }
        }
        exposed
    }

    /// The lints of the declaration declaring `names`, its attempt over, `written` being the name it, or each member of a recursion, is written as: those the lowering decided, and where it `stands`, those its elaboration decides. What a written binder is read by rests on every proof the declaration holds having been read, so one refused, withheld or held with a goal is told of no binder: it was not read whole, and a binder nothing reads in it may be one its mended text does, as a `_` that binds `{}` in it may bind another type there.
    pub(crate) fn lints_in(
        &mut self,
        names: &[Global],
        written: &[Global],
        stands: bool,
    ) -> Vec<Lint> {
        let classes = self
            .classes_in(names)
            .into_iter()
            .map(|(name, place, class)| ((name, place), class))
            .collect::<BTreeMap<_, _>>();
        let credited = self.credited_in(names).into_iter().collect::<BTreeSet<_>>();
        let facts = self.facts_credited();
        // A declaration's names share what it minted, so the one it is written as holds the sites of every one.
        let minted = Rc::clone(&self.underway.minted);
        let informing = self.underway.sites.take_informing(|declaration| {
            declaration.is_some_and(|declaration| names.contains(&declaration))
        });
        // A case a `let` holds is not asked: the `let` that settles a type is no longer among the sites.
        let informs =
            |at: &LonePlace| matches!(at, LonePlace::Head(head) if informing.contains(head));
        let sites = written
            .iter()
            .flat_map(|name| minted.of(name).unread.iter())
            .filter(|site| deletable(site, &informing))
            .cloned()
            .collect::<Vec<_>>();
        let lowered = written
            .iter()
            .flat_map(|name| minted.of(name).lints.iter().cloned());
        let lone = self.take_lone_arms(|declaration| {
            declaration.is_some_and(|declaration| names.contains(&declaration))
        });

        let lints = site_lints(
            &sites,
            &lone,
            |arm| {
                self.typing.frames.read_any(&arm.frames)
                    || !arm.idle && names.iter().any(|name| arm.body.mentions_declaration(name))
                    || informs(&arm.at)
            },
            |binder| {
                binder
                    .declaration
                    .is_some_and(|name| credited.contains(&(name, binder.ordinal)))
            },
            |binder| classes.get(&(binder.declaration?, binder.ordinal)).copied(),
            |binder| {
                facts
                    .get(&(binder.declaration, binder.ordinal))
                    .map(Vec::as_slice)
            },
        )
        .into_iter()
        .filter(|_| stands)
        .chain(lowered)
        .collect();
        self.forget_watched_once_decided();

        lints
    }

    /// Hold `elaborated`, the declarations elaborated by a walk that hands back no module, with `traces`, the walk's, for [`Context::observed`] to hand out.
    pub(crate) fn hold_elaborated(&mut self, elaborated: Declarations, traces: Traces) {
        self.underway.elaborated = Some((elaborated, traces));
    }

    /// Hold the binder lints of every declaration `traces` holds, the walk's as it ends, for [`Context::observed`] to hand out whatever the walk concluded.
    pub(crate) fn hold_lints(&mut self, traces: &Traces) {
        self.underway.held = traces
            .declarations()
            .flat_map(|(_, record)| record.concluded().lints.iter().cloned())
            .collect();
    }

    /// What elaboration concluded of an entry's final term, whose attempt stands: the type each place its text writes settled at, the type each of its written binders was opened at, read before its lints take the sites, what each word it resolved names, and those lints, where it is read `whole`: one holding a goal is told no binder lint. It declares nothing, and states nothing of a kept representation.
    pub(crate) fn entry_concluded(&mut self, whole: bool) -> Concluded {
        let binders = self.binders_of(Option::is_none);
        let lints = match whole {
            true => self.entry_lints(),
            false => Vec::new(),
        };

        Concluded {
            lints,
            settled: self.take_settled(),
            binders,
            resolved: self.take_resolved(),
            ..Concluded::default()
        }
    }

    /// The binder lints of an entry's final term, decided from what its lowering found no written name reads and the proofs written in it, worded by the class of each of its sites, taken out. Asked once the entry's elaboration has run, since only elaboration knows what a site binds and which binders a proof read.
    fn entry_lints(&mut self) -> Vec<Lint> {
        let opened = self.underway.sites.take(Option::is_none);
        let classes = self
            .classes_of(opened)
            .into_iter()
            .map(|((_, place), class)| (place, class))
            .collect::<BTreeMap<_, _>>();
        let credited = self.credited();
        let facts = self.facts_credited();
        let minted = Rc::clone(&self.underway.minted);
        let lone = self.take_lone_arms(Option::is_none);
        let informing = self.underway.sites.take_informing(Option::is_none);
        // A case a `let` holds is not asked: the `let` that settles a type is no longer among the sites.
        let informs =
            |at: &LonePlace| matches!(at, LonePlace::Head(head) if informing.contains(head));

        site_lints(
            minted
                .entry
                .unread
                .iter()
                .filter(|site| deletable(site, &informing)),
            &lone,
            |arm| self.typing.frames.read_any(&arm.frames) || informs(&arm.at),
            |binder| credited.contains(&(binder.declaration, binder.ordinal)),
            |binder| {
                binder
                    .declaration
                    .is_none()
                    .then(|| classes.get(&binder.ordinal).copied())
                    .flatten()
            },
            |binder| {
                facts
                    .get(&(binder.declaration, binder.ordinal))
                    .map(Vec::as_slice)
            },
        )
    }

    /// Hold `concluded`, of an entry whose attempt stands ([`Context::entry_concluded`]), for [`Context::observed`] to hand out.
    pub(crate) fn hold_entry(&mut self, concluded: Concluded) {
        self.underway.entry = concluded;
    }

    /// What this elaboration holds ([`Observed`]): the binder lints its walk held of the declarations, and what its entry's attempt concluded, where it stands, with the lints its lowering decided.
    pub fn observed(&mut self) -> Observed {
        let mut closing = std::mem::take(&mut self.underway.entry);
        let minted = Rc::clone(&self.underway.minted);
        closing.lints.extend(minted.entry.lints.iter().cloned());

        Observed {
            lints: std::mem::take(&mut self.underway.held),
            closing,
            elaborated: self.underway.elaborated.take(),
        }
    }

    /// The class each site of `opened` agrees on.
    fn classes_of(&mut self, opened: Vec<Opened>) -> BTreeMap<(Option<Global>, u32), SiteClass> {
        let mut classes = BTreeMap::<(Option<Global>, u32), Option<SiteClass>>::new();
        for site in opened {
            let class = match &site.binding {
                Binding::Let {
                    region,
                    sequences,
                    premised,
                } => {
                    let type_ = zonk_solved_term_metas(self, &site.type_);
                    let class =
                        |context: &mut Self| context.class_of(&type_, region.as_ref(), *sequences);
                    // Standing on a site's frames reads each definition they hold, so a `let` of a number, as most are, is classed where the reader stands: no premise makes a monad of a type that takes none.
                    match premised {
                        Some(frames) if !takes_no_type(&type_) => self.standing_on(frames, class),
                        _ => class(self),
                    }
                }
                Binding::Slot => Self::slot_class(&zonk_solved_term_metas(self, &site.type_)),
            };
            classes
                .entry((site.declaration, site.place))
                .and_modify(|held| {
                    if *held != class {
                        *held = None;
                    }
                })
                .or_insert(class);
        }

        classes
            .into_iter()
            .filter_map(|(site, class)| Some((site, class?)))
            .collect()
    }

    /// The class of a site opened at `type_`, decided under [`LINT_ALLOWANCE`] with the declaration's budget set aside, and whatever it solved rolled back.
    fn class_of(
        &mut self,
        type_: &Term,
        region: Option<&Term>,
        sequences: bool,
    ) -> Option<SiteClass> {
        self.aside(LINT_ALLOWANCE, |context| {
            let mark = context.solution_mark();
            let type_ = zonk_solved_term_metas(context, type_);
            let region = region.map(|region| zonk_solved_term_metas(context, region));
            let class = match context.classify(&type_, region.as_ref()) {
                Some(SiteClass::Action)
                    if !sequences || context.strands(&type_, region.as_ref()) =>
                {
                    Some(SiteClass::Stranded)
                }
                class => class,
            };
            context.rollback_solutions(mark);
            context.end_solutions(mark);
            sample!(SITES_CLASSIFY, context.typing.spend.consumed().units());

            class
        })
    }

    /// Whether `type_` is an `Io`, or a structure that wraps one in its one field and has a `Monad` of its own: an action wherever it stands, no region having to say so, which nothing but a `!` takes an answer from.
    pub(crate) fn holds_an_io(&mut self, type_: &Term) -> bool {
        self.class_of(type_, None, true) == Some(SiteClass::Action)
    }

    /// The locals opened from a written `_` that `proof`, one the elaborator wrote, reads a fact through: the local is a proof, or a field read off it in `proof` is. One it only mentions is none, as the parts of a value it writes again are, the `leaf(k, v)` an arm is of or the count a lemma is applied at.
    ///
    /// Asked where the proof is written, since a local's type is read in the scope it stands in, and on [`LINT_ALLOWANCE`]: one whose sort is open, or is not read within it, is no fact.
    pub(crate) fn facts_read(&mut self, proof: &Term) -> BTreeSet<Free> {
        let mut facts = BTreeSet::new();
        let nameless =
            |context: &Self, local: &Free| !local.nameable() && context.written_of(local).is_some();
        if !proof.mentions().locals().any(|local| nameless(self, local)) {
            return facts;
        }

        // Each node once, however many share it: `proof` holds them all while they are walked.
        let mut walked = HashSet::new();
        let mut pending = vec![proof.clone()];
        while let Some(part) = pending.pop() {
            if !part.has_local_free() || !walked.insert(part.identity()) {
                continue;
            }
            // A proof hands a fact on as an argument: one inside a value is a part of what the proof writes again.
            if matches!(
                &*part,
                Subterm::Variant(_)
                    | Subterm::Struct(_)
                    | Subterm::Tuple(_)
                    | Subterm::Intrinsic(_)
            ) {
                continue;
            }
            let Some(local) = read_off(&part) else {
                Bound::any_term(&*part, &mut |child: &Term| {
                    pending.push(child.clone());
                    false
                });
                continue;
            };
            if nameless(self, &local) && !facts.contains(&local) && self.is_a_proof(&part) {
                facts.insert(local);
            }
        }

        facts
    }

    /// Whether `part`, a local or a field read off one, is a proof, as far as [`LINT_ALLOWANCE`] tells.
    fn is_a_proof(&mut self, part: &Term) -> bool {
        self.aside(LINT_ALLOWANCE, |context| {
            let mark = context.solution_mark();
            let opened = crate::Opened::default();
            let type_ = synth_neutral(context, &Binders::default(), &opened, part);
            let proof = match type_ {
                Ok(Some(type_)) => matches!(is_prop(context, &type_), Ok(true)),
                Ok(None) | Err(_) => false,
            };
            context.rollback_solutions(mark);
            context.end_solutions(mark);

            proof
        })
    }

    /// What a slot of `type_` is to a lint: `{}` where it is written so, and nothing else asked of it.
    fn slot_class(type_: &Term) -> Option<SiteClass> {
        matches!(&**type_, Subterm::TupleType(tuple) if tuple.telescope.is_empty())
            .then_some(SiteClass::Unit)
    }

    /// What `type_` is to a lint: `{}`, an action, or neither. An action is an `Io`, a struct that wraps one in its one field, or an application of the monad of `region` — the type a `!` reads its region off — and each of the last two is a monad's, one a `Monad` witness stands at ([`has_witness_at`]): a struct over an `Io` with none is a value like another, which no `!` runs, and so is one at a variable no premise calls a monad.
    fn classify(&mut self, type_: &Term, region: Option<&Term>) -> Option<SiteClass> {
        let reduced = reduce_with(self, type_).ok()?;
        if let Subterm::TupleType(tuple) = &*reduced
            && tuple.telescope.is_empty()
        {
            return Some(SiteClass::Unit);
        }
        let head = MonadHead::of(self, &reduced).ok()??;
        if head == MonadHead::Former(HeadKey::Io) {
            return Some(SiteClass::Action);
        }
        let monad = Global::Authored(self.syntax().monad.bind.concept.qualifier());
        if !has_witness_at(self, &monad, slice::from_ref(&head)).ok()? {
            return None;
        }
        if let Some(region) = region
            && reduce_with(self, region)
                .ok()
                .and_then(|region| MonadHead::of(self, &region).ok().flatten())
                == Some(head)
        {
            return Some(SiteClass::Action);
        }

        self.wraps_an_io(&reduced, STRUCT_DEPTH)
            .then_some(SiteClass::Action)
    }

    /// Whether `type_` is an `Io`, or a struct whose one field is of a type that wraps one, through no more than `depth` structs.
    fn wraps_an_io(&mut self, type_: &Term, depth: usize) -> bool {
        let Ok(reduced) = reduce_with(self, type_) else {
            return false;
        };
        if HeadKey::of_whnf(&reduced) == Some(HeadKey::Io) {
            return true;
        }
        let Subterm::StructType(structure) = &*reduced else {
            return false;
        };
        let field = self
            .struct_decl(&structure.name)
            .filter(|declaration| depth > 0 && declaration.field_count() == 1)
            .and_then(|declaration| {
                let fields = declaration
                    .at(&structure.universes)
                    .fields_at(&structure.params)
                    .ok()?;

                Some(fields.entry_type(0)?.clone())
            });

        field.is_some_and(|field| self.wraps_an_io(&field, depth - 1))
    }

    /// Whether no `!` is known to run an action of type `type_` in `region`, the type a `!` there reads its monad off ([`bang_runs`]). What is not known here strands nothing: no region, a type whose reading is refused, and a witness the parser may not have read.
    fn strands(&mut self, type_: &Term, region: Option<&Term>) -> bool {
        region.is_some_and(|region| matches!(bang_runs(self, type_, region), Ok(false)))
    }
}

/// The local `term` is, or is read off as a field of, at any depth.
fn read_off(term: &Term) -> Option<Free> {
    let mut term = term;
    while let Subterm::Proj(Proj { head, .. }) = &**term {
        term = head;
    }

    match &**term {
        Subterm::Var(var) => var.as_free().copied(),
        _ => None,
    }
}
