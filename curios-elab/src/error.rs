mod display;
pub use display::ordinal;
use display::*;

#[cfg(test)]
mod tests;

use {
    super::{
        Answer, Context, CutShort, DEAD_ARM_ALLOWANCE, HYPOTHESES_PART, Half, Held, HeldFrames,
        OpenedBy, Pending, Refusal, Refuted, RuledOut, Stopped, ToldConditions, asked_shown,
        evaluated_for_reader, goal_shown, made_by_own, reduce_by_name, refuted_arm, written,
    },
    curios_common::{
        Code, InfixOp, Note, Plicity, Qualifier, Report, Said, Span, Symbol, variants,
    },
    curios_core::{
        ArgumentSite, Atom, Build, CalleeId, Declarations, DefinitionKind, Exhaustion, Extent,
        Free, Global, Instance, Item, LawAsked, LawOrigin, Lexicon, Mention, Places, Polarity,
        ReduceError, Shaped, Subterm, Term, UniverseConstraintOrigin, UniverseError, Universes,
        Unresolved, WitnessKey, WitnessRole, through_a_local_definition,
    },
    curios_rules::{DeclaredPart, Undescended},
    curios_surface::{
        Anchors, DisplayNames, FaithfulUniverse, Hiding, Islands, Lowered, Minted, ReaderNames,
        ReaderPosition, Rename, Spellable, Spelled, Spelling, Spellings, SyntaxName,
        SyntaxRegistry, build_rename, embed,
    },
    std::{cell::OnceCell, fmt, iter, mem, rc::Rc, slice},
};

/// What a bound reduced to, as its refusal shows it.
#[derive(Debug, Clone)]
pub struct Reduct {
    /// The proposition, evaluated as its reader can write it.
    pub shown: Reported,
    /// What it comes to whole, where `shown` keeps a call for its reader, whose value they do not write: two such values may differ in what neither call says. Read where the report is made.
    pub whole: Option<Reported>,
}

impl Reduct {
    /// The terms its refusal shows.
    fn terms(&self) -> impl Iterator<Item = &Reported> {
        iter::once(&self.shown).chain(&self.whole)
    }

    /// [`Reduct::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        iter::once(&mut self.shown).chain(&mut self.whole)
    }
}

/// A term a report shows: the term as elaboration holds it, and what it is written as where the report's reader stands, once the report is settled (`Error::settled`). A report that is not settled shows the term as it is held.
#[derive(Debug, Clone)]
pub struct Reported {
    held: Term,
    written: OnceCell<Lowered>,
}

impl Reported {
    /// The declaration `name` fills, as a report names one the reader may call.
    pub fn declaration(name: SyntaxName) -> Self {
        Term::from(Subterm::Instance(Instance {
            name: Global::Authored(name.authored()),
            universes: Universes::levels(Vec::new()),
        }))
        .into()
    }

    /// The term as elaboration holds it.
    pub fn held(&self) -> &Term {
        &self.held
    }

    /// The term as the report shows it.
    pub fn written(&self) -> &Lowered {
        self.written.get_or_init(|| embed(&self.held))
    }

    /// What the report shows, paired with the spelling it renders under.
    pub fn spelled(&self, spelling: &Rc<Spelling>) -> Spelled<'_, Lowered> {
        self.written().spelled(spelling)
    }

    /// The held term as `rewrite` makes it again, what it was written as forgotten with it.
    pub fn rewrite(&mut self, rewrite: impl FnOnce(&Term) -> Term) {
        self.held = rewrite(&self.held);
        self.written = OnceCell::new();
    }

    /// What the report shows, as `write` writes the held term.
    pub fn write(&mut self, write: impl FnOnce(&Term) -> Lowered) {
        self.written = OnceCell::from(write(&self.held));
    }
}

impl<T: Into<Term>> From<T> for Reported {
    fn from(term: T) -> Self {
        Self {
            held: term.into(),
            written: OnceCell::new(),
        }
    }
}

/// Two are one where they hold one term: what each is written as is read off the term and where its reader stands.
impl PartialEq for Reported {
    fn eq(&self, other: &Self) -> bool {
        self.held == other.held
    }
}

/// Where a refused comparison parted beneath what was written ([`Error::TypeMismatch`]): the pair it parted on, and each definition it unfolded on the way there, in the order it unfolded them.
#[derive(Clone, Debug)]
pub struct Parted {
    pub pair: [Reported; 2],
    pub unfolded: Vec<Reported>,
    /// Where the pair is two numbers a law of the ring holds equal, what proves the two equal and what takes a value from one to the other.
    pub law: Option<[Reported; 2]>,
}

impl Parted {
    /// The pair and the definitions unfolded, as a report shows them.
    fn terms(&self) -> impl Iterator<Item = &Reported> {
        self.pair
            .iter()
            .chain(&self.unfolded)
            .chain(self.law.iter().flatten())
    }

    /// [`Parted::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        self.pair
            .iter_mut()
            .chain(&mut self.unfolded)
            .chain(self.law.iter_mut().flatten())
    }
}

/// An arm around an error, as the report on the error tells it: what [`Error::InArms`] holds of each.
#[derive(Clone, Debug)]
pub enum EnclosingArm {
    /// An arm that is never taken, or one alternative of it, with the reason. What the arm rests on fails there: a proof resting on its guard, no checker recording an equation under a spelling that names neither a local nor a recursion not shown to end, and a fact read off an index its scrutinee does not have, a case whose indices clash being checked with none solved.
    Dead(RuledOut, DeadArm),
    /// An arm of several alternatives, whose body is typed once for each, under that one's cases: the alternative the error was raised under, as it is written, which a reader of the body alone could not tell.
    Alternative(String),
    /// The same, by the place it is written: what a report made once the arm has closed has of it.
    AlternativeAt(Extent),
}

impl EnclosingArm {
    /// The terms the report shows of it.
    fn terms(&self) -> impl Iterator<Item = &Reported> {
        let dead = match self {
            Self::Dead(_, dead) => Some(dead),
            Self::Alternative(_) | Self::AlternativeAt(_) => None,
        };

        dead.into_iter().flat_map(DeadArm::terms)
    }

    /// [`EnclosingArm::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let dead = match self {
            Self::Dead(_, dead) => Some(dead),
            Self::Alternative(_) | Self::AlternativeAt(_) => None,
        };

        dead.into_iter().flat_map(DeadArm::terms_mut)
    }
}

/// Why an arm is never taken, as a report on an error raised in it says: what [`EnclosingArm::Dead`] holds.
///
/// `called` is each part of the value the scrutinee is that a call computes, which a match without the arm would compute again: with none, the arm may be left out.
#[derive(Clone, Debug)]
pub enum DeadArm {
    /// The guard of `arm` is always `case`, a case other than the one that arm assumes.
    Guard {
        arm: Whose,
        guard: Reported,
        case: Reported,
        called: Vec<Reported>,
    },
    /// The scrutinee of `arm` is written as a value, `scrutinee`, which is never `asked`, the case that arm assumes.
    Written {
        arm: Whose,
        scrutinee: Reported,
        asked: Reported,
        called: Vec<Reported>,
    },
    /// The arm's case is of type `case` and its scrutinee of type `scrutinee`, one family at indices that clash, so the arm may be left out.
    Indices { case: Reported, scrutinee: Reported },
    /// No value meets the arm's facts and those of the arms around it together, so the arm may be left out.
    Facts,
}

/// Which arm's guard or scrutinee says that an arm is never taken.
#[derive(Clone, Copy, Debug)]
pub enum Whose {
    /// The arm's own.
    Own,
    /// That of an arm around it, whose case the arm contradicts. `excuses` says whether the guard rules the case out by itself, so that the arm may be left out: guards that contradict one another alone leave no arm out.
    Around { excuses: bool },
    /// The arm is the right side of `op`, a `&&` or a `||`, and its reader wrote none: `own` where the left side says so, and a guard around the operator otherwise.
    RightSide { op: InfixOp, own: bool },
}

impl DeadArm {
    /// The reason, told of the right side of `op` where the arm is that. One its indices rule out is an arm a program wrote, a truth value having none.
    pub fn told_after(mut self, op: Option<InfixOp>) -> Self {
        if let Some(op) = op
            && let Self::Guard { arm, .. } | Self::Written { arm, .. } = &mut self
        {
            *arm = Whose::RightSide {
                op,
                own: matches!(arm, Whose::Own),
            };
        }

        self
    }

    /// The terms the reason shows.
    fn terms(&self) -> impl Iterator<Item = &Reported> {
        let (shown, called) = match self {
            Self::Guard {
                arm: _,
                guard,
                case,
                called,
            } => (vec![guard, case], called.as_slice()),
            Self::Written {
                arm: _,
                scrutinee,
                asked,
                called,
            } => (vec![scrutinee, asked], called.as_slice()),
            Self::Indices { case, scrutinee } => (vec![case, scrutinee], Default::default()),
            Self::Facts => Default::default(),
        };

        shown.into_iter().chain(called)
    }

    /// [`DeadArm::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let (shown, called) = match self {
            Self::Guard {
                arm: _,
                guard,
                case,
                called,
            } => (vec![guard, case], called.as_mut_slice()),
            Self::Written {
                arm: _,
                scrutinee,
                asked,
                called,
            } => (vec![scrutinee, asked], called.as_mut_slice()),
            Self::Indices { case, scrutinee } => (vec![case, scrutinee], Default::default()),
            Self::Facts => Default::default(),
        };

        shown.into_iter().chain(called)
    }
}

/// What a leaf no arm reaches says of itself, which its refusal is built from: at once, where the facts in scope settle nothing and nothing they hold is open, or from the report of the slot the leaf waited behind, whose birth record keeps it.
#[derive(Clone, Debug)]
pub enum Unreached {
    /// A case no row reaches, or a constructor no row names, beside the scrutinee's `indices`, which inversion alone excuses a case by, where its family has any.
    Uncovered {
        value: String,
        indices: Vec<Term>,
        uncomputed: Option<Uncomputed>,
    },
    /// What the guards of `guarded`, the last row that reaches the value, leave, refused at that row's body.
    Guarded {
        value: String,
        guarded: String,
        at: Option<Extent>,
        uncomputed: Option<Uncomputed>,
    },
}

/// The guards around a case no arm matches, or in scope of a bound nothing discharged, that were not computed on as much as their declaration's budget, each once. One may rule the case out, or prove the bound, so a refusal that holds any is the budget's ([`Exhaustion`]), told as the case or the bound.
///
/// **Which of several is the slow one is not known.** Two that match on one local are compared arm by arm where either is reduced, so a quick one may run out on another's account, and the report says no more than that one of them is slow.
#[derive(Clone, Debug)]
pub struct Uncomputed {
    /// Each guard as its arm wrote it, never none.
    pub guards: Vec<Reported>,
    /// The budget's refusal of the first that was asked.
    pub refusal: Box<ReduceError>,
}

impl Unreached {
    /// Where the refusal stands where it names a place of its own: a guarded row's body.
    pub fn at(&self) -> Option<Extent> {
        match self {
            Self::Uncovered { .. } => None,
            Self::Guarded { at, .. } => *at,
        }
    }

    /// The refusal of the case, over what the search said of the facts in scope. A guard the search did not compute may rule the case out as one asked about it may, and is told as one where none of those ran out: what the search read is the same guards as the case left them, so the two told together would name one twice.
    pub fn refused(&self, mut refusal: Refusal) -> Error {
        let unread = refusal.take_uncomputed();
        let refusal = Box::new(refusal);
        match self {
            Self::Uncovered {
                value,
                indices,
                uncomputed,
            } => Error::MatrixUncovered {
                value: value.clone(),
                beside: Vec::new(),
                more: 0,
                indices: indices.clone(),
                refusal,
                uncomputed: uncomputed.clone().or(unread),
            },
            Self::Guarded {
                value,
                guarded,
                at,
                uncomputed,
            } => Error::MatrixGuarded {
                value: value.clone(),
                guarded: guarded.clone(),
                refusal,
                uncomputed: uncomputed.clone().or(unread),
            }
            .at_opt(*at),
        }
    }
}

/// Where the reader of an error stands ([`Error::InScope`]): the witness binders and the locals in scope where it arose, outermost first, and, until the error is settled where it is final (`Error::settled`), the frames it arose in, which settling stands on. A settled error lets its frames go, so nothing of them outlives the refusal; the locals are read off them where the scope is held, so a report spells a global past one a local hides whenever it is made.
#[derive(Debug, Clone)]
pub struct ReaderScope {
    witnesses: Rc<[Free]>,
    locals: Rc<[Free]>,
    /// The declaration each local that names a member of a recursion stands for (`Context::members_named`), which the reader writes it as.
    members: Rc<[(Free, Global)]>,
    /// The member of a recursion whose frames these are, which the reader stands in, and not in whichever declaration the recursion is known by.
    member: Option<Global>,
    frames: Option<HeldFrames>,
}

impl ReaderScope {
    /// The scope of a judgment standing in `frames`, `witnesses` its witness binders and `members` what the locals that name a recursion's members stand for.
    pub fn held(witnesses: Vec<Free>, members: Rc<[(Free, Global)]>, frames: HeldFrames) -> Self {
        Self {
            witnesses: Rc::from(witnesses),
            locals: frames.locals().copied().collect(),
            members,
            member: frames.member().copied(),
            frames: Some(frames),
        }
    }

    /// Whether this scope says nothing a report's reader would not know at the top of their declaration.
    fn is_empty(&self) -> bool {
        self.witnesses.is_empty()
            && self.locals.is_empty()
            && self.member.is_none()
            && self.frames.as_ref().is_none_or(HeldFrames::is_empty)
    }
}

/// One member of an [`Error::DeclarationCycle`]: a declaration by its name, or a witness, which a reader knows by the type it is declared at and a report places by its identity.
#[derive(Debug, Clone)]
pub enum CycleMember {
    /// A definition, by its name.
    Named(Global),
    /// A type or a concept, by its former's name.
    Former(Global),
    Witness {
        name: Global,
        type_: Box<Reported>,
    },
    /// A witness of a cycle found before any member of it elaborated, by the type its declaration writes.
    WrittenWitness {
        name: Global,
        type_: Box<Lowered>,
    },
}

impl CycleMember {
    /// Each name `item` declares, as a cycle holds it: a definition, a `foreign` and a former by its name, and a witness, which has none, by the type it is declared at.
    fn declared_by(item: &Item<Lowered>) -> Vec<Self> {
        let defined = item
            .definitions()
            .into_iter()
            .map(|definition| match definition.kind {
                DefinitionKind::Witness => CycleMember::WrittenWitness {
                    name: definition.name,
                    type_: Box::new(definition.type_),
                },
                _ => CycleMember::Named(definition.name),
            });
        let formers = item
            .nominals()
            .into_iter()
            .map(|(name, _)| CycleMember::Former(*name));
        let foreign = item
            .foreign()
            .map(|foreign| CycleMember::Named(foreign.name));

        defined.chain(formers).chain(foreign).collect()
    }

    /// Where a report places it.
    fn name(&self) -> &Global {
        match self {
            CycleMember::Named(name)
            | CycleMember::Former(name)
            | CycleMember::Witness { name, .. }
            | CycleMember::WrittenWitness { name, .. } => name,
        }
    }

    /// How a report names it: a declaration by its name, a witness by the type it is declared at.
    fn spelled(&self, spelling: &Rc<Spelling>) -> String {
        let stated = self.stated(spelling);
        match self {
            CycleMember::Named(_) | CycleMember::Former(_) => stated,
            CycleMember::Witness { .. } | CycleMember::WrittenWitness { .. } => {
                format!("the witness of {stated}")
            }
        }
    }

    /// How a line that says what one needs of another names it: by its name, or by the type alone.
    fn stated(&self, spelling: &Rc<Spelling>) -> String {
        match self {
            CycleMember::Named(name) | CycleMember::Former(name) => {
                format!("`{}`", spelling.symbol(name))
            }
            CycleMember::Witness { type_, .. } => Code(type_.spelled(spelling)).to_string(),
            CycleMember::WrittenWitness { type_, .. } => Code(type_.spelled(spelling)).to_string(),
        }
    }
}

/// What one declaration of a cycle needs of the next, a line of its report.
#[derive(Debug, Clone)]
pub struct CycleNeed {
    /// The names of what needs it: one declaration's, or a recursion's.
    by: Vec<CycleMember>,
    of: CycleMember,
    why: CycleReason,
}

/// Why a declaration of a cycle needs the next.
#[derive(Debug, Clone)]
pub enum CycleReason {
    /// It writes its name.
    Names,
    /// A goal of `callee`'s slot, `role`, resolves to it. `own` where the callee is the concept the declaration is a witness of, so that what the slot is to the callee it is to the declaration.
    Goal {
        callee: Box<Callee>,
        role: Option<Box<WitnessRole>>,
        own: bool,
    },
    /// It was read on the way to something else, by no goal and under no name the declaration writes.
    Reads,
}

impl CycleNeed {
    /// What the declarations `by` need of `next`, by the name `name` one of the latter declares.
    pub fn new<'a>(
        by: impl IntoIterator<Item = &'a Item<Lowered>>,
        next: impl IntoIterator<Item = &'a Item<Lowered>>,
        name: Global,
        why: CycleReason,
    ) -> Self {
        Self {
            by: by.into_iter().flat_map(CycleMember::declared_by).collect(),
            // A constructor and a concept's method are names of their own, and no members a cycle lists.
            of: next
                .into_iter()
                .flat_map(CycleMember::declared_by)
                .find(|member| *member.name() == name)
                .unwrap_or(CycleMember::Named(name)),
            why,
        }
    }

    /// Whether what this says names a declaration of `item`.
    pub fn names(&self, item: &Item<Lowered>) -> bool {
        let declared = CycleMember::declared_by(item);

        self.by
            .iter()
            .chain([&self.of])
            .any(|told| declared.iter().any(|member| member.name() == told.name()))
    }
}

/// What a pattern takes apart, as a report on a column whose patterns disagree names it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PatternShape {
    /// A tuple of this many fields.
    Tuple(usize),
    /// A structure, by its head as the pattern writes it.
    Structure(String),
    /// A value of a family, by one of its constructors.
    Constructor,
    Truth,
    /// A number, or a character, which is dispatched on by its scalar value.
    Number,
    Text,
    List,
    Bytes,
}

/// The keyword a record type is declared with, by which a report names it: a concept is a record, as a struct is.
#[derive(Clone, Copy, Debug)]
pub enum RecordKeyword {
    Struct,
    Concept,
}

impl fmt::Display for RecordKeyword {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            RecordKeyword::Struct => "struct",
            RecordKeyword::Concept => "concept",
        })
    }
}

/// One written goal's entry in an [`Error::Goals`] batch: its occurrence extent, the local scope frozen at its birth, its expected type, and the solution unification committed (if any). Scope binders are free `Var` terms (not raw strings) for the same pretty-rename reason as [`Error::Goal`], an unnameable binder's line spelling `_` the way source does where no other term the report shows mentions it; every term is display-ready — tolerantly materialized, so committed substitutions appear while goal-origin and unsolved metavariables stay visible.
#[derive(Debug)]
pub struct GoalReport {
    extent: Option<Extent>,
    /// The definition the goal was written in (the entrypoint's final term when `None`) and the witness binders in scope there, outermost first: the reader position its report is spelled for.
    owner: Option<Global>,
    witnesses: Rc<[Free]>,
    /// The declaration each local that names a member of a recursion stands for (`Context::members_named`), which the reader writes it as.
    members: Rc<[(Free, Global)]>,
    scope: Vec<(Reported, Reported)>,
    goal: Reported,
    solution: Option<Reported>,
    /// Conversions the item drain could not decide because this goal (perhaps with others) was all that held them up, each as the two sides that must become equal — rendered as `? such that` lines. What tells the reader of `Eq/cong(?, ih)` that the hole has to send `double(p)` to `double(p) + 2`.
    obligations: Vec<(Reported, Reported)>,
    /// Sandboxed candidate fits for an unsolved goal, display-ready and rendered as `? ≈` lines; empty for a solved goal. Observation-only: the compiler re-checks whatever the author pastes.
    candidates: Vec<Lowered>,
    /// What would have filled the goal says of it, where the goal is a bound: that it follows, from the facts in scope it names, or the refusal of the procedure that proves a bound from them, rendered as a refused bound's report renders it.
    answer: Option<Answer>,
    /// Whether what the report asked was not asked to its end, its budget spent.
    ran_out: bool,
}

impl GoalReport {
    /// Where the goal's reader stands: the definition it was written in, the witness binders in scope there, and the locals of its scope.
    pub(crate) fn reader(&self) -> ReaderPosition {
        ReaderPosition {
            owner: self.owner,
            witnesses: Rc::clone(&self.witnesses),
            locals: self
                .scope
                .iter()
                .filter_map(|(name, _)| match &**name.held() {
                    Subterm::Var(var) => var.as_free().copied(),
                    _ => None,
                })
                .collect(),
        }
    }

    /// Whether a term this report shows beside its scope's lines mentions `binder`: a scope binder's type, the goal, the solution, an obligation, a candidate, or a fact the bound's answer names. Where one does, the printer names the binder there, and a binder no source spells is named on its own line the same way.
    fn mentions(&self, binder: &Free) -> bool {
        let mentions = |term: &Reported| term.written().mentions_free(binder);
        self.scope.iter().any(|(_, type_)| mentions(type_))
            || mentions(&self.goal)
            || self.solution.as_ref().is_some_and(mentions)
            || self
                .obligations
                .iter()
                .any(|(this, that)| mentions(this) || mentions(that))
            || self
                .candidates
                .iter()
                .any(|candidate| candidate.mentions_free(binder))
            || self.answer.iter().flat_map(Answer::terms).any(mentions)
    }

    /// The report of a goal as it stands, with nothing said beside it ([`GoalReport::beside`]).
    pub fn new(
        extent: Option<Extent>,
        owner: Option<Global>,
        witnesses: Rc<[Free]>,
        scope: Vec<(Reported, Reported)>,
        goal: Reported,
        solution: Option<Reported>,
    ) -> Self {
        Self {
            extent,
            owner,
            witnesses,
            members: Rc::default(),
            scope,
            goal,
            solution,
            obligations: Vec::new(),
            candidates: Vec::new(),
            answer: None,
            ran_out: false,
        }
    }

    /// The report with what is said beside the goal: the conversions it holds up, the candidates that fit it, and what would have filled it says of it.
    pub fn beside(
        self,
        obligations: Vec<(Reported, Reported)>,
        candidates: Vec<Lowered>,
        answer: Option<Answer>,
    ) -> Self {
        Self {
            obligations,
            candidates,
            answer,
            ..self
        }
    }

    /// The report, saying that it may leave something out where `ran_out` says that its budget was spent.
    pub fn running_out(self, ran_out: bool) -> Self {
        Self { ran_out, ..self }
    }

    /// The report with no line for a local of `unreached`, those nothing its reader writes reaches in the order they were bound, that no term it shows mentions: a goal lists what its reader can use. The last bound is asked first, since a type names only what was bound ahead of it.
    pub fn less(mut self, unreached: &[Free]) -> Self {
        for binder in unreached.iter().rev() {
            if !self.mentions(binder) {
                self.scope
                    .retain(|(name, _)| *name.held() != Term::free_var(binder));
            }
        }

        self
    }

    /// The report with `members`, what each local that names a member of a recursion stands for.
    pub fn naming(self, members: Rc<[(Free, Global)]>) -> Self {
        Self { members, ..self }
    }

    /// The axis-(a) rename map for this one report: built over the names *it* mentions, so a binder is suffixed only against a collision the reader can see from this goal. A batch-wide map — the one [`Error::rename_map`] builds for every other error — would rename the second of two functions' `n` to `n2`, a collision with a binder that belongs to a different goal's scope and appears nowhere in this one.
    fn rename_map(&self, spelling: &Spelling) -> Rc<Rename> {
        let mut names = DisplayNames::default();
        for (name, type_) in &self.scope {
            names.add(name.written());
            names.add(type_.written());
        }
        names.add(self.goal.written());
        if let Some(solution) = &self.solution {
            names.add(solution.written());
        }
        for (this, that) in &self.obligations {
            names.add(this.written());
            names.add(that.written());
        }
        for candidate in &self.candidates {
            names.add(candidate);
        }
        for term in self.answer.iter().flat_map(Answer::terms) {
            names.add(term.written());
        }
        Rc::new(build_rename(&names, spelling))
    }
}

/// The embedding-specific half of a missing-witness report, computed when the unresolved goal is the registry's `Lift`: the two monads, whether the source is a monad at all, and any chain of declared edges connecting the pair — each fact the report needs to steer the fix (declare the edge, fix the action, or spell the composite) without the reader reconstructing the table.
#[derive(Debug)]
pub struct EmbeddingDiagnosis {
    source: Box<Reported>,
    target: Box<Reported>,
    /// The goal spelled with the monads the auto-lift named as written, which the report leads with in place of the goal unification solved — present where the site recorded them.
    goal: Option<Box<Reported>>,
    /// The edge itself where the source or the target is a variable: no declaration states an edge of one, so it is a premise, taken where the variable is bound.
    premise: Option<Box<Reported>>,
    /// The declared edges that lead from source to target by way of another monad, each hop `(key display, declaring module)`: they exist and were never composed, since embeddings never chain automatically. Empty where none lead there, and where one edge goes all the way, which is told as the witness it is ([`AtKey`]).
    chain: Vec<(String, Qualifier)>,
    /// What the report offers where no edge between the two is to be declared.
    offer: Option<Box<Offer>>,
    /// Whether a `!` runs the action, the one site that records what it embeds; `false` for an embedding written out, `Monad/lift(action)`.
    sequenced: bool,
}

impl EmbeddingDiagnosis {
    pub fn new(
        source: Term,
        target: Term,
        goal: Option<Box<Term>>,
        premise: Option<Box<Term>>,
        chain: Vec<(String, Qualifier)>,
        offer: Option<Box<Offer>>,
        sequenced: bool,
    ) -> Self {
        Self {
            source: Box::new(source.into()),
            target: Box::new(target.into()),
            goal: goal.map(|goal| Box::new((*goal).into())),
            premise: premise.map(|premise| Box::new((*premise).into())),
            chain,
            offer,
            sequenced,
        }
    }

    /// The terms it shows.
    fn terms(&self) -> impl Iterator<Item = &Reported> {
        let Self {
            source,
            target,
            goal,
            premise,
            chain: _,
            offer,
            sequenced: _,
        } = self;

        [source, target]
            .into_iter()
            .chain(goal)
            .chain(premise)
            .map(|term| &**term)
            .chain(offer.iter().flat_map(|offer| offer.terms()))
    }

    /// [`EmbeddingDiagnosis::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let Self {
            source,
            target,
            goal,
            premise,
            chain: _,
            offer,
            sequenced: _,
        } = self;

        [source, target]
            .into_iter()
            .chain(goal)
            .chain(premise)
            .map(|term| &mut **term)
            .chain(offer.iter_mut().flat_map(|offer| offer.terms_mut()))
    }
}

/// What an embedding's report offers its reader where no edge between the two monads is to be declared.
#[derive(Debug)]
pub enum Offer {
    /// The action's type is no monad's, a former with no `Monad` witness: no region sequences it, and an edge out of it could never be declared, so suggesting one would be a trap.
    Nowhere,
    /// The two are of two families: each of `passages` takes the action to one its region sequences, and a region of the action's own `family` sequences it as it stands.
    Elsewhere {
        family: WitnessKey,
        passages: Vec<Passage>,
    },
    /// The two are one family, apart in one argument, `Try(Nat, A)` and `Try(Str, A)` in their failure: that argument as the action holds it and as its region does, and what takes the action from the one to the other. An edge joins two families, and this one has none into itself.
    Within {
        action: Reported,
        region: Reported,
        passages: Vec<Passage>,
    },
}

impl Offer {
    /// The terms it shows. A family is a key, and a passage's function a global the report spells as a symbol.
    fn terms(&self) -> impl Iterator<Item = &Reported> {
        let (apart, passages) = match self {
            Self::Nowhere => (None, &[][..]),
            Self::Elsewhere { passages, .. } => (None, passages.as_slice()),
            Self::Within {
                action,
                region,
                passages,
            } => (Some([action, region]), passages.as_slice()),
        };

        apart
            .into_iter()
            .flatten()
            .chain(passages.iter().map(|passage| &passage.answer))
    }

    /// [`Offer::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let (apart, passages) = match self {
            Self::Nowhere => (None, &mut [][..]),
            Self::Elsewhere { passages, .. } => (None, passages.as_mut_slice()),
            Self::Within {
                action,
                region,
                passages,
            } => (Some([action, region]), passages.as_mut_slice()),
        };

        apart
            .into_iter()
            .flatten()
            .chain(passages.iter_mut().map(|passage| &mut passage.answer))
    }
}

/// The witness declared at the key of a goal it did not answer: what a missing-witness report says of it, so that its reader meets the witness that stands and what sets it apart, and is not sent to declare another.
#[derive(Debug)]
pub struct AtKey {
    /// The type it is declared at, which states what it asks.
    pub declared: Reported,
    pub module: Qualifier,
    /// Whether a part of the goal is not settled and nothing settled parts the two, so that the witness waits for it and does not refuse.
    pub open: bool,
    /// The first argument the two part in, from zero, where the key has several: as the goal has it, and as the witness does once the arguments before it are the goal's.
    pub apart: Option<(usize, [Reported; 2])>,
}

/// What a report on a missing witness says of the tables beside the goal's key, of which one thing alone is told.
#[derive(Debug)]
pub enum Near {
    /// The key holds an argument nothing inferred, and a witness answers it once that is known: the report is of the argument.
    Open(Box<OpenKey>),
    /// A witness is declared at the key and did not answer the goal. Its labels are then no reason, and none is to be declared there.
    Declared(Box<AtKey>),
    /// The key is a labeled tuple's shape, and a witness is declared at its bare twin.
    Labeled(Box<ShapeDiagnosis>),
}

impl AtKey {
    /// The terms it shows.
    fn terms(&self) -> impl Iterator<Item = &Reported> {
        [&self.declared]
            .into_iter()
            .chain(self.apart.iter().flat_map(|(_, sides)| sides))
    }

    /// [`AtKey::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        [&mut self.declared]
            .into_iter()
            .chain(self.apart.iter_mut().flat_map(|(_, sides)| sides))
    }
}

/// A function a report names where an action stands with no edge to carry it, found by its type among the declarations beside the action's family (`passages`): the function, a global the reader's own imports spell, and the type of a call of it on the action.
#[derive(Debug)]
pub struct Passage {
    function: Term,
    answer: Reported,
}

impl Passage {
    pub fn new(function: Term, answer: Term) -> Self {
        Self {
            function,
            answer: answer.into(),
        }
    }
}

/// The functions a report names where `+` meets text, each a global the reader's own imports spell: the one that joins two, and the one that builds a text from a format.
#[derive(Debug)]
pub struct Joining {
    concat: Term,
    render: Term,
}

impl Joining {
    pub fn new(concat: Term, render: Term) -> Self {
        Self { concat, render }
    }
}

/// What a missing witness was needed for, where its goal's concept is one the compiler resolves for a form of its own: the report then says what that form wanted, in place of the premise of a call the author never wrote.
#[derive(Debug)]
pub enum Need {
    /// To carry an action into its region: the goal is the registry's `Lift`.
    Embedding(Box<EmbeddingDiagnosis>),
    /// To execute what closes a program: the goal is the registry's `Program`, at this type.
    Closing(Box<Reported>),
    /// To execute a description of a test as a program: the goal is the registry's `Program` at the registry's `Test`, which a `test` declaration states and only `curios test` runs.
    Testing(Box<Reported>),
    /// To add two texts: the goal is the registry's `Add` at `/std/Str`, which is no operator's carrier.
    Joining(Box<Joining>),
}

/// How a program states a witness the compiler writes the body of, where one is missing: by the goal itself, or, where its type takes arguments, by that type at variables of the witness's own, which the report has no names for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Derivable {
    Whole,
    Applied,
}

/// The half of a missing-witness report that names an argument its key holds open, computed when nothing inferred that argument and a witness of the concept agrees with the key at every argument that is known: what the reader owes is the argument, not a witness.
#[derive(Debug)]
pub struct OpenKey {
    /// The concept the goal wants a witness of.
    pub concept: Global,
    /// Where the first argument nothing inferred stands in the key, from zero.
    pub position: usize,
    /// A key a witness stands under that agrees with the wanted one at every argument it knows.
    pub answered: WitnessKey,
}

/// The half of a missing-witness report that tells of a guess: a function over types the goal is at was taken for the one of a type's last argument, nothing its statement holds saying which it is, and a witness answers the goal at another.
#[derive(Debug)]
pub struct Guessed {
    /// The implicit argument the function was taken for.
    pub parameter: Symbol,
    /// The function, as the goal is shown with it.
    pub function: Reported,
    /// A name whose type, written beside it, would say the function.
    pub bound: Option<Free>,
    /// The concept, where a superclass over the function alone would say it and the reader may write one.
    pub concept: Option<Global>,
}

impl Guessed {
    fn terms(&self) -> impl Iterator<Item = &Reported> {
        iter::once(&self.function)
    }

    /// [`Guessed::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        iter::once(&mut self.function)
    }
}

/// The shape-specific half of a missing-witness report, computed when the unresolved goal keys on a *labeled* tuple shape and the same key with every label dropped does have a witness. Labels are part of a tuple type's identity, which is the surprise an anonymous-shape key has; a reader who meets it deserves the rule rather than a bare miss.
#[derive(Debug)]
pub struct ShapeDiagnosis {
    wanted: WitnessKey,
    bare: WitnessKey,
    /// Whether the program may declare the witness the goal wants, which the orphan rule says: where it may not, the report asks for none.
    declarable: bool,
}

impl ShapeDiagnosis {
    pub fn new(wanted: WitnessKey, bare: WitnessKey, declarable: bool) -> Self {
        Self {
            wanted,
            bare,
            declarable,
        }
    }
}

/// One still-unsolved metavariable a postponed conversion watched, by what it is: what a reader can act on.
#[derive(Debug, Clone)]
pub enum Watched {
    /// An argument a call or a literal left out, by the slot it was inserted at. `written` where a call the program wrote holds the slot, so writing the argument there is a way out; the `bind` a `!` is elaborated as is no such call.
    Implicit { slot: ArgumentSlot, written: bool },
    /// A witness argument of a callee, by what its slot is to the callee where something states it, worded where the report is made: `its 2nd 'use' premise`.
    Witness {
        callee: Callee,
        role: Option<WitnessRole>,
    },
    /// The type of a parameter, a type left to inference: described where it was found, since nothing about it needs a position or names a declaration.
    Described(String),
    /// A written goal `?`, which a reader knows by where it was written: its extent, which the report notes as a second place.
    Goal(Option<Extent>),
}

/// The name of a value whose type nothing has settled ([`Error::UndeterminedType`]), by what binds it, since a type is written beside a lambda's or a `let`'s binder and nowhere inside a pattern.
#[derive(Debug, Clone, Copy)]
pub enum UntypedName {
    /// One a type may be written beside, where it is bound.
    Binder(Free),
    /// One a pattern binds, whose type is read off the value the pattern matches.
    Pattern(Free),
}

/// A use of a value that its type alone gives a meaning ([`Error::UndeterminedType`]).
#[derive(Debug, Clone)]
pub enum TypedUse {
    /// A field of it read, as it is written after the dot: a label or a place.
    Field(String),
    /// A call of it.
    Call,
    /// A match on its constructor, whose arms may be `none`.
    Arms { none: bool },
    /// A structure's pattern, by the name that heads it.
    Structure(String),
    /// A tuple's pattern, of so many fields.
    Tuple(usize),
}

/// Why a derivation declined a key, at the `satisfy` extent: decided before any body is written, from the declaration's shape or from what the witnesses a derived law is proved of compute, or, of a law, where nothing proves what its body asks; a payload whose witness is merely missing is not among them — that reports through [`Error::NoWitness`] under the derivation's own provenance, since a later item may still register it.
#[derive(Debug)]
pub enum Underivable {
    /// Not a registered `induct` or `struct`: an intrinsic carrier, a tuple or function shape, a variable, or a stuck head.
    NotDeclared,
    /// A concept's own record type.
    Concept,
    /// A payload or field whose type is a sort: it is a type, which no value spells.
    TypeValued {
        constructor: String,
        payload: String,
    },
    /// A payload or field whose type reads an earlier one, `read`, where the derived body compares two values that need not share it: the two are then of two types, and no method takes both.
    Dependent {
        constructor: String,
        payload: String,
        read: String,
    },
    /// A superclass of the derived concept, `concept` at the key, resolves to a witness that computes otherwise than a derivation writes it, where the derived law is proved of what a derivation writes: a key over an order or an encoding of its own.
    Departs { concept: Global },
    /// Nothing proves a law of the operation the key resolves: the question, and of one asked part by part the part refused, where the refusal says which.
    Unproved {
        law: Rc<LawOrigin>,
        part: Option<String>,
    },
}

impl Underivable {
    /// The refusal of `law`, which `refusal` says why the procedure did not prove: `None` where it was never asked, the question having waited to the end.
    pub fn unproved(law: &Rc<LawOrigin>, refusal: Option<&Refusal>) -> Self {
        let part = match &law.asked {
            LawAsked::Parts { parts, .. } => {
                refusal.and_then(|refusal| part_refused(parts, refusal))
            }
            LawAsked::Apart { .. } | LawAsked::Itself { .. } => None,
        };

        Self::Unproved {
            law: law.clone(),
            part,
        }
    }
}

/// The part of `parts` a refusal of all of them is about: each is joined ahead of those after it, so a first half refused is the first of the parts left, and a second half refused leaves those after it. `None` where the refusal is of no one part.
fn part_refused(parts: &[String], refusal: &Refusal) -> Option<String> {
    let mut left = parts;
    let mut halves = refusal.halves();
    loop {
        match left {
            [] => return None,
            [part] => return Some(part.clone()),
            [first, after @ ..] => match halves.next()? {
                Half::First => return Some(first.clone()),
                Half::Second => left = after,
            },
        }
    }
}

/// A later explicit parameter of a callee whose type is a function type, with its name and its 0-based position among the explicit parameters: the slot a lambda handed where no function is wanted was likely meant for.
#[derive(Debug)]
pub struct FunctionTyped {
    pub callee: CalleeId,
    pub parameter: Option<String>,
    pub position: usize,
}

/// A type given where a hidden member that is a function of types was wanted applied, `Nat` where `F(s)` was. Such a member is read off a type applied to arguments its own type takes, and `given` is none.
#[derive(Debug, Clone)]
pub struct Unread {
    pub given: Box<Reported>,
    /// What the member was wanted applied to.
    pub applied: Vec<Reported>,
    pub unfit: Unfit,
    /// The concept a witness is wanted of at the member, where one is.
    pub concept: Option<Global>,
}

impl Unread {
    /// Its terms, in the order its message shows them.
    fn terms(&self) -> impl Iterator<Item = &Reported> {
        let unfit = match &self.unfit {
            Unfit::Short(_) => None,
            Unfit::Argument { argument, domain } => Some([&**argument, &**domain]),
        };

        iter::once(&*self.given)
            .chain(&self.applied)
            .chain(unfit.into_iter().flatten())
    }

    /// [`Unread::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let unfit = match &mut self.unfit {
            Unfit::Short(_) => None,
            Unfit::Argument { argument, domain } => Some([&mut **argument, &mut **domain]),
        };

        iter::once(&mut *self.given)
            .chain(&mut self.applied)
            .chain(unfit.into_iter().flatten())
    }
}

/// Why a hidden member that is a function of types is not read off a type.
#[derive(Debug, Clone)]
pub enum Unfit {
    /// The type is applied to this many arguments, fewer than the member takes.
    Short(usize),
    /// An argument the type is applied to is nothing the member takes there.
    Argument {
        argument: Box<Reported>,
        domain: Box<Reported>,
    },
}

/// Who an inserted argument was inserted for, as a report names it.
///
/// Provenance travels as a [`CalleeId`] — a function's identity, a constructor's declaration and tag, an operator, or an anonymous witness — and is read into one of these where a report is built (by `resolve`'s `callee`), so no report spells a name a program cannot write or advises a call a program cannot make.
#[derive(Debug, Clone)]
pub enum Callee {
    /// A function or constructor the program names, carried as its identity rather than its text so the report spells it under the names in scope — the shorten map and the unit's import spellings, exactly as every term in the same report is spelled.
    Function(Mention),
    /// An infix operator, beside the path of the concept method it dispatches through — the call a program can write where the operator takes no argument.
    Operator { op: InfixOp, method: Global },
    /// A constructor, named by its declaration and tag.
    Constructor { owner: Global, tag: String },
    /// An anonymous witness, named as coherence names it: by its concept and the key it occupies.
    Witness { concept: Global, key: WitnessKey },
    /// A head the program gave no name to report.
    Anonymous,
    /// A structure whose literal left a hidden field to be filled.
    Structure(Global),
}

/// The slot an inserted argument fills, as a report names it, read off the site it was inserted at (`resolve`'s `slot_of`). It keeps the mark its declaration states: a literal and a type leave out a structure's own parameters, and one of those may be plain.
#[derive(Debug, Clone)]
pub struct ArgumentSlot {
    pub callee: Callee,
    /// The binder's name, where it has one.
    pub binder: Option<String>,
    pub mark: Plicity,
}

/// What was given in the place of what was expected ([`Error::TypeMismatch`], and [`Error::Instead`] of a pattern), where a report can tell that the one is what the other is had by, or is written like it.
#[derive(Debug)]
pub enum Given {
    /// A proposition, where a proof of it was expected: `Eq()(a, b)` in the seat of its own proof.
    Proposition,
    /// A type that is no proposition, where a value of it was expected: `Nat` in a number's seat.
    Type,
    /// An action, where what it answers was expected: `Io(Nat)` in a number's seat. A `!` is the one way from the one to the other, in a body that is itself an action.
    Action,
    /// What an action answers, where the `Io` was expected: a `Nat` in the seat of an `Io(Nat)`. The declaration is the operation that makes the one of the other, `/sys/Io/pure`.
    Answer(Global),
    /// A function, where what a call of it answers was expected: `Map/empty` in the seat of a `Map(K, V)`. The function, where its caller writes no argument of it, and nothing where a parameter is theirs to write.
    Uncalled(Option<Box<Reported>>),
    /// A string literal, where a character was expected: `"a"` in the seat of `'a'`.
    Text,
    /// A value of a family, where what one constructor of it holds was expected: an `Option(Nat)` in a number's seat. The constructor's tag, `some`.
    Holding(String),
    /// A proof by computing alone, `Eq/refl()`, where the claim is proved by what fills an omitted bound: the declaration that asks for that, `/std/prove`.
    Computed(Global),
    /// The value an arm around is on, which the arm types as its case, where the type it was declared at is the one expected: a `v` that is a `Vect(0)` in the arm `nil()`, in the seat of the `Vect(n)` it was declared as. The local.
    AtItsCase(Box<Reported>),
    /// A value of another type, where one function takes it to the type expected, or to one holding a value of it: a `Nat` in a text's seat. The function, and what its call answers.
    Made(Box<Passage>),
    /// A value of another type, where a function of the reader's own unit may take it to the type expected: which one does is known once every declaration of the unit has finished, and this is then [`Given::Made`] or nothing (`Error::ask_own`). A report that shows one says nothing of it.
    Unasked(Box<Unasked>),
}

/// The question [`Given::Unasked`] is: two types and the value given, none of which names a local, as the attempt that was refused holds them.
#[derive(Debug)]
pub struct Unasked {
    pub inferred: Term,
    pub expected: Term,
    /// The value, where it stands written.
    pub value: Option<Term>,
}

impl Given {
    /// The one term what is said of it shows: what the function answers, the function to call, or the local an arm is on.
    fn terms(&self) -> impl Iterator<Item = &Reported> {
        match self {
            Self::Made(passage) => Some(&passage.answer),
            Self::AtItsCase(local) => Some(&**local),
            Self::Uncalled(function) => function.as_deref(),
            Self::Proposition
            | Self::Type
            | Self::Action
            | Self::Answer(_)
            | Self::Text
            | Self::Holding(_)
            | Self::Computed(_)
            | Self::Unasked(_) => None,
        }
        .into_iter()
    }

    /// [`Given::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        match self {
            Self::Made(passage) => Some(&mut passage.answer),
            Self::AtItsCase(local) => Some(&mut **local),
            Self::Uncalled(function) => function.as_deref_mut(),
            Self::Proposition
            | Self::Type
            | Self::Action
            | Self::Answer(_)
            | Self::Text
            | Self::Holding(_)
            | Self::Computed(_)
            | Self::Unasked(_) => None,
        }
        .into_iter()
    }
}

/// What an error holds that a walk over it reads: `E`, `T` and `R` are references to an error, a term and a refusal, shared where the walk reads ([`Error::each_part`]) and exclusive where it writes ([`Error::each_part_mut`]), and a name is only ever read.
enum Part<'e, E, T, R> {
    /// The error this one says more of: where it arose, under what and for whom.
    Context(E),
    /// The refusal of a candidate this error reports, which has a place and a reader of its own.
    Candidate(E),
    /// A member of a batch.
    Member(E),
    /// A term its message prints.
    Term(T),
    /// A type its message states, which was read for a shape it did not have, or which a mismatch sets against another: a term its message prints as well, and one that may stop at a definition nothing unfolds ([`Error::stated_types`]).
    Stated(T),
    /// What the procedure that proves a bound said, whose terms its message prints.
    Refusal(R),
    /// A callee its message names.
    Callee(&'e Callee),
    /// A callee its message names, held as Core names it.
    Site(&'e CalleeId),
    /// A metavariable its message names by whose argument it is.
    Watched(&'e Watched),
    /// What a witness was wanted for.
    Role(&'e WitnessRole),
    /// A local its message names.
    Local(&'e Free),
}

/// Every part of an error handed to `$visit`, in the order its message shows them, a reason's terms and an answer's through `$terms`: the one statement of what each variant holds, which every walk over an error reads. No variant is left to a catch-all and no field to a `..`, so one added does not compile until it is said here what it holds: a field that holds nothing a walk reads is `_`.
macro_rules! parts {
    ($error:expr, $visit:ident, $terms:ident) => {
        match $error {
            Self::Located { extent: _, error }
            | Self::InDeclaration { names: _, error }
            | Self::Stopped { stopped: _, error }
            | Self::ReportRanOut { error }
            | Self::InScope { scope: _, error } => $visit(Part::Context(error)),
            Self::Instead { given, error } => {
                for term in given.$terms() {
                    $visit(Part::Term(term));
                }
                $visit(Part::Context(error));
            }
            Self::Resting {
                type_,
                value,
                error,
            } => {
                $visit(Part::Term(type_));
                $visit(Part::Term(value));
                $visit(Part::Context(error));
            }
            Self::InArms { arms, error } => {
                for arm in arms {
                    for term in arm.$terms() {
                        $visit(Part::Term(term));
                    }
                }
                $visit(Part::Context(error));
            }
            Self::CheckedAs { site, error } => {
                $visit(Part::Site(&site.callee));
                $visit(Part::Context(error));
            }
            Self::SoughtValue {
                member,
                answer,
                error,
            } => {
                if let CycleMember::Witness { name: _, type_ } = member {
                    $visit(Part::Term(type_));
                }
                $visit(Part::Term(answer));
                $visit(Part::Context(error));
            }
            Self::BeingDeclared { member, error } => {
                $visit(Part::Local(member));
                $visit(Part::Context(error));
            }
            Self::Batch(errors) => {
                for error in errors {
                    $visit(Part::Member(error));
                }
            }
            Self::RejectedCandidate {
                watched,
                candidate,
                error,
            } => {
                $visit(Part::Watched(watched));
                $visit(Part::Term(candidate));
                $visit(Part::Candidate(error));
            }
            Self::UnboundVariable { term, why: _ } => {
                $visit(Part::Term(term));
            }
            Self::ReduceExhausted {
                term,
                matched,
                left_out: _,
                refusal: _,
            } => {
                $visit(Part::Term(term));
                if let Some(matched) = matched {
                    $visit(Part::Term(matched));
                }
            }
            Self::ConvertExhausted {
                this,
                that,
                matched,
                refusal: _,
            } => {
                $visit(Part::Term(this));
                $visit(Part::Term(that));
                if let Some(matched) = matched {
                    $visit(Part::Term(matched));
                }
            }
            Self::PostponedConversion {
                this,
                that,
                watching,
                under_refinements: _,
            } => {
                $visit(Part::Term(this));
                $visit(Part::Term(that));
                for watched in watching {
                    $visit(Part::Watched(watched));
                }
            }
            Self::PostponedCheck { expected, watching } => {
                $visit(Part::Term(expected));
                for watched in watching {
                    $visit(Part::Watched(watched));
                }
            }
            Self::TypeMismatch {
                inferred,
                expected,
                parted,
                given,
                among_arms: _,
            } => {
                $visit(Part::Stated(inferred));
                $visit(Part::Stated(expected));
                if let Some(parted) = parted {
                    for term in parted.$terms() {
                        $visit(Part::Term(term));
                    }
                }
                if let Some(given) = given {
                    for term in given.$terms() {
                        $visit(Part::Term(term));
                    }
                }
            }
            Self::NoValue {
                member,
                answer,
                tying,
                chosen: _,
                short: _,
                undescended: _,
            } => {
                if let CycleMember::Witness { name: _, type_ } = member {
                    $visit(Part::Term(type_));
                }
                $visit(Part::Term(answer));
                if let Some(tying) = tying {
                    $visit(Part::Term(tying));
                }
            }
            Self::BinderOutOfScope {
                watched,
                candidate,
                binder,
                bound: _,
            } => {
                $visit(Part::Watched(watched));
                $visit(Part::Term(candidate));
                $visit(Part::Term(binder));
            }
            Self::AmbiguousSpines {
                watched,
                one,
                another,
            } => {
                $visit(Part::Watched(watched));
                $visit(Part::Term(one));
                $visit(Part::Term(another));
            }
            Self::StrandedSequencing { sequenced, region } => {
                if let Some(sequenced) = sequenced {
                    $visit(Part::Term(sequenced));
                }
                $visit(Part::Term(region));
            }
            Self::UnembeddedAction {
                action,
                expected,
                premise,
                passages,
            } => {
                $visit(Part::Term(action));
                $visit(Part::Term(expected));
                if let Some(premise) = premise {
                    $visit(Part::Term(premise));
                }
                for Passage {
                    function: _,
                    answer,
                } in passages
                {
                    $visit(Part::Term(answer));
                }
            }
            Self::UndeterminedType {
                used: _,
                subject,
                open,
            } => {
                if let Some(UntypedName::Binder(name) | UntypedName::Pattern(name)) = subject {
                    $visit(Part::Local(name));
                }
                if let Some(open) = open {
                    $visit(Part::Watched(open));
                }
            }
            Self::NotAFunction { head_type, reduced } => {
                $visit(Part::Stated(head_type));
                if let Some(reduced) = reduced {
                    $visit(Part::Stated(reduced));
                }
            }
            Self::NotAFunctionType {
                expected,
                reduced,
                function_typed,
            } => {
                $visit(Part::Stated(expected));
                $visit(Part::Stated(reduced));
                if let Some(hint) = function_typed {
                    $visit(Part::Site(&hint.callee));
                }
            }
            Self::NotATuple {
                head_type: read,
                reduced,
                label: _,
            }
            | Self::NotListType {
                head_type: read,
                reduced,
            }
            | Self::NotAInductType {
                head_type: read,
                reduced,
                no_arms: _,
                fields: _,
            }
            | Self::NotATupleType {
                expected: read,
                reduced,
                unit_for_a_type: _,
            }
            | Self::MatrixStructHead {
                head: _,
                scrutinee: read,
                reduced,
            }
            | Self::MatrixTupleArity {
                written: _,
                fields: _,
                scrutinee: read,
                reduced,
            }
            | Self::MatrixLiteralColumn {
                pattern: _,
                literal: _,
                scrutinee: read,
                reduced,
                instead: _,
            } => {
                $visit(Part::Stated(read));
                $visit(Part::Stated(reduced));
            }
            Self::BangRegionNotAMonad {
                region,
                reduced,
                sequencing,
            } => {
                $visit(Part::Stated(region));
                $visit(Part::Stated(reduced));
                if let Some(sequencing) = sequencing {
                    $visit(Part::Term(sequencing));
                }
            }
            Self::NotAStructType { found: read }
            | Self::UnknownSuperclass {
                concept: _,
                target: read,
            }
            | Self::SpreadBaseTypeMismatch {
                name: _,
                found: read,
            }
            | Self::WitnessNotAConcept { found: read }
            | Self::UseParameterNotAConcept {
                found: read,
                proposition: _,
            }
            | Self::InvalidWitnessHead {
                position: _,
                head: read,
            } => $visit(Part::Stated(read)),
            Self::NotASlotOf {
                named: _,
                head_type: shown,
            }
            | Self::ImplicitConceptMemberUnfillable { found: shown }
            | Self::InformativePropStruct {
                name: _,
                keyword: _,
                mark: _,
                field: _,
                field_type: shown,
            }
            | Self::NotStrictlyPositive {
                name: _,
                part: _,
                site_type: shown,
                polarity: _,
                of_a_value: _,
            }
            | Self::HoldsItself {
                name: _,
                part: _,
                site_type: shown,
            }
            | Self::OperatorUndefined {
                symbol: _,
                type_: shown,
            }
            | Self::Underivable {
                concept: _,
                key: shown,
                reason: _,
            }
            | Self::PremiseWrittenAfter { premise: shown }
            | Self::NonRegularWitnessPremise { premise: shown }
            | Self::UnweighedWitnessPremise { premise: shown } => $visit(Part::Term(shown)),
            Self::SuperclassOfPremise {
                concept: _,
                held,
                premise,
            } => {
                $visit(Part::Term(held));
                $visit(Part::Term(premise));
            }
            Self::WitnessParameterLeftOpen { parameter, head } => {
                $visit(Part::Term(parameter));
                $visit(Part::Term(head));
            }
            Self::MatrixUncovered {
                value: _,
                beside: _,
                more: _,
                indices: _,
                refusal,
                uncomputed,
            }
            | Self::MatrixGuarded {
                value: _,
                guarded: _,
                refusal,
                uncomputed,
            } => {
                $visit(Part::Refusal(refusal));
                if let Some(Uncomputed { guards, refusal: _ }) = uncomputed {
                    for guard in guards {
                        $visit(Part::Term(guard));
                    }
                }
            }
            Self::UndischargedBound {
                slot,
                bound,
                reduct,
                refuted: _,
                asked_for: _,
                refusal,
            } => {
                let ArgumentSlot { callee, .. } = &**slot;
                $visit(Part::Callee(callee));
                $visit(Part::Term(bound));
                if let Some(reduct) = reduct {
                    for term in reduct.$terms() {
                        $visit(Part::Term(term));
                    }
                }
                if let Some(refusal) = refusal {
                    $visit(Part::Refusal(refusal));
                }
            }
            Self::UninferredImplicit {
                slot:
                    ArgumentSlot {
                        callee,
                        binder: _,
                        mark: _,
                    },
                type_,
                unread,
            } => {
                $visit(Part::Callee(callee));
                if let Some(unread) = unread {
                    for term in unread.$terms() {
                        $visit(Part::Term(term));
                    }
                }
                $visit(Part::Term(type_));
            }
            Self::ImplicitAtOtherSort {
                slot:
                    ArgumentSlot {
                        callee,
                        binder: _,
                        mark: _,
                    },
                given: shown,
                proposition: _,
            } => {
                $visit(Part::Callee(callee));
                $visit(Part::Term(shown));
            }
            Self::NoHiddenParameter { callee, written: _ } => $visit(Part::Callee(callee)),
            Self::WrongNumberOfArguments {
                expected: _,
                got: _,
                answers_a_function: _,
                missing: _,
                callee,
            } => {
                if let Some(callee) = callee {
                    $visit(Part::Callee(callee));
                }
            }
            // A joining's names are globals the report spells as symbols, and a shape's and an open key's are keys.
            Self::NoWitness {
                goal,
                keyed,
                callee,
                role,
                need,
                near,
                guessed,
                derivable: _,
            } => {
                $visit(Part::Term(goal));
                if let Some(Near::Declared(at_key)) = near {
                    for term in at_key.$terms() {
                        $visit(Part::Term(term));
                    }
                }
                if let Some(keyed) = keyed {
                    $visit(Part::Term(keyed));
                }
                if let Some(guessed) = guessed {
                    for term in guessed.$terms() {
                        $visit(Part::Term(term));
                    }
                    if let Some(name) = &guessed.bound {
                        $visit(Part::Local(name));
                    }
                }
                $visit(Part::Callee(callee));
                if let Some(role) = role {
                    $visit(Part::Role(role));
                }
                match need {
                    Some(Need::Embedding(diagnosis)) => {
                        for term in diagnosis.$terms() {
                            $visit(Part::Term(term));
                        }
                    }
                    Some(Need::Closing(type_) | Need::Testing(type_)) => {
                        $visit(Part::Term(type_));
                    }
                    Some(Need::Joining(_)) | None => {}
                }
            }
            Self::AmbiguousWitness {
                goal,
                first,
                second,
                reached,
            } => {
                $visit(Part::Term(goal));
                $visit(Part::Term(first));
                if let Some(second) = second {
                    $visit(Part::Term(second));
                }
                for reached in reached {
                    $visit(Part::Term(reached));
                }
            }
            Self::DeclarationCycle { members, needs } => {
                for member in members {
                    if let CycleMember::Witness { name: _, type_ } = member {
                        $visit(Part::Term(type_));
                    }
                }
                for need in needs {
                    if let CycleReason::Goal {
                        callee,
                        role,
                        own: _,
                    } = &need.why
                    {
                        $visit(Part::Callee(callee));
                        if let Some(role) = role {
                            $visit(Part::Role(role));
                        }
                    }
                }
            }
            Self::Goal {
                scope,
                goal,
                solution,
            } => {
                for (name, type_) in scope {
                    $visit(Part::Term(name));
                    $visit(Part::Term(type_));
                }
                $visit(Part::Term(goal));
                if let Some(solution) = solution {
                    $visit(Part::Term(solution));
                }
            }
            // An answer's refusal is given by its terms, shown already where the goal's report was made.
            Self::Goals(reports) => {
                for GoalReport {
                    extent: _,
                    owner: _,
                    witnesses: _,
                    members: _,
                    scope,
                    goal,
                    solution,
                    obligations,
                    candidates: _,
                    answer,
                    ran_out: _,
                } in reports
                {
                    for (name, type_) in scope {
                        $visit(Part::Term(name));
                        $visit(Part::Term(type_));
                    }
                    $visit(Part::Term(goal));
                    if let Some(solution) = solution {
                        $visit(Part::Term(solution));
                    }
                    for (this, that) in obligations {
                        $visit(Part::Term(this));
                        $visit(Part::Term(that));
                    }
                    if let Some(answer) = answer {
                        for term in answer.$terms() {
                            $visit(Part::Term(term));
                        }
                    }
                }
            }
            // A pending report holds nothing yet: it is built before any walk reads it ([`Error::shown`]).
            Self::Pending(_)
            | Self::UniverseInconsistency {
                path: _,
                recursive: _,
            }
            | Self::ByteLiteralOutOfRange { value: _ }
            | Self::BoolLiteralOutOfRange { value: _ }
            | Self::FltLiteralOutOfRange { value: _ }
            | Self::TupleArityMismatch {
                expected: _,
                got: _,
            }
            | Self::TupleIndexOutOfBounds { index: _, arity: _ }
            | Self::UnknownTupleLabel {
                label: _,
                available: _,
            }
            | Self::DuplicateTupleLabel { label: _ }
            | Self::DuplicateInduct { name: _ }
            | Self::DuplicateStruct { name: _ }
            | Self::DuplicateConcept { name: _ }
            | Self::TupleFieldNameMismatch {
                written: _,
                expected: _,
                position: _,
            }
            | Self::SurplusFuncBinders {
                surplus: _,
                slots: _,
            }
            | Self::BinderPlicityMismatch {
                site: _,
                position: _,
                binder: _,
                expected: _,
                written: _,
            }
            | Self::UnknownMatchConstructor {
                type_name: _,
                tag: _,
                constructors: _,
            }
            | Self::MatchCaseMissing {
                type_name: _,
                tag: _,
            }
            | Self::CtorArityMismatch {
                atom: _,
                expected: _,
                got: _,
            }
            | Self::MatrixDefaultNamesAConstructor {
                binder: _,
                constructor: _,
            }
            | Self::MatrixInconsistentShape { shapes: _ }
            | Self::MatrixDuplicateRow { covered: _ }
            | Self::BindCannotFail { pattern: _ }
            | Self::MatrixGuardedBeforeCase {
                general: _,
                case: _,
            }
            | Self::MatrixArmsMeet {
                value: _,
                first: _,
                second: _,
            }
            | Self::MatrixAlternativesMeet {
                value: _,
                first: _,
                second: _,
                contained: _,
            }
            | Self::MatrixByteSuccessor { successor: _ }
            | Self::LargeElimOfProp {
                name: _,
                holds_proofs: _,
            }
            | Self::SortDecided {
                prop: _,
                by: _,
            }
            | Self::SortDecidedTwice { prop: _, other: _ }
            | Self::TooManySorts { stated: _ }
            | Self::RecordOverTwoSorts
            | Self::RecordOfPropositions
            | Self::StructArityMismatch {
                name: _,
                expected: _,
                got: _,
            }
            | Self::WrongNumberOfFields {
                name: _,
                keyword: _,
                expected: _,
                got: _,
                missing: _,
            }
            | Self::HiddenFieldUnmarked { name: _, label: _ }
            | Self::PlainFieldMarked { name: _, label: _ }
            | Self::FieldOutOfOrder {
                name: _,
                keyword: _,
                label: _,
                order: _,
                repeated: _,
            }
            | Self::UnnamedField {
                name: _,
                keyword: _,
                mark: _,
                available: _,
            }
            | Self::UnknownDeclaration { name: _ }
            | Self::UnknownStructField {
                name: _,
                keyword: _,
                label: _,
                bare: _,
                available: _,
                unnamed: _,
            }
            | Self::ConceptWithoutMethod {
                concept: _,
                method: _,
            }
            | Self::UseEntryOutsideConcept { name: _ }
            | Self::PrivateField { name: _, field: _ }
            | Self::ExposedRepresentation { by: _, seen: _, representation: _, kept: _, opened: _ }
            | Self::PrivateRepresentation { name: _ }
            | Self::NoDerivation { concept: _ }
            | Self::DeriveOutsideWitness
            | Self::CannotInfer
            | Self::BangRegionUndetermined
            | Self::BangOutsideAFunction
            | Self::DomainNeverDetermined { binder: _ }
            | Self::WitnessMemberNeverStated
            | Self::HiddenMemberOutOfOrder {
                written: _,
                slot: _,
                binder: _,
            }
            | Self::HiddenMemberWithoutSlot { written: _ }
            | Self::EvaluationCycle {
                members: _,
                filled: _,
            }
            | Self::IndexedByItsGroup { name: _, member: _ }
            | Self::TypeNeedsItsRecursion {
                member: _,
                witness: _,
            }
            | Self::DuplicateWitness {
                concept: _,
                key: _,
                first: _,
                second: _,
                standing: _,
            }
            | Self::OrphanWitness {
                concept: _,
                key: _,
                witness: _,
            }
            | Self::CyclicSuperclass { concept: _ }
            | Self::WitnessKeyNotSpelled {
                concept: _,
                key: _,
                spelled: _,
            }
            | Self::ParameterlessWitnessConcept { concept: _ }
            | Self::WitnessHeadNotAConcept { written: _ }
            | Self::ExplicitWitnessParam
            | Self::MissingArmNotImpossible { tag: _ }
            | Self::Poisoned
            | Self::Unfinished
            | Self::Undecided
            | Self::CaseNotShown => {}
        }
    };
}

/// Source-location anchoring is the [`Error::Located`] wrapper's job — the elaborate/erase/zonk drivers attach the offending term's extent as the error propagates. Variants therefore carry only what their message displays; a variant carries a `Term` only when the message prints it.
#[derive(Debug)]
pub enum Error {
    ReduceExhausted {
        term: Box<Reported>,
        /// The value of a match around that was being computed as the budget ran out, where one was (`Spend::note_matched`): what spent it, where `term` is what was asked. Named as the error is settled.
        matched: Option<Box<Reported>>,
        /// Whether `term` is what a match leaves a case to no arm on, which nothing asks for once every case has one.
        left_out: bool,
        /// The budget's refusal, kept so a judgment reporting in reduction's terms can hand it on ([`Probe::probed_refusal`](curios_core::Probe::probed_refusal)).
        refusal: ReduceError,
    },
    ConvertExhausted {
        this: Box<Reported>,
        that: Box<Reported>,
        /// As [`Error::ReduceExhausted`]'s.
        matched: Option<Box<Reported>>,
        /// As [`Error::ReduceExhausted`]'s.
        refusal: ReduceError,
    },
    /// A type that would have to be one of the types it ranges over: levels no model satisfies, told by what raised them and never by the levels, which no program writes.
    UniverseInconsistency {
        path: Vec<UniverseConstraintOrigin>,
        /// Whether a slot on the cycle is a call of a member of the group whose levels it closes, which that member's own calls constrain and never choose afresh: what the elaborator, which holds the group, knows where the levels settle.
        recursive: bool,
    },
    ByteLiteralOutOfRange {
        value: String,
    },
    BoolLiteralOutOfRange {
        value: String,
    },
    FltLiteralOutOfRange {
        value: String,
    },
    TypeMismatch {
        inferred: Box<Reported>,
        expected: Box<Reported>,
        /// Where the comparison parted beneath what was written, where asking it again for its report found a pair its reader writes.
        parted: Option<Box<Parted>>,
        /// What was given in the place of what was expected, where a comparison asked for the report can tell.
        given: Option<Given>,
        /// Whether the type expected is one the arms of a `match` settle among themselves, nothing stating it.
        among_arms: bool,
    },
    /// A recursion not shown to end, a member of which answers a type no value of was found: what a proof concludes of it would hold of nothing ([A recursion not shown to end answers a type that has a value](../../documentation/design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)).
    NoValue {
        member: CycleMember,
        /// What the member answers past its parameters.
        answer: Box<Reported>,
        /// Whether what it answers names one of the parameters: a type that names none holds nothing a caller chooses, and may be one no caller could hand, so a parameter at it is no advice.
        chosen: bool,
        /// A value of it that would hold two of the sorts the declaration leaves to a caller one, where none leaves them as they are.
        tying: Option<Box<Reported>>,
        /// How the search for one fell short of its end.
        short: CutShort,
        /// Why the recursion is not shown to end, where the check found why.
        undescended: Option<Box<Undescended>>,
    },
    /// A candidate conversion found for a metavariable that does not check where the metavariable was born: what a failed conversion reports in place of the pair it was comparing, which it did not find apart. What is refused is a solution, so the report names the metavariable, shows the candidate, and gives the check's own refusal beneath.
    RejectedCandidate {
        /// The metavariable, by what it is. Boxed, since a slot inline leaves this variant no room for the roster's tag within what `result_large_err` admits.
        watched: Box<Watched>,
        candidate: Box<Reported>,
        /// Why the candidate does not check at the metavariable's type, where it was born, standing there ([`Error::InScope`]): where the candidate's reader stands, at the argument left out there.
        error: Box<Error>,
    },
    /// A candidate conversion found for a metavariable that names a binder out of the metavariable's scope: what a failed conversion reports in place of the pair it was comparing, which it did not find apart. The binder is bound inside a term the metavariable stands outside of, so no solution of it may name the binder.
    BinderOutOfScope {
        /// The metavariable, by what it is. Boxed for the reason [`Error::RejectedCandidate`]'s is.
        watched: Box<Watched>,
        candidate: Box<Reported>,
        /// The binder the candidate names, as its reader wrote it.
        binder: Box<Reported>,
        /// Where the binder is written, where the declaration under way writes it: a second place the report notes. Boxed, so a refusal stays the size every other is handed back at.
        bound: Option<Box<Extent>>,
    },
    /// The `/std/ops/Monad/bind` application a postfix `!` desugars to, checked against a region that has nothing to sequence in: `bind` produces `M(B)` and the region's type stands over no result at all.
    ///
    /// `sequenced` is that `M(B)` with its unsolved holes blanked, so the message names the monad the region would have to be without naming the result a region that cannot sequence never reaches. It is `None` when `M` is itself one of those holes: nothing pinned the monad, and a spelling made only of placeholders would name nothing.
    StrandedSequencing {
        sequenced: Option<Box<Reported>>,
        region: Box<Reported>,
    },
    /// An action of one monad where another is expected: both sides of a mismatch are actions, of two monads conversion tells apart. A `!` embeds the action it runs through the declared `Lift` witness, its monad read off the action's type, and nothing else embeds one: this is an action no `!` runs, and `Monad/lift(action)` written out is the remedy, where an edge between the two stands or this program may declare one. Two actions no edge may join are a [`Error::TypeMismatch`], unless a function takes the one to the monad of the other.
    UnembeddedAction {
        action: Box<Reported>,
        expected: Box<Reported>,
        /// The premise that would embed the action, where a `!` runs it and one of the two monads is a variable: no declaration states an edge of a variable, and here nothing stated its monad.
        premise: Option<Box<Reported>>,
        /// What takes the action to the monad expected, which the report names in place of the lift: none where an edge may carry it there.
        passages: Vec<Passage>,
    },
    /// A value used for what its type says, at a type nothing has settled: what is missing is the type, so it is refused for that and never as a type of another shape. `subject` is the value where it is a binder its reader named, and `open` what its type waits on.
    UndeterminedType {
        used: TypedUse,
        subject: Option<UntypedName>,
        open: Option<Box<Watched>>,
    },
    /// A call whose head's type, reduced, is no function type. `head_type` is the type as written and `reduced` what it came to, where reducing it took a step: a reader recognizes the first — `format_type_with(Str, Fmt/parse(s))` — where the second may be the unfolded definition stuck on its argument, so the report spells the first, and the second only where it is a former.
    NotAFunction {
        head_type: Box<Reported>,
        reduced: Option<Box<Reported>>,
    },
    /// A lambda checked against a type that is no function type. Where the lambda was a plain argument and its callee takes a function at a later parameter, `function_typed` names that parameter — the report a reader who swapped two arguments needs; the slot the lambda filled is the wrapper's ([`Error::CheckedAs`]).
    NotAFunctionType {
        expected: Box<Reported>,
        /// What `expected` came to where the lambda read it.
        reduced: Box<Reported>,
        function_typed: Option<Box<FunctionTyped>>,
    },
    /// A projection off a value whose type, reduced, is no tuple and no structure: `head_type` as written, and `reduced` what it came to.
    NotATuple {
        head_type: Box<Reported>,
        reduced: Box<Reported>,
        /// The label read, where the projection named a field: a field read off a value that has none, which the report names as such rather than as a tuple's position.
        label: Option<String>,
    },
    /// A slot read off a value of what it is no slot of: a tuple's off a structure's value, or one structure's off another's. `named` is the structure the slot names, `None` for a tuple's.
    NotASlotOf {
        named: Option<Global>,
        head_type: Box<Reported>,
    },
    NotATupleType {
        expected: Box<Reported>,
        /// What `expected` came to where the tuple read it.
        reduced: Box<Reported>,
        /// Whether the tuple is `()` standing where a type is expected: the unit value written for the unit type.
        unit_for_a_type: bool,
    },
    TupleArityMismatch {
        expected: usize,
        got: usize,
    },
    TupleIndexOutOfBounds {
        index: usize,
        arity: usize,
    },
    UnknownTupleLabel {
        label: String,
        available: Vec<String>,
    },
    DuplicateTupleLabel {
        label: String,
    },
    /// A second `induct` registered under a name a prior declaration already claims. The registry is global across every root elaborated into one `Context`, so this is rejected rather than silently overwritten — the same shape of collision `DuplicateWitness` guards for witnesses.
    DuplicateInduct {
        name: Global,
    },
    /// A second `struct` registered under a name a prior declaration already claims — see `DuplicateInduct`.
    DuplicateStruct {
        name: Global,
    },
    /// A second `concept` registered under a name a prior declaration already claims — see `DuplicateInduct`.
    DuplicateConcept {
        name: Global,
    },
    TupleFieldNameMismatch {
        written: String,
        expected: String,
        position: usize,
    },
    /// A scrutinee taken apart as a list whose type, reduced, is no list: `head_type` as written, and `reduced` what it came to. A scrutinee of any other carrier is held to it by a comparison, and refused as one.
    NotListType {
        head_type: Box<Reported>,
        reduced: Box<Reported>,
    },
    /// A call, literal or lambda supplies the wrong number of arguments for a telescope whose slots are all written. At a lambda this counts *explicit* slots and *explicit* binders alone, because the hidden ones are inserted rather than written — see [`Error::SurplusFuncBinders`] for why a total would name a number the author may not write.
    WrongNumberOfArguments {
        expected: usize,
        got: usize,
        /// Whether the arguments past the list are a call's and what that call answers is itself a function, which a call of its own takes them in.
        answers_a_function: bool,
        /// The parameters a call wrote no argument for, in order, where it wrote too few and each has a name.
        missing: Vec<String>,
        /// The function called, where a call names one: whose arguments the count counts.
        callee: Option<Callee>,
    },
    /// A lambda writes binders that claim no parameter of the expected function type.
    ///
    /// **Not a count mismatch, which is why it is not [`Error::WrongNumberOfArguments`].** Alignment is positional *within a run* — a plain binder binds the next explicit parameter, the hidden parameters before it inserted where they are not written, and a hidden binder binds the next hidden parameter of its run — so a lambda and a type with the same number of parameters can still fail to align, and one whose explicit counts agree can too. `(x, @A) => …` against `(x: Nat) -> Nat` has one explicit parameter and one explicit binder; what is wrong is that `@A` claims nothing. `surplus` is how many binders were left unclaimed, never zero, and `slots` how many parameters the expected type has.
    SurplusFuncBinders {
        surplus: usize,
        slots: usize,
    },
    /// A written binder meets a slot whose plicity it does not carry. `site` says what the slot is a slot of, `position` is the slot's 1-based position there and `binder` its name where it has one, `expected` the slot's plicity and `written` the mark the binder carries. In a lambda this fires when a marked (`@`/`use`) binder reaches an *explicit* slot — an explicit slot is never skipped and never marked; a hidden binder at a hidden slot of the other mark is [`Error::HiddenMemberOutOfOrder`]. In a constructor pattern every payload is written, so any difference fires it.
    BinderPlicityMismatch {
        site: BinderSite,
        position: usize,
        binder: Option<String>,
        expected: Plicity,
        written: Plicity,
    },
    /// A `match` arm naming no constructor of `type_name`, with the constructors it has, each spelled as a pattern writes it.
    UnknownMatchConstructor {
        type_name: Global,
        tag: String,
        constructors: Vec<String>,
    },
    /// A `match` on `type_name` with no arm for `tag` and nothing that proves the constructor impossible. Named by type and constructor alone: the match itself sits under the report's span, and the elaborator's spelling of it would repeat that snippet in a vocabulary Curios does not have.
    MatchCaseMissing {
        type_name: Global,
        tag: String,
    },
    CtorArityMismatch {
        atom: Atom,
        expected: usize,
        got: usize,
    },
    /// The arms' default binds a name that is a constructor of the family they dispatch over: written without its payload list, it binds every value the arms before it leave, where the case was likely meant. `constructor` is that case as a pattern writes it.
    MatrixDefaultNamesAConstructor {
        binder: String,
        constructor: String,
    },
    /// The rows that take one column apart write shapes that disagree: a tuple or struct of another arity or other labels, a struct of another structure, a constructor beside a carrier's case. `shapes` names the first shape and one that disagrees with it, where the two are told apart by what they take apart.
    MatrixInconsistentShape {
        shapes: Option<(PatternShape, PatternShape)>,
    },
    /// An arm no value reaches: every value it matches is taken by an arm written before it. A repeated arm is one, and so is a final `_` after arms that cover every case. `covered` is an arm before it that takes a value it matches, as that arm is written.
    MatrixDuplicateRow {
        covered: Option<String>,
    },
    /// A bind guard whose `pattern`, as it is written, its value's type gives no other case than: the guard passes wherever it runs, so it tests nothing, and what it binds is a `let`'s to bind. The facts in scope are not asked.
    BindCannotFail {
        pattern: String,
    },
    /// A value no arm matches, written as the pattern that matches it: the cases read on the way to it, and `_` wherever none was. `indices` are the scrutinee's, where the case left out is a constructor of an indexed family, which inversion excuses only where its own clash with them. `refusal` is what the procedure that proves a bound said of the facts in scope where the case stands, which refute nothing there. `beside` is each of the next few cases of the same dispatch that no arm matches either, asked as this one was, and `more` how many others no arm names: those after them, which were not asked, and those among them a guard too long to compute may rule out. So a match is told at once how much it leaves out.
    MatrixUncovered {
        value: String,
        beside: Vec<String>,
        more: usize,
        indices: Vec<Term>,
        refusal: Box<Refusal>,
        /// The guards around it that may rule it out and were not computed.
        uncomputed: Option<Uncomputed>,
    },
    /// A value only a guarded arm reaches: where its guards fail, no arm takes it. `value` is the value as a pattern, `guarded` the last arm that reaches it, as written, and `refusal` what the procedure that proves a bound said of the facts in scope where the guards fail.
    MatrixGuarded {
        value: String,
        guarded: String,
        refusal: Box<Refusal>,
        /// As [`Error::MatrixUncovered`]'s is.
        uncomputed: Option<Uncomputed>,
    },
    /// A guarded arm written before an arm that is a case of it. Guards order no pattern: with no guard the case would be reached by nothing, so a general arm stands after its exceptions, guarded or not. `general` and `case` are the two arms as written.
    MatrixGuardedBeforeCase {
        general: String,
        case: String,
    },
    /// Two arms that match one value, neither a case of the other. Arms have no priority, so nothing says which of the two the value takes. `value` is the value as a pattern, which is the arm that parts them, and `first` and `second` are the two arms as written.
    MatrixArmsMeet {
        value: String,
        first: String,
        second: String,
    },
    /// Two alternatives of one arm that match one value. Each is typed under its own cases, so nothing would say which of the two the value takes. `value` is the value as a pattern, and `first` and `second` are the two as written; where `contained`, every value `first` matches `second` matches too, and `first` adds nothing to the arm.
    MatrixAlternativesMeet {
        value: String,
        first: String,
        second: String,
        contained: bool,
    },
    /// A struct pattern written under `head` over a scrutinee whose type is not that structure.
    MatrixStructHead {
        head: String,
        scrutinee: Box<Reported>,
        /// What `scrutinee` came to where the pattern read it.
        reduced: Box<Reported>,
    },
    /// A tuple pattern of `written` fields over a scrutinee whose type is no tuple of as many: a tuple pattern takes every field of its tuple apart, and `()` is the pattern of `{}`.
    ///
    /// `fields` is the scrutinee's as a pattern writes them, in order, where it is a structure whose fields may be read where the pattern stands.
    MatrixTupleArity {
        written: usize,
        fields: Option<Vec<String>>,
        scrutinee: Box<Reported>,
        /// What `scrutinee` came to where the pattern read it.
        reduced: Box<Reported>,
    },
    /// A literal or a successor pattern over a column whose type takes none of its kind: a numeral without a sign takes a `Nat`, a `Byte` or a `Bool` apart, one with its sign an `Int`, a successor a `Nat`, a character a `Nat`, a `Byte` or a `Char`, and a string a `Str`. `pattern` is the arm as written, `literal` what it writes at the column, `scrutinee` the column's type and `reduced` what it came to, and `instead` the signed key an integer's column takes in the place of a numeral or a character without a sign.
    MatrixLiteralColumn {
        pattern: String,
        literal: WrittenLiteral,
        scrutinee: Box<Reported>,
        reduced: Box<Reported>,
        instead: Option<String>,
    },
    /// A successor pattern over a `Byte`, which a match takes apart by its values and never peels. `successor` is the arm as written.
    MatrixByteSuccessor {
        successor: String,
    },
    /// A match over constructors — or, where `no_arms`, one with none, which eliminates only an empty type — whose scrutinee's type is no inductive.
    NotAInductType {
        head_type: Box<Reported>,
        /// What `head_type` came to where the match read it.
        reduced: Box<Reported>,
        no_arms: bool,
        /// The labels of the fields the scrutinee has, where it is a structure read where the match stands and its arms name constructors.
        fields: Option<Vec<String>>,
    },
    /// A strict proposition was eliminated into a relevant (data) result — a large elimination that would observe which inhabitant it was, breaking proof irrelevance. Permitted only for an empty or singleton proposition.
    LargeElimOfProp {
        name: Global,
        /// Whether its one constructor holds proofs alone, each of which a match that answers it takes out.
        holds_proofs: bool,
    },
    /// A `Sort` its declaration wrote and then decided: `Prop` where `prop`, `Type` otherwise. A sort is left to a caller where each use states it, and one the declaration's own terms decide is no caller's to state. The report stands at the written `Sort`, which is the word to change, and names the term at `by`, whose check decided it, where one was recorded.
    SortDecided {
        prop: bool,
        by: Option<Extent>,
    },
    /// A `Sort` its declaration wrote and two of its terms decide apart: the term the report stands at as `Prop` where `prop` and as `Type` otherwise, and the term at `other`, whose check decided it first, as the other of the two. `other` is `None` where no term's check was recorded as deciding it.
    SortDecidedTwice {
        prop: bool,
        other: Option<Extent>,
    },
    /// A declaration leaving more sorts to its caller than one may: it is judged once at every assignment of them.
    TooManySorts {
        stated: usize,
    },
    /// A record type formed over two sorts its declaration leaves to a caller, each a parameter of its own: a proposition where both are stated `Prop` and a type otherwise, so no one sort is its own.
    RecordOverTwoSorts,
    /// A record type held to `Type` whose fields all came to propositions once the item was read, so that it is one: told where no slot and no type are at hand, as a literal's own report has them.
    RecordOfPropositions,
    /// A struct or a concept was declared at sort `Prop` but a field is informative (its type is not itself a proposition). Proof irrelevance would then let projection observe which inhabitant was built — the singleton-elimination condition, applied at declaration time. `keyword` is the one the declaration is written with; `mark` and `field` are the offending field's mark and label, empty for a positional field or a superclass edge; `field_type` its type.
    InformativePropStruct {
        name: Global,
        keyword: RecordKeyword,
        mark: Plicity,
        field: String,
        field_type: Box<Reported>,
    },
    /// An `induct` or `struct` declaration is not strictly positive: it reaches itself through a position that is not a plain payload. Such a declaration is not the initial algebra of a polynomial functor, so the eliminator it would hand back is not sound — the classic witness being `induct Bad | c(f : (Bad) -> False) end`, which inhabits `False`.
    ///
    /// `part` is the constructor payload, struct field or targeted index the offending path starts from and `site_type` its type, or the index itself. The path itself may be longer than one step: `polarity` is where it ends up, not where the named part stands on its own.
    NotStrictlyPositive {
        name: Global,
        part: DeclaredPart,
        site_type: Box<Reported>,
        polarity: Polarity,
        /// Whether what stands there in a position of any kind is a value's, a proof about the declaration's own payload, so that a structure over a type parameter may hold the two.
        of_a_value: bool,
    },
    /// A `struct` that reaches itself through record fields and function results alone: a field of a structure, a component of a tuple or, at `Type`, a function's result at every step from `part`, whose type is `site_type`, back to `name`. Held through fields alone, such a record has no finite value, and the size order reads a field strictly below its record, so a recursion on one descends without end on the open value a type is reduced under; held through a function's result, eta by the goal's type poses a goal at it again without end.
    HoldsItself {
        name: Global,
        part: DeclaredPart,
        site_type: Box<Reported>,
    },
    /// A struct literal's (or struct type's) head names a binding that is not a struct; `found` is that binding's type.
    NotAStructType {
        found: Box<Reported>,
    },
    /// Wrong number of type arguments applied to a struct's type-former.
    StructArityMismatch {
        name: Global,
        expected: usize,
        got: usize,
    },
    /// A struct literal supplies the wrong number of fields: the declared labels it leaves out and the written ones the declaration lacks, where the literal's labels say which, and the labels of its hidden fields, an empty one for a field declared as its type alone, where a plain entry was written past the plain fields.
    WrongNumberOfFields {
        name: Global,
        /// What `name` is declared as: a concept's fields are its methods, and a report names them so.
        keyword: RecordKeyword,
        expected: usize,
        got: usize,
        missing: Box<[String]>,
    },
    /// A struct literal writes a hidden field by its label with no mark, as a plain field is written.
    HiddenFieldUnmarked {
        name: Global,
        label: String,
    },
    /// A literal or a pattern writes a plain field by its label under `@`, as a hidden field is written: the twin of [`Error::HiddenFieldUnmarked`].
    PlainFieldMarked {
        name: Global,
        label: String,
    },
    /// A literal, an update or a pattern writes a field after a field the structure declares after it, or a second time: `repeated` where it was written before. `label` is the field's, under its mark, and none for the one plain field of a structure that gives it no name. The fields as the structure orders them, a hidden one under its mark.
    FieldOutOfOrder {
        name: Global,
        keyword: RecordKeyword,
        label: Option<String>,
        order: Vec<String>,
        repeated: bool,
    },
    /// A literal, an update or a pattern writes a value or a pattern under no name, where the structure names its fields. `mark` is what it is written under, and `available` the fields there are, a hidden one under its mark.
    UnnamedField {
        name: Global,
        keyword: RecordKeyword,
        mark: Plicity,
        available: Vec<String>,
    },
    /// A nominal type whose declaration is absent from the registry.
    UnknownDeclaration {
        name: Global,
    },
    /// A literal, an update, a pattern or a projection names a field the structure does not have. `label` is under the mark it was written under, and `bare` the word where it was written alone, `label` for `label = label`; `unnamed` says the structure has one plain field and gives it no name.
    UnknownStructField {
        name: Global,
        keyword: RecordKeyword,
        label: String,
        bare: Option<String>,
        available: Vec<String>,
        unnamed: bool,
    },
    /// The compiler calls `method` of `concept`, for an operator, a `!`, a numeral, a lift or a derivation, and the concept declares none of that name: an edit of the library that declares the concept away from what the compiler writes.
    ConceptWithoutMethod {
        concept: Global,
        method: String,
    },
    /// A `use <term>` entry in a literal whose head is not a concept.
    UseEntryOutsideConcept {
        name: Global,
    },
    /// The base of a `..` spread is not a value of the literal's own struct.
    SpreadBaseTypeMismatch {
        name: Global,
        found: Box<Reported>,
    },
    /// Projecting a field of a struct whose representation is private, from outside the declaring module's subtree.
    PrivateField {
        name: Global,
        field: String,
    },
    /// What a declaration states opens a representation that is private to a module, and the declaration is seen outside it.
    ExposedRepresentation {
        by: Global,
        /// The alias it is seen by there, where that is not its own name.
        seen: Option<Box<Global>>,
        /// Whether what `by` states is an open representation, which it may keep.
        representation: bool,
        /// The type whose representation is private.
        kept: Global,
        opened: OpenedBy,
    },
    /// Constructing or eliminating a nominal type whose representation is private, from outside the declaring module's subtree.
    PrivateRepresentation {
        name: Global,
    },
    /// A derived `satisfy` for a concept the compiler has no derivation for. Derivability is registered per concept, never inferred from its shape.
    NoDerivation {
        concept: Global,
    },
    /// A derived `satisfy` whose key the registered derivation cannot write a body for: the shape it excludes, named so the refusal says what to write instead.
    Underivable {
        concept: Global,
        key: Box<Reported>,
        reason: Underivable,
    },
    /// A `Derive` transient met anywhere but as a witness body checked against its concept application — unreachable from the surface, where only the witness lowering mints one.
    DeriveOutsideWitness,
    /// A variable nothing binds. `why` is what the lowering filed for a name it could not resolve, which lowers to such a binder: the declaration's own record of it (`curios_surface::Mints::unbound`), read where the error is raised, since a binder's identity means something within its declaration alone. `None` for a binder no lowering filed a reason for, one a term built by hand names.
    UnboundVariable {
        term: Box<Reported>,
        why: Option<Box<Unresolved>>,
    },
    CannotInfer,
    /// A parked checking problem that survived every retry: the expression's expected type never gained the structure the check was waiting on. Reported at the expression's own extent by the item drain, naming the still-unsolved blockers it watched.
    PostponedCheck {
        expected: Box<Reported>,
        /// The still-unsolved watched metavariables, each by what it is.
        watching: Vec<Watched>,
    },
    /// A parked conversion goal that survived every retry, distinguished from `TypeMismatch`: a rigid mismatch means the program is wrong, a postponed conversion means the program may be right and inference never gained the structure to decide. Reported at the goal's origin extent by the item drain, naming the still-unsolved blockers it watched.
    PostponedConversion {
        this: Box<Reported>,
        that: Box<Reported>,
        /// The still-unsolved watched metavariables, each by what it is.
        watching: Vec<Watched>,
        /// Whether the frames the goal holds carry match-arm refinements — a solution holding only under them is deliberately never committed, one way a goal stays undecided.
        under_refinements: bool,
    },
    /// A metavariable two of a term's parked conversions each give an answer, where the answers differ. Each conversion is one holding spines decides, two applications of one definition or an application of a metavariable against a type former's node, and neither answer is forced: a definition that is not injective is equal at both, and an imitation is one function among those the application may stand for. Taking either would be taking the order the two were parked in, so the term is refused where it completes, at the second's origin.
    AmbiguousSpines {
        /// The metavariable, by what it is. Boxed for the reason [`Error::RejectedCandidate`]'s is.
        watched: Box<Watched>,
        one: Box<Reported>,
        another: Box<Reported>,
    },
    /// A postfix `!` whose region's monad can never be determined: an inference-position region, or one whose expected type stayed an unsolved metavariable through every retry. Strict postponement reads the monad from the region's type and never infers it from the action, so a region that never names one cannot sequence.
    BangRegionUndetermined,
    /// A postfix `!` in a region whose type is *known* and is no monad — the rigid twin of [`Error::BangRegionUndetermined`], and the case `documentation/language.md` states as "a `(Str, Bool) -> Bool` has nowhere to sequence one".
    ///
    /// Raised by `elaborate_bang` alone, which reads the region's monad and resolves its `Monad` witness itself: a region whose head applies to nothing has no monad to read, and one whose monad has no witness has nothing to sequence through. Left to `/std/ops/Monad/bind`, either would be reported against a premise of a call the author never wrote. `region` is the type the reader must look at, the result of the function the `!` stands in, and `reduced` what it came to, whose head was read. `sequencing` is the result that would sequence the action the `!` runs, that action's monad at the one the function's author wrote, where they wrote one and it is an action of one.
    BangRegionNotAMonad {
        region: Box<Reported>,
        reduced: Box<Reported>,
        sequencing: Option<Box<Reported>>,
    },
    /// A postfix `!` outside a function's body: in a top-level value or a witness's value. A function's body is the one region a `!` sequences in, a test's body and a program's final term each counting as one, so a value that sequences is written as a function of none.
    BangOutsideAFunction,
    /// An infix operator whose concept has no registry entry, so there is nothing to dispatch through — an embedding that elaborates without the prelude (`infix_method`). With the prelude in scope, an operator at a type no witness covers reports [`Error::NoWitness`] instead. The `symbol` is the operator's spelling; `type_` is the resolved operand type.
    OperatorUndefined {
        symbol: String,
        type_: Box<Reported>,
    },
    /// A hidden member at a proposition that nothing proved: the bound the reduct's one inhabitant and the procedure that proves a bound from the facts in scope both left open. Carries the insertion provenance (the applied function, literal or operator and the binder it filled) so the report says whose bound it is and how it is written, and the binder's instantiated type — the `bound` nothing discharged — because naming the slot says where the refusal is and naming its type says what was asked for: `Has(layout, "sidebr")` is the whole of why the call was refused.
    ///
    /// Named by the procedure that fills the member, as [`Error::UninferredImplicit`] and [`Error::NoWitness`] are, so one fault reads alike at a call, a literal and an operator ([A diagnostic spells what its reader can write](../../documentation/design/tooling/a-diagnostic-spells-what-its-reader-can-write.md)).
    UndischargedBound {
        /// Boxed, since a witness callee's key inline would push this variant past what `result_large_err` admits.
        slot: Box<ArgumentSlot>,
        bound: Box<Reported>,
        /// What `bound` reduced to when it was asked at the mint, kept when that is an inductive type: `Has(spec, "prot")` reduces to `False`, and the reduct is the sentence the spelling alone does not say.
        reduct: Option<Box<Reduct>>,
        /// Whether `reduct` is the empty proposition: the bound is false as written, so no proof is there to write and no search or guard is the way out.
        refuted: bool,
        /// Whether the call is the library's door to the procedure, `prove()`, whose caller asks for the proof and has none to hand it.
        asked_for: bool,
        /// Why the procedure that proves a bound from the facts in scope proved nothing: the facts it considered, and what its search concluded.
        refusal: Option<Box<Refusal>>,
    },
    /// A hidden member at a type or a value that unification never pinned — `@T: Type`, `@n: Nat` — which no argument and no expected type determined. Carries the insertion provenance (the applied function, literal or operator and the binder it filled) so the report names the hole instead of a bare metavar id, and the binder's instantiated type. It was never an obligation, so it is told from [`Error::UndischargedBound`]: reported as one discharged by nothing, it would name a fault the author cannot find.
    UninferredImplicit {
        slot: ArgumentSlot,
        type_: Box<Reported>,
        /// The type given where the member, a function of types, was wanted applied, where one was.
        unread: Option<Box<Unread>>,
    },
    /// An argument handed where an implicit argument declared at the other sort is still open: a proof where the implicit is declared at `Type`, which is where `proposition`, and a value of a type where it is declared at `Prop`. `given`, the argument's type, is the one candidate the argument offers the implicit, and neither sort admits what stands at the other, so the implicit stays unsolved and the argument's own mismatch would show it as `?`.
    ImplicitAtOtherSort {
        slot: ArgumentSlot,
        given: Box<Reported>,
        proposition: bool,
    },
    /// A settle-synthesized lambda's domain that nothing ever pinned — not the body, not anything the settled type met. Carries only the binder's name: the metavariable is elaboration state the reader cannot see, and the parameter is what they can annotate.
    DomainNeverDetermined {
        binder: Option<String>,
    },
    /// A lambda writes `use _` where no expected function type states the member. A `use` member holds a place and states no type, so a lambda nothing is checking has none to take: there is no annotation to ask for, unlike [`Error::DomainNeverDetermined`].
    WitnessMemberNeverStated,
    /// A hidden member written where a hidden slot of the other mark stands. Hidden members are written in order from the first of their run, so the slot met is the one the author skipped: `binder` names it where it has a name.
    HiddenMemberOutOfOrder {
        written: Plicity,
        slot: Plicity,
        binder: Option<String>,
    },
    /// A hidden member with no slot left: written after its run's last slot, or after the plain member the run precedes.
    HiddenMemberWithoutSlot {
        written: Plicity,
    },
    /// A hidden argument written to a function that takes none of its mark at all, which no order of the arguments would place.
    NoHiddenParameter {
        callee: Callee,
        written: Plicity,
    },
    /// A witness goal that resolution could not discharge: no matching local `use` binder, no superclass projection, and no witness-table entry. `callee`/`role` are the insertion provenance: who the goal was inserted for, and what its slot is to the callee where something states it.
    NoWitness {
        goal: Box<Reported>,
        /// The goal as resolution keys it, each parameter its key reads at its weak head, where it is read: what was looked up, which the goal as written may spell otherwise.
        keyed: Option<Box<Reported>>,
        /// Boxed, since a witness callee's concept and key inline would push this variant, already the roster's largest, past what `result_large_err` admits.
        callee: Box<Callee>,
        /// Boxed for the reason `callee` is.
        role: Option<Box<WitnessRole>>,
        /// Present when the goal's concept is one the compiler resolves for a form of its own: what that form needed the witness for.
        need: Option<Need>,
        /// What the tables hold beside the goal's key, where something of it says why the key was missed.
        near: Option<Near>,
        /// Present where the goal is refused for a function its call guessed. Boxed for the reason `callee` is.
        guessed: Option<Box<Guessed>>,
        /// Present where the program may declare the witness and the compiler writes its body.
        derivable: Option<Derivable>,
    },
    /// Declarations that need one another and can be no recursion: each reads another of them before it can finish, by a name it writes or by the witness a goal of its resolves to, and a type stands among them beside a definition or a type of another kind, which are no one item Core holds. Definitions that need one another are one recursion, and so are types of one kind, found and never written. Refused at its first member in source order, naming every member and what each needs of the next, so the refusal is stated in the language's own terms.
    DeclarationCycle {
        members: Vec<CycleMember>,
        /// What each needs of the next, from the first member round.
        needs: Vec<CycleNeed>,
    },
    /// Members of a recursion that evaluate one another as they are initialized, each read outside a lambda, a type or a proof among them (`Settling`). It is the evaluation cycle erasure refuses of the values it computes (`curios-erase`'s `EvaluationCycle`), so the refusal says that, in erasure's words and at the read, rather than that a member is not shown to end.
    EvaluationCycle {
        members: Vec<Global>,
        /// The member that only what elaboration filled in names, as the type of an argument left out does, where the text by itself holds no cycle: a reader finds it named nowhere, so the refusal says what names it, and that a parameter on it is the way out.
        filled: Option<Global>,
    },
    /// A family's parameter or index, or a record's or a concept's parameter, that names `member`, declared in the same group as `name`. Positivity walks no index binder type, which is sound only because nothing a declaration's own group declares stands there, and a family indexed by a family it is declared with is induction-induction, which no decision admits.
    IndexedByItsGroup {
        name: Global,
        member: Global,
    },
    /// A type that needs `member`, another declaration of its own recursion, before `member` can answer: the types of the recursion need one another, so no order settles them, or `member` is a witness, which a recursion offers its bodies and none of its types. Told as the cycle it is, since a declaration's name is in scope wherever it is written.
    TypeNeedsItsRecursion {
        member: Global,
        /// Where `member` is a witness, the concept and the key it answers, which is how a reader knows it.
        witness: Option<(Global, WitnessKey)>,
    },
    /// A written goal `?` reaching zonk — reported unconditionally, solved or not: writing `?` asks what elaboration determined there, so the report *is* the outcome and the program never compiles. Carries the display frozen at the goal's birth: the local scope in binding order, the goal's type, and the solution unification committed (if any). Each scope binder is a free `Var` term (not a raw string) so it runs through the same pretty-rename map as the types and solution, and the report spells every name consistently — an unnameable binder's line spelling `_` the way source does where no other term the report shows mentions it.
    ///
    /// The compile path batches goals via [`Error::Goals`] before zonk runs, so this single-goal form survives as the safety net for direct zonk callers.
    Goal {
        scope: Vec<(Reported, Reported)>,
        goal: Box<Reported>,
        solution: Option<Box<Reported>>,
    },
    /// Every written goal `?` one elaboration reached, batched: collection replaces zonk's first-goal error on the compile path, so a program holding several goals reports them all in one run. Entries are deterministically ordered (items in declaration order, then the entrypoint tail) and each carries its own occurrence extent rather than a shared `Located` wrapper — a goal's identity is its source location.
    Goals(Vec<GoalReport>),
    /// Two witnesses registered under the same `(concept, key)` — global coherence admits exactly one witness per key, program-wide.
    DuplicateWitness {
        concept: Global,
        key: WitnessKey,
        /// The two declaring modules. Witnesses are anonymous, so the module is the coordinate that locates them for a reader — carried from what each declaration's lowering recorded (`curios_surface::Mints::island`) rather than recovered by splitting the compiler-minted name.
        first: Qualifier,
        second: Qualifier,
        /// The witness that stood at the key first: what the report notes beside the one it refuses.
        standing: Global,
    },
    /// A witness registered by a root that owns neither the concept nor any key head's declaring root — the orphan rule: a coherence-relevant registration must happen where the concept or a type it mentions is already declared, so two unrelated roots cannot independently `satisfy` the same concept+type and collide unfixably downstream.
    OrphanWitness {
        concept: Global,
        key: WitnessKey,
        /// The declaring module — see [`Error::DuplicateWitness`].
        witness: Qualifier,
    },
    /// Two distinct superclass projections of local `use` binders match a goal at the same minimal depth — no principled tiebreak exists. Each is named by the type of the premise it is reached from, which the reader wrote; `second` is `None` where both are reached from one premise, by two paths. `reached` is what each path reaches, in the order the premises are named: each holds the goal, so two written apart are one by conversion.
    AmbiguousWitness {
        goal: Box<Reported>,
        first: Box<Reported>,
        second: Option<Box<Reported>>,
        reached: [Box<Reported>; 2],
    },
    /// The superclass graph (concepts' `use`-marked fields) has a cycle.
    CyclicSuperclass {
        concept: Global,
    },
    /// A concept's `use`-marked field whose type reduces to no application of a registered concept (e.g. to a struct or an inductive): resolution answers nothing else, so it reaches no superclass.
    UnknownSuperclass {
        concept: Global,
        target: Box<Reported>,
    },
    /// A concept's `use`-marked field asks for `held`, which `premise`, a dictionary the concept takes, answers already, itself or through a superclass: the concept would hold a second copy of the dictionary it is about, and its laws would read the copy.
    SuperclassOfPremise {
        concept: Global,
        held: Box<Reported>,
        premise: Box<Reported>,
    },
    /// The type of a telescope's entry needs a dictionary that `premise`, a `use` member written after it, answers: an entry reads what stands before it alone.
    PremiseWrittenAfter {
        premise: Box<Reported>,
    },
    /// A witness's concept parameter at `position` (0-based) does not reduce to a keyable head — a declared type, an intrinsic type or a tuple type, or a function whose body applies one as written — nothing to key the table entry on.
    InvalidWitnessHead {
        position: usize,
        head: Box<Reported>,
    },
    /// A witness whose signature registers under a key its spelling does not say. A witness of the unit answers questions under the key its lowered signature spells before it elaborates (`Spelled`), so the two are one key or the witness is refused: `spelled` is the key the spelling gives, where it gives one.
    WitnessKeyNotSpelled {
        concept: Global,
        key: WitnessKey,
        spelled: Option<WitnessKey>,
    },
    /// A witness for a parameterless concept: with no parameter heads there is nothing to key the global table entry on, so such a concept is supplied through a local `use` binder instead.
    ParameterlessWitnessConcept {
        concept: Global,
    },
    /// A witness's annotation does not elaborate to an application of a registered concept.
    WitnessNotAConcept {
        found: Box<Reported>,
    },
    /// A witness's annotation refused before it elaborated, its head applied as no concept can be: `written` is the annotation as written.
    WitnessHeadNotAConcept {
        written: Box<Lowered>,
    },
    /// A `use` parameter's type is not a concept application, so resolution could answer no call that omits it. `proposition` says whether the type is a proof the author likely meant to have discharged, which an implicit parameter does.
    UseParameterNotAConcept {
        found: Box<Reported>,
        proposition: bool,
    },
    /// An `@` member whose type is a concept application and that no later member's type nor the result mentions. Unification fills an `@` slot from a later type and resolution fills only `use` slots, so nothing can fill this one; the dual of [`Error::UseParameterNotAConcept`].
    ImplicitConceptMemberUnfillable {
        found: Box<Reported>,
    },
    /// A `use` premise of a witness that is not smaller than the witness's own concept application — a variable its telescope does not bind, a variable used more often than there, or no fewer nodes — so resolution through it would not be decreasing.
    NonRegularWitnessPremise {
        premise: Box<Reported>,
    },
    /// A `use` premise of a witness in which a call, a match, a field read or an operation stands over one of the witness's own parameters once it is reduced at every part: what that comes to is whatever the parameter makes it where the witness is used, so the premise has no size where the witness is declared, and resolution's end rests on that size.
    UnweighedWitnessPremise {
        premise: Box<Reported>,
    },
    /// An `@` parameter of a witness that its head gives no goal an answer for, as `Gap(a + b)` gives none for `a`: a goal is held to the head by a comparison that chooses nothing, so the witness answers none.
    WitnessParameterLeftOpen {
        parameter: Box<Reported>,
        head: Box<Reported>,
    },
    /// A witness telescope declares an explicit parameter; nothing could supply it at resolution time.
    ExplicitWitnessParam,
    /// An arm of an indexed-inductive match was omitted, but inversion could not prove the case impossible at the scrutinee's indices.
    MissingArmNotImpossible {
        tag: Atom,
    },
    /// A read of what a refused or withheld declaration declares, through an edge no lowered term shows: a witness goal keyed where its witness stood, or a name the elaboration wrote that it declares. Never reported: the item that met it is withheld as any dependent of a refusal is, so the one report the reader sees is the refusal's own, and this exists only to carry that verdict out of the read.
    Poisoned,
    /// A read of a declaration that has not elaborated. Never reported: the attempt that met it is void and is made again once the declaration has, and this exists only to cut the attempt short — what voids it is the need the read recorded (`Context::need`), whatever becomes of this.
    Unfinished,
    /// What an oracle answers where work of its own still waits once its question is read (`Context::with_oracle`). Read by whoever asked: a typing's verdict as `blocked`, a candidate's re-validation as undecided, a witness's resolution as none.
    Undecided,
    /// What ends a match the prover wrote for a claim where a case of it is not shown. Never reported: whoever wrote the match reads it, and the claim is refused as a whole.
    CaseNotShown,
    /// A report its raise held and did not build. Never reported: where a refusal stands, `Error::shown` builds it into the report it stands for, and one thrown away with the attempt that raised it is never built.
    Pending(Box<Pending>),
    Located {
        extent: Extent,
        error: Box<Error>,
    },
    /// The declaration whose elaboration raised `error`, by the names it declares.
    ///
    /// A sibling of [`Error::Located`] rather than a message prefix: the context is structured, so a consumer can still match on the underlying error, and every failure gains a name without each raising site formatting one. The first name is the reader position a report about the declaration is spelled for, since its module and the imports in scope there decide what reaches a name.
    InDeclaration {
        names: Vec<Global>,
        error: Box<Error>,
    },
    /// `error` was raised under `arms`, innermost first: each arm around it that is never taken, and each of several alternatives, which the report says beside what failed.
    InArms {
        arms: Vec<EnclosingArm>,
        error: Box<Error>,
    },
    /// A refusal raised against the type a term was checked at, where that type is the slot of a callee the term fills: the report says which, as every refusal raised against an argument does.
    CheckedAs {
        site: Box<ArgumentSite>,
        error: Box<Error>,
    },
    /// A refusal whose judgment stopped at a definition nothing unfolds: the report names it beneath, and why nothing does, one account whatever was refused.
    Stopped {
        stopped: Box<Stopped>,
        error: Box<Error>,
    },
    /// An error whose report asked more than its budget held, whichever of its questions did: the report says that it may leave something out, and names no other cause (`Error::ran_out`).
    ReportRanOut {
        error: Box<Error>,
    },
    /// A refusal of a pattern by the type of the value it takes apart, where that value is had from the one given: the report says how, as a mismatch does ([`Given`]).
    Instead {
        given: Given,
        error: Box<Error>,
    },
    /// A refusal stating a type that is one type or another by what a value is, which nothing says where the refusal stands: the report names the value, as why the type has no shape there.
    Resting {
        /// The type, as the refusal states it.
        type_: Box<Reported>,
        /// The value a `match` of the type's takes apart.
        value: Box<Reported>,
        error: Box<Error>,
    },
    /// A budget spent looking for a value of what `member`, of a recursion not shown to end, answers: the report says what it was spent on, and that an arm would show one, which is read before anything is looked for.
    SoughtValue {
        member: CycleMember,
        /// What the member answers past its parameters.
        answer: Box<Reported>,
        error: Box<Error>,
    },
    /// A refusal that found no cases or fields of `member`, raised inside the item that declares it: the report says the member is being declared there, where it is its item's binder, named as the report names that binder, and nothing reads what it holds.
    BeingDeclared {
        member: Free,
        error: Box<Error>,
    },
    /// Where `error` arose, as its reader stands there (`ReaderScope`): the position its terms are settled for and spelled for. A sibling of [`Error::Located`], attached by the same drivers.
    InScope {
        scope: ReaderScope,
        error: Box<Error>,
    },
    /// Several refusals reported together, in the order their items were elaborated: what a module holding more than one refused item raises, so one run reports every failure rather than the first. Never empty and never nested — `Error::batch` flattens, and a batch of one is that member — and never wrapped, since each member carries its own location and declaration.
    Batch(Vec<Error>),
}

// Each refusal by the name its variant is declared under, what `wonder --false` and the soundness board name a refusal of the elaborator's by: exhaustive, so a variant added or removed does not compile until it is named here.
variants!(Error {
    ReduceExhausted,
    ConvertExhausted,
    UniverseInconsistency,
    ByteLiteralOutOfRange,
    BoolLiteralOutOfRange,
    FltLiteralOutOfRange,
    TypeMismatch,
    NoValue,
    RejectedCandidate,
    BinderOutOfScope,
    StrandedSequencing,
    UnembeddedAction,
    UndeterminedType,
    NotAFunction,
    NotAFunctionType,
    NotATuple,
    NotASlotOf,
    NotATupleType,
    TupleArityMismatch,
    TupleIndexOutOfBounds,
    UnknownTupleLabel,
    DuplicateTupleLabel,
    DuplicateInduct,
    DuplicateStruct,
    DuplicateConcept,
    TupleFieldNameMismatch,
    NotListType,
    WrongNumberOfArguments,
    SurplusFuncBinders,
    BinderPlicityMismatch,
    UnknownMatchConstructor,
    MatchCaseMissing,
    CtorArityMismatch,
    MatrixInconsistentShape,
    MatrixDefaultNamesAConstructor,
    MatrixDuplicateRow,
    BindCannotFail,
    MatrixUncovered,
    MatrixGuarded,
    MatrixGuardedBeforeCase,
    MatrixArmsMeet,
    MatrixAlternativesMeet,
    MatrixStructHead,
    MatrixTupleArity,
    MatrixLiteralColumn,
    MatrixByteSuccessor,
    NotAInductType,
    LargeElimOfProp,
    SortDecided,
    SortDecidedTwice,
    TooManySorts,
    RecordOverTwoSorts,
    RecordOfPropositions,
    InformativePropStruct,
    NotStrictlyPositive,
    HoldsItself,
    NotAStructType,
    StructArityMismatch,
    WrongNumberOfFields,
    HiddenFieldUnmarked,
    PlainFieldMarked,
    FieldOutOfOrder,
    UnnamedField,
    UnknownDeclaration,
    UnknownStructField,
    ConceptWithoutMethod,
    UseEntryOutsideConcept,
    SpreadBaseTypeMismatch,
    PrivateField,
    ExposedRepresentation,
    PrivateRepresentation,
    NoDerivation,
    Underivable,
    DeriveOutsideWitness,
    UnboundVariable,
    CannotInfer,
    PostponedCheck,
    PostponedConversion,
    AmbiguousSpines,
    BangRegionUndetermined,
    BangRegionNotAMonad,
    BangOutsideAFunction,
    OperatorUndefined,
    UndischargedBound,
    UninferredImplicit,
    ImplicitAtOtherSort,
    DomainNeverDetermined,
    WitnessMemberNeverStated,
    HiddenMemberOutOfOrder,
    HiddenMemberWithoutSlot,
    NoHiddenParameter,
    NoWitness,
    DeclarationCycle,
    EvaluationCycle,
    IndexedByItsGroup,
    TypeNeedsItsRecursion,
    Goal,
    Goals,
    DuplicateWitness,
    OrphanWitness,
    AmbiguousWitness,
    CyclicSuperclass,
    UnknownSuperclass,
    SuperclassOfPremise,
    PremiseWrittenAfter,
    InvalidWitnessHead,
    WitnessKeyNotSpelled,
    ParameterlessWitnessConcept,
    WitnessNotAConcept,
    WitnessHeadNotAConcept,
    UseParameterNotAConcept,
    ImplicitConceptMemberUnfillable,
    NonRegularWitnessPremise,
    UnweighedWitnessPremise,
    WitnessParameterLeftOpen,
    ExplicitWitnessParam,
    MissingArmNotImpossible,
    Poisoned,
    Unfinished,
    Undecided,
    CaseNotShown,
    Pending,
    Located,
    InDeclaration,
    InArms,
    CheckedAs,
    Stopped,
    ReportRanOut,
    Instead,
    Resting,
    SoughtValue,
    BeingDeclared,
    InScope,
    Batch,
});

impl Error {
    /// The error beneath what located it, where it was raised: what a refusal is named by, in `wonder --false`'s answer and the soundness board's records.
    pub fn raised(&self) -> &Error {
        let mut error = self;
        while let Some(inner) = error.context() {
            error = inner;
        }

        error
    }

    /// The declaration the error was raised in, read beneath what located it: the innermost one a wrapper names, and none where it was raised at a program's closing term.
    pub fn declared_in(&self) -> Option<&Global> {
        match self {
            Error::InDeclaration { names, error } => error.declared_in().or(names.first()),
            Error::InScope { scope, error } => error.declared_in().or(scope.member.as_ref()),
            error => error.context()?.declared_in(),
        }
    }

    /// The error this one says more of, where it says more of one.
    fn context(&self) -> Option<&Error> {
        let mut context = None;
        self.each_part(&mut |part| {
            if let Part::Context(error) = part {
                context = Some(error);
            }
        });

        context
    }

    /// Hand `visit` every part of this error, in the order its message shows them.
    fn each_part<'e>(
        &'e self,
        visit: &mut dyn FnMut(Part<'e, &'e Error, &'e Reported, &'e Refusal>),
    ) {
        parts!(self, visit, terms);
    }

    /// [`Error::each_part`], each error, term and refusal to be written over.
    fn each_part_mut(
        &mut self,
        visit: &mut dyn FnMut(Part<'_, &mut Error, &mut Reported, &mut Refusal>),
    ) {
        parts!(self, visit, terms_mut);
    }

    /// The types this error's own message states, whatever it holds beneath: those read for a shape they did not have, and a mismatch's two sides where they are types.
    pub(crate) fn stated_types(&self) -> Vec<&Term> {
        let mut stated = Vec::new();
        self.each_part(&mut |part| {
            if let Part::Stated(type_) = part {
                stated.push(type_.held());
            }
        });

        stated
    }

    /// Whether this is a mismatch that parted at two numbers a law of the ring holds equal ([`Parted::law`]). Such a pair is told of the law and of no definition it stops at: the law proves the two equal whatever a call in them comes to, so it is the way out with the definition as it is.
    pub(crate) fn parted_by_law(&self) -> bool {
        matches!(self, Self::TypeMismatch { parted: Some(parted), .. } if parted.law.is_some())
    }

    /// Make every error this one holds what `build` makes of it: the one it says more of, a candidate's refusal, and each member of a batch.
    pub(crate) fn rebuild_held(&mut self, build: &mut dyn FnMut(Error) -> Error) {
        self.each_part_mut(&mut |part| {
            if let Part::Context(error) | Part::Candidate(error) | Part::Member(error) = part {
                // Moved out for the length of the call: nothing reads the place until what is built stands there.
                let held = mem::replace(error, Error::Unfinished);
                *error = build(held);
            }
        });
    }
}

impl Error {
    /// Phrase a [`ReduceError`] as a user-facing diagnostic. The reducer reports what the term did; naming it is this crate's job, which is why the conversion lives on [`Error`] rather than on the core failure. The `exhausted` callback lets each caller decide what a spent budget reports — the term being reduced, or the pair being compared — and is handed the refusal to keep.
    pub fn from_reduce(error: ReduceError, exhausted: impl FnOnce(ReduceError) -> Error) -> Error {
        match error {
            refusal @ ReduceError::Exhausted { .. } => exhausted(refusal),
            ReduceError::Universe(error) => Error::from(error),
        }
    }

    pub fn reduce_exhausted<T: Into<Term>>(term: T, refusal: ReduceError) -> Self {
        Self::ReduceExhausted {
            term: Box::new(Reported::from(term)),
            matched: None,
            left_out: false,
            refusal,
        }
    }

    /// This error, raised by computing what a match leaves a case to no arm on, saying so where the budget is why.
    pub fn on_a_case_left_out(mut self) -> Self {
        if let Self::ReduceExhausted { left_out, .. } = &mut self {
            *left_out = true;
        }

        self
    }

    pub fn convert_exhausted<T: Into<Term>, U: Into<Term>>(
        this: T,
        that: U,
        refusal: ReduceError,
    ) -> Self {
        Self::ConvertExhausted {
            this: Box::new(Reported::from(this)),
            that: Box::new(Reported::from(that)),
            matched: None,
            refusal,
        }
    }

    pub fn type_mismatch<U: Into<Term>, V: Into<Term>>(inferred: U, expected: V) -> Self {
        Self::TypeMismatch {
            inferred: Box::new(Reported::from(inferred)),
            expected: Box::new(Reported::from(expected)),
            parted: None,
            given: None,
            among_arms: false,
        }
    }

    /// This report saying whether the type expected is one the arms of a `match` settle among themselves, where it is a type mismatch; any other report says what it says already.
    pub fn among_arms(mut self, settled: bool) -> Self {
        if let Self::TypeMismatch { among_arms, .. } = &mut self {
            *among_arms = settled;
        }

        self
    }

    pub fn rejected_candidate<T: Into<Term>>(watched: Watched, candidate: T, error: Error) -> Self {
        Self::RejectedCandidate {
            watched: Box::new(watched),
            candidate: Box::new(Reported::from(candidate)),
            error: Box::new(error),
        }
    }

    pub fn binder_out_of_scope<T: Into<Term>, U: Into<Term>>(
        watched: Watched,
        candidate: T,
        binder: U,
        bound: Option<Extent>,
    ) -> Self {
        Self::BinderOutOfScope {
            watched: Box::new(watched),
            candidate: Box::new(Reported::from(candidate)),
            binder: Box::new(Reported::from(binder)),
            bound: bound.map(Box::new),
        }
    }

    pub fn stranded_sequencing<V: Into<Term>>(sequenced: Option<Term>, region: V) -> Self {
        Self::StrandedSequencing {
            sequenced: sequenced.map(|term| Box::new(term.into())),
            region: Box::new(Reported::from(region)),
        }
    }

    pub fn unembedded_action<U: Into<Term>, V: Into<Term>>(
        action: U,
        expected: V,
        premise: Option<Term>,
        passages: Vec<Passage>,
    ) -> Self {
        Self::UnembeddedAction {
            action: Box::new(Reported::from(action)),
            expected: Box::new(Reported::from(expected)),
            premise: premise.map(|premise| Box::new(Reported::from(premise))),
            passages,
        }
    }

    pub fn postponed_check<U: Into<Term>>(expected: U, watching: Vec<Watched>) -> Self {
        Self::PostponedCheck {
            expected: Box::new(Reported::from(expected)),
            watching,
        }
    }

    pub fn postponed_conversion<T: Into<Term>, U: Into<Term>>(
        this: T,
        that: U,
        watching: Vec<Watched>,
        under_refinements: bool,
    ) -> Self {
        Self::PostponedConversion {
            this: Box::new(Reported::from(this)),
            that: Box::new(Reported::from(that)),
            watching,
            under_refinements,
        }
    }

    pub fn ambiguous_spines<T: Into<Term>, U: Into<Term>>(
        watched: Watched,
        one: T,
        another: U,
    ) -> Self {
        Self::AmbiguousSpines {
            watched: Box::new(watched),
            one: Box::new(Reported::from(one)),
            another: Box::new(Reported::from(another)),
        }
    }

    pub fn bang_region_undetermined() -> Self {
        Self::BangRegionUndetermined
    }

    pub fn bang_region_not_a_monad<U: Into<Term>, V: Into<Term>>(
        region: U,
        reduced: V,
        sequencing: Option<Term>,
    ) -> Self {
        Self::BangRegionNotAMonad {
            region: Box::new(Reported::from(region)),
            reduced: Box::new(Reported::from(reduced)),
            sequencing: sequencing.map(|sequencing| Box::new(Reported::from(sequencing))),
        }
    }

    pub fn bang_outside_a_function() -> Self {
        Self::BangOutsideAFunction
    }

    pub fn not_a_function<U: Into<Term>, V: Into<Term>>(head_type: U, reduced: Option<V>) -> Self {
        Self::NotAFunction {
            head_type: Box::new(Reported::from(head_type)),
            reduced: reduced.map(|reduced| Box::new(Reported::from(reduced))),
        }
    }

    pub fn not_a_function_type<U: Into<Term>, V: Into<Term>>(expected: U, reduced: V) -> Self {
        Self::NotAFunctionType {
            expected: Box::new(Reported::from(expected)),
            reduced: Box::new(Reported::from(reduced)),
            function_typed: None,
        }
    }

    /// Point a lambda refused against a non-function type at the later parameter its callee takes a function as. Only that refusal takes it — the one an argument in the wrong position produces — and only once, through the wrappers already on.
    pub fn pointing_at_function(self, hint: FunctionTyped) -> Self {
        match self {
            Self::NotAFunctionType {
                expected,
                reduced,
                function_typed: None,
            } => Self::NotAFunctionType {
                expected,
                reduced,
                function_typed: Some(Box::new(hint)),
            },
            Self::Located { extent, error } => Self::Located {
                extent,
                error: Box::new(error.pointing_at_function(hint)),
            },
            Self::InScope { scope, error } => Self::InScope {
                scope,
                error: Box::new(error.pointing_at_function(hint)),
            },
            Self::CheckedAs { site, error } => Self::CheckedAs {
                site,
                error: Box::new(error.pointing_at_function(hint)),
            },
            Self::Pending(pending) => Self::Pending(Box::new(
                pending.then(move |error| error.pointing_at_function(hint)),
            )),
            error => error,
        }
    }

    pub fn not_a_tuple<U: Into<Term>, V: Into<Term>>(head_type: U, reduced: V) -> Self {
        Self::NotATuple {
            head_type: Box::new(Reported::from(head_type)),
            reduced: Box::new(Reported::from(reduced)),
            label: None,
        }
    }

    /// A field read by `label` off a value of `head_type`, which came to `reduced`, no tuple and no structure.
    pub fn no_field_to_read<U: Into<Term>, V: Into<Term>>(
        head_type: U,
        reduced: V,
        label: String,
    ) -> Self {
        Self::NotATuple {
            head_type: Box::new(Reported::from(head_type)),
            reduced: Box::new(Reported::from(reduced)),
            label: Some(label),
        }
    }

    /// A slot of `named`, or a tuple's where it names none, read off a value of `head_type`, which is not what the slot is of.
    pub fn not_a_slot_of<U: Into<Term>>(named: Option<Global>, head_type: U) -> Self {
        Self::NotASlotOf {
            named,
            head_type: Box::new(Reported::from(head_type)),
        }
    }

    pub fn not_a_tuple_type<U: Into<Term>, V: Into<Term>>(
        expected: U,
        reduced: V,
        unit_for_a_type: bool,
    ) -> Self {
        Self::NotATupleType {
            expected: Box::new(Reported::from(expected)),
            reduced: Box::new(Reported::from(reduced)),
            unit_for_a_type,
        }
    }

    pub fn tuple_arity_mismatch(expected: usize, got: usize) -> Self {
        Self::TupleArityMismatch { expected, got }
    }

    pub fn tuple_index_out_of_bounds(index: usize, arity: usize) -> Self {
        Self::TupleIndexOutOfBounds { index, arity }
    }

    pub fn unknown_tuple_label(label: String, available: Vec<String>) -> Self {
        Self::UnknownTupleLabel { label, available }
    }

    pub fn duplicate_tuple_label(label: String) -> Self {
        Self::DuplicateTupleLabel { label }
    }

    pub fn duplicate_induct(name: Global) -> Self {
        Self::DuplicateInduct { name }
    }

    pub fn duplicate_struct(name: Global) -> Self {
        Self::DuplicateStruct { name }
    }

    pub fn duplicate_concept(name: Global) -> Self {
        Self::DuplicateConcept { name }
    }

    pub fn tuple_field_name_mismatch(written: String, expected: String, position: usize) -> Self {
        Self::TupleFieldNameMismatch {
            written,
            expected,
            position,
        }
    }

    pub fn not_list_type<U: Into<Term>, V: Into<Term>>(head_type: U, reduced: V) -> Self {
        Self::NotListType {
            head_type: Box::new(Reported::from(head_type)),
            reduced: Box::new(Reported::from(reduced)),
        }
    }

    pub fn wrong_number_of_arguments(expected: usize, got: usize) -> Self {
        Self::WrongNumberOfArguments {
            expected,
            got,
            answers_a_function: false,
            missing: Vec::new(),
            callee: None,
        }
    }

    /// [`Error::wrong_number_of_arguments`] for a call written with too few, `missing` naming the parameters it wrote none for, where each has a name.
    pub fn arguments_left_out(expected: usize, got: usize, missing: Vec<String>) -> Self {
        Self::WrongNumberOfArguments {
            expected,
            got,
            answers_a_function: false,
            missing,
            callee: None,
        }
    }

    /// This refusal of an argument count, as a count of `callee`'s arguments; any other refusal as it is.
    pub fn of_callee(self, callee: Callee) -> Self {
        match self {
            Self::WrongNumberOfArguments {
                expected,
                got,
                answers_a_function,
                missing,
                ..
            } => Self::WrongNumberOfArguments {
                expected,
                got,
                answers_a_function,
                missing,
                callee: Some(callee),
            },
            error => error,
        }
    }

    /// [`Error::wrong_number_of_arguments`] for a call written with arguments past its list, `answers_a_function` saying whether what the call answers is itself a function.
    pub fn arguments_past_the_list(expected: usize, got: usize, answers_a_function: bool) -> Self {
        Self::WrongNumberOfArguments {
            expected,
            got,
            answers_a_function,
            missing: Vec::new(),
            callee: None,
        }
    }

    pub fn surplus_func_binders(surplus: usize, slots: usize) -> Self {
        Self::SurplusFuncBinders { surplus, slots }
    }

    pub fn unknown_match_constructor(
        type_name: Global,
        tag: String,
        constructors: Vec<String>,
    ) -> Self {
        Self::UnknownMatchConstructor {
            type_name,
            tag,
            constructors,
        }
    }

    pub fn match_case_missing(type_name: Global, tag: String) -> Self {
        Self::MatchCaseMissing { type_name, tag }
    }

    pub fn not_a_induct_type<U: Into<Term>, V: Into<Term>>(
        head_type: U,
        reduced: V,
        no_arms: bool,
        fields: Option<Vec<String>>,
    ) -> Self {
        Self::NotAInductType {
            head_type: Box::new(Reported::from(head_type)),
            reduced: Box::new(Reported::from(reduced)),
            no_arms,
            fields,
        }
    }

    pub fn large_elim_of_prop(name: Global, holds_proofs: bool) -> Self {
        Self::LargeElimOfProp { name, holds_proofs }
    }

    pub fn sort_decided(prop: bool, by: Option<Extent>) -> Self {
        Self::SortDecided { prop, by }
    }

    pub fn sort_decided_twice(prop: bool, other: Option<Extent>) -> Self {
        Self::SortDecidedTwice { prop, other }
    }

    pub fn too_many_sorts(stated: usize) -> Self {
        Self::TooManySorts { stated }
    }

    pub fn record_over_two_sorts() -> Self {
        Self::RecordOverTwoSorts
    }

    pub fn record_of_propositions() -> Self {
        Self::RecordOfPropositions
    }

    pub fn informative_prop_struct<F: Into<String>, T: Into<Term>>(
        name: Global,
        keyword: RecordKeyword,
        mark: Plicity,
        field: F,
        field_type: T,
    ) -> Self {
        Self::InformativePropStruct {
            name,
            keyword,
            mark,
            field: field.into(),
            field_type: Box::new(Reported::from(field_type)),
        }
    }

    pub fn not_strictly_positive<T: Into<Term>>(
        name: Global,
        part: DeclaredPart,
        site_type: T,
        polarity: Polarity,
        of_a_value: bool,
    ) -> Self {
        Self::NotStrictlyPositive {
            name,
            part,
            site_type: Box::new(Reported::from(site_type)),
            polarity,
            of_a_value,
        }
    }

    pub fn holds_itself<T: Into<Term>>(name: Global, part: DeclaredPart, site_type: T) -> Self {
        Self::HoldsItself {
            name,
            part,
            site_type: Box::new(Reported::from(site_type)),
        }
    }

    pub fn not_a_struct_type<U: Into<Term>>(found: U) -> Self {
        Self::NotAStructType {
            found: Box::new(Reported::from(found)),
        }
    }

    pub fn struct_arity_mismatch(name: Global, expected: usize, got: usize) -> Self {
        Self::StructArityMismatch {
            name,
            expected,
            got,
        }
    }

    pub fn wrong_number_of_fields(
        name: Global,
        keyword: RecordKeyword,
        expected: usize,
        got: usize,
        missing: Vec<String>,
    ) -> Self {
        Self::WrongNumberOfFields {
            name,
            keyword,
            expected,
            got,
            missing: missing.into_boxed_slice(),
        }
    }

    pub fn hidden_field_unmarked(name: Global, label: String) -> Self {
        Self::HiddenFieldUnmarked { name, label }
    }

    pub fn plain_field_marked(name: Global, label: String) -> Self {
        Self::PlainFieldMarked { name, label }
    }

    pub fn field_out_of_order(
        name: Global,
        keyword: RecordKeyword,
        label: Option<String>,
        order: Vec<String>,
        repeated: bool,
    ) -> Self {
        Self::FieldOutOfOrder {
            name,
            keyword,
            label,
            order,
            repeated,
        }
    }

    pub fn unnamed_field(
        name: Global,
        keyword: RecordKeyword,
        mark: Plicity,
        available: Vec<String>,
    ) -> Self {
        Self::UnnamedField {
            name,
            keyword,
            mark,
            available,
        }
    }

    /// A nominal type whose declaration is missing from the registry — a well-typed term can only carry a declared nominal head, so this is an invariant violation surfaced as a diagnostic rather than a panic.
    pub fn unknown_declaration(name: Global) -> Self {
        Self::UnknownDeclaration { name }
    }

    pub fn unknown_struct_field(
        name: Global,
        keyword: RecordKeyword,
        label: String,
        bare: Option<String>,
        available: Vec<String>,
        unnamed: bool,
    ) -> Self {
        Self::UnknownStructField {
            name,
            keyword,
            label,
            bare,
            available,
            unnamed,
        }
    }

    pub fn concept_without_method(concept: Global, method: impl Into<String>) -> Self {
        Self::ConceptWithoutMethod {
            concept,
            method: method.into(),
        }
    }

    pub fn use_entry_outside_concept(name: Global) -> Self {
        Self::UseEntryOutsideConcept { name }
    }

    pub fn spread_base_type_mismatch<T: Into<Term>>(name: Global, found: T) -> Self {
        Self::SpreadBaseTypeMismatch {
            name,
            found: Box::new(Reported::from(found)),
        }
    }

    pub fn private_field<F: Into<String>>(name: Global, field: F) -> Self {
        Self::PrivateField {
            name,
            field: field.into(),
        }
    }

    pub fn exposed_representation(
        [by, seen]: [Global; 2],
        representation: bool,
        kept: Global,
        opened: OpenedBy,
    ) -> Self {
        Self::ExposedRepresentation {
            by,
            seen: (seen != by).then(|| Box::new(seen)),
            representation,
            kept,
            opened,
        }
    }

    pub fn private_representation(name: Global) -> Self {
        Self::PrivateRepresentation { name }
    }

    pub fn no_derivation(concept: Global) -> Self {
        Self::NoDerivation { concept }
    }

    pub fn underivable<T: Into<Term>>(concept: Global, key: T, reason: Underivable) -> Self {
        Self::Underivable {
            concept,
            key: Box::new(Reported::from(key)),
            reason,
        }
    }

    pub fn derive_outside_witness() -> Self {
        Self::DeriveOutsideWitness
    }

    pub fn ctor_arity_mismatch<A: Into<Atom>>(atom: A, expected: usize, got: usize) -> Self {
        Self::CtorArityMismatch {
            atom: atom.into(),
            expected,
            got,
        }
    }

    pub fn unbound_variable<T: Into<Term>>(var: T, why: Option<&Unresolved>) -> Self {
        Self::UnboundVariable {
            term: Box::new(Reported::from(var)),
            why: why.cloned().map(Box::new),
        }
    }

    pub fn operator_undefined<T: Into<Term>>(symbol: String, type_: T) -> Self {
        Self::OperatorUndefined {
            symbol,
            type_: Box::new(Reported::from(type_)),
        }
    }

    pub fn undischarged_bound(
        slot: ArgumentSlot,
        bound: Term,
        reduct: Option<Term>,
        refuted: bool,
        asked_for: bool,
        refusal: Option<Refusal>,
    ) -> Self {
        Self::UndischargedBound {
            slot: Box::new(slot),
            bound: Box::new(bound.into()),
            reduct: reduct.map(|term| {
                Box::new(Reduct {
                    shown: term.into(),
                    whole: None,
                })
            }),
            refuted,
            asked_for,
            refusal: refusal.map(Box::new),
        }
    }

    pub fn uninferred_implicit(slot: ArgumentSlot, type_: Term) -> Self {
        Self::UninferredImplicit {
            slot,
            type_: Box::new(type_.into()),
            unread: None,
        }
    }

    /// [`Error::uninferred_implicit`], of a member a type was given for that it is not read off.
    pub fn unread_implicit(slot: ArgumentSlot, type_: Term, unread: Unread) -> Self {
        Self::UninferredImplicit {
            slot,
            type_: Box::new(type_.into()),
            unread: Some(Box::new(unread)),
        }
    }

    pub fn implicit_at_other_sort(slot: ArgumentSlot, given: Term, proposition: bool) -> Self {
        Self::ImplicitAtOtherSort {
            slot,
            given: Box::new(given.into()),
            proposition,
        }
    }

    pub fn domain_never_determined(binder: Option<String>) -> Self {
        Self::DomainNeverDetermined { binder }
    }

    pub fn witness_member_never_stated() -> Self {
        Self::WitnessMemberNeverStated
    }

    pub fn hidden_member_out_of_order(
        written: Plicity,
        slot: Plicity,
        binder: Option<&str>,
    ) -> Self {
        Self::HiddenMemberOutOfOrder {
            written,
            slot,
            binder: binder.map(str::to_string),
        }
    }

    pub fn matrix_inconsistent_shape(shapes: Option<(PatternShape, PatternShape)>) -> Self {
        Self::MatrixInconsistentShape { shapes }
    }

    pub fn hidden_member_without_slot(written: Plicity) -> Self {
        Self::HiddenMemberWithoutSlot { written }
    }

    pub fn no_hidden_parameter(callee: Callee, written: Plicity) -> Self {
        Self::NoHiddenParameter { callee, written }
    }

    pub fn no_witness<T: Into<Term>>(
        goal: T,
        keyed: Option<Term>,
        callee: Callee,
        role: Option<WitnessRole>,
        need: Option<Need>,
        near: Option<Near>,
    ) -> Self {
        Self::NoWitness {
            goal: Box::new(Reported::from(goal)),
            keyed: keyed.map(|keyed| Box::new(Reported::from(keyed))),
            callee: Box::new(callee),
            role: role.map(Box::new),
            need,
            near,
            guessed: None,
            derivable: None,
        }
    }

    /// This report saying how the program derives the witness, where it is one of a missing witness; any other says what it says already.
    pub fn derivable(mut self, derived: Option<Derivable>) -> Self {
        if let Self::NoWitness { derivable, .. } = &mut self {
            *derivable = derived;
        }

        self
    }

    /// This report telling the guess it was refused for, where it is one of a missing witness; any other says what it says already.
    pub fn guessed(mut self, told: Option<Box<Guessed>>) -> Self {
        if let Self::NoWitness { guessed, .. } = &mut self {
            *guessed = told;
        }

        self
    }

    /// The cycle through the declarations `members`, in source order, each needing of the next what `needs` says, from the first round: each definition and each former of each by its name, and a witness, which has none, by the type it is declared at.
    pub fn declaration_cycle(members: &[&Item<Lowered>], needs: Vec<CycleNeed>) -> Self {
        Self::DeclarationCycle {
            members: members
                .iter()
                .flat_map(|item| CycleMember::declared_by(item))
                .collect(),
            needs,
        }
    }

    pub fn goal(scope: Vec<(Term, Term)>, goal: Term, solution: Option<Term>) -> Self {
        Self::Goal {
            scope: scope
                .into_iter()
                .map(|(name, type_)| (name.into(), type_.into()))
                .collect(),
            goal: Box::new(goal.into()),
            solution: solution.map(|term| Box::new(term.into())),
        }
    }

    pub fn goals(reports: Vec<GoalReport>) -> Self {
        Self::Goals(reports)
    }

    /// `errors` as one error: the member itself when there is one, otherwise a flat [`Error::Batch`] in the given order. `errors` must not be empty — a batch of nothing is not a failure.
    pub fn batch(errors: Vec<Error>) -> Self {
        let mut members = Vec::with_capacity(errors.len());
        for error in errors {
            match error {
                Self::Batch(inner) => members.extend(inner),
                error => members.push(error),
            }
        }

        match members.len() {
            0 => panic!("a batch of no refusals"),
            1 => members.pop().expect("the one member"),
            _ => Self::Batch(members),
        }
    }

    /// The refusals this error is made of: the members of a batch, or the error itself.
    pub fn each(&self) -> impl Iterator<Item = &Error> {
        match self {
            Self::Batch(errors) => errors.iter(),
            error => std::slice::from_ref(error).iter(),
        }
    }

    /// Whether this failure is a written-goal batch — incomplete development state rather than a hard error. The process boundary reports the two distinctly (the CLI exits 2 for incomplete, 1 for hard), so the distinction must survive formatting. A batch of refusals is incomplete only when every member is; the compile path classifies its members one by one.
    pub fn is_incomplete(&self) -> bool {
        match self {
            Self::Goals(_) => true,
            Self::Batch(errors) => errors.iter().all(Error::is_incomplete),
            error => error.context().is_some_and(Error::is_incomplete),
        }
    }

    /// A second witness at `key` of `concept`, declared in `second`, where `first` stands: the witness and its declaring module.
    pub fn duplicate_witness(
        concept: Global,
        key: WitnessKey,
        first: (Global, Qualifier),
        second: Qualifier,
    ) -> Self {
        let (standing, first) = first;

        Self::DuplicateWitness {
            concept,
            key,
            first,
            second,
            standing,
        }
    }

    pub fn orphan_witness(concept: Global, key: WitnessKey, witness: Qualifier) -> Self {
        Self::OrphanWitness {
            concept,
            key,
            witness,
        }
    }

    pub fn ambiguous_witness<T: Into<Term>, U: Into<Term>>(
        goal: T,
        first: U,
        second: Option<Term>,
        reached: [Term; 2],
    ) -> Self {
        Self::AmbiguousWitness {
            goal: Box::new(Reported::from(goal)),
            first: Box::new(Reported::from(first)),
            second: second.map(|term| Box::new(term.into())),
            reached: reached.map(|term| Box::new(term.into())),
        }
    }

    pub fn cyclic_superclass(concept: Global) -> Self {
        Self::CyclicSuperclass { concept }
    }

    pub fn superclass_of_premise(concept: Global, held: Term, premise: Term) -> Self {
        Self::SuperclassOfPremise {
            concept,
            held: Box::new(Reported::from(held)),
            premise: Box::new(Reported::from(premise)),
        }
    }

    pub fn premise_written_after(premise: Term) -> Self {
        Self::PremiseWrittenAfter {
            premise: Box::new(Reported::from(premise)),
        }
    }

    pub fn unknown_superclass<T: Into<Term>>(concept: Global, target: T) -> Self {
        Self::UnknownSuperclass {
            concept,
            target: Box::new(Reported::from(target)),
        }
    }

    pub fn invalid_witness_head<T: Into<Term>>(position: usize, head: T) -> Self {
        Self::InvalidWitnessHead {
            position,
            head: Box::new(Reported::from(head)),
        }
    }

    pub fn witness_key_not_spelled(
        concept: Global,
        key: WitnessKey,
        spelled: Option<WitnessKey>,
    ) -> Self {
        Self::WitnessKeyNotSpelled {
            concept,
            key,
            spelled,
        }
    }

    pub fn parameterless_witness_concept(concept: Global) -> Self {
        Self::ParameterlessWitnessConcept { concept }
    }

    pub fn witness_not_a_concept<T: Into<Term>>(found: T) -> Self {
        Self::WitnessNotAConcept {
            found: Box::new(Reported::from(found)),
        }
    }

    /// A witness whose annotation, as written, applies a head that takes no arguments: no concept with parameters, which every witness keys on.
    pub fn witness_head_not_a_concept(written: Lowered) -> Self {
        Self::WitnessHeadNotAConcept {
            written: Box::new(written),
        }
    }

    pub fn use_parameter_not_a_concept<T: Into<Term>>(found: T, proposition: bool) -> Self {
        Self::UseParameterNotAConcept {
            found: Box::new(Reported::from(found)),
            proposition,
        }
    }

    pub fn implicit_concept_member_unfillable<T: Into<Term>>(found: T) -> Self {
        Self::ImplicitConceptMemberUnfillable {
            found: Box::new(Reported::from(found)),
        }
    }

    pub fn non_regular_witness_premise<T: Into<Term>>(premise: T) -> Self {
        Self::NonRegularWitnessPremise {
            premise: Box::new(Reported::from(premise)),
        }
    }

    pub fn unweighed_witness_premise<T: Into<Term>>(premise: T) -> Self {
        Self::UnweighedWitnessPremise {
            premise: Box::new(Reported::from(premise)),
        }
    }

    pub fn witness_parameter_left_open<P: Into<Term>, H: Into<Term>>(
        parameter: P,
        head: H,
    ) -> Self {
        Self::WitnessParameterLeftOpen {
            parameter: Box::new(Reported::from(parameter)),
            head: Box::new(Reported::from(head)),
        }
    }

    pub fn missing_arm_not_impossible(tag: Atom) -> Self {
        Self::MissingArmNotImpossible { tag }
    }

    /// Name the declaration this error arose in, by the names it declares. Innermost wins, matching [`Error::at`]: a nested item keeps its own attribution, and a batch's members already carry theirs.
    pub fn in_declaration(self, names: impl IntoIterator<Item = Global>) -> Self {
        match self {
            Self::InDeclaration { .. } | Self::Batch(_) => self,
            error => Self::InDeclaration {
                names: names.into_iter().collect(),
                error: Box::new(error),
            },
        }
    }

    /// Say that this refusal found no cases or fields of `member`, the binder of a member of the item it was raised in.
    pub fn being_declared(self, member: Free) -> Self {
        Self::BeingDeclared {
            member,
            error: Box::new(self),
        }
    }

    /// What a reason that no value takes `arm` is told of with this error, by the frames it was raised on, or by the arm's own where it recorded none. `None` where it stands in no such arm.
    pub fn told_of(&self, arm: &HeldFrames) -> Option<RuledOut> {
        let frames = self
            .reader_scope()
            .and_then(|scope| scope.frames.as_ref())
            .unwrap_or(arm);

        frames.stand_in(arm).then(|| frames.ruled_out(arm))
    }

    /// Say that the arm this error arose in is dead, for `dead`: a reason known where the arm opens, as its indices' clash is, or one a guard gives, found once an error is raised or a bound given up.
    pub fn in_dead_arm(self, told: RuledOut, dead: &DeadArm) -> Self {
        self.under_arm(EnclosingArm::Dead(told, dead.clone()))
    }

    /// Say that this error was raised under `arm`, outside every arm it names already.
    ///
    /// **A nest of arms is one wrapper.** Each arm around the error joins the ones it names, so an error is wrapped as many times as there are wrappers and not as deep as a program nests its arms, and no walk over one needs room for that depth. The two kinds share one list, so a report tells the arms in the order they stand.
    fn under_arm(mut self, arm: EnclosingArm) -> Self {
        if let Some(arms) = self.arms_mut() {
            arms.push(arm);
            return self;
        }

        Self::InArms {
            arms: vec![arm],
            error: Box::new(self),
        }
    }

    /// Say that what this error's report asks was not asked to its end, the budget it asked on spent: once, however many of its questions ran out. An error that is itself a spent budget's says so already, and each member of a batch and each goal is a report of its own.
    pub(crate) fn ran_out(self) -> Self {
        match self {
            Self::Batch(_) | Self::Goals(_) => self,
            error if error.is_only_spent() || error.says_it_ran_out() => error,
            error => Self::ReportRanOut {
                error: Box::new(error),
            },
        }
    }

    /// Whether this error is a spent budget's and says nothing else: a case no arm matches, and a bound nothing discharged, that names a guard not computed is the budget's too, and a report of its own.
    pub fn is_only_spent(&self) -> bool {
        self.is_exhausted()
            && !matches!(
                self.raised(),
                Self::MatrixUncovered { .. }
                    | Self::MatrixGuarded { .. }
                    | Self::UndischargedBound { .. }
            )
    }

    /// Whether this error says already that its report ran out ([`Error::ran_out`]), under whatever was stamped over it.
    fn says_it_ran_out(&self) -> bool {
        matches!(self, Self::ReportRanOut { .. })
            || self.context().is_some_and(Self::says_it_ran_out)
    }

    /// This error with no word of the arms it names so far that a guard or a scrutinee rules out: what refuses a pattern's shape as it leaves the match it stands in, whose own arms those are. One its indices rule out is kept, since a clash solves nothing and the pattern's column may be typed otherwise for it.
    pub fn outside_ruled_out_arms(self) -> Self {
        let Self::InArms { mut arms, error } = self else {
            return self;
        };
        arms.retain(|arm| {
            !matches!(
                arm,
                EnclosingArm::Dead(_, DeadArm::Guard { .. } | DeadArm::Written { .. })
            )
        });

        match arms.is_empty() {
            true => *error,
            false => Self::InArms { arms, error },
        }
    }

    /// The case this error says no arm matches, where it says so of one.
    pub fn uncovered(&self) -> Option<&str> {
        match self.raised() {
            Self::MatrixUncovered { value, .. } => Some(value),
            _ => None,
        }
    }

    /// This refusal of a case no arm matches, naming `cases` beside it, later ones of its dispatch that no arm matches either, and saying that no arm names `unnamed` after them. Another refusal, as it stands.
    pub fn beside(mut self, cases: Vec<String>, unnamed: usize) -> Self {
        if let Some((beside, more)) = self.cases_beside_mut() {
            *beside = cases;
            *more = unnamed;
        }

        self
    }

    /// The cases a refusal of one names beside it and how many more it counts, under what else was stamped over it.
    fn cases_beside_mut(&mut self) -> Option<(&mut Vec<String>, &mut usize)> {
        match self {
            Self::MatrixUncovered { beside, more, .. } => Some((beside, more)),
            Self::Located { error, .. }
            | Self::InScope { error, .. }
            | Self::ReportRanOut { error }
            | Self::InArms { error, .. } => error.cases_beside_mut(),
            _ => None,
        }
    }

    /// Whether this error says already of an arm around it that it is never taken.
    fn names_dead_arm(&self) -> bool {
        let named = match self {
            Self::InArms { arms, .. } => {
                arms.iter().any(|arm| matches!(arm, EnclosingArm::Dead(..)))
            }
            _ => false,
        };

        named || self.context().is_some_and(Self::names_dead_arm)
    }

    /// The arms this error names already, under what else was stamped over them.
    fn arms_mut(&mut self) -> Option<&mut Vec<EnclosingArm>> {
        match self {
            Self::InArms { arms, .. } => Some(arms),
            Self::Located { error, .. }
            | Self::InScope { error, .. }
            | Self::ReportRanOut { error } => error.arms_mut(),
            _ => None,
        }
    }

    /// Say that this refusal was raised against the type of the slot `site` names, where it names one. A batch is left as it is, each member carrying its own place.
    pub fn checked_as(self, site: Option<&ArgumentSite>) -> Self {
        match (site, self) {
            (None, error) | (_, error @ (Self::Batch(_) | Self::Goals(_))) => error,
            (Some(site), error) => Self::CheckedAs {
                site: Box::new(site.clone()),
                error: Box::new(error),
            },
        }
    }

    /// Whether this refusal was raised against the type of a slot ([`Error::checked_as`]), whichever: a name nothing binds is refused against none.
    pub fn refuses_a_slot(&self) -> bool {
        matches!(self, Self::CheckedAs { .. }) || self.context().is_some_and(Self::refuses_a_slot)
    }

    /// Say that the alternative `written` of an arm of several raised this error, typed under its own cases. A batch is left as it is, each member carrying its own place.
    pub fn in_alternative(self, written: String) -> Self {
        match self {
            Self::Batch(_) | Self::Goals(_) => self,
            error => error.under_arm(EnclosingArm::Alternative(written)),
        }
    }

    /// Say that this error, reported once the arms around it have closed, was raised for the alternative written at `at`.
    pub fn for_alternative_at(self, at: Extent) -> Self {
        self.under_arm(EnclosingArm::AlternativeAt(at))
    }

    pub fn at(self, extent: Extent) -> Self {
        match self {
            Self::Located { .. } | Self::Batch(_) => self,
            error => Self::Located {
                extent,
                error: Box::new(error),
            },
        }
    }

    pub fn at_opt(self, extent: Option<Extent>) -> Self {
        match extent {
            Some(extent) => self.at(extent),
            None => self,
        }
    }

    /// Record where this error arose, as its reader stands there. Innermost wins, as for [`Error::at`], and the record goes under a location rather than over it, so the two wrappers stamped together as an error unwinds each stay single. A scope that says nothing records nothing.
    pub fn in_scope(self, scope: ReaderScope) -> Self {
        if scope.is_empty() {
            return self;
        }
        match self {
            Self::InScope { .. } | Self::Batch(_) => self,
            Self::Located { extent, error } => Self::Located {
                extent,
                error: Box::new(error.in_scope(scope)),
            },
            error => Self::InScope {
                scope,
                error: Box::new(error),
            },
        }
    }

    /// The innermost scope recorded on this error, looking through every wrapper — where its reader stands.
    fn reader_scope(&self) -> Option<&ReaderScope> {
        match self {
            Self::InScope { scope, error } => error.reader_scope().or(Some(scope)),
            error => error.context()?.reader_scope(),
        }
    }

    /// Where this error's reader stands: the declaration it arose in, and the witness binders and locals in scope there, the reader position its report is spelled for.
    fn reader(&self) -> ReaderPosition {
        let scope = self.reader_scope();

        ReaderPosition {
            owner: self.declared_in().copied(),
            witnesses: scope
                .map(|scope| Rc::clone(&scope.witnesses))
                .unwrap_or_default(),
            locals: scope
                .map(|scope| Rc::clone(&scope.locals))
                .unwrap_or_default(),
        }
    }

    /// Let go of the frames every scope recorded on this error holds, and of those every refusal in it was told its conditions on.
    fn let_go_of_frames(&mut self) {
        if let Self::InScope { scope, .. } = self {
            scope.frames = None;
        }
        self.each_part_mut(&mut |part| match part {
            Part::Context(error) | Part::Candidate(error) | Part::Member(error) => {
                error.let_go_of_frames();
            }
            Part::Refusal(refusal) => refusal.let_go_of_told(),
            _ => {}
        });
    }

    /// What the search of the refusal this error states was told of the facts in scope ([`Refusal::told`]), where it states one.
    fn told(&self) -> Option<Rc<ToldConditions>> {
        let mut told = None;
        self.each_part(&mut |part| {
            if let Part::Refusal(refusal) = part {
                told = refusal.told();
            }
        });

        told
    }

    /// Whether a mismatch of this refusal is still to be asked of the functions of the reader's own unit ([`Given::Unasked`]).
    pub(crate) fn asks_own(&self) -> bool {
        let mut asks = matches!(
            self,
            Self::TypeMismatch {
                given: Some(Given::Unasked(_)),
                ..
            }
        );
        self.each_part(&mut |part| {
            if let Part::Context(error) | Part::Candidate(error) | Part::Member(error) = part {
                asks |= error.asks_own();
            }
        });

        asks
    }

    /// Ask each mismatch of this refusal that waited for the unit's own functions ([`Given::Unasked`]), every declaration having finished: where its reader stands, in the state its declaration was attempted in, and with what is found written as the terms of a settled error are ([`Error::settled`]). One that was not asked to its end says so, as a settled error does ([`Error::ran_out`]).
    pub(crate) fn ask_own(&mut self, context: &mut Context) {
        let owner = self.declared_in().copied();
        let ran_out = context.standing_at(owner, |context| {
            context.aside_whole(|context| {
                self.ask_own_there(context);

                context.is_spent()
            })
        });
        if ran_out {
            let asked = mem::replace(self, Self::Unfinished);
            *self = asked.ran_out();
        }
    }

    fn ask_own_there(&mut self, context: &mut Context) {
        if let Self::TypeMismatch { given, .. } = self
            && let Some(Given::Unasked(question)) = given
        {
            let mut made = made_by_own(context, question);
            for term in made.iter_mut().flat_map(Given::terms_mut) {
                term.write(|held| written(context, held));
            }
            *given = made;
        }
        self.each_part_mut(&mut |part| match part {
            Part::Context(error) | Part::Candidate(error) => error.ask_own_there(context),
            Part::Member(error) => error.ask_own(context),
            _ => {}
        });
    }

    /// Say of the spent budget this error is that `value`, which a match around it is on, was being computed as it ran out.
    fn spent_on(&mut self, value: &Term) {
        match self {
            Self::ReduceExhausted { matched, .. } | Self::ConvertExhausted { matched, .. } => {
                *matched = Some(Box::new(Reported::from(value.clone())));
            }
            _ => self.each_part_mut(&mut |part| {
                if let Part::Context(error) = part {
                    error.spent_on(value);
                }
            }),
        }
    }

    /// This error as it is reported: its reports built ([`Error::shown`]), then every term it shows written as a program writes it where its reader stands ([`written`](fn@crate::written)), standing on the frames it arose in, and those frames let go. What a refusal is made into where it is final, before the context it arose in is undone; written after it is built, since what a pending report shows is only a term once it is. A batch is settled member by member, each where its own reader stands.
    pub(crate) fn settled(self, context: &mut Context) -> Self {
        if let Self::Batch(errors) = self {
            return Self::Batch(
                errors
                    .into_iter()
                    .map(|error| error.settled(context))
                    .collect(),
            );
        }

        let mut error = self;
        if error.is_only_spent()
            && let Some(value) = context.spent_on()
        {
            error.spent_on(&value);
        }
        let error = error.shown(context);
        let frames = error
            .reader_scope()
            .and_then(|scope| scope.frames.clone())
            .unwrap_or_default();
        // Asked where the refusal stands and is reported, once: an arm asks it of no error on the way out, most of which nobody reads.
        // A case no arm matches asked it of these facts as it was refused, so it is not asked again on another allowance, which might answer otherwise.
        let told = error.names_dead_arm()
            || matches!(
                error.raised(),
                Self::MatrixUncovered { .. } | Self::MatrixGuarded { .. }
            );
        let dead = match told {
            true => Ok(Refuted::NotShown),
            // On what a guard is asked the same on, and as much for the last step of the procedure, which alone reads what a matched value says of its indices and has a part of what the question has: a search reads each guard again on ten times more, as far as the budget it is asked on.
            false => context.reporting(|context| {
                context.aside(HYPOTHESES_PART * DEAD_ARM_ALLOWANCE, |context| {
                    refuted_arm(context, &frames)
                })
            }),
        };
        let mut error = match dead {
            Ok(Refuted::Shown(told)) => error.in_dead_arm(told, &DeadArm::Facts),
            Ok(Refuted::NotShown) => error,
            // A search cut short, or a budget spent, which is the one error handed up. An error that is a budget's has said already that it may leave something out.
            Ok(Refuted::CutShort) | Err(_) if error.is_exhausted() => error,
            Ok(Refuted::CutShort) | Err(_) => error.ran_out(),
        };
        let ran_out = context.reporting(|context| {
            context.standing_on(&frames, |context| {
                error.show_refusals(context);
                error.write_terms(context);
            });

            context.is_spent()
        });
        error.let_go_of_frames();

        match ran_out {
            true => error.ran_out(),
            false => error,
        }
    }

    /// What the procedure that proves a bound left in this error, shown as every other term of a report is ([`goal_shown`]): a refusal is made while its bound is tried, in an attempt that may be dropped, and a reduct is what reduction answered, so neither was shown where it was made. The bound itself is shown as it was asked ([`asked_shown`]). What the refusal's report asks past them is asked here as well ([`Refusal::show`]).
    ///
    /// Each undischarged bound's reduct is first taken again from its bound, solved by now, and evaluated ([`evaluated_for_reader`]), so its report reads the arguments of the proposition the bound came to as the values they are: the reduct noted when the bound was tried is weak-head, and may predate a solution its arguments wait on. It is taken by name ([`reduce_by_name`]), so a call the bound was handed is still one its reader wrote. Its parts are evaluated and not the call it is the reduct of, which would stand for it where a part is not the reader's to write. One past the budget, or that comes to no proposition, is left as noted, and so is a decision that fails, noted by its name: evaluated, `False` would read as the equation it stands for.
    fn show_refusals(&mut self, context: &mut Context) {
        let told = self.told();
        context.with_told(told, |context| self.show_refusals_beside(context));
    }

    /// [`Error::show_refusals`], what the refusal this error states was told being at hand.
    fn show_refusals_beside(&mut self, context: &mut Context) {
        if let Self::UndischargedBound {
            bound,
            reduct: Some(reduct),
            ..
        } = self
        {
            let Reduct { shown, whole } = &mut **reduct;
            if matches!(&**shown.held(), Subterm::InductType(_))
                && let Ok(proposition) = reduce_by_name(context, bound.held().clone())
                && matches!(&*proposition, Subterm::InductType(_))
                && let Ok((evaluated, value)) = evaluated_for_reader(context, proposition)
            {
                shown.rewrite(|_| evaluated);
                *whole = value.map(Reported::from);
            }
            shown.rewrite(|held| goal_shown(context, held));
        }
        // What the judgment stopped at is looked for in what the bound asks, and in the indices of a case left out, before either is respelled for its reader.
        match self {
            Self::UndischargedBound {
                bound,
                refusal: Some(refusal),
                ..
            } => {
                refusal.look_in(context, bound.held());
            }
            Self::MatrixUncovered {
                indices, refusal, ..
            } => {
                let written = indices.iter().collect::<Vec<_>>();
                refusal.look(context, &written, |look| {
                    indices.iter().find_map(|index| look.beneath(index))
                });
            }
            _ => {}
        }
        if let Self::UndischargedBound { bound, .. } = self {
            bound.rewrite(|held| asked_shown(context, held));
        }
        // An index is held by value, so it may read a field off the literal that a record an arm opened is, or a `let` names.
        if let Self::InArms { arms, .. } = self {
            for arm in arms {
                if let EnclosingArm::Dead(_, DeadArm::Indices { case, scrutinee }) = arm {
                    for type_ in [case, scrutinee] {
                        type_.rewrite(|held| asked_shown(context, held));
                    }
                }
            }
        }
        self.each_part_mut(&mut |part| match part {
            Part::Refusal(refusal) => refusal.show(context),
            Part::Context(error) | Part::Candidate(error) | Part::Member(error) => {
                error.show_refusals(context);
            }
            Part::Term(_)
            | Part::Stated(_)
            | Part::Callee(_)
            | Part::Site(_)
            | Part::Watched(_)
            | Part::Role(_)
            | Part::Local(_) => {}
        });
    }

    /// Every term this error shows written as a program writes it where its reader stands ([`written`](fn@crate::written)), the context standing where the error arose: a rejected candidate, and the check's refusal of it, are written where its metavariable was born, at the argument left out there, which is where its reader would write it.
    fn write_terms(&mut self, context: &mut Context) {
        match self {
            // A goal's report is written where the goal was born, by what makes it ([`crate::report_goals`]).
            Self::Goals(_) => {}
            Self::RejectedCandidate {
                candidate, error, ..
            } => {
                let born = error.reader_scope().and_then(|scope| scope.frames.clone());
                let mut write = |context: &mut Context| {
                    candidate.write(|held| written(context, held));
                    error.write_terms(context);
                };
                match born {
                    Some(born) => context.standing_on(&born, write),
                    None => write(context),
                }
            }
            error => {
                // At hand for every term, since the bound is written before its refusal and holds proofs too.
                let told = error.told();
                context.with_told(told, |context| {
                    error.each_part_mut(&mut |part| match part {
                        Part::Term(term) | Part::Stated(term) => {
                            term.write(|held| written(context, held));
                        }
                        Part::Refusal(refusal) => {
                            for term in refusal.terms_mut() {
                                term.write(|held| written(context, held));
                            }
                        }
                        Part::Context(error) | Part::Candidate(error) | Part::Member(error) => {
                            error.write_terms(context);
                        }
                        Part::Callee(_)
                        | Part::Site(_)
                        | Part::Watched(_)
                        | Part::Role(_)
                        | Part::Local(_) => {}
                    });
                });
            }
        }
    }

    /// The collision-aware rename map axis (a) needs: one map over every name this error's terms mention and every local it names beside them, so `inferred`, `expected` and the callee a term is an argument of agree on what each name means. Globals are reserved under the spelling `spelling` displays them by, which stands where this error's reader does.
    fn rename_map(&self, spelling: &Spelling) -> Rc<Rename> {
        let mut terms = Vec::new();
        self.collect_terms(&mut terms);

        let mut names = DisplayNames::default();
        for term in terms {
            names.add(term.written());
        }
        // A variable is written as it stands.
        self.visit_variables(&mut |variable| names.add(&embed(variable)));

        Rc::new(build_rename(&names, spelling))
    }

    /// Render this error for its reader: [`Error::reports`], rendered.
    pub fn format<T: Build + 'static>(&self, reading: &Reading<'_, T>) -> String {
        Report::render_all(&self.reports(reading))
    }

    /// This error as data, and the primitive [`Error::format`] renders: every error is one report at its innermost extent, except a goal batch, which is one report *per goal* at that goal's own occurrence — a goal's identity is its source location, and a consumer placing each where it was written needs them apart. Rendering the list is exactly the text the compile path prints, so the located form and the printed form cannot drift.
    ///
    /// Every elaboration error reaching a reader comes through here, so every axis of its spelling is set in one place: a global is named source-style, shortened against the unit's symbols together with those of its scope (axis (b)), the qualified-name universe an error's globals are spelled relative to, and axis (c) belongs to the whole render rather than any one variant, since every error that prints a term prints it from the raw elaborated spelling.
    pub fn reports<T: Build + 'static>(&self, reading: &Reading<'_, T>) -> Vec<Report> {
        let hiding = reading
            .minted
            .map(|minted| {
                minted
                    .each()
                    .flat_map(|(_, mints)| &mints.hides)
                    .chain(&minted.entry.hides)
                    .collect::<Vec<_>>()
            })
            .unwrap_or_default();

        self.located(&Rc::new(reading.spelling()), reading.anchors, &hiding)
    }

    /// One report per rendered error, at the innermost extent attached to it, and at the name of the declaration it arose in where it has none — or one per goal for a goal batch, each at its own occurrence, under whatever declaration prefix the wrappers add — and for a batch of refusals, every member's reports in order.
    ///
    /// [`Error::at`] is first-wins *per wrapper*, so the innermost extent is the first one stamped — but `in_declaration` may wrap a located error, after which a further `at` sees a non-`Located` head and stamps again, leaving the coarser extent outermost. Locating therefore searches for the innermost rather than reading the outermost, and the message body is assembled separately so a nested `Located` cannot swallow it: `Display` for the wrappers deliberately prints no snippet, and a body rendered through `to_string` would drop the inner extent silently.
    fn located(
        &self,
        spelling: &Rc<Spelling>,
        anchors: &[&Anchors],
        hiding: &[&Hiding],
    ) -> Vec<Report> {
        // Each member under its own rename map, as each entry of a goal batch is: a binder is suffixed only against a collision the reader can see in the one report that shows it, not against a binder of the same name in another member's terms.
        if let Self::Batch(errors) = self {
            return errors
                .iter()
                .flat_map(|error| error.located(spelling, anchors, hiding))
                .collect();
        }

        // Each report is spelled for the reader standing where it arose: a goal where it was written, anything else in its innermost declaration and scope. Its terms were written for that reader by the walk, which holds a place for each proof elaboration proves again there: any other proof an intrinsic holds is stated.
        let for_reader = |position: ReaderPosition, members: &[(Free, Global)]| {
            Rc::new(
                spelling
                    .as_ref()
                    .clone()
                    .for_reader(position)
                    .naming_members(members)
                    .with_stated_proofs(),
            )
        };

        // A report lands on what it is about: the position stamped on it, and where it has none, or one whose text is gone, the name of the declaration it arose in.
        let placed = |extent: Option<&Extent>, owner: Option<Global>| {
            extent
                .and_then(|extent| Anchors::resolved(anchors, extent))
                .or_else(|| Anchors::label(anchors, &owner?))
        };

        if let Self::Goals(goals) = self.raised() {
            return goals
                .iter()
                .map(|goal| {
                    let spelling = for_reader(goal.reader(), &goal.members);
                    // Said before it is asked how its terms printed, which is known once every one has.
                    let said = goal_said(goal, &spelling);
                    let stopped = goal.answer.as_ref().and_then(Answer::stopped);

                    Report {
                        notes: stopped
                            .into_iter()
                            .flat_map(|stopped| loop_notes(stopped, anchors))
                            .collect(),
                        ..Report::of(
                            placed(goal.extent.as_ref(), goal.owner),
                            held(said, &spelling),
                        )
                    }
                })
                .collect();
        }

        let members = self
            .reader_scope()
            .map_or(&[][..], |scope| &scope.members[..]);
        let spelling = for_reader(self.reader(), members);
        let spelling = &Rc::new(
            spelling
                .as_ref()
                .clone()
                .with_pretty_names(self.rename_map(&spelling)),
        );
        // Said before the report is made: what a term printed as is known once every term has been.
        let said = Displayed(self, Rc::clone(spelling), anchors).said();
        let mut notes = self.notes(spelling, anchors);
        notes.extend(self.hiding_note(hiding, spelling, anchors));
        vec![Report {
            notes,
            ..Report::of(
                placed(
                    self.innermost_extent().as_ref(),
                    self.declared_in().copied(),
                ),
                held(said, spelling),
            )
        }]
    }

    /// Where a mismatch stands at a use of a written binder that hides what the module's scope binds under its name, the binder, as a further place: what the name is there, and what it hides, which is why the type at the use is not the module's.
    fn hiding_note(
        &self,
        hiding: &[&Hiding],
        spelling: &Rc<Spelling>,
        anchors: &[&Anchors],
    ) -> Option<Note> {
        if !matches!(self.raised(), Self::TypeMismatch { .. }) {
            return None;
        }
        let at = self.innermost_extent()?;
        let hidden = hiding.iter().find(|hidden| hidden.at == at)?;
        let span = Anchors::resolved(anchors, &hidden.bound)?;
        let name = span.source.text()[span.start..span.end].to_string();

        Some(Note {
            span,
            message: format!(
                "`{name}` is bound here, hiding `{}`",
                spelling.symbol(&hidden.hides)
            ),
        })
    }

    /// The further places this error is about, each with the line that says what stands there: a cycle's other members, the witness a duplicate collides with, the term or the goal a refusal of one term names beside it. A place that does not resolve is left out, the message standing without it.
    fn notes(&self, spelling: &Rc<Spelling>, anchors: &[&Anchors]) -> Vec<Note> {
        let note = |span: Option<Span>, message: String| span.map(|span| Note { span, message });
        let written =
            |extent: &Option<Extent>| extent.and_then(|extent| Anchors::resolved(anchors, &extent));

        // Why nothing unfolds what the judgment stopped at is told of whatever error it is told in, a layer of it or the refusal of a bound, ahead of the places that error is about.
        let calls = iter::successors(Some(self), |error| error.context())
            .filter_map(|error| match error {
                Self::Stopped { stopped, .. } => Some(&**stopped),
                Self::UndischargedBound {
                    refusal: Some(refusal),
                    ..
                }
                | Self::MatrixUncovered { refusal, .. } => refusal.stopped(),
                _ => None,
            })
            .flat_map(|stopped| loop_notes(stopped, anchors))
            .collect::<Vec<_>>();
        // For which alternative of an arm of several a refusal stands, where it is told by the place alone.
        let alternatives = iter::successors(Some(self), |error| error.context())
            .filter_map(|error| match error {
                Self::InArms { arms, .. } => Some(arms),
                _ => None,
            })
            .flatten()
            .filter_map(|arm| match arm {
                EnclosingArm::AlternativeAt(at) => note(
                    written(&Some(*at)),
                    "it fails for the alternative written here".to_owned(),
                ),
                _ => None,
            })
            .collect::<Vec<_>>();
        let about = match self.raised() {
            // Every member but the first, which is where the report itself stands.
            Self::DeclarationCycle { members, .. } => members
                .iter()
                .skip(1)
                .filter_map(|member| {
                    note(
                        Anchors::label(anchors, member.name()),
                        format!("{} is declared here", member.spelled(spelling)),
                    )
                })
                .collect(),
            // Where the binder a candidate would carry out of its scope is written.
            Self::BinderOutOfScope { binder, bound, .. } => note(
                written(&bound.as_deref().copied()),
                format!("`{}` is bound here", binder.spelled(spelling)),
            )
            .into_iter()
            .collect(),
            // Of several, the words name each and the place is the first one's, as erasure tells them.
            Self::EvaluationCycle { members, .. } => match members.as_slice() {
                [name] => note(
                    Anchors::label(anchors, name),
                    format!("`{}` is declared here", spelling.symbol(name)),
                )
                .into_iter()
                .collect(),
                _ => Vec::new(),
            },
            Self::IndexedByItsGroup { member, .. } => note(
                Anchors::label(anchors, member),
                format!("`{}` is declared here", spelling.symbol(member)),
            )
            .into_iter()
            .collect(),
            Self::TypeNeedsItsRecursion { member, witness } => note(
                Anchors::label(anchors, member),
                match witness {
                    Some(_) => "the witness is declared here".to_owned(),
                    None => format!("`{}` is declared here", spelling.symbol(member)),
                },
            )
            .into_iter()
            .collect(),
            // The report stands at the declaration, which it is about as a whole, and the calls that keep it from being shown to end are where it is mended.
            Self::NoValue { undescended, .. } => undescended
                .iter()
                .flat_map(|undescended| undescended_notes(undescended))
                .filter_map(|(at, message)| note(written(&at), message))
                .collect(),
            Self::DuplicateWitness { standing, .. } => note(
                Anchors::label(anchors, standing),
                "the other witness is declared here".to_string(),
            )
            .into_iter()
            .collect(),
            Self::SortDecided { prop, by } => {
                let sort = match prop {
                    true => "Prop",
                    false => "Type",
                };

                note(written(by), format!("this term decides it as `{sort}`"))
                    .into_iter()
                    .collect()
            }
            Self::SortDecidedTwice { prop, other } => {
                let there = match prop {
                    true => "Type",
                    false => "Prop",
                };

                note(written(other), format!("this term decides it as `{there}`"))
                    .into_iter()
                    .collect()
            }
            Self::PostponedConversion { watching, .. } | Self::PostponedCheck { watching, .. } => {
                watching
                    .iter()
                    .filter_map(|watched| match watched {
                        Watched::Goal(extent) => note(
                            written(extent),
                            "this goal `?` was never solved".to_string(),
                        ),
                        Watched::Implicit { .. }
                        | Watched::Witness { .. }
                        | Watched::Described(_) => None,
                    })
                    .collect()
            }
            // Each use whose scheme's bound is on the cycle, past the place the report itself stands at, and each slot that asks a local definition for what it cannot be.
            Self::UniverseInconsistency { path, .. } => {
                let here = inconsistent_at(path);
                let mut noted = Vec::new();
                let uses = path
                    .iter()
                    .filter_map(|origin| {
                        let UniverseConstraintOrigin::Restated {
                            declaration: instantiated,
                            extent: Some(extent),
                        } = origin
                        else {
                            return None;
                        };
                        let extent = Some(*extent).filter(|extent| Some(*extent) != here)?;
                        if noted.contains(&extent) {
                            return None;
                        }
                        noted.push(extent);

                        note(
                            Anchors::resolved(anchors, &extent),
                            format!("`{}` is used here", spelling.symbol(instantiated)),
                        )
                    })
                    .collect::<Vec<_>>();
                let asked = asked_apart(path).into_iter().filter_map(|(extent, site)| {
                    note(
                        Anchors::resolved(anchors, &extent),
                        format!("asked for here, {}", site_said(site, spelling)),
                    )
                });

                uses.into_iter().chain(asked).collect()
            }
            _ => Vec::new(),
        };

        [alternatives, calls, about].concat()
    }

    /// Whether this is an oracle's answer that its question still waits, under whatever located or scoped it.
    pub fn is_undecided(&self) -> bool {
        match self {
            Self::Undecided => true,
            error => error.context().is_some_and(Error::is_undecided),
        }
    }

    /// The innermost extent stamped on this error, looking through both wrappers.
    ///
    /// A universe inconsistency carries its own, from the path its cycle was read off: nothing stamps one on the way out, because the solve that finds the cycle runs after the terms that forced it have been checked and left behind.
    pub(crate) fn innermost_extent(&self) -> Option<Extent> {
        match self {
            Self::Located { extent, error } => error.innermost_extent().or(Some(*extent)),
            Self::UniverseInconsistency { path, .. } => inconsistent_at(path),
            error => error.context()?.innermost_extent(),
        }
    }

    /// Every term this error's message prints, in order and through every error it holds, gathered so [`format`] can pretty-print their names consistently.
    fn collect_terms<'a>(&'a self, out: &mut Vec<&'a Reported>) {
        self.each_part(&mut |part| match part {
            Part::Term(term) | Part::Stated(term) => out.push(term),
            Part::Refusal(refusal) => out.extend(refusal.terms()),
            Part::Context(error) | Part::Candidate(error) | Part::Member(error) => {
                error.collect_terms(out);
            }
            Part::Callee(_) | Part::Site(_) | Part::Watched(_) | Part::Role(_) | Part::Local(_) => {
            }
        });
    }

    /// Hand `visit` every variable this error's message prints that it holds as elaboration does, through every wrapper: the local a callee is, the one a member being declared is, and the one a wanted premise is at, which a role of Core's states.
    fn visit_variables(&self, visit: &mut dyn FnMut(&Term)) {
        self.each_part(&mut |part| match part {
            Part::Callee(callee) => visit_callee(callee, visit),
            Part::Site(callee) => visit_callee_id(callee, visit),
            Part::Watched(watched) => visit_watched(watched, visit),
            Part::Role(role) => role.terms().for_each(&mut *visit),
            Part::Local(local) => visit(&Term::free_var(local)),
            Part::Context(error) | Part::Candidate(error) | Part::Member(error) => {
                error.visit_variables(visit);
            }
            Part::Term(_) | Part::Stated(_) | Part::Refusal(_) => {}
        });
    }
}

/// Where a universe conflict is told: at a level a definition local to another writes, where its path holds one, since that definition is what its reader is told to move; at the first place the path knows otherwise.
fn inconsistent_at(path: &[UniverseConstraintOrigin]) -> Option<Extent> {
    path.iter()
        .filter(|origin| through_a_local_definition(slice::from_ref(*origin)))
        .chain(path)
        .find_map(UniverseConstraintOrigin::extent)
}

/// The slots a universe conflict told at a local definition is asked for at, each with the place of what fills it: the report stands at the definition, so a slot is a place of its own beside it. None where it is told at no local definition, a slot then being a line of the report.
fn asked_apart(path: &[UniverseConstraintOrigin]) -> Vec<(Extent, &ArgumentSite)> {
    if !through_a_local_definition(path) {
        return Vec::new();
    }

    let here = inconsistent_at(path);
    let mut asked = Vec::<(Extent, &ArgumentSite)>::new();
    for origin in path {
        if let UniverseConstraintOrigin::Held {
            extent: Some(extent),
            site: Some(site),
            ..
        } = origin
            && Some(*extent) != here
            && asked.iter().all(|(other, _)| other != extent)
        {
            asked.push((*extent, site));
        }
    }

    asked
}

/// The local `callee` is, where it is one, handed to `visit`: [`Error::visit_variables`].
fn visit_callee(callee: &Callee, visit: &mut dyn FnMut(&Term)) {
    if let Callee::Function(Mention::Local(local)) = callee {
        visit(&Term::free_var(local));
    }
}

/// [`visit_callee`], of a callee a report holds as Core names it.
fn visit_callee_id(callee: &CalleeId, visit: &mut dyn FnMut(&Term)) {
    if let CalleeId::Function(Mention::Local(local)) = callee {
        visit(&Term::free_var(local));
    }
}

/// The variables a report names a watched metavariable by, handed to `visit`: its callee's, and its role's.
fn visit_watched(watched: &Watched, visit: &mut dyn FnMut(&Term)) {
    match watched {
        Watched::Implicit { slot, .. } => visit_callee(&slot.callee, visit),
        Watched::Witness { callee, role } => {
            visit_callee(callee, visit);
            if let Some(role) = role {
                role.terms().for_each(visit);
            }
        }
        Watched::Described(_) | Watched::Goal(_) => {}
    }
}

/// What a binder written under the wrong mark was a binder of.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BinderSite {
    /// A lambda's parameter, met against its expected function type's.
    Parameter,
    /// A constructor pattern's argument, met against the constructor's payload.
    Payload { constructor: String },
}

impl Exhaustion for Error {
    /// A spent budget is no judgment of the term it was spent on, however many contexts a report has wrapped it in.
    fn refusal(&self) -> Option<&ReduceError> {
        match self {
            Self::ReduceExhausted { refusal, .. } | Self::ConvertExhausted { refusal, .. } => {
                Some(refusal)
            }
            Self::MatrixUncovered {
                uncomputed: Some(uncomputed),
                ..
            }
            | Self::MatrixGuarded {
                uncomputed: Some(uncomputed),
                ..
            } => Some(&uncomputed.refusal),
            Self::UndischargedBound {
                refusal: Some(refusal),
                ..
            } => Some(&refusal.uncomputed()?.refusal),
            error => error.context()?.refusal(),
        }
    }
}

/// A program's universe inconsistency, which is its refusal; every other error of the solver is a state it does not keep, which panics here, where each crosses into a refusal.
impl From<UniverseError> for Error {
    fn from(error: UniverseError) -> Self {
        match error {
            UniverseError::Inconsistency { path, .. } => Self::UniverseInconsistency {
                path,
                recursive: false,
            },
            other => panic!(
                "the universe solver left a state it does not keep: {}",
                other.faithful()
            ),
        }
    }
}

/// `said`, saying so as a fact where a term in it is one its reader's printer declined ([`Spelling::declined`]): it holds a form no program writes, or it is past what a report prints, and what stands there is the term as the compiler holds it. A reader who takes that print for source is told it is none.
fn held(mut said: Said, spelling: &Spelling) -> Said {
    if spelling.declined() {
        said.stating("a term above is shown in the compiler's form, not a program's");
    }

    said
}

/// The spelling every report of `declarations`' shares before a reader stands anywhere: everything a reader could see — `declarations` *and* whatever their environment put in scope. A unit carries only its own, so every table has to be told the prelude exists — the shortening to know `Vec` is an unambiguous suffix, the plicity marks to know `Eq`'s first parameter is implicit.
///
/// **Each unit in scope is read by the lexicon it keeps** ([`Lexicon`]), made once for the unit, and only `declarations`' own is made here. So a report costs what its own unit holds and what it prints, however much is in scope, and it reads no declaration of a unit in scope it does not print.
///
/// The reader's own unit stays a tier apart for the shortening: a declaration this reader wrote settles its own spelling before the environment competes for it, so a root `Holds` beside `/std/Bool/Holds` reports as the `Holds` that was written rather than as `/Holds`. The plicities have no such contest — a name resolves to one declaration and reads its marks off that one.
fn report_spelling<T: Build>(
    declarations: &Declarations<T>,
    lexicon: Option<&Lexicon>,
    scope: &[&Lexicon],
    syntax: &SyntaxRegistry,
) -> Spelling {
    let own = lexicon.cloned().unwrap_or_else(|| declarations.lexicon());

    Spelling::new(syntax)
        .with_lexicons(&own, scope)
        .with_erased_universes()
        .with_anonymous_metavars()
        .with_certified_literals(syntax)
}

/// What a report is read against: the unit its error arose in, and the tables that say how a name is written and where a declaration lies.
///
/// **One value, made where a refusal is reported**, so every report of a unit is read against the same tables whichever stage refused it: an erasure refusal names a declaration as an elaboration refusal does. The tables are the text stage's because only it sees re-exports — `/std/Bool` is a `pub use`, and Core holds the `/sys/Bool/Bool` it stands for — and they arrive here rather than on the error because the error records what was written and nothing about where.
pub struct Reading<'a, T: Shaped = Term> {
    /// The unit the error arose in, as lowered or as elaborated: its symbols are what a global is shortened against first.
    pub declarations: &'a Declarations<T>,
    /// The lexicon `declarations` keeps and where it holds each name, where its unit keeps them: what a report spells the unit's own names by and places its reader in, each read where it stands. `None` where no unit keeps them, and what a report reads of them is then made of `declarations`.
    pub kept: Option<(&'a Lexicon, &'a Places)>,
    /// The lexicon each unit in scope keeps.
    pub scope: &'a [&'a Lexicon],
    pub syntax: &'a SyntaxRegistry,
    /// How each of the unit's names can be written and where: the imports each definition's `use` lines brought into scope, and the absolute paths each global is reachable by with who may write them. With it a global displays as resolution would find it from where the report's reader stands, rather than as its shortest unambiguous suffix, which is not always a name in scope (`/sys/Nat/add` shortens to `add`, which nothing imported). By pointer, since every member of a batch is rendered against the one table. `None` where no lowering's tables stand behind the unit: a root of the prelude as its build refuses it, a module built by hand.
    pub spellings: Option<&'a Rc<Spellings>>,
    /// The module each of the unit's definitions is declared in, where a lowering stands behind the unit: where each name itself stands otherwise.
    pub islands: Option<&'a Islands>,
    /// What the unit's lowering minted, where a lowering stands behind the unit: each use of a written binder that hides a module's name, which a mismatch at one names beside its report (`Mints::hides`).
    pub minted: Option<&'a Minted>,
    /// Where the declarations an error's positions lie in were written, the unit's own first and then its scope's: an error holds extents of declarations ([`curios_core::Extent`]), and this is where one becomes a line of a file.
    pub anchors: &'a [&'a Anchors],
}

impl<T: Build + 'static> Reading<'_, T> {
    /// How a term of the unit is spelled for a reader, before one is placed ([`Spelling::for_reader`]): every axis a report sets, and a global named as resolution finds it where the unit's tables are at hand. A report takes it and places its own reader; so does anything else that prints a term of the unit for one.
    pub fn spelling(&self) -> Spelling {
        let spelling = report_spelling(
            self.declarations,
            self.kept.map(|(lexicon, _)| lexicon),
            self.scope,
            self.syntax,
        );
        let spelling = spelling.with_translation();
        let Some(spellings) = self.spellings else {
            return spelling;
        };

        // A report's reader stands in one of this unit's definitions, and resolution reads that definition's module.
        let islands = self.islands.cloned().unwrap_or_default();

        spelling.with_reader_names(Rc::new(ReaderNames::new(Rc::clone(spellings), islands)))
    }
}

impl Error {
    /// The faithful rendering under `syntax`: core's own names, every universe shown, every intrinsic under the root `syntax` mounts `/sys` at. Diagnostics go through [`Error::format`], which supplies a reader's [`Spelling`].
    pub fn faithful(&self, syntax: &SyntaxRegistry) -> impl fmt::Display + '_ {
        Displayed(self, Rc::new(Spelling::new(syntax)), &[])
    }

    /// What [`Error::faithful`] renders, as it is said: its tag, and each fact beneath it, for a report that states it as one fact of its own.
    pub fn faithfully_said(&self, syntax: &SyntaxRegistry) -> Said {
        Displayed(self, Rc::new(Spelling::new(syntax)), &[]).said()
    }
}

/// A note at each call that keeps the recursion `stopped` names from being shown to end, or at its declaration, where its calls compose to more paths than the check follows and none is named. None for a recursion no reason is told of, nor for a definition a goal is written in.
fn loop_notes(stopped: &Stopped, anchors: &[&Anchors]) -> Vec<Note> {
    let Held::Loop(Some(undescended)) = &stopped.held else {
        return Vec::new();
    };
    let declared = matches!(**undescended, Undescended::Outgrown)
        .then(|| {
            Some(Note {
                span: Anchors::label(anchors, &stopped.definition)?,
                message: "its recursion is here".to_string(),
            })
        })
        .flatten();

    undescended_notes(undescended)
        .into_iter()
        .filter_map(|(at, message)| {
            Some(Note {
                span: Anchors::resolved(anchors, &at?)?,
                message,
            })
        })
        .chain(declared)
        .collect()
}

/// What a literal pattern writes, which says the types it takes apart ([`Error::MatrixLiteralColumn`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WrittenLiteral {
    /// A numeral without a sign.
    Numeral,
    /// A numeral with its sign, which names an `Int`'s key.
    Signed,
    Successor,
    Character,
    String,
}
