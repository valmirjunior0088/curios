//! The seams a *shared* analysis runs on, so one implementation can be driven by either checker.
//!
//! # Why some analyses are shared and others are written twice
//!
//! [`Reducer`](curios_core::Reducer) already draws this line for intrinsic folding: the arithmetic is algebra over the representation and belongs to `curios-core`, while what an operand reduces to before a fold sees it is each side's to answer. The traits here extend that line to whole analyses, and the test for which side an analysis falls on is:
//!
//! > Do the two checkers see different inputs?
//!
//! Conversion and the typing judgment stay **duplicated**. The elaborator's versions see metavariables, refinements, expected types and parked goals; the certifier's see finished terms. Different inputs and different strategies are where a systematic mistake is both likely and expensive, and where two verdicts are genuinely two samples.
//!
//! Reduction is divided where the inputs are. Its loop is a function of the term and of what its checker answers of one, so it is stated once ([`weak_head`](crate::weak_head())); the door each checker enters it by holds what the two do not share, its tables, the closed machine's gate and, for the elaborator, the solutions that have landed.
//!
//! One part of conversion is shared all the same, because it is a reading of the representation rather than strategy: what two intrinsics are to each other — the constructors both have, a product's one step against a sum, and the congruence read off an operation's signature — which [`convert_intrinsics`](crate::convert_intrinsics) states once and each checker discharges by its own judgment. Two copies would buy a second transcription of one function, which a slip could make disagree without either copy holding a second opinion about arithmetic. What holds it is what holds any shared rule: `curios-core`'s grids over concrete values, and the rows of the law suite, held through both checkers, as integration evidence.
//!
//! Index inversion, strict positivity, and size-change totality are the other case: each is a total function of the terms it is handed, and what the checkers hand them differs only in what [`Driver`] answers. Two runs of a total function on one input is one sample, not two: duplicating them would buy a diff test, which property-testing the single implementation buys more cheaply, and would cost thousands of trusted lines written twice.
//!
//! # The concession this records
//!
//! [`Driver`] is environment queries only — nothing it answers is a judgment, so an analysis needing no more than `Driver` borrows no opinion from its driver. [`Judge`] adds four judgments: whether a type's sort sits below a universe, so an analysis requiring it takes its driver's word on the levels; whether a type is a proposition, so an analysis that holds two values apart takes its driver's word on which are proofs; the judgment's reduction, whose questions its driver's conversion answers; and the type a lookup reads for a side, so an analysis taking a literal apart against it takes its driver's word on what that side is. That is a real concession and the split exists to keep it visible in the type system rather than buried in a call graph: [`invert_indices`](crate::invert_indices) asks the first of a variable whose type is a sort before solving it and the second of one it finds inside the value it would have to be, reads each side of an index equation by the third, so the indices an arm is specialized by are read as the arm's typing reads them, and takes a record literal apart only against a side the fourth types at the literal's record, as conversion takes the literal's eta; and [`another_case`](crate::another_case) asks it of a scrutinee and a case. If its products are ever emitted as certificates the certifier type-checks instead, `Judge` losing its last implementor is the signal the concession is gone.
//!
//! # Errors belong to the driver
//!
//! Both traits report through an associated [`Driver::Error`] rather than through [`ReduceError`](curios_core::ReduceError). The certifier's failures are `curios_cert::Error`s and the elaborator's are spanned diagnostics that name the offending term, and a shared analysis should not have to know which. This is the rule `ReduceError` already states from the other direction — a reducer reports what the *term* did, and the driver that owns the user-facing diagnostic decides how to phrase it.

use {
    crate::{HeldHeads, Reducts},
    curios_core::{
        Applications, Argument, Bound, Carrier, Cases, Cost, Exhaustion, Free, Global, InductDecl,
        Member, Polarity, RecursionAt, StructDecl, Subterm, Telescope, Term, Universes, Variance,
    },
};

/// Whether it is both meaningful and *safe* to hand `term` to [`Driver::force`] — the guard a shared analysis takes before spending a reduction on a term it only wants to read.
///
/// Two halves, paired because every site that needs one needs both. The shape half asks whether the head could move at all; anything else is already weak-head normal, so forcing it spends budget to learn nothing. The scope half is a *safety* precondition rather than an optimization: a term whose [`reach`](Term::reach) is non-zero still sits under enclosing binders, and reduction assumes free occurrences — it would panic on a dangling index rather than refuse.
///
/// `Metavar` is excluded, which is the reading `whnf` itself takes — a metavariable is a stuck neutral, weak-head normal already. The certifier hands this seam meta-free terms; where the elaborator hands it one holding a metavariable, declining to force it leaves the term opaque, which is the refusing direction for every caller.
pub fn forceable(term: &Term) -> bool {
    matches!(
        &**term,
        Subterm::Var(_)
            | Subterm::Apply(_)
            | Subterm::Instance(_)
            | Subterm::Proj(_)
            | Subterm::Match(_)
            | Subterm::Let(_)
    ) && term.reach() == 0
}

/// What the weak-head form of a type can be, as a reading of its arms found it ([`arm_heads`]): each kind some arm is.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct ArmHeads {
    /// An arm is a function type.
    pub function: bool,
    /// An arm is a structure type or a tuple type.
    pub product: bool,
    /// An arm is a sort.
    pub sort: bool,
    /// More arms than one were read, so which of them the type is follows what it is computed from.
    pub several: bool,
}

/// How many nodes one reading of [`arm_heads`] visits before it answers nothing. A reading visits heads, bodies and arms, never an argument or a scrutinee, so the bound is on how many declarations and arms stand between a type as written and its formers.
const ARM_HEADS_NODES: usize = 64;

/// The formers the weak-head form of `type_` can be, read with nothing run: a declaration at the head is read through its body, an application through its head, a `let` through its tail and a match through every arm, its scrutinee never looked at, down to formers, a type `/sys` forms among them. `None` where an arm ends at anything else — a local, a metavariable, an operation that answers a type — or the reading runs past its bound, and the caller forces the type as it would have.
///
/// **It answers more than reduction does, never less.** The weak-head form of a type so read is one of the arms read, under a substitution, which leaves a former the kind it is, or a match standing on its scrutinee, which is no former at all. So a kind no arm is, is one no reduction of the type reaches: whatever the scrutinee is, whichever case an arm in force refined it to, and whether or not a budget affords running it. A kind some arm is may be one the type never reduces to, which only reduction says.
pub fn arm_heads<D: Driver>(driver: &D, type_: &Term) -> Option<ArmHeads> {
    let mut reading = ArmReading {
        driver,
        nodes: ARM_HEADS_NODES,
        met: false,
        heads: ArmHeads::default(),
    };
    let read = reading.read(type_, 0);

    read.then_some(reading.heads)
}

/// One reading of [`arm_heads`]: the nodes it may still visit and the kinds its arms have been so far.
struct ArmReading<'a, D: Driver> {
    driver: &'a D,
    nodes: usize,
    /// Whether an arm has been read to its former.
    met: bool,
    heads: ArmHeads,
}

impl<D: Driver> ArmReading<'_, D> {
    /// Whether every arm of `term`, applied to `applied` arguments, ends at a former, each joined to the kinds read so far. The depth is bounded by the nodes a reading visits, so it recurses plainly.
    fn read(&mut self, term: &Term, applied: usize) -> bool {
        let Some(nodes) = self.nodes.checked_sub(1) else {
            return false;
        };
        self.nodes = nodes;
        let driver = self.driver;
        match &**term {
            Subterm::InductType(_) => self.ends(applied, |_| {}),
            Subterm::Intrinsic(intrinsic) => {
                intrinsic.is_type_former() && self.ends(applied, |_| {})
            }
            Subterm::Sort(_) => self.ends(applied, |heads| heads.sort = true),
            Subterm::FuncType(_) => self.ends(applied, |heads| heads.function = true),
            Subterm::StructType(_) | Subterm::TupleType(_) => {
                self.ends(applied, |heads| heads.product = true)
            }
            Subterm::Apply(apply) => self.read(&apply.head, applied + apply.arguments.len()),
            Subterm::Instance(instance) => driver
                .body(&instance.name)
                .is_some_and(|body| self.read(body, applied)),
            // A lambda short of its arguments is a function, no type: only one given every argument is read on.
            Subterm::Func(func) => {
                let taken = func.telescope.len();
                taken != 0
                    && taken <= applied
                    && self.read(func.telescope.terminal(), applied - taken)
            }
            Subterm::Let(let_) => self.read(let_.tail().body(), applied),
            Subterm::Match(match_) => self.arms(&match_.cases, applied),
            Subterm::Tuple(_)
            | Subterm::Variant(_)
            | Subterm::Struct(_)
            | Subterm::Proj(_)
            | Subterm::Var(_)
            | Subterm::Metavar(_) => false,
        }
    }

    /// An arm ends at a former, which `mark` files the kind of: whether `applied` arguments leave it one, a former being applied to none.
    fn ends(&mut self, applied: usize, mark: impl FnOnce(&mut ArmHeads)) -> bool {
        self.heads.several = self.met;
        self.met = true;
        mark(&mut self.heads);

        applied == 0
    }

    /// [`ArmReading::read`] of every arm of `cases`, the catch-all among them, each under its own binders unopened: a bound variable at an arm's head is no former, and one inside a former is not looked at.
    fn arms(&mut self, cases: &Cases, applied: usize) -> bool {
        match cases {
            Cases::Bool {
                false_case,
                true_case,
            } => self.read(false_case, applied) && self.read(true_case, applied),
            Cases::Switch { keys, default } => {
                keys.bodies().all(|arm| self.read(arm, applied)) && self.read(default, applied)
            }
            Cases::Induct { cases, default, .. } => {
                cases
                    .iter()
                    .all(|(_, arm)| self.read(arm.body().body(), applied))
                    && default.as_ref().is_none_or(|arm| self.read(arm, applied))
            }
            Cases::FreeMonoid { carrier } => match carrier {
                Carrier::Nat {
                    empty_case,
                    cons_case,
                } => self.read(empty_case, applied) && self.read(cons_case.body(), applied),
                Carrier::Bytes {
                    empty_case,
                    cons_case,
                }
                | Carrier::List {
                    empty_case,
                    cons_case,
                    ..
                } => self.read(empty_case, applied) && self.read(cons_case.body(), applied),
            },
        }
    }
}

/// What a shared analysis may ask of the checker running it, beyond the terms it was handed.
///
/// Deliberately small, and for the same reason `Certifier` is: every method here is a way for an answer to come from something other than the term in hand. A new one should have to argue for itself.
pub trait Driver {
    /// How this checker reports a failure. The certifier's is `curios_cert::Error`; the elaborator's is its spanned diagnostic. Either says whether it is the budget's refusal, which an analysis reading a term as a [`Probe`](curios_core::Probe) propagates while it reads any other failure as nothing to read.
    type Error: Exhaustion;

    /// Reduce to weak-head normal form, then force a recursive call at its head — a position that demands a value rather than a normal form.
    ///
    /// Each side supplies its own strategy: which definitions unfold, what a step costs, whether a refinement is in scope. Only the *result* is shared.
    ///
    /// **Plain reduction: it asks its checker's conversion nothing.** Where a judgment reduces, a missed case equation and a one-arm match of a proposition are put to the checker's own conversion; here they are not. Nothing this trait answers is a judgment, and that has to stay true of a reduct: totality reads terms through this method, and conversion's proof irrelevance is sound because a program is accepted only once totality has passed, an argument that holds only while totality's own reading rests on no verdict of conversion's.
    fn force(&mut self, term: &Term) -> Result<Term, Self::Error>;

    /// [`Driver::force`] for the size order, which reads a term as a graded call writes it: no equation an arm assumes answers, and a variable an arm's index inversion solved stands as written, since what an arm establishes of a size is the [`SizeContext`](crate::SizeContext)'s and nothing an inversion concluded is part of it ([`refined_by_arm`](crate::refined_by_arm)). A driver that grades only by a walk minting every binder it grades answers it as `force` does, since no equation in force names such a binder.
    ///
    /// Asked of a guard an arm took, which is run for the case it answers. What a call hands on is read by [`Driver::reduce_graded`].
    fn force_graded(&mut self, term: &Term) -> Result<Term, Self::Error>;

    /// `term`, an argument of a graded call or a part of one, reduced for its size: read as [`Driver::force_graded`] reads a term, but by a reduction that opens no recursion ([`reduce_folded`](crate::reduce_folded)). Opened, a call handed a written count would be worked out to its last step, on values the reading knows nothing of, and whether it fits the budget would turn on the count.
    ///
    /// `reducts` is what the walk that grades had reduced so before ([`SizeContext`](crate::SizeContext)): a state is read a field at a time and handed on by many arms, and is worked out once for all of them.
    fn reduce_graded(&mut self, term: &Term, reducts: &mut Reducts) -> Result<Term, Self::Error>;

    /// `type_`, what a name is written at, reduced to read what a value of it is measured by: as [`Driver::reduce_graded`] reduces an argument, but a binder of a lambda applied on the spot stands for itself in it, since such a lambda is typed as it is written, whatever it is applied to. A driver that puts no argument for such a binder answers both alike.
    fn reduce_written(&mut self, type_: &Term, reducts: &mut Reducts) -> Result<Term, Self::Error>;

    /// The member of a declared recursion that `name` is at `universes`, as this checker's reduction is told it ([`curios_core::Reducer::member`]).
    fn member(&self, name: &Global, universes: &Universes) -> Option<Member>;

    /// The type `name` was assumed at, or `None` for a name not in scope.
    fn assumption(&self, name: &Free) -> Option<&Term>;

    /// The locals the type `name` was assumed at names, which the occurs check reads beside the value's own ([`invert_indices`](crate::invert_indices)): none for a name not in scope, and none for what is still to be known of the type, which is judged again once it is.
    fn named_by_the_type(&self, name: &Free) -> Vec<Free> {
        self.assumption(name)
            .into_iter()
            .flat_map(|type_| type_.mentions().locals().copied().collect::<Vec<_>>())
            .collect()
    }

    /// A fresh binder identity, rendering as `hint`.
    ///
    /// `&mut self` for the *implementors'* sake — both mint from an interior counter and could take `&self`, but the elaborator's method is spelled `&mut` and a trait should not force a signature change to satisfy it.
    fn fresh(&mut self, hint: Option<&str>) -> Free;

    /// Whether the local `name` is in scope of the walk in progress. A local may carry a definition — the elaborator keeps a `let` as one, where the certifier hands an analysis its terms by value and answers none — which [`Driver::unfold`] answers.
    fn is_local(&self, name: &Free) -> bool;

    /// What the local `name` unfolds to through its *definition* — never through a refinement, which a definitions-only reading needs no invariant about.
    fn unfold(&self, name: &Free) -> Option<&Term>;

    /// What the declaration `name` was defined as, under its own universe parameters: what a definition is to an analysis of its scheme, which asks what the body names and reads no level of it. The two implementations are semantically identical.
    fn body(&self, name: &Global) -> Option<&Term>;

    /// The registry entry for an `induct` declaration, or `None` when the name is not one.
    fn induct_decl(&self, name: &Global) -> Option<&InductDecl>;

    /// The registry entry for a `struct` declaration, or `None` when the name is not one.
    fn struct_decl(&self, name: &Global) -> Option<&StructDecl>;

    /// How the family `name` uses its parameter at `index`, as this checker holds it: [`Polarity::Mixed`], never `Unused`, where it holds no vector for the name or the vector ends before `index`.
    ///
    /// Asked of the checker rather than read off the entry it hands back, because which vector a family answers with is the checker's own record. The elaborator's is the one its entry carries; the certifier's is the one its own walk filed, which no entry holds, so reading the entry would have it keep a second copy of every registry entry in scope to put its vector there.
    fn polarity(&self, name: &Global, index: usize) -> Polarity;

    /// Whether this checker judged the family `name` and holds the vector it filed for it. Strict positivity reads a family it reaches outside the set it analyses as a sink of the occurrence relation only where it was judged, since one not judged yet may reach the set again through what nothing has read ([`positivity_vectors`](crate::positivity_vectors)). A checker that refused the family's own judgment refuses the read: what an analysis computed over the refusing answer would be that refusal's doing, as it is past a reduction refused.
    fn judged(&self, name: &Global) -> Result<bool, Self::Error>;

    /// How the definition `name` applies its parameters, as the record this checker reads it by files it ([`Applications`]): `None` where nothing is filed. A read of what was concluded of `name`, as its totality is.
    ///
    /// Asked of the checker for the reason [`Driver::polarity`] is: the certifier's is the one its own walk filed of the definition, the elaborator's the one its publication filed.
    fn applications(&self, name: &Global) -> Option<Applications>;

    /// What the arms in force refine, each as a term naming the locals the refined term names and the value it stands for there: a scrutinee an arm matched on, a projection of one, and in the elaborator a variable. A reader meets a refined term's value in its place as it meets a definition's, so a term reaches every local such a value names wherever it names one of the refined term's ([`invert_indices`](crate::invert_indices)'s occurs check). Empty where no arm is entered.
    fn refined(&self) -> Vec<(Term, Term)>;

    /// The least universe parameter nothing in this checker's scope names. The certifier's is the count of parameters the declaration it judges binds, which bounds every level its scope states; the elaborator's, whose declaration's levels are still open, is one above every parameter the equations in force name. Two instances of a group are generalized at parameters from here up ([`held_pairs`](crate::held_pairs)), so nothing in force speaks of a generalized position.
    fn universe_floor(&self) -> usize;

    /// Whether `term` is the scope's, as this checker's reduction tells it ([`WeakHeadHost::of_the_scope`](crate::WeakHeadHost::of_the_scope)): what is found of one stands no longer than the equations in force.
    fn of_the_scope(&self, term: &Term) -> bool;

    /// What a climb of `recursion` found earlier in the judgment in progress, where this checker keeps it ([`crate::held_pairs`]): `None` where it keeps nothing of it.
    fn held_kept(&self, recursion: &RecursionAt) -> Option<HeldHeads>;

    /// Keep what a climb of `recursion` found for the rest of the judgment in progress: one whose name is not the scope's ([`Driver::of_the_scope`]) and holds no metavariable, whose climb [`Driver::force`] takes off the definitions alone, as it takes every reduct that lasts the judgment.
    fn keep_held(&mut self, recursion: RecursionAt, held: HeldHeads);

    /// How two instances of the family `name` compare in its `index`th universe parameter, as this checker holds it: [`Variance::Invariant`], never irrelevant, where it holds no vector for the name or the vector ends before `index`.
    ///
    /// Asked of the checker for the reason [`Driver::polarity`] is. The elaborator's vector is the one its entry carries; the certifier's is the one its own walk filed.
    fn variance(&self, name: &Global, index: usize) -> Variance;
}

/// [`Driver`], plus the judgments a shared analysis is allowed to borrow.
///
/// Typing is duplicated between the two checkers on purpose, so an analysis that asks for a judgment here is trusting whichever implementation is driving it. See the module documentation on what that concession is and why it is a separate trait.
pub trait Judge: Driver {
    /// Whether the type `type_` inhabits a sort below the universe `universe`: its sort as the checker's lookup classifies it, held to `universe` by subsumption. The certifier decides the levels under the declaration's constraints; the elaborator, which infers a declaration's levels, records the relation the type needs as it is written where nothing refuses it, which is how the declaration comes to state it. `false` where either is no sort the lookup can read.
    fn sort_below(&mut self, type_: &Term, universe: &Term) -> Result<bool, Self::Error>;

    /// Whether `type_` is a proposition, at whatever level, so that any two of its inhabitants are one value. `None` where the checker's lookup reads no sort for it, or one that states neither `Prop` nor `Type`: what its inhabitants are is then not known, and no reader may take them for data.
    fn is_proposition(&mut self, type_: &Term) -> Result<Option<bool>, Self::Error>;

    /// [`Driver::force`] as a judgment reduces: each question a stuck form puts — an equation in force its spelling misses, the payload of a proposition's one case — is answered by this checker's own conversion, as its typing's reduction answers it. Inside a plain reading it is plain, as every reduction there is.
    ///
    /// **Inversion reads by it, and totality does not.** An arm is typed under what its scrutinee's indices are to the arm's typing, which an equation in force answers up to conversion; read plainly, an index that is a guard only up to conversion would be no value the unifier can decide. The size order reads nothing an inversion concluded ([`refined_by_arm`](crate::refined_by_arm)), so the argument [`Driver::force`] states, that totality's reading rests on no verdict of conversion's, still holds.
    fn force_asking(&mut self, term: &Term) -> Result<Term, Self::Error>;

    /// The type a lookup reads for `term`, as this checker's conversion reads one for a side it holds a literal to ([`Subterm::is_literal_of`]): a neutral's, off its head's binder or declaration, and a constructor's value's, off its declaration. `None` where no lookup types it.
    ///
    /// **Inversion takes a literal apart against such a side alone** ([`invert_indices`](crate::invert_indices)), as conversion takes a literal's eta against it and against no side by its shape. A lookup, as [`Judge::sort_below`]'s classification is, and no inference.
    fn looked_up(&mut self, term: &Term) -> Result<Option<Term>, Self::Error>;

    /// Charge `cost` to the judgment in progress, `term` being what a refusal names where this checker's names one: what inversion does that no reduction it asks for counts, what it reads of two sequences and each reading of a side.
    fn charge(&mut self, cost: Cost, term: &Term) -> Result<(), Self::Error>;

    /// Run `walk` one level deeper, on a stack that grows as it does (`curios_common::recurse`), the level charged as one of a reduction's is: a frame where it is deeper than any before it, so a walk without an end is ended by the budget. `term` is what a refusal names, as [`Judge::charge`]'s is.
    fn level<R>(
        &mut self,
        term: &Term,
        walk: impl FnOnce(&mut Self) -> Result<R, Self::Error>,
    ) -> Result<R, Self::Error>;

    /// Run `walk` beneath the parameters of a function type's `telescope`, each minted fresh and assumed at its domain in turn: `walk` is handed each as an argument under its mark, and the telescope's answer opened at them, and every parameter is closed again after, however `walk` ends. What a shared analysis asks of a term beneath the parameters a function type binds, as a solution's answer is held to its variable's ([`invert_indices`](crate::invert_indices)); each checker opens them as its own walk over a function type's binders does.
    fn under_parameters<R>(
        &mut self,
        telescope: &Telescope<Term, Term>,
        walk: impl FnOnce(&mut Self, Vec<Argument>, Term) -> R,
    ) -> R;
}
