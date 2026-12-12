//! The facts a bound may be proved from, and the goal it states: what the hole's scope says about `Nat` and `Int` comparisons, each read through the canonical linear view `curios-core` publishes and paired with a term that proves it.
//!
//! **Where a fact comes from.**
//!
//! - A hypothesis in scope whose type reduces to a decided comparison, a conjunction of comparisons — `&&`, and any `Bool` function unfolding to one as `in_range` and `Char/is_ascii_upper` do — or an equation at `Nat` or `Int`; one negating a decision twice is the decision, by the split that proves it of every decision ([`undone`]).
//! - A proof field of a tuple- or struct-typed hypothesis, one level down, where the item may open the representation: `v.counted`, `hi.ok`.
//! - A proof field of a tuple- or struct-typed application or field read the bound's own sides name, read as a hypothesis's is: `List/get(frame.list, y).counted`, so a bound holds of a call written in place as it does of one a `let` names.
//! - A hypothesis or a field whose statement the arm's refinements reduce to an empty proposition — `in_range(n, 128, 191)` where a guard holds `n <= 127` — which refutes the scope by itself: read as `1 <= 0`, proved by its own zero-arm match.
//! - A guard of an arm the hole sits in — the arm's at insertion, and at a retry the ones the hole was born under: a comparison scrutinee with the case it took, a negated one's false arm as what it negates, by the same split, an `==` scrutinee's true arm, and a conjunction's true arm, a range check's among them, each conjunct through `and/first` or `and/second`, since a split in the guard's own arm meets the guard's key, which answers `true` for the whole check and never unfolds it. Its proof is stated over the operands the guard spells ([`Reader::guards`]), and a guard recorded under two spellings is one fact.
//! - What an operation a fact or the goal is read over defines: a quotient's bounds, a truncated subtraction's cases, a `min`'s and a `max`'s — a `sign`'s among them, a `min` inside a `max` — an `abs`'s, and that a power of a base conversion holds at least one is at least one ([`Reader::definitions`]). A subtraction, a `min` and a `max` are read too through what both of their cases state — `a - b <= a`, which conversion decides, and `a <= b + (a - b)`, which `le/add_sub` proves, a `min` at most each operand, a `max` at least each, and on its other side each the literal its tree reads — and an `abs` through what every case states and a lemma of its module proves — a magnitude at least its operand and its negation — asked where the facts alone leave an assignment and before any case is opened, so a bound the facts prove is proved as it was and one that turns on no case opens none.
//! - Where linear arithmetic over those finds an assignment, the product of each pair of them and the negated goal ([`products`]): what `nlinarith` adds, and what a multiplier that is no literal needs. A product of two sums, which the fold leaves standing, is read distributed ([`Reader::side`]).
//! - Where their products leave an assignment too, a disequality the scope states — an `==` guard's false arm, a `!=` guard's true one, a hypothesis or a field stating either, `Bool/not` of an equality among them — as the strict bound conversion holds it to be, `n != 0` being `0 < n`, proved by what states it, and otherwise through the two cases the order of its sides makes ([`Reader::distinct`]); and a `!=` guard's false arm as the equation it is ([`disequalities`]). Read last and by a reader of its own, so what the scope kept hands out no atom, class or spelling a search before it reads ([`Kept`]).
//! - That every monomial over naturals is at least zero, which conversion decides.
//!
//! A local definition and a variable a match refined need no reading of their own: every statement is read reduced, so a fact stated over a `let` meets a goal stated over its value, and one over `k` meets one over the successor an arm refined `k` to.
//!
//! **What a bound is found stated by**, at any type and whatever it is: a hypothesis and its fields ([`statements`]), and each conjunct of a conjunction one of them or a live guard's true arm opens to by its heads ([`conjuncts`], [`guard_conjuncts`]), which the fact that states a bound outright puts to it by conversion. A conjunction only a reduct holds is no statement's: reading one would be a search through what the definition behind it computes.
//!
//! **A remainder by a literal is lifted away.** Conversion reads `k * (x / k) + x % k` as `x` wherever one side of a comparison holds both, so a sum of facts that holds a remainder beside its quotient's multiple is not the sum of their views. Every fact over `x % k` is therefore raised by the multiple on both sides, which conversion reads as a fact over `x` ([`Lift`]), and the remainder stays out of every form the search reads.
//!
//! **A statement is written as it is stated and read as it reduces.** A hypothesis, a field, a guard and the goal are opened by their heads alone, as a guard's resolved spelling is, to the comparison, range check or conjunction they state ([`opened`]) — `Bool/not` of a comparison being the comparison true exactly where it fails, `Bool/not(a < b)` being `b <= a` ([`sides`]) — and their sides are the operands as stated; only the view reads their reducts, each with the metavariables elaboration has solved substituted and its atoms classed by the elaborator's conversion among those of every operand read before it ([`reading`]), so a call is one atom however each statement spells it. A reduct is no spelling to write: a call reduced to the body it unfolds to carries that body's own arms, which elaborate only where they were written, and a local definition reduced to its value names locals the arm's key does not. What the facts invent over atoms is written through the spellings the atoms were read from ([`Facts::respelling`]). Where opening reaches none of the three, the statement is read reduced.
//!
//! **A fact is `left <= right` at its carrier**, as the proof's lemmas take it: a strict fact is the loose one of its successor, which conversion reads as one proposition at `Nat` as at `Int`, and an equation is two facts. Its form is `left - right` aligned to `<=`, read by the one reader every fact and the goal share, so their atoms are one table's.
//!
//! **What is not read is recorded.** A proposition stating a decision the view does not read — a disjunction, an opaque `Bool` function — is kept for the report, and so is every statement the reader passes over, read whatever its sort, for a refusal to name those that are propositions about its bound.

use {
    super::{decision_of, global, in_scope, is_empty, stated},
    crate::{
        Binders, Context, Error, Reported, answered_guard, asked_of_atoms, classing_among,
        distributed, open_layer, reduce_with, synth_neutral, true_qed, unfolded_with,
        zonk_solved_term_metas,
    },
    curios_algebra::{Carrier, Half, Lattice, LinearForm, Monomial, Operation},
    curios_analysis::{
        ClassFound, Classes, RESOLVED_SPELLING_LAYERS, atoms_in, classed_in, is_node,
    },
    curios_common::{ConceptField, Plicity, SyntaxName, recurse},
    curios_core::{
        Aligned, Apply, Build, Cases, Entry, Extremum, Free, Global, HeadKey, InductType, Instance,
        Intrinsic, LinearViews, Match, Nat, Probe, Proj, StructType, Subterm, Term, TupleType,
        Universes, WitnessKey, instantiate_universes,
    },
    curios_num::{Integer, Natural},
    curios_surface::{Lowered, embed},
    curios_tracing::profile,
    std::collections::HashSet,
};

/// Where a fact came from, for the report.
#[derive(Clone, Debug, PartialEq)]
pub enum Origin {
    /// A hypothesis in the hole's scope, as the variable it is — a term, so a report spells it through its reader's names.
    Hypothesis(Reported),
    /// A proof field of one, by its label or its position.
    Field(Reported, String),
    /// A guard of an arm the hole sits in: as written, the case it took, and the term reduction gives it, which a fact read off the guard as it stands is.
    Guard {
        written: Reported,
        case: bool,
        reduct: Reported,
    },
    /// That a monomial over naturals is at least zero.
    Natural,
    /// What an operation defines: a quotient's bound, a case of a truncated subtraction, of a `min`, a `max`, an `abs` or a `sign`, or that a power is at least one.
    Definition,
    /// The product of two facts, from where each came.
    Product(Box<Origin>, Box<Origin>),
    /// The goal, negated.
    Negated,
    /// A side of the disjunction the goal is, other than the side the search proves, taken as failing: true in the arm of the proof's split on that side where it fails, which is where the rest of the proof stands.
    Disjunct,
}

impl Origin {
    /// The term the origin names: the hypothesis, or the guard as written.
    pub fn named(&self) -> Option<&Reported> {
        match self {
            Origin::Hypothesis(name)
            | Origin::Field(name, _)
            | Origin::Guard { written: name, .. } => Some(name),
            Origin::Natural
            | Origin::Definition
            | Origin::Product(..)
            | Origin::Negated
            | Origin::Disjunct => None,
        }
    }

    /// Every term the origin holds: [`Origin::named`], and a guard's reduct.
    pub fn terms(&self) -> impl Iterator<Item = &Reported> {
        let reduct = match self {
            Origin::Guard { reduct, .. } => Some(reduct),
            _ => None,
        };
        self.named().into_iter().chain(reduct)
    }

    /// [`Origin::terms`], to be written over: a rewrite reaches a guard's reduct as it reaches the facts read off it, so a fact that is the reduct stays it.
    pub fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let (named, reduct) = match self {
            Origin::Hypothesis(name) | Origin::Field(name, _) => (Some(name), None),
            Origin::Guard {
                written, reduct, ..
            } => (Some(written), Some(reduct)),
            Origin::Natural
            | Origin::Definition
            | Origin::Product(..)
            | Origin::Negated
            | Origin::Disjunct => (None, None),
        };
        named.into_iter().chain(reduct)
    }

    /// Whether a report names the fact: one a reader can act on, which a natural's sign, an operation's definition, a product of two facts and the failure of a side of the goal are not.
    pub(super) fn is_reported(&self) -> bool {
        !matches!(
            self,
            Origin::Natural | Origin::Definition | Origin::Product(..) | Origin::Disjunct
        )
    }

    /// Whether the fact is the negated goal or a product with it: proved only where a split on the goal refuted it, so a certificate using one is written in the refuting form.
    pub(super) fn negates(&self) -> bool {
        match self {
            Origin::Negated => true,
            Origin::Product(left, right) => left.negates() || right.negates(),
            _ => false,
        }
    }
}

/// One fact: `left <= right` at `carrier`, proved by `proof`.
#[derive(Clone)]
pub struct Fact {
    pub origin: Origin,
    /// The comparison as it was stated, a strict one still strict, for the report.
    pub stated: Term,
    pub carrier: Carrier,
    pub left: Term,
    pub right: Term,
    /// `left` and `right` as the search read them ([`reading`]), a strict fact's left as its successor's and a lifted fact's sides read again ([`Lift::apply`]): what the step writer spells a sum of facts by.
    pub read: [Term; 2],
    /// `left - right`, aligned to `<=`.
    pub form: LinearForm,
    /// A term whose type conversion aligns with `left <= right`.
    pub proof: Lowered,
}

impl Fact {
    /// Its sides at `carrier`: widened where the fact is at `Nat` and `carrier` is `Int`, the proposition conversion aligns it with.
    pub fn sides_at(&self, carrier: Carrier) -> (Term, Term) {
        (
            self.widened_to(carrier, &self.left),
            self.widened_to(carrier, &self.right),
        )
    }

    /// Its readings at `carrier`, widened as [`Self::sides_at`] widens its sides.
    pub fn read_at(&self, carrier: Carrier) -> [Term; 2] {
        self.read
            .each_ref()
            .map(|side| self.widened_to(carrier, side))
    }

    fn widened_to(&self, carrier: Carrier, side: &Term) -> Term {
        match (self.carrier, carrier) {
            (Carrier::Natural, Carrier::Integer) => {
                Term::intrinsic(Intrinsic::NatToInt(side.clone()))
            }
            _ => side.clone(),
        }
    }
}

/// The goal a decision states: `left ⋈ right` at `carrier`, `⋈` any of `<`, `<=`, `==` and `!=`, as its reduct spells it.
pub struct Target {
    pub carrier: Carrier,
    pub relation: Operation,
    pub left: Term,
    pub right: Term,
    /// `left` and `right` as the search read them ([`reading`]).
    pub read: [Term; 2],
    /// `left - right`, aligned to `<=`: the goal's view where it is an order, and the view of `left <= right` where it is an equality or a disequality, which names the goal's atoms and holds whatever remainder is lifted out of them.
    pub form: LinearForm,
    /// The decision as the bound's reduct spells it, by which an arm that decides it is told.
    pub decision: Term,
    /// What the refuting form splits on, so the refinement its arms install is keyed where the bound reads it: the decision, or where the decision is `Bool/not` of a comparison, `xor(c, true)`, that comparison `c`, whose arms answer what the goal and its negation state with no law of `Bool`'s between them.
    pub guard: Term,
    /// Whether the decision is [`Target::guard`]'s negation, the goal holding in the guard's `false` arm.
    pub negates: bool,
}

/// What the scope states: the facts read, the case splits their operations define, the remainders lifted out of them, the comparisons kept for the last reading, and the propositions stating a decision the view does not read.
#[derive(Clone)]
pub struct Facts {
    facts: Vec<Fact>,
    splits: Vec<Split>,
    /// What both cases of a split state, where conversion decides it or a lemma of the operation's module proves it: asked only where the facts alone leave an assignment and before any case is opened (`plan`), so a bound the facts prove is proved as it was, and one that turns on no case opens none.
    common: Vec<Fact>,
    lifts: Vec<Lift>,
    unread: Vec<(Origin, Term)>,
    /// What the scope states that the reader passed over: no decision, no empty proposition and no equation at a carrier. Kept whatever its sort, which is asked only of a refusal's ([`Facts::passed`]), so a proof pays nothing for it.
    passed: Vec<(Origin, Term)>,
    /// What the scope states that is read last ([`disequalities`]).
    kept: Vec<Kept>,
    /// Each reduct an operand was read through, beside the operand as stated.
    spelled: Vec<(Term, Term)>,
}

/// A comparison the scope states that is read only where a search over the facts and their products leaves an assignment: a disequality, and the equation a `!=` guard's false arm gives.
///
/// **Kept, and not read where it is met.** A reading hands out atoms, classes and spellings that every search over the scope then shares, so a comparison read where the guards are would have a proof that takes no part of it written another way. What is kept touches none of them.
#[derive(Clone)]
struct Kept {
    carrier: Carrier,
    left: Term,
    right: Term,
    /// Whether the two are stated apart, or equal.
    apart: bool,
    /// What shows it: `Holds(Bool/not(left == right))` where they are apart, and `Holds(left == right)` where they are equal.
    proof: Lowered,
    /// The statement as its origin spells it, for the report where nothing reads it.
    stated: Term,
    origin: Origin,
}

impl Facts {
    pub fn facts(&self) -> &[Fact] {
        &self.facts
    }

    /// Add `facts` to what the scope states.
    pub fn extend(&mut self, facts: impl IntoIterator<Item = Fact>) {
        self.facts.extend(facts);
    }

    pub fn splits(&self) -> &[Split] {
        &self.splits
    }

    pub fn common(&self) -> &[Fact] {
        &self.common
    }

    pub fn unread(&self) -> &[(Origin, Term)] {
        &self.unread
    }

    /// The statements the reader passed over, each beside where it came from: a proposition among them is one the view could not read at all, and the others are no proposition.
    pub fn passed(&self) -> &[(Origin, Term)] {
        &self.passed
    }

    /// What writes every reduct an operand was read through as the operand was stated: what the facts invent over atoms — a natural's sign, a quotient's bounds, a subtraction's cases — is built from the atoms' reducts, and is written over the spellings in scope.
    pub fn respelling(&self) -> Respelling<'_> {
        Respelling::of(&self.spelled)
    }

    /// The operands written beneath the operands as stated, each beside its reduct ([`name`]): what a report names an atom by where no operand as stated spells it. Asked once the search is over and only for a report, since what it reduces changes how a search reads what it has yet to: the head of a recursive call, opened, leaves the call read as its unfolding from then on.
    pub fn beneath(&self, context: &mut Context) -> Result<Vec<(Term, Term)>, Error> {
        let mut named = Vec::new();
        for (_, stated) in &self.spelled {
            name(context, stated, &mut named)?;
        }
        Ok(named)
    }

    /// Every spelling a report writes a counterexample's atoms through, a spelling before any that would stand for the same reduct after it: the operands as stated, then those `inferred` holds — a bound a metavariable elaboration solved states its operands through the solution, and the names beneath them — then the names beneath the operands as stated ([`Facts::beneath`]), where a reading of them runs out leaving them out.
    pub fn report_spellings(
        &self,
        context: &mut Context,
        inferred: Vec<(Term, Term)>,
    ) -> Vec<(Term, Term)> {
        let mut spellings = self.spelled.clone();
        spellings.extend(inferred);
        spellings.extend(self.beneath(context).unwrap_or_default());
        spellings
    }

    /// Whether `form` holds a remainder the facts were lifted over: a goal that does is not met by their sum, which is over the dividend, and is proved by refuting its negation, lifted as they were.
    pub fn lifted_over(&self, form: &LinearForm) -> bool {
        self.lifts
            .iter()
            .any(|lift| lift.coefficient(form).is_some())
    }
}

/// Reducts, each beside the operand stated in its place, in the order they are written back: an outer reduct before one inside it. A reduct spelled twice takes its first spelling: two equal reducts would each hold the other, and every reduct inside them, unreplaced. Ordered once, for every term written through it.
///
/// **A proof is written in one spelling.** The operands a proof names come from the bound and the hypotheses as stated, where an operator's witness may still stand as the metavariable its resolution solved, and from the reducts the facts were read through, where it is the witness. A fold pairs by identity — Euclid's recombination pairs a quotient with a remainder of one dividend — so a proof naming one call both ways would not check. A reading is written through it where the proof names one: a leaf and a fact's proof, which the proof's function is applied to ([`Leaves`](super::Leaves)), a split's guard and the goal's decision, and nothing beneath a binder the proof writes, which is over the leaves' variables.
///
/// **A constant is no reduct it holds.** A numeral or a truth value is named by its value, and conversion computes every operand that reduces to it, so none is written back: a constant written back as the one operand read through it would be written so wherever it stands, whatever it was read from.
pub struct Respelling<'a>(Vec<&'a (Term, Term)>);

impl<'a> Respelling<'a> {
    pub fn of(spelled: &'a [(Term, Term)]) -> Self {
        let mut pending: Vec<&(Term, Term)> = Vec::new();
        for spelling in spelled {
            if !constant(&spelling.0) && !pending.iter().any(|(known, _)| *known == spelling.0) {
                pending.push(spelling);
            }
        }
        let mut ordered = Vec::with_capacity(pending.len());
        while let Some(at) = (0..pending.len()).find(|&index| {
            let (reduct, _) = pending[index];
            !pending
                .iter()
                .enumerate()
                .any(|(other, (outer, _))| other != index && outer.mentions_term(reduct))
        }) {
            ordered.push(pending.swap_remove(at));
        }
        Self(ordered)
    }

    /// `term` with each reduct written as the operand stated beside it.
    pub fn write(&self, term: &Term) -> Term {
        self.0.iter().fold(term.clone(), |term, (reduct, stated)| {
            term.replace_term(reduct, stated)
        })
    }
}

/// Whether `reduct` is a numeral or a truth value ([`Respelling`]).
fn constant(reduct: &Term) -> bool {
    match &**reduct {
        Subterm::Intrinsic(Intrinsic::Nat(value)) => value.to_natural().is_some(),
        Subterm::Intrinsic(Intrinsic::Int(_) | Intrinsic::Bool(_)) => true,
        _ => false,
    }
}

/// A case split an operation defines on an order of its operands, with the facts each case adds: a truncated subtraction `a - b` on `b <= a`, a `min` or a `max` over `a` and `b` on `a <= b`, an `abs` on `+0 <= a`, and a `sign` on each of `+0 < a` and `a < +0`. Operations whose guards are one comparison to conversion share one split ([`Reader::open`]).
#[derive(Clone)]
pub struct Split {
    /// The comparison the proof splits on.
    guard: Term,
    /// The guard as reduction leaves it, by which a second guard is told to be this one or its negation ([`Reader::open`]); `None` where it is no operation left standing.
    asked: Option<Term>,
    /// Where it holds: the guard, and for a subtraction `b + (a - b) = a` by `OrderedSemiring/sub_cancel`, for a `min` or a `max` the operand it is there.
    holds: Vec<Fact>,
    /// Where it fails: the guard's strict dual, and for a subtraction `a - b <= 0`, proved by `a <= b` since conversion holds the two one, for a `min` or a `max` the other operand.
    fails: Vec<Fact>,
}

impl Split {
    pub fn guard(&self) -> &Term {
        &self.guard
    }

    /// The guard as reduction leaves it, by which a goal an arm of the split decides is told ([`Reader::open`]).
    pub fn asked(&self) -> Option<&Term> {
        self.asked.as_ref()
    }

    pub fn holds(&self) -> &[Fact] {
        &self.holds
    }

    pub fn fails(&self) -> &[Fact] {
        &self.fails
    }
}

/// One reading of a scope: the reader every fact and the goal share, which of the atoms it has read are one, what it has read so far, and the operations whose definitions it has read.
pub struct Reader<'a> {
    views: &'a mut LinearViews,
    classes: &'a mut Classes,
    read: Facts,
    divided: Vec<Division>,
    subtracted: Vec<(Term, Term)>,
    powered: Vec<Term>,
    extrema: Vec<(Extremum, Term, Term)>,
    signed: Vec<Term>,
}

impl<'a> Reader<'a> {
    /// A reader over `views`, classing its atoms among `classes`: every reader of one bound is handed the same two, so the goal, the facts, the negated goal and the facts' products are read over one table of atoms and one partition of them.
    pub fn new(views: &'a mut LinearViews, classes: &'a mut Classes) -> Self {
        Reader {
            views,
            classes,
            read: Facts {
                facts: Vec::new(),
                splits: Vec::new(),
                common: Vec::new(),
                lifts: Vec::new(),
                unread: Vec::new(),
                passed: Vec::new(),
                kept: Vec::new(),
                spelled: Vec::new(),
            },
            divided: Vec::new(),
            subtracted: Vec::new(),
            powered: Vec::new(),
            extrema: Vec::new(),
            signed: Vec::new(),
        }
    }

    /// The goal `decision` states, or `None` where it is no `Nat` or `Int` comparison: an order, an equality, or a disequality, or `Bool/not` of one, read as the comparison true exactly where it fails ([`sides`]). An equality or a disequality conversion holds to be an order — `n != 0` is `0 < n` at `Nat` — is that order's goal ([`Reader::ordered`]). Read first, so its atoms are handed out before any fact's.
    ///
    /// `stated` is the decision as the bound spells it, where opening the bound reaches one: its comparison's operands are the goal's sides and it is what the refuting form splits on, so the refinement the split installs is keyed as the bound reads it. `decision` is its reduct, read where the stated spelling opens to no comparison.
    pub fn target(
        &mut self,
        context: &mut Context,
        stated: Option<&Term>,
        decision: &Term,
    ) -> Result<Option<Target>, Error> {
        let opened = match stated {
            Some(stated) => match opened(context, stated)? {
                Some(Opened::Comparison(comparison)) => Some((comparison, stated.clone())),
                _ => None,
            },
            None => None,
        };
        let (comparison, decision) = match opened {
            Some(opened) => opened,
            None => match &*reduce_with(context, decision)? {
                Subterm::Intrinsic(comparison) => (comparison.clone(), decision.clone()),
                _ => return Ok(None),
            },
        };
        let Some((carrier, relation, left, right)) = sides(&comparison) else {
            return Ok(None);
        };
        let (guard, negates) = match negation_of(&comparison) {
            Some(negated) => (negated.clone(), true),
            None => (decision.clone(), false),
        };
        // An equality or a disequality conversion holds to be an order is asked as that order, which the facts' sum meets as it stands.
        let (relation, left, right) = match relation {
            Operation::Equal | Operation::Unequal => {
                self.ordered(context, carrier, relation, left, right)?
            }
            _ => (relation, left, right),
        };
        // Another has no view aligned to `<=`: its is the order's over the same two sides.
        let viewed = match relation {
            Operation::Less => Operation::Less,
            _ => Operation::AtMost,
        };
        let Some((form, read)) = self.form(context, carrier, viewed, &left, &right)? else {
            return Ok(None);
        };
        Ok(Some(Target {
            carrier,
            relation,
            left,
            right,
            read,
            form,
            decision,
            guard,
            negates,
        }))
    }

    /// Every fact the scope states: the hypotheses, their proof fields and the guards live now, what the operations they are read over define, and every natural monomial's non-negativity, the goal's included.
    pub fn collect(
        mut self,
        context: &mut Context,
        target: Option<&Target>,
    ) -> Result<Facts, Error> {
        profile!("entailment::collect");
        for (name, type_) in binders(context) {
            for Statement {
                stated,
                proof,
                origin,
            } in statements(context, &name, &type_)?
            {
                self.proposition(context, &stated, proof, origin)?;
            }
        }
        // What the bound's own sides name states its fields too: a value a `let` would name is one the bound reads in place.
        for term in target.map_or_else(Vec::new, |target| named([&target.left, &target.right])) {
            let Ok(Some(type_)) = synth_neutral(
                context,
                &Binders::default(),
                &crate::Opened::default(),
                &term,
            ) else {
                continue;
            };
            for Statement {
                stated,
                proof,
                origin,
            } in fields(context, &term, &term, &type_)?.unwrap_or_default()
            {
                self.proposition(context, &stated, proof, origin)?;
            }
        }
        self.guards(context)?;
        self.definitions(context, target)?;
        // Last, so every monomial a fact or the goal was read over has been handed out.
        self.naturals(context, target)?;
        Ok(self.read)
    }

    /// A proposition `proof` inhabits: the facts it states, if it states any — read as a bound is, through the decision its `Holds` is stuck on, or as an equation.
    fn proposition(
        &mut self,
        context: &mut Context,
        type_: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        if let Some(decision) = held(context, type_)? {
            return self.decision(context, &decision, type_, proof, origin);
        }
        let reduced = reduce_with(context, type_)?;
        if let Some(decision) = decision_of(context, &reduced)? {
            return self.decision(context, &decision, type_, proof, origin);
        }
        if is_empty(context, &reduced) {
            return self.refutation(context, proof, origin);
        }
        let equality = Global::Authored(context.syntax().equality.family.qualifier());
        if let Subterm::InductType(InductType {
            name,
            params,
            indices,
            ..
        }) = &*reduced
            && *name == equality
            && let ([type_], [left, right]) = (params.as_slice(), indices.as_slice())
            // The type parameter as elaborated names the carrier, `/std/Nat`, which reduces to the intrinsic it re-exports.
            && let Some(carrier) = carrier_of(&reduce_with(context, type_)?)
        {
            return self.equation(context, carrier, left, right, proof, origin);
        }
        self.read.passed.push((origin, type_.clone()));
        Ok(())
    }

    /// A decision `proof` shows `true`: a comparison, an equality, or a conjunction of them — at the spelling `decision` states, opened by its heads, and read reduced where that opens to none of them — and a decision negated twice, read as the decision by a split over `proof` ([`undone`]). One that reduces to `false` refutes the scope.
    fn decision(
        &mut self,
        context: &mut Context,
        decision: &Term,
        stated: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        match opened(context, decision)? {
            Some(Opened::Comparison(comparison)) => {
                return self.comparison(context, &comparison, stated, proof, origin);
            }
            Some(Opened::Conjunction(first, second)) => {
                return self.conjunction(context, &first, &second, stated, proof, origin);
            }
            None => {}
        }
        let reduced = reduce_with(context, decision)?;
        let reduced = unfolded_with(context, &reduced)?;
        if let Subterm::Intrinsic(negation) = &*reduced
            && let Some(negated) = negation_of(negation)
        {
            let negated = reduce_with(context, negated)?;
            if let Subterm::Intrinsic(negated) = &*negated
                && let Some(twice) = negation_of(negated)
            {
                let twice = twice.clone();
                let proof = undone(context, &twice, proof);
                return self.decision(context, &twice, &twice, proof, origin);
            }
        }
        match &*reduced {
            Subterm::Intrinsic(Intrinsic::BoolAnd(first, second)) => {
                self.conjunction(context, first, second, stated, proof, origin)
            }
            Subterm::Intrinsic(Intrinsic::Bool(false)) => self.refutation(context, proof, origin),
            Subterm::Intrinsic(comparison) => {
                self.comparison(context, comparison, stated, proof, origin)
            }
            // A `Bool` function unfolding to a conjunction written as a match, `match a | true => b | false => false end`, stuck on its first conjunct.
            Subterm::Match(Match {
                head,
                cases:
                    Cases::Bool {
                        false_case,
                        true_case,
                    },
                ..
            }) if matches!(&**false_case, Subterm::Intrinsic(Intrinsic::Bool(false))) => {
                self.conjunction(context, head, true_case, stated, proof, origin)
            }
            _ => {
                self.read.unread.push((origin, stated.clone()));
                Ok(())
            }
        }
    }

    /// A comparison `proof` shows holds: a bound as it stands, and an equality as the two bounds its equation gives.
    fn comparison(
        &mut self,
        context: &mut Context,
        comparison: &Intrinsic,
        stated: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        match sides(comparison) {
            Some((_, Operation::Less | Operation::AtMost, ..)) => {
                self.admit(context, comparison.clone(), proof, origin)
            }
            Some((carrier, Operation::Equal, left, right))
                if let Some(lawful) = crossing(context, carrier) =>
            {
                let equation = crossed_through(context, lawful, &left, &right, proof);
                self.equation(context, carrier, &left, &right, equation, origin)
            }
            Some((carrier, Operation::Unequal, left, right)) => {
                self.read.kept.push(Kept {
                    carrier,
                    left,
                    right,
                    apart: true,
                    proof,
                    stated: stated.clone(),
                    origin,
                });
                Ok(())
            }
            _ => {
                self.read.unread.push((origin, stated.clone()));
                Ok(())
            }
        }
    }

    /// The conjuncts of a conjunction `proof` holds, each proved by a split on the first: where it is `true` the conjunction is the second, and where it is `false` the conjunction is `false`, so `proof` is eliminated by its match. Each is bound at its own statement, so the split is elaborated against `Holds(conjunct)`.
    ///
    /// Sound only where the split's arms reduce `proof`'s type, which a guard keyed on the conjunction itself stops — so a guard is read by [`Reader::guards`] instead.
    fn conjunction(
        &mut self,
        context: &mut Context,
        first: &Term,
        second: &Term,
        stated: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        let holds = context.syntax().proof.holds;
        let stating = |decision: &Term| Lowered::apply(global(holds), [embed(decision)]);
        // What a report names the first conjunct's fact by: `Holds` takes no universe, so this is the instance elaboration leaves of the statement the proof is bound at.
        let first_stated = Term::apply(
            Term::instance(Global::Authored(holds.qualifier()), Universes::default()),
            [first.clone()],
        );

        let refuted = eliminate(context, proof.clone());
        let first_split = split(context, first, refuted, qed(context));
        let first_proof = bound(context, stating(first), first_split);
        self.decision(context, first, &first_stated, first_proof, origin.clone())?;

        let refuted = eliminate(context, proof.clone());
        let second_split = split(context, first, refuted, proof);
        let second_proof = bound(context, stating(second), second_split);
        self.decision(context, second, stated, second_proof, origin)
    }

    /// An equation `left = right` at `carrier`, proved by `proof`, as the two bounds it gives.
    fn equation(
        &mut self,
        context: &mut Context,
        carrier: Carrier,
        left: &Term,
        right: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        let ordered = context.syntax().entailment.ordered_semiring;
        let sym = context.syntax().equality.sym;
        let Some(witness) = citing(context, ordered.concept(), carrier) else {
            return Ok(());
        };
        if !in_scope(context, &[sym]) {
            return Ok(());
        }
        let bound = |left: &Term, right: &Term, proof: Lowered| {
            let arguments = [
                (Plicity::Implicit, embed(left)),
                (Plicity::Implicit, embed(right)),
                (Plicity::Explicit, proof),
            ];
            cited(witness, ordered.le_of_eq, arguments)
        };
        let reversed = Lowered::apply_marked(
            global(sym),
            [
                (Plicity::Implicit, embed(&carrier_type(carrier))),
                (Plicity::Implicit, embed(left)),
                (Plicity::Implicit, embed(right)),
                (Plicity::Explicit, proof.clone()),
            ],
        );
        let forward = comparison_of(carrier, Operation::AtMost, left, right);
        let proof = bound(left, right, proof);
        self.admit(context, forward, proof, origin.clone())?;
        let backward = comparison_of(carrier, Operation::AtMost, right, left);
        let reversed = bound(right, left, reversed);
        self.admit(context, backward, reversed, origin)
    }

    /// The guards live now — the arm's at insertion, the birth's at a retry, since the caller installed those.
    ///
    /// **A guard's fact is proved at the spelling reduction gives the guard.** `qed` checks against a guard wherever the arm's equation answers the statement it is given, and an equation answers every term conversion holds equal to its key (`reduce`'s `refined_reduct`), so the fact is written over the guard's reduct, taken with the guard's own refinement withheld so that the arm does not answer `true` for it: `i < m` written through `Ord` is read as the `Nat/lt` comparison it reduces to. A conjunction in its true arm is the guard read from its written spelling, opened by its heads alone ([`opened`]) — `Char/is_ascii_upper(c)` through the `in_range` call it makes to the conjunction that defines it — because its conjuncts are `and/first`'s and `and/second`'s to give, and no reduct's. A range check in its false arm is read by its reduct like any other guard: a comparison where the check is from zero, its lower bound folding away.
    ///
    /// A guard written through a concept is recorded as written and as the dispatch resolves, two spellings of one fact, and is read once.
    fn guards(&mut self, context: &mut Context) -> Result<(), Error> {
        let entries = context
            .visible_scrutinee_entries()
            .map(|(name, entry)| (name.depth(), entry.original.clone(), entry.value.clone()))
            .collect::<Vec<_>>();

        let mut read = Vec::<(usize, Term)>::new();
        for (frame, written, value) in entries {
            let Subterm::Intrinsic(Intrinsic::Bool(case)) = &*value else {
                continue;
            };
            let case = *case;
            let (opened, spelled) = context.with_refinements_withheld_from(frame, |context| {
                Ok::<_, Error>((opened(context, &written)?, reduce_with(context, &written)?))
            })?;
            if read.contains(&(frame, spelled.clone())) {
                continue;
            }
            read.push((frame, spelled.clone()));
            let origin = Origin::Guard {
                written: written.clone().into(),
                case,
                reduct: spelled.clone().into(),
            };
            match (opened, &*spelled) {
                (Some(Opened::Conjunction(first, second)), _) if case => {
                    self.conjuncts(context, &first, &second, origin, &written)?;
                }
                (_, Subterm::Intrinsic(comparison)) => {
                    self.guard(context, comparison, case, &written, origin)?;
                }
                _ => self.read.unread.push((origin, written)),
            }
        }
        Ok(())
    }

    /// The conjuncts of a conjunction's guard in its true arm, each through `and/first` or `and/second` over the guard's `qed`: a split on the first conjunct, which [`Reader::conjunction`] makes for a hypothesis, would meet the guard's own key, which answers `true` for the whole conjunction and never unfolds it. Each conjunct is then read as a decision a hypothesis holds, so a conjunction of comparisons and conjunctions is read to its comparisons.
    fn conjuncts(
        &mut self,
        context: &mut Context,
        first: &Term,
        second: &Term,
        origin: Origin,
        written: &Term,
    ) -> Result<(), Error> {
        let conjunction = context.syntax().conjunction;
        let (and_first, and_second) = (conjunction.first, conjunction.second);
        if !in_scope(context, &[and_first, and_second]) {
            self.read.unread.push((origin, written.clone()));
            return Ok(());
        }
        let qed = qed(context);
        let conjunct =
            |lemma| Lowered::apply(global(lemma), [embed(first), embed(second), qed.clone()]);
        self.decision(context, first, first, conjunct(and_first), origin.clone())?;
        self.decision(context, second, second, conjunct(and_second), origin)
    }

    /// A side of the goal's disjunction, read as failing: what it states where it came back `false`, as a guard's false arm is read, in the arm of the proof's split on it where it fails. Whether it is a comparison the fragment reads, as its spelling opens to one or its reduct is.
    pub fn failing(&mut self, context: &mut Context, side: &Term) -> Result<bool, Error> {
        let comparison = match opened(context, side)? {
            Some(Opened::Comparison(comparison)) => comparison,
            _ => match &*reduce_with(context, side)? {
                Subterm::Intrinsic(comparison) if sides(comparison).is_some() => comparison.clone(),
                _ => return Ok(false),
            },
        };
        self.guard(context, &comparison, false, side, Origin::Disjunct)?;
        Ok(true)
    }

    /// One comparison guard, by the case it took.
    fn guard(
        &mut self,
        context: &mut Context,
        comparison: &Intrinsic,
        case: bool,
        written: &Term,
        origin: Origin,
    ) -> Result<(), Error> {
        let Some((carrier, relation, left, right)) = sides(comparison) else {
            self.read.unread.push((origin, written.clone()));
            return Ok(());
        };
        // A negation's false arm states what it negates, which the arm's refinement leaves `qed` a proof of only negated twice: there `Bool/not(Bool/not(c))` reduces to `true`, and `c` stands as written.
        let qed = match negation_of(comparison) {
            Some(negated) if !case => {
                let arm = qed(context);
                undone(context, negated, arm)
            }
            _ => qed(context),
        };
        match (relation, case) {
            (Operation::Less | Operation::AtMost, true) => {
                self.admit(context, comparison.clone(), qed, origin)
            }
            // A comparison that came back `false` is the other one.
            (Operation::Less | Operation::AtMost, false) => {
                let proof = of_failed(context, comparison).unwrap_or(qed);
                self.admit(
                    context,
                    dual(carrier, relation, &left, &right),
                    proof,
                    origin,
                )
            }
            (Operation::Equal, true) if let Some(lawful) = crossing(context, carrier) => {
                let equation = crossed_through(context, lawful, &left, &right, qed);
                self.equation(context, carrier, &left, &right, equation, origin)
            }
            // An equality's false arm, and an inequality's true one, is a disequality, and an inequality's false arm is the equation: each kept for the last reading.
            (Operation::Equal | Operation::Unequal, _) => {
                self.read.kept.push(Kept {
                    carrier,
                    left,
                    right,
                    apart: (relation == Operation::Equal) != case,
                    proof: qed,
                    stated: written.clone(),
                    origin,
                });
                Ok(())
            }
            _ => {
                self.read.unread.push((origin, written.clone()));
                Ok(())
            }
        }
    }

    /// One comparison the scope kept, read now: an equation as the two bounds it gives, and a disequality as [`Reader::distinct`] reads it.
    fn last(&mut self, context: &mut Context, kept: Kept) -> Result<(), Error> {
        if kept.apart {
            return self.distinct(context, kept);
        }
        let Some(lawful) = crossing(context, kept.carrier) else {
            self.read.unread.push((kept.origin, kept.stated));
            return Ok(());
        };
        let (left, right) = (kept.left, kept.right);
        let equation = crossed_through(context, lawful, &left, &right, kept.proof);
        self.equation(context, kept.carrier, &left, &right, equation, kept.origin)
    }

    /// A disequality `a != b`, by what the scope says of the order of its two sides.
    ///
    /// - **Conversion holds it to be a strict bound**: a sum of naturals against zero is its order comparison (`LinearForm::aligned`), so `n != 0` and `0 < n` are one proposition and the disequality's own proof proves the bound.
    /// - **Reduction decides the order**: where `a <= b` reduces to `true` the bound is `a < b`, by `OrderedSemiring/lt_of_le_ne`, and where it reduces to `false` it is `b < a`, by `qed`, since conversion holds a comparison's negation one with its dual — and the same of `b <= a`.
    /// - **Neither**: the split on `a <= b`, whose case that holds adds `a < b` and whose case that fails adds `b < a`, opened only where the search needs it, as `omega` splits a disjunction ([`Reader::open`]).
    fn distinct(&mut self, context: &mut Context, kept: Kept) -> Result<(), Error> {
        let (carrier, a, b) = (kept.carrier, &kept.left, &kept.right);
        let apart = Operation::Unequal;
        if let (Operation::Less, low, high) =
            self.ordered(context, carrier, apart, a.clone(), b.clone())?
        {
            let bound = comparison_of(carrier, Operation::Less, &low, &high);
            return self.admit(context, bound, kept.proof, kept.origin);
        }

        let ordered = context.syntax().entailment.ordered_semiring;
        let Some(witness) = citing(context, ordered.concept(), carrier) else {
            self.read.unread.push((kept.origin, kept.stated));
            return Ok(());
        };
        let qed = qed(context);
        let strict = |low: &Term, high: &Term| comparison_of(carrier, Operation::Less, low, high);
        let loose = |low: &Term, high: &Term| {
            Term::intrinsic(comparison_of(carrier, Operation::AtMost, low, high))
        };
        // `low <= high` holding: the two apart, so `low < high`.
        let bounded = |low: &Term, high: &Term| {
            let arguments = [embed(low), embed(high), qed.clone(), kept.proof.clone()];
            cited_at(witness, ordered.lt_of_le_ne, arguments)
        };
        for (low, high) in [(a, b), (b, a)] {
            match &*reduce_with(context, &loose(low, high))? {
                Subterm::Intrinsic(Intrinsic::Bool(true)) => {
                    let proof = bounded(low, high);
                    return self.admit(context, strict(low, high), proof, kept.origin);
                }
                Subterm::Intrinsic(Intrinsic::Bool(false)) => {
                    // `low <= high` failing: `high < low`.
                    return self.admit(context, strict(high, low), qed.clone(), kept.origin);
                }
                _ => {}
            }
        }
        let origin = &kept.origin;
        let mut holds = self.apart(context, |reader, context| {
            let proof = bounded(a, b);
            reader.admit(context, strict(a, b), proof, origin.clone())
        })?;
        let mut fails = self.apart(context, |reader, context| {
            reader.admit(context, strict(b, a), qed.clone(), origin.clone())
        })?;
        // Neither case's bound is what the scope states: a report names the disequality, once for the two.
        let stated = Term::intrinsic(comparison_of(carrier, apart, a, b));
        for fact in holds.iter_mut().chain(&mut fails) {
            fact.stated = stated.clone();
        }
        self.open(context, loose(a, b), holds, fails)
    }

    /// `left == right` or `left != right` as the order comparison conversion holds it to be, where it holds it to be one — a sum of naturals against zero is `sum <= 0` where the two are equal and `0 < sum` where they are not (`LinearForm::aligned`) — and as it stands otherwise.
    fn ordered(
        &mut self,
        context: &mut Context,
        carrier: Carrier,
        relation: Operation,
        left: Term,
        right: Term,
    ) -> Result<(Operation, Term, Term), Error> {
        let (this, that) = (
            self.side(context, carrier, &left)?,
            self.side(context, carrier, &right)?,
        );
        let read = comparison_of(carrier, relation, &this, &that);
        let order = match relation {
            Operation::Equal => Operation::AtMost,
            _ => Operation::Less,
        };
        for (low, high, read_low, read_high) in
            [(&right, &left, &that, &this), (&left, &right, &this, &that)]
        {
            let candidate = comparison_of(carrier, order, read_low, read_high);
            if matches!(self.views.align(&read, &candidate), Some(Aligned::Same)) {
                return Ok((order, low.clone(), high.clone()));
            }
        }
        Ok((relation, left, right))
    }

    /// What the operations the facts and the goal are read over define, until a reading meets no new one: a quotient's bounds hold its dividend, which may be a truncated subtraction, a subtraction's cases hold its operands, which may be quotients, and any of them may hold a power, a `min` or a `max`, whose own operands may be any of them.
    fn definitions(&mut self, context: &mut Context, target: Option<&Target>) -> Result<(), Error> {
        loop {
            let divided = self.quotients(context, target)?;
            let subtracted = self.subtractions(context, target)?;
            let powered = self.powers(context, target)?;
            let split = self.extrema(context, target)?;
            let magnitudes = self.magnitudes(context, target)?;
            if !divided && !subtracted && !powered && !split && !magnitudes {
                return Ok(());
            }
        }
    }

    /// Each `min` and `max` among the atoms read so far, at `Nat` and at `Int`, through the cases its operands' order makes: `a <= b`, where `min(a, b) = a` and `max(a, b) = b`, and `b < a`, where each is the other operand. A case the scope already decides is read as facts; otherwise the cases are kept as a split the search opens where it needs it, as a truncated subtraction's are, beside what both of them state and conversion decides ([`Facts::common`]): a `min` is at most each operand, and a `max` at least each, and on its other side each is bounded by the literal its tree reads ([`literal_bound`]), so a clamp's bounds need no split. Whether it read one.
    ///
    /// Each is defined by a match on `a <= b`, which both checkers step where that comparison reduces, an arm's equation included, so a case's equation is `Eq/refl()` wherever the case is read. Reduction reads no hypothesis, so this is where a bound over one meets what the scope says of its operands.
    fn extrema(&mut self, context: &mut Context, target: Option<&Target>) -> Result<bool, Error> {
        let mut pending: Vec<(Extremum, Term, Term)> = Vec::new();
        for atom in self.atoms(target) {
            let Subterm::Intrinsic(intrinsic) = &**self.views.term(&atom) else {
                continue;
            };
            let Some((extremum, a, b)) = Extremum::of(intrinsic) else {
                continue;
            };
            let node = (extremum, a.clone(), b.clone());
            if !self.extrema.contains(&node) && !pending.contains(&node) {
                pending.push(node);
            }
        }

        let mut read = false;
        for (extremum, a, b) in pending {
            let equality = context.syntax().equality;
            let names = [
                context.syntax().entailment.ordered_semiring.concept(),
                equality.refl,
                equality.sym,
            ];
            if !in_scope(context, &names) {
                continue;
            }
            self.extrema.push((extremum, a.clone(), b.clone()));
            read = true;

            let guard = Term::intrinsic(comparison_of(extremum.carrier, Operation::AtMost, &a, &b));
            match &*reduce_with(context, &guard)? {
                Subterm::Intrinsic(Intrinsic::Bool(true)) => {
                    self.kept(context, extremum, &a, &b, true)?
                }
                Subterm::Intrinsic(Intrinsic::Bool(false)) => {
                    self.kept(context, extremum, &a, &b, false)?
                }
                _ => {
                    let node = Term::intrinsic(extremum.node(a.clone(), b.clone()));
                    let both = self.apart(context, |reader, context| {
                        for operand in [&a, &b] {
                            let (low, high) = match extremum.lattice {
                                Lattice::Meet => (&node, operand),
                                Lattice::Join => (operand, &node),
                            };
                            let within =
                                comparison_of(extremum.carrier, Operation::AtMost, low, high);
                            reader.admit(context, within, qed(context), Origin::Definition)?;
                        }
                        let join = extremum.lattice == Lattice::Join;
                        if let Some(bound) = literal_bound(extremum.carrier, &node, join) {
                            let bound = match extremum.carrier {
                                Carrier::Natural => Term::intrinsic(Intrinsic::Nat(Nat::new(
                                    Natural::try_from(&bound)
                                        .expect("a bound of a `Nat` tree is one of its literals"),
                                ))),
                                _ => Term::intrinsic(Intrinsic::Int(bound)),
                            };
                            let (low, high) = match extremum.lattice {
                                Lattice::Meet => (&bound, &node),
                                Lattice::Join => (&node, &bound),
                            };
                            let within =
                                comparison_of(extremum.carrier, Operation::AtMost, low, high);
                            reader.admit(context, within, qed(context), Origin::Definition)?;
                        }
                        Ok(())
                    })?;
                    self.read.common.extend(both);
                    let holds = self.apart(context, |reader, context| {
                        reader.kept(context, extremum, &a, &b, true)
                    })?;
                    let fails = self.apart(context, |reader, context| {
                        reader.kept(context, extremum, &a, &b, false)
                    })?;
                    self.open(context, guard, holds, fails)?;
                }
            }
        }
        Ok(read)
    }

    /// One case of a `min` or a `max` over `a` and `b`, read where its comparison is decided, by the scope or by the arm of the split that holds it. Where `a <= b` holds: that, and the operation as the operand it is there. Where it fails: `b < a`, and the operation as the other operand. The definition steps where its comparison is decided, so each equation is `Eq/refl()`.
    fn kept(
        &mut self,
        context: &mut Context,
        extremum: Extremum,
        a: &Term,
        b: &Term,
        holds: bool,
    ) -> Result<(), Error> {
        let node = Term::intrinsic(extremum.node(a.clone(), b.clone()));
        let (guard, kept) = match (holds, extremum.lattice) {
            (true, Lattice::Meet) => (Operation::AtMost, a),
            (true, Lattice::Join) => (Operation::AtMost, b),
            (false, Lattice::Meet) => (Operation::Less, b),
            (false, Lattice::Join) => (Operation::Less, a),
        };
        let guard = match holds {
            true => comparison_of(extremum.carrier, guard, a, b),
            false => comparison_of(extremum.carrier, guard, b, a),
        };
        self.admit(context, guard, qed(context), Origin::Definition)?;
        let refl = Lowered::apply(
            global(context.syntax().equality.refl),
            Vec::<Lowered>::new(),
        );
        let origin = Origin::Definition;
        self.equation(context, extremum.carrier, &node, kept, refl, origin)
    }

    /// Each `abs` of an `Int` among the atoms read so far, through what every case states, by `Int/abs/at_least` and `at_least_negated`, and through the cases its operand's sign makes: it splits on `+0 <= a`, where it holds the magnitude widened is `a`, and where it fails it is `a` negated. Whether it read one.
    ///
    /// Conversion decides it from its operand as a term and reads no fact, so this is where a bound over one meets what the scope says of its operand. A `sign` is a `min` inside a `max`, read by [`Reader::extrema`].
    fn magnitudes(
        &mut self,
        context: &mut Context,
        target: Option<&Target>,
    ) -> Result<bool, Error> {
        let integer = context.syntax().entailment.integer;
        let names = [
            integer.abs_of_non_neg,
            integer.abs_of_neg,
            integer.abs_at_least,
            integer.abs_at_least_negated,
            context.syntax().entailment.ordered_semiring.concept(),
            context.syntax().equality.sym,
        ];
        if !in_scope(context, &names) {
            return Ok(false);
        }

        let mut pending: Vec<Term> = Vec::new();
        for atom in self.atoms(target) {
            let node = self.views.term(&atom).clone();
            let magnitude = matches!(&*node, Subterm::Intrinsic(Intrinsic::IntAbs(_)));
            if magnitude && !self.signed.contains(&node) && !pending.contains(&node) {
                pending.push(node);
            }
        }

        let read = !pending.is_empty();
        let zero = literal(Carrier::Integer, 0u32);
        for node in pending {
            self.signed.push(node.clone());
            let Subterm::Intrinsic(Intrinsic::IntAbs(a)) = &*node else {
                continue;
            };
            // What every case states, by a lemma conversion cannot stand in for, read beside the cases and asked before any of them is opened ([`Facts::common`]): a bound that turns on no case opens none.
            let widened = Term::intrinsic(Intrinsic::NatToInt(node.clone()));
            let negated = Term::intrinsic(Intrinsic::IntSub(zero.clone(), a.clone()));
            let every = [
                (
                    Intrinsic::IntLe(a.clone(), widened.clone()),
                    integer.abs_at_least,
                ),
                (
                    Intrinsic::IntLe(negated, widened),
                    integer.abs_at_least_negated,
                ),
            ];
            let both = self.apart(context, |reader, context| {
                for (statement, lemma) in every {
                    let proof = Lowered::apply(global(lemma), [embed(a)]);
                    reader.admit(context, statement, proof, Origin::Definition)?;
                }
                Ok(())
            })?;
            self.read.common.extend(both);
            let guard = Intrinsic::IntLe(zero.clone(), a.clone());
            self.cases(context, guard, |reader, context, holds| {
                reader.magnitude(context, a, holds)
            })?;
        }
        Ok(read)
    }

    /// The two cases of `guard`, each read by `case` under whether the guard holds: as facts where the scope decides the guard, and otherwise as a split the search opens where it needs it.
    fn cases(
        &mut self,
        context: &mut Context,
        guard: Intrinsic,
        mut case: impl FnMut(&mut Self, &mut Context, bool) -> Result<(), Error>,
    ) -> Result<(), Error> {
        let guard = Term::intrinsic(guard);
        match &*reduce_with(context, &guard)? {
            Subterm::Intrinsic(Intrinsic::Bool(holds)) => case(self, context, *holds),
            _ => {
                let holds = self.apart(context, |reader, context| case(reader, context, true))?;
                let fails = self.apart(context, |reader, context| case(reader, context, false))?;
                self.open(context, guard, holds, fails)
            }
        }
    }

    /// One case of `abs(a)` on `+0 <= a`. Where it holds: that, and `Int/of_nat(abs(a)) = a` by `Int/abs/of_non_neg`. Where it fails: `a < +0`, and `Int/of_nat(abs(a)) = +0 - a` by `Int/abs/of_neg`.
    fn magnitude(&mut self, context: &mut Context, a: &Term, holds: bool) -> Result<(), Error> {
        let integer = context.syntax().entailment.integer;
        let zero = literal(Carrier::Integer, 0u32);
        let widened = Term::intrinsic(Intrinsic::NatToInt(Term::intrinsic(Intrinsic::IntAbs(
            a.clone(),
        ))));
        let origin = Origin::Definition;
        match holds {
            true => {
                let qed = qed(context);
                let guard = Intrinsic::IntLe(zero, a.clone());
                self.admit(context, guard, qed.clone(), Origin::Definition)?;
                let equation = Lowered::apply(global(integer.abs_of_non_neg), [embed(a), qed]);
                self.equation(context, Carrier::Integer, &widened, a, equation, origin)
            }
            false => {
                let below = qed(context);
                let guard = Intrinsic::int_lt(a.clone(), zero.clone());
                self.admit(context, guard, below.clone(), Origin::Definition)?;
                let equation = Lowered::apply(global(integer.abs_of_neg), [embed(a), below]);
                let negated = Term::intrinsic(Intrinsic::IntSub(zero, a.clone()));
                self.equation(
                    context,
                    Carrier::Integer,
                    &widened,
                    &negated,
                    equation,
                    origin,
                )
            }
        }
    }

    /// That each power among the atoms read so far is at least one, where conversion decides it: `1 <= pow(b, m)` at a base it holds at least one, as every `pow(2, m)` is, so `qed` proves it. Whether it read one.
    ///
    /// A shift by a symbolic count reads as its value times a power of two, so this is the fact a bound over one needs beside what the scope says of the value: `0 < d` gives `0 < shl(d, k)` as the product of two positives.
    fn powers(&mut self, context: &mut Context, target: Option<&Target>) -> Result<bool, Error> {
        let one = literal(Carrier::Natural, 1u32);
        let mut read = false;
        for atom in self.atoms(target) {
            let power = self.views.term(&atom).clone();
            let powered = matches!(&*power, Subterm::Intrinsic(Intrinsic::NatPow(..)));
            if !powered || self.powered.contains(&power) {
                continue;
            }
            self.powered.push(power.clone());
            let at_least = Intrinsic::NatLe(one.clone(), power);
            let decided = reduce_with(context, &Term::intrinsic(at_least.clone()))?;
            if !matches!(&*decided, Subterm::Intrinsic(Intrinsic::Bool(true))) {
                continue;
            }
            read = true;
            self.admit(context, at_least, qed(context), Origin::Definition)?;
        }
        Ok(read)
    }

    /// The bounds of each quotient and remainder among the atoms read so far — `d * (x / d) <= x` and `x < d * (x / d) + d` — with the remainder lifted out of every fact ([`Lift`]). Whether it read one.
    ///
    /// The bounds are `le_add_r(d * (x / d), x % d)` and `lt_add_mul(x / d, x % d, x / d + 1, d, qed, qed, qed)`, whose types hold the remainder beside its quotient's multiple, which conversion reads as the dividend; their stated sides hold neither. The second asks for `x % d < d`, which conversion decides at any divisor, where it decides the aligned `x % d + 1 <= d` only at a literal. A division is read only once no other still to be read divides its remainder, so the bounds of `(x % 4096) / 64`, which hold `x % 4096`, are read before that remainder is lifted out of them. Where the divisor is no literal its multiple is a product, which linear arithmetic reads as an unknown of its own and [`products`] relate to its factors.
    ///
    /// At `Int` the remainder is a widened natural and the bounds are `le_add_r(d * (i / d), i % d)`, the law's natural being the remainder before it is widened, and `lt_add_mono_l(d * (i / d), qed)` over `i % d < |d|`, the second read at a literal divisor alone, where conversion decides that bound; the lift raises a fact by any multiple, `Int` cancelling a summand at either sign.
    fn quotients(&mut self, context: &mut Context, target: Option<&Target>) -> Result<bool, Error> {
        let ordered = context.syntax().entailment.ordered_semiring;
        if !in_scope(context, &[ordered.concept()]) {
            return Ok(false);
        }
        let (mut read, positive) = (false, true_qed(context)?);
        loop {
            let mut pending: Vec<Division> = Vec::new();
            for atom in self.atoms(target) {
                if let Some(division) = Division::of(self.views.term(&atom), &positive)
                    && !self.divided.contains(&division)
                    && !pending.contains(&division)
                {
                    pending.push(division);
                }
            }
            let next = pending.iter().find(|division| {
                let remainder = division.remainder();
                !pending
                    .iter()
                    .any(|other| other.dividend.mentions_term(&remainder))
            });
            let Some(division) = next.cloned() else {
                return Ok(read);
            };
            self.divided.push(division.clone());
            read = true;
            let Some(witness) = citing(context, ordered.concept(), division.carrier) else {
                continue;
            };
            // A remainder that does not read as an atom of its own is one conversion computes, and bounds held beside it would be summed as it reads them.
            let Some(lift) = self.lift(context, &division, witness)? else {
                continue;
            };

            let (multiple, remainder) = (division.multiple(), division.remainder());
            match division.carrier {
                Carrier::Integer => {
                    let operands = [embed(&multiple), embed(&division.natural)];
                    let below = cited_at(witness, ordered.le_add_r, operands);
                    let floor = Intrinsic::IntLe(multiple.clone(), division.dividend.clone());
                    self.admit(context, floor, below, Origin::Definition)?;
                    if let Some(magnitude) = division.magnitude() {
                        let arguments = [
                            (Plicity::Explicit, embed(&multiple)),
                            (Plicity::Implicit, embed(&remainder)),
                            (Plicity::Implicit, embed(&magnitude)),
                            (Plicity::Explicit, qed(context)),
                        ];
                        let above = cited(witness, ordered.lt_add_mono_l, arguments);
                        let ceiling = Term::intrinsic(Intrinsic::IntAdd(multiple, magnitude));
                        let ceiling = Intrinsic::int_lt(division.dividend.clone(), ceiling);
                        self.admit(context, ceiling, above, Origin::Definition)?;
                    }
                }
                _ => {
                    let operands = [embed(&multiple), embed(&remainder)];
                    let below = cited_at(witness, ordered.le_add_r, operands);
                    let floor = Intrinsic::NatLe(multiple.clone(), division.dividend.clone());
                    self.admit(context, floor, below, Origin::Definition)?;
                    let quotient = division.quotient();
                    // The law's third premise, that the divisor is no less than nought, is one conversion decides of every natural.
                    let operands = [
                        embed(&quotient),
                        embed(&remainder),
                        embed(&successor(Carrier::Natural, quotient)),
                        embed(&division.divisor),
                        qed(context),
                        qed(context),
                        qed(context),
                    ];
                    let above = cited_at(witness, ordered.lt_add_mul, operands);
                    let ceiling =
                        Term::intrinsic(Intrinsic::NatAdd(multiple, division.divisor.clone()));
                    let ceiling = Intrinsic::nat_lt(division.dividend.clone(), ceiling);
                    self.admit(context, ceiling, above, Origin::Definition)?;
                }
            }

            let cases = self
                .read
                .splits
                .iter_mut()
                .flat_map(|split| split.holds.iter_mut().chain(&mut split.fails));
            let common = self.read.common.iter_mut();
            for fact in self.read.facts.iter_mut().chain(common).chain(cases) {
                lift.apply(context, self.classes, fact)?;
            }
            self.read.lifts.push(lift);
        }
    }

    /// What lifting `division`'s remainder out of a fact takes: the remainder's monomial, and what it denotes — `x - d * (x / d)`, the form of `x <= d * (x / d)`. `None` where the remainder does not read as one atom.
    fn lift(
        &mut self,
        context: &mut Context,
        division: &Division,
        witness: Global,
    ) -> Result<Option<Lift>, Error> {
        let carrier = division.carrier;
        let zero = literal(carrier, 0u32);
        let Some(remainder) = self.form_of(context, carrier, &division.remainder(), &zero)? else {
            return Ok(None);
        };
        let [(coefficient, monomial)] = remainder.terms.as_slice() else {
            return Ok(None);
        };
        if *coefficient != Integer::from(1) || !remainder.constant.is_zero() {
            return Ok(None);
        }
        let monomial = monomial.clone();
        let Some(denotes) =
            self.form_of(context, carrier, &division.dividend, &division.multiple())?
        else {
            return Ok(None);
        };
        Ok(Some(Lift {
            carrier,
            remainder: monomial,
            denotes,
            multiple: division.multiple(),
            shift: context.syntax().entailment.ordered_semiring.le_add_mono_l,
            witness,
        }))
    }

    /// Each truncated subtraction `a - b` among the atoms read so far, through the cases its definition makes: `b <= a`, where `b + (a - b) = a`, and `a < b`, where `a - b <= 0`. A case the scope already decides — under a guard, or where conversion decides `b <= a` — is read as facts; otherwise the cases are kept as a split the search opens where it needs one, beside what both of them state — `a - b <= a`, which conversion decides, and `a <= b + (a - b)`, which `le/add_sub` proves — which the search asks before it opens a case ([`Facts::common`]): a bound that does not turn on the case opens no split, where a sum of `n` subtractions would open `2ⁿ` cases. Whether it read one.
    fn subtractions(
        &mut self,
        context: &mut Context,
        target: Option<&Target>,
    ) -> Result<bool, Error> {
        let ordered = context.syntax().entailment.ordered_semiring;
        let Some(witness) = citing(context, ordered.concept(), Carrier::Natural) else {
            return Ok(false);
        };
        if !in_scope(context, &[context.syntax().equality.sym]) {
            return Ok(false);
        }
        let mut pending: Vec<(Term, Term)> = Vec::new();
        for atom in self.atoms(target) {
            if let Subterm::Intrinsic(Intrinsic::NatSub(a, b)) = &**self.views.term(&atom) {
                let operands = (a.clone(), b.clone());
                if !self.subtracted.contains(&operands) && !pending.contains(&operands) {
                    pending.push(operands);
                }
            }
        }

        let read = !pending.is_empty();
        for (a, b) in pending {
            self.subtracted.push((a.clone(), b.clone()));
            let guard = Term::intrinsic(Intrinsic::NatLe(b.clone(), a.clone()));
            match &*reduce_with(context, &guard)? {
                Subterm::Intrinsic(Intrinsic::Bool(true)) => {
                    self.exact(context, witness, &a, &b)?
                }
                Subterm::Intrinsic(Intrinsic::Bool(false)) => {
                    self.truncated(context, witness, &a, &b)?
                }
                _ => {
                    let difference = Term::intrinsic(Intrinsic::NatSub(a.clone(), b.clone()));
                    let within = Intrinsic::NatLe(difference.clone(), a.clone());
                    let raised = Intrinsic::NatLe(
                        a.clone(),
                        Term::intrinsic(Intrinsic::NatAdd(b.clone(), difference)),
                    );
                    let operands = [embed(&a), embed(&b)];
                    let lower = cited_at(witness, ordered.le_add_sub, operands);
                    let both = self.apart(context, |reader, context| {
                        reader.admit(context, within, qed(context), Origin::Definition)?;
                        reader.admit(context, raised, lower, Origin::Definition)
                    })?;
                    self.read.common.extend(both);
                    let holds = self.apart(context, |reader, context| {
                        reader.exact(context, witness, &a, &b)
                    })?;
                    let fails = self.apart(context, |reader, context| {
                        reader.truncated(context, witness, &a, &b)
                    })?;
                    self.open(context, guard, holds, fails)?;
                }
            }
        }
        Ok(read)
    }

    /// The case of `a - b` that does not truncate: `b <= a`, and `b + (a - b) = a` by `sub_cancel`, each proved from `b <= a` by `qed` where the scope decides it.
    fn exact(
        &mut self,
        context: &mut Context,
        witness: Global,
        a: &Term,
        b: &Term,
    ) -> Result<(), Error> {
        let sub_cancel = context.syntax().entailment.ordered_semiring.sub_cancel;
        let qed = qed(context);
        let guard = Intrinsic::NatLe(b.clone(), a.clone());
        self.admit(context, guard, qed.clone(), Origin::Definition)?;
        let operands = [embed(b), embed(a), qed];
        let cancelled = cited_at(witness, sub_cancel, operands);
        let subtracted = Term::intrinsic(Intrinsic::NatSub(a.clone(), b.clone()));
        let summed = Term::intrinsic(Intrinsic::NatAdd(b.clone(), subtracted));
        let origin = Origin::Definition;
        self.equation(context, Carrier::Natural, &summed, a, cancelled, origin)
    }

    /// The case that truncates: `a < b`, by `qed` where the scope decides `b <= a` fails, and `a - b <= 0`, stated of the atom and proved by `a <= b` through `le_of_lt`, which conversion holds to be that very proposition, a bare difference moved across its comparison (`curios_core::LinearViews`'s `moved`).
    fn truncated(
        &mut self,
        context: &mut Context,
        witness: Global,
        a: &Term,
        b: &Term,
    ) -> Result<(), Error> {
        let below = qed(context);
        let guard = Intrinsic::nat_lt(a.clone(), b.clone());
        self.admit(context, guard, below.clone(), Origin::Definition)?;
        let le_of_lt = context.syntax().entailment.ordered_semiring.le_of_lt;
        let operands = [embed(a), embed(b), below];
        let loosened = cited_at(witness, le_of_lt, operands);
        let subtracted = Term::intrinsic(Intrinsic::NatSub(a.clone(), b.clone()));
        let truncation = Intrinsic::NatLe(subtracted, literal(Carrier::Natural, 0u32));
        self.admit(context, truncation, loosened, Origin::Definition)
    }

    /// The split on `guard`, with the facts each of its cases adds: opened, or joined to the split already open on a comparison whose arm decides `guard`, its cases exchanged where that arm decides it false ([`answered_guard`]).
    ///
    /// **Two guards that are one comparison to conversion are one split.** An arm of a split on `a + c <= b + c` decides `a <= b`: the equation the arm records answers every term conversion holds equal to its scrutinee, or to its negation. A second split opened inside it would have a case no value reaches, and there its guard's fact is not `qed`'s to prove, the outer equation answering the inner guard. So a `min` and a `max` over one pair, two over pairs one summand apart, and a truncated subtraction over the same operands share one split, and what the search opens for one it has for all.
    fn open(
        &mut self,
        context: &mut Context,
        guard: Term,
        holds: Vec<Fact>,
        fails: Vec<Fact>,
    ) -> Result<(), Error> {
        let asked = Some(solved(context, &guard)?).filter(|reduced| {
            matches!(&**reduced, Subterm::Intrinsic(operation) if !matches!(operation, Intrinsic::Bool(_)))
        });
        let mut joined = None;
        if let Some(asked) = &asked {
            for (at, split) in self.read.splits.iter().enumerate() {
                let Some(key) = &split.asked else {
                    continue;
                };
                let answer = answered_guard(context, asked, key).map_err(|error| {
                    Error::from_reduce(error, |refusal| {
                        Error::reduce_exhausted(guard.clone(), refusal)
                    })
                })?;
                if let Some(holds_there) = answer {
                    joined = Some((at, holds_there));
                    break;
                }
            }
        }
        match joined {
            Some((at, true)) => {
                self.read.splits[at].holds.extend(holds);
                self.read.splits[at].fails.extend(fails);
            }
            Some((at, false)) => {
                self.read.splits[at].holds.extend(fails);
                self.read.splits[at].fails.extend(holds);
            }
            None => self.read.splits.push(Split {
                guard,
                asked,
                holds,
                fails,
            }),
        }
        Ok(())
    }

    /// The facts `read` admits, kept apart from the scope's: one case of a split, lifted as every fact is.
    fn apart(
        &mut self,
        context: &mut Context,
        read: impl FnOnce(&mut Self, &mut Context) -> Result<(), Error>,
    ) -> Result<Vec<Fact>, Error> {
        let scope = std::mem::take(&mut self.read.facts);
        let result = read(self, context);
        let case = std::mem::replace(&mut self.read.facts, scope);
        result.map(|()| case)
    }

    /// Every atom the facts, their cases and `target` were read over, in the order they were handed out.
    fn atoms(&self, target: Option<&Target>) -> Vec<curios_algebra::Atom> {
        let mut atoms: Vec<curios_algebra::Atom> = Vec::new();
        for form in self.forms(target) {
            for (_, monomial) in &form.terms {
                for atom in monomial.atoms() {
                    if !atoms.contains(atom) {
                        atoms.push(atom.clone());
                    }
                }
            }
        }
        atoms.sort_by_key(|atom| atom.index());
        atoms
    }

    /// The forms of the facts, of every case of every split, and of `target`.
    fn forms<'b>(&'b self, target: Option<&'b Target>) -> impl Iterator<Item = &'b LinearForm> {
        let cases = self
            .read
            .splits
            .iter()
            .flat_map(|split| split.holds.iter().chain(&split.fails));
        self.read
            .facts
            .iter()
            .chain(cases)
            .map(|fact| &fact.form)
            .chain(target.map(|target| &target.form))
    }

    /// The form of `left <= right` at `Nat`, read as [`Reader::admit`] reads a fact's: its operands reduced and the comparison not.
    fn form_of(
        &mut self,
        context: &mut Context,
        carrier: Carrier,
        left: &Term,
        right: &Term,
    ) -> Result<Option<LinearForm>, Error> {
        let (left, right) = (
            self.side(context, carrier, left)?,
            self.side(context, carrier, right)?,
        );
        let read = match carrier {
            Carrier::Integer => Intrinsic::IntLe(left, right),
            _ => Intrinsic::NatLe(left, right),
        };
        Ok(self
            .views
            .read(&read)
            .map(|(_, view)| view.form().clone().aligned(view.relation()).1))
    }

    /// That every monomial over naturals is at least zero — clause 2 of what conversion decides, so `True/qed()` proves it — for every such monomial a fact, a case or the goal was read over: a goal over an atom no fact names still needs that atom's sign.
    fn naturals(&mut self, context: &mut Context, target: Option<&Target>) -> Result<(), Error> {
        let mut monomials: Vec<Monomial> = Vec::new();
        for form in self.forms(target) {
            for (_, monomial) in &form.terms {
                let natural = monomial
                    .atoms()
                    .iter()
                    .all(|atom| form.nonnegative.contains(atom));
                if natural && !monomials.contains(monomial) {
                    monomials.push(monomial.clone());
                }
            }
        }
        for monomial in monomials {
            let term = monomial
                .atoms()
                .iter()
                .map(|atom| self.views.term(atom).clone())
                .reduce(|left, right| Term::intrinsic(Intrinsic::NatMul(left, right)))
                .expect("a monomial stands on an atom");
            let statement = Intrinsic::NatLe(literal(Carrier::Natural, 0u32), term);
            self.admit(context, statement, qed(context), Origin::Natural)?;
        }
        Ok(())
    }

    /// A proof of an empty proposition, which refutes the scope by itself: read as the fact `1 <= 0`, proved by eliminating it with a zero-arm match elaborated against that statement.
    fn refutation(
        &mut self,
        context: &mut Context,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        let statement = Intrinsic::NatLe(
            literal(Carrier::Natural, 1u32),
            literal(Carrier::Natural, 0u32),
        );
        let holds = context.syntax().proof.holds;
        let stated = Lowered::apply(global(holds), [embed(&Term::intrinsic(statement.clone()))]);
        let refuted = eliminate(context, proof);
        let proof = bound(context, stated, refuted);
        self.admit(context, statement, proof, origin)
    }

    /// Admit the fact `proof` proves of `statement`, its operands read reduced — in the fold's normal form, a local definition unfolded, a refined variable read as what its arm refined it to — so its view is the one conversion computes; nothing where `statement` is no `Nat` or `Int` `<` or `<=`.
    ///
    /// The operands are reduced and the comparison is not: a guard's own comparison, and a natural's non-negativity, would reduce to `true` under the arm's refinement and conversion's decision, and a fact decided away is a fact lost. Every remainder lifted so far is lifted out of it, as out of every fact before it.
    fn admit(
        &mut self,
        context: &mut Context,
        statement: Intrinsic,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        let stated = Term::intrinsic(statement.clone());
        let Some((carrier, relation @ (Operation::Less | Operation::AtMost), left, right)) =
            sides(&statement)
        else {
            return Ok(());
        };
        let Some((form, [read_left, read_right])) =
            self.form(context, carrier, relation, &left, &right)?
        else {
            return Ok(());
        };
        // A strict fact is the loose one of its successor, which is the spelling the lemmas take; the stated sides are the proof's, not the reduct's.
        let (left, read_left) = match relation {
            Operation::Less => (successor(carrier, left), successor(carrier, read_left)),
            _ => (left, read_left),
        };
        let mut fact = Fact {
            origin,
            stated,
            carrier,
            left,
            right,
            read: [read_left, read_right],
            form,
            proof,
        };
        for lift in &self.read.lifts {
            lift.apply(context, self.classes, &mut fact)?;
        }
        self.read.facts.push(fact);
        Ok(())
    }

    /// The form of `left ⋈ right` at `carrier`, aligned to `<=`, beside the two operands' readings: its operands read reduced — in the fold's normal form, a local definition unfolded, a refined variable read as what its arm refined it to, an atom as the one conversion holds it one with ([`reading`]), a product of two sums distributed ([`distributed_reading`]) — so its view is the one conversion computes, and each reduct recorded beside the spelling it was read from ([`spell`]). The readings are handed back before their products are distributed, which the step writer does by its own moves. `None` where the view does not read it.
    fn form(
        &mut self,
        context: &mut Context,
        carrier: Carrier,
        relation: Operation,
        left: &Term,
        right: &Term,
    ) -> Result<Option<(LinearForm, [Term; 2])>, Error> {
        spell(context, left, &mut self.read.spelled)?;
        spell(context, right, &mut self.read.spelled)?;
        let read = [
            reading(context, self.classes, left)?,
            reading(context, self.classes, right)?,
        ];
        let compared = comparison_of(
            carrier,
            relation,
            &distributed_reading(context, carrier, &read[0], left)?,
            &distributed_reading(context, carrier, &read[1], right)?,
        );
        // A bare difference is the atom it is, and never moved across ([`LinearViews::read_atomic`]): a proof is summed over the facts as stated, and a difference a fact states bare stands inside the sum, where the view keeps it an atom whatever it did with the fact alone. What is known of the atom is what its cases and `Facts::common` state.
        let Some((_, view)) = self.views.read_atomic(&compared) else {
            return Ok(None);
        };
        let (aligned, form) = view.form().clone().aligned(view.relation());
        Ok((aligned == Operation::AtMost).then_some((form, read)))
    }

    /// One side of a comparison at `carrier` as the view reads it: its reading ([`reading`]) with its products distributed ([`distributed_reading`]).
    fn side(
        &mut self,
        context: &mut Context,
        carrier: Carrier,
        term: &Term,
    ) -> Result<Term, Error> {
        let read = reading(context, self.classes, term)?;
        distributed_reading(context, carrier, &read, term)
    }
}

/// `read`, the reading of `term` at `carrier`, with its products distributed, as conversion's own linear solving reads a side ([`distributed`]).
fn distributed_reading(
    context: &mut Context,
    carrier: Carrier,
    read: &Term,
    term: &Term,
) -> Result<Term, Error> {
    distributed(context, carrier, read.clone()).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(term.clone(), refusal)
        })
    })
}

/// `term` as the view reads it: reduced, the reduct with the metavariables elaboration has solved substituted, and each of its atoms spelled as the first atom read that the elaborator's conversion holds it one with, among `classes`, as a classing asks it (`asked_of_atoms`): nothing committed, and classes an open level or sort stood between joined in groups, whole or not at all. What the reader hands the view, and keeps beside a fact's sides and the goal's for the step writer to spell a sum by ([`Moves`](super::Moves)).
///
/// The view pairs atoms by identity, and which atoms are one is conversion's to say (`documentation/design/arithmetic/a-term-is-one-where-conversion-says-so.md`): a call whose argument one statement writes as a sum and another reads as the successor an arm refined a variable to is one number, and reduction opens neither inside the stuck call. So the atoms of every operand are classed among those read before it, and the operand is handed to the view one spelling to a class, as the conversion chain hands a pair's to its readers. The substitution comes first, as the chain prepares a pair: an operator's witness stands in a signature as the metavariable its resolution solved and in a bound as the witness itself, and a recursive member's slot stands where its name does, which is a spelling and no question. A comparison with no value at the type level is that the two are not known to be one.
fn reading(context: &mut Context, classes: &mut Classes, term: &Term) -> Result<Term, Error> {
    profile!("entailment::reading");
    let solved = solved(context, term)?;
    let classed = atoms_in(context, &solved)
        .and_then(|atoms| {
            classing_among(context, classes, &atoms, |context, asked| {
                Ok(asked_of_atoms(context, asked)
                    .probed()?
                    .unwrap_or(ClassFound::Apart))
            })
        })
        .and_then(|()| classed_in(context, &solved, classes));
    classed.map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(term.clone(), refusal)
        })
    })
}

/// Each leaf of `stated` — what is no intrinsic, walked to through the intrinsics around it — recorded in `spelled` beside its reduct where the two differ, for [`Respelling::write`] to write what is built from the reduct over the leaf.
///
/// A leaf that is an application reducing to an intrinsic, as an operator's call through its concept does, has its explicit arguments spelled in turn: the view reads the reduct's operands, and the step writer applies its moves to each atom among them ([`Moves`](super::Moves)), so an atom inside the reduct is written as the argument it was read from, and never as its own reduct, which may be any size.
fn spell(
    context: &mut Context,
    stated: &Term,
    spelled: &mut Vec<(Term, Term)>,
) -> Result<(), Error> {
    if let Subterm::Intrinsic(intrinsic) = &**stated {
        for operand in intrinsic.operands() {
            spell(context, operand, spelled)?;
        }
        return Ok(());
    }
    let reduct = solved(context, stated)?;
    let opened = matches!(&*reduct, Subterm::Intrinsic(_));
    if reduct != *stated && !spelled.iter().any(|(known, _)| *known == reduct) {
        spelled.push((reduct, stated.clone()));
    }
    if opened && let Subterm::Apply(apply) = &**stated {
        let operands = apply
            .arguments
            .iter()
            .filter(|argument| argument.plicity == Plicity::Explicit);
        for argument in operands {
            recurse(|| spell(context, &argument.term, spelled))?;
        }
    }
    Ok(())
}

/// What each leaf of `stated` stands for as written ([`beneath`]), its own leaves recorded in `named` as [`spell`] records them, so a report names an atom inside a leaf's reduct by the operand its author wrote and not by the body that operand unfolds to. A proof names what the statements in scope state and nothing beneath it: those operands are stated by the definition or the operator a leaf stands for, so they are names for a report alone.
fn name(context: &mut Context, stated: &Term, named: &mut Vec<(Term, Term)>) -> Result<(), Error> {
    if let Subterm::Intrinsic(intrinsic) = &**stated {
        for operand in intrinsic.operands() {
            name(context, operand, named)?;
        }
        return Ok(());
    }
    match beneath(context, stated)? {
        Some(written) => {
            spell(context, &written, named)?;
            name(context, &written, named)
        }
        None => Ok(()),
    }
}

/// What the leaf `stated` stands for as written: a local definition's value, or the layer of the view a call opens to by its heads alone — as an operator written through its concept opens to the operation its witness resolves, `width(s) - width(t)` to the subtraction of `width(s)` and `width(t)`. `None` where it stands for neither, as a call whose body the view reads as an atom does.
fn beneath(context: &mut Context, stated: &Term) -> Result<Option<Term>, Error> {
    if let Subterm::Var(var) = &**stated
        && let Some(name) = var.as_free()
    {
        return Ok(context.var_reduct(name).cloned());
    }
    if let Subterm::Instance(Instance { name, universes }) = &**stated {
        let Some(value) = context.value_at(name, universes).cloned() else {
            return Ok(None);
        };
        return Ok(Some(
            instantiate_universes(&value, universes).map_err(Error::from)?,
        ));
    }
    open_until(context, stated, |term| match &**term {
        Subterm::Intrinsic(intrinsic) if is_node(intrinsic) => Some(term.clone()),
        _ => None,
    })
}

/// The spellings of the comparison `bound` states, opened as a stated bound is: each operand's reduct beside the operand. What a report writes a counterexample's atoms by where the search read the bound by its reduct alone.
pub fn stated_spellings(context: &mut Context, bound: &Term) -> Result<Vec<(Term, Term)>, Error> {
    let mut spelled = Vec::new();
    let Some(decision) = held(context, bound)? else {
        return Ok(spelled);
    };
    if let Some(Opened::Comparison(comparison)) = opened(context, &decision)?
        && let Some((_, _, left, right)) = sides(&comparison)
    {
        spell(context, &left, &mut spelled)?;
        spell(context, &right, &mut spelled)?;
        // A name beneath an operand is the report's alone, and a reading that runs out leaves the operands as stated.
        let _ =
            name(context, &left, &mut spelled).and_then(|()| name(context, &right, &mut spelled));
    }
    Ok(spelled)
}

/// `term` reduced, and the reduct with the metavariables elaboration has solved substituted: an operand's own reduct, before its atoms are classed, which is what [`Respelling::write`] writes the operand in place of.
pub fn solved(context: &mut Context, term: &Term) -> Result<Term, Error> {
    let reduced = reduce_with(context, term)?;
    Ok(zonk_solved_term_metas(context, &reduced))
}

/// The hole's own binders, in scope order, each at its innermost binding: the frames past the base, read as a metavariable born here is. An arm assumes again each local its case re-types, at the case's statement, which is the outer one with the case's solution substituted, so the outer binding states no fact the inner one does not.
pub fn binders(context: &Context) -> Vec<(Free, Term)> {
    context.birth_telescope().iter().cloned().collect()
}

/// What a hypothesis states, each statement beside the proof that inhabits it and where it came from: the hypothesis itself, or the fields of a tuple or a structure, one level down and in their order.
///
/// A local nobody named that stands for a term, as a structure update's base does, states its facts through that term: a statement and where it came from are read by a report, and the term is the one spelling its author has for the local.
pub fn statements(
    context: &mut Context,
    name: &Free,
    type_: &Term,
) -> Result<Vec<Statement>, Error> {
    let subject = subject_of(context, name);
    Ok(
        match fields(context, &Term::free_var(name), &subject, type_)? {
            Some(fields) => fields,
            None => vec![Statement {
                stated: type_.clone(),
                proof: Lowered::free_var(name),
                origin: Origin::Hypothesis(subject.into()),
            }],
        },
    )
}

/// One thing a hypothesis or a field states: the proposition, the proof that inhabits it, and where it came from.
pub struct Statement {
    pub stated: Term,
    pub proof: Lowered,
    pub origin: Origin,
}

/// What `statement` states beside itself: each conjunct of a conjunction its heads open to ([`held`], then [`opened`]), at any depth of `&&`, as a statement of its own, proved by `and/first` or `and/second` over the proof of the whole — so a bound a conjunct states is found by conversion as one a hypothesis states is, at any type. A conjunction only a reduct holds, as a match's arm under a refinement, is opened by nothing here.
pub fn conjuncts(context: &mut Context, statement: &Statement) -> Result<Vec<Statement>, Error> {
    let conjunction = context.syntax().conjunction;
    if !in_scope(context, &[conjunction.first, conjunction.second]) {
        return Ok(Vec::new());
    }
    let mut found = Vec::new();
    let mut open = vec![(statement.stated.clone(), statement.proof.clone())];
    while let Some((stated, proof)) = open.pop() {
        let Some(decision) = held(context, &stated)? else {
            continue;
        };
        let Some(Opened::Conjunction(first, second)) = opened(context, &decision)? else {
            continue;
        };
        for (lemma, conjunct) in [(conjunction.first, &first), (conjunction.second, &second)] {
            let Some(part) = holding(context, &stated, conjunct)? else {
                continue;
            };
            let proof = Lowered::apply(
                global(lemma),
                [embed(&first), embed(&second), proof.clone()],
            );
            found.push(Statement {
                stated: part.clone(),
                proof: proof.clone(),
                origin: statement.origin.clone(),
            });
            open.push((part, proof));
        }
    }
    Ok(found)
}

/// The conjuncts the live guards' true arms state, as [`conjuncts`] reads a statement's: each guard a conjunction opens to is stated as one, `Holds(first && second)` elaborated as a program writes it, over the guard's `qed`, which checks wherever the arm's key answers it. A guard is opened with its own refinement withheld, as [`Reader::guards`] opens one, so its spelling is the key's.
pub fn guard_conjuncts(context: &mut Context) -> Result<Vec<Statement>, Error> {
    let holds = context.syntax().proof.holds;
    let entries = context
        .visible_scrutinee_entries()
        .map(|(name, entry)| (name.depth(), entry.original.clone(), entry.value.clone()))
        .collect::<Vec<_>>();
    let mut found = Vec::new();
    for (frame, written, value) in entries {
        if !matches!(&*value, Subterm::Intrinsic(Intrinsic::Bool(true))) {
            continue;
        }
        let Some(Opened::Conjunction(first, second)) =
            context.with_refinements_withheld_from(frame, |context| opened(context, &written))?
        else {
            continue;
        };
        let conjunction = Term::intrinsic(Intrinsic::BoolAnd(first, second));
        let conjoined = Lowered::apply(global(holds), [embed(&conjunction)]);
        let Some(stated) = stated(context, &conjoined)? else {
            continue;
        };
        let whole = Statement {
            stated,
            proof: qed(context),
            origin: Origin::Guard {
                written: written.into(),
                case: true,
                reduct: conjunction.into(),
            },
        };
        found.extend(conjuncts(context, &whole)?);
    }
    Ok(found)
}

/// The fields of `value`, a tuple or a structure of type `type_`, one level down and in their order, each statement beside the read of `value` that inhabits it and where it came from, `subject` the term a report names `value` by: a hypothesis's, or those of a term a bound names. `None` where `type_` is neither, and no field where the item may not open the structure's representation.
fn fields(
    context: &mut Context,
    value: &Term,
    subject: &Term,
    type_: &Term,
) -> Result<Option<Vec<Statement>>, Error> {
    let reduced = reduce_with(context, type_)?;
    let (telescope, structure) = match &*reduced {
        Subterm::TupleType(TupleType { telescope }) => (telescope.clone(), None),
        Subterm::StructType(StructType {
            name: family,
            universes,
            params,
        }) => {
            let Some(decl) = context.struct_decl(family).cloned() else {
                return Ok(Some(Vec::new()));
            };
            // `elaborate_proj`'s own rule: a proof the procedure writes reaches no field its author could not.
            if context.closed_representation(family, decl.rep_public) {
                return Ok(Some(Vec::new()));
            }
            let arity = decl.universe_context.read_at(&decl.arity, universes)?;
            (
                arity.open(&params.iter().collect::<Vec<_>>()),
                Some(*family),
            )
        }
        _ => return Ok(None),
    };
    // A field is read as a projection written there is elaborated: a tuple's slot, or the structure's.
    let read = |value: Term, index: usize| match structure {
        Some(structure) => Term::proj_struct(value, structure, index),
        None => Term::proj(value, index),
    };
    let mut stated = Vec::with_capacity(telescope.len());
    let mut cursor = telescope.cursor();
    let mut index = 0;
    while let Some(Entry {
        hint: label,
        domain,
        ..
    }) = cursor.entry()
    {
        let label = label.map_or_else(|| index.to_string(), str::to_string);
        stated.push(Statement {
            stated: domain,
            proof: embed(&read(value.clone(), index)),
            origin: Origin::Field(subject.clone().into(), label),
        });
        cursor.advance(read(subject.clone(), index));
        index += 1;
    }
    Ok(Some(stated))
}

/// The applications and the field reads `sides` name, each once: the terms a bound reads beside the hypotheses, whose fields state facts as a hypothesis's do ([`Reader::collect`]). What an operation is over is looked into, and an argument or a read's head is.
fn named(sides: [&Term; 2]) -> Vec<Term> {
    let mut found = Vec::new();
    let mut seen = HashSet::new();
    let mut work = sides.to_vec();
    while let Some(term) = work.pop() {
        match &**term {
            Subterm::Apply(apply) => {
                if seen.insert(term.clone()) {
                    found.push(term.clone());
                    work.extend(apply.params());
                }
            }
            Subterm::Proj(Proj { head, .. }) => {
                if seen.insert(term.clone()) {
                    found.push(term.clone());
                    work.push(head);
                }
            }
            Subterm::Intrinsic(intrinsic) => work.extend(intrinsic.operands()),
            _ => {}
        }
    }
    found
}

/// The term a report names the hypothesis `name` by: the term it stands for where the compiler bound it and wrote no name, and the hypothesis itself otherwise.
fn subject_of(context: &Context, name: &Free) -> Term {
    match (name.hint(), context.var_reduct(name)) {
        (None, Some(value)) => value.clone(),
        _ => Term::free_var(name),
    }
}

/// What the comparisons the scope kept add to `facts`, read where a search over `facts` and their products left an assignment — by a reader of its own over the same atoms and classes, as [`products`] are, and lifted as every fact is. Whether there was one to read.
pub fn disequalities(
    context: &mut Context,
    views: &mut LinearViews,
    classes: &mut Classes,
    facts: &mut Facts,
    target: Option<&Target>,
) -> Result<bool, Error> {
    let kept = std::mem::take(&mut facts.kept);
    if kept.is_empty() {
        return Ok(false);
    }
    let mut reader = Reader::new(views, classes);
    // The splits already read, so a disequality's joins the one open on its comparison, and the lifts, so its facts are lifted as every fact is.
    reader.read.splits = std::mem::take(&mut facts.splits);
    reader.read.lifts = std::mem::take(&mut facts.lifts);
    for kept in kept {
        reader.last(context, kept)?;
    }
    // The monomials these facts were read over need their signs too.
    reader.naturals(context, target)?;
    let read = reader.read;
    facts.splits = read.splits;
    facts.lifts = read.lifts;
    facts.facts.extend(read.facts);
    facts.unread.extend(read.unread);
    facts.spelled.extend(read.spelled);
    Ok(true)
}

/// The goal negated, as the facts a refutation sums: each proved where a split on the goal's own decision came back `false`, which is where `qed` shows what the negation states.
///
/// - `left < right` and `left <= right`: the other order, by `qed`, since conversion holds a comparison's negation one with its dual.
/// - `left != right`, where conversion holds it to be no order: the equation, as its two bounds, by `Eql/Lawful`'s law ([`crossed_through`]) — what `omega` introduces for a `≠` goal.
/// - `left == right`, where conversion holds it to be no order: the disequality, read as every disequality is ([`Reader::distinct`]): the strict bound reduction orders it to, or no fact at all and the split on `left <= right`, put before every other in `facts`.
///
/// Nothing where the lemma a negation is proved by is not in scope.
pub fn negated(
    context: &mut Context,
    views: &mut LinearViews,
    classes: &mut Classes,
    target: &Target,
    facts: &mut Facts,
) -> Result<Vec<Fact>, Error> {
    let (carrier, left, right) = (target.carrier, &target.left, &target.right);
    let qed = qed(context);
    let mut reader = Reader::new(views, classes);
    // The lifts, so the negation is lifted as every fact is, and the splits, so an equality's joins the one open on its comparison.
    reader.read.lifts = std::mem::take(&mut facts.lifts);
    reader.read.splits = std::mem::take(&mut facts.splits);
    let open = reader.read.splits.len();
    match target.relation {
        Operation::Less | Operation::AtMost => {
            let failed = match &*target.decision {
                Subterm::Intrinsic(decision) => of_failed(context, decision),
                _ => None,
            };
            let bound = dual(carrier, target.relation, left, right);
            reader.admit(context, bound, failed.unwrap_or(qed), Origin::Negated)?;
        }
        Operation::Unequal if let Some(lawful) = crossing(context, carrier) => {
            let equation = crossed_through(context, lawful, left, right, qed);
            reader.equation(context, carrier, left, right, equation, Origin::Negated)?;
        }
        Operation::Equal => {
            let kept = Kept {
                carrier,
                left: left.clone(),
                right: right.clone(),
                apart: true,
                proof: qed,
                stated: target.decision.clone(),
                origin: Origin::Negated,
            };
            reader.distinct(context, kept)?;
        }
        _ => {}
    }
    let mut read = reader.read;
    // The goal's own split is the first the search opens: an equality is proved in its two cases, and no other split need open to reach them.
    if read.splits.len() > open {
        read.splits.rotate_right(1);
    }
    facts.lifts = read.lifts;
    facts.splits = read.splits;
    Ok(read.facts)
}

/// The product of each pair of `facts` and the negated goal, through `OrderedSemiring/le_mul`: `a <= b` and `c <= d` give `a * d + b * c <= a * c + b * d`, read as every fact is — the products Mathlib's `nlinarith` adds before its linear search, each a fact whose monomials that search reads as unknowns.
///
/// A natural's sign is a factor only over one atom, and never beside another natural's, whose product conversion decides; a pair at two carriers is taken at `Int`, the `Nat` factor's sides widened as a sum's are. A pair whose `le/mul` is not in scope is left out.
pub fn products(
    context: &mut Context,
    views: &mut LinearViews,
    classes: &mut Classes,
    facts: &Facts,
    negated: &[Fact],
) -> Result<Vec<Fact>, Error> {
    let factors = facts.factors(negated);
    let mut reader = Reader::new(views, classes);
    for (index, first) in factors.iter().enumerate() {
        for second in &factors[index + 1..] {
            product(context, &mut reader, first, second)?;
        }
    }
    Ok(reader.read.facts)
}

/// The products of each case's own facts with the factors [`products`] multiplies and with one another, added to that case: a fact a split opens — the disequality an equality goal is refuted through among them — is multiplied where it holds, as the negated goal of an order is. Whether any case gained one.
pub fn case_products(
    context: &mut Context,
    views: &mut LinearViews,
    classes: &mut Classes,
    facts: &mut Facts,
    negated: &[Fact],
) -> Result<bool, Error> {
    let factors = facts
        .factors(negated)
        .into_iter()
        .cloned()
        .collect::<Vec<_>>();
    let mut gained = false;
    for split in &mut facts.splits {
        for case in [&mut split.holds, &mut split.fails] {
            let own = case.clone();
            let mut reader = Reader::new(views, classes);
            for (index, first) in own.iter().enumerate() {
                for second in factors.iter().chain(&own[index + 1..]) {
                    product(context, &mut reader, first, second)?;
                }
            }
            gained |= !reader.read.facts.is_empty();
            case.extend(reader.read.facts);
        }
    }
    Ok(gained)
}

impl Facts {
    /// What [`products`] multiplies: the facts and the negated goal, a natural's sign only over one atom.
    fn factors<'f>(&'f self, negated: &'f [Fact]) -> Vec<&'f Fact> {
        self.facts
            .iter()
            .chain(negated)
            .filter(|fact| {
                fact.origin != Origin::Natural
                    || fact
                        .form
                        .terms
                        .iter()
                        .all(|(_, monomial)| monomial.atoms().len() == 1)
            })
            .collect()
    }
}

/// The product of `first` and `second` through `le_mul`, admitted by `reader`; nothing for two naturals' signs, or where the law's concept is not in scope.
fn product(
    context: &mut Context,
    reader: &mut Reader<'_>,
    first: &Fact,
    second: &Fact,
) -> Result<(), Error> {
    if first.origin == Origin::Natural && second.origin == Origin::Natural {
        return Ok(());
    }
    let carrier = match (first.carrier, second.carrier) {
        (Carrier::Natural, Carrier::Natural) => Carrier::Natural,
        _ => Carrier::Integer,
    };
    let ordered = context.syntax().entailment.ordered_semiring;
    let Some(witness) = citing(context, ordered.concept(), carrier) else {
        return Ok(());
    };
    let ((a, b), (c, d)) = (first.sides_at(carrier), second.sides_at(carrier));
    let arguments = [
        (Plicity::Implicit, embed(&a)),
        (Plicity::Implicit, embed(&b)),
        (Plicity::Implicit, embed(&c)),
        (Plicity::Implicit, embed(&d)),
        (Plicity::Explicit, first.proof.clone()),
        (Plicity::Explicit, second.proof.clone()),
    ];
    let proof = cited(witness, ordered.le_mul, arguments);
    let times = |left: &Term, right: &Term| multiply(carrier, left.clone(), right.clone());
    let statement = comparison_of(
        carrier,
        Operation::AtMost,
        &add(carrier, times(&a, &d), times(&b, &c)),
        &add(carrier, times(&a, &c), times(&b, &d)),
    );
    let origin = Origin::Product(
        Box::new(first.origin.clone()),
        Box::new(second.origin.clone()),
    );
    reader.admit(context, statement, proof, origin)
}

/// A quotient or a remainder, at `Nat` or at `Int`, in any spelling Core reads one in ([`Intrinsic::division`]): its dividend, its divisor, and its quotient and remainder as the facts hold them — an `Int` remainder widened — beside the natural the remainder is, written with the program's proof that the divisor is not zero where the spelling carries one, so they are the atoms the program wrote.
#[derive(Clone, PartialEq)]
struct Division {
    carrier: Carrier,
    dividend: Term,
    divisor: Term,
    quotient: Term,
    remainder: Term,
    /// The remainder as the natural `Nat/rem` or `Int/rem` answers.
    natural: Term,
}

impl Division {
    /// The division `term` is, where it is one by anything but the literal zero, whose proof of being nonzero only a contradiction in scope could hold; a widened `Int/rem` is read through its widening. A right shift by `k` and a mask of `k` bits divide by a power of two, which is positive at every `k`, so `qed` proves it nonzero.
    fn of(term: &Term, qed: &Term) -> Option<Self> {
        let (read, widened) = match &**term {
            Subterm::Intrinsic(Intrinsic::NatToInt(natural)) => (natural, true),
            _ => (term, false),
        };
        let Subterm::Intrinsic(intrinsic) = &**read else {
            return None;
        };
        let division = intrinsic.division()?;
        let carrier = division.carrier();
        // A widening holds a remainder at `Int` only as `Int/rem` answers one, a natural; a mask answers it widened already.
        if widened
            != (carrier == Carrier::Integer
                && division.half() == Half::Remainder
                && !division.widened())
        {
            return None;
        }
        let divisor = division.divisor();
        let non_zero = match &division {
            curios_core::Division::Proved { non_zero, .. } => {
                let zero = match &*divisor {
                    Subterm::Intrinsic(Intrinsic::Nat(literal)) => {
                        literal.to_natural().is_some_and(|value| value.is_zero())
                    }
                    Subterm::Intrinsic(Intrinsic::Int(literal)) => literal.is_zero(),
                    _ => false,
                };
                if zero {
                    return None;
                }
                non_zero.clone()
            }
            _ => qed.clone(),
        };
        let dividend = division.dividend().clone();
        let natural = Term::intrinsic(match carrier {
            Carrier::Integer => Intrinsic::IntRem {
                dividend: dividend.clone(),
                divisor: divisor.clone(),
                non_zero,
            },
            _ => Intrinsic::NatRem {
                dividend: dividend.clone(),
                divisor: divisor.clone(),
                non_zero,
            },
        });
        let held = match carrier {
            Carrier::Integer => Term::intrinsic(Intrinsic::NatToInt(natural.clone())),
            _ => natural.clone(),
        };
        let (quotient, remainder) = match division.half() {
            Half::Quotient => (read.clone(), held),
            Half::Remainder => (division.quotient(), term.clone()),
        };
        Some(Division {
            carrier,
            dividend,
            divisor,
            quotient,
            remainder,
            natural,
        })
    }

    fn quotient(&self) -> Term {
        self.quotient.clone()
    }

    fn remainder(&self) -> Term {
        self.remainder.clone()
    }

    /// `d * (x / d)`, which conversion reads beside `x % d` as `x`.
    fn multiple(&self) -> Term {
        Term::intrinsic(match self.carrier {
            Carrier::Integer => Intrinsic::IntMul(self.divisor.clone(), self.quotient()),
            _ => Intrinsic::NatMul(self.divisor.clone(), self.quotient()),
        })
    }

    /// The divisor's magnitude as a literal of the division's carrier, where the divisor is a literal: what an `Int` remainder is below, conversion deciding that bound at a literal divisor alone.
    fn magnitude(&self) -> Option<Term> {
        match &*self.divisor {
            Subterm::Intrinsic(Intrinsic::Int(value)) => Some(Term::intrinsic(Intrinsic::Int(
                Integer::from(value.magnitude()),
            ))),
            _ => None,
        }
    }
}

/// A remainder lifted out of the facts: a fact over it is raised by a multiple of its quotient's multiple on both sides, which conversion reads as a fact over the dividend, and its form has the remainder replaced by what it denotes.
#[derive(Clone)]
pub struct Lift {
    carrier: Carrier,
    remainder: Monomial,
    /// `x - d * (x / d)`.
    denotes: LinearForm,
    /// `d * (x / d)`.
    multiple: Term,
    /// `le_add_mono_l`, cited through `witness`.
    shift: ConceptField,
    /// The order's witness at the carrier.
    witness: Global,
}

impl Lift {
    /// The remainder's coefficient in `form`, where it has one.
    fn coefficient(&self, form: &LinearForm) -> Option<Integer> {
        form.terms
            .iter()
            .find(|(_, monomial)| *monomial == self.remainder)
            .map(|(coefficient, _)| coefficient.clone())
    }

    /// `fact` raised by `c * d * (x / d)` on both sides, `c` the remainder's coefficient in it, through `le_add_mono_l` at the division's carrier: the remainder's `c` copies then stand beside as many multiples, which conversion reads as `c * x`, and so do its sides' readings, which are read again ([`reading`]). A fact of the other carrier holds no atom of this one and is left as it is.
    fn apply(
        &self,
        context: &mut Context,
        classes: &mut Classes,
        fact: &mut Fact,
    ) -> Result<(), Error> {
        let Some(coefficient) = self.coefficient(&fact.form) else {
            return Ok(());
        };
        if fact.carrier != self.carrier {
            return Ok(());
        }
        // The remainder stands on one side `|c|` times, and only as many multiples beside it recombine to the dividend, whichever side that is.
        let copies = coefficient.magnitude();
        let raise = match self.carrier {
            _ if copies == Natural::from(1u32) => self.multiple.clone(),
            carrier => Term::intrinsic(match carrier {
                Carrier::Integer => {
                    Intrinsic::IntMul(literal(Carrier::Integer, copies), self.multiple.clone())
                }
                _ => Intrinsic::NatMul(literal(Carrier::Natural, copies), self.multiple.clone()),
            }),
        };
        let added = |left: Term, right: Term| match self.carrier {
            Carrier::Integer => Term::intrinsic(Intrinsic::IntAdd(left, right)),
            _ => Term::intrinsic(Intrinsic::NatAdd(left, right)),
        };
        let arguments = [
            (Plicity::Explicit, embed(&raise)),
            (Plicity::Implicit, embed(&fact.left)),
            (Plicity::Implicit, embed(&fact.right)),
            (Plicity::Explicit, fact.proof.clone()),
        ];
        fact.proof = cited(self.witness, self.shift, arguments);
        fact.left = added(raise.clone(), fact.left.clone());
        fact.right = added(raise, fact.right.clone());
        fact.read = [
            reading(context, classes, &fact.left)?,
            reading(context, classes, &fact.right)?,
        ];
        fact.form = self.substituted(&fact.form, &coefficient);
        Ok(())
    }

    /// `form` with its `coefficient · remainder` replaced by `coefficient · (x - d * (x / d))`.
    fn substituted(&self, form: &LinearForm, coefficient: &Integer) -> LinearForm {
        let mut terms = form
            .terms
            .iter()
            .filter(|(_, monomial)| *monomial != self.remainder)
            .cloned()
            .collect::<Vec<_>>();
        for (scale, monomial) in &self.denotes.terms {
            let scaled = scale.clone() * coefficient.clone();
            match terms.iter_mut().find(|(_, known)| known == monomial) {
                Some((sum, _)) => *sum = sum.clone() + scaled,
                None => terms.push((scaled, monomial.clone())),
            }
        }
        terms.retain(|(coefficient, _)| !coefficient.is_zero());
        let mut nonnegative = form.nonnegative.clone();
        for atom in &self.denotes.nonnegative {
            if !nonnegative.contains(atom) {
                nonnegative.push(atom.clone());
            }
        }
        LinearForm {
            constant: form.constant.clone() + self.denotes.constant.clone() * coefficient.clone(),
            terms,
            nonnegative,
        }
    }
}

/// What a statement names once its heads are opened.
enum Opened {
    /// A comparison the fragment reads, over its operands as stated.
    Comparison(Intrinsic),
    /// A conjunction, its conjuncts as stated.
    Conjunction(Term, Term),
}

/// `stated` opened a layer at a time by its heads alone, as a guard's resolved spelling is, until it is a comparison or a conjunction: `None` where it becomes none of them. No operand is reduced, so what it names is spelled as the statement spells it — as an arm's key spells a guard.
fn opened(context: &mut Context, stated: &Term) -> Result<Option<Opened>, Error> {
    open_until(context, stated, |term| match &**term {
        Subterm::Intrinsic(Intrinsic::BoolAnd(first, second)) => {
            Some(Some(Opened::Conjunction(first.clone(), second.clone())))
        }
        Subterm::Intrinsic(comparison) if sides(comparison).is_some() => {
            Some(Some(Opened::Comparison(comparison.clone())))
        }
        _ => None,
    })
    .map(Option::flatten)
}

/// The decision `stated` holds, opened by its heads to `Holds(decision)` — a named proposition standing for one, to the `i < n` it was written as — or `None` where opening reaches no `Holds`.
pub fn held(context: &mut Context, stated: &Term) -> Result<Option<Term>, Error> {
    let holds = Global::Authored(context.syntax().proof.holds.qualifier());
    open_until(context, stated, |term| match &**term {
        Subterm::Apply(Apply { head, arguments }) if names(head, holds) => {
            match arguments.as_slice() {
                [decision] => Some(decision.term.clone()),
                _ => None,
            }
        }
        _ => None,
    })
}

/// `Holds(decision)` at the instance of `Holds` `stated` opens to, so a part of the decision `stated` holds is stated as `stated` is; `None` where opening reaches no `Holds`.
pub fn holding(
    context: &mut Context,
    stated: &Term,
    decision: &Term,
) -> Result<Option<Term>, Error> {
    let holds = Global::Authored(context.syntax().proof.holds.qualifier());
    open_until(context, stated, |term| match &**term {
        Subterm::Apply(Apply { head, arguments }) if names(head, holds) && arguments.len() == 1 => {
            Some(Term::apply(head.clone(), [decision.clone()]))
        }
        _ => None,
    })
}

/// The two conjuncts of `decision`, where it is a conjunction: as its spelling states them where opening its heads reaches one, and as its reduct does otherwise, as a `Bool` function unfolding to one is.
pub fn conjunction(context: &mut Context, decision: &Term) -> Result<Option<(Term, Term)>, Error> {
    if let Some(Opened::Conjunction(first, second)) = opened(context, decision)? {
        return Ok(Some((first, second)));
    }
    Ok(match &*reduce_with(context, decision)? {
        Subterm::Intrinsic(Intrinsic::BoolAnd(first, second)) => {
            Some((first.clone(), second.clone()))
        }
        _ => None,
    })
}

/// A decision that is a disjunction, as the tree of its sides its `||`s make, each side as the disjunction's spelling states it.
pub enum Disjunction {
    Side(Term),
    Or {
        whole: Term,
        left: Box<Disjunction>,
        right: Box<Disjunction>,
    },
}

impl Disjunction {
    /// The decision this part of the tree is.
    pub fn decision(&self) -> &Term {
        match self {
            Disjunction::Side(side) => side,
            Disjunction::Or { whole, .. } => whole,
        }
    }

    /// The sides, left to right.
    pub fn sides(&self) -> Vec<&Term> {
        match self {
            Disjunction::Side(side) => vec![side],
            Disjunction::Or { left, right, .. } => {
                let mut sides = left.sides();
                sides.extend(right.sides());
                sides
            }
        }
    }
}

/// `decision` as the tree of its sides, where it is a disjunction: opened by its heads to a `||` and otherwise read reduced, as [`conjunction`] reads a conjunction, each side read the same way in turn.
pub fn disjunction(context: &mut Context, decision: &Term) -> Result<Option<Disjunction>, Error> {
    let opened = open_until(context, decision, |term| match &**term {
        Subterm::Intrinsic(Intrinsic::BoolOr(left, right)) => Some((left.clone(), right.clone())),
        _ => None,
    })?;
    let parts = match opened {
        Some(parts) => Some(parts),
        None => match &*reduce_with(context, decision)? {
            Subterm::Intrinsic(Intrinsic::BoolOr(left, right)) => {
                Some((left.clone(), right.clone()))
            }
            _ => None,
        },
    };
    let Some((left, right)) = parts else {
        return Ok(None);
    };
    let side = |context: &mut Context, side: Term| -> Result<Disjunction, Error> {
        Ok(match recurse(|| disjunction(context, &side))? {
            Some(tree) => tree,
            None => Disjunction::Side(side),
        })
    };
    Ok(Some(Disjunction::Or {
        whole: decision.clone(),
        left: Box::new(side(context, left)?),
        right: Box::new(side(context, right)?),
    }))
}

/// Whether `head` is `name` at any instance, as an elaborated statement writes a declaration.
fn names(head: &Term, name: Global) -> bool {
    matches!(&**head, Subterm::Instance(instance) if instance.name == name)
}

/// What `found` answers of `term` or of the first layer opening its heads reaches that it answers of, or `None` where opening stops first. Bounded as the resolved spelling is: each step opens one application layer.
fn open_until<T>(
    context: &mut Context,
    term: &Term,
    found: impl Fn(&Term) -> Option<T>,
) -> Result<Option<T>, Error> {
    let mut current = term.clone();
    for _ in 0..RESOLVED_SPELLING_LAYERS {
        if let Some(answer) = found(&current) {
            return Ok(Some(answer));
        }
        match open_layer(context, &current)? {
            Some(layer) => current = layer,
            None => return Ok(None),
        }
    }
    Ok(None)
}

/// `match head | true => true_case | false => false_case end`, its goal a hole, as a written `_` opens to, so elaboration checks each arm against the expected type with `head` refined.
pub fn split(
    context: &mut Context,
    head: &Term,
    false_case: Lowered,
    true_case: Lowered,
) -> Lowered {
    let goal = Lowered::hole(context.mint_metavar());
    Lowered::bool_match(embed(head), goal, false_case, true_case)
}

/// `match refuted end`: a proof whose type reduces to an empty proposition, eliminated in the place of whatever is expected.
pub fn eliminate(context: &mut Context, refuted: Lowered) -> Lowered {
    let goal = Lowered::hole(context.mint_metavar());
    let cases = Vec::<(curios_core::Atom, Vec<(Plicity, Free)>, Lowered)>::new();
    let empty = Global::Authored(context.syntax().proof.false_type.qualifier());
    Lowered::induct_match_marked(empty, refuted, goal, cases, None)
}

/// `let x: statement = body; x`: `body` elaborated against `statement` rather than against whatever position it is put in.
fn bound(context: &mut Context, statement: Lowered, body: Lowered) -> Lowered {
    let binder = context.fresh(None);
    Lowered::let_(&binder, statement, body, Lowered::free_var(&binder))
}

/// A comparison's carrier, relation and operands, for the four the fragment reads, a strict order among them as the `a + 1 <= b` it is spelled as, and for `Bool/not` of one as it unfolds, `Bool/xor(c, true)`, read as the comparison true exactly when `c` is false ([`Operation::negation`]): `Bool/not(a < b)` is `b <= a`, and `Bool/not(a == b)` is `a != b`, which is how `!=` is spelled. Conversion holds the two one proposition, so a proof of either is a proof of the other, and a negation is read wherever its comparison is — a fact, a guard, the goal and a side of a disjunction. One negation is read here and no more: `Bool/not(Bool/not(c))` is `c` by a law of `Bool`'s, which neither checker takes, so a decision negated twice and a negation's false arm are read as `c` by a split the proof writes ([`undone`]).
///
/// Read off the term as it stands and reduced no further: under a guard's own arm the comparison inside reduces to the case the arm decides.
fn sides(comparison: &Intrinsic) -> Option<(Carrier, Operation, Term, Term)> {
    let (comparison, negated) = match negation_of(comparison) {
        Some(negated) => match &**negated {
            Subterm::Intrinsic(negated) => (negated, true),
            _ => return None,
        },
        None => (comparison, false),
    };
    let (carrier, relation, left, right) = match comparison {
        Intrinsic::NatLe(left, right) => (Carrier::Natural, Operation::AtMost, left, right),
        Intrinsic::NatEql(left, right) => (Carrier::Natural, Operation::Equal, left, right),
        Intrinsic::IntLe(left, right) => (Carrier::Integer, Operation::AtMost, left, right),
        Intrinsic::IntEql(left, right) => (Carrier::Integer, Operation::Equal, left, right),
        _ => return None,
    };
    let (left, right) = (left.clone(), right.clone());
    if !negated {
        return Some((carrier, relation, left, right));
    }
    match relation.negation(carrier)? {
        (relation, true) => Some((carrier, relation, right, left)),
        (relation, false) => Some((carrier, relation, left, right)),
    }
}

/// `proof` of `Bool/not(Bool/not(negated))` as a proof of `negated`, by the split that proves it of every decision, `(b, h) => match b | true => True/qed() | false => h end` applied to `negated` and `proof`: where `b` is `true` nothing is asked, and where it is `false` the hypothesis is a proof of `False`, each by `not`'s own steps, so no law of the library's is cited.
///
/// **Over a variable, never on `negated` itself.** A negation's false arm reads `Bool/not(negated)` as `false` by the arm's equation wherever it is spelled, so inside a split on `negated` the arm's `qed` would still state `True` in the case `negated` is `false`, which no value reaches and nothing would prove.
fn undone(context: &mut Context, negated: &Term, proof: Lowered) -> Lowered {
    let holds = global(context.syntax().proof.holds);
    let decision = context.fresh(None);
    let hypothesis = context.fresh(None);
    let not = |operand: Lowered| {
        Lowered::intrinsic(Intrinsic::BoolXor(
            operand,
            Lowered::intrinsic(Intrinsic::Bool(true)),
        ))
    };
    let twice = Lowered::apply(holds.clone(), [not(not(Lowered::free_var(&decision)))]);
    let once = Lowered::apply(holds, [Lowered::free_var(&decision)]);
    let cases = Lowered::bool_match(
        Lowered::free_var(&decision),
        Lowered::hole(context.mint_metavar()),
        Lowered::free_var(&hypothesis),
        qed(context),
    );
    let body = bound(context, once, cases);
    Lowered::apply(
        Lowered::func(
            [
                (decision, Lowered::intrinsic(Intrinsic::BoolType)),
                (hypothesis, twice),
            ],
            body,
        ),
        [embed(negated), proof],
    )
}

/// The comparison `decision` is `Bool/not` of, as it unfolds, `xor(c, true)`: `c`, or `None` where `decision` is no such negation.
fn negation_of(decision: &Intrinsic) -> Option<&Term> {
    match decision {
        Intrinsic::BoolXor(negated, flag) if flag.as_bool() == Some(true) => Some(negated),
        _ => None,
    }
}

/// The proof of its dual ([`dual`]) a `<=` that came back `false` gives: `r + 1 <= l` from `l <= r`, by the order's `le_of_not` over `qed`, which the arm's refinement makes a proof of `Bool/not(l <= r)`, where `comparison` is a `<=` as it stands and the lemma is in scope. The dual of a strict `a < b`, which is `a + 1 <= b`, is `b <= a`, which conversion holds one with the `b + 1 <= a + 1` the lemma states, so a fact is stated as its reader writes it.
fn of_failed(context: &mut Context, comparison: &Intrinsic) -> Option<Lowered> {
    let (carrier, left, right) = match comparison {
        Intrinsic::NatLe(left, right) => (Carrier::Natural, left, right),
        Intrinsic::IntLe(left, right) => (Carrier::Integer, left, right),
        _ => return None,
    };
    let ordered = context.syntax().entailment.ordered_semiring;
    let witness = citing(context, ordered.concept(), carrier)?;
    let operands = [embed(left), embed(right), qed(context)];
    Some(cited_at(witness, ordered.le_of_not, operands))
}

/// The other order of `left ⋈ right`, `⋈` being `<` or `<=`: what the comparison coming back `false` states.
fn dual(carrier: Carrier, relation: Operation, left: &Term, right: &Term) -> Intrinsic {
    match relation {
        Operation::Less => comparison_of(carrier, Operation::AtMost, right, left),
        _ => comparison_of(carrier, Operation::Less, right, left),
    }
}

/// `left ⋈ right` at `carrier`, `⋈` being `<`, `==` or `!=`, and `<=` otherwise.
fn comparison_of(carrier: Carrier, relation: Operation, left: &Term, right: &Term) -> Intrinsic {
    let (left, right) = (left.clone(), right.clone());
    match (carrier, relation) {
        (Carrier::Natural, Operation::Less) => Intrinsic::nat_lt(left, right),
        (Carrier::Natural, Operation::Equal) => Intrinsic::NatEql(left, right),
        (Carrier::Natural, Operation::Unequal) => Intrinsic::NatEql(left, right).negated(),
        (Carrier::Natural, _) => Intrinsic::NatLe(left, right),
        (_, Operation::Less) => Intrinsic::int_lt(left, right),
        (_, Operation::Equal) => Intrinsic::IntEql(left, right),
        (_, Operation::Unequal) => Intrinsic::IntEql(left, right).negated(),
        _ => Intrinsic::IntLe(left, right),
    }
}

/// The literal `term` lies at most at, `above`, or at least at otherwise, read off its `min` and `max` tree at `carrier` alone: a literal is its own, a node whose two operands each have one is its operation over the two, as both operations are monotone, and a `min` from above, or a `max` from below, is any one operand's. `None` where a leaf it needs is no literal.
fn literal_bound(carrier: Carrier, term: &Term, above: bool) -> Option<Integer> {
    let literal = match (carrier, &**term) {
        (Carrier::Natural, Subterm::Intrinsic(Intrinsic::Nat(value))) => {
            value.to_natural().map(Integer::from)
        }
        (Carrier::Integer, Subterm::Intrinsic(Intrinsic::Int(value))) => Some(value.clone()),
        _ => None,
    };
    if literal.is_some() {
        return literal;
    }
    let (lattice, [left, right]) = [Lattice::Meet, Lattice::Join]
        .into_iter()
        .find_map(|lattice| Some((lattice, Extremum { carrier, lattice }.operands(term)?)))?;
    let left = recurse(|| literal_bound(carrier, &left, above));
    let right = recurse(|| literal_bound(carrier, &right, above));
    match (left, right) {
        (Some(left), Some(right)) => Some(match lattice {
            Lattice::Meet => left.min(right),
            Lattice::Join => left.max(right),
        }),
        (Some(one), None) | (None, Some(one)) if (lattice == Lattice::Meet) == above => Some(one),
        _ => None,
    }
}

/// `term + 1` at `carrier`.
fn successor(carrier: Carrier, term: Term) -> Term {
    add(carrier, term, literal(carrier, 1u32))
}

/// `left + right` at `carrier`.
pub fn add(carrier: Carrier, left: Term, right: Term) -> Term {
    Term::intrinsic(match carrier {
        Carrier::Natural => Intrinsic::NatAdd(left, right),
        _ => Intrinsic::IntAdd(left, right),
    })
}

/// `left * right` at `carrier`.
pub fn multiply(carrier: Carrier, left: Term, right: Term) -> Term {
    Term::intrinsic(match carrier {
        Carrier::Natural => Intrinsic::NatMul(left, right),
        _ => Intrinsic::IntMul(left, right),
    })
}

/// The literal `value` at `carrier`.
pub fn literal(carrier: Carrier, value: impl Into<Natural>) -> Term {
    let value = value.into();
    Term::intrinsic(match carrier {
        Carrier::Natural => Intrinsic::Nat(Nat::new(value)),
        _ => Intrinsic::Int(Integer::from(value)),
    })
}

fn carrier_type(carrier: Carrier) -> Term {
    Term::intrinsic(match carrier {
        Carrier::Natural => Intrinsic::NatType,
        _ => Intrinsic::IntType,
    })
}

fn carrier_of(type_: &Term) -> Option<Carrier> {
    match &**type_ {
        Subterm::Intrinsic(Intrinsic::NatType) => Some(Carrier::Natural),
        Subterm::Intrinsic(Intrinsic::IntType) => Some(Carrier::Integer),
        _ => None,
    }
}

/// The witness a law of `concept` is cited through at `carrier` ([`cited`]): the one the table holds of the concept there, where a proof form may write it. The concept is asked first, so inside `/std` an item compiled before the vocabulary asks nothing of the table and waits for no witness. `None` is the form's miss, as a name out of scope is: the form is not written.
pub fn citing(context: &Context, concept: SyntaxName, carrier: Carrier) -> Option<Global> {
    if !in_scope(context, &[concept]) {
        return None;
    }
    let head = match carrier {
        Carrier::Natural => HeadKey::Nat,
        _ => HeadKey::Int,
    };
    let concept = Global::Authored(concept.qualifier());
    let key = WitnessKey::from([head]);
    let Some(witness) = context.witness(&concept, &key) else {
        // No entry is no answer while the unit declares a witness at the key it has not elaborated: the attempt needs it and is void, as where resolution asks the table.
        context.witness_unfinished(&concept, &key);
        return None;
    };
    context
        .proof_may_apply(&witness.name)
        .then_some(witness.name)
}

/// The witness an equality a carrier's own `==` decides is crossed through ([`crossed_through`]): `Eql/Lawful`'s at `carrier`.
fn crossing(context: &Context, carrier: Carrier) -> Option<Global> {
    citing(context, context.syntax().eql.lawful.eq.concept, carrier)
}

/// The equation `left = right` from `proof` that their carrier's own `==` holds of them: `Eql/Lawful`'s law, cited through `lawful`, its witness at the carrier ([`crossing`]).
fn crossed_through(
    context: &Context,
    lawful: Global,
    left: &Term,
    right: &Term,
    proof: Lowered,
) -> Lowered {
    let law = context.syntax().eql.lawful.eq;
    cited_at(lawful, law, [embed(left), embed(right), proof])
}

/// `witness.field(arguments…)`: the law `field` states, cited through `witness`, the witness of the law's concept the table holds at the carrier the law is cited at ([`citing`]). A citation is the field read off that witness, which is what a method's call is elaborated to where resolution fills its slots from the table. The procedure's facts are over the carrier's own operations, the dictionaries that witness is declared at, so no `use` member in scope answers for one of them, and a citation leaves nothing to resolve.
pub fn cited(
    witness: Global,
    field: ConceptField,
    arguments: impl IntoIterator<Item = (Plicity, Lowered)>,
) -> Lowered {
    Lowered::apply_marked(
        Lowered::proj_label(Lowered::written(witness), field.field),
        arguments,
    )
}

/// [`cited`] at `operands`, each of them written plain.
pub fn cited_at(
    witness: Global,
    field: ConceptField,
    operands: impl IntoIterator<Item = Lowered>,
) -> Lowered {
    let arguments = operands
        .into_iter()
        .map(|operand| (Plicity::Explicit, operand));
    cited(witness, field, arguments)
}

/// `True/qed()`.
pub fn qed(context: &Context) -> Lowered {
    Lowered::apply(
        global(context.syntax().proof.true_qed),
        Vec::<Lowered>::new(),
    )
}
