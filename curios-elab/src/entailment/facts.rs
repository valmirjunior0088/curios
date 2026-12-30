//! The facts a bound may be proved from, and the goal it states: what the hole's scope says about `Nat` and `Int` comparisons, each read as a polynomial over atoms ([`Atoms::read`]) and paired with a term that proves it.
//!
//! **Where a fact comes from.**
//!
//! - A hypothesis in scope whose type reduces to a decided comparison, a conjunction of comparisons — the match `&&` unfolds to, whatever declares it ([`conjoins`]), and any `Bool` function unfolding to one as `in_range` and `Char/is_ascii_upper` do — or an equation at `Nat` or `Int`; one negating a decision twice is the decision, by the split that proves it of every decision ([`undone`]).
//! - A proof field of a tuple- or struct-typed hypothesis, one level down, where the item may open the representation: `v.counted`, `hi.ok`.
//! - A proof field of a tuple- or struct-typed application or field read the bound's own sides name, read as a hypothesis's is: `List/get(frame.list, y).counted`, so a bound holds of a call written in place as it does of one a `let` names.
//! - A hypothesis or a field whose statement the arm's refinements reduce to an empty proposition — `in_range(n, 128, 191)` where a guard holds `n <= 127` — which refutes the scope by itself: read as `1 <= 0`, proved by its own zero-arm match.
//! - A guard of an arm the hole sits in — the arm's at insertion, and at a retry the ones the hole was born under: a comparison scrutinee with the case it took, a negated one's false arm as what it negates, by the same split, an `==` scrutinee's true arm, a disjunction's false arm, each side failing, and a conjunction's true arm, a range check's among them, each conjunct proved from the whole ([`conjunct`]) over a variable in the first's place, since a split on the first in the guard's own arm meets the guard's key, which answers `true` for the whole check and never unfolds it. Its proof is stated over the operands the guard spells ([`Reader::guards`]), and a guard recorded under two spellings is one fact.
//! - What an operation a fact or the goal is read over defines: a truncated subtraction's cases, an `abs`'s, and that an integer narrowed by `Int/to_nat` is the integer ([`Reader::definitions`]). A subtraction is read too through what both of its cases state — `a - b <= a` and `a <= b + (a - b)`, each a law of the order's — and an `abs` through what every case states and a lemma of its module proves — a magnitude at least its operand and its negation — asked where the facts alone leave an assignment and before any case is opened, so a bound the facts prove is proved as it was and one that turns on no case opens none.
//! - Where linear arithmetic over those finds an assignment, the products of those of them, and of the negated goal, that the numbers they name tie together and to a product ([`multiply`]): what `nlinarith` adds, and what a multiplier that is no literal needs.
//! - Where their products leave an assignment too, a disequality the scope states — an `==` guard's false arm, a `!=` guard's true one, a hypothesis or a field stating either, `Bool/not` of an equality among them — as the strict bound it is where reduction orders its sides, `n != 0` being `0 < n`, and otherwise through the two cases the order of its sides makes ([`Reader::distinct`]); and a `!=` guard's false arm as the equation it is ([`disequalities`]). Read last and by a reader of its own, so what the scope kept hands out no atom, class or spelling a search before it reads ([`Kept`]).
//! - Where every stage before leaves an assignment, the two cases of the decision that chooses a value, what the value computes to being a match on a `Bool`: `Nat/min(a, b)`, a clamp a program wrote, a size a flag chooses. In each case the value is that arm, by the match's own step ([`Reader::choice`]).
//! - Then the products of what those read, with one another and with the facts that stood before them, of numbers a product tied already ([`multiply_late`]): `w <= n * w` where `n != 0`, and `w * h != 0` where neither is.
//! - Where that leaves one too, Euclid's two facts of the quotients and remainders all of those were read over, of a division the values found break ([`divisions`]): that `x % d` is below `d` and, by a divisor written as a number, that `x` is `x / d * d + x % d`. Then those products once more, with these among them.
//! - Where that leaves one too, the proof fields of each value the goal and the facts are read out of, at any depth: `s.port.below` of `let p = s.port.number;`, and `p.size.below` where a field of `p` says that `p.at` is below `p.size.number` ([`fields_beneath`]). A local's name is looked through to what it stands for, and a call to the list's element or the fold it unfolds to.
//! - Where every one of those does, a statement that one of two decisions comes out one way — `a || b` where it holds, `a && b` where it fails, a hypothesis's, a field's or a guard's — through its two cases, each read as a statement of its own, to any depth ([`disjunctions`]), and with them the proof fields of the values the cases name.
//! - Where that leaves one too, what a law a unit publishes says of an unknown of the bound that is one call over another, `List/length([..xs, x])` being `List/length(xs) + 1` ([`read_laws`]).
//! - That every monomial over naturals is at least zero, which computes: `0 <= n` is `true` by `<=`'s own equation.
//!
//! A local definition and a variable a match refined need no reading of their own: every statement is read reduced, so a fact stated over a `let` meets a goal stated over its value, and one over `k` meets one over the successor an arm refined `k` to.
//!
//! **What a bound is found stated by**, at any type and whatever it is: a hypothesis and its fields ([`statements`]), and each conjunct of a conjunction one of them or a live guard's true arm opens to by its heads, or, where no statement read so is the bound and the search finds no proof, holds as its reduct, and then what a guard in its false arm negates as well ([`conjuncts`], [`stated_by_a_guard`], [`StatedBy`]), which the fact that states a bound outright puts to it by conversion.
//!
//! **A statement is written as it is stated and read as it reduces.** A hypothesis, a field and the goal are opened by their heads alone, as a guard's resolved spelling is, to the comparison, range check or conjunction they state ([`opened`]), and so is a guard for the conjunction it may be, a comparison being read off its reduct — `Bool/not` of a comparison being the comparison true exactly where it fails, `Bool/not(a < b)` being `b <= a` ([`sides`]) — and their sides are the operands as stated; only the table of atoms reads their reducts, each with the metavariables elaboration has solved substituted and its atoms classed by the elaborator's conversion among those of every operand read before it ([`Atoms::read`]), so a call is one atom however each statement spells it. A reduct is no spelling to write: a call reduced to the body it unfolds to carries that body's own arms, which elaborate only where they were written, and a local definition reduced to its value names locals the arm's key does not. What the facts invent over atoms is written through the spellings the atoms were read from ([`Facts::respelling`]). Where opening reaches none of the three, the statement is read reduced, and so is a negated comparison the scope decides, whose reduct says at once what it comes to.
//!
//! **A fact is `left <= right` at its carrier**, as the proof's lemmas take it: a strict fact is the loose one of its successor, which is how Core spells a strict order at `Nat` as at `Int`, and an equation is two facts. Its form is `left - right` aligned to `<=`, read by the one reader every fact and the goal share, so their atoms are one table's.
//!
//! **What is not read is recorded.** A proposition stating a decision the view does not read — an opaque `Bool` function, a disjunction one side of which is one, a conjunction one half of which says nothing without the other — is kept for the report, which names a fact by the one condition of it that was left, and once, by what it states whole, where more were ([`Facts::unread`]), and so is every statement the reader passes over, read whatever its sort, for a refusal to name those that are propositions about its bound.

use {
    super::{
        DIVISIONS, Equation, Goal, Rational, Rewrites, Stated, Undivided, Valued, comes_to,
        decision_of, elaborates, global, goal_of, in_scope, may_apply, put_in,
        takes_conjunctions_apart, unfoldings, variables_at,
    },
    crate::{
        Atom, Atoms, Binders, Comparison, Context, EntryName, Error, Height, Integral, LinearForm,
        Monomial, Number, Passed, Polynomial, Reported, Uncomputed, answers_guard, arm_spelling,
        children, compared, is_whole, may_answer, negation_of, open_layer, reduce, reduce_with,
        solved, synth_neutral, unfolded_with, withheld_at, written_size, zonk_solved_term_metas,
    },
    curios_common::{Plicity, recurse},
    curios_core::{
        Apply, Build, Cases, Cost, Enter, Entry, Exhaustion, Field, Free, Global, HeadKey,
        Instance, Intrinsic, Match, Nat, Probe, Proj, ReduceError, Reducer, StructType, Subterm,
        Telescope, Term, Traverse, TupleType, Universes, Visit, WitnessKey, instantiate_universes,
        project_literal,
    },
    curios_num::Natural,
    curios_rules::{
        RESOLVED_SPELLING_LAYERS, RefinedWritten, WeakHeadHost, step_let, unfold_spelling,
    },
    curios_surface::{BoundLaws, Embed, Lowered, SyntaxName, embed, is_literal_one},
    curios_tracing::{profile, sample},
    std::{
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        ops::ControlFlow,
        rc::Rc,
    },
};

/// Where a fact came from, for the report.
#[derive(Clone, Debug, PartialEq)]
pub enum Origin {
    /// A hypothesis in the hole's scope, as the variable it is — a term, so a report spells it through its reader's names — and `None` in the report of one nobody named, which is told by what it states (`Refusal::show`).
    Hypothesis(Option<Reported>),
    /// A proof field of one, by its label or its position.
    Field(Option<Reported>, String),
    /// A field of a text or a character, which its literal writes and its reader does not: a report names none.
    Certified,
    /// What an arm around a match says, written again above the match for a case to read (`Scrutinee::named_above`): a line its reader did not write, so a report names none. The arm itself is named where it is a guard.
    Repeated,
    /// What a law of two calls says they come to, by the law's name.
    Law(Global),
    /// A guard of an arm the hole sits in: as written, the case it took, and the term reduction gives it, which a fact read off the guard as it stands is.
    Guard {
        written: Reported,
        case: bool,
        reduct: Reported,
    },
    /// A key a catch-all the hole sits in passed: the value matched on, the key's literal, the key as its test reads it (`Passed`), and its place, the depth its dispatch's catch-all stands at and then its row's among that dispatch's (`Passed`, `context/frame.rs`). What is stated of it is the search's comparison, which nobody wrote.
    Key {
        subject: Reported,
        key: Valued,
        tested: Term,
        place: [usize; 2],
    },
    /// That a monomial over naturals is at least zero.
    Natural,
    /// What an operation defines, a case of a truncated subtraction or of an `abs`, which arm a value is where a decision chooses it, or one of Euclid's two facts of a division.
    Definition,
    /// The product of two facts, from where each came.
    Product(Box<Origin>, Box<Origin>),
    /// The goal, negated.
    Negated,
    /// A case of a bound rounded to whole numbers.
    Rounding,
    /// A side of the disjunction the goal is, other than the side the search proves, taken as failing: true in the arm of the proof's split on that side where it fails, which is where the rest of the proof stands.
    Disjunct,
}

impl Origin {
    /// The term the origin names: the hypothesis, the guard as written, or the value a key was passed of.
    pub fn named(&self) -> Option<&Reported> {
        match self {
            Origin::Hypothesis(name) | Origin::Field(name, _) => name.as_ref(),
            Origin::Guard { written: name, .. } | Origin::Key { subject: name, .. } => Some(name),
            Origin::Certified
            | Origin::Repeated
            | Origin::Law(_)
            | Origin::Natural
            | Origin::Definition
            | Origin::Product(..)
            | Origin::Negated
            | Origin::Rounding
            | Origin::Disjunct => None,
        }
    }

    /// Every term the origin holds: [`Origin::named`], and a guard's reduct or a key told as a term.
    pub fn terms(&self) -> impl Iterator<Item = &Reported> {
        let reduct = match self {
            Origin::Guard { reduct, .. } => Some(reduct),
            Origin::Key { key, .. } => key.term(),
            _ => None,
        };
        self.named().into_iter().chain(reduct)
    }

    /// [`Origin::terms`], to be written over: a rewrite reaches a guard's reduct as it reaches the facts read off it, so a fact that is the reduct stays it.
    pub fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let (named, reduct) = match self {
            Origin::Hypothesis(name) | Origin::Field(name, _) => (name.as_mut(), None),
            Origin::Key {
                subject: name, key, ..
            } => (Some(name), key.term_mut()),
            Origin::Guard {
                written, reduct, ..
            } => (Some(written), Some(reduct)),
            Origin::Certified
            | Origin::Repeated
            | Origin::Law(_)
            | Origin::Natural
            | Origin::Definition
            | Origin::Product(..)
            | Origin::Negated
            | Origin::Rounding
            | Origin::Disjunct => (None, None),
        };
        named.into_iter().chain(reduct)
    }

    /// Whether a report names the fact: one a reader can act on, which a natural's sign, an operation's definition, a product of two facts, a rounding's case, the failure of a side of the goal, what a text or a character holds of itself and what a match wrote above itself of the arms around it are not.
    pub(super) fn is_reported(&self) -> bool {
        !matches!(
            self,
            Origin::Certified
                | Origin::Repeated
                | Origin::Natural
                | Origin::Definition
                | Origin::Product(..)
                | Origin::Rounding
                | Origin::Disjunct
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
    pub carrier: Integral,
    pub left: Term,
    pub right: Term,
    /// `left` and `right` as the search read them ([`Atoms::read`]), a strict fact's left as its successor's: what a certificate writes as the fact's two polynomials.
    pub read: [Number; 2],
    /// `left - right`, aligned to `<=`.
    pub form: LinearForm,
    /// A proof of `left <= right`.
    pub proof: Lowered,
}

impl Fact {
    /// Whether it is the product of two others.
    pub fn is_product(&self) -> bool {
        matches!(self.origin, Origin::Product(..))
    }

    /// Its sides and the proof of its bound between them, at its own carrier.
    fn at_own_carrier(&self) -> ([Term; 2], Lowered) {
        ([self.left.clone(), self.right.clone()], self.proof.clone())
    }
}

/// The goal a decision states: `left ⋈ right` at `carrier`, `⋈` any of `<`, `<=`, `==` and `!=`, as its reduct spells it.
pub struct Target {
    pub carrier: Integral,
    pub relation: Comparison,
    pub left: Term,
    pub right: Term,
    /// `left` and `right` as the search read them ([`Atoms::read`]).
    pub read: [Number; 2],
    /// The view of `left <= right`, whatever the goal's relation: what names the goal's atoms, and which of them are naturals.
    pub form: LinearForm,
    /// The decision as the bound's reduct spells it, by which an arm that decides it is told.
    pub decision: Term,
    /// What the refuting form splits on, so the case it puts states what the bound reads: the decision, or where the decision is `Bool/not` of a comparison ([`negation_of`]), that comparison, whose cases are what the goal and its negation state with no law of `Bool`'s between them.
    pub guard: Term,
    /// Whether the decision is [`Target::guard`]'s negation, the goal holding in the guard's `false` arm.
    pub negates: bool,
    /// The variable a fact of the goal's negation cites for a proof that the goal fails ([`split`]).
    pub case: Free,
}

/// What the scope states: the facts read, the case splits their operations define, the comparisons kept for the last reading, and the propositions stating a decision the view does not read.
#[derive(Clone)]
pub struct Facts {
    facts: Vec<Fact>,
    splits: Vec<Split>,
    /// What both cases of a split state, by a law of the order's or a lemma of the operation's module: asked only where the facts alone leave an assignment and before any case is opened (`plan`), so a bound the facts prove is proved as it was, and one that turns on no case opens none.
    common: Vec<Fact>,
    unread: Vec<NotRead>,
    /// What each fact read states whole, beside where it came from ([`Facts::unread`]).
    whole: Vec<(Origin, Term)>,
    /// What the scope states that the reader passed over: no decision, no empty proposition and no equation at a carrier. Kept whatever its sort, which is asked only of a refusal's ([`Facts::passed`]), so a proof pays nothing for it.
    passed: Vec<(Origin, Term)>,
    /// What the scope states that is read once the facts and their products have settled nothing ([`disequalities`]).
    kept: Vec<Kept>,
    /// What was kept so and read, and that a search then ran out of its cap over, each as a report states it: out of the facts again, for the stages after ([`Facts::pass_over_disequalities`]).
    run_over: Vec<(Origin, Term)>,
    /// What the scope states of one of two decisions, read after everything else ([`disjunctions`]).
    one_of: Vec<OneOf>,
    /// Each reduct an operand was read through, beside the operand as stated.
    spelled: Vec<(Term, Term)>,
    defined: Defined,
}

/// The operations whose definitions are read, each once however many readings meet it ([`Reader::definitions`]).
#[derive(Clone, Default)]
struct Defined {
    /// The operands of each truncated subtraction.
    subtracted: Vec<(Term, Term)>,
    /// Each `abs`.
    signed: Vec<Term>,
    /// Each `Int/to_nat`.
    narrowed: Vec<Term>,
    /// Each value looked at for the decision that chooses it ([`Reader::choice`]).
    chosen: Vec<Term>,
    /// Each value whose proof fields were read, beside the hypotheses ([`Reader::read_fields`]).
    opened: HashSet<Term>,
    /// The dividend and the divisor of each division asked what it states ([`Reader::divisions`]).
    divided: Vec<(Term, Term)>,
    /// How many of them stated something not held, which was read.
    divisions: usize,
}

/// A quotient or a remainder, by the parts of the operation it is.
struct Division {
    carrier: Integral,
    dividend: Term,
    divisor: Term,
    /// What shows that the divisor is not zero, as the operation holds it.
    non_zero: Term,
    /// Whether it is the remainder.
    remainder: bool,
}

impl Division {
    /// The one `node` is, or `None` where it is neither.
    fn of(node: &Term) -> Option<Self> {
        let Subterm::Intrinsic(operation) = &**node else {
            return None;
        };
        let (carrier, remainder, [dividend, divisor, non_zero]) = match operation {
            Intrinsic::NatDiv {
                dividend,
                divisor,
                non_zero,
            } => (Integral::Natural, false, [dividend, divisor, non_zero]),
            Intrinsic::NatRem {
                dividend,
                divisor,
                non_zero,
            } => (Integral::Natural, true, [dividend, divisor, non_zero]),
            Intrinsic::IntDiv {
                dividend,
                divisor,
                non_zero,
            } => (Integral::Integer, false, [dividend, divisor, non_zero]),
            Intrinsic::IntRem {
                dividend,
                divisor,
                non_zero,
            } => (Integral::Integer, true, [dividend, divisor, non_zero]),
            _ => return None,
        };

        Some(Self {
            carrier,
            dividend: dividend.clone(),
            divisor: divisor.clone(),
            non_zero: non_zero.clone(),
            remainder,
        })
    }
}

/// A comparison the scope states that is read only where a search over the facts and their products leaves an assignment: a disequality, and the equation a `!=` guard's false arm gives.
///
/// **Kept, and not read where it is met.** A reading hands out atoms, classes and spellings that every search over the scope then shares, so a comparison read where the guards are would have a proof that takes no part of it written another way. What is kept touches none of them.
#[derive(Clone)]
struct Kept {
    carrier: Integral,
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

/// A statement that one of two decisions comes out as `holds` says: `first || second` where it holds, and `first && second` where it fails, which is where one of the two does.
///
/// Kept as a [`Kept`] comparison is, and read later still: its cases multiply what every split after it costs. Whether its two decisions state anything the view reads is told by reading them ([`Reader::either`]).
#[derive(Clone)]
struct OneOf {
    /// The two decisions, and how far the second is known to be taken apart in turn.
    halves: Halves,
    holds: bool,
    /// What shows it: `Holds(first || second)`, or `Holds(Bool/not(first && second))`.
    proof: Lowered,
    /// The statement as its origin spells it.
    stated: Term,
    origin: Origin,
}

impl OneOf {
    /// It, left unread.
    fn not_read(self) -> NotRead {
        NotRead {
            origin: self.origin,
            stated: self.stated,
            // Neither was asked, so both are taken as read.
            sides: Some([(self.halves.first, true), (self.halves.second, true)]),
        }
    }
}

/// A statement the view does not read, as its origin spells it.
#[derive(Clone)]
struct NotRead {
    origin: Origin,
    stated: Term,
    /// The two decisions, where it says that one of them comes out as it states, each beside whether the view reads anything of it ([`open_decisions`]).
    sides: Option<[(Term, bool); 2]>,
}

impl NotRead {
    /// One that says so of no two decisions.
    fn whole(origin: Origin, stated: Term) -> Self {
        Self {
            origin,
            stated,
            sides: None,
        }
    }
}

impl Facts {
    pub fn facts(&self) -> &[Fact] {
        &self.facts
    }

    /// What the scope states beside the facts that give one of two, each once, with what each arm around matched but a truth value, which is read as a guard.
    fn beside(&self, context: &Context) -> Vec<Term> {
        let matched = context
            .visible_scrutinee_entries()
            .filter(|(_, entry)| entry.value.as_bool().is_none())
            .map(|(_, entry)| entry.original.clone());
        let mut met = HashSet::new();

        self.facts
            .iter()
            .chain(self.splits.iter().flat_map(Split::facts))
            .filter(|fact| !matches!(fact.origin, Origin::Natural | Origin::Definition))
            .map(|fact| fact.stated.clone())
            .chain(self.kept.iter().map(|kept| kept.stated.clone()))
            .chain(self.passed.iter().map(|(_, stated)| stated.clone()))
            .chain(
                self.unread
                    .iter()
                    .filter(|unread| unread.sides.is_none())
                    .map(|unread| unread.stated.clone()),
            )
            .chain(matched)
            .filter(|stated| met.insert(stated.clone()))
            .collect()
    }

    /// Pass over the comparisons the scope kept, which a search read and ran out of its cap over: no later stage reads them, and a report names them among the facts the search ran over, as it did.
    pub fn pass_over_disequalities(&mut self) {
        let kept = std::mem::take(&mut self.kept);
        self.run_over.extend(kept.into_iter().map(|kept| {
            let relation = match kept.apart {
                true => Comparison::Unequal,
                false => Comparison::Equal,
            };
            let stated = comparison_of(kept.carrier, relation, &kept.left, &kept.right);

            (kept.origin, stated)
        }));
    }

    /// The comparisons a search ran out of its cap over, each beside where it came from ([`Facts::pass_over_disequalities`]).
    pub fn run_over(&self) -> &[(Origin, Term)] {
        &self.run_over
    }

    /// Leave what the scope states of one of two decisions unread, as a search that does not come to it reports it.
    pub fn leave_disjunctions(&mut self) {
        let left = std::mem::take(&mut self.one_of);
        self.unread.extend(left.into_iter().map(OneOf::not_read));
    }

    pub fn splits(&self) -> &[Split] {
        &self.splits
    }

    pub fn common(&self) -> &[Fact] {
        &self.common
    }

    /// What the scope states that nothing read, beside where it came from. A fact is told by the condition of it that was left, and by what it states whole, once, where more than one was: a list checked by a function nothing is known of leaves one for each element.
    pub fn unread(&self) -> Vec<(Origin, Term)> {
        let mut unread: Vec<(Origin, Term)> = Vec::new();
        for NotRead {
            origin: from,
            stated,
            ..
        } in &self.unread
        {
            let known = unread.iter_mut().find(|(known, _)| known == from);
            let whole = self.whole.iter().find(|(known, _)| known == from);
            match (known, whole) {
                (Some((_, named)), Some((_, whole))) => *named = whole.clone(),
                _ => unread.push((from.clone(), stated.clone())),
            }
        }

        unread
    }

    /// The statements the reader passed over, each beside where it came from: a proposition among them is one the view could not read at all, and the others are no proposition.
    pub fn passed(&self) -> &[(Origin, Term)] {
        &self.passed
    }

    /// What says which numbers these facts join to `target`, the goal ([`Relevance::joined`]): those whose values the report of a search tells, and those whose divisions a search reads first, where it may not read them all. Read here, where the atoms are in hand, and asked by those two alone, since most refusals are of an attempt nobody reports.
    pub fn joining(&self, target: &Target, atoms: &Atoms) -> Relevance {
        let alone = self.facts.iter().chain(&self.common).map(|fact| vec![fact]);
        let cases = self.splits.iter().map(Split::facts);
        let ties = alone
            .chain(cases)
            .map(|facts| {
                facts
                    .into_iter()
                    .flat_map(|fact| fact.form.atoms())
                    .collect::<BTreeSet<_>>()
            })
            .collect::<Vec<_>>();
        let mut named = target.form.atoms().collect::<BTreeSet<_>>();
        named.extend(
            self.facts
                .iter()
                .chain(self.splits.iter().flat_map(Split::facts))
                .filter(|fact| fact.origin == Origin::Disjunct)
                .flat_map(|fact| fact.form.atoms()),
        );
        let terms = named
            .iter()
            .chain(ties.iter().flatten())
            .map(|atom| (*atom, atoms.term(*atom).clone().into()))
            .collect();

        Relevance { named, ties, terms }
    }

    /// What writes every reduct an operand was read through as the operand was stated: what the facts invent over atoms — a natural's sign, a subtraction's cases — is built from the atoms' reducts, and is written over the spellings in scope.
    pub fn respelling(&self) -> Respelling {
        Respelling::of(&self.spelled)
    }

    /// Each reduct an operand was read through, beside the operand as stated.
    pub fn spelled(&self) -> &[(Term, Term)] {
        &self.spelled
    }
}

/// Which numbers a search's facts join and which of them its goal names, as the search left them.
#[derive(Clone, Debug)]
pub struct Relevance {
    /// The atoms the goal names, with those of the other sides of a disjunction it is the last of.
    named: BTreeSet<Atom>,
    /// The atoms each fact names, and those a split's cases name together, since what a split states is said by its cases together.
    ties: Vec<BTreeSet<Atom>>,
    /// The term of each of those atoms.
    terms: BTreeMap<Atom, Reported>,
}

impl Relevance {
    pub fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        self.terms.values_mut()
    }

    /// The terms of the atoms joined to the goal: each it names, and each a fact joins to one of them, one fact leading to the next.
    ///
    /// Of two atoms one written inside the other is joined to it, as `n` is to `Nat/pow(2, n)`. Any other number may be what its own facts allow whatever these are.
    pub fn joined(self) -> HashSet<Term> {
        let Self {
            named: mut joined,
            mut ties,
            terms,
        } = self;
        let nested = |one: &Atom, other: &Atom| {
            let [one, other] = [one, other].map(|atom| terms[atom].held());

            one.mentions_term(other) || other.mentions_term(one)
        };
        loop {
            let mut reached = BTreeSet::<Atom>::new();
            ties.retain(|tie| {
                let apart = !tie.iter().any(|atom| {
                    joined.contains(atom) || joined.iter().any(|other| nested(atom, other))
                });
                if !apart {
                    reached.extend(tie);
                }
                apart
            });
            if reached.is_empty() {
                break;
            }
            joined.extend(reached);
        }

        joined
            .iter()
            .map(|atom| terms[atom].held().clone())
            .collect()
    }
}

/// The operands written beneath those `spelled` holds as stated, each beside its reduct ([`name_within`]): what a report names an atom by where no operand as stated spells it. Asked as a report is made, since the words it finds are a report's alone. An operand whose reading fails names nothing beneath it, but for a spent budget, which is handed up.
pub fn names_beneath(
    context: &mut Context,
    spelled: &[(Term, Term)],
) -> Result<Vec<(Term, Term)>, Error> {
    let mut named = Vec::new();
    let (mut looked, mut read) = (HashSet::new(), HashSet::new());
    for (_, stated) in spelled {
        name_within(context, stated, &mut named, &mut looked, &mut read).probed()?;
    }

    Ok(named)
}

/// Reducts, each beside the operand stated in its place, in the order they are written back: an outer reduct before one inside it. A reduct spelled twice takes its first spelling: two equal reducts would each hold the other, and every reduct inside them, unreplaced. Ordered once, for every term written through it.
///
/// **A proof is written in one spelling.** The operands a proof names come from the bound and the hypotheses as stated, where an operator's witness may still stand as the metavariable its resolution solved, and from the reducts the facts were read through, where it is the witness. A reading is written through it where the proof names one: an atom's value and a fact's proof, which the theorem a certificate is checked by is applied over ([`write`](super::write)), and a split's guard and the goal's decision; the polynomials the theorem reads name none.
///
/// **A constant is no reduct it holds.** A numeral or a truth value is named by its value, and conversion computes every operand that reduces to it, so none is written back: a constant written back as the one operand read through it would be written so wherever it stands, whatever it was read from.
pub struct Respelling {
    /// Each reduct, beside the operand written for it: the one stated, with every reduct after that one in the order written in it.
    operands: Rc<HashMap<Term, Term>>,
}

impl Respelling {
    pub fn of(spelled: &[(Term, Term)]) -> Self {
        let mut pending: HashMap<&Term, &Term> = HashMap::new();
        for (reduct, stated) in spelled {
            if !constant(reduct) {
                pending.entry(reduct).or_insert(stated);
            }
        }
        // One walk of all the reducts, which leaves a term once it has left every term inside it: the order it leaves the reducts in is each after those inside it, the order they are written back in turned round.
        let mut ordered = Vec::with_capacity(pending.len());
        let mut seen = HashSet::new();
        for (reduct, _) in spelled.iter().rev() {
            reduct.walk(
                &mut (&mut pending, &mut ordered),
                |_, term| match seen.insert(term.identity()) {
                    true => Enter::Descend,
                    false => Enter::Skip(()),
                },
                |(pending, ordered), term, _| ordered.extend(pending.remove_entry(term)),
            );
        }

        let mut respelling = Self {
            operands: Rc::default(),
        };
        for (reduct, stated) in ordered {
            // The table holds the reducts after this one, and they alone are written in what is stated for it.
            let operand = respelling.write(stated);
            Rc::make_mut(&mut respelling.operands).insert(reduct.clone(), operand);
        }
        respelling
    }

    /// `term` with each reduct written as the operand stated beside it, wherever it stands but inside a proof an operation holds of its bound ([`Intrinsic::bound`]), which is left as it is. One walk writes them all: a reduct holds none that is written before it, so where one stands it stands as it was read.
    ///
    /// **No reduction reads that proof, so nothing would bring it back.** Every other operand is reduced where its operation is, and comes to one term however it was written. The proof says of what decision it is one, so written another way it leaves a stuck operation another spelling of the atom it is. Conversion holds the two one, but a guard whose spelling an arm's equation moved, `f(x) + r.tag < 9` once `r.tag` is `w + 1`, is answered by that spelling and by no other.
    pub fn write(&self, term: &Term) -> Term {
        if self.operands.is_empty() {
            return term.clone();
        }
        let (mut proofs, mut seen) = (HashSet::new(), HashSet::new());
        term.walk(
            &mut proofs,
            |proofs, term| {
                if !seen.insert(term.identity()) {
                    return Enter::Skip(());
                }
                if let Subterm::Intrinsic(operation) = &**term {
                    proofs.extend(operation.bound().map(Term::identity));
                }
                Enter::Descend
            },
            |_, _, _| (),
        );
        let operands = self.operands.clone();

        term.traverse(&mut Visit::rewriting_shared(Box::new(
            move |_, term: &Term| match proofs.contains(&term.identity()) {
                true => Some(term.clone()),
                false => operands.get(term).cloned(),
            },
        )))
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

/// A case split on a decision, with the facts each case adds: a truncated subtraction `a - b` on `b <= a`, an `abs` on `+0 <= a`, and a value a decision chooses on that decision. Two whose guards are one decision to conversion share one split ([`Reader::open`]).
#[derive(Clone)]
pub struct Split {
    /// The decision the proof splits on.
    guard: Term,
    /// The variable each case's facts cite for a proof of that case ([`split`]).
    case: Free,
    /// The guards joined to this one, each under the variable its own facts cite.
    joined: Vec<Joined>,
    /// The guard as reduction leaves it, by which a second guard is told to be this one ([`Reader::open`]); `None` where that is a truth value.
    asked: Option<Term>,
    /// Where it holds: the guard, and for a subtraction `b + (a - b) = a` by `add_back`.
    holds: SplitCase,
    /// Where it fails: the strict bound the guard gives by failing ([`of_failed`]), and for a subtraction `a - b <= 0`, by `sub_le`.
    fails: SplitCase,
}

/// One case of a [`Split`]: the facts it adds, and the splits that stand in it alone, their guards or their facts being of what the case states.
#[derive(Clone)]
pub struct SplitCase {
    pub facts: Vec<Fact>,
    pub splits: Vec<Split>,
    /// What is left of each chain of alternatives this case takes one off, which its facts and its splits cite by name.
    pub remaining: Vec<Remaining>,
}

/// What is left of a chain of alternatives where one of them fails, by the name it is bound under at the head of that case.
///
/// **Written out where it is cited, it would name every case around it**, the proof of what is left at one alternative being over the one before, and each binder opened or closed on the way would walk down to it. Under a name, what a case binds is cited in that case alone.
#[derive(Clone)]
pub struct Remaining {
    pub name: Free,
    pub statement: Lowered,
    pub proof: Lowered,
}

impl SplitCase {
    /// The splits a path through this case may open: its own, and then `later`, those after its split.
    pub fn ahead_of<'s>(&'s self, later: &[&'s Split]) -> Vec<&'s Split> {
        self.splits.iter().chain(later.iter().copied()).collect()
    }

    /// Its facts and those of every case within it.
    fn all(&self) -> Vec<&Fact> {
        let within = self
            .splits
            .iter()
            .flat_map(|split| recurse(|| split.facts()));

        self.facts.iter().chain(within).collect()
    }

    /// Tell every fact it adds, at any depth, as `stated`: none is what the scope states, which is `stated` alone.
    fn tell(&mut self, stated: &Term) {
        for fact in &mut self.facts {
            fact.stated = stated.clone();
        }
        for split in &mut self.splits {
            for case in [&mut split.holds, &mut split.fails] {
                recurse(|| case.tell(stated));
            }
        }
    }

    /// Whether it adds nothing, what it states being nothing the view reads.
    fn is_silent(&self) -> bool {
        self.facts.is_empty() && self.splits.is_empty()
    }

    /// Whether what it adds refutes itself.
    fn is_false(&self) -> bool {
        self.facts.iter().any(|fact| fact.form.is_false())
    }

    fn extend(&mut self, other: SplitCase) {
        self.facts.extend(other.facts);
        self.splits.extend(other.splits);
        self.remaining.extend(other.remaining);
    }
}

/// A guard joined to a split open on a comparison that is it to conversion ([`Reader::open`]).
#[derive(Clone)]
struct Joined {
    guard: Term,
    case: Free,
}

impl Split {
    /// The proof of `statement` from a proof in each case, each over the split's variable, those of the guards joined to it, which are the same proof at their own spelling, and what is left of a chain by its name, respelled and embedded as a leaf's facts are.
    pub fn proof(
        &self,
        context: &mut Context,
        respelling: &Respelling,
        embedded: &mut Embed,
        statement: &Lowered,
        [fails, holds]: [Lowered; 2],
    ) -> Lowered {
        let cases = [(false, &self.fails, fails), (true, &self.holds, holds)];
        let [fails, holds] = cases.map(|(taken, case, proof)| {
            let mut respelled = |written: &Lowered| {
                written.map_core(|operand| embedded.embed(&respelling.write(operand)))
            };
            let proof = case.remaining.iter().rev().fold(proof, |proof, left| {
                match proof.mentions_free(&left.name) {
                    true => Lowered::let_(
                        &left.name,
                        respelled(&left.statement),
                        respelled(&left.proof),
                        proof,
                    ),
                    false => proof,
                }
            });

            self.joined.iter().fold(proof, |proof, joined| {
                let stated = case_of(context, embed(&respelling.write(&joined.guard)), taken);
                Lowered::let_(&joined.case, stated, Lowered::free_var(&self.case), proof)
            })
        });
        split(
            context,
            &respelling.write(&self.guard),
            self.case,
            statement,
            fails,
            holds,
        )
    }

    /// The variable its facts cite for a proof of the case they stand in.
    pub fn case(&self) -> Free {
        self.case
    }

    /// The guard as reduction leaves it, by which a goal an arm of the split decides is told ([`Reader::open`]).
    pub fn asked(&self) -> Option<&Term> {
        self.asked.as_ref()
    }

    pub fn holds(&self) -> &SplitCase {
        &self.holds
    }

    pub fn fails(&self) -> &SplitCase {
        &self.fails
    }

    /// The facts of both its cases, at any depth.
    pub fn facts(&self) -> Vec<&Fact> {
        [&self.holds, &self.fails]
            .into_iter()
            .flat_map(SplitCase::all)
            .collect()
    }
}

/// The guards a search reads: what reading each may spend, and those that spent more, which it goes on without.
///
/// **A guard may compute for as long as its program likes**, and a bound that has nothing to do with it is no less proved for it: so each is read on an allowance of its own, taken from no declaration's budget, and one that runs out states nothing. That it was not read is no answer, so where nothing settles the bound without it every guard is read again on more ([`Guards::read_on_more`]), and a refusal names each that ran out of the last allowance ([`Refusal::uncomputed`](super::Refusal::uncomputed)).
pub struct Guards {
    allowance: u64,
    /// Whether what ran out is read again on more: not where whoever asks reads again itself, or asks once ([`Guards::reads_to_the_last`]).
    more: bool,
    /// The equation of each guard passed over, by the depth of its frame and its number there. The spellings of one equation are one guard, and what is too long to compute in one is so in the other.
    passed: Vec<(usize, usize)>,
    uncomputed: Option<Uncomputed>,
    /// Each recursion's call the search read nothing of, for what asking whether it may be read takes ([`is_seen_to_end`]), with the refusal that ended in where asking on more may answer: in a guard, or in what a local or the bound itself states.
    calls: Vec<(Term, Option<ReduceError>)>,
}

impl Guards {
    /// Each guard read once, on `allowance`.
    pub fn once(allowance: u64) -> Self {
        Self {
            allowance,
            more: false,
            passed: Vec::new(),
            uncomputed: None,
            calls: Vec::new(),
        }
    }

    /// Each guard read on what one may spend at first, and on more where a search asks for it.
    pub fn up_to_the_budget(context: &Context) -> Self {
        Self {
            more: true,
            ..Self::once(context.first_allowance())
        }
    }

    /// Whether the search makes all of its readings itself, the last of them on as much as the declaration's budget: its refusal is then the last word on the facts as their arms hold them.
    pub fn reads_to_the_last(&self) -> bool {
        self.more
    }

    /// What reading one guard may spend, and asking of one recursion's call whether it may be read.
    pub fn allowance(&self) -> u64 {
        self.allowance
    }

    /// Note that the search read nothing of each of `calls`.
    pub fn leave_calls(&mut self, calls: Vec<(Term, Option<ReduceError>)>) {
        self.calls.extend(calls);
    }

    /// The calls nothing was read of, taken.
    pub fn take_calls(&mut self) -> Vec<(Term, Option<ReduceError>)> {
        std::mem::take(&mut self.calls)
    }

    /// Whether the search goes on without the guard `name` names.
    fn passes(&self, name: &EntryName) -> bool {
        self.passed.contains(&(name.depth(), name.equation()))
    }

    /// What `read` makes of the guard `name` names, `written` as its arm wrote it: `None` where it ran out, the guard passed over from here on and nothing it solved left behind.
    fn read<R>(
        &mut self,
        context: &mut Context,
        name: &EntryName,
        written: &Term,
        read: impl FnOnce(&mut Context) -> Result<R, Error>,
    ) -> Result<Option<R>, Error> {
        let answered = context.kept_where(|context| context.aside(self.allowance, read), |_| true);
        let error = match answered {
            Ok(answer) => return Ok(Some(answer)),
            Err(error) => error,
        };
        let Some(refusal) = error.refusal().cloned() else {
            return Err(error);
        };
        sample!("entailment::guard_passed_over", self.allowance);
        self.passed.push((name.depth(), name.equation()));
        self.uncomputed
            .get_or_insert_with(|| Uncomputed {
                guards: Vec::new(),
                refusal: Box::new(refusal),
            })
            .guards
            .push(written.clone().into());

        Ok(None)
    }

    /// Read every guard and every recursion's call again on the next allowance, where one was passed over that may be read on more and there is one: whether the search is to be made again.
    pub fn read_on_more(&mut self, context: &Context) -> bool {
        let calls = self.calls.iter().any(|(_, refusal)| refusal.is_some());
        if !self.more || (self.passed.is_empty() && !calls) {
            return false;
        }
        let Some(allowance) = context.next_allowance(self.allowance) else {
            return false;
        };
        *self = Self {
            more: true,
            ..Self::once(allowance)
        };

        true
    }

    /// The guards passed over, where any was, taken.
    pub fn take_uncomputed(&mut self) -> Option<Uncomputed> {
        self.uncomputed.take()
    }
}

/// One reading of a scope: the table of atoms every fact and the goal share, and what it has read so far.
pub struct Reader<'a> {
    atoms: &'a mut Atoms,
    read: Facts,
    /// What was embedded of the joined facts taken apart, each part of one being a part of what was left before it.
    embedded: Embed<'static>,
}

impl<'a> Reader<'a> {
    /// A reader over `atoms`: every reader of one bound is handed the same table, so the goal, the facts, the negated goal and the facts' products are read over one partition of the terms.
    pub fn new(atoms: &'a mut Atoms) -> Self {
        Reader {
            atoms,
            read: Facts {
                facts: Vec::new(),
                splits: Vec::new(),
                common: Vec::new(),
                unread: Vec::new(),
                whole: Vec::new(),
                passed: Vec::new(),
                kept: Vec::new(),
                run_over: Vec::new(),
                one_of: Vec::new(),
                spelled: Vec::new(),
                defined: Defined::default(),
            },
            embedded: Embed::default(),
        }
    }

    /// The goal `decision` states, or `None` where it is no `Nat` or `Int` comparison: an order, an equality, or a disequality, or `Bool/not` of one, read as the comparison true exactly where it fails ([`sides`]). Read first, so its atoms are handed out before any fact's.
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
            None => (read_as(context, decision, true)?, decision.clone()),
        };
        let Some((carrier, relation, left, right)) = sides(&comparison) else {
            return Ok(None);
        };
        let (guard, negates) = match negation_of(&comparison) {
            Some(negated) => (negated.clone(), true),
            None => (decision.clone(), false),
        };
        // Read at `<=` whatever the goal's relation, since the form is asked for its atoms alone. A strict order's own would be over its left side's successor, a `1` written beside the reduced side, where a side with a literal of its own is one atom and what stands beside that literal is never read.
        let (form, read) = self.form(context, carrier, &left, &right)?;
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
            case: context.fresh(None),
        }))
    }

    /// Every fact the scope states: the hypotheses, their proof fields and the guards live now, what the operations they are read over define, and every natural monomial's non-negativity, the goal's included. `None` where one of `guards` ran out as it was read: it may have been read in part, so the scope is read again, by another reader, without it.
    pub fn collect(
        mut self,
        context: &mut Context,
        target: Option<&Target>,
        guards: &mut Guards,
    ) -> Result<Option<Facts>, Error> {
        profile!("entailment::collect");
        for (name, type_) in binders(context) {
            let read = self.read.facts.len();
            for Statement {
                stated,
                proof,
                origin,
            } in statements(context, &name, &type_)?
            {
                self.proposition(context, &stated, proof, origin)?;
            }
            self.tell_as_declared(context, &name, read)?;
        }
        // What the bound's own sides name states its fields too: a value a `let` would name is one the bound reads in place.
        let sides = target.map_or_else(Vec::new, |target| {
            vec![target.left.clone(), target.right.clone()]
        });
        for term in named(sides, &mut HashSet::new(), None) {
            self.read.defined.opened.insert(term.clone());
            for Statement {
                stated,
                proof,
                origin,
            } in fields_of(context, &term)?
            {
                self.proposition(context, &stated, proof, origin)?;
            }
        }
        if !self.guards(context, guards)? {
            return Ok(None);
        }
        self.definitions(context, target)?;
        // Last, so every monomial a fact or the goal was read over has been handed out.
        self.naturals(context, target)?;
        Ok(Some(self.read))
    }

    /// Tell the two bounds of an equation `name` holds, the facts from `read` on, as the type `name` was declared at states them, where the arm it stands in holds it at one term twice: an arm on an equation assumes it at its case, whose two sides are one, and what it says is in the type its author wrote. The facts are read as the arm has them, and told otherwise alone.
    ///
    /// One elaboration wrote for a function of its own ([`Context::handed`]) was declared to nobody, and is left as it says nothing.
    fn tell_as_declared(
        &mut self,
        context: &mut Context,
        name: &Free,
        read: usize,
    ) -> Result<(), Error> {
        let facts = &self.read.facts[read..];
        if facts.is_empty()
            || context.handed(name).is_some()
            || !facts.iter().all(|fact| says_nothing(&fact.stated))
        {
            return Ok(());
        }
        // The outermost binding of the name, those after it being the arms'.
        let declared = context
            .local_binders()
            .find(|(bound, _)| bound == name)
            .map(|(_, type_)| type_.clone())
            .expect("a binder in view is a local");
        let Some(Headed::Equation(_, left, right)) = headed(context, &declared)? else {
            return Ok(());
        };
        let sides = [(&left, &right), (&right, &left)];
        for (fact, (low, high)) in self.read.facts[read..].iter_mut().zip(sides) {
            fact.stated = comparison_of(fact.carrier, Comparison::AtMost, low, high);
        }

        Ok(())
    }

    /// A proposition `proof` inhabits: the facts it states, if it states any — read as a bound is, through the decision it equates with `true`, or as an equation. A type read here as a fact is one [`states_a_fact`](super::states_a_fact) answers for, which a report's writer keeps its tables by.
    fn proposition(
        &mut self,
        context: &mut Context,
        type_: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        self.read.whole.push((origin.clone(), type_.clone()));
        if let Some(decision) = held(context, type_)? {
            return self.decision(context, &decision, type_, proof, origin);
        }
        let reduced = reduce_with(context, type_)?;
        match goal_of(context, &reduced)? {
            Some(Goal::Decision(decision)) => {
                return self.decision(context, &decision, type_, proof, origin);
            }
            Some(Goal::Absurd) => return self.refutation(context, proof, origin),
            Some(Goal::Disjunction(_)) | None => {}
        }
        let equality = Global::Authored(context.syntax().equality.family.authored());
        if let Some([type_, left, right]) = equation_of(equality, &reduced)
            // The type parameter as elaborated names the carrier, `/std/Nat`, which reduces to the intrinsic it re-exports.
            && let Some(carrier) = Integral::of(&reduce_with(context, type_)?)
        {
            return self.equation(context, carrier, left, right, proof, origin);
        }
        self.read.passed.push((origin, type_.clone()));
        Ok(())
    }

    /// A decision `proof` shows `true`: a comparison, an equality, or a conjunction of them — at the spelling `decision` states, opened by its heads, and read reduced where that opens to none of them — and a decision negated twice, read as the decision by a split over `proof` ([`undone`]). One that reduces to `false` refutes the scope.
    ///
    /// **It asks for its own room on the stack** ([`recurse`]), since it goes round by each conjunct and by each pair of negations, as many as the fact computes to: `all(n, p)`, at a number written out, is one for each step to `0`.
    fn decision(
        &mut self,
        context: &mut Context,
        decision: &Term,
        stated: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        recurse(|| {
            match opened(context, decision)? {
                Some(Opened::Comparison(comparison)) if !is_settled(context, &comparison)? => {
                    return self.comparison(context, &comparison, stated, proof, origin);
                }
                Some(Opened::Conjunction(halves)) => {
                    let first_stated = held_as(context, &halves.first);
                    let states = [&first_stated, stated];
                    return self.conjunction(context, halves, states, proof, origin);
                }
                Some(Opened::Comparison(_)) | None => {}
            }
            let reduced = read_as(context, decision, true)?;
            if let Some(negated) = negation_of(&reduced) {
                let negated = read_as(context, negated, false)?;
                if let Some(twice) = negation_of(&negated) {
                    let twice = twice.clone();
                    let proof = undone(context, &twice, proof);
                    return self.decision(context, &twice, &twice, proof, origin);
                }
                if let Some(sides) = disjoined_in(context, decision, &negated)? {
                    return self.denied(context, sides, proof, origin);
                }
            }
            if let Some(halves) = conjoined_in(context, decision, &reduced)? {
                let first_stated = held_as(context, &halves.first);
                let states = [&first_stated, stated];
                return self.conjunction(context, halves, states, proof, origin);
            }
            match &*reduced {
                Subterm::Intrinsic(Intrinsic::Bool(false)) => {
                    self.refutation(context, proof, origin)
                }
                _ => self.comparison(context, &reduced, stated, proof, origin),
            }
        })
    }

    /// A comparison `proof` shows holds: a bound as it stands, one that fails as the bound its failing gives ([`Reader::failed`]), and an equality as the two bounds its equation gives.
    fn comparison(
        &mut self,
        context: &mut Context,
        comparison: &Term,
        stated: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        match sides(comparison) {
            Some((_, Comparison::AtMost, ..)) => {
                self.admit(context, comparison.clone(), proof, origin)
            }
            // A strict order is the negation of the bound the other way ([`sides`]).
            Some((carrier, Comparison::Less, high, low)) => {
                self.failed(context, carrier, &low, &high, proof, origin)
            }
            Some((carrier, Comparison::Equal, left, right))
                if let Some(lawful) = crossing(context, carrier) =>
            {
                let equation = crossed_through(context, lawful, &left, &right, proof);
                self.equation(context, carrier, &left, &right, equation, origin)
            }
            Some((carrier, Comparison::Unequal, left, right)) => {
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
            _ => self.one_of(context, comparison, true, stated, proof, origin),
        }
    }

    /// What `proof` shows of `decision`, a reduct that is no comparison, by its coming out as `holds` says: that one of two decisions comes out so, kept for the last reading ([`OneOf`]), where it is `||` and holds or `&&` and fails. `Bool/not` is read as what it negates coming out the other way: one that fails leaves a decision that holds, which is read as any that does. Any other is left unread.
    fn one_of(
        &mut self,
        context: &mut Context,
        decision: &Term,
        holds: bool,
        stated: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        if let Some(negated) = negation_of(decision) {
            if !holds {
                let proof = undone(context, negated, proof);

                return self.decision(context, negated, stated, proof, origin);
            }
            let reduced = read_as(context, negated, false)?;

            return recurse(|| self.one_of(context, &reduced, false, stated, proof, origin));
        }
        // Asked of the decision and not of the statement that it holds, whose one part is all of it.
        let written = held(context, stated)?;
        let written = written.as_ref().unwrap_or(stated);
        let parts = match holds {
            true => disjoined_in(context, written, decision)?,
            false => conjoined_in(context, written, decision)?,
        };
        match parts {
            Some(halves) => self.read.one_of.push(OneOf {
                halves,
                holds,
                proof,
                stated: stated.clone(),
                origin,
            }),
            None => self
                .read
                .unread
                .push(NotRead::whole(origin, stated.clone())),
        }

        Ok(())
    }

    /// The two parts of a conjunction `proof` holds, each beside what states it and proved from the whole ([`conjunct`]), and in turn those its second joins, for as long as what is left is known to state something by itself ([`Halves::further`]).
    fn conjunction(
        &mut self,
        context: &mut Context,
        mut halves: Halves,
        [first_stated, second_stated]: [&Term; 2],
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        let both = [&halves.first, &halves.second];
        let first_proof = conjunct(context, &mut self.embedded, both, false, proof.clone());
        let mut proof = conjunct(context, &mut self.embedded, both, true, proof);
        self.decision(
            context,
            &halves.first,
            first_stated,
            first_proof,
            origin.clone(),
        )?;
        while let Some(further) = halves.further(conjoins) {
            halves = further;
            let both = [&halves.first, &halves.second];
            // One the scope holds a fact of states nothing more, and is passed over as it is where a conjunction is opened by its heads ([`reached`]).
            if decided(context, &halves.first)? != Some(true) {
                let stated = held_as(context, &halves.first);
                let first_proof = conjunct(context, &mut self.embedded, both, false, proof.clone());
                self.decision(context, &halves.first, &stated, first_proof, origin.clone())?;
            }
            proof = conjunct(context, &mut self.embedded, both, true, proof);
        }

        self.decision(context, &halves.second, second_stated, proof, origin)
    }

    /// An equation `left = right` at `carrier`, proved by `proof`, as the two bounds it gives.
    fn equation(
        &mut self,
        context: &mut Context,
        carrier: Integral,
        left: &Term,
        right: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        let Some(le_of_eq) = bound_law(context, carrier, |laws| laws.le_of_eq) else {
            return Ok(());
        };
        let sym = context.syntax().equality.sym;
        if !in_scope(context, &[sym]) {
            return Ok(());
        }
        let bound = |left: &Term, right: &Term, proof: Lowered| {
            let arguments = [
                (Plicity::Implicit, embed(left)),
                (Plicity::Implicit, embed(right)),
                (Plicity::Explicit, proof),
            ];
            cited(le_of_eq, arguments)
        };
        let reversed = Lowered::apply_marked(
            global(sym),
            [
                (Plicity::Implicit, embed(&carrier.type_())),
                (Plicity::Implicit, embed(left)),
                (Plicity::Implicit, embed(right)),
                (Plicity::Explicit, proof.clone()),
            ],
        );
        let forward = comparison_of(carrier, Comparison::AtMost, left, right);
        let proof = bound(left, right, proof);
        self.admit(context, forward, proof, origin.clone())?;
        let backward = comparison_of(carrier, Comparison::AtMost, right, left);
        let reversed = bound(right, left, reversed);
        self.admit(context, backward, reversed, origin)
    }

    /// What a disjunction of two sides states where it fails, `proof` that its negation holds: that each side fails ([`disjunct`]), one that is a disjunction read so in turn, and a comparison as a guard's false arm is.
    fn denied(
        &mut self,
        context: &mut Context,
        mut halves: Halves,
        mut proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        loop {
            let both = [&halves.first, &halves.second];
            let first_proof = disjunct(context, &mut self.embedded, both, false, proof.clone());
            let second_proof = disjunct(context, &mut self.embedded, both, true, proof);
            self.fails(context, &halves.first, first_proof, origin.clone())?;
            match halves.further(disjoins) {
                Some(further) => (halves, proof) = (further, second_proof),
                None => return self.fails(context, &halves.second, second_proof, origin),
            }
        }
    }

    /// What `side` states by failing, which `proof` shows it does: a disjunction, that each of its sides fails, and a comparison as a guard's false arm does.
    fn fails(
        &mut self,
        context: &mut Context,
        side: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        let reduced = read_as(context, side, false)?;
        match reduced.as_bool() {
            // A side the scope decides says nothing by failing, or that no value is here.
            Some(false) => Ok(()),
            Some(true) => self.refutation(context, proof, origin),
            None => match disjoined_in(context, side, &reduced)? {
                Some(sides) => recurse(|| self.denied(context, sides, proof, origin)),
                None => self.guard(context, &reduced, false, side, proof, origin),
            },
        }
    }

    /// The split a statement of one of two decisions is, its cases given by the two where a disequality's are made by the order of its sides ([`Reader::distinct`]): on the first decision, whose case where it comes out as stated reads it so, and whose other case reads the second, which is then the one that does ([`remaining`]). Each is read as a statement of its own, so a side that is one of two in turn, or a disequality, is a split of that case alone. Whether it was opened.
    ///
    /// **One a side of which states nothing the view reads is left unread**, whole: the case of that side would add nothing, and what refutes it would refute the scope with no case opened.
    ///
    /// **What the second joins in turn is read as it is written, where that is known to state something by itself** ([`Halves::further`]): read afresh in each case, a chain of `n` alternatives would be asked at every one whether each of those after it does.
    fn either(&mut self, context: &mut Context, one_of: OneOf) -> Result<bool, Error> {
        let OneOf {
            halves,
            holds,
            proof,
            stated,
            origin,
        } = one_of;
        let joins: fn(&Term) -> Option<[&Term; 2]> = match holds {
            true => disjoins,
            false => conjoins,
        };
        // Where the scope decides the first it joins, it is read as it reduces, past that one.
        let further = match halves.further(joins) {
            Some(further) if decided(context, &further.first)?.is_none() => Some(further),
            _ => None,
        };
        let Halves { first, second, .. } = halves;
        let unread = self.read.unread.len();
        let [case, rest] = [(); 2].map(|()| context.fresh(None));
        let shown = Lowered::free_var(&case);
        let left = Remaining {
            name: rest,
            statement: case_of(context, self.embedded.embed(&second), holds),
            proof: remaining(
                context,
                &mut self.embedded,
                [&first, &second],
                holds,
                proof,
                shown.clone(),
            ),
        };
        let mut comes_out =
            |context: &mut Context, side: &Term, joined: Option<Halves>, proof: Lowered| {
                let origin = origin.clone();
                let mut case = self.case(context, |reader, context| match joined {
                    Some(halves) => {
                        reader.read.one_of.push(OneOf {
                            halves,
                            holds,
                            proof,
                            stated: stated.clone(),
                            origin,
                        });
                        Ok(())
                    }
                    None => reader.comes_out(context, side, holds, proof, origin),
                })?;
                case.tell(&stated);
                Ok::<_, Error>(case)
            };
        let its = comes_out(context, &first, None, shown)?;
        let mut other = comes_out(context, &second, further, Lowered::free_var(&rest))?;
        if its.is_silent() || other.is_silent() {
            self.read.unread.truncate(unread);
            self.read.unread.push(NotRead {
                origin,
                stated,
                sides: Some([(first, !its.is_silent()), (second, !other.is_silent())]),
            });

            return Ok(false);
        }
        other.remaining.push(left);
        let (stands, falls) = match holds {
            true => (its, other),
            false => (other, its),
        };

        self.open(context, first, case, stands, falls)?;

        Ok(true)
    }

    /// What `decision` states by coming out as `holds` says, which `proof` shows it does.
    fn comes_out(
        &mut self,
        context: &mut Context,
        decision: &Term,
        holds: bool,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        match holds {
            true => {
                let stated = held_as(context, decision);
                self.decision(context, decision, &stated, proof, origin)
            }
            false => self.fails(context, decision, proof, origin),
        }
    }

    /// What `read` reads as one case of a split, apart from the scope's: its facts, and as splits of the case what it kept for a later reading, which is read here since nothing after the case may.
    fn case(
        &mut self,
        context: &mut Context,
        read: impl FnOnce(&mut Self, &mut Context) -> Result<(), Error>,
    ) -> Result<SplitCase, Error> {
        let facts = std::mem::take(&mut self.read.facts);
        let splits = std::mem::take(&mut self.read.splits);
        let kept = std::mem::take(&mut self.read.kept);
        let one_of = std::mem::take(&mut self.read.one_of);
        let result = read(self, context).and_then(|()| {
            for kept in std::mem::take(&mut self.read.kept) {
                self.last(context, kept)?;
            }
            for one_of in std::mem::take(&mut self.read.one_of) {
                recurse(|| self.either(context, one_of))?;
            }
            Ok(())
        });
        let case = SplitCase {
            facts: std::mem::replace(&mut self.read.facts, facts),
            splits: std::mem::replace(&mut self.read.splits, splits),
            remaining: Vec::new(),
        };
        self.read.kept = kept;
        self.read.one_of = one_of;

        result.map(|()| case)
    }

    /// The guards live now — the arm's at insertion, the birth's at a retry, since the caller installed those.
    ///
    /// **A guard's fact is proved at the spelling reduction gives the guard.** `qed` checks against a guard wherever the arm's equation answers the statement it is given, and an equation answers every term of its key's type that conversion holds equal to the key (`reduce`'s `refined_reduct`), so the fact is written over the guard's reduct, taken in the view the guard's own spelling is settled in ([`Context::settling`]), so that the arm does not answer `true` for it and the guards assumed before it do answer: `i < m` written through `Ord` is read as the `Nat/lt` comparison it reduces to. A conjunction in its true arm is the guard read from its written spelling, opened by its heads ([`opened`]) — `Char/is_ascii_upper(c)` through the `in_range` call it makes to the conjunction that defines it — and from its reduct where they open to none, as a match a guard assumed before it decides. A range check in its false arm is read by its reduct like any other guard: a comparison where the check is from zero, its lower bound folding away.
    ///
    /// A guard that is no comparison there is read again with the arms inside its own in view, `r.a < 3 && r.b < 3` being `r.b < 3` in an arm on `r.a` at `0`: read as it stood before them, its second half would come back decided, by the guard itself.
    ///
    /// A guard written through a concept is recorded as written and as the dispatch resolves, two spellings of one fact, and is read once.
    ///
    /// Each is read on the allowance `guards` gives it. `false` where one ran out, which may have been read in part.
    fn guards(&mut self, context: &mut Context, guards: &mut Guards) -> Result<bool, Error> {
        let entries = context
            .visible_scrutinee_entries()
            .map(|(name, entry)| {
                (
                    name,
                    entry.original.clone(),
                    entry.value.clone(),
                    entry.passed.clone(),
                )
            })
            .collect::<Vec<_>>();

        let mut read = Vec::new();
        for (name, original, value, passed) in entries {
            let Subterm::Intrinsic(Intrinsic::Bool(case)) = &*value else {
                continue;
            };
            if guards.passes(&name) {
                continue;
            }
            let answered = guards.read(context, &name, &original, |context| {
                self.live_guard(context, &name, &original, *case, passed, &mut read)
            })?;
            if answered.is_none() {
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// The guard `name` names, `original` as its arm wrote it and `case` the case its arm took, `read` holding the spelling of each read before it.
    fn live_guard(
        &mut self,
        context: &mut Context,
        name: &EntryName,
        original: &Term,
        case: bool,
        passed: Option<(usize, Passed)>,
        read: &mut Vec<(usize, usize, Term)>,
    ) -> Result<(), Error> {
        // Read here, since the view the guard is settled in withholds what the arm solved.
        let written = arm_spelling(context, original);
        let mut read_guard = GuardRead::own(context, name, &written, case)?;
        // One of two things, or a match that waits, may be one thing by what the arms inside its own say, which the guard then answers by itself.
        if sides(&read_guard.reduct).is_none()
            && let Some(left) = GuardRead::left(context, name, &written, case)?
        {
            read_guard = left;
        }
        let GuardRead {
            reached,
            reduct: spelled,
        } = read_guard;
        let spelling = (name.depth(), name.equation(), spelled.clone());
        if read.contains(&spelling) {
            return Ok(());
        }
        read.push(spelling);
        let origin = match passed {
            Some((depth, passed)) => Origin::Key {
                subject: passed.subject.into(),
                key: Valued::Literal(passed.key),
                tested: passed.tested,
                place: [depth, passed.place],
            },
            None => Origin::Guard {
                written: original.clone().into(),
                case,
                reduct: spelled.clone().into(),
            },
        };
        self.read.whole.push((origin.clone(), original.clone()));
        let conjunction = halves(context, &written, reached, &spelled)?;
        // What fails here: the guard in its false arm, and in its true one what it negates.
        let failing = match (case, negation_of(&spelled)) {
            (false, _) => Some(spelled.clone()),
            (true, Some(negated)) => Some(read_as(context, negated, false)?),
            (true, None) => None,
        };
        let denied = match &failing {
            Some(failing) => disjoined_in(context, &written, failing)?,
            None => None,
        };
        match (conjunction, denied) {
            (Some(halves), _) if case => {
                let proof = qed(context);
                let [first, second] = [halves.first.clone(), halves.second.clone()];
                self.conjunction(context, halves, [&first, &second], proof, origin)?;
            }
            (_, Some(sides)) => {
                let proof = qed(context);
                self.denied(context, sides, proof, origin)?;
            }
            _ => {
                let proof = qed(context);
                self.guard(context, &spelled, case, &written, proof, origin)?;
            }
        }
        Ok(())
    }

    /// A side of the goal's disjunction, read as failing: what it states where it came back `false`, as a guard's false arm is read, by `case`, the variable the proof's split on it puts for that. Whether it is a comparison the fragment reads, as its spelling opens to one or its reduct is.
    pub fn failing(
        &mut self,
        context: &mut Context,
        side: &Term,
        case: Free,
    ) -> Result<bool, Error> {
        let comparison = match opened(context, side)? {
            Some(Opened::Comparison(comparison)) => comparison,
            _ => {
                let reduced = read_as(context, side, false)?;
                match sides(&reduced) {
                    Some(_) => reduced,
                    None => return Ok(false),
                }
            }
        };
        let failing = Lowered::free_var(&case);
        self.guard(context, &comparison, false, side, failing, Origin::Disjunct)?;
        Ok(true)
    }

    /// One comparison guard, by the case it took, which `proof` is a proof of.
    fn guard(
        &mut self,
        context: &mut Context,
        comparison: &Term,
        case: bool,
        written: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        let Some((carrier, relation, left, right)) = sides(comparison) else {
            return self.one_of(context, comparison, case, written, proof, origin);
        };
        // A negation's false arm states what it negates, negated twice.
        let proof = match negation_of(comparison) {
            Some(negated) if !case => undone(context, negated, proof),
            _ => proof,
        };
        match (relation, case) {
            (Comparison::AtMost, true) => self.admit(context, comparison.clone(), proof, origin),
            // A strict order is the negation of the bound the other way ([`sides`]), which holds in the negation's false arm.
            (Comparison::Less, false) => {
                let bound = comparison_of(carrier, Comparison::AtMost, &right, &left);
                self.admit(context, bound, proof, origin)
            }
            (Comparison::AtMost, false) => {
                self.failed(context, carrier, &left, &right, proof, origin)
            }
            (Comparison::Less, true) => self.failed(context, carrier, &right, &left, proof, origin),
            (Comparison::Equal, true) if let Some(lawful) = crossing(context, carrier) => {
                let equation = crossed_through(context, lawful, &left, &right, proof);
                self.equation(context, carrier, &left, &right, equation, origin)
            }
            // An equality's false arm, and an inequality's true one, is a disequality, and an inequality's false arm is the equation: each kept for the last reading.
            (Comparison::Equal | Comparison::Unequal, _) => {
                self.read.kept.push(Kept {
                    carrier,
                    left,
                    right,
                    apart: (relation == Comparison::Equal) != case,
                    proof,
                    stated: written.clone(),
                    origin,
                });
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
            self.read
                .unread
                .push(NotRead::whole(kept.origin, kept.stated));
            return Ok(());
        };
        let (left, right) = (kept.left, kept.right);
        let equation = crossed_through(context, lawful, &left, &right, kept.proof);
        self.equation(context, kept.carrier, &left, &right, equation, kept.origin)
    }

    /// A disequality `a != b`, by what the scope says of the order of its two sides.
    ///
    /// - **Reduction decides the order**: where `a <= b` reduces to `true` the bound is `a < b`, by `lt_of_le_ne`, and where it reduces to `false` it is `b < a`, by the law a failed bound is read by ([`Reader::failed`]); and the same of `b <= a`, by `lt_of_ge_ne`, as `0 <= n` does and `n != 0` is then `0 < n`. Each law is stated over the two sides as the scope states them apart, so the proof it takes is the scope's own.
    /// - **It does not**: the split on `a <= b`, whose case that holds adds `a < b` and whose case that fails adds `b < a`, opened only where the search needs it, as `omega` splits a disjunction ([`Reader::open`]).
    fn distinct(&mut self, context: &mut Context, kept: Kept) -> Result<(), Error> {
        let (carrier, a, b) = (kept.carrier, &kept.left, &kept.right);
        let (Some(lt_of_le_ne), Some(lt_of_ge_ne)) = (
            bound_law(context, carrier, |laws| laws.lt_of_le_ne),
            bound_law(context, carrier, |laws| laws.lt_of_ge_ne),
        ) else {
            self.read
                .unread
                .push(NotRead::whole(kept.origin, kept.stated));
            return Ok(());
        };
        let ascending = ([a, b], lt_of_le_ne);
        let descending = ([b, a], lt_of_ge_ne);
        let loose = |low: &Term, high: &Term| comparison_of(carrier, Comparison::AtMost, low, high);
        // `case` proves `low <= high`: the two apart, so `low < high` by `law`.
        let held = |reader: &mut Self,
                    context: &mut Context,
                    ([low, high], law): ([&Term; 2], SyntaxName),
                    case| {
            let arguments = [embed(a), embed(b), case, kept.proof.clone()];
            let proof = cited_at(law, arguments);
            let bound = comparison_of(carrier, Comparison::Less, low, high);
            reader.admit(context, bound, proof, kept.origin.clone())
        };
        // `case` proves that it fails: `high < low`.
        let failed = |reader: &mut Self, context: &mut Context, [low, high]: [&Term; 2], case| {
            reader.failed(context, carrier, low, high, case, kept.origin.clone())
        };
        for order in [ascending, descending] {
            let ([low, high], _) = order;
            let computed = qed(context);
            match &*reduce_with(context, &loose(low, high))? {
                Subterm::Intrinsic(Intrinsic::Bool(true)) => {
                    return held(self, context, order, computed);
                }
                Subterm::Intrinsic(Intrinsic::Bool(false)) => {
                    return failed(self, context, [low, high], computed);
                }
                _ => {}
            }
        }
        let case = context.fresh(None);
        let proof = Lowered::free_var(&case);
        let mut holds = self.case(context, |reader, context| {
            held(reader, context, ascending, proof.clone())
        })?;
        let mut fails = self.case(context, |reader, context| {
            failed(reader, context, [a, b], proof)
        })?;
        // Neither case's bound is what the scope states: a report names the disequality, once for the two.
        let stated = comparison_of(carrier, Comparison::Unequal, a, b);
        for case in [&mut holds, &mut fails] {
            case.tell(&stated);
        }
        self.open(context, loose(a, b), case, holds, fails)
    }

    /// What the operations the facts and the goal are read over define, until a reading meets no new one: a magnitude's cases hold its operand, which may be a widened truncated subtraction, a subtraction's cases hold its operands, which may be magnitudes, and an integer narrowed is its operand, which may hold either.
    ///
    /// A quotient and a remainder are read as the atoms they are, at `Int` as at `Nat`: what Euclid's two facts state of them is asked for later ([`Reader::divisions`]).
    fn definitions(&mut self, context: &mut Context, target: Option<&Target>) -> Result<(), Error> {
        loop {
            let subtracted = self.subtractions(context, target)?;
            let magnitudes = self.magnitudes(context, target)?;
            let narrowed = self.narrowings(context, target)?;
            if !subtracted && !magnitudes && !narrowed {
                return Ok(());
            }
        }
    }

    /// What Euclid's two facts state of the quotients and remainders among the atoms read so far, those of the goal first, until the search has read [`DIVISIONS`] that state something not held: by a divisor written as a number both of them, and by any other that the remainder is below it alone, the other naming a product.
    ///
    /// **Of the values `found`, where a search left any, those they break**: each quotient and remainder they give another number than it comes to at the variables' own. Where they break none, whole numbers satisfy what the others state too, and nothing is read. Values that are not whole, or where a product is named, which is an unknown of its own to a search, may be no program's, so the others are read then.
    ///
    /// **Where more are left than may be read, those the facts join to the goal are read first** ([`Relevance::joined`]), as a goal's own facts are asked first, however many others stand ahead of them. An empty proposition follows from any fact, so all are joined to it.
    fn divisions(
        &mut self,
        context: &mut Context,
        target: Option<&Target>,
        found: Option<&[(Monomial, Rational)]>,
    ) -> Result<Divided, Error> {
        let found = found.unwrap_or_default();
        let given = found
            .iter()
            .filter_map(|(monomial, value)| match monomial.atoms() {
                [atom] => Some((*atom, value.integer()?.clone())),
                _ => None,
            })
            .collect::<Vec<_>>();
        let whole = given.len() == found.len();
        let values = given
            .iter()
            .map(|(atom, value)| (self.atoms.term(*atom).clone(), value.clone()))
            .collect::<Vec<_>>();
        let variables = variables_at(context, &values)?;
        let (mut broken, mut kept) = (Vec::new(), Vec::new());
        for atom in self.met(target) {
            let node = self.atoms.term(atom).clone();
            let Some(division) = Division::of(&node) else {
                continue;
            };
            let literal = constant(&reduce_with(context, &division.divisor)?);
            if !literal && !division.remainder {
                continue;
            }
            let keeps = match given.iter().find(|(held, _)| *held == atom) {
                // One long to compute at these values is not known to keep them, and is read. On an allowance of its own, since it may have nothing to do with the bound.
                Some((_, value)) => {
                    let closed = node.substitute(&variables);
                    let comes = context.within_first_allowance(&closed, |context| {
                        comes_to(context, &closed, value)
                    })?;

                    comes == Some(true)
                }
                None => false,
            };
            match keeps {
                true => kept.push((node, division, literal)),
                false => broken.push((node, division, literal)),
            }
        }
        broken.retain(|(_, division, _)| !self.is_divided(division));
        kept.retain(|(_, division, _)| !self.is_divided(division));
        let mut pending = match broken.is_empty() && !whole {
            true => kept,
            false => broken,
        };
        let joined = match target {
            Some(target) if pending.len() > DIVISIONS - self.read.defined.divisions => {
                Some(self.read.joining(target, self.atoms).joined())
            }
            _ => None,
        };
        let is_joined = |operation: &Term| {
            joined
                .as_ref()
                .is_none_or(|joined| joined.contains(operation))
        };
        pending.sort_by_key(|(operation, ..)| !is_joined(operation));

        let mut told = false;
        for (operation, division, literal) in pending {
            // A quotient and its remainder are one division.
            if self.is_divided(&division) {
                continue;
            }
            let euclid = self.euclid(context, &division, literal)?;
            if let Some((facts, _)) = &euclid
                && self.read.defined.divisions == DIVISIONS
            {
                return Ok(match told {
                    true => Divided::Read,
                    false => Divided::Capped(Box::new(Undivided {
                        bound: DIVISIONS,
                        joined: is_joined(&operation),
                        operation: operation.into(),
                        facts: facts.clone().into(),
                    })),
                });
            }
            self.read
                .defined
                .divided
                .push((division.dividend, division.divisor));
            if let Some((_, gained)) = euclid {
                self.read.defined.divisions += 1;
                self.read.facts.extend(gained);
                told = true;
            }
        }

        Ok(match told {
            true => Divided::Read,
            false => Divided::Nothing,
        })
    }

    /// Whether `division` was asked what it states.
    fn is_divided(&self, division: &Division) -> bool {
        self.read.defined.divided.iter().any(|(dividend, divisor)| {
            (dividend, divisor) == (&division.dividend, &division.divisor)
        })
    }

    /// What states Euclid's two facts of `division`, the value of its carrier's law an author binds, and those of its proof fields that are not held, an equation left out where the divisor is no `literal`. `None` where there is none, and where the law is not in scope.
    ///
    /// The call is handed the proof the operation carries that its divisor is not zero, since nothing is asked of the procedure from inside it. One that stands under an arm of its own does not elaborate here, and states nothing.
    fn euclid(
        &mut self,
        context: &mut Context,
        division: &Division,
        literal: bool,
    ) -> Result<Option<(Term, Vec<Fact>)>, Error> {
        let entailment = context.syntax().entailment;
        let law = match division.carrier {
            Integral::Natural => entailment.natural.div_mod,
            Integral::Integer => entailment.integer.div_mod,
        };
        if !in_scope(context, &[law]) {
            return Ok(None);
        }
        // The operation holds that whatever is so of `true` is so of its decision (`curios_core`'s `known`), and the library asks for the claim: that said of `Holds`.
        let holds = global(context.syntax().proof.holds);
        let claim = Lowered::apply(embed(&division.non_zero), [holds, qed(context)]);
        let call = cited(
            law,
            [
                (Plicity::Explicit, embed(&division.dividend)),
                (Plicity::Explicit, embed(&division.divisor)),
                (Plicity::Implicit, claim),
            ],
        );
        let Some(call) = super::stated(context, &call)? else {
            return Ok(None);
        };
        let call = zonk_solved_term_metas(context, &call);
        let equality = Global::Authored(context.syntax().equality.family.authored());
        let mut gained = Vec::<Fact>::new();
        for Statement {
            stated: statement,
            proof,
            ..
        } in fields_of(context, &call)?
        {
            if !literal && equation_of(equality, &statement).is_some() {
                continue;
            }
            let read = self.apart(context, |reader, context| {
                reader.proposition(context, &statement, proof, Origin::Definition)
            })?;
            for fact in read {
                let mut held = self.read.facts.iter().chain(&gained);
                if !held.any(|held| held.form == fact.form) {
                    gained.push(fact);
                }
            }
        }

        Ok((!gained.is_empty()).then_some((call, gained)))
    }

    /// Each `abs` of an `Int` among the atoms read so far, through what every case states, by `/std/Int/linear/abs_at_least` and `abs_at_least_negated`, and through the cases its operand's sign makes: it splits on `+0 <= a`, where it holds the magnitude widened is `a`, and where it fails it is `a` negated. Whether it read one.
    ///
    /// Conversion decides it from its operand as a term and reads no fact, so this is where a bound over one meets what the scope says of its operand.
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
            integer.bound.le_of_eq,
            context.syntax().equality.sym,
        ];
        let mut pending: Vec<Term> = Vec::new();
        for atom in self.met(target) {
            let node = self.atoms.term(atom).clone();
            let magnitude = matches!(&*node, Subterm::Intrinsic(Intrinsic::IntAbs(_)));
            if magnitude && !self.read.defined.signed.contains(&node) && !pending.contains(&node) {
                pending.push(node);
            }
        }

        // Asked for only here, so a declaration none of whose proofs reads a magnitude has not read its lemmas.
        if pending.is_empty() || !in_scope(context, &names) {
            return Ok(false);
        }

        let zero = Integral::Integer.literal(0u32);
        for node in pending {
            self.read.defined.signed.push(node.clone());
            let Subterm::Intrinsic(Intrinsic::IntAbs(a)) = &*node else {
                continue;
            };
            // What every case states, by a lemma conversion cannot stand in for, read beside the cases and asked before any of them is opened ([`Facts::common`]): a bound that turns on no case opens none.
            let widened = Term::intrinsic(Intrinsic::NatToInt(node.clone()));
            let negated = Term::intrinsic(Intrinsic::IntSub(zero.clone(), a.clone()));
            let every = [
                (
                    Term::intrinsic(Intrinsic::IntLe(a.clone(), widened.clone())),
                    integer.abs_at_least,
                ),
                (
                    Term::intrinsic(Intrinsic::IntLe(negated, widened)),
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
            let guard = Term::intrinsic(Intrinsic::IntLe(zero.clone(), a.clone()));
            self.cases(context, guard, |reader, context, holds, proof| {
                reader.magnitude(context, a, holds, proof)
            })?;
        }
        Ok(true)
    }

    /// Each `Int/to_nat(a)` among the atoms read so far, through what it is: widened, it is `a`. One equation and no case, since the term holds its own proof of `+0 <= a`. Whether it read one.
    ///
    /// **The widened side is read over the atom and never off its term.** `Int/of_nat(Int/to_nat(a))` reduces to `a`, so read as a statement's side is ([`Reader::form`]) the equation would say that `a` is `a`. That it reduces is what proves it, by `Eq/refl()`.
    fn narrowings(
        &mut self,
        context: &mut Context,
        target: Option<&Target>,
    ) -> Result<bool, Error> {
        let le_of_eq = context.syntax().entailment.integer.bound.le_of_eq;
        let refl = context.syntax().equality.refl;
        let mut pending: Vec<(Term, Term)> = Vec::new();
        for atom in self.met(target) {
            let node = self.atoms.term(atom);
            if let Subterm::Intrinsic(Intrinsic::IntToNat { int, .. }) = &**node
                && !self.read.defined.narrowed.contains(node)
            {
                pending.push((node.clone(), int.clone()));
            }
        }

        // Asked for only here, as a magnitude's are.
        if pending.is_empty() || !in_scope(context, &[le_of_eq, refl]) {
            return Ok(false);
        }

        for (node, int) in pending {
            self.read.defined.narrowed.push(node.clone());
            let (natural, low) = self.reading(context, Integral::Natural, &node)?;
            let (integer, high) = self.reading(context, Integral::Integer, &int)?;
            let widened = (
                Term::intrinsic(Intrinsic::NatToInt(node)),
                natural.widened(),
                low,
            );
            let operand = (int, integer, high);
            for [(left, first, low), (right, second, high)] in
                [[&widened, &operand], [&operand, &widened]]
            {
                let same = Lowered::apply(global(refl), Vec::<Lowered>::new());
                let arguments = [
                    (Plicity::Implicit, embed(left)),
                    (Plicity::Implicit, embed(right)),
                    (Plicity::Explicit, same),
                ];
                self.read.facts.push(Fact {
                    origin: Origin::Definition,
                    stated: comparison_of(Integral::Integer, Comparison::AtMost, left, right),
                    carrier: Integral::Integer,
                    left: left.clone(),
                    right: right.clone(),
                    read: [first.clone(), second.clone()],
                    form: LinearForm::difference(low.clone(), high.clone()),
                    proof: cited(le_of_eq, arguments),
                });
            }
        }
        Ok(true)
    }

    /// The two cases of `guard`, each read by `read` under whether the guard holds and a proof of it: as the scope's where the scope decides the guard, and otherwise as a split the search opens where it needs it.
    fn cases(
        &mut self,
        context: &mut Context,
        guard: Term,
        mut read: impl FnMut(&mut Self, &mut Context, bool, Lowered) -> Result<(), Error>,
    ) -> Result<(), Error> {
        match &*reduce_with(context, &guard)? {
            Subterm::Intrinsic(Intrinsic::Bool(holds)) => {
                let proof = qed(context);
                let SplitCase { facts, splits, .. } = self.case(context, |reader, context| {
                    read(reader, context, *holds, proof)
                })?;
                self.read.facts.extend(facts);
                self.read.splits.extend(splits);

                Ok(())
            }
            _ => {
                let case = context.fresh(None);
                let [holds, fails] = [true, false].map(|holds| {
                    self.case(context, |reader, context| {
                        read(reader, context, holds, Lowered::free_var(&case))
                    })
                });
                self.open(context, guard, case, holds?, fails?)
            }
        }
    }

    /// One case of `abs(a)` on `+0 <= a`. Where it holds: that, and `Int/of_nat(abs(a)) = a` by `Int/abs/of_non_neg`. Where it fails: `a < +0`, and `Int/of_nat(abs(a)) = +0 - a` by `Int/abs/of_neg`.
    fn magnitude(
        &mut self,
        context: &mut Context,
        a: &Term,
        holds: bool,
        proof: Lowered,
    ) -> Result<(), Error> {
        let integer = context.syntax().entailment.integer;
        let zero = Integral::Integer.literal(0u32);
        let widened = Term::intrinsic(Intrinsic::NatToInt(Term::intrinsic(Intrinsic::IntAbs(
            a.clone(),
        ))));
        let origin = Origin::Definition;
        match holds {
            true => {
                let guard = Term::intrinsic(Intrinsic::IntLe(zero, a.clone()));
                self.admit(context, guard, proof.clone(), Origin::Definition)?;
                let equation = Lowered::apply(global(integer.abs_of_non_neg), [embed(a), proof]);
                self.equation(context, Integral::Integer, &widened, a, equation, origin)
            }
            false => {
                let Some(below) = of_failed(context, Integral::Integer, &zero, a, proof) else {
                    return Ok(());
                };
                let guard = comparison_of(Integral::Integer, Comparison::Less, a, &zero);
                self.admit(context, guard, below.clone(), Origin::Definition)?;
                let equation = Lowered::apply(global(integer.abs_of_neg), [embed(a), below]);
                let negated = Term::intrinsic(Intrinsic::IntSub(zero, a.clone()));
                self.equation(
                    context,
                    Integral::Integer,
                    &widened,
                    &negated,
                    equation,
                    origin,
                )
            }
        }
    }

    /// Each value among the atoms read so far that a decision may choose and that is not looked at yet, with the carrier it is an atom of: a call reduction kept folded, and the match itself where a `let` names it or a bound writes it in place.
    fn unlooked(&self, target: Option<&Target>) -> Vec<(Integral, Term)> {
        let mut values = Vec::new();
        for atom in self.met(target) {
            let value = self.atoms.term(atom);
            if !(value.is_call() || matches!(&**value, Subterm::Match(_)))
                || self.read.defined.chosen.contains(value)
            {
                continue;
            }
            values.push((atom.carrier(), value.clone()));
        }

        values
    }

    /// `value` through the two cases of the decision that chooses it, where what it computes to is a match on one: in each, what the decision says by coming out so, and that `value` is that arm. Whether it is such a value.
    ///
    /// It is read off what the value computes to, so `/std/Nat/min` is read as any program's own definition is. A call of a recursion's member stays folded ([`unfolded_with`]), so what opening one hands out is opened in turn and ends.
    ///
    /// **An arm that stands only under its own case is not read.** An arm is elaborated knowing the case it is of, and one that needs it, as `match i < n | true => List/get(xs, i) | false => 0 end` does, states nothing outside it, so its value is left the atom it is.
    fn choice(
        &mut self,
        context: &mut Context,
        carrier: Integral,
        value: &Term,
    ) -> Result<bool, Error> {
        self.read.defined.chosen.push(value.clone());
        let equality = context.syntax().equality;
        if !in_scope(context, &[equality.family, equality.refl, equality.sym]) {
            return Ok(false);
        }
        let opened = unfolded_with(context, value)?;
        let opened = zonk_solved_term_metas(context, &opened);
        let Subterm::Match(Match {
            head,
            cases:
                Cases::Bool {
                    false_case,
                    true_case,
                },
            ..
        }) = &*opened
        else {
            return Ok(false);
        };
        let arms = [false_case, true_case];
        for arm in arms {
            if !elaborates(context, &embed(arm))? {
                return Ok(false);
            }
        }

        self.cases(context, head.clone(), |reader, context, holds, proof| {
            reader.comes_out(context, head, holds, proof.clone(), Origin::Definition)?;
            let arm = arms[usize::from(holds)];
            let equation = taken(context, carrier, head, arms, holds, proof);
            reader.equation(context, carrier, value, arm, equation, Origin::Definition)
        })?;

        Ok(true)
    }

    /// Each truncated subtraction `a - b` among the atoms read so far, through the cases its definition makes: `b <= a`, where `b + (a - b) = a`, and `a < b`, where `a - b <= 0`. A case the scope already decides — under a guard, or where `b <= a` reduces to a truth value — is read as facts; otherwise the cases are kept as a split the search opens where it needs one, beside what both of them state — `a - b <= a`, by `sub_le`, and `a <= b + (a - b)`, by `le_add_sub` — which the search asks before it opens a case ([`Facts::common`]): a bound that does not turn on the case opens no split, where a sum of `n` subtractions would open `2ⁿ` cases. Whether it read one.
    fn subtractions(
        &mut self,
        context: &mut Context,
        target: Option<&Target>,
    ) -> Result<bool, Error> {
        let natural = context.syntax().entailment.natural;
        let names = [
            natural.add_back,
            natural.le_of_lt,
            natural.le_add_l,
            natural.le_add_sub,
            natural.sub_le,
            context.syntax().equality.sym,
        ];
        let mut pending: Vec<(Term, Term)> = Vec::new();
        for atom in self.met(target) {
            if let Subterm::Intrinsic(Intrinsic::NatSub(a, b)) = &**self.atoms.term(atom) {
                let operands = (a.clone(), b.clone());
                if !self.read.defined.subtracted.contains(&operands) && !pending.contains(&operands)
                {
                    pending.push(operands);
                }
            }
        }

        // Asked for only here, as a magnitude's are.
        if pending.is_empty() || !in_scope(context, &names) {
            return Ok(false);
        }

        for (a, b) in pending {
            self.read.defined.subtracted.push((a.clone(), b.clone()));
            let guard = Term::intrinsic(Intrinsic::NatLe(b.clone(), a.clone()));
            match &*reduce_with(context, &guard)? {
                Subterm::Intrinsic(Intrinsic::Bool(true)) => {
                    let proof = qed(context);
                    self.exact(context, &a, &b, proof)?
                }
                Subterm::Intrinsic(Intrinsic::Bool(false)) => {
                    let proof = qed(context);
                    self.truncated(context, &a, &b, proof)?
                }
                _ => {
                    let difference = Term::intrinsic(Intrinsic::NatSub(a.clone(), b.clone()));
                    let within = Term::intrinsic(Intrinsic::NatLe(difference.clone(), a.clone()));
                    let raised = Term::intrinsic(Intrinsic::NatLe(
                        a.clone(),
                        Term::intrinsic(Intrinsic::NatAdd(b.clone(), difference)),
                    ));
                    let operands = [embed(&a), embed(&b)];
                    let lower = cited_at(natural.le_add_sub, operands.clone());
                    let reached = cited_at(natural.le_add_l, operands);
                    let operands = [embed(&a), embed(&b), embed(&a), reached];
                    let upper = cited_at(natural.sub_le, operands);
                    let both = self.apart(context, |reader, context| {
                        reader.admit(context, within, upper, Origin::Definition)?;
                        reader.admit(context, raised, lower, Origin::Definition)
                    })?;
                    self.read.common.extend(both);
                    let case = context.fresh(None);
                    let proof = Lowered::free_var(&case);
                    let holds = self.case(context, |reader, context| {
                        reader.exact(context, &a, &b, proof.clone())
                    })?;
                    let fails = self.case(context, |reader, context| {
                        reader.truncated(context, &a, &b, proof)
                    })?;
                    self.open(context, guard, case, holds, fails)?;
                }
            }
        }
        Ok(true)
    }

    /// The case of `a - b` that does not truncate: `b <= a`, and `b + (a - b) = a` by `add_back`, each from `proof`, of `b <= a`.
    fn exact(
        &mut self,
        context: &mut Context,
        a: &Term,
        b: &Term,
        proof: Lowered,
    ) -> Result<(), Error> {
        let add_back = context.syntax().entailment.natural.add_back;
        let guard = Term::intrinsic(Intrinsic::NatLe(b.clone(), a.clone()));
        self.admit(context, guard, proof.clone(), Origin::Definition)?;
        let operands = [embed(b), embed(a), proof];
        let cancelled = cited_at(add_back, operands);
        let subtracted = Term::intrinsic(Intrinsic::NatSub(a.clone(), b.clone()));
        let summed = Term::intrinsic(Intrinsic::NatAdd(b.clone(), subtracted));
        let origin = Origin::Definition;
        self.equation(context, Integral::Natural, &summed, a, cancelled, origin)
    }

    /// The case that truncates, `failed` a proof that `b <= a` fails: `a < b`, which that gives ([`of_failed`]), and `a - b <= 0`, by `sub_le` from `a <= b`, the same bound loosened by `le_of_lt`.
    fn truncated(
        &mut self,
        context: &mut Context,
        a: &Term,
        b: &Term,
        failed: Lowered,
    ) -> Result<(), Error> {
        let natural = context.syntax().entailment.natural;
        let Some(below) = of_failed(context, Integral::Natural, b, a, failed) else {
            return Ok(());
        };
        let guard = comparison_of(Integral::Natural, Comparison::Less, a, b);
        self.admit(context, guard, below.clone(), Origin::Definition)?;
        let loosened = cited_at(natural.le_of_lt, [embed(a), embed(b), below]);
        let zero = Integral::Natural.literal(0u32);
        // `a <= b` is `a <= b + 0` by `+`'s own equation.
        let operands = [embed(a), embed(b), embed(&zero), loosened];
        let truncated = cited_at(natural.sub_le, operands);
        let subtracted = Term::intrinsic(Intrinsic::NatSub(a.clone(), b.clone()));
        let truncation = Term::intrinsic(Intrinsic::NatLe(subtracted, zero));
        self.admit(context, truncation, truncated, Origin::Definition)
    }

    /// The split on `guard`, with the facts each of its cases adds: opened, or joined to the split already open on a comparison whose arm answers `guard` ([`answers_guard`]).
    ///
    /// **Two guards that are one comparison to conversion are one split.** A case of a split on `a <= f(b + c)` is one of `a <= f(c + b)`, conversion holding the two one, and a second split opened inside it would have a case no value reaches. So two truncated subtractions over one pair written two ways share one split, and what the search opens for one it has for both. Two comparisons that only follow from each other, `a + c <= b + c` and `a <= b`, are two splits.
    ///
    /// **A split neither case of which can stand is searched before every other.** `x != x` states one, and by itself it refutes whatever it is read beside; opened in its place, the cases of every split before it would be searched for what it says in each.
    fn open(
        &mut self,
        context: &mut Context,
        guard: Term,
        case: Free,
        holds: SplitCase,
        fails: SplitCase,
    ) -> Result<(), Error> {
        let asked = Some(solved(context, &guard)?).filter(|reduced| reduced.as_bool().is_none());
        let mut joined = None;
        if let Some(asked) = &asked {
            for (at, split) in self.read.splits.iter().enumerate() {
                let Some(key) = &split.asked else {
                    continue;
                };
                let answered = answers_guard(context, asked, key).map_err(|error| {
                    Error::from_reduce(error, |refusal| {
                        Error::reduce_exhausted(guard.clone(), refusal)
                    })
                })?;
                if answered {
                    joined = Some(at);
                    break;
                }
            }
        }
        let Some(at) = joined else {
            let at = match holds.is_false() && fails.is_false() {
                true => 0,
                false => self.read.splits.len(),
            };
            let split = Split {
                guard,
                case,
                joined: Vec::new(),
                asked,
                holds,
                fails,
            };
            self.read.splits.insert(at, split);
            return Ok(());
        };
        let split = &mut self.read.splits[at];
        split.holds.extend(holds);
        split.fails.extend(fails);
        split.joined.push(Joined { guard, case });
        Ok(())
    }

    /// The facts the proof fields of `value` state, which a side or another fact is read out of: each value once, and no fact whose form is held already, which would teach the search nothing.
    ///
    /// **Its proof is a read of `value`, so `value` has to stand where the bound does.** One found inside a reduct may hold an arm that is well typed under its own case alone, and is elaborated here before anything is read of it, as an arm a decision chooses is ([`Reader::choice`]). One read out of a representation the item may not open states nothing ([`fields_of`]).
    fn read_fields(&mut self, context: &mut Context, value: &Term) -> Result<(), Error> {
        let value = zonk_solved_term_metas(context, value);
        if !self.read.defined.opened.insert(value.clone()) {
            return Ok(());
        }
        context.spend(Cost::STEP).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(value.clone(), refusal)
            })
        })?;
        let statements = fields_of(context, &value)?;
        if statements.is_empty() || !elaborates(context, &embed(&value))? {
            return Ok(());
        }
        statements
            .into_iter()
            .try_for_each(|statement| self.state_once(context, statement))
    }

    /// The facts `statement` states, but those whose form one held already has.
    fn state_once(&mut self, context: &mut Context, statement: Statement) -> Result<(), Error> {
        let Statement {
            stated,
            proof,
            origin,
        } = statement;
        let read = self.apart(context, |reader, context| {
            reader.proposition(context, &stated, proof, origin)
        })?;
        for fact in read {
            if !self.read.facts.iter().any(|held| held.form == fact.form) {
                self.read.facts.push(fact);
            }
        }
        Ok(())
    }

    /// What the facts from the place `facts` on, and the comparisons kept from the place `kept` on, are over: a kept one over each side as stated and as it reduces, having no atoms until it is read.
    fn operands(
        &self,
        context: &mut Context,
        facts: usize,
        kept: usize,
    ) -> Result<Vec<Term>, Error> {
        let mut operands = self.read.facts[facts..]
            .iter()
            .flat_map(|fact| self.over(fact))
            .collect::<Vec<_>>();
        for kept in &self.read.kept[kept..] {
            for side in [&kept.left, &kept.right] {
                operands.extend([side.clone(), solved(context, side)?]);
            }
        }

        Ok(operands)
    }

    /// What `fact` is over: each side as stated, and each atom its sides were read as.
    fn over(&self, fact: &Fact) -> Vec<Term> {
        let mut over = vec![fact.left.clone(), fact.right.clone()];
        over.extend(self.atoms_of(&fact.form));
        over
    }

    /// The atoms of `form`, as the terms they are.
    fn atoms_of(&self, form: &LinearForm) -> Vec<Term> {
        form.terms
            .iter()
            .flat_map(|(_, monomial)| monomial.atoms())
            .map(|atom| self.atoms.term(*atom).clone())
            .collect()
    }

    /// The facts `read` admits, kept apart from the scope's: what both cases of a split state, or the fields of one value. One case of a split is [`Reader::case`]'s.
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
    fn met(&self, target: Option<&Target>) -> BTreeSet<Atom> {
        self.forms(target)
            .flat_map(|form| &form.terms)
            .flat_map(|(_, monomial)| monomial.atoms())
            .copied()
            .collect()
    }

    /// The forms of the facts, of every case of every split, and of `target`.
    fn forms<'b>(&'b self, target: Option<&'b Target>) -> impl Iterator<Item = &'b LinearForm> {
        let cases = self.read.splits.iter().flat_map(Split::facts);
        self.read
            .facts
            .iter()
            .chain(cases)
            .map(|fact| &fact.form)
            .chain(target.map(|target| &target.form))
    }

    /// That every monomial over naturals is at least zero — which `<=` computes, so `True/qed()` proves it — for every such monomial a fact, a case or the goal was read over: a goal over an atom no fact names still needs that atom's sign.
    fn naturals(&mut self, context: &mut Context, target: Option<&Target>) -> Result<(), Error> {
        let signed = self
            .read
            .facts
            .iter()
            .filter(|fact| fact.origin == Origin::Natural)
            .flat_map(|fact| &fact.form.terms)
            .map(|(_, monomial)| monomial.clone())
            .collect::<HashSet<_>>();
        let mut monomials: Vec<Monomial> = Vec::new();
        for form in self.forms(target) {
            for (_, monomial) in &form.terms {
                if monomial.is_natural()
                    && !signed.contains(monomial)
                    && !monomials.contains(monomial)
                {
                    monomials.push(monomial.clone());
                }
            }
        }
        for monomial in monomials {
            let term = monomial
                .atoms()
                .iter()
                .map(|atom| self.atoms.term(*atom).clone())
                .reduce(|left, right| Term::intrinsic(Intrinsic::NatMul(left, right)))
                .expect("a monomial stands on an atom");
            let statement =
                Term::intrinsic(Intrinsic::NatLe(Integral::Natural.literal(0u32), term));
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
        let statement = Term::intrinsic(Intrinsic::NatLe(
            Integral::Natural.literal(1u32),
            Integral::Natural.literal(0u32),
        ));
        let holds = context.syntax().proof.holds;
        let stated = Lowered::apply(global(holds), [embed(&statement)]);
        let refuted = eliminate(context, proof);
        let proof = bound(context, stated, refuted);
        self.admit(context, statement, proof, origin)
    }

    /// Admit the fact `proof` proves of `statement`, its operands read reduced ([`Reader::form`]); nothing where `statement` is no `Nat` or `Int` `<=`, a strict order among them as the `a + 1 <= b` it is spelled as, whose left side is the successor the lemmas take. The negation of a bound is read by [`Reader::failed`] and never here.
    ///
    /// The operands are reduced and the comparison is not: a guard's own comparison, and a natural's non-negativity, would reduce to `true` under the arm's refinement and by `<=`'s own equation, and a fact computed away is a fact lost.
    fn admit(
        &mut self,
        context: &mut Context,
        statement: Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        let Some((carrier, Comparison::AtMost, left, right)) = sides(&statement) else {
            return Ok(());
        };
        let (form, read) = self.form(context, carrier, &left, &right)?;
        self.read.facts.push(Fact {
            origin,
            stated: statement,
            carrier,
            left,
            right,
            read,
            form,
            proof,
        });
        Ok(())
    }

    /// Admit what `proof`, that `low <= high` fails, shows of the order: `high < low` ([`of_failed`]), told in a report as Core spells a strict order, which takes off the constant the two sides share, and as `high <= x` where `low` is the `x + 1` a strict order is written by ([`one_above`]): `n < size` fails as `size <= n`. Nothing where the law is not in scope, as of an equation ([`Reader::equation`]): an item compiled before the vocabulary writes no proof of a bound.
    fn failed(
        &mut self,
        context: &mut Context,
        carrier: Integral,
        low: &Term,
        high: &Term,
        proof: Lowered,
        origin: Origin,
    ) -> Result<(), Error> {
        let Some(proof) = of_failed(context, carrier, low, high, proof) else {
            return Ok(());
        };
        let told = self.read.facts.len();
        let bound = comparison_of(carrier, Comparison::Less, high, low);
        self.admit(context, bound, proof, origin)?;
        let stated = match one_above(context, low)? {
            Some(below) => comparison_of(carrier, Comparison::AtMost, high, &below),
            None => Term::intrinsic(match carrier {
                Integral::Natural => Intrinsic::nat_lt(high.clone(), low.clone()),
                Integral::Integer => Intrinsic::int_lt(high.clone(), low.clone()),
            }),
        };
        for fact in &mut self.read.facts[told..] {
            fact.stated = stated.clone();
        }
        Ok(())
    }

    /// The form of `left <= right` at `carrier`, beside the two operands' readings ([`Atoms::read`]): each operand read reduced, a local definition unfolded and a refined variable read as what its arm refined it to, so a statement over one meets another over the other. Each reduct is recorded beside the spelling it was read from ([`spell`]). The form is what the search sums, its products distributed; the readings are the operands as they stand, which a certificate writes its polynomials from and the theorem distributes by computation.
    fn form(
        &mut self,
        context: &mut Context,
        carrier: Integral,
        left: &Term,
        right: &Term,
    ) -> Result<(LinearForm, [Number; 2]), Error> {
        profile!("entailment::reading");
        spell(context, left, &mut self.read.spelled)?;
        spell(context, right, &mut self.read.spelled)?;
        let (left, low) = self.reading(context, carrier, left)?;
        let (right, high) = self.reading(context, carrier, right)?;
        Ok((LinearForm::difference(low, high), [left, right]))
    }

    /// `term`, a number of `carrier`, as the table reads it ([`Atoms::read`]), beside the polynomial it is.
    fn reading(
        &mut self,
        context: &mut Context,
        carrier: Integral,
        term: &Term,
    ) -> Result<(Number, Polynomial), Error> {
        let reading = self.atoms.read(context, carrier, term)?;
        let polynomial = Polynomial::of(context, &reading).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(term.clone(), refusal)
            })
        })?;
        Ok((reading, polynomial))
    }
}

/// Each leaf of `stated` — what is no intrinsic, walked to through the intrinsics around it — recorded in `spelled` beside its reduct where the two differ, for [`Respelling::write`] to write what is built from the reduct over the leaf.
///
/// A leaf that is an application reducing to an intrinsic, as an operator's call through its concept does, has its explicit arguments spelled in turn: the view reads the reduct's operands, and the proof writer puts each atom among them at a place of the certificate's environment ([`write`](super::write)), so an atom inside the reduct is written as the argument it was read from, and never as its own reduct, which may be any size.
///
/// A leaf that is a local definition, or a field of a literal one of them is, has what it is written as spelled in turn ([`written_as`]), so in `let s = f(n); let r = s + 1;` a proof about `r` names `s`, and never the call, which it may not be allowed to name.
///
/// Nothing is reduced that the reduct of a leaf did not read, and a leaf whose reduct is a constant holds no atom to name: a `let` beside the ones a bound stands on costs it nothing.
///
/// Each term is read once, however many times `stated` names it: a side read by value over a chain of `let`s is a graph whose tree doubles at every line.
fn spell(
    context: &mut Context,
    stated: &Term,
    spelled: &mut Vec<(Term, Term)>,
) -> Result<(), Error> {
    spell_within(context, stated, spelled, &mut HashSet::new())
}

/// [`spell`], with each term read remembered in `read`.
fn spell_within(
    context: &mut Context,
    stated: &Term,
    spelled: &mut Vec<(Term, Term)>,
    read: &mut HashSet<Term>,
) -> Result<(), Error> {
    if !read.insert(stated.clone()) {
        return Ok(());
    }
    if let Subterm::Intrinsic(intrinsic) = &**stated {
        for operand in intrinsic.operands() {
            recurse(|| spell_within(context, operand, spelled, read))?;
        }
        return Ok(());
    }
    let reduct = solved(context, stated)?;
    let holds_atoms = matches!(&*reduct, Subterm::Intrinsic(_)) && !constant(&reduct);
    if reduct != *stated {
        spelled.push((reduct, stated.clone()));
    }
    if !holds_atoms {
        return Ok(());
    }
    if let Subterm::Apply(apply) = &**stated {
        let operands = apply
            .arguments
            .iter()
            .filter(|argument| argument.plicity == Plicity::Explicit);
        for argument in operands {
            recurse(|| spell_within(context, &argument.term, spelled, read))?;
        }
    }
    match written_as(context, stated) {
        Some(written) => recurse(|| spell_within(context, &written, spelled, read)),
        None => Ok(()),
    }
}

/// What the local definition `stated` is written as, or the field `stated` reads of a literal one of them is written as, nothing reduced on the way: the term an author wrote for it, whose leaves a proof may name as it names `stated`. A field an arm matched on is what the arm's equation says, as reduction reads it ahead of the literal, whose own value nothing has computed there. `None` for a term that is neither.
fn written_as(context: &mut Context, stated: &Term) -> Option<Term> {
    match &**stated {
        Subterm::Var(var) => context.var_reduct(var.as_free()?).cloned(),
        Subterm::Proj(Proj { head, field }) => {
            match context.refined_written(stated) {
                RefinedWritten::Answer(value) => return Some(value),
                RefinedWritten::SetAside => return None,
                RefinedWritten::Silent => {}
            }
            let mut head = head.clone();
            loop {
                head = match project_literal(field, head) {
                    Ok(component) => return Some(component),
                    Err(head) => recurse(|| written_as(context, &head))?,
                };
            }
        }
        _ => None,
    }
}

/// What each leaf of `stated` stands for as written ([`beneath`]), its own leaves recorded in `named` as [`spell`] records them, so a report names an atom inside a leaf's reduct by the operand its author wrote and not by the body that operand unfolds to: each term looked beneath is remembered in `looked`, and each [`spell`] read in `read`. A proof names what the statements in scope state, and what the local definitions they name are written as ([`spell`]): the other operands are stated by the operator or the definition a leaf stands for, so they are names for a report alone.
fn name_within(
    context: &mut Context,
    stated: &Term,
    named: &mut Vec<(Term, Term)>,
    looked: &mut HashSet<Term>,
    read: &mut HashSet<Term>,
) -> Result<(), Error> {
    if !looked.insert(stated.clone()) {
        return Ok(());
    }
    if let Subterm::Intrinsic(intrinsic) = &**stated {
        for operand in intrinsic.operands() {
            recurse(|| name_within(context, operand, named, looked, read))?;
        }
        return Ok(());
    }
    match beneath(context, stated)? {
        Some(written) => {
            spell_within(context, &written, named, read)?;
            recurse(|| name_within(context, &written, named, looked, read))
        }
        None => Ok(()),
    }
}

/// What the leaf `stated` stands for as written: a local definition's value, or the operation of `/sys` a call opens to by its heads alone — as an operator written through its concept opens to the operation its witness resolves, `width(s) - width(t)` to the subtraction of `width(s)` and `width(t)`. `None` where it stands for neither, as a call whose body is stuck on a match does.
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
        Subterm::Intrinsic(_) => Some(term.clone()),
        _ => None,
    })
}

/// The hole's own binders, each at its innermost binding: the frames past the base, read as a metavariable born here is. They are in scope order, those someone named ahead of each `_`, and each `_` ahead of those nobody wrote, so a fact both a matched value's own local and the pattern's binder state is read by the name in the program, which is then a name something reads. A member of the recursion under way is none of them ([`Context::locals_past_its_group`]), and neither is a variable put for a proof where a bound is asked again, a proof that stands in a term being no fact of the scope ([`Context::proof_behind`]). An arm assumes again each local its case re-types, at the case's statement, which is the outer one with the case's solution substituted, so the outer binding states no fact the inner one does not.
pub fn binders(context: &Context) -> Vec<(Free, Term)> {
    let mut binders = context.locals_past_its_group();
    binders.retain(|(name, _)| context.proof_behind(name).is_none());
    binders.sort_by_key(|(name, _)| {
        let written = context.written_of(name).is_some();

        (!written, written && name.hint().is_none())
    });

    binders
}

/// What the hypothesis `name` states as a whole: its type, which it inhabits.
pub fn itself(context: &Context, name: &Free, type_: &Term) -> Statement {
    Statement {
        stated: type_.clone(),
        proof: Lowered::free_var(name),
        origin: match context.is_repeating(name) {
            true => Origin::Repeated,
            false => Origin::Hypothesis(Some(subject_of(context, name).into())),
        },
    }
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
            None => vec![itself(context, name, type_)],
        },
    )
}

/// One thing a hypothesis or a field states: the proposition, the proof that inhabits it, and where it came from.
pub struct Statement {
    pub stated: Term,
    pub proof: Lowered,
    pub origin: Origin,
}

/// What `statement` states beside itself: each conjunct of the conjunction it is, read as far as `stated_by` says, at any depth of `&&`, as a statement of its own, proved by `and/first` or `and/second` over the proof of the whole — so a bound a conjunct states is found by conversion as one a hypothesis states is, at any type.
pub fn conjuncts(
    context: &mut Context,
    statement: &Statement,
    stated_by: StatedBy,
) -> Result<Vec<Statement>, Error> {
    conjuncts_from(context, statement, None, stated_by)
}

/// [`conjuncts`], `known` being the halves of the conjunction `statement` is, where they are known.
fn conjuncts_from(
    context: &mut Context,
    statement: &Statement,
    known: Option<Halves>,
    stated_by: StatedBy,
) -> Result<Vec<Statement>, Error> {
    if !takes_conjunctions_apart(context) {
        return Ok(Vec::new());
    }
    let conjunction = context.syntax().conjunction;
    let mut embedded = Embed::default();
    let mut found = Vec::new();
    let mut open = vec![(statement.stated.clone(), statement.proof.clone(), known)];
    while let Some((stated, proof, known)) = open.pop() {
        let halves = match known {
            Some(halves) => halves,
            None => {
                let decision = match held(context, &stated)? {
                    Some(decision) => decision,
                    None if stated_by == StatedBy::Heads => continue,
                    None => {
                        let reduced = reduce_with(context, &stated)?;
                        let Some(decision) = decision_of(context, &reduced)? else {
                            continue;
                        };
                        decision
                    }
                };
                let Some(halves) = conjunction_by(context, &decision, stated_by)? else {
                    continue;
                };
                halves
            }
        };
        let parts = [
            (conjunction.first, &halves.first, None),
            (conjunction.second, &halves.second, halves.further(conjoins)),
        ];
        for (lemma, conjunct, known) in parts {
            let part =
                holding(context, &stated, conjunct)?.unwrap_or_else(|| held_as(context, conjunct));
            let proof = Lowered::apply(
                global(lemma),
                [
                    embedded.embed(&halves.first),
                    embedded.embed(&halves.second),
                    proof.clone(),
                ],
            );
            found.push(Statement {
                stated: part.clone(),
                proof: proof.clone(),
                origin: statement.origin.clone(),
            });
            open.push((part, proof, known));
        }
    }
    Ok(found)
}

/// The first statement of a live guard that `states` answers for, a conjunct its true arm states ([`conjuncts_of_guard`]) or what its false arm says of a negation ([`negated_by_guard`]), each guard read and asked on the allowance `guards` gives it: `None` where none does, or none that was read.
///
/// **A false arm is read by its reduct alone**, so once the search has found no proof: a scope holds many, and most are no negation.
pub fn stated_by_a_guard(
    context: &mut Context,
    stated_by: StatedBy,
    guards: &mut Guards,
    mut states: impl FnMut(&mut Context, &Statement) -> Result<bool, Error>,
) -> Result<Option<Statement>, Error> {
    if !takes_conjunctions_apart(context) {
        return Ok(None);
    }
    let entries = context
        .visible_scrutinee_entries()
        .map(|(name, entry)| (name, entry.original.clone(), entry.value.clone()))
        .collect::<Vec<_>>();
    for (name, original, value) in entries {
        let Some(case) = value.as_bool() else {
            continue;
        };
        if !case && stated_by == StatedBy::Heads || guards.passes(&name) {
            continue;
        }
        let stated = guards.read(context, &name, &original, |context| {
            let statements = match case {
                true => conjuncts_of_guard(context, &name, &original, stated_by)?,
                false => negated_by_guard(context, &name, &original)?,
            };
            for statement in statements {
                if states(context, &statement)? {
                    return Ok(Some(statement));
                }
            }

            Ok(None)
        })?;
        if let Some(Some(statement)) = stated {
            return Ok(Some(statement));
        }
    }

    Ok(None)
}

/// The conjuncts the true arm of the guard `name` names states, `original` as its arm wrote it, as [`conjuncts`] reads a statement's: a guard a conjunction opens to is stated as one, `Holds(first && second)` elaborated as a program writes it, over the guard's `qed`, which checks wherever the arm's key answers it. The guard is opened in the view its own spelling is settled in, as [`Reader::guards`] opens one, so its spelling is the key's; and one that is no conjunction there is read, where its reduct is asked for, as the arms inside its own leave it ([`GuardRead::left`]), as a match on a call decided further in may be one there.
///
/// **A conjunction there is not read again.** An arm that decides its first half leaves the second alone, which is no conjunction, and the two are stated by the guard as it stood.
fn conjuncts_of_guard(
    context: &mut Context,
    name: &EntryName,
    original: &Term,
    stated_by: StatedBy,
) -> Result<Vec<Statement>, Error> {
    let written = arm_spelling(context, original);
    let stated = match stated_by {
        StatedBy::Heads => {
            let own = context.own_bound(name);
            let reached = context.reading_guard(name, own, true, &written, |context| {
                reached(context, &written)
            })?;
            match standing(context, &written, reached)? {
                Some(Opened::Conjunction(halves)) => Some(halves),
                _ => None,
            }
        }
        StatedBy::Reduct => {
            let own = GuardRead::own(context, name, &written, true)?;
            match halves(context, &written, own.reached, &own.reduct)? {
                Some(stated) => Some(stated),
                None => match GuardRead::left(context, name, &written, true)? {
                    Some(left) => halves(context, &written, left.reached, &left.reduct)?,
                    None => None,
                },
            }
        }
    };
    let Some(halves) = stated else {
        return Ok(Vec::new());
    };
    let conjunction = context.syntax().conjunction;
    let mut embedded = Embed::default();
    let mut found = Vec::new();
    let parts = [
        (conjunction.first, &halves.first, None),
        (conjunction.second, &halves.second, halves.further(conjoins)),
    ];
    // The halves are taken off the guard as it stands: the whole stated again is what the arm's own equation answers.
    for (lemma, half, known) in parts {
        let part = Statement {
            stated: held_as(context, half),
            proof: Lowered::apply(
                global(lemma),
                [
                    embedded.embed(&halves.first),
                    embedded.embed(&halves.second),
                    qed(context),
                ],
            ),
            origin: Origin::Guard {
                written: original.clone().into(),
                case: true,
                reduct: written.clone().into(),
            },
        };
        let further = conjuncts_from(context, &part, known, stated_by)?;
        found.push(part);
        found.extend(further);
    }

    Ok(found)
}

/// What the false arm of the guard `name` names states where the guard is a negation, `original` as its arm wrote it: what that negates, proved by the split [`undone`] writes, and each conjunct of it. Nothing of any other guard.
fn negated_by_guard(
    context: &mut Context,
    name: &EntryName,
    original: &Term,
) -> Result<Vec<Statement>, Error> {
    let written = arm_spelling(context, original);
    let own = GuardRead::own(context, name, &written, false)?;
    let Some(negated) = negation_of(&own.reduct) else {
        return Ok(Vec::new());
    };
    let proof = qed(context);
    let whole = Statement {
        stated: held_as(context, negated),
        proof: undone(context, negated, proof),
        origin: Origin::Guard {
            written: original.clone().into(),
            case: false,
            reduct: written.into(),
        },
    };
    let further = conjuncts(context, &whole, StatedBy::Reduct)?;
    let mut found = vec![whole];
    found.extend(further);

    Ok(found)
}

/// What a value of a type is read as by its fields.
pub enum Layout {
    /// The type is no tuple's and no structure's.
    Whole,
    /// It is a structure's that keeps its fields to a module the declaration under way does not stand within.
    Closed,
    /// The fields, each over those before it, and the structure they are of, or `None` for a tuple's slots.
    Fields(Telescope<()>, Option<StructType>),
}

/// The layout of a value of type `reduced`, a weak-head form: `elaborate_proj`'s own rule, so a proof the procedure writes reaches no field its author could not.
pub fn layout(context: &Context, reduced: &Term) -> Result<Layout, Error> {
    Ok(match &**reduced {
        Subterm::TupleType(TupleType { telescope }) => Layout::Fields(telescope.clone(), None),
        Subterm::StructType(structure) => {
            let decl = context
                .struct_decl(&structure.name)
                .cloned()
                .expect("a former a term in hand names is in hand");
            if context.closed_representation(&structure.name, decl.rep_public) {
                return Ok(Layout::Closed);
            }
            let arity = decl
                .universe_context
                .read_at(&decl.arity, &structure.universes)?;

            Layout::Fields(
                arity.open(&structure.params.iter().collect::<Vec<_>>()),
                Some(structure.clone()),
            )
        }
        _ => Layout::Whole,
    })
}

/// The read of the field at `place` off `value`, as a projection written there is elaborated: a tuple's slot, or that of `structure`.
pub fn field_read(value: Term, structure: Option<&StructType>, place: usize) -> Term {
    match structure {
        Some(structure) => Term::proj_struct(value, structure.name, place),
        None => Term::proj(value, place),
    }
}

/// The value `fields` build: a tuple, or the literal of `structure`.
pub fn literal_of(structure: Option<StructType>, fields: Vec<Term>) -> Term {
    match structure {
        Some(StructType {
            name,
            universes,
            params,
        }) => Term::struct_at(name, universes, params, fields),
        None => Term::tuple(fields),
    }
}

/// The fields of `value`, a tuple or a structure of type `type_`, one level down and in their order, each statement beside the read of `value` that inhabits it and where it came from, `subject` the term a report names `value` by: a hypothesis's, or those of a term a bound names. `None` where `type_` is neither, or is a structure whose representation the item may not open: such a value states its type and nothing of what it holds.
fn fields(
    context: &mut Context,
    value: &Term,
    subject: &Term,
    type_: &Term,
) -> Result<Option<Vec<Statement>>, Error> {
    let reduced = reduce_with(context, type_)?;
    let (telescope, structure) = match layout(context, &reduced)? {
        Layout::Whole | Layout::Closed => return Ok(None),
        Layout::Fields(telescope, structure) => (telescope, structure),
    };
    // What a text or a character holds of itself is a fact like any other, and no report's: it is shown whole, by its literal.
    let certified = structure
        .as_ref()
        .is_some_and(|structure| is_whole(context, &structure.name));
    let read = |value: Term, index: usize| field_read(value, structure.as_ref(), index);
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
            origin: match certified {
                true => Origin::Certified,
                false => Origin::Field(Some(subject.clone().into()), label),
            },
        });
        cursor.advance(read(subject.clone(), index));
        index += 1;
    }
    Ok(Some(stated))
}

/// The first field `term` reads out of a structure whose representation the item may not open, as that structure and the field's place, wherever in `term` it stands: in what a call applies as in what it is applied to, in an arm, and in a function's body, as the cases of a proof that splits are. `None` where the item's author could write each read it makes.
///
/// **A method is none of them.** A concept's dictionary is a record, and a sealed one's methods are called by their paths from anywhere.
///
/// **A variable put for a proof is read as that proof.** Where a bound is asked again a call holds the variable in the proof's place, and it reads what it read.
pub fn closed_read(context: &Context, term: &Term) -> Option<(Global, usize)> {
    let mut seen = HashSet::new();
    let mut work = vec![term.clone()];
    while let Some(read) = work.pop() {
        let walked = read.try_walk(
            &mut work,
            |work, part| {
                if !seen.insert(part.clone()) {
                    return ControlFlow::Continue(Enter::Skip(()));
                }
                match &**part {
                    Subterm::Var(var) => {
                        let proof = var.as_free().and_then(|name| context.proof_behind(name));
                        work.extend(proof.cloned());
                    }
                    Subterm::Proj(Proj {
                        field: Field::Struct(family, index),
                        ..
                    }) if context.concept(family).is_none() => {
                        let public = context
                            .struct_decl(family)
                            .expect("a former a term in hand names is in hand")
                            .rep_public;
                        if context.closed_representation(family, public) {
                            return ControlFlow::Break((*family, *index));
                        }
                    }
                    _ => {}
                }

                ControlFlow::Continue(Enter::Descend)
            },
            |_, _, _| (),
        );
        if let ControlFlow::Break(closed) = walked {
            return Some(closed);
        }
    }

    None
}

/// What the proof fields of `term`, a value [`named`] finds, state: nothing where a lookup gives it no type, or one that is neither a tuple's nor a structure's, and nothing where it is read out of a representation the item may not open ([`closed_read`]), since a proof the procedure writes makes no read its author could not.
fn fields_of(context: &mut Context, term: &Term) -> Result<Vec<Statement>, Error> {
    if closed_read(context, term).is_some() {
        return Ok(Vec::new());
    }
    let Some(Some(type_)) = synth_neutral(
        context,
        &Binders::default(),
        &crate::Opened::default(),
        term,
    )
    .probed()
    .map_err(|refusal| Error::reduce_exhausted(term.clone(), refusal))?
    else {
        return Ok(Vec::new());
    };

    Ok(fields(context, term, term, &type_)?.unwrap_or_default())
}

/// The applications and the field reads `work` names, each once and none that `seen` holds: the values a bound is read out of, whose fields state facts as a hypothesis's do. What an operation is over is looked into, and an argument and a read's head.
///
/// With `beneath`, the context [`fields_beneath`] reads in, a local is looked through to what it stands for, and an operation whose operands state what it answers ([`Intrinsic::stated_type`]) is a value too: the element or the fold a call unfolds to, which is a call no longer. Without it neither is, so the search over the bound as it is written reads what it names and nothing further in.
///
/// A term is looked into once, however many times it is named: a chain of `let`s read by value is a graph whose tree doubles at every line.
fn named(mut work: Vec<Term>, seen: &mut HashSet<Term>, beneath: Option<&Context>) -> Vec<Term> {
    let mut found = Vec::new();
    while let Some(term) = work.pop() {
        if !seen.insert(term.clone()) {
            continue;
        }
        match &*term {
            Subterm::Apply(apply) => {
                work.extend(apply.params().cloned());
                found.push(term.clone());
            }
            Subterm::Proj(Proj { head, .. }) => {
                work.push(head.clone());
                found.push(term.clone());
            }
            Subterm::Intrinsic(intrinsic) => {
                work.extend(intrinsic.operands().into_iter().cloned());
                if beneath.is_some() && intrinsic.stated_type().is_some() {
                    found.push(term.clone());
                }
            }
            Subterm::Var(var) => {
                let value = beneath
                    .zip(var.as_free())
                    .and_then(|(context, name)| context.var_reduct(name));
                work.extend(value.cloned());
            }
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

/// What the comparisons the scope kept add to `facts`, read where a search over `facts` and their products left an assignment — by a reader of its own over the same atoms, as [`products`] are. Whether there was one to read.
///
/// What an operation met in one alone defines is read with it, as a scope's is: `x - y != 0` is `0 < x - y`, and `y < x` by the cases of the difference.
pub fn disequalities(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    target: Option<&Target>,
) -> Result<bool, Error> {
    let kept = std::mem::take(&mut facts.kept);
    if kept.is_empty() {
        return Ok(false);
    }
    read_late(context, atoms, facts, target, |reader, context| {
        kept.into_iter()
            .try_for_each(|kept| reader.last(context, kept))
    })?;
    Ok(true)
}

/// What the statements of one of two decisions the scope kept add to `facts`, `b == 9600 || b == 115200` among them: a split each, its cases what the two decisions state ([`Reader::either`]). Whether one was opened.
///
/// Read once every stage has left values, over the fields of what the facts name too, since its cases multiply those of every split a bound turns on: a bound proved without them is proved as it was. The stages are then asked again over what it reads, as they are of any split a scope states.
pub fn disjunctions(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    target: Option<&Target>,
) -> Result<bool, Error> {
    profile!("entailment::disjunctions");
    let one_of = std::mem::take(&mut facts.one_of);
    if one_of.is_empty() {
        return Ok(false);
    }
    let mut opened = false;
    read_late(context, atoms, facts, target, |reader, context| {
        for one_of in one_of {
            opened |= reader.either(context, one_of)?;
        }
        Ok(())
    })?;
    Ok(opened)
}

/// What the scope states, read for no bound, each guard on `allowance`, beside the atoms it was read over.
pub fn read_in_scope(context: &mut Context, allowance: u64) -> Result<(Atoms, Facts), Error> {
    let mut guards = Guards::once(allowance);

    context.with_entailing(|context| {
        loop {
            let mut atoms = Atoms::default();
            if let Some(facts) = Reader::new(&mut atoms).collect(context, None, &mut guards)? {
                break Ok::<_, Error>((atoms, facts));
            }
        }
    })
}

/// The equations of two values the scope holds as proofs, each in the form a statement is rewritten by ([`Stated::equation`]). A decision held, an equation with `true`, is none of them: it is told by where it stands. One long to compute is passed over.
fn equations_held(context: &mut Context) -> Result<Vec<Equation>, Error> {
    let mut equations = Vec::new();
    for (name, type_) in context.locals_past_its_group() {
        let statement = context.certifier_spelling(&type_);
        if held(context, &statement)?.is_some() {
            continue;
        }
        let fact = Stated {
            of: equations.len(),
            statement,
            proof: Term::free_var(&name),
            rewrites: Rewrites::none(),
            apart: false,
        };
        let equation = context.within_first_allowance(&type_, |context| fact.equation(context))?;
        equations.extend(equation.flatten());
    }

    Ok(equations)
}

/// What a statement says, for telling whether settling the decision one holds is read in another ([`Said::meets`]).
struct Said {
    /// The truth values it states something of, and those each joins, each as written and as it computes, by form, universe levels apart. One no arm records an equation of is left out: nothing settles it ([`Context::records_of`]).
    values: HashSet<u64>,
    /// All that stands in it and in what each call of it computes to, by form too.
    holds: HashSet<u64>,
}

impl Said {
    /// What `stated` says, as it stands and with `equations` put in it. Both, since an equation may put a value for the very thing spoken of: `a` is gone from `a || b` once `a` is `false`.
    fn of(context: &mut Context, equations: &[Equation], stated: &Term) -> Result<Self, Error> {
        let stated = context.certifier_spelling(stated);
        let put = put_in(context, equations, &stated)?;
        let read = match put == stated {
            true => vec![stated],
            false => vec![stated, put],
        };
        let mut pending = Vec::new();
        let mut standing = read.clone();
        for stated in &read {
            pending.extend(truth_value_of(context, stated)?);
            standing.extend(
                unfoldings(context, stated)?
                    .into_iter()
                    .map(|(_, unfolded)| unfolded),
            );
        }
        let mut values = HashSet::new();
        while let Some(value) = pending.pop() {
            let value = undenied(context, &value)?;
            if let Some(joined) = disjoins(&value).or_else(|| conjoins(&value)) {
                pending.extend(joined.map(Term::clone));
                continue;
            }
            let computed = reduce_with(context, &value)?;
            values.extend(
                [&value, &computed]
                    .into_iter()
                    .filter(|value| context.records_of(value))
                    .map(|value| value.hash_up_to_universes()),
            );
        }

        Ok(Self {
            values,
            holds: forms(&standing),
        })
    }

    /// Whether settling what this holds is read in `other`.
    fn meets(&self, other: &Self) -> bool {
        !self.values.is_disjoint(&other.holds) || !other.values.is_disjoint(&self.holds)
    }
}

/// Every term that stands in `terms`, by form, universe levels apart.
fn forms(terms: &[Term]) -> HashSet<u64> {
    let (mut read, mut forms) = (HashSet::new(), HashSet::new());
    let mut pending = terms.to_vec();
    while let Some(at) = pending.pop() {
        if read.insert(at.identity()) {
            forms.insert(at.hash_up_to_universes());
            pending.extend(children(&at));
        }
    }

    forms
}

/// The truth values the facts in scope leave open: the first of the two decisions of each fact that gives one of two and that the view does not read, `a` of `a || b`, with any negation taken off, each once.
///
/// **Those of a fact that names a local `claim` names come first**, both read as they are written. The order refuses nothing: a fact met late costs cases, each one ahead of it doubling those it takes.
///
/// **A fact is opened only where settling either of its two decisions may say something more.** One the view reads something of may be false as it stands, `x + y < x`, so it is always asked. One it reads nothing of has to be spoken of elsewhere ([`Said::meets`]), by the claim or by another statement in scope, read with the equations in scope: settled where nothing else speaks of it, it leaves all the rest as it stood, and its case would ask the claim that was refused.
pub fn open_decisions(context: &mut Context, claim: &Term) -> Result<Vec<Term>, Error> {
    profile!("entailment::open_decisions");
    let allowance = context.first_allowance();
    let (mut atoms, mut facts) = read_in_scope(context, allowance)?;
    context.with_entailing(|context| disjunctions(context, &mut atoms, &mut facts, None))?;
    if facts.unread.iter().all(|unread| unread.sides.is_none()) {
        return Ok(Vec::new());
    }
    let equations = equations_held(context)?;
    let mut others = vec![Said::of(context, &equations, claim)?];
    for stated in facts.beside(context) {
        others.push(Said::of(context, &equations, &stated)?);
    }
    let mut one_of = Vec::new();
    for unread in &facts.unread {
        if let Some(sides) = &unread.sides {
            let [first, second] = [&sides[0].0, &sides[1].0].map(|side| held_as(context, side));
            let said = [
                Said::of(context, &equations, &first)?,
                Said::of(context, &equations, &second)?,
            ];
            one_of.push((unread, sides, said));
        }
    }

    let named = claim.mentions();
    let mut found: Vec<(bool, Term)> = Vec::new();
    for (at, (unread, sides, said)) in one_of.iter().enumerate() {
        let spoken_of = |side: &Said| {
            others.iter().any(|other| side.meets(other))
                || one_of.iter().enumerate().any(|(place, (_, _, said))| {
                    place != at && said.iter().any(|other| side.meets(other))
                })
        };
        if !sides
            .iter()
            .zip(said)
            .all(|((_, read), side)| *read || spoken_of(side))
        {
            continue;
        }
        let value = undenied(context, &zonk_solved_term_metas(context, &sides[0].0))?;
        if found.iter().all(|(_, known)| *known != value) {
            let shares = named
                .locals()
                .any(|local| unread.stated.mentions_free(local));
            found.push((shares, value));
        }
    }
    found.sort_by_key(|(shares, _)| !shares);

    Ok(found.into_iter().map(|(_, value)| value).collect())
}

/// What `decision` negates, where it is a negation or its head opens to one in a step.
pub fn negated_by(context: &mut Context, decision: &Term) -> Result<Option<Term>, Error> {
    if let Some(negated) = negation_of(decision) {
        return Ok(Some(negated.clone()));
    }

    Ok(open_step(context, decision)?
        .as_ref()
        .and_then(negation_of)
        .cloned())
}

/// `decision` with each negation taken off that it is or its head opens to in a step: what a match that settles it is on.
fn undenied(context: &mut Context, decision: &Term) -> Result<Term, Error> {
    let mut decision = decision.clone();
    while let Some(negated) = negated_by(context, &decision)? {
        decision = negated;
    }

    Ok(decision)
}

/// What the sides of `target` are over: the unknowns they were read as, and the calls and field reads they are written with, a local looked through to what it stands for.
pub fn over_what(context: &Context, atoms: &mut Atoms, target: &Target) -> (Vec<Term>, Vec<Term>) {
    let unknowns = Reader::new(atoms).atoms_of(&target.form);
    let sides = vec![target.left.clone(), target.right.clone()];

    (unknowns, named(sides, &mut HashSet::new(), Some(context)))
}

/// What `laws` say, each the statement of one, added to `facts`: read by a reader of its own over the same atoms, as [`disequalities`] are, and each told as the one equation it is where its two bounds would be told. What the facts read are over, which is nothing where none was.
pub fn read_laws(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    target: &Target,
    laws: Vec<Statement>,
) -> Result<Vec<Term>, Error> {
    let mut over = Vec::new();
    read_late(context, atoms, facts, Some(target), |reader, context| {
        for law in laws {
            let read = reader.read.facts.len();
            reader.state_once(context, law)?;
            let Some(first) = reader.read.facts.get(read) else {
                continue;
            };
            let equation =
                comparison_of(first.carrier, Comparison::Equal, &first.left, &first.right);
            for fact in &mut reader.read.facts[read..] {
                fact.stated = equation.clone();
            }
        }
        over = reader.operands(context, 0, 0)?;

        Ok(())
    })?;

    Ok(over)
}

/// What `read` reads after a search over `facts`, added to them, with what the operations it meets define.
fn read_late(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    target: Option<&Target>,
    read: impl FnOnce(&mut Reader<'_>, &mut Context) -> Result<(), Error>,
) -> Result<(), Error> {
    let mut reader = Reader::new(atoms);
    // The splits already read, so one read here joins the one open on its comparison.
    reader.read.splits = std::mem::take(&mut facts.splits);
    reader.read.defined = std::mem::take(&mut facts.defined);
    read(&mut reader, context)?;
    reader.definitions(context, target)?;
    // The monomials these facts were read over need their signs too.
    reader.naturals(context, target)?;
    let read = reader.read;
    facts.splits = read.splits;
    facts.defined = read.defined;
    facts.facts.extend(read.facts);
    facts.common.extend(read.common);
    facts.unread.extend(read.unread);
    facts.whole.extend(read.whole);
    facts.spelled.extend(read.spelled);
    Ok(())
}

/// What the values a decision chooses add to `facts`, `Nat/min(a, b)` being `a` where `a <= b` and `b` where it is not: a split a value ([`Reader::choice`]), read by a reader of its own over the same atoms, as [`disequalities`] are. Whether there was one to read.
///
/// Read after every other stage over the same facts, since each value multiplies the cases by two and no fact states what both its cases do: a bound proved without them is proved as it was.
pub fn choices(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    target: Option<&Target>,
) -> Result<bool, Error> {
    profile!("entailment::choices");
    let mut reader = Reader::new(atoms);
    // The splits already read, so a value's joins the one open on its decision.
    reader.read.splits = std::mem::take(&mut facts.splits);
    reader.read.defined = std::mem::take(&mut facts.defined);
    // Lent for the atoms the scope's own facts name, and not read again.
    reader.read.facts = std::mem::take(&mut facts.facts);
    let mut values = reader.unlooked(target);
    facts.facts = std::mem::take(&mut reader.read.facts);
    let mut opened = false;
    while !values.is_empty() {
        for (carrier, value) in values {
            opened |= reader.choice(context, carrier, &value)?;
        }
        // An arm may be a difference, a magnitude or another value a decision chooses.
        reader.definitions(context, target)?;
        values = reader.unlooked(target);
    }
    if opened {
        reader.naturals(context, target)?;
    }
    let read = reader.read;
    facts.splits = read.splits;
    facts.defined = read.defined;
    facts.facts.extend(read.facts);
    facts.common.extend(read.common);
    facts.spelled.extend(read.spelled);

    Ok(opened)
}

/// What the values `facts` and the goal are read out of state by their own proof fields, and what the values those name state in turn, added to `facts`: whether that was anything they did not hold.
///
/// Read after every other stage, from the facts as the first of them had them, so a bound proved without it is proved as it was.
///
/// **It ends where a value names none that was not read.** Each value is read once. A field states its proposition over its structure's parameters and the fields before it, and a type reads no field of what is still being declared, so a value is asked of types that stand before its own. A type computed by recursion over a numeral gives as many as the numeral says, so each value read is charged to the budget the search is on, one of its own, whose spending is a refusal that says so.
pub fn fields_beneath(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    target: Option<&Target>,
) -> Result<bool, Error> {
    profile!("entailment::fields_beneath");
    let mut reader = Reader::new(atoms);
    std::mem::swap(&mut reader.read, facts);
    // The cases of one of two decisions name values of their own; an operation's name what its operands do. Put first, so what the scope's own facts name is looked into ahead of them.
    let mut operands = reader
        .read
        .splits
        .iter()
        .flat_map(Split::facts)
        .flat_map(|fact| reader.over(fact))
        .collect::<Vec<_>>();
    operands.extend(reader.operands(context, 0, 0)?);
    if let Some(target) = target {
        operands.extend([target.left.clone(), target.right.clone()]);
        operands.extend(reader.atoms_of(&target.form));
    }
    let mut seen = HashSet::new();
    let (mut looked, mut gained) = (0usize, false);
    while !operands.is_empty() {
        let values = named(operands, &mut seen, Some(&*context));
        looked += values.len();
        let (read, kept) = (reader.read.facts.len(), reader.read.kept.len());
        for value in &values {
            reader.read_fields(context, value)?;
        }
        operands = reader.operands(context, read, kept)?;
        gained |= !operands.is_empty();
    }
    sample!("entailment::fields_beneath", looked);
    if gained {
        reader.definitions(context, target)?;
        // The monomials these facts were read over need their signs too.
        reader.naturals(context, target)?;
    }
    std::mem::swap(&mut reader.read, facts);
    Ok(gained)
}

/// The split on `rounded <= 0`, a bound a search's rows give over whole numbers and its values break ([`Assignment::rounded`](super::Assignment)), added after every other split of `facts`: whether it was.
///
/// **The two cases are the whole of the proof.** Where the bound holds the search has it for a fact, and where it fails the rows it was rounded from refute the case: `2 * a <= 3` beside `2 <= a` is `4 <= 3`. So no law says a bound rounds, and the split is written between the bound's own sides as any other is, at `Nat` where every atom is a natural and at `Int` otherwise.
///
/// Not added where a case would state nothing, the law a failed bound is read by being out of scope: the search would find the same values again.
pub fn rounding(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    rounded: &LinearForm,
) -> Result<bool, Error> {
    let carrier = match rounded.is_natural() {
        true => Integral::Natural,
        false => Integral::Integer,
    };
    let [low, high] = rounded.sides().map(|side| {
        atoms
            .spell(carrier, &side)
            .expect("a side has no coefficient or constant below zero")
    });
    let guard = comparison_of(carrier, Comparison::AtMost, &low, &high);
    let case = context.fresh(None);
    let proof = Lowered::free_var(&case);
    let mut reader = Reader::new(atoms);
    let holds = reader.case(context, |reader, context| {
        reader.admit(context, guard.clone(), proof.clone(), Origin::Rounding)
    })?;
    let fails = reader.case(context, |reader, context| {
        reader.failed(context, carrier, &low, &high, proof, Origin::Rounding)
    })?;
    if holds.is_silent() || fails.is_silent() {
        return Ok(false);
    }
    // The splits already read, so a rounding that is one's comparison joins it.
    reader.read.splits = std::mem::take(&mut facts.splits);
    reader.open(context, guard, case, holds, fails)?;
    let read = reader.read;
    facts.splits = read.splits;
    facts.spelled.extend(read.spelled);
    Ok(true)
}

/// The goal negated, as the facts a refutation sums: each proved by the case in which a split on the goal's own decision has it fail ([`Target::case`]).
///
/// - `left <= right`: `right < left`, the bound it gives by failing ([`Reader::failed`]).
/// - `left < right`, the negation of `right <= left` ([`sides`]): that bound, which the case is.
/// - `left != right`: the equation, as its two bounds, by `Eql/Lawful`'s law ([`crossed_through`]) — what `omega` introduces for a `≠` goal.
/// - `left == right`: the disequality, read as every disequality is ([`Reader::distinct`]): the strict bound reduction orders it to, or no fact at all and the split on `left <= right`, put before every other in `facts`.
///
/// Nothing where the lemma a negation is proved by is not in scope.
pub fn negated(
    context: &mut Context,
    atoms: &mut Atoms,
    target: &Target,
    facts: &mut Facts,
) -> Result<Vec<Fact>, Error> {
    let (carrier, left, right) = (target.carrier, &target.left, &target.right);
    let failing = Lowered::free_var(&target.case);
    let mut reader = Reader::new(atoms);
    // The splits already read, so an equality's joins the one open on its comparison.
    reader.read.splits = std::mem::take(&mut facts.splits);
    let open = reader.read.splits.len();
    match target.relation {
        Comparison::AtMost => {
            reader.failed(context, carrier, left, right, failing, Origin::Negated)?;
        }
        Comparison::Less => {
            let bound = comparison_of(carrier, Comparison::AtMost, right, left);
            reader.admit(context, bound, failing, Origin::Negated)?;
        }
        Comparison::Unequal if let Some(lawful) = crossing(context, carrier) => {
            let equation = crossed_through(context, lawful, left, right, failing);
            reader.equation(context, carrier, left, right, equation, Origin::Negated)?;
        }
        Comparison::Equal => {
            let kept = Kept {
                carrier,
                left: left.clone(),
                right: right.clone(),
                apart: true,
                proof: failing,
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
    facts.splits = read.splits;
    Ok(read.facts)
}

/// The facts of a bound's search in the groups the numbers they name tie them into: two that name one number are of one group, and two that a third shares a number with each.
#[derive(Clone)]
pub struct Groups {
    groups: Vec<Group>,
    /// The form of each fact read there.
    forms: HashSet<LinearForm>,
}

#[derive(Clone)]
struct Group {
    atoms: BTreeSet<Atom>,
    /// Whether a fact of it names a product of two numbers.
    product: bool,
}

impl Groups {
    /// The groups of all that `facts` hold, the facts of every case among them, and of the negated goal.
    fn tied(facts: &Facts, negated: &[Fact]) -> Self {
        let cases = facts.splits.iter().flat_map(Split::facts);
        let stated = facts.facts.iter().chain(&facts.common).chain(negated);
        let mut groups = Vec::<Group>::new();
        let mut forms = HashSet::new();
        for fact in stated.chain(cases) {
            forms.insert(fact.form.clone());
            let named = || fact.form.terms.iter().map(|(_, monomial)| monomial.atoms());
            let mut tied = Group {
                atoms: named().flatten().copied().collect(),
                product: named().any(|atoms| atoms.len() > 1),
            };
            groups.retain(|group| {
                let apart = group.atoms.is_disjoint(&tied.atoms);
                if !apart {
                    tied.atoms.extend(&group.atoms);
                    tied.product |= group.product;
                }
                apart
            });
            groups.push(tied);
        }

        Groups { groups, forms }
    }

    /// The place of the group `fact` is of: `None` where it names no number, or numbers of more than one group.
    fn group_of(&self, fact: &Fact) -> Option<usize> {
        let mut named = fact
            .form
            .terms
            .iter()
            .flat_map(|(_, monomial)| monomial.atoms());
        let first = named.next()?;
        let place = self
            .groups
            .iter()
            .position(|group| group.atoms.contains(first))?;

        named
            .all(|atom| self.groups[place].atoms.contains(atom))
            .then_some(place)
    }

    /// Whether `first` and `second` are of one group, and that group holds a product.
    fn tie(&self, first: &Fact, second: &Fact) -> bool {
        self.group_of(first)
            .is_some_and(|place| self.groups[place].product && self.group_of(second) == Some(place))
    }

    /// Whether `fact` was not read there.
    fn lacks(&self, fact: &Fact) -> bool {
        !self.forms.contains(&fact.form)
    }
}

/// Which two facts one asking for products multiplies.
enum Pairs {
    /// Those `now` ties, and of an asking after the first, those of them that stood in the groups `before` and that it did not tie.
    Tied { now: Groups, before: Option<Groups> },
    /// Those that these groups tie, where one of the two was not read there.
    Late(Groups),
}

impl Pairs {
    fn takes(&self, first: &Fact, second: &Fact) -> bool {
        match self {
            Pairs::Tied { now, before } => {
                now.tie(first, second)
                    && before.as_ref().is_none_or(|before| {
                        let stood = |fact| before.group_of(fact).is_some();

                        stood(first) && stood(second) && !before.tie(first, second)
                    })
            }
            Pairs::Late(asked) => {
                (asked.lacks(first) || asked.lacks(second)) && asked.tie(first, second)
            }
        }
    }
}

/// Multiply the facts, those of each case and the negated goal, each two that the numbers they name tie together and to a product: whether `facts` gained one. `groups` is how they were tied where products were last asked for, `None` at the first asking, and is left as they are tied now.
///
/// **A product of two facts that nothing ties refutes nothing.** Asked where linear arithmetic has left values, it is a bound on products of numbers that nothing else in the search names: each is given the product of its two parts' values, and both facts holding there, so does the bound. The same holds of a group no fact of which names a product, whose numbers' own products are true of the values found. So a fact that has nothing to do with a bound costs it a row, and not a product with every other fact, by which a bound on `i * w + j` ran out of the cap beside six equations on other numbers.
///
/// **A later stage may tie what was apart**, a value a decision chooses being `i * x` where one fact is of `i` and another of `x`: those are multiplied then ([`Pairs`]).
///
/// **It is said of values, and a bound rounded to whole numbers asks for whole ones** ([`rounding`]): a product left out may be one that rounds to a refutation. So `1 <= 6 * x + 8 * y`, `5 * y <= 1` and `3 * x + 2 * y <= 1`, which no whole numbers satisfy, are left standing, their products unasked. Multiplying wherever the values are fractions proves these and runs other searches out of their rows.
pub fn multiply(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    negated: &[Fact],
    groups: &mut Option<Groups>,
) -> Result<bool, Error> {
    let now = Groups::tied(facts, negated);
    let pairs = Pairs::Tied {
        now: now.clone(),
        before: groups.take(),
    };
    let gained = multiplied(context, atoms, facts, negated, &pairs)?;
    *groups = Some(now);

    Ok(gained)
}

/// What asking for the facts of the divisions met came to (`divisions`).
pub enum Divided {
    /// None was left to read, or none that states anything not held.
    Nothing,
    /// Some were read.
    Read,
    /// This one was left, which states something not held, and the search has read its [`DIVISIONS`].
    Capped(Box<Undivided>),
}

/// Add to `facts` what the divisions they and the goal are read over state, of those the values `found` break (`Reader::divisions`), with what the operations that brings define.
///
/// Read after every other stage over the same facts, so a bound proved without them is proved as it was, and one search's worth at a time: the values the next leaves say which are worth reading.
pub fn divisions(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    target: Option<&Target>,
    found: Option<&[(Monomial, Rational)]>,
) -> Result<Divided, Error> {
    profile!("entailment::divisions");
    let mut reader = Reader::new(atoms);
    std::mem::swap(&mut reader.read, facts);
    let divided = loop {
        let asked = reader.read.defined.divided.len();
        let divided = reader.divisions(context, target, found)?;
        // Those that stated nothing not held leave the others to be asked.
        if !matches!(divided, Divided::Nothing) || reader.read.defined.divided.len() == asked {
            break divided;
        }
    };
    if matches!(divided, Divided::Read) {
        reader.definitions(context, target)?;
        reader.naturals(context, target)?;
    }
    std::mem::swap(&mut reader.read, facts);

    Ok(divided)
}

/// Multiply what a stage after the products read of numbers that `asked`, the groups they were asked for in, tied already: `1 <= n` of an `n != 0` beside `n * w`, with each fact of the group. Whether `facts` gained a product.
///
/// **Asked after those stages, searched over in one of its own, and taken back where it proves nothing.** A stage reads what the one before it left, so products that prove nothing would be read by each that follows, and run it out of the rows it proves a bound within.
pub fn multiply_late(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    negated: &[Fact],
    asked: Groups,
) -> Result<bool, Error> {
    multiplied(context, atoms, facts, negated, &Pairs::Late(asked))
}

/// Whether `facts` gained a product of two that `pairs` takes, those of each case and the negated goal among them.
fn multiplied(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    negated: &[Fact],
    pairs: &Pairs,
) -> Result<bool, Error> {
    let products = products(context, atoms, facts, negated, pairs)?;
    let cased = case_products(context, atoms, facts, negated, pairs)?;
    let gained = cased || !products.is_empty();
    facts.facts.extend(products);

    Ok(gained)
}

/// The product of each pair of `facts` and the negated goal that `pairs` takes, through `le_mul`: `a <= b` and `c <= d` give `a * d + b * c <= a * c + b * d`, read as every fact is — the products Mathlib's `nlinarith` adds before its linear search, each a fact whose monomials that search reads as unknowns.
///
/// A natural's sign is a factor only over one atom, and never beside another natural's, whose product conversion decides; a pair at two carriers is taken at `Int`, the `Nat` factor's sides widened as a sum's are. A pair whose `le/mul` is not in scope is left out.
fn products(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &Facts,
    negated: &[Fact],
    pairs: &Pairs,
) -> Result<Vec<Fact>, Error> {
    let factors = facts.factors(negated);
    let mut reader = Reader::new(atoms);
    for (index, first) in factors.iter().enumerate() {
        for second in &factors[index + 1..] {
            if pairs.takes(first, second) {
                product(context, &mut reader, first, second)?;
            }
        }
    }
    Ok(reader.read.facts)
}

/// The products `pairs` takes of each case's own facts with the factors [`products`] multiplies and with one another, added to that case: a fact a split opens — the disequality an equality goal is refuted through among them — is multiplied where it holds, as the negated goal of an order is; and so is each case within a case, by the facts of the one it stands in too. Whether any case gained one.
fn case_products(
    context: &mut Context,
    atoms: &mut Atoms,
    facts: &mut Facts,
    negated: &[Fact],
    pairs: &Pairs,
) -> Result<bool, Error> {
    let factors = facts
        .factors(negated)
        .into_iter()
        .cloned()
        .collect::<Vec<_>>();
    let mut gained = false;
    for split in &mut facts.splits {
        gained |= multiply_cases(context, atoms, split, &factors, pairs)?;
    }
    Ok(gained)
}

/// [`case_products`] of the two cases of `split`, which stand where `factors` do.
fn multiply_cases(
    context: &mut Context,
    atoms: &mut Atoms,
    split: &mut Split,
    factors: &[Fact],
    pairs: &Pairs,
) -> Result<bool, Error> {
    let mut gained = false;
    for case in [&mut split.holds, &mut split.fails] {
        let own = case
            .facts
            .iter()
            .filter(|fact| !fact.is_product())
            .cloned()
            .collect::<Vec<_>>();
        let mut reader = Reader::new(atoms);
        for (index, first) in own.iter().enumerate() {
            for second in factors.iter().chain(&own[index + 1..]) {
                if pairs.takes(first, second) {
                    product(context, &mut reader, first, second)?;
                }
            }
        }
        let read = reader.read.facts;
        gained |= !read.is_empty();
        case.facts.extend(read);
        if case.splits.is_empty() {
            continue;
        }
        let within = [factors, own.as_slice()].concat();
        for split in &mut case.splits {
            gained |= recurse(|| multiply_cases(context, atoms, split, &within, pairs))?;
        }
    }
    Ok(gained)
}

impl Facts {
    /// What [`products`] multiplies: the facts and the negated goal, no product among them, and a natural's sign only over one atom.
    fn factors<'f>(&'f self, negated: &'f [Fact]) -> Vec<&'f Fact> {
        self.facts
            .iter()
            .chain(negated)
            .filter(|fact| !fact.is_product())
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

/// The product of `first` and `second` through `le_mul`, admitted by `reader`; nothing for two naturals' signs, or where the law is not in scope.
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
        (Integral::Natural, Integral::Natural) => Integral::Natural,
        (Integral::Integer, _) | (_, Integral::Integer) => Integral::Integer,
    };
    let Some(le_mul) = bound_law(context, carrier, |laws| laws.le_mul) else {
        return Ok(());
    };
    let [([a, b], below), ([c, d], above)] = match carrier {
        Integral::Natural => [first, second].map(Fact::at_own_carrier),
        Integral::Integer => [first, second].map(|fact| at_integers(context, fact)),
    };
    let arguments = [
        (Plicity::Implicit, embed(&a)),
        (Plicity::Implicit, embed(&b)),
        (Plicity::Implicit, embed(&c)),
        (Plicity::Implicit, embed(&d)),
        (Plicity::Explicit, below),
        (Plicity::Explicit, above),
    ];
    let proof = cited(le_mul, arguments);
    let times = |left: &Term, right: &Term| carrier.product(left.clone(), right.clone());
    let statement = comparison_of(
        carrier,
        Comparison::AtMost,
        &carrier.sum(times(&a, &d), times(&b, &c)),
        &carrier.sum(times(&a, &c), times(&b, &d)),
    );
    let origin = Origin::Product(
        Box::new(first.origin.clone()),
        Box::new(second.origin.clone()),
    );
    reader.admit(context, statement, proof, origin)
}

/// `fact` at `Int`: its sides, and a proof of its bound between them. One at `Int` is handed back as it stands. One at `Nat` has its sides widened, and is proved by the function that takes two naturals in order to their widenings in order, `<=`'s own step, applied at the fact's. Written over the sides themselves the step may not be met: in an arm that settles an operand's sign its magnitude widened is the operand, and no natural.
fn at_integers(context: &mut Context, fact: &Fact) -> ([Term; 2], Lowered) {
    if fact.carrier == Integral::Integer {
        return fact.at_own_carrier();
    }
    let holds = global(context.syntax().proof.holds);
    let [left, right, ordered] = [(); 3].map(|()| context.fresh(None));
    let sides = [left, right].map(|side| Lowered::free_var(&side));
    let [low, high] = sides.clone();
    let stated = Lowered::apply(
        holds.clone(),
        [Lowered::intrinsic(Intrinsic::NatLe(low, high))],
    );
    let [low, high] = sides.map(|side| Lowered::intrinsic(Intrinsic::NatToInt(side)));
    let widened = Lowered::apply(holds, [Lowered::intrinsic(Intrinsic::IntLe(low, high))]);
    let body = bound(context, widened, Lowered::free_var(&ordered));
    let natural = Lowered::intrinsic(Intrinsic::NatType);
    let proof = Lowered::apply(
        Lowered::func(
            [(left, natural.clone()), (right, natural), (ordered, stated)],
            body,
        ),
        [embed(&fact.left), embed(&fact.right), fact.proof.clone()],
    );
    let sides =
        [&fact.left, &fact.right].map(|side| Term::intrinsic(Intrinsic::NatToInt(side.clone())));
    (sides, proof)
}

/// What a statement names once its heads are opened.
enum Opened {
    /// A comparison the fragment reads, over its operands as stated.
    Comparison(Term),
    /// A conjunction, its conjuncts as stated.
    Conjunction(Halves),
}

/// The two halves of a conjunction or of a disjunction, as it is stated.
#[derive(Clone)]
pub struct Halves {
    pub first: Term,
    pub second: Term,
    /// How many of the conditions the second joins, as it is written, may be taken off it one after another, what is left each time stating something by itself ([`left_standing`]).
    pub steps: usize,
}

impl Halves {
    /// `first` and `second`, of which nothing has been asked.
    fn unasked([first, second]: [&Term; 2]) -> Self {
        Self {
            first: first.clone(),
            second: second.clone(),
            steps: 0,
        }
    }

    /// What the second joins in turn, as `joins` reads it, where what is left past its first condition is known to state something by itself: read off it as it is written, with nothing asked again.
    fn further(&self, joins: fn(&Term) -> Option<[&Term; 2]>) -> Option<Self> {
        let steps = self.steps.checked_sub(1)?;
        let further = joins(&self.second)?;

        Some(Self {
            steps,
            ..Self::unasked(further)
        })
    }
}

/// What `stated` opens to ([`reached`]), a conjunction only where each operand stands by itself ([`standing`]).
fn opened(context: &mut Context, stated: &Term) -> Result<Option<Opened>, Error> {
    let reached = reached(context, stated)?;

    standing(context, stated, reached)
}

/// `reached`, what `stated` opens to, or `None` where it is a conjunction an operand of which does not stand by itself ([`each_stands`]). That elaborates, so it is asked in the scope as it is and never in the view a guard is settled in ([`Context::settling`]), whose close hands back what was judged before it on the ground that reduction alone ran.
fn standing(
    context: &mut Context,
    stated: &Term,
    reached: Option<Opened>,
) -> Result<Option<Opened>, Error> {
    match reached {
        Some(Opened::Conjunction(halves)) => {
            Ok(each_stands(context, stated, halves, conjoins)?.map(Opened::Conjunction))
        }
        reached => Ok(reached),
    }
}

/// `stated` opened a layer at a time by its heads alone, as a guard's resolved spelling is, until it is a comparison or a conjunction: `None` where it becomes none of them. What is answered is spelled as the statement spells it, as an arm's key spells a guard: a conjunction's first operand is reduced only to be asked whether the scope decides it.
///
/// What a negation negates is opened by its own heads: `a != b` is `Bool/not(a == b)`, whose `a == b` is a call of its concept's method. A negation of anything but a comparison is none of them.
fn reached(context: &mut Context, stated: &Term) -> Result<Option<Opened>, Error> {
    let head = open_until(context, stated, |term| {
        let read =
            conjoins(term).is_some() || negation_of(term).is_some() || compared(term).is_some();

        read.then(|| term.clone())
    })?;
    let Some(head) = head else {
        return Ok(None);
    };
    if let Some(halves) = conjoins(&head) {
        let halves = Halves::unasked(halves);
        // The scope decides a match it holds a fact of, and the arm it takes is what is stated.
        return match decided(context, &halves.first)? {
            Some(true) => recurse(|| reached(context, &halves.second)),
            Some(false) => Ok(None),
            None => Ok(Some(Opened::Conjunction(halves))),
        };
    }
    let comparison = match negation_of(&head) {
        Some(negated) => open_until(context, negated, |term| {
            compared(term).map(|_| Term::negated(term.clone()))
        })?,
        None => Some(head),
    };

    Ok(comparison.map(Opened::Comparison))
}

/// Whether `comparison` is `Bool/not` of one the scope decides: it then refutes the scope, or says nothing of it, as its reduct reads. Read off its sides, that would wait for a law of their order, and a disequality for the last reading ([`Reader::distinct`]).
fn is_settled(context: &mut Context, comparison: &Term) -> Result<bool, Error> {
    Ok(negation_of(comparison).is_some() && decided(context, comparison)?.is_some())
}

/// A guard as it reads in one view of the arms around it where it came out as one case, its own equation withheld ([`Context::settling`]): what its heads open it to ([`reached`]), and its reduct as the reader reads one ([`read_as`]).
struct GuardRead {
    reached: Option<Opened>,
    reduct: Term,
}

impl GuardRead {
    /// The guard `name` names, `written` as its arm spells it, as it stood where its arm opened: with the guards assumed before it in view.
    fn own(
        context: &mut Context,
        name: &EntryName,
        written: &Term,
        case: bool,
    ) -> Result<Self, Error> {
        let own = context.own_bound(name);

        Self::at(context, name, written, case, own)
    }

    /// The same guard as the arms inside its own leave it, where there are any and they do not decide it: decided, it states nothing by itself.
    ///
    /// **And where its equation could answer that reading** ([`may_answer`]). An arm inside may put into the guard what the guard does not name, as `small(f(y))` is `x < 5` in an arm that takes `f(y)` for `some(x)`. The guard's equation is put to that form where every equation in force could be an arm's own, and beside one that could not be it is put to none over a name its scrutinee has not: there the fact would be true and its proof refused, and the guard is read as it stood.
    fn left(
        context: &mut Context,
        name: &EntryName,
        written: &Term,
        case: bool,
    ) -> Result<Option<Self>, Error> {
        let height = context.scrutinee_height();
        if height <= context.own_bound(name) {
            return Ok(None);
        }
        let left = Self::at(context, name, written, case, height)?;
        if left.reduct.as_bool().is_some() {
            return Ok(None);
        }
        let answered = may_answer(context, name, &left.reduct).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(left.reduct.clone(), refusal)
            })
        })?;

        Ok(answered.then_some(left))
    }

    fn at(
        context: &mut Context,
        name: &EntryName,
        written: &Term,
        case: bool,
        height: Height,
    ) -> Result<Self, Error> {
        context.reading_guard(name, height, false, written, |context| {
            let reduct = read_as(context, written, case)?;

            Ok(Self {
                reached: reached(context, written)?,
                reduct,
            })
        })
    }
}

/// The two halves of the conjunction `stated` is, by what its heads open it to, `reached`, and otherwise by its `reduct`: `None` where it is none by either, or a half does not stand by itself ([`each_stands`]).
fn halves(
    context: &mut Context,
    stated: &Term,
    reached: Option<Opened>,
    reduct: &Term,
) -> Result<Option<Halves>, Error> {
    match standing(context, stated, reached)? {
        Some(Opened::Conjunction(halves)) => Ok(Some(halves)),
        _ => conjoined_in(context, stated, reduct),
    }
}

/// The case `decision` reduces to, where it reduces to one.
fn decided(context: &mut Context, decision: &Term) -> Result<Option<bool>, Error> {
    Ok(reduce_with(context, decision)?.as_bool())
}

/// `halves`, of the conjunction or the disjunction that `stated`, a decision that stands, is opened or reduced to and `joins` reads, where each of the two states something by itself: where one does not, nothing is read of the decision, since a proof that names the two would not check, whatever it is of.
///
/// **A second that joins others is asked how far it may be taken apart** ([`left_standing`]), and is not asked again where what it joins is read ([`Halves::further`]): asked whole at each condition of a chain, the last of `n` would be elaborated `n` times.
///
/// **A second the statement hands to a call stands where the call does**, an argument being read with no arm opened around it. Of `both(a, both(b, …))`, which opens to `match a | true => both(b, …) | false => false end`, all that is left would otherwise be elaborated at each condition.
///
/// Any other is an arm, which may need the case it is of ([`stands`]). **The first may need what opening the decision took from it**: opened at `y + z`, a function of `v : Vect(n)` whose arm `cons(k, r)` holds `Eq/refl()` as a proof that `n` is `k + 1` holds one of nothing, no arm solving a sum.
///
/// **So the first is asked only where it is no part of `stated` as that is written.** The first of a written `a && b` is, handed on as it stands, and asked again it would be elaborated once more for nothing.
///
/// **And apart from the declaration's budget**, on what a guard may spend the first time it is read: it is asked of each fact in scope, whether or not a proof needs it. One that takes more ([`Context::within_first_allowance`]) is read as one that stands, since only a proof that names it tells, and that proof is checked: a fact's as it is written, and the one that joins a bound's two halves by the certifier alone, the law being handed each half unread ([`applied`](super::applied)).
fn each_stands(
    context: &mut Context,
    stated: &Term,
    halves: Halves,
    joins: fn(&Term) -> Option<[&Term; 2]>,
) -> Result<Option<Halves>, Error> {
    let Halves { first, second, .. } = &halves;
    let handed = matches!(&**stated, Subterm::Apply(_)) && children(stated).contains(second);
    let steps = match handed && joins(second).is_none() {
        true => 0,
        false => match left_standing(context, second, joins)? {
            Some(steps) => steps,
            None => return Ok(None),
        },
    };
    let first_stands = children(stated).contains(first)
        || context
            .within_first_allowance(first, |context| stands(context, first))?
            .unwrap_or(true);

    Ok(first_stands.then_some(Halves { steps, ..halves }))
}

/// How many of the conditions `decision` joins by what `joins` reads, as it is written, may be taken off it one after another, what is left each time standing by itself ([`stands`]); `None` where it does not stand itself.
///
/// **Each condition is asked by itself, up to the first that does not stand.** Where all do, so does whatever is left. Where one needs another before it, what is left stands for as long as it holds all that a condition after it needs, and, up to that first one, for no longer: so the last place it stands at is found by halves, and what is left is read a number of times that grows as the logarithm of how many conditions there are, and not once at each.
fn left_standing(
    context: &mut Context,
    decision: &Term,
    joins: fn(&Term) -> Option<[&Term; 2]>,
) -> Result<Option<usize>, Error> {
    // Each condition beside what is left from it on, which the last is itself.
    let mut chain = Vec::new();
    let mut rest = decision;
    while let Some([condition, further]) = joins(rest) {
        chain.push((condition, rest));
        rest = further;
    }
    chain.push((rest, rest));

    let mut leaning = None;
    for (at, (condition, _)) in chain.iter().enumerate() {
        if !stands(context, condition)? {
            leaning = Some(at);
            break;
        }
    }
    let mut fails = match leaning {
        None => return Ok(Some(chain.len() - 1)),
        // The first is asked in no case, so the whole does not stand where it does not.
        Some(0) => return Ok(None),
        Some(at) => at,
    };
    if !stands(context, decision)? {
        return Ok(None);
    }
    let mut standing = 0;
    while fails - standing > 1 {
        let middle = standing + (fails - standing) / 2;
        let (_, left) = chain[middle];
        match stands(context, left)? {
            true => standing = middle,
            false => fails = middle,
        }
    }

    Ok(Some(standing))
}

/// Whether the arm `decision` stands outside its match: an arm is elaborated knowing the case it is of, and one that needs it, as `match i < n | true => List/get(xs, i) == x | false => false end` does, states nothing outside it.
///
/// **It is asked with what each of its metavariables came to in its place.** A metavariable is asked its type alone, solved or not, and one a bound waited on was solved in the arm: the `n != 0` that `first(v)` needs, given once `v` says its `n`, is `refl` there, which proves it under that case and nowhere else.
pub fn stands(context: &mut Context, decision: &Term) -> Result<bool, Error> {
    let decision = zonk_solved_term_metas(context, decision);
    let holding = case_of(context, embed(&decision), true);

    elaborates(context, &holding)
}

/// The two operands of the conjunction `term` is, `match a | true => b | false => false end`: what `a && b` unfolds to, whatever declares it.
pub fn conjoins(term: &Term) -> Option<[&Term; 2]> {
    let (head, [at_false, at_true]) = arms(term)?;

    (at_false.as_bool() == Some(false)).then_some([head, at_true])
}

/// The two operands of the disjunction `term` is, `match a | true => true | false => b end`: what `a || b` unfolds to, whatever declares it.
pub fn disjoins(term: &Term) -> Option<[&Term; 2]> {
    let (head, [at_false, at_true]) = arms(term)?;

    (at_true.as_bool() == Some(true)).then_some([head, at_false])
}

/// Whether `term` is `&&`, `||` or `Bool/not`, each as the match it unfolds to.
pub fn operates(term: &Term) -> bool {
    conjoins(term).is_some() || disjoins(term).is_some() || negation_of(term).is_some()
}

/// `decision` as what it states is read off it: what it computes to ([`computed`]), and where that is a match on a truth value, with each arm that opens to a value as that value ([`value_of`]). So `Bool/xor(c, true)`, whose arms are `Bool/not(true)` and `true`, is read as the negation of `c` it is.
///
/// **What is come to through a recursion's call is read as the operator it is, and only where what is read of that call, coming out `holds`, is seen to end** ([`is_seen_to_end`]), however the recursion steps. It is that call otherwise, of which nothing is read.
fn read_as(context: &mut Context, decision: &Term, holds: bool) -> Result<Term, Error> {
    let Computed { call, form } = computed(context, decision)?;
    let read = with_arms(context, form, value_of)?;

    match call {
        Some(call) if !operates(&read) || !is_seen_to_end(context, Some(&call), &read, holds)? => {
            Ok(call)
        }
        _ => Ok(read),
    }
}

/// The match on a truth value that `call`, a recursion's call as reduction hands it back, comes to past an arm: `match p(x) | true => every(rest, p) | false => false end` of `every([x, ..rest], p)`. `None` of any other term, and of a call that comes to one past no arm: `down(n)`, which is `match 0 < n | true => down(n - 1) | false => false end`, would be opened at `n - 1` as at `n`, where nothing is known of `n`.
///
/// **It is what conversion opens the call to** where it meets it against that match ([`unfold_spelling`]), so what is read there is what a proof of the call proves. Reduction hands back the call, a match written in place being run in its case alone ([`force`](curios_rules::force)).
fn past_an_arm(context: &mut Context, call: &Term) -> Result<Option<Term>, Error> {
    if Reducer::called_member(context, call).is_none() {
        return Ok(None);
    }
    let unfolded = unfold_spelling(context, call).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(call.clone(), refusal)
        })
    })?;
    let Some(unfolded) = unfolded else {
        return Ok(None);
    };
    let unfolded = unfolded_with(context, &unfolded)?;
    let Some((_, reached)) = arms(&unfolded) else {
        return Ok(None);
    };
    // The match its heads open it to, whose arms still stand where none was taken.
    let written = opened_to_a_match(context, call)?;
    let stands = written
        .as_ref()
        .and_then(arms)
        .is_some_and(|(_, written)| written == reached);

    Ok((!stands).then_some(unfolded))
}

/// What a decision computes to ([`computed`]).
struct Computed {
    /// The recursion's call it is come to through, where `form` is a match on a truth value and is come to through one.
    call: Option<Term>,
    form: Term,
}

/// What `decision` computes to, past every call reduction kept, and of a recursion's call the match on a truth value it comes to past an arm ([`past_an_arm`]), where it comes to one.
///
/// **The call is read before anything demands its value.** Demanded, a recursion's call whose step is a `match` in place is handed back, as `&&` and `||` are one, and a call whose step is another function's is gone past, `every([y, ..rest], p)` coming to `both(p(y), every(rest, p))` where that is how it steps ([`force`](curios_rules::force)). A reader that took the call off what is handed back would never see the second, and would read a recursion that gets no smaller a call at a time, for as long as its budget lasts ([`is_seen_to_end`]).
fn computed(context: &mut Context, decision: &Term) -> Result<Computed, Error> {
    // A decision written as a recursion's call is that call: a call reached through a field, `all(n, p).0`, is gone past by plain reduction as well.
    let folded = match Reducer::called_member(context, decision) {
        Some(_) => decision.clone(),
        None => reduce(context, decision.clone()).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(decision.clone(), refusal)
            })
        })?,
    };
    let reduced = reduce_with(context, decision)?;
    let unfolded = unfolded_with(context, &reduced)?;
    if arms(&unfolded).is_some() {
        let called = Reducer::called_member(context, &folded).is_some();

        return Ok(Computed {
            call: called.then_some(folded),
            form: unfolded,
        });
    }

    Ok(match past_an_arm(context, &unfolded)? {
        Some(matched) => Computed {
            call: Some(unfolded),
            form: matched,
        },
        None => Computed {
            call: None,
            form: unfolded,
        },
    })
}

/// The last call of a member met on the way to a match ([`calls_beneath`]).
#[derive(Clone)]
struct LastCall {
    /// The member, by its name, whatever levels it is called at: two members that call each other are two, each held against its own last call.
    member: Global,
    /// How large the call is written, whole and then in each argument ([`written_sizes`]): `None` for a measure that did not fall at every call of the member before it.
    sizes: Vec<Option<u64>>,
}

/// Whether what is read of `matched`, what `call` comes to past an arm where it is come to through one, comes to an end where it comes out `holds`, each part of a match read as the match it computes to ([`computed`]), its condition as its arms are.
///
/// **That a call takes an arm does not say that it ends, and nor does a proof that the recursion does.** `every([x, ..rest], p)` takes its list apart and is over at `rest`. But `upto(false, n, p)`, which hands on its flag as it was given it, takes the arm of that flag at `n - 1` as at `n`. It ends for every value `n` has, since `n - 1` is below `n`, and nothing here is a value: `n` is a variable and is never taken apart.
///
/// **What is taken apart is what is written, so where that gets smaller at every call it ends**: where each call is written smaller than the last call of the same member on the way to it, by one measure that is the same all the way, one of its arguments or the whole call. A way without end calls some member without end, the measures of it still falling only get fewer, and one number would fall for ever. Two measures that take turns would not end: `(a - 1, b + 5)` and then `(a + 3, b - 4)` falls in one or the other at every call.
///
/// **The whole call is a measure for the sake of a recursion inside another.** In `every(xs, (y) => every(ys, q))` the inner call's list is no part of the outer's, and the call is a part of the function the outer is handed. An argument is one for the sake of what grows beside it, a list of what was seen.
///
/// **Where a call is written no smaller, what the match says for certain is asked** ([`said_for_certain`]): each side of an `&&` that holds, and of an `||` that fails. `upto(false, n, p)` hands on its flag, stops at `n == 0` and calls itself at `n - 1`. Two guards that say neither `n` nor `n - 1` is zero leave it `p(n - 1)`, `p(n - 1 - 1)` and a call that says by cases what it says, since `n - 1 - 1` may be zero. Beneath those cases stands the next call, and the flag takes its arm there too, without end. So what is certain ends after as many steps as there are guards, and is read, and the call it ends at is left as the call it is. Held to the measure alone, or gone through whole, more known would prove less.
///
/// **What says nothing for certain is gone through whole, and may end all the same.** That some `k` below `n` has `p(k)`, `p(n - 1) || any(n - 1, p)`, is one of two things at every step, and it has as many steps as there are guards where it hands on no flag.
///
/// **Neither is gone through on more than a guard may spend the first time**, and a call of a recursion that ran out so before on less ([`Context::within_one_reading`]), since what has no end takes whatever it is given.
///
/// **All of it is asked before any is read**: of a call and the next alone, two measures that take turns would be a yes each time. A yes for one call is a yes for each it was found to end through, so what is read is read to its end. It is remembered of each of them ([`Context::note_ending`]), or a recursion of `n` steps would be walked again at each, in the square of `n`. A call not seen to end is left as the call it is.
///
/// **One it takes too long to answer of is no call that does not end.** One written smaller at every call met is asked on what the search under way may spend on one, and where nothing settles the bound without it on more, as a guard is ([`Guards::read_on_more`]). A refusal names each still left ([`Context::within_reading`]).
fn is_seen_to_end(
    context: &mut Context,
    call: Option<&Term>,
    matched: &Term,
    holds: bool,
) -> Result<bool, Error> {
    if call.is_some_and(|call| context.is_ending(call)) {
        return Ok(true);
    }
    let named = call.unwrap_or(matched);
    let smaller = context.within_reading(named, matched, |context| {
        calls_beneath(context, call, matched, true)
    })?;
    let met = match smaller {
        Some(Ok(met)) => met,
        Some(Err(member)) => {
            let certain =
                context.within_one_reading(member, named, (true, matched), |context| {
                    said_for_certain(context, call, matched, holds)
                })?;
            let whole = match certain {
                Some(Some(Certain { met, stops })) => {
                    context.note_by_cases(stops);

                    Some(Ok(met))
                }
                Some(None) if !context.is_by_cases(matched) => {
                    context.within_one_reading(member, named, (false, matched), |context| {
                        calls_beneath(context, call, matched, false)
                    })?
                }
                Some(None) | None => None,
            };
            let Some(Ok(met)) = whole else {
                return Ok(false);
            };

            met
        }
        None => return Ok(false),
    };
    context.note_ending(met);

    Ok(true)
}

/// What a recursion says for certain ([`said_for_certain`]).
struct Certain {
    /// Every call of a recursion it says it through.
    met: Vec<Term>,
    /// What each call of one of those recursions comes to at which it says by cases what it says.
    stops: Vec<Term>,
}

/// Every call of a recursion through which `matched`, coming out `holds`, says something for certain ([`certain_parts`]), `call` ahead of them where it is come to through one. `None` where `matched` itself says by cases what it says. It goes on through a part that is certain and through no other, and what may have no end is ended by what it may spend.
fn said_for_certain(
    context: &mut Context,
    call: Option<&Term>,
    matched: &Term,
    holds: bool,
) -> Result<Option<Certain>, Error> {
    let Some(mut open) = certain_parts(context, matched, holds)? else {
        return Ok(None);
    };
    let mut met = call.cloned().into_iter().collect::<Vec<_>>();
    let mut stops = Vec::new();
    while let Some((part, holds)) = open.pop() {
        // What a call computes to may be remembered, and a way that goes round would then cost nothing.
        context.spend(Cost::STEP).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(part.clone(), refusal)
            })
        })?;
        let Computed { call, form } = computed(context, &part)?;
        if arms(&form).is_none() {
            continue;
        }
        match certain_parts(context, &form, holds)? {
            Some(parts) => {
                met.extend(call);
                open.extend(parts);
            }
            None => {
                if let Some(call) = call
                    && met.iter().any(|known| member_of(known) == member_of(&call))
                {
                    stops.push(with_arms(context, form, value_of)?);
                }
            }
        }
    }

    Ok(Some(Certain { met, stops }))
}

/// What the match on a truth value `matched` says for certain where it comes out `holds`, each part beside what that part comes out as: its condition, and the arm it came out by. `None` where it may have come out by either ([`by_one_arm`]).
fn certain_parts(
    context: &mut Context,
    matched: &Term,
    holds: bool,
) -> Result<Option<Vec<(Term, bool)>>, Error> {
    let Some(OneArm {
        condition,
        taken,
        arm,
    }) = by_one_arm(context, matched, holds)?
    else {
        return Ok(None);
    };
    let mut parts = vec![(condition, taken)];
    parts.extend(arm.map(|arm| (arm, holds)));

    Ok(Some(parts))
}

/// Every call of a recursion that `matched` comes to, `call` ahead of them where it is come to through one, or, where they are to be written `smaller`, the member the first that is not calls ([`is_written_smaller`]). It ends where they are, and is otherwise ended by what it may spend.
fn calls_beneath(
    context: &mut Context,
    call: Option<&Term>,
    matched: &Term,
    smaller: bool,
) -> Result<Result<Vec<Term>, Global>, Error> {
    let mut last = Vec::new();
    let mut met = Vec::new();
    if let Some(call) = call {
        if smaller {
            is_written_smaller(context, call, &mut last)?;
        }
        met.push(call.clone());
    }
    let mut open = vec![(matched.clone(), last)];
    while let Some((matched, last)) = open.pop() {
        // What a call computes to may be remembered, and a way that goes round would then cost nothing.
        context.spend(Cost::STEP).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(matched.clone(), refusal)
            })
        })?;
        let (condition, [at_false, at_true]) = arms(&matched).expect("a match on a truth value");
        for part in [condition, at_false, at_true] {
            let Computed { call, form } = computed(context, part)?;
            if arms(&form).is_none() {
                continue;
            }
            let mut last = last.clone();
            if let Some(call) = call {
                if smaller && !is_written_smaller(context, &call, &mut last)? {
                    return Ok(Err(member_of(&call)));
                }
                met.push(call);
            }
            open.push((form, last));
        }
    }

    Ok(Ok(met))
}

/// The member `call`, a recursion's, calls.
fn member_of(call: &Term) -> Global {
    call.called()
        .expect("a recursion's call names its member")
        .name
}

/// Whether `call`, a recursion's, is written smaller than the last call of its member in `last`, by a measure that has fallen at each of them, and put in that one's place there. The first call of a member is.
fn is_written_smaller(
    context: &mut Context,
    call: &Term,
    last: &mut Vec<LastCall>,
) -> Result<bool, Error> {
    let member = member_of(call);
    let sizes = written_sizes(context, call)?;
    let Some(at) = last.iter().position(|known| known.member == member) else {
        last.push(LastCall {
            member,
            sizes: sizes.into_iter().map(Some).collect(),
        });
        return Ok(true);
    };

    let mut falls = false;
    for (known, size) in last[at].sizes.iter_mut().zip(sizes) {
        *known = known.filter(|before| size < *before).map(|_| size);
        falls |= known.is_some();
    }

    Ok(falls)
}

/// How large `call` is written, and then how large each of its arguments is ([`written_size`]), each read by value: reduced, and with what a `let` and an arm in force put for its names, so that `[a, ..tail]` counts what `tail` holds from the first call on.
fn written_sizes(context: &mut Context, call: &Term) -> Result<Vec<u64>, Error> {
    let arguments = call
        .call_arguments()
        .into_iter()
        .map(|argument| {
            let value = reduce_with(context, argument)?;

            Ok(written_size(&context.certifier_spelling(&value)))
        })
        .collect::<Result<Vec<_>, Error>>()?;
    let mut sizes = vec![arguments.iter().copied().fold(0, u64::saturating_add)];
    sizes.extend(arguments);

    Ok(sizes)
}

/// What `decision`, a bound's, is read as ([`read_as`]), with each arm that computes to a truth value as that value ([`computed_value_of`]), where that makes an operator of a match no operator is read in: `a == yes(0)`, whose arms are `yes(0)` and `Bool/not(yes(0))`, is `a && true` where `yes(0)` is `true`. `None` where it makes none, or one is read in it already.
///
/// **Asked of a bound and of no fact.** A bound is read where its proof is asked for and pays for its own arms, where a fact is read at every bound in its scope.
pub fn with_arms_computed(context: &mut Context, decision: &Term) -> Result<Option<Term>, Error> {
    let read = read_as(context, decision, true)?;
    if operates(&read) {
        return Ok(None);
    }
    let computed = with_arms(context, read, computed_value_of)?;

    Ok(operates(&computed).then_some(computed))
}

/// `term` with each arm `value_of` answers for as the value it answers, where it is a match on a truth value.
fn with_arms(
    context: &mut Context,
    term: Term,
    value_of: fn(&mut Context, &Term) -> Result<Option<bool>, Error>,
) -> Result<Term, Error> {
    let Subterm::Match(match_) = &*term else {
        return Ok(term);
    };
    let Cases::Bool {
        false_case,
        true_case,
    } = &match_.cases
    else {
        return Ok(term);
    };
    let read = |context: &mut Context, arm: &Term| {
        Ok::<_, Error>(match value_of(context, arm)? {
            Some(value) => Term::intrinsic(Intrinsic::Bool(value)),
            None => arm.clone(),
        })
    };
    let cases = Cases::Bool {
        false_case: read(context, false_case)?,
        true_case: read(context, true_case)?,
    };

    Ok(Subterm::Match(Match {
        cases,
        ..match_.clone()
    })
    .into())
}

/// The truth value `arm` opens to by its heads alone, a match on a value among them taken at its arm, as `Bool/not(true)` opens to `false`; `None` where it opens to none. Nothing else is computed: an arm runs in its case alone, and what one costs is no cost of a statement that is only read.
fn value_of(context: &mut Context, arm: &Term) -> Result<Option<bool>, Error> {
    let mut current = arm.clone();
    for _ in 0..RESOLVED_SPELLING_LAYERS {
        if let Some(value) = current.as_bool() {
            return Ok(Some(value));
        }
        let taken = arms(&current).and_then(|(head, [at_false, at_true])| {
            head.as_bool().map(|case| match case {
                true => at_true.clone(),
                false => at_false.clone(),
            })
        });
        let next = match taken {
            Some(taken) => Some(taken),
            None => open_step(context, &current)?,
        };
        match next {
            Some(next) => current = next,
            None => return Ok(None),
        }
    }
    Ok(None)
}

/// The truth value `arm` computes to on what a guard may spend the first time it is read, apart from the declaration's budget; `None` where it computes to none, or takes more.
fn computed_value_of(context: &mut Context, arm: &Term) -> Result<Option<bool>, Error> {
    let allowance = context.first_allowance();
    match context.aside(allowance, |context| reduce_with(context, arm)) {
        Ok(reduct) => Ok(reduct.as_bool()),
        Err(error) if error.is_exhausted() => Ok(None),
        Err(error) => Err(error),
    }
}

/// The scrutinee of a match on a truth value and its arms, at `false` and at `true`.
pub fn arms(term: &Term) -> Option<(&Term, [&Term; 2])> {
    match &**term {
        Subterm::Match(Match {
            head,
            cases:
                Cases::Bool {
                    false_case,
                    true_case,
                },
            ..
        }) => Some((head, [false_case, true_case])),
        _ => None,
    }
}

/// The one arm a decision that is a match on a truth value came out by, and the case it is of.
pub struct OneArm {
    pub condition: Term,
    pub taken: bool,
    /// The arm, which came out as the decision did; `None` where it is a truth value itself, which says nothing the case does not.
    pub arm: Option<Term>,
}

/// The arm `decision` came out as `holds` by, where its heads open it to a match on a truth value whose other arm is the other value: the second operand of `a && b` where it holds and of `a || b` where it fails, whichever way about a program writes the match, and no arm of `Bool/not(a)`, whose case says it all. Where its heads open it to none, the match it computes to is read ([`computed`]), where a recursion's call is seen to end ([`is_seen_to_end`]): each condition told is elaborated, and all of them are paid from one allowance. `None` where it comes to no such match.
pub fn one_arm(
    context: &mut Context,
    decision: &Term,
    holds: bool,
) -> Result<Option<OneArm>, Error> {
    let matched = match opened_to_a_match(context, decision)? {
        Some(matched) => matched,
        None => {
            let Computed { call, form } = computed(context, decision)?;
            if arms(&form).is_none() || !is_seen_to_end(context, call.as_ref(), &form, holds)? {
                return Ok(None);
            }

            form
        }
    };

    by_one_arm(context, &matched, holds)
}

/// The arm `matched`, a match on a truth value, came out as `holds` by, where its other arm is the other value. `None` where it is no such match, or may have come out by either.
fn by_one_arm(context: &mut Context, matched: &Term, holds: bool) -> Result<Option<OneArm>, Error> {
    let Some((condition, [at_false, at_true])) = arms(matched) else {
        return Ok(None);
    };
    let (if_false, if_true) = (value_of(context, at_false)?, value_of(context, at_true)?);
    let other = Some(!holds);
    let (taken, arm, value) = if if_false == other {
        (true, at_true, if_true)
    } else if if_true == other {
        (false, at_false, if_false)
    } else {
        return Ok(None);
    };

    Ok(Some(OneArm {
        condition: condition.clone(),
        taken,
        arm: value.is_none().then(|| arm.clone()),
    }))
}

/// Whether a part of `decision`, which came out as `holds`, joins a condition to one that is asked under it, so that the search reads nothing of the part: what a condition is told by itself for.
///
/// **A decision the search reads apart is asked a half at a time**, as it reads it ([`each_stands`]), and one that joins nothing says no more told again than it did there, read or not. Of `p(2) && (p(1) && p(0))` the search read three statements about a function nothing is known of, and each told as a fact of its own would be a proof to write that states what was read.
pub fn leans(context: &mut Context, decision: &Term, holds: bool) -> Result<bool, Error> {
    let mut open = vec![(decision.clone(), holds, None)];
    while let Some((decision, holds, known)) = open.pop() {
        let joins: fn(&Term) -> Option<[&Term; 2]> = match holds {
            true => conjoins,
            false => disjoins,
        };
        let halves = match (known, holds) {
            (Some(halves), _) => Some(halves),
            (None, true) => conjunction(context, &decision)?,
            (None, false) => {
                let reduced = read_as(context, &decision, false)?;

                disjoined_in(context, &decision, &reduced)?
            }
        };
        if let Some(halves) = halves {
            let further = halves.further(joins);
            open.push((halves.first, holds, None));
            open.push((halves.second, holds, further));
            continue;
        }
        match one_arm(context, &decision, holds)? {
            Some(OneArm { arm: Some(_), .. }) => return Ok(true),
            Some(OneArm {
                condition,
                taken,
                arm: None,
            }) => open.push((condition, taken, None)),
            None => {}
        }
    }

    Ok(false)
}

/// The match on a truth value the heads of `decision` open it to ([`open_until`]), or `None` where opening stops first.
fn opened_to_a_match(context: &mut Context, decision: &Term) -> Result<Option<Term>, Error> {
    open_until(context, decision, |term| {
        arms(term).is_some().then(|| term.clone())
    })
}

/// The conjuncts of `reduced`, the reduct of the decision `stated`, where it is a conjunction each operand of which stands by itself.
fn conjoined_in(
    context: &mut Context,
    stated: &Term,
    reduced: &Term,
) -> Result<Option<Halves>, Error> {
    match conjoins(reduced) {
        Some(halves) => each_stands(context, stated, Halves::unasked(halves), conjoins),
        None => Ok(None),
    }
}

/// What a statement is, opened by its heads.
pub enum Headed {
    /// `Holds(decision)`.
    Decision(Term),
    /// `Eq(carrier)(left, right)`.
    Equation(Term, Term, Term),
}

/// What opening `stated` by its heads reaches — a named proposition standing for one, the `i < n` it was written as — or `None` where it reaches neither a decision that holds nor an equation.
pub fn headed(context: &mut Context, stated: &Term) -> Result<Option<Headed>, Error> {
    let holds = Global::Authored(context.syntax().proof.holds.authored());
    let equality = Global::Authored(context.syntax().equality.family.authored());
    open_until(context, stated, |term| match &**term {
        Subterm::Apply(Apply { head, arguments }) if names(head, holds) => {
            match arguments.as_slice() {
                [decision] => Some(Headed::Decision(decision.term.clone())),
                _ => None,
            }
        }
        _ => equation_of(equality, term)
            .map(|sides| sides.map(Term::clone))
            .map(|[carrier, left, right]| Headed::Equation(carrier, left, right)),
    })
}

/// The decision `stated` holds, opened by its heads to `Holds(decision)` ([`headed`]), or `None` where opening reaches no `Holds`.
pub fn held(context: &mut Context, stated: &Term) -> Result<Option<Term>, Error> {
    Ok(match headed(context, stated)? {
        Some(Headed::Decision(decision)) => Some(decision),
        Some(Headed::Equation(..)) | None => None,
    })
}

/// The truth value `stated` says something of, opened by its heads ([`headed`]): the decision it holds, or the left side of an equation at `Bool`. `None` where it is neither.
pub fn truth_value_of(context: &mut Context, stated: &Term) -> Result<Option<Term>, Error> {
    Ok(match headed(context, stated)? {
        Some(Headed::Decision(decision)) => Some(decision),
        Some(Headed::Equation(carrier, left, _)) => match &*reduce_with(context, &carrier)? {
            Subterm::Intrinsic(Intrinsic::BoolType) => Some(left),
            _ => None,
        },
        None => None,
    })
}

/// The carrier and the two sides of the equation `term` is, `equality` naming `Eq`, or `None` where it is none.
pub fn equation_of(equality: Global, term: &Term) -> Option<[&Term; 3]> {
    let Subterm::InductType(equation) = &**term else {
        return None;
    };
    match (equation.params.as_slice(), equation.indices.as_slice()) {
        ([carrier], [left, right]) if equation.name == equality => Some([carrier, left, right]),
        _ => None,
    }
}

/// `Holds(decision)` at the instance of `Holds` `stated` opens to, so a part of the decision `stated` holds is stated as `stated` is; `None` where opening reaches no `Holds`.
pub fn holding(
    context: &mut Context,
    stated: &Term,
    decision: &Term,
) -> Result<Option<Term>, Error> {
    let holds = Global::Authored(context.syntax().proof.holds.authored());
    open_until(context, stated, |term| match &**term {
        Subterm::Apply(Apply { head, arguments }) if names(head, holds) && arguments.len() == 1 => {
            Some(Term::apply(head.clone(), [decision.clone()]))
        }
        _ => None,
    })
}

/// The sides of `reduced`, the reduct of the decision `stated`, where it is a disjunction each operand of which stands by itself.
fn disjoined_in(
    context: &mut Context,
    stated: &Term,
    reduced: &Term,
) -> Result<Option<Halves>, Error> {
    match disjoins(reduced) {
        Some(halves) => each_stands(context, stated, Halves::unasked(halves), disjoins),
        None => Ok(None),
    }
}

/// The two conjuncts of `decision`, where it is a conjunction: as its spelling states them where opening its heads reaches one, and as its reduct does otherwise, as a `Bool` function unfolding to one is.
pub fn conjunction(context: &mut Context, decision: &Term) -> Result<Option<Halves>, Error> {
    conjunction_by(context, decision, StatedBy::Reduct)
}

/// The two conditions of `decision` where it is a conjunction whose second needs the first, and so states nothing by itself ([`stands`]), read as [`conjunction`] reads one. `None` where it is no conjunction, and where the second stands.
pub fn leaning(context: &mut Context, decision: &Term) -> Result<Option<[Term; 2]>, Error> {
    let Halves { first, second, .. } = match reached(context, decision)? {
        Some(Opened::Conjunction(halves)) => halves,
        Some(Opened::Comparison(_)) => return Ok(None),
        None => match conjoins(&read_as(context, decision, true)?) {
            Some(halves) => Halves::unasked(halves),
            None => return Ok(None),
        },
    };
    let leans = !stands(context, &second)? && stands(context, &first)?;

    Ok(leans.then_some([first, second]))
}

/// How far a statement is read for the conjunction it is.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum StatedBy {
    /// Opened by its heads alone.
    Heads,
    /// Reduced where its heads open to none.
    Reduct,
}

/// [`conjunction`], read as far as `stated_by` says.
fn conjunction_by(
    context: &mut Context,
    decision: &Term,
    stated_by: StatedBy,
) -> Result<Option<Halves>, Error> {
    if let Some(Opened::Conjunction(halves)) = opened(context, decision)? {
        return Ok(Some(halves));
    }
    if stated_by == StatedBy::Heads {
        return Ok(None);
    }
    let reduced = read_as(context, decision, true)?;

    conjoined_in(context, decision, &reduced)
}

/// A decision that is a disjunction, or a side of one, as the tree of its sides.
///
/// **`||` is the match it unfolds to** ([`disjoins`]), and so is a side that is one, a program's own or an operator's.
pub struct Disjunction {
    /// The decision, as the disjunction it is a side of spells it.
    pub stated: Term,
    pub parts: Parts,
}

/// What a [`Disjunction`] is read as.
pub enum Parts {
    /// One decision, and the variable the proof's split on it puts for a proof of its case ([`split`]).
    Side { decision: Term, case: Free },
    /// `first || second`.
    Or(Box<[Disjunction; 2]>),
}

impl Disjunction {
    /// The sides, left to right, each with its case's variable.
    pub fn sides(&self) -> Vec<(&Term, Free)> {
        match &self.parts {
            Parts::Side { decision, case } => vec![(decision, *case)],
            Parts::Or(sides) => sides.iter().flat_map(Disjunction::sides).collect(),
        }
    }
}

/// `decision` as the tree of its sides, where it is a disjunction: opened by its heads to a `||` and otherwise read reduced, as [`conjunction`] reads a conjunction, each side read the same way in turn.
pub fn disjunction(context: &mut Context, decision: &Term) -> Result<Option<Disjunction>, Error> {
    let read = |term: &Term| disjoins(term).map(Halves::unasked);
    // Its reduct is asked first: a match the scope decides is no disjunction, whatever its heads open to. It is read as failing, which is how a bound that is one is proved.
    let Some(reduct) = read(&read_as(context, decision, false)?) else {
        return Ok(None);
    };
    let halves = open_until(context, decision, read)?.unwrap_or(reduct);
    let Some(halves) = each_stands(context, decision, halves, disjoins)? else {
        return Ok(None);
    };
    Ok(Some(Disjunction {
        stated: decision.clone(),
        parts: either(context, halves)?,
    }))
}

/// `left || right`, each side read, and the right by what it joins in turn, where that is known ([`Halves::further`]) and the scope does not decide it.
fn either(context: &mut Context, halves: Halves) -> Result<Parts, Error> {
    let known = match halves.further(disjoins) {
        Some(further) if decided(context, &halves.second)?.is_none() => Some(further),
        _ => None,
    };
    let Halves { first, second, .. } = halves;
    let left = recurse(|| side(context, first))?;
    let right = match known {
        Some(halves) => Disjunction {
            stated: second,
            parts: recurse(|| either(context, halves))?,
        },
        None => recurse(|| side(context, second))?,
    };
    Ok(Parts::Or(Box::new([left, right])))
}

/// A side of a disjunction: the tree of its own sides, where it is a disjunction, and otherwise the decision as it stands.
fn side(context: &mut Context, stated: Term) -> Result<Disjunction, Error> {
    if let Some(tree) = disjunction(context, &stated)? {
        return Ok(tree);
    }
    let parts = Parts::Side {
        decision: stated.clone(),
        case: context.fresh(None),
    };
    Ok(Disjunction { stated, parts })
}

/// Whether `head` is `name` at any instance, as an elaborated statement writes a declaration.
fn names(head: &Term, name: Global) -> bool {
    matches!(&**head, Subterm::Instance(instance) if instance.name == name)
}

/// `term` opened one step by its head, or `None` where that opens no further. Whoever reads a term as it is written goes by this step, so that what one of them sees through each does.
///
/// - **A call** is opened one application layer, as the resolved spelling opens one ([`open_layer`]).
/// - **A `let`** is read as its values, as reduction reads one ([`step_let`]). A row of several guards is written behind one: what a value takes where any of them fails is a function of no argument, bound once and called from each.
/// - **A metavariable** elaboration has solved is its solution, so the statement `prove()` leaves implicit is read as the same statement written is, and a proof of it names what it names.
pub fn open_step(context: &mut Context, term: &Term) -> Result<Option<Term>, Error> {
    match &**term {
        Subterm::Let(let_) => {
            let read = step_let(context, let_.clone()).map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::reduce_exhausted(term.clone(), refusal)
                })
            })?;

            Ok(Some(read))
        }
        Subterm::Metavar(_) => {
            let solved = zonk_solved_term_metas(context, term);

            Ok((solved != *term).then_some(solved))
        }
        _ => open_layer(context, term),
    }
}

/// What `term` is one more than, where a sum with the literal `1` writes it, as `a < b` is `a + 1 <= b`: the sum itself, the call of its concept's method it is written as, or the successor a match's case is written as. Any other call is a term of its own, whatever it comes to.
fn one_above(context: &mut Context, term: &Term) -> Result<Option<Term>, Error> {
    let summed = |term: &Term| match &**term {
        Subterm::Intrinsic(Intrinsic::NatAdd(below, step) | Intrinsic::IntAdd(below, step)) => {
            Some(is_literal_one(step).then(|| below.clone()))
        }
        Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(floor, below)))
            if *floor == Natural::one() && !Nat::is_zero(below) =>
        {
            Some(Some(below.clone()))
        }
        _ => None,
    };
    let by_a_method = matches!(
        &**term,
        Subterm::Apply(Apply { head, .. })
            if matches!(&**head, Subterm::Proj(Proj { field: Field::Struct(..), .. }))
    );
    let sum = match by_a_method {
        true => open_until(context, term, summed)?,
        false => summed(term),
    };

    Ok(sum.flatten())
}

/// What `found` answers of `term` or of the first it is opened to a step at a time ([`open_step`]) that it answers of, or `None` where opening stops first. Bounded as the resolved spelling is.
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
        match open_step(context, &current)? {
            Some(opened) => current = opened,
            None => return Ok(None),
        }
    }
    Ok(None)
}

/// `Holds(decision)`, and `Holds(Bool/not(decision))` where the case is that it fails, the negation as it unfolds.
pub fn case_of(context: &Context, decision: Lowered, holds: bool) -> Lowered {
    let stated = match holds {
        true => decision,
        false => negation(decision),
    };
    Lowered::apply(global(context.syntax().proof.holds), [stated])
}

/// `Bool/not(decision)`, as it unfolds.
fn negation(decision: Lowered) -> Lowered {
    Lowered::negated(decision)
}

/// A proof of `statement` by whether `guard` holds: `holds` over `case` a proof of the guard, and `fails` over `case` a proof of its negation.
///
/// It is the convoy `((b, on, off) => match b | true => on(True/qed()) | false => off(True/qed()) end)(guard, (case) => holds, (case) => fails)`, `on` a function of `Holds(b)` and `off` one of `Holds(Bool/not(b))`.
///
/// **The match is on a variable, never on `guard`.** An arm of a match on `guard` would know its case by the equation the checkers record there, and a term that computes is recorded none, so a proof written over `d == 0` in a type would stop checking once a call puts a literal for `d`. Here the case is an argument, and what is put for a local of the guard reaches the proof as one.
pub fn split(
    context: &mut Context,
    guard: &Term,
    case: Free,
    statement: &Lowered,
    fails: Lowered,
    holds: Lowered,
) -> Lowered {
    let [decision, on, off] = [(); 3].map(|()| context.fresh(None));
    let goal = Lowered::hole(context.mint_metavar());
    let arm = |answer: &Free| Lowered::apply(Lowered::free_var(answer), [qed(context)]);
    let cases = Lowered::bool_match(Lowered::free_var(&decision), goal, arm(&off), arm(&on));
    let body = bound(context, statement.clone(), cases);
    let mut answering = |holds: bool| {
        let asked = case_of(context, Lowered::free_var(&decision), holds);
        Lowered::func_type([(context.fresh(None), asked)], statement.clone())
    };
    let binders = [
        (decision, Lowered::intrinsic(Intrinsic::BoolType)),
        (on, answering(true)),
        (off, answering(false)),
    ];
    let given = |proof: Lowered, holds: bool| {
        Lowered::func([(case, case_of(context, embed(guard), holds))], proof)
    };
    Lowered::apply(
        Lowered::func(binders, body),
        [embed(guard), given(holds, true), given(fails, false)],
    )
}

/// `first || second`, as a function of its first side.
fn either_of(first: Lowered, second: Lowered) -> Lowered {
    Lowered::bool_match(
        first,
        Lowered::intrinsic(Intrinsic::BoolType),
        second,
        Lowered::intrinsic(Intrinsic::Bool(true)),
    )
}

/// `Holds(decision)` as elaboration leaves it, at no universe: what a report names a conjunct's fact and an open bound by.
pub fn held_as(context: &Context, decision: &Term) -> Term {
    let holds = Global::Authored(context.syntax().proof.holds.authored());
    Term::apply(
        Term::instance(holds, Universes::default()),
        [decision.clone()],
    )
}

/// A conjunct of a conjunction from `proof`, of the whole: the second by `at_second`, and otherwise the first.
///
/// `(b, h) => match b | true => … | false => match h end end` applied to `first` and `proof`, `h` a proof of `b && second`: where `b` is `true` that is the second, which `h` proves, and where it is `false` it is `false`, which `h` refutes. Over a variable, for the reason [`split`] gives.
fn conjunct(
    context: &mut Context,
    embedded: &mut Embed,
    [first, second]: [&Term; 2],
    at_second: bool,
    proof: Lowered,
) -> Lowered {
    let [first, second] = [first, second].map(|operand| embedded.embed(operand));
    let holds = global(context.syntax().proof.holds);
    let decision = context.fresh(None);
    let whole = context.fresh(None);
    let stated = Lowered::apply(
        holds.clone(),
        [Lowered::conjoined(
            Lowered::free_var(&decision),
            second.clone(),
        )],
    );
    let (part, held) = match at_second {
        true => (second, Lowered::free_var(&whole)),
        false => (Lowered::free_var(&decision), qed(context)),
    };
    let refuted = eliminate(context, Lowered::free_var(&whole));
    let goal = Lowered::hole(context.mint_metavar());
    let cases = Lowered::bool_match(Lowered::free_var(&decision), goal, refuted, held);
    let body = bound(context, Lowered::apply(holds, [part]), cases);
    let binders = [
        (decision, Lowered::intrinsic(Intrinsic::BoolType)),
        (whole, stated),
    ];
    Lowered::apply(Lowered::func(binders, body), [first, proof])
}

/// That a side of a disjunction fails, from `proof` that the whole does: the second by `at_second`, and otherwise the first.
///
/// `(b, h) => match b | true => match h end | false => … end` applied to `first` and `proof`, `h` a proof of `Bool/not(b || second)`: where `b` is `false` that is `Bool/not(second)`, which `h` proves, and where it is `true` it is `false`, which `h` refutes. Over a variable, for the reason [`split`] gives.
fn disjunct(
    context: &mut Context,
    embedded: &mut Embed,
    [first, second]: [&Term; 2],
    at_second: bool,
    proof: Lowered,
) -> Lowered {
    let [first, second] = [first, second].map(|operand| embedded.embed(operand));
    let holds = global(context.syntax().proof.holds);
    let decision = context.fresh(None);
    let whole = context.fresh(None);
    let either = either_of(Lowered::free_var(&decision), second.clone());
    let stated = Lowered::apply(holds.clone(), [negation(either)]);
    let (side, held) = match at_second {
        true => (second, Lowered::free_var(&whole)),
        false => (Lowered::free_var(&decision), qed(context)),
    };
    let refuted = eliminate(context, Lowered::free_var(&whole));
    let goal = Lowered::hole(context.mint_metavar());
    let cases = Lowered::bool_match(Lowered::free_var(&decision), goal, held, refuted);
    let body = bound(context, Lowered::apply(holds, [negation(side)]), cases);
    let binders = [
        (decision, Lowered::intrinsic(Intrinsic::BoolType)),
        (whole, stated),
    ];
    Lowered::apply(Lowered::func(binders, body), [first, proof])
}

/// That the second of two decisions comes out as `holds` says, from `proof` that one of the two does and `other` that the first does not.
///
/// `(b, h, n) => match b | true => match n end | false => h end` applied to `first`, `proof` and `other`, for `||`: `h` a proof of `b || second` and `n` one of `Bool/not(b)`, so where `b` is `false` that is `second`, which `h` proves, and where it is `true` `n` refutes it. For `&&`, `h` a proof of `Bool/not(b && second)` and `n` one of `b`, with the arms the other way about. Over a variable, for the reason [`split`] gives.
fn remaining(
    context: &mut Context,
    embedded: &mut Embed,
    [first, second]: [&Term; 2],
    holds: bool,
    proof: Lowered,
    other: Lowered,
) -> Lowered {
    let [first, second] = [first, second].map(|operand| embedded.embed(operand));
    let [decision, whole, apart] = [(); 3].map(|()| context.fresh(None));
    let variable = Lowered::free_var(&decision);
    let joined = match holds {
        true => either_of(variable.clone(), second.clone()),
        false => Lowered::conjoined(variable.clone(), second.clone()),
    };
    let stated = case_of(context, joined, holds);
    let unlike = case_of(context, variable.clone(), !holds);
    let shown = Lowered::free_var(&whole);
    let refuted = eliminate(context, Lowered::free_var(&apart));
    let (at_false, at_true) = match holds {
        true => (shown, refuted),
        false => (refuted, shown),
    };
    let goal = Lowered::hole(context.mint_metavar());
    let cases = Lowered::bool_match(variable, goal, at_false, at_true);
    let statement = case_of(context, second, holds);
    let body = bound(context, statement, cases);
    let binders = [
        (decision, Lowered::intrinsic(Intrinsic::BoolType)),
        (whole, stated),
        (apart, unlike),
    ];
    Lowered::apply(Lowered::func(binders, body), [first, proof, other])
}

/// That a match on `decision` with `arms`, the false one and the true one, is the arm its case takes, from `proof` of that case.
///
/// `(b, h) => match b | true => Eq/refl() | false => match h end end` applied to `decision` and `proof`, for the case that it holds, `h` a proof of `b`; and the arms the other way about for the case that it fails. Over a variable, for the reason [`split`] gives.
fn taken(
    context: &mut Context,
    carrier: Integral,
    decision: &Term,
    arms: [&Term; 2],
    holds: bool,
    proof: Lowered,
) -> Lowered {
    let equality = context.syntax().equality;
    let [variable, case] = [(); 2].map(|()| context.fresh(None));
    let asked = case_of(context, Lowered::free_var(&variable), holds);
    let chosen = Lowered::bool_match(
        Lowered::free_var(&variable),
        embed(&carrier.type_()),
        embed(arms[0]),
        embed(arms[1]),
    );
    let equal = Lowered::apply(
        Lowered::apply(global(equality.family), Vec::<Lowered>::new()),
        [chosen, embed(arms[usize::from(holds)])],
    );
    let refuted = eliminate(context, Lowered::free_var(&case));
    let same = Lowered::apply(global(equality.refl), Vec::<Lowered>::new());
    let (fails, stands) = match holds {
        true => (refuted, same),
        false => (same, refuted),
    };
    let goal = Lowered::hole(context.mint_metavar());
    let cases = Lowered::bool_match(Lowered::free_var(&variable), goal, fails, stands);
    let body = bound(context, equal, cases);
    let binders = [
        (variable, Lowered::intrinsic(Intrinsic::BoolType)),
        (case, asked),
    ];
    Lowered::apply(Lowered::func(binders, body), [embed(decision), proof])
}

/// `match refuted end`: a proof whose type reduces to an equation of two values apart, eliminated in the place of whatever is expected. The family is a name alone, elaboration reading the scrutinee's own, so a proof of an empty family's goes the same way.
pub fn eliminate(context: &mut Context, refuted: Lowered) -> Lowered {
    let goal = Lowered::hole(context.mint_metavar());
    let cases = Vec::<(curios_core::Atom, Vec<(Plicity, Free)>, Lowered)>::new();
    let equality = Global::Authored(context.syntax().equality.family.authored());
    Lowered::induct_match_marked(equality, refuted, goal, cases, None)
}

/// `let x: statement = body; x`: `body` elaborated against `statement` rather than against whatever position it is put in.
pub fn bound(context: &mut Context, statement: Lowered, body: Lowered) -> Lowered {
    let binder = context.fresh(None);
    Lowered::let_(&binder, statement, body, Lowered::free_var(&binder))
}

/// A comparison's carrier, relation and operands, for the four the fragment reads, a strict order among them as the `a + 1 <= b` it is spelled as, and for `Bool/not` of one as it unfolds ([`negation_of`]), read as the comparison true exactly when `c` is false: `Bool/not(a < b)` is `b <= a`, and `Bool/not(a == b)` is `a != b`, which is how `!=` is spelled. A negation is read wherever its comparison is — a fact, a guard, the goal and a side of a disjunction — and a negated bound is another proposition than the strict one it is read as, so what proves the one is carried to the other by the order's `le_of_not` ([`of_failed`]). One negation is read here and no more: `Bool/not(Bool/not(c))` is `c` by a law of `Bool`'s, which neither checker takes, so a decision negated twice and a negation's false arm are read as `c` by a split the proof writes ([`undone`]).
///
/// Read off the term as it stands and reduced no further: under a guard's own arm the comparison inside reduces to the case the arm decides.
fn sides(comparison: &Term) -> Option<(Integral, Comparison, Term, Term)> {
    let (comparison, negated) = match negation_of(comparison) {
        Some(negated) => (negated, true),
        None => (comparison, false),
    };
    let (carrier, relation, [left, right]) = compared(comparison)?;
    let (left, right) = (left.clone(), right.clone());
    Some(match (negated, relation) {
        (false, relation) => (carrier, relation, left, right),
        // The order is total: `a <= b` is false exactly where `b < a`.
        (true, Comparison::AtMost) => (carrier, Comparison::Less, right, left),
        (true, Comparison::Equal) => (carrier, Comparison::Unequal, left, right),
        (true, _) => return None,
    })
}

/// Whether `stated` is a bound of a term by itself, which holds of every program and tells a reader nothing.
pub fn says_nothing(stated: &Term) -> bool {
    matches!(sides(stated), Some((_, Comparison::AtMost, left, right)) if left == right)
}

/// `proof` of `Bool/not(Bool/not(negated))` as a proof of `negated`, by the split that proves it of every decision, `(b, h) => match b | true => True/qed() | false => h end` applied to `negated` and `proof`: where `b` is `true` nothing is asked, and where it is `false` the hypothesis is a proof of `False`, each by `not`'s own steps, so no law of the library's is cited.
///
/// Over a variable, for the reason [`split`] gives.
fn undone(context: &mut Context, negated: &Term, proof: Lowered) -> Lowered {
    let holds = global(context.syntax().proof.holds);
    let decision = context.fresh(None);
    let hypothesis = context.fresh(None);
    let twice = negation(negation(Lowered::free_var(&decision)));
    let twice = Lowered::apply(holds.clone(), [twice]);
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

/// The proof of `high < low`, as the `high + 1 <= low` the order's `le_of_not` states, from `failed`, a proof of `Bool/not(low <= high)`: what a bound gives by failing, which neither checker reads off the bound. `None` where the law is not in scope.
fn of_failed(
    context: &Context,
    carrier: Integral,
    low: &Term,
    high: &Term,
    failed: Lowered,
) -> Option<Lowered> {
    let le_of_not = bound_law(context, carrier, |laws| laws.le_of_not)?;
    let operands = [embed(low), embed(high), failed];
    Some(cited_at(le_of_not, operands))
}

/// `left ⋈ right` at `carrier`, `⋈` being `<`, `==` or `!=`, and `<=` otherwise. A strict order is the bound of its left side's successor with no constant the two sides share taken off, which is how a law over the two states it: at `Int` taking one off is a law, and no step.
pub fn comparison_of(carrier: Integral, relation: Comparison, left: &Term, right: &Term) -> Term {
    if relation == Comparison::Unequal {
        return Term::negated(comparison_of(carrier, Comparison::Equal, left, right));
    }
    let (left, right) = (left.clone(), right.clone());
    Term::intrinsic(match (carrier, relation) {
        (Integral::Natural, Comparison::Less) => {
            Intrinsic::NatLe(carrier.sum(left, carrier.literal(1u32)), right)
        }
        (Integral::Natural, Comparison::Equal) => Intrinsic::NatEql(left, right),
        (Integral::Natural, _) => Intrinsic::NatLe(left, right),
        (Integral::Integer, Comparison::Less) => {
            Intrinsic::IntLe(carrier.sum(left, carrier.literal(1u32)), right)
        }
        (Integral::Integer, Comparison::Equal) => Intrinsic::IntEql(left, right),
        (Integral::Integer, _) => Intrinsic::IntLe(left, right),
    })
}

/// The witness a law of `concept` is read through at `carrier` ([`crossed_through`]): the one the table holds of the concept there, where a proof form may write it. The concept is asked first, so inside `/std` an item compiled before the vocabulary asks nothing of the table and waits for no witness. `None` is the form's miss, as a name out of scope is: the form is not written.
pub fn citing(context: &Context, concept: SyntaxName, carrier: Integral) -> Option<Global> {
    if !in_scope(context, &[concept]) {
        return None;
    }
    let head = match carrier {
        Integral::Natural => HeadKey::Nat,
        Integral::Integer => HeadKey::Int,
    };
    let concept = Global::Authored(concept.authored());
    let key = WitnessKey::from([head]);
    let Some(witness) = context.witness(&concept, &key) else {
        // No entry is no answer while the unit declares a witness at the key it has not elaborated: the attempt needs it and is void, as where resolution asks the table.
        context.witness_unfinished(&concept, &key, None);
        if withheld_at(context, &concept, &key) {
            context.note_denied();
        }
        return None;
    };
    may_apply(context, &witness.name).then_some(witness.name)
}

/// The witness an equality a carrier's own `==` decides is crossed through ([`crossed_through`]): `Eql/Lawful`'s at `carrier`.
fn crossing(context: &Context, carrier: Integral) -> Option<Global> {
    citing(context, context.syntax().eql.lawful.eq.concept, carrier)
}

/// The equation `left = right` from `proof` that their carrier's own `==` holds of them: `Eql/Lawful`'s law, read off `lawful`, its witness at the carrier ([`crossing`]), which is what a method's call is elaborated to where resolution fills its slots from the table. The carrier's own `==` is the dictionary that witness is declared at, so no `use` member in scope answers for it, and the law leaves nothing to resolve.
fn crossed_through(
    context: &Context,
    lawful: Global,
    left: &Term,
    right: &Term,
    proof: Lowered,
) -> Lowered {
    let law = context.syntax().eql.lawful.eq;
    Lowered::apply(
        Lowered::proj_label(Lowered::written(lawful), law.field),
        [embed(left), embed(right), proof],
    )
}

/// The law of a bound `law` picks among those the procedure cites at `carrier`, where it is in scope. `None` is the form's miss, as a name out of scope is: the form is not written.
fn bound_law(
    context: &Context,
    carrier: Integral,
    law: impl FnOnce(BoundLaws) -> SyntaxName,
) -> Option<SyntaxName> {
    let entailment = context.syntax().entailment;
    let laws = match carrier {
        Integral::Natural => entailment.natural.bound,
        Integral::Integer => entailment.integer.bound,
    };
    let law = law(laws);
    in_scope(context, &[law]).then_some(law)
}

/// `law(arguments…)`: a law the procedure cites, a declaration of the carrier it is stated at ([`bound_law`]), applied by its name. The procedure's facts are over the carrier's own operations, which the law states, so no `use` member in scope answers for one of them, and a citation leaves nothing to resolve.
pub fn cited(law: SyntaxName, arguments: impl IntoIterator<Item = (Plicity, Lowered)>) -> Lowered {
    Lowered::apply_marked(global(law), arguments)
}

/// [`cited`] at `operands`, each of them written plain.
pub fn cited_at(law: SyntaxName, operands: impl IntoIterator<Item = Lowered>) -> Lowered {
    let arguments = operands
        .into_iter()
        .map(|operand| (Plicity::Explicit, operand));
    cited(law, arguments)
}

/// `True/qed()`.
pub fn qed(context: &Context) -> Lowered {
    Lowered::apply(
        global(context.syntax().proof.true_qed),
        Vec::<Lowered>::new(),
    )
}
