//! What a refused bound's report says about the procedure: the facts it considered, each with where it came from, the propositions in scope it could not read that may bear on it, and an assignment of the atoms that satisfies the facts and falsifies the goal where the search produced one.
//!
//! Terms, not strings: the report is spelled where it is displayed, for the reader the bound's own spelling is for, so a fact reads as the author would write it. What the check of a proof the procedure wrote said is the one thing said otherwise ([`Conclusion::Rejected`]): it is about the compiler, so it is said where the check stands, in Curios/Core proper, as a certifier refusal is.

use {
    super::{
        CASES, Decision, Facts, Layout, Origin, Rational, Relevance, Respelling, Split, Target,
        check, closed_read, converted, field_read, layout, literal_of, names_beneath,
        read_decision, reduces_to_false, says_nothing, truth_value_of,
    },
    crate::{
        Atoms, Binders, Context, Error, HeldFrames, Integral, LINT_ALLOWANCE, Look, Monomial,
        Opened, Polynomial, Reported, Stop, Stopped, Uncomputed, children, evaluated_for_reader,
        goal_shown, is_prop, literal_carriers, locals_outside_spines, normalize, one_once_joined,
        reached_by_name, read_for_a_reader, read_outside_spines, reader_writes, reduce_by_name,
        reduce_with, synth_neutral, zonk_solved_term_metas,
    },
    curios_common::{Said, recurse},
    curios_core::{
        Atom, Build, Carrier, Cases, Entry, Field, Free, FuncType, Global, InductType, Intrinsic,
        Match, Names, Nat, Probe, Proj, ReduceError, Sequence, Subterm, Term,
    },
    curios_num::{Integer, Natural},
    curios_rules::{Obligation, written_congruence},
    curios_surface::{Lowered, Numeral, Spellable, Spelling, embed},
    std::{collections::HashSet, iter, mem, rc::Rc, slice},
};

/// What proving a claim by cases ran out of.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RanOutOf {
    /// The units it may spend.
    Units(u64),
    /// The cases one claim may open.
    Cases(usize),
}

/// Why the procedure proved nothing: what its search left, and what the report of it has yet to ask (`Asks`), which a refusal nobody shows never asks.
#[derive(Clone, Debug, Default)]
pub struct Refusal {
    /// The facts it considered, each spelled as the comparison it states, beside where it came from. That a natural is at least zero, and what an operation defines, are left out: they hold of every program, and naming them buries the facts a reader can act on.
    considered: Vec<(Origin, Reported)>,
    /// The propositions in scope it could not read that may bear on the bound: each stating a decision the view does not open, and each it does not read at all that mentions a local the bound does. One several conditions of which it could not read is here once ([`Facts::unread`]).
    unread: Vec<(Origin, Reported)>,
    /// Whether the facts in scope were read for it: those of a bound that is no comparison are not, and nothing is then said of which could be.
    scope_read: bool,
    /// The guards in scope that were not computed on as much as the search may spend on one ([`Guards`](super::Guards)): one may prove the bound, so the refusal is the budget's.
    uncomputed: Option<Box<Uncomputed>>,
    /// The recursions' calls the search read nothing of, each beside the refusal that asking whether it may be read ended in, on as much, where asking on more may answer ([`Guards::leave_calls`](super::Guards::leave_calls)): what one states may prove the bound.
    calls: Vec<(Reported, Option<ReduceError>)>,
    /// What the search concluded.
    conclusion: Conclusion,
    /// Whether the bound was an empty proposition, which only a contradiction among the facts proves: a counterexample then shows them all holding, not a goal failing.
    absurd: bool,
    /// Whether the counterexample is one a program is sure to take (`confirmed`): in any other each atom is read as a number of its own, which the report says.
    taken: bool,
    /// Whether it settles the bound: a program takes it, with every fact in scope read ([`Refusal::read_every_fact`]). A report states any other, with the heading above it, as what the search found.
    confirmed: bool,
    /// Of a bound that is a conjunction, the conjunct the rest of the refusal is about: the first one not proved, at the depth its conjunction nests it.
    conjunct: Option<Box<Reported>>,
    /// Where that conjunct stands: the half refused of each conjunction it is nested in, the innermost first.
    halves: Vec<Half>,
    /// Of an equation of two values proved member by member, the member the rest of the refusal is about: the first one not shown to be one in both.
    member: Option<Box<UnshownMember>>,
    /// The decision the bound asks for, as the bound spells it, where it is one: what a guard that decides the bound writes.
    goal: Option<Box<Reported>>,
    /// What asking again with the facts of the arms as hypotheses came to ([`from_hypotheses`](super::from_hypotheses)), where that was asked of the bound, or of the conjunct of it the refusal is about, which its conjunction is then not asked for.
    again: Option<Again>,
    /// The definition nothing unfolds that what was asked stopped at, once its report has looked ([`Refusal::look`]).
    stopped: Option<Box<Stopped>>,
    /// The flow out of the judgment of the bound that concluded with this refusal, where a hearing drew one ([`Held::flow_out`](curios_tracing::Held::flow_out)): what the judgment of the hole the bound leaves ends, reading the refusal beneath itself.
    flow: Option<u64>,
    /// What the report asks past what the search left, until it is made ([`Refusal::show`]): none where the bound was not searched.
    asks: Option<Box<Asks>>,
    /// What its own search met that the report says beside the conclusion.
    noted: Box<Noted>,
    /// What the search ran out of.
    capped: Capped,
    /// The conditions told of the facts this search read nothing of, where the bound was asked again over them ([`Refusal::read_again`]), until its report is made ([`Refusal::let_go_of_told`]).
    told: Option<Rc<ToldConditions>>,
    /// Of a claim proved by cases, the case this refusal is of, until its report is made ([`Refusal::show`]).
    unshown: Option<Box<Unshown>>,
    /// Beside that case, what asking the claim whole came to, where that ended in values: they are told in the case's place where they settle the claim.
    whole: Option<Box<Refusal>>,
    /// That case as the report names it, where the values found do not say which it is.
    case: Option<Box<Case>>,
    /// Whether a match was left unwritten for want of cases ([`CASES`]).
    short: bool,
    /// What proving the claim by cases ran out of, where it did.
    cases_ran_out: Option<RanOutOf>,
    /// The unknowns of the bound that are a call over a call, and of which no law it read says anything ([`laws()`](super::laws())).
    unsaid: Vec<Reported>,
    /// The first call standing in what was asked that is no term once it is opened, whatever is given a name, and the expression it is opened at, of which an arm can say nothing ([`from_hypotheses`](super::from_hypotheses)).
    unopened: Option<Box<[Reported; 2]>>,
}

/// A case of a claim that is not shown, as its report is to ask of it.
#[derive(Clone, Debug)]
pub struct Unshown {
    /// The frames it stands on.
    pub frames: HeldFrames,
    /// The claim there.
    pub claim: Term,
    /// Each match around it that was written for the claim, the outermost first.
    pub apart: Vec<Match>,
    /// The locals of the scope the claim was made in.
    pub standing: HashSet<Free>,
    /// The two decisions the claim equates, where each was being shown from the other.
    pub sides: Option<[Term; 2]>,
    /// Whether it is of a half of the claim, or of a member of the two values it equates, which is what a guard then has to decide.
    pub of_a_part: bool,
    /// The call the claim turns on there that was not opened, a call of its recursion having come to it.
    pub beyond: Option<Term>,
}

/// A case of a claim that is not shown, as a report names it.
#[derive(Clone, Debug, Default)]
pub struct Case {
    /// Each value taken apart, the outermost first, beside what it is there.
    pub apart: Vec<(Reported, Stands)>,
    /// Of an equation of two decisions, the one not shown there and the one it is to follow from.
    pub follows: Option<[Reported; 2]>,
    /// What the claim asks for there.
    pub asks: Option<Reported>,
    /// Whether that computes to `false`.
    pub fails: bool,
    /// The call the claim turns on next, one a recursion came to.
    pub beyond: Option<Reported>,
}

/// The member two values are not shown to be one in, as a report names it.
#[derive(Clone, Debug)]
pub struct UnshownMember {
    /// What it is called, each member it stands in ahead of it.
    pub path: Vec<MemberName>,
    pub wanted: MemberWanted<Reported>,
    /// The laws of the two values' own `==`, where it has none: they would prove the equation of the two through that comparison.
    pub laws: Option<Reported>,
}

impl UnshownMember {
    /// The equation not proved, where one is between the two.
    pub fn equation(&self) -> Option<&Reported> {
        match &self.wanted {
            MemberWanted::Equation(equation) => Some(equation),
            MemberWanted::NoEquation(_) => None,
        }
    }

    fn terms(&self) -> impl Iterator<Item = &Reported> {
        self.equation().into_iter().chain(&self.laws)
    }

    /// [`UnshownMember::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let equation = match &mut self.wanted {
            MemberWanted::Equation(equation) => Some(equation),
            MemberWanted::NoEquation(_) => None,
        };

        equation.into_iter().chain(&mut self.laws)
    }
}

/// What would show a member to be one in two values.
#[derive(Clone, Debug)]
pub enum MemberWanted<T> {
    /// That it is one in both.
    Equation(T),
    /// Nothing: its type names the member this is called, which does not compute to one value in both, so the two are of two types and no equation is between them.
    NoEquation(MemberName),
}

/// What a member of a value is called.
#[derive(Clone, Debug)]
pub struct MemberName {
    /// Whether it is a payload of a constructor, and otherwise a field.
    pub is_payload: bool,
    /// What reads it: its label, or the place a projection has.
    pub name: Option<String>,
    /// Its place among all the members, told where nothing reads it.
    pub place: usize,
}

/// What a value taken apart is in a case.
#[derive(Clone, Debug)]
pub enum Stands {
    /// This value, over the parts the case opens.
    Is(Reported),
    /// None of these keys, which a catch-all passed.
    NoneOf(Vec<Valued>),
}

impl Stands {
    /// What the value `matched` is on is where the context stands, `is` being what it computes to there: each part of it that a match further in took apart as the case it is.
    fn of(context: &Context, matched: &Match, is: &Term) -> Self {
        match &matched.cases {
            Cases::Switch { keys, .. } if keys.literals().all(|(key, _)| key != *is) => {
                Stands::NoneOf(
                    keys.literals()
                        .map(|(key, _)| Valued::Literal(embed(&key)))
                        .collect(),
                )
            }
            _ => Stands::Is(taken_apart(context, is, &[]).into()),
        }
    }

    /// The value, where it is told as one.
    fn term(&self) -> Option<&Reported> {
        match self {
            Stands::Is(is) => Some(is),
            Stands::NoneOf(_) => None,
        }
    }

    /// [`Stands::term`], to be written over.
    fn term_mut(&mut self) -> Option<&mut Reported> {
        match self {
            Stands::Is(is) => Some(is),
            Stands::NoneOf(_) => None,
        }
    }
}

impl Case {
    fn terms(&self) -> impl Iterator<Item = &Reported> {
        self.apart
            .iter()
            .flat_map(|(value, stands)| iter::once(value).chain(stands.term()))
            .chain(self.follows.iter().flatten())
            .chain(&self.asks)
            .chain(&self.beyond)
    }

    /// [`Case::terms`], to be written over.
    fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        self.apart
            .iter_mut()
            .flat_map(|(value, stands)| iter::once(value).chain(stands.term_mut()))
            .chain(self.follows.iter_mut().flatten())
            .chain(&mut self.asks)
            .chain(&mut self.beyond)
    }
}

/// The conditions a search was told of the facts in scope, each a fact it read.
#[derive(Clone, Debug)]
pub struct ToldConditions {
    /// The frames the bound was searched on.
    pub frames: HeldFrames,
    /// What each states, beside the local of the scope it was told of, or of whose proof field, and `None` where it was told of an arm's fact, which the arm gives.
    pub stated: Vec<(Option<Free>, Term)>,
}

impl ToldConditions {
    /// What they state on the frames `here`: each a fact that a search made there is told too. None where the bound was searched in an arm that does not stand there, and none told of a local that is not in scope there.
    pub fn standing(&self, here: &HeldFrames) -> Rc<[Term]> {
        if !self.frames.refinements_within(here) {
            return Rc::default();
        }

        self.stated
            .iter()
            .filter(|(of, _)| of.is_none_or(|of| here.binds_locally(&of)))
            .map(|(_, stated)| stated.clone())
            .collect()
    }
}

/// What a search ran out of, whether or not it went on past it.
#[derive(Clone, Debug, Default)]
pub struct Capped {
    /// The rows a stage may derive, where one ran out of them.
    pub rows: Option<usize>,
    /// The first division left unread, where there was one more than a search may read.
    pub division: Option<Box<Undivided>>,
}

impl Capped {
    /// Whether what was not derived or read may rule out the values found: any row may, and of the divisions one the facts join to the bound.
    fn may_rule_out(&self) -> bool {
        self.rows.is_some() || self.division.as_ref().is_some_and(|left| left.joined)
    }
}

/// A division whose facts a search left unread, having read as many as it may.
#[derive(Clone, Debug)]
pub struct Undivided {
    /// How many it may read.
    pub bound: usize,
    /// The quotient or the remainder.
    pub operation: Reported,
    /// The value whose fields state its facts, which a line above the bound may bind.
    pub facts: Reported,
    /// Whether the facts read join it to the bound, one leading to the next.
    pub joined: bool,
}

impl Undivided {
    fn terms(&self) -> [&Reported; 2] {
        [&self.operation, &self.facts]
    }

    fn terms_mut(&mut self) -> [&mut Reported; 2] {
        [&mut self.operation, &mut self.facts]
    }
}

/// What a search met on its way to a refusal that says nothing of the bound, and that its report has to say all the same.
#[derive(Clone, Debug, Default)]
pub struct Noted {
    /// Whether it was denied a lemma the unit declares and refused ([`Refusal::denied`]).
    pub denied: bool,
    /// What the check said of the first proof the search wrote that it refused ([`Refusal::unchecked`]).
    pub unchecked: Option<Said>,
}

impl Noted {
    /// Add what `other` met, after what this one did.
    pub fn add(&mut self, other: Noted) {
        self.denied |= other.denied;
        if self.unchecked.is_none() {
            self.unchecked = other.unchecked;
        }
    }
}

/// What the report of a refused search asks that reading what the search left does not answer, held as [`Pending`](crate::Pending) holds any other report's: computing it where the search refuses would spend the budget the bound is judged on, for words that may never be read.
#[derive(Clone, Debug)]
struct Asks {
    /// The frames the bound was searched on, which its questions are asked on: the reader of a report that holds another's refusal stands elsewhere.
    frames: HeldFrames,
    /// The statements the reader passed over that mention a local the bound does, each beside where it came from: which of them are propositions is asked.
    passed: Vec<(Origin, Reported)>,
    /// The others it passed over, which are told of nowhere: one may still speak of the values found, by what an arm is on or by a type the program chooses ([`may_be_ruled_out`]).
    aside: Vec<Reported>,
    /// Each reduct an operand was read through, beside the operand as stated: what an atom is written as, and beneath which its other names are looked for ([`names_beneath`]).
    spelled: Vec<[Reported; 2]>,
    /// Each atom a counterexample gives a value of its own, whatever products it values beside them, in the order the atoms were read: two of them apart may be equal by a law of the ring ([`equal_by_a_law`]).
    valued: Vec<(Reported, Rational)>,
    /// What says which of the values found are told, until it is asked ([`Refusal::tell_joined`]): none where every one is.
    joining: Option<Relevance>,
}

/// One of the two sides of a conjunction.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Half {
    First,
    Second,
}

/// What asking a refused bound again with the facts of its arms as hypotheses came to, short of a proof.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Again {
    /// The facts do not prove it so either, or not by a proof that may stand.
    Refused,
    /// It ran out of its allowance, so many units, which says nothing of the bound.
    RanOut(u64),
}

/// The search's conclusion, as the report states it.
#[derive(Clone, Debug, Default, PartialEq)]
pub enum Conclusion {
    /// Nothing was searched: the goal is no decision the fragment reads.
    #[default]
    Unsearched,
    /// Values that satisfy the facts and falsify the goal, each beside its atom as its reader writes the two ([`Valued`]): of what the bound names and what a fact joins to it (`Relevance::joined`), once the report asks which those are (`Refusal::tell_joined`), and of every atom where the facts alone are asked of, or where a program takes these and is not known to take the rest. Empty where there is none of those, as in a case no fact speaks of.
    Counterexample(Vec<(Reported, Valued)>),
    /// Values that satisfy the facts and falsify the goal, none of which is named: each is of a term nothing unfolds, which any value is one of as much, and what the terms stopped at is told in their place ([`Refusal::stopped`]); or the search did not read all the scope says, which may rule them out.
    Unvalued,
    /// Two calls the search found values for apart, which a law of the ring holds equal: one function at arguments that are the same or one number by a law. No program takes such values, so none is named.
    Equal(Box<EqualCalls>),
    /// Values that satisfy the facts and falsify the goal, over a product they do not make of its factors': the search reads a product as an unknown of its own, and a value it gives one may be no product of its factors', so it decided nothing and names no value. So too where the search over no product, which would name the atoms' values, ran out of its cap.
    Undecided,
    /// The search ran out (`Refusal::capped`), and has no values to name that a program is known to take.
    Exhausted,
    /// The claim was proved by cases until it would have opened more than it may, so nothing was found out.
    OutOfCases(usize),
    /// The search's budget ran out before the proof fields that may rule out the values it found were read, or a guard that may was not computed, so it names no value.
    Unfinished,
    /// A certificate was found and a name its proof applies is not in scope: inside `/std`, an item compiled before the vocabulary.
    Unwritten,
    /// A certificate was found and its proof did not check: the procedure's mistake, reported as the refusal it has to be, with what the check said.
    Rejected(Said),
    /// A certificate was found and its proof did not check, where two arms say something of this call of the recursion being elaborated: no defect, since the two are put together of a parameter alone, so it is told by the call and the way round it.
    Recursive(Reported),
    /// The bound is an equation at a type where no laws of its `==` resolve to prove it by: the laws it wants.
    Lawless(Reported),
}

/// Two calls a law of the ring holds equal, as a refused bound's report names them ([`Conclusion::Equal`]).
#[derive(Clone, Debug, PartialEq)]
pub struct EqualCalls {
    pub calls: [Reported; 2],
    /// What proves the arguments equal, and what makes the calls equal from it.
    pub law: [Reported; 2],
}

impl Conclusion {
    /// What a proof of `bound` written from `facts` where the context stands comes to where its check refused it, saying `checked`.
    ///
    /// Told as the limit on a call of the recursion being elaborated only where the bound leads to that call, itself or through a local a fact names beside one it does: a proof that fails beside two arms that say something of an unrelated call fails for a reason of its own.
    fn of_unchecked(
        context: &Context,
        bound: &Term,
        facts: &[(Origin, Reported)],
        checked: Said,
    ) -> Self {
        let mut reached = zonk_solved_term_metas(context, bound)
            .mentions()
            .locals()
            .copied()
            .collect::<HashSet<_>>();
        let mut unread = facts
            .iter()
            .map(|(_, stated)| zonk_solved_term_metas(context, stated.held()).mentions())
            .collect::<Vec<_>>();
        loop {
            let before = unread.len();
            unread.retain(|named| {
                let leads = named.locals().any(|local| reached.contains(local));
                if leads {
                    reached.extend(named.locals().copied());
                }
                !leads
            });
            if unread.len() == before {
                break;
            }
        }
        match context.call_in_two_equations(&reached) {
            Some(call) => Conclusion::Recursive(call.into()),
            None => Conclusion::Rejected(checked),
        }
    }
}

/// What a counterexample gives an atom, and the key a value was tested at.
#[derive(Clone, Debug, PartialEq)]
pub enum Valued {
    /// The literal its reader writes the value by.
    Literal(Lowered),
    /// The value a named one is where a part of it nobody named is the literal found for it, or the key it was tested at.
    Term(Reported),
    /// The number the search found, an integer or a fraction, where nothing says a literal of the atom's type is it.
    Number(Rational),
}

impl Valued {
    /// The value as a report writes it.
    pub fn spelled(&self, spelling: &Rc<Spelling>) -> String {
        match self {
            Valued::Literal(literal) => literal.spelled(spelling).to_string(),
            Valued::Term(value) => value.spelled(spelling).to_string(),
            Valued::Number(number) => number.to_string(),
        }
    }

    /// The integer the search found, where it found one and no literal has been written for it.
    fn integer(&self) -> Option<&Integer> {
        match self {
            Valued::Number(number) => number.integer(),
            Valued::Literal(_) | Valued::Term(_) => None,
        }
    }

    /// The term the value is told as, where it is.
    pub fn term(&self) -> Option<&Reported> {
        match self {
            Valued::Term(value) => Some(value),
            Valued::Literal(_) | Valued::Number(_) => None,
        }
    }

    /// [`Valued::term`], to be written over.
    pub fn term_mut(&mut self) -> Option<&mut Reported> {
        match self {
            Valued::Term(value) => Some(value),
            Valued::Literal(_) | Valued::Number(_) => None,
        }
    }

    /// The value as a term of the type of `part`, where it is one. A spent budget is handed up.
    fn at(&self, context: &mut Context, part: &Free) -> Result<Option<Term>, Error> {
        match self {
            Valued::Literal(written) => of_its_type(context, part, written),
            Valued::Number(number) => match number.integer() {
                Some(integer) => literal(context, part, integer),
                None => Ok(None),
            },
            Valued::Term(_) => Ok(None),
        }
    }

    /// The value of `atom` as a report shows it: an integer an atom of `Int` takes as its literal, which is signed.
    fn show(&mut self, context: &mut Context, atom: &Term) {
        if let Valued::Number(number) = self
            && let Some(integer) = number.integer()
            && matches!(carrier_at(context, atom), Ok(Some(Integral::Integer)))
        {
            *self = Valued::Literal(Lowered::num_lit(Numeral::Integer(integer.clone())));
        }
    }
}

/// How a search ended, before it is spelled for the report.
pub enum SearchOutcome {
    /// Values that satisfy the facts and falsify the goal, or none where the search that would name them ran out of its cap.
    Counterexample(Option<Vec<(Monomial, Rational)>>),
    /// A stage ran out of its rows, and none after it is asked.
    Exhausted,
    Unwritten,
    Rejected(Said),
}

/// Whether `stated` is an equation of a term with itself where it is read, as one is that a match has solved: what its author wrote as `(k, m)` and `(n, 3)` once the arm has the two for one, and what a match written as a function of its value is told of an index. It tells a reader as little as a bound of a term by itself does ([`says_nothing`]), and nothing of it was left unread.
///
/// Asked as conversion has it, `code(n)` being one with the value the call constructs, on an allowance of the report's own. One it runs out on is told.
fn is_taken(context: &mut Context, stated: &Term) -> bool {
    let Subterm::InductType(InductType { name, indices, .. }) = &**stated else {
        return false;
    };
    let [left, right] = indices.as_slice() else {
        return false;
    };

    *name == Global::Authored(context.syntax().equality.family.authored())
        && context.aside(LINT_ALLOWANCE, |context| {
            one_once_joined(context, left, right, false) == Ok(true)
        })
}

impl Refusal {
    pub fn considered(&self) -> &[(Origin, Reported)] {
        &self.considered
    }

    pub fn unread(&self) -> &[(Origin, Reported)] {
        &self.unread
    }

    /// The terms the search found values for.
    pub(super) fn found(&self) -> Vec<Term> {
        self.asks
            .iter()
            .flat_map(|asks| &asks.valued)
            .map(|(atom, _)| atom.held().clone())
            .collect()
    }

    /// The hypotheses among them, each by the variable it is: one something of which was not read. `None` where the search read no fact at all, so that which it cannot read was not found out.
    pub fn unread_hypotheses(&self) -> Option<HashSet<Free>> {
        self.scope_read.then(|| {
            self.unread
                .iter()
                .filter_map(|(from, _)| hypothesis(from))
                .collect()
        })
    }

    /// This refusal, of a bound asked over hypotheses, as it reads where the bound stands, each term as `outside` answers it, and with none of `told` among what it did not read, nor any of `fields`, which its search reads off their values as well: each was told whole by its conditions, which are hypotheses of their own. Those `conditions` are kept beside it, as they read there too, where any was told: a search told only what the scope's values say of their indices has none.
    pub(super) fn told_of(
        mut self,
        told: &HashSet<Free>,
        fields: &[&Origin],
        mut conditions: ToldConditions,
        outside: impl Fn(&Term) -> Term,
    ) -> Self {
        self.unread.retain(|(from, _)| {
            hypothesis(from).is_none_or(|name| !told.contains(&name)) && !fields.contains(&from)
        });
        for term in self.terms_mut() {
            term.rewrite(&outside);
        }
        for (_, stated) in &mut conditions.stated {
            *stated = outside(stated);
        }
        self.told = (!conditions.stated.is_empty()).then(|| Rc::new(conditions));

        self
    }

    /// The conditions its search was told of the facts in scope, which its report has at hand while it is made (`Context::with_told`).
    pub(crate) fn told(&self) -> Option<Rc<ToldConditions>> {
        self.told.clone()
    }

    /// Let go of those conditions, and of the frames they were told on, once the report is made.
    pub(crate) fn let_go_of_told(&mut self) {
        self.told = None;
    }

    /// Say what `second` ended in where this search ended in values, `second` being the refusal of the same bound asked with what this search read nothing of: a fact told a condition at a time, or what the scope's values say of their indices. Where it left nothing unread, nothing was.
    ///
    /// **A value is told by the search that read the most, or none is.** This one's own are values the conditions told may rule out, so they are let go whatever the second came to: the values it found, that a call was too long for it or a cap too small, or that it names none ([`Refusal::name_no_value`]).
    ///
    /// What `second` was told is kept whatever either ended in: the report of this one asks after the proofs of every term it shows.
    pub(super) fn read_again(&mut self, second: Self) {
        self.told = second.told;
        if !matches!(
            self.conclusion,
            Conclusion::Counterexample(_) | Conclusion::Undecided
        ) {
            return;
        }
        if second.unread.is_empty() {
            self.unread.clear();
        }
        self.conclusion = match second.conclusion {
            conclusion @ (Conclusion::Counterexample(_)
            | Conclusion::Undecided
            | Conclusion::Exhausted
            | Conclusion::Unfinished) => conclusion,
            _ => Conclusion::Unvalued,
        };
        self.capped = second.capped;
        self.uncomputed = second.uncomputed;
        self.calls = second.calls;
        if let Some(asks) = &mut self.asks {
            (asks.spelled, asks.valued, asks.joining) = second
                .asks
                .map(|again| (again.spelled, again.valued, again.joining))
                .unwrap_or_default();
        }
    }

    /// Name no value where one of them is of a term the arms around the bound compute further, asked where the bound stands. The search that found them stood in no arm, so it read `List/length(rows(i))` as an unknown where an arm says that `rows(i)` holds a value and more, and its values are none a program takes.
    pub(super) fn leave_what_an_arm_computes(
        &mut self,
        context: &mut Context,
    ) -> Result<(), Error> {
        let Conclusion::Counterexample(values) = &self.conclusion else {
            return Ok(());
        };
        for (atom, _) in values {
            let alike = context.within_first_allowance(atom.held(), |context| {
                let here = reduce_with(context, atom.held())?;
                let apart =
                    context.standing_on_nothing(|context| reduce_with(context, atom.held()))?;

                Ok(here.hash_up_to_universes() == apart.hash_up_to_universes())
            })?;
            if alike != Some(true) {
                self.name_no_value();

                return Ok(());
            }
        }

        Ok(())
    }

    /// Name none of the values found, which something the search did not read may rule out.
    pub(super) fn name_no_value(&mut self) {
        if matches!(self.conclusion, Conclusion::Counterexample(_)) {
            self.conclusion = Conclusion::Unvalued;
        }
        if let Some(asks) = &mut self.asks {
            asks.valued.clear();
        }
    }

    /// Be `first`, the refusal of the first case not shown of the claim this one is of, and say which it is by `unshown`: what was read and found is what was read and found there, and what the claim asks for, for whom and at what depth stays.
    pub(super) fn be_in(&mut self, first: Self, unshown: Unshown) {
        // Of a half refused as it stands, in no case, the search of the whole said as much, asked on more.
        if unshown.apart.is_empty()
            && unshown.sides.is_none()
            && first.member.is_none()
            && first.halves == self.halves
        {
            return;
        }
        let whole = mem::replace(self, first);
        self.whole = whole.in_values();
        // The search of the whole stopped at the first half or member it did not prove, which its cases may have proved.
        if !unshown.of_a_part {
            self.goal = whole.goal;
        }
        self.flow = whole.flow;
        // What a case was told stands in that case alone, and the report is made where the claim stands.
        if whole.told.is_some() {
            self.told = whole.told;
        }
        if self.halves.is_empty() {
            self.halves = whole.halves;
        }
        self.absurd = whole.absurd;
        // Laws the member's own type is short of are told of it, and those of the whole rest on them.
        if let (Some(member), Conclusion::Lawless(wanted)) = (&mut self.member, whole.conclusion)
            && !matches!(self.conclusion, Conclusion::Lawless(_))
        {
            member.laws = Some(wanted);
        }
        self.leave_noted(*whole.noted);
        self.unshown = Some(Box::new(unshown));
    }

    /// What the search of a conjunction this is the refusal of came to for its `half`, where that is the one it was refused for.
    pub(super) fn of_half(&self, half: Half) -> Option<Self> {
        if self.halves.last() != Some(&half) {
            return None;
        }
        let mut refusal = self.clone();
        refusal.halves.pop();
        if refusal.halves.is_empty() {
            refusal.conjunct = None;
        }

        Some(refusal)
    }

    /// Tell none of the facts `is_told` answers, which the report tells another way.
    pub(super) fn leave_out(&mut self, is_told: impl Fn(&Origin, &Term) -> bool) {
        for facts in [&mut self.considered, &mut self.unread] {
            facts.retain(|(from, statement)| !is_told(from, statement.held()));
        }
    }

    /// Say that a match was left unwritten for want of cases.
    pub(super) fn leave_short(&mut self) {
        self.short = true;
    }

    /// This refusal, kept to be told in the place of a case's ([`Refusal::whole`]): none where it did not end in values.
    fn in_values(&self) -> Option<Box<Self>> {
        matches!(self.conclusion, Conclusion::Counterexample(_)).then(|| Box::new(self.clone()))
    }

    /// Name no half of the claim, where its cases ran out in none: they may have proved the one this search stopped at, and what it read and found is of that half alone.
    pub(super) fn name_no_half(&mut self) {
        if self.halves.is_empty() {
            return;
        }
        let whole = self.in_values();
        *self = Self {
            flow: self.flow,
            noted: mem::take(&mut self.noted),
            whole,
            ..Self::default()
        };
    }

    /// Say what proving the claim by cases ran out of.
    pub(super) fn leave_cases_ran_out(&mut self, ran_out: RanOutOf) {
        self.cases_ran_out = Some(ran_out);
    }

    /// Say which unknowns of the bound no law was found to say anything of.
    pub(super) fn leave_unsaid(&mut self, unsaid: Vec<Term>) {
        self.unsaid = unsaid.into_iter().map(Reported::from).collect();
    }

    /// The unknowns of the bound that are a call over a call no law says anything of, where one might have proved it: none where the values found are ones a program takes, under which no law would, nor where the search ended for want of something else.
    pub fn unsaid(&self) -> &[Reported] {
        match self.conclusion {
            Conclusion::Counterexample(_) | Conclusion::Undecided | Conclusion::Unvalued
                if !self.taken =>
            {
                &self.unsaid
            }
            _ => &[],
        }
    }

    /// The case it is of, where the values found do not say which.
    pub fn case(&self) -> Option<&Case> {
        self.case.as_deref()
    }

    /// What proving the claim by cases ran out of, where it did.
    pub fn cases_ran_out(&self) -> Option<RanOutOf> {
        self.cases_ran_out
    }

    /// The guards that were not computed, where the bound may turn on one.
    pub fn uncomputed(&self) -> Option<&Uncomputed> {
        self.uncomputed.as_deref()
    }

    /// The recursions' calls nothing was read of, where the bound may turn on one, each with the refusal asking of it ended in where asking on more may answer.
    pub fn calls(&self) -> &[(Reported, Option<ReduceError>)] {
        &self.calls
    }

    /// Whether something in scope was left for what reading it takes, so that a search on more may prove what this one did not.
    pub fn may_be_read_on_more(&self) -> bool {
        self.uncomputed.is_some() || self.calls.iter().any(|(_, refusal)| refusal.is_some())
    }

    /// [`Refusal::uncomputed`], left to whoever takes it to tell.
    pub fn take_uncomputed(&mut self) -> Option<Uncomputed> {
        self.uncomputed.take().map(|uncomputed| *uncomputed)
    }

    /// Whether its own search was denied a lemma the unit declares and refused. The bound may be one that lemma proves, so what would report it restates the lemma's refusal and says nothing ([`Error::Poisoned`]).
    pub fn denied(&self) -> bool {
        self.noted.denied
    }

    /// What the check said of the first proof it refused of those the search wrote on its way, one that carries a fact or the bound from one form to another, or a search made inside this one: the procedure's mistake. The search went on without it, so what it concluded stands beside this and not in its place.
    pub fn unchecked(&self) -> Option<&Said> {
        self.noted.unchecked.as_ref()
    }

    /// Keep the call that no name opens, and the expression it is opened at.
    pub(super) fn leave_unopened(&mut self, call: [Term; 2]) {
        self.unopened = Some(Box::new(call.map(Reported::from)));
    }

    /// The call that no name opens, and the expression it is opened at, where there is one: what a proof written through it is refused for.
    pub fn unopened(&self) -> Option<&[Reported; 2]> {
        self.unopened.as_deref()
    }

    /// What the search this one was made inside of is told of it: what this one met, and a proof of its own that did not check.
    pub(super) fn noted_outside(&self) -> Noted {
        let mut noted = (*self.noted).clone();
        if let Conclusion::Rejected(checked) = &self.conclusion {
            noted.add(Noted {
                unchecked: Some(checked.clone()),
                ..Noted::default()
            });
        }

        noted
    }

    /// Say what its search met, after what it says of itself.
    pub fn leave_noted(&mut self, noted: Noted) {
        self.noted.add(noted);
    }

    /// Whether a proof written from the facts was refused by its check. Where no value reaches the place the bound stands at, those facts may contradict each other, and the proof then fails for that and by no fault of the procedure's.
    pub fn wrote_a_proof_refused(&self) -> bool {
        self.noted.unchecked.is_some()
            || matches!(
                self.conclusion,
                Conclusion::Rejected(_) | Conclusion::Recursive(_)
            )
    }

    /// Leave the report what says which of the values found it tells ([`Refusal::tell_joined`]), where the search ended in any.
    pub(super) fn leave_joining(&mut self, facts: &Facts, target: &Target, atoms: &Atoms) {
        if matches!(self.conclusion, Conclusion::Counterexample(_))
            && let Some(asks) = &mut self.asks
        {
            asks.joining = Some(facts.joining(target, atoms));
        }
    }

    /// Tell the values of what the bound names and of what a fact joins to it, and of no other atom ([`Relevance::joined`]): the search is over every fact in scope, and gives each number they name a value. Asked once, ahead of whatever the report first reads the values for.
    fn tell_joined(&mut self) {
        let Some(joining) = self.asks.as_mut().and_then(|asks| asks.joining.take()) else {
            return;
        };
        if let Conclusion::Counterexample(values) = &mut self.conclusion {
            let joined = joining.joined();
            values.retain(|(atom, _)| joined.contains(atom.held()));
        }
    }

    /// Say what its search ran out of.
    pub(super) fn leave_capped(&mut self, capped: Capped) {
        self.capped = capped;
    }

    /// Say what `searched`, the search for a contradiction among the facts, ran out of, where it was cut short: there may be one all the same, and it would prove the bound. A refusal with no conclusion of its own ends for that, and one that wants the laws of an `==` says both.
    pub(super) fn leave_cut_short(&mut self, searched: Self) {
        if !searched.is_cut_short() {
            return;
        }
        if self.conclusion == Conclusion::Unsearched {
            if searched.capped.rows.is_some() || searched.capped.division.is_some() {
                self.conclusion = Conclusion::Exhausted;
            } else if searched.may_be_read_on_more()
                || searched.conclusion == Conclusion::Unfinished
            {
                self.conclusion = Conclusion::Unfinished;
            }
        }
        if let Some(again @ Again::RanOut(_)) = searched.again {
            self.again = Some(again);
        }
        self.capped = searched.capped;
    }

    /// What its search ran out of, whether or not that is why it is refused.
    pub(crate) fn capped(&self) -> &Capped {
        &self.capped
    }

    pub fn conclusion(&self) -> &Conclusion {
        &self.conclusion
    }

    pub fn absurd(&self) -> bool {
        self.absurd
    }

    pub fn confirmed(&self) -> bool {
        self.confirmed
    }

    /// Whether a program is sure to take the values found, whatever was left unread.
    pub fn taken(&self) -> bool {
        self.taken
    }

    /// Whether every fact in scope was read, so that none is left that may rule out the values a program takes.
    pub fn read_every_fact(&self) -> bool {
        self.scope_read
            && self.unread.is_empty()
            && self.uncomputed.is_none()
            && self.calls.is_empty()
            && self.asks.as_ref().is_none_or(|asks| asks.passed.is_empty())
    }

    pub fn conjunct(&self) -> Option<&Reported> {
        self.conjunct.as_deref()
    }

    /// The member the two values it equates are not shown to be one in.
    pub fn member(&self) -> Option<&UnshownMember> {
        self.member.as_deref()
    }

    /// The half refused of each conjunction the bound is, the outermost first.
    pub fn halves(&self) -> impl Iterator<Item = Half> + '_ {
        self.halves.iter().rev().copied()
    }

    pub fn goal(&self) -> Option<&Reported> {
        self.goal.as_deref()
    }

    pub fn again(&self) -> Option<Again> {
        self.again
    }

    /// Keep what asking again came to.
    pub fn asked_again(&mut self, again: Again) {
        self.again = Some(again);
    }

    pub fn stopped(&self) -> Option<&Stopped> {
        self.stopped.as_deref()
    }

    pub fn flow(&self) -> Option<u64> {
        self.flow
    }

    /// This refusal as the conclusion of the judgment `flow` leads out of: the outermost bound's, a conjunct's refusal handed up through its conjunction's.
    pub(crate) fn concluding(&mut self, flow: u64) {
        self.flow = Some(flow);
    }

    /// This refusal, of a bound that asks for the decision `goal`.
    pub(super) fn of_goal(mut self, goal: Option<Term>) -> Self {
        self.goal = goal.map(|goal| Box::new(goal.into()));
        self
    }

    /// Whether the refusal says anything at all: a bound the procedure read nothing in reports exactly as it would with no procedure. A conjunction's refusal names the conjunct it is about, so it says that much, and one that asking again ran out of an allowance says that.
    pub fn is_silent(&self) -> bool {
        self.considered.is_empty()
            && self.unread.is_empty()
            && self.conclusion == Conclusion::Unsearched
            && self.conjunct.is_none()
            && self.member.is_none()
            && !matches!(self.again, Some(Again::RanOut(_)))
            && self.stopped.is_none()
            && self.noted.unchecked.is_none()
            && self.unshown.is_none()
            && self.case.is_none()
            && !self.short
            && self.cases_ran_out.is_none()
    }

    /// Whether the search was cut short, so that what it did not prove may hold all the same: a stage out of its rows, a division past those one search reads, cases past those one claim opens, a guard or a call left for what reading it takes, facts it did not read, or an asking again that ran out.
    pub fn is_cut_short(&self) -> bool {
        self.capped.rows.is_some()
            || self.capped.division.is_some()
            || self.short
            || self.cases_ran_out.is_some()
            || self.may_be_read_on_more()
            || matches!(self.again, Some(Again::RanOut(_)))
            || matches!(
                self.conclusion,
                Conclusion::Unfinished | Conclusion::Exhausted
            )
    }

    /// This refusal, of a search whose budget ran out before every fact was read: the values found without them are told of nothing.
    pub(super) fn unfinished(mut self) -> Self {
        self.conclusion = Conclusion::Unfinished;
        if let Some(asks) = &mut self.asks {
            asks.valued.clear();
        }
        self
    }

    /// Say that the guards of `uncomputed` were not read: a search that ended in values, or read nothing in the bound, then ended for want of them.
    pub(super) fn leave_uncomputed(&mut self, uncomputed: Uncomputed) {
        self.end_for_want();
        self.uncomputed = Some(Box::new(uncomputed));
    }

    /// Say that nothing was read of `calls`, as [`Refusal::leave_uncomputed`] says it of guards.
    pub(super) fn leave_calls(&mut self, calls: Vec<(Term, Option<ReduceError>)>) {
        if calls.is_empty() {
            return;
        }
        self.end_for_want();
        self.calls.extend(
            calls
                .into_iter()
                .map(|(call, refusal)| (call.into(), refusal)),
        );
    }

    /// Say that the search ended for want of something it did not read, where it ended in values or read nothing in the bound.
    fn end_for_want(&mut self) {
        if matches!(
            self.conclusion,
            Conclusion::Unsearched | Conclusion::Counterexample(_) | Conclusion::Undecided
        ) {
            *self = mem::take(self).unfinished();
        }
    }

    /// A refusal of a proof that was written and did not check, `checked` being what its check said, with nothing else to say.
    pub(super) fn rejected(checked: Said) -> Self {
        Refusal {
            conclusion: Conclusion::Rejected(checked),
            ..Refusal::default()
        }
    }

    /// [`Refusal::rejected`], of a proof written from the facts where the context stands, which may be refused for what no proof there can do yet ([`Conclusion::Recursive`]).
    pub(super) fn of_unchecked(context: &Context, bound: &Term, checked: Said) -> Self {
        Refusal {
            conclusion: Conclusion::of_unchecked(context, bound, &[], checked),
            ..Refusal::default()
        }
    }

    /// A refusal of an equation whose decision proves nothing, no witness resolving at `wanted`, the laws of its `==`.
    pub(super) fn lawless(wanted: Term) -> Self {
        Refusal {
            conclusion: Conclusion::Lawless(wanted.into()),
            ..Refusal::default()
        }
    }

    /// This refusal, of the conjunct `conjunct`, as the refusal of a conjunction holding it: a conjunct it already names, nested deeper, is kept.
    pub(super) fn of_conjunct(mut self, half: Half, conjunct: &Term) -> Self {
        self.halves.push(half);
        self.conjunct
            .get_or_insert_with(|| Box::new(conjunct.clone().into()));
        self
    }

    /// This refusal, of what is `wanted` of a member, as the refusal of an equation of two values that are one where their members are: the member is the last of `path`, each it stands in ahead of it.
    pub(super) fn of_member(mut self, path: Vec<MemberName>, wanted: MemberWanted<Term>) -> Self {
        self.member = Some(Box::new(UnshownMember {
            path,
            wanted: match wanted {
                MemberWanted::Equation(equation) => MemberWanted::Equation(equation.into()),
                MemberWanted::NoEquation(named) => MemberWanted::NoEquation(named),
            },
            laws: None,
        }));
        self
    }

    /// Every term the refusal spells, for the reader's spelling to cover.
    pub fn terms(&self) -> impl Iterator<Item = &Reported> {
        let values = match &self.conclusion {
            Conclusion::Counterexample(assignment) => assignment.as_slice(),
            _ => &[],
        };
        let wanted = match &self.conclusion {
            Conclusion::Lawless(wanted) | Conclusion::Recursive(wanted) => slice::from_ref(wanted),
            Conclusion::Equal(equal) => &equal.calls,
            _ => &[],
        };
        let law: &[Reported] = match &self.conclusion {
            Conclusion::Equal(equal) => &equal.law,
            _ => &[],
        };
        self.considered
            .iter()
            .chain(&self.unread)
            .flat_map(|(from, statement)| from.terms().chain([statement]))
            .chain(
                values
                    .iter()
                    .flat_map(|(atom, value)| iter::once(atom).chain(value.term())),
            )
            .chain(wanted)
            .chain(law)
            .chain(self.conjunct.as_deref())
            .chain(self.member.iter().flat_map(|member| member.terms()))
            .chain(self.goal.as_deref())
            .chain(self.capped.division.iter().flat_map(|left| left.terms()))
            .chain(
                self.uncomputed
                    .iter()
                    .flat_map(|uncomputed| &uncomputed.guards),
            )
            .chain(self.calls.iter().map(|(call, _)| call))
            .chain(self.case.iter().flat_map(|case| case.terms()))
            .chain(self.unsaid())
            .chain(self.unopened.iter().flat_map(|call| call.iter()))
            .chain(self.whole.iter().flat_map(|whole| {
                let terms: Box<dyn Iterator<Item = &Reported>> = Box::new(whole.terms());

                terms
            }))
    }

    /// [`Refusal::terms`], each to be written over, and those the report has yet to ask of (`Asks`).
    pub fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let Self {
            considered,
            unread,
            uncomputed,
            calls,
            conclusion,
            conjunct,
            member,
            goal,
            asks,
            capped,
            case,
            unsaid,
            unopened,
            whole,
            ..
        } = self;
        let (values, wanted, law): (&mut [(Reported, Valued)], &mut [Reported], &mut [Reported]) =
            match conclusion {
                Conclusion::Counterexample(assignment) => {
                    (assignment.as_mut_slice(), &mut [], &mut [])
                }
                Conclusion::Lawless(wanted) | Conclusion::Recursive(wanted) => {
                    (&mut [], slice::from_mut(wanted), &mut [])
                }
                Conclusion::Equal(equal) => (&mut [], &mut equal.calls, &mut equal.law),
                _ => (&mut [], &mut [], &mut []),
            };
        considered
            .iter_mut()
            .chain(unread)
            .flat_map(|(from, statement)| from.terms_mut().chain([statement]))
            .chain(
                values
                    .iter_mut()
                    .flat_map(|(atom, value)| iter::once(atom).chain(value.term_mut())),
            )
            .chain(wanted)
            .chain(law)
            .chain(conjunct.as_deref_mut())
            .chain(member.iter_mut().flat_map(|member| member.terms_mut()))
            .chain(goal.as_deref_mut())
            .chain(capped.division.iter_mut().flat_map(|left| left.terms_mut()))
            .chain(
                uncomputed
                    .iter_mut()
                    .flat_map(|uncomputed| &mut uncomputed.guards),
            )
            .chain(calls.iter_mut().map(|(call, _)| call))
            .chain(case.iter_mut().flat_map(|case| case.terms_mut()))
            .chain(unsaid)
            .chain(unopened.iter_mut().flat_map(|call| call.iter_mut()))
            .chain(whole.iter_mut().flat_map(|whole| {
                let terms: Box<dyn Iterator<Item = &mut Reported>> = Box::new(whole.terms_mut());

                terms
            }))
            .chain(asks.iter_mut().flat_map(|asks| {
                let Asks {
                    frames: _,
                    passed,
                    aside,
                    spelled,
                    valued,
                    joining,
                } = &mut **asks;

                passed
                    .iter_mut()
                    .flat_map(|(from, statement)| from.terms_mut().chain([statement]))
                    .chain(aside.iter_mut())
                    .chain(spelled.iter_mut().flatten())
                    .chain(valued.iter_mut().map(|(atom, _)| atom))
                    .chain(joining.iter_mut().flat_map(Relevance::terms_mut))
            }))
    }

    /// [`Refusal::look`] in what `bound` asks for: the decision it is, or the conjunct or the member of it not proved, where it is one of these.
    pub(crate) fn look_in(&mut self, context: &mut Context, bound: &Term) {
        let asked = self
            .goal()
            .or(self.conjunct())
            .or(self.member().and_then(UnshownMember::equation))
            .map_or(bound, Reported::held)
            .clone();

        self.look(context, &[bound], |look| look.of_bound(&asked));
    }

    /// Look for what the judgment stopped at, as `look` asks it, for a report that writes `written`: on the frames the bound was searched on, where a `let`'s name stands for its value, and on a budget of its own, before [`Refusal::show`] asks its questions on them and lets them go.
    ///
    /// Told of the refusal and not of what holds it, so that it stands where the values the search found do, ahead of the ways out.
    pub(crate) fn look(
        &mut self,
        context: &mut Context,
        written: &[&Term],
        look: impl FnOnce(&mut Look) -> Option<Stop>,
    ) {
        self.tell_joined();
        let frames = self.asks.as_ref().map(|asks| asks.frames.clone());
        context.aside_whole(|context| {
            let ask = |context: &mut Context| {
                self.stopped =
                    look(&mut Look::new(context)).map(|stop| Box::new(stop.told(context, written)));
                // The values go only where the account of what they are values of is told in their place: a case left out is looked at in its indices, and its values may be of a guard's.
                if self.stopped.is_some()
                    && let Conclusion::Counterexample(values) = &self.conclusion
                    && !values.is_empty()
                    && values
                        .iter()
                        .all(|(atom, _)| Look::new(context).of(atom.held()).is_some())
                {
                    self.conclusion = Conclusion::Unvalued;
                }
            };
            match &frames {
                Some(frames) => context.standing_on(frames, ask),
                None => ask(context),
            }
        });
    }

    /// Ask what the report asks past what the search left, and show every term the refusal spells as a report shows a term ([`goal_shown`]), the context standing where the report's reader does. A refusal is made while its bound is tried, in an attempt that may be dropped, so both wait for the report that holds it.
    ///
    /// The questions are asked on the frames the bound was searched on, and on a budget of their own: a value long to compute takes nothing from what the rest of the report is shown on.
    pub(crate) fn show(&mut self, context: &mut Context) {
        let whole = self.whole.take();
        self.tell_joined();
        if let Some(asks) = self.asks.take() {
            let Asks {
                frames,
                passed,
                aside,
                spelled,
                valued,
                joining: _,
            } = *asks;
            let spelled = spelled
                .iter()
                .map(|[reduct, stated]| (reduct.held().clone(), stated.held().clone()))
                .collect::<Vec<_>>();
            // What was answered before a question ran out stands, and that one did is said by the report this is part of ([`Error::ran_out`]).
            let _spent = context.aside_whole(|context| {
                context.standing_on(&frames, |context| {
                    let asked = self.ask(context, passed, aside, &spelled, &valued);

                    asked.and(self.tell_through_names(context, &valued))
                })
            });
        }
        // Values no program is known to take are told of nothing where what the search did not derive or read may rule them out. Asked before the case is named, which takes the values away.
        if self.capped.may_rule_out()
            && !self.taken
            && matches!(
                self.conclusion,
                Conclusion::Counterexample(_) | Conclusion::Undecided
            )
        {
            self.conclusion = Conclusion::Exhausted;
        }
        if let Some(unshown) = self.unshown.take() {
            let frames = unshown.frames.clone();
            context.aside_whole(|context| {
                context.standing_on(&frames, |context| self.tell_case(context, *unshown));
            });
        }
        // Where a match was left unwritten the claim was not asked to its end, so nothing was found out but for values a program takes, and a case the claim is `false` in.
        if self.short && !self.confirmed && !self.case.as_ref().is_some_and(|case| case.fails) {
            self.case = None;
            self.conclusion = Conclusion::OutOfCases(CASES);
        }
        if let Conclusion::Counterexample(values) = &mut self.conclusion {
            for (atom, value) in values {
                value.show(context, atom.held());
            }
        }
        for term in self.terms_mut() {
            term.rewrite(|held| goal_shown(context, held));
        }
        self.considered = listed(mem::take(&mut self.considered));
        // Values that settle the claim say more than a case that none settle: that it is false.
        if !self.confirmed
            && let Some(mut whole) = whole
        {
            whole.show(context);
            if whole.confirmed {
                *self = *whole;
            }
        }
    }

    /// Say which case the refusal is of, the context standing there.
    ///
    /// **Values a program takes say it alone**: `xs = [5, ..]` is the case and a value of it, so nothing is told beside them but what each variable taken apart is that none of them is of.
    ///
    /// **Otherwise the case is named**, each value taken apart beside what it is there, and what the claim asks for there, each part by the name the match its author wrote gives it. A part the program's own pattern left blank has none, so the value the pattern is of is told ([`holding_blanks`]).
    fn tell_case(&mut self, context: &mut Context, unshown: Unshown) {
        let Unshown {
            apart,
            standing,
            sides,
            beyond,
            claim,
            ..
        } = unshown;
        // Of a half refused as it stands there is no case to tell.
        if apart.is_empty() && sides.is_none() {
            return;
        }
        let mut stands = Vec::new();
        for matched in &apart {
            let is = reduce_with(context, &matched.head).unwrap_or_else(|_| matched.head.clone());
            stands.push((matched, is));
        }
        let wholes = holding_blanks(context, &stands, &standing);
        if self.confirmed
            && let Conclusion::Counterexample(values) = &mut self.conclusion
            && !values.is_empty()
        {
            let untold = stands
                .iter()
                .filter(|(matched, _)| {
                    matches!(&*matched.head, Subterm::Var(_))
                        && !values.iter().any(|(atom, _)| *atom.held() == matched.head)
                })
                .map(|(matched, is)| (&matched.head, Stands::of(context, matched, is)))
                .filter(|(value, stands)| !is_told_by_the_whole(value, stands))
                .collect::<Vec<_>>();
            // A catch-all's variable is no value to tell where none was found for it, and the case is named then.
            if untold
                .iter()
                .all(|(_, stands)| matches!(stands, Stands::Is(_)))
            {
                for (value, stands) in untold {
                    if let Stands::Is(is) = stands {
                        values.push((value.clone().into(), Valued::Term(is)));
                    }
                }
                for (name, is) in &wholes {
                    if values.iter().all(|(atom, _)| atom.held() != name) {
                        values.push((name.clone().into(), Valued::Term(is.clone().into())));
                    }
                }
                if self
                    .conjunct
                    .as_ref()
                    .is_some_and(|conjunct| parts(conjunct.held()).next().is_some())
                {
                    self.conjunct = None;
                }
                self.name_parts(context, &stands, &wholes, &standing);

                return;
            }
        }

        self.taken = false;
        self.confirmed = false;
        if matches!(self.conclusion, Conclusion::Counterexample(_)) {
            self.conclusion = Conclusion::Unvalued;
        }
        let mut case = Case {
            follows: sides.and_then(|sides| follows(context, sides, &standing)),
            beyond: beyond.map(Reported::from),
            ..Case::default()
        };
        if let Some(asked) = asked_there(context, claim) {
            case.fails = asked.as_bool() == Some(false);
            case.asks = Some(asked.into());
        }
        let apart = stands
            .iter()
            .map(|(matched, is)| (&matched.head, Stands::of(context, matched, is)))
            .filter(|(value, stands)| !is_told_by_the_whole(value, stands))
            .map(|(value, stands)| (value.clone().into(), stands));
        case.apart = wholes
            .iter()
            .map(|(name, is)| (name.clone().into(), Stands::Is(is.clone().into())))
            .chain(apart)
            .collect();
        self.case = Some(Box::new(case));
        self.name_parts(context, &stands, &wholes, &standing);
    }

    /// Call each part that a match of `stands` opened, or that a value of `wholes` holds, as its author would write it there, in everything the report tells ([`named_as_written`]).
    fn name_parts(
        &mut self,
        context: &mut Context,
        stands: &[(&Match, Term)],
        wholes: &[(Term, Term)],
        standing: &HashSet<Free>,
    ) {
        // Told by itself, or by more than the value it is a part of.
        let mut met = HashSet::new();
        let mut read = HashSet::new();
        for term in self.terms() {
            read.extend(nameless(term.held()));
            read.extend(parts(term.held()).filter(|part| !met.insert(*part)));
        }
        let names = named_as_written(context, stands, wholes, standing, &read);
        for term in self.terms_mut() {
            term.rewrite(|held| held.substitute(&names));
        }
    }

    /// Ask which of the statements `passed` over are propositions, what else the atoms of the values the search found are written as ([`names_beneath`]), whether a law of the ring holds two of those atoms equal ([`equal_by_a_law`]), and, where none is known to, whether a program takes the values ([`confirmed`]): the last two, which may take longest to compute, after the others, so that they cost the report no answer but their own. A failure is a spent budget's, and what was answered before it stands: the values are then told as the search found them.
    fn ask(
        &mut self,
        context: &mut Context,
        passed: Vec<(Origin, Reported)>,
        aside: Vec<Reported>,
        spelled: &[(Term, Term)],
        valued: &[(Reported, Rational)],
    ) -> Result<(), Error> {
        // What was passed over is the type of a value, or a proposition that names nothing the claim does: either may speak of the values found.
        let mut typed = aside
            .into_iter()
            .map(|statement| statement.held().clone())
            .collect::<Vec<_>>();
        // Held and not returned on, since the values are written whatever it left unanswered.
        let told = passed.into_iter().try_for_each(|(from, statement)| {
            // It holds at every value, so it speaks of none.
            if is_taken(context, statement.held()) {
                return Ok(());
            }
            if is_prop(context, statement.held())
                .probed()?
                .unwrap_or(false)
            {
                self.unread.push((from, statement));
            } else {
                typed.push(statement.held().clone());
            }

            Ok::<_, Error>(())
        });
        // One the budget ended ahead of asking may be a proposition too.
        let read = told.is_ok() && self.read_every_fact();
        if valued.is_empty()
            && !matches!(self.conclusion, Conclusion::Counterexample(_))
            && self.capped.division.is_none()
        {
            return told;
        }

        let named = names_beneath(context, spelled);
        // In one pass through every spelling the report has, so an outer reduct is replaced before one inside it whichever reading found either: the operands as stated, then the names beneath them.
        let spellings = spelled
            .iter()
            .chain(named.iter().flatten())
            .cloned()
            .collect::<Vec<_>>();
        let respelling = Respelling::of(&spellings);
        if let Some(left) = &mut self.capped.division {
            for term in left.terms_mut() {
                term.rewrite(|held| respelling.write(held));
            }
        }
        let equal = equal_by_a_law(context, valued);
        // No program takes values two atoms of which a law holds equal, so nothing else is asked of them.
        if let Ok(Some(calls)) = equal {
            let syntax = context.syntax();
            self.conclusion = Conclusion::Equal(Box::new(EqualCalls {
                calls: calls.map(|call| respelling.write(&call).into()),
                law: [syntax.entailment.prove, syntax.equality.cong].map(Reported::declaration),
            }));

            return told.and(named.map(drop));
        }
        let Conclusion::Counterexample(values) = &mut self.conclusion else {
            // No value is named, so what the atoms are written as is told of none.
            return told.and(equal.map(drop));
        };
        // Where the budget ended ahead of the law, two of the values may be apart that no program parts: nothing confirms them.
        // Asked of all that was found, the values left untold among it: a fact that has nothing to do with the bound may hold at none, and then no program stands where the bound does.
        let found = valued
            .iter()
            .map(|(atom, value)| (atom.clone(), Valued::Number(value.clone())))
            .collect::<Vec<_>>();
        let apart = self
            .unshown
            .as_deref()
            .map_or(&[][..], |unshown| &unshown.apart);
        let taken = match equal {
            Ok(_) => confirmed(context, &found, apart),
            Err(error) => Err(error),
        };
        self.taken = matches!(taken, Ok(true));
        let doubted = match self.taken {
            true => may_be_ruled_out(context, &found, &typed, apart),
            false => Ok(false),
        };
        self.confirmed = self.taken && read && matches!(doubted, Ok(false));
        // Where a program takes the values told, what it is not known to take is among the rest, which is told with them.
        let others = match &taken {
            Ok(false) if values.len() < found.len() => confirmed(context, values, apart),
            _ => Ok(false),
        };
        if matches!(others, Ok(true)) {
            *values = found;
        }
        if self.taken {
            leave_out_what_follows(values);
        }
        for (atom, value) in values {
            if let Valued::Number(number) = &*value {
                let told = given(context, atom.held(), number);
                (*atom, *value) = told;
            }
            atom.rewrite(|atom| respelling.write(atom));
        }

        told.and(named.map(drop))
            .and(taken.map(drop))
            .and(doubted.map(drop))
            .and(others.map(drop))
    }

    /// Tell each part of a value nobody named, which a match opened or a `_` left blank, through the named value it is part of ([`named_values`]): a statement over what an arm says `n` is as one over `n`, and a number found for the part, or a key it was tested at, as what the named value is with the part at it. A field of such a part is a part of its own there ([`opened_by_fields`]). Every other part of that value is told with it, at the number found for it among all that were, `valued`, though no fact joins it to the bound. A number found for the length of a run nobody named is told as the length of the named run it ends ([`length_of_the_whole`]). A fact nobody named is told by what it states.
    ///
    /// A part no name reaches a value of keeps the spelling a report gives it, as does one no literal was found for inside a value told: a counterexample that left it out would say that the others suffice.
    fn tell_through_names(
        &mut self,
        context: &mut Context,
        valued: &[(Reported, Rational)],
    ) -> Result<(), Error> {
        let named = named_values(context, &[]);
        let respelling = Respelling::of(&named);
        // Ahead of the statements, since a part a pattern names is that name to them, and a key a split took apart is told of the value it was written for.
        for (from, _) in self.considered.iter_mut().chain(&mut self.unread) {
            let Origin::Key {
                subject,
                key,
                tested,
                ..
            } = from
            else {
                continue;
            };
            let Some(part) = nameless(subject.held()) else {
                continue;
            };
            // A character is tested by its code, which is no value of its type, and is the literal its row wrote.
            let literal = match of_its_type(context, &part, &embed(tested))? {
                Some(literal) => Some(literal),
                None => key.at(context, &part)?,
            };
            let Some(literal) = literal else {
                continue;
            };
            let given = [(part, literal)];
            if let Some((value, name)) = holding(&named, &given, &part)
                && let Some(value) = at_its_parts(context, value, &given)?
            {
                *subject = name.clone().into();
                *key = Valued::Term(respelling.write(&value).into());
            }
        }

        for term in self.terms_mut() {
            term.rewrite(|held| respelling.write(held));
        }
        for (from, _) in self.considered.iter_mut().chain(&mut self.unread) {
            if let Origin::Hypothesis(name) | Origin::Field(name, _) = from
                && name
                    .as_ref()
                    .is_some_and(|name| !name.held().mentions().locals().all(Free::nameable))
            {
                *name = None;
            }
        }

        let Conclusion::Counterexample(values) = &mut self.conclusion else {
            return Ok(());
        };
        let mut found = valued
            .iter()
            .map(|(atom, value)| given(context, atom.held(), value))
            .collect::<Vec<_>>();
        let atoms = values.iter_mut().chain(&mut found).map(|(atom, _)| atom);
        let opened = opened_by_fields(context, &named, atoms.collect())?;
        let named = named
            .into_iter()
            .map(|(value, name)| {
                let value = opened
                    .iter()
                    .fold(value, |value, part| value.substitute(slice::from_ref(part)));

                (value, name)
            })
            .collect::<Vec<_>>();
        let mut literals = Vec::<(Free, Term)>::new();
        for (atom, value) in values.iter().chain(&found) {
            if let Some(part) = nameless(atom.held())
                && literals.iter().all(|(known, _)| *known != part)
                && let Some(literal) = value.at(context, &part)?
            {
                literals.push((part, literal));
            }
        }
        let asked = values
            .iter()
            .filter_map(|(atom, _)| nameless(atom.held()))
            .collect::<Vec<_>>();
        let mut told: Vec<Told> = Vec::new();
        for (part, _) in literals.iter().filter(|(part, _)| asked.contains(part)) {
            if told.iter().any(|told| told.parts.contains(part)) {
                continue;
            }
            if let Some((value, name)) = holding(&named, &literals, part)
                && let Some(filled) = at_its_parts(context, value, &literals)?
            {
                let filled = Valued::Term(respelling.write(&filled).into());
                let said =
                    parts(value).filter(|part| literals.iter().any(|(known, _)| known == part));
                told.push(Told {
                    through: Some((name.clone().into(), filled)),
                    parts: said.collect(),
                });
            }
        }
        for (atom, value) in mem::take(values) {
            let through = nameless(atom.held())
                .and_then(|part| told.iter_mut().find(|told| told.parts.contains(&part)));
            match through {
                Some(told) => values.extend(told.through.take()),
                None => values.push(
                    length_of_the_whole(&named, atom.held(), &value).unwrap_or((atom, value)),
                ),
            }
        }

        Ok(())
    }

    /// The refusal of a search over `facts`, read over `atoms`, that ended in `outcome` where the context stands, `passed` being the statements the reader passed over that mention a local the bound does.
    pub(super) fn of(
        context: &mut Context,
        bound: &Term,
        facts: &Facts,
        atoms: &Atoms,
        outcome: SearchOutcome,
        absurd: bool,
    ) -> Self {
        let outcome = outcome.factored();
        let valued = valued(atoms, &outcome);
        // A statement the reader passed over may be named where it mentions a local the bound does, or one the values found are of, which it may rule out: `Even(x)` beside `x < 5`, and never `x : Nat`, or an equation over a type parameter, which says nothing of `x`. Whether it is a proposition is the report's to ask.
        let asked = zonk_solved_term_metas(context, bound);
        let locals = Names::new(
            iter::once(&asked)
                .chain(valued.iter().map(|(atom, _)| atom.held()))
                .flat_map(|term| term.mentions().locals().copied().collect::<Vec<_>>()),
        );
        let (passed, aside) = facts
            .passed()
            .iter()
            .filter(|(origin, _)| origin.is_reported())
            .map(|(origin, statement)| (origin.clone(), zonk_solved_term_metas(context, statement)))
            .partition::<Vec<_>, _>(|(_, statement)| statement.mentions_any(&locals));
        let passed = passed
            .into_iter()
            .map(|(origin, statement)| (origin, statement.into()))
            .collect();
        let aside = aside
            .into_iter()
            .map(|(_, statement)| statement.into())
            .collect();
        let conclusion = match outcome {
            SearchOutcome::Counterexample(Some(assignment)) => counterexample(atoms, &assignment),
            SearchOutcome::Counterexample(None) => Conclusion::Undecided,
            SearchOutcome::Exhausted => Conclusion::Exhausted,
            SearchOutcome::Unwritten => Conclusion::Unwritten,
            SearchOutcome::Rejected(checked) => {
                Conclusion::of_unchecked(context, bound, &considered(facts), checked)
            }
        };
        let spelled = facts
            .spelled()
            .iter()
            .map(|(reduct, stated)| [reduct.clone().into(), stated.clone().into()])
            .collect();

        Refusal {
            scope_read: true,
            considered: considered(facts),
            unread: facts
                .unread()
                .into_iter()
                .filter(|(from, _)| from.is_reported())
                .map(|(from, statement)| (from, statement.into()))
                .collect(),
            conclusion,
            absurd,
            asks: Some(Box::new(Asks {
                frames: context.hold_frames(),
                passed,
                aside,
                spelled,
                valued,
                joining: None,
            })),
            ..Refusal::default()
        }
    }
}

/// Each part nobody named that a match of `stands` opened, beside what a pattern its author writes would call it: the name the match its author wrote gives that part, and where that gives none, as a catch-all gives none, `x` for one of `read`, which the report has to refer to, and `_` for any other. A name has a number after it where the scope or a part before has it.
///
/// `stands` holds each match beside what its value is where the context stands, which is that value's case over the parts, in the order the arm binds them. A part of `wholes`, values a pattern of the program's is of, was left blank by that pattern, so no match gives it a name.
fn named_as_written(
    context: &mut Context,
    stands: &[(&Match, Term)],
    wholes: &[(Term, Term)],
    standing: &HashSet<Free>,
    read: &HashSet<Free>,
) -> Vec<(Free, Term)> {
    let locals = context
        .local_binders()
        .map(|(name, _)| *name)
        .collect::<Vec<_>>();
    let mut taken = locals
        .iter()
        .filter_map(|name| name.hint().map(str::to_string))
        .collect::<HashSet<_>>();
    let mut called = |context: &mut Context, hint: &str| {
        let name = iter::once(hint.to_string())
            .chain((2..).map(|number| format!("{hint}{number}")))
            .find(|name| !taken.contains(name))
            .expect("a name is free at some number");
        let local = context.fresh(Some(&name));
        taken.insert(name);

        Term::free_var(&local)
    };
    let opened = stands
        .iter()
        .map(|(matched, is)| {
            let parts = locals
                .iter()
                .filter(|name| {
                    !standing.contains(name) && !name.nameable() && is.mentions_free(name)
                })
                .copied()
                .collect::<Vec<_>>();

            (parts, arm_hints(&matched.cases, is))
        })
        .collect::<Vec<_>>();
    let mut names = Vec::<(Free, Term)>::new();
    for (parts, hints) in &opened {
        if parts.len() != hints.len() {
            continue;
        }
        for (part, hint) in parts.iter().zip(hints) {
            if let Some(hint) = hint {
                names.push((*part, called(context, hint)));
            }
        }
    }
    let unread = Term::free_var(&context.fresh(Some("_")));
    let blank = wholes.iter().flat_map(|(_, is)| parts(is));
    for part in opened
        .iter()
        .flat_map(|(opened, _)| opened.iter().copied())
        .chain(blank)
    {
        if names.iter().any(|(named, _)| *named == part) {
            continue;
        }
        let name = match read.contains(&part) {
            true => called(context, "x"),
            false => unread.clone(),
        };
        names.push((part, name));
    }

    names
}

/// Each value the program names that holds a part its own pattern left blank and a match of `stands` took apart, beside what that value is where the context stands. `standing` tells such a part from one a match of `stands` opened, whose value is told already.
fn holding_blanks(
    context: &mut Context,
    stands: &[(&Match, Term)],
    standing: &HashSet<Free>,
) -> Vec<(Term, Term)> {
    let blanks = stands
        .iter()
        .filter_map(|(matched, _)| nameless(&matched.head))
        .filter(|part| standing.contains(part))
        .collect::<Vec<_>>();
    if blanks.is_empty() {
        return Vec::new();
    }
    let named = named_values(context, &blanks);
    let mut wholes = Vec::<(Term, Term)>::new();
    for blank in &blanks {
        if let Some((value, name)) = holding(&named, &[], blank)
            && wholes.iter().all(|(told, _)| told != name)
        {
            wholes.push((name.clone(), taken_apart(context, value, &[])));
        }
    }

    wholes
}

/// Whether `value`, one taken apart, is a part nobody named of another, whose case tells what it is ([`Stands::of`]). One that is none of a match's keys is told by itself.
fn is_told_by_the_whole(value: &Term, stands: &Stands) -> bool {
    nameless(value).is_some() && matches!(stands, Stands::Is(_))
}

/// What the arm of `cases` that `value` is of calls each part it binds, in the order it binds them: none where it binds none or is the catch-all.
fn arm_hints(cases: &Cases, value: &Term) -> Vec<Option<&'static str>> {
    match cases {
        Cases::Induct { cases, .. } => {
            let Subterm::Variant(variant) = &**value else {
                return Vec::new();
            };

            cases
                .iter()
                .find(|(tag, _)| *tag == variant.tag)
                .map_or_else(Vec::new, |(_, arm)| arm.hint_iter().collect())
        }
        Cases::FreeMonoid { carrier } => match carrier {
            Carrier::Nat { cons_case, .. } => cons_case.hint_iter().collect(),
            Carrier::List { cons_case, .. } | Carrier::Bytes { cons_case, .. } => {
                cons_case.hint_iter().collect()
            }
        },
        Cases::Bool { .. } | Cases::Switch { .. } => Vec::new(),
    }
}

/// Which of the two decisions `sides` is not shown where the context stands, and the one it is to follow from: the one the first local that is none of `standing` proves.
fn follows(
    context: &mut Context,
    sides: [Term; 2],
    standing: &HashSet<Free>,
) -> Option<[Reported; 2]> {
    let given = context
        .local_binders()
        .find(|(name, _)| !standing.contains(name))
        .map(|(_, type_)| type_.clone())?;
    let given = truth_value_of(context, &given).ok()??;
    let [left, right] = sides;
    let shown = match (given == left, given == right) {
        (true, _) => right,
        (_, true) => left,
        (false, false) => return None,
    };

    Some([shown, given].map(Reported::from))
}

/// What `claim` asks for where the context stands, its calls computed as its reader may write what they come to: the decision it holds, `false` where it is refuted there, or the proposition where it is of none. `None` where that takes more than there is to spend.
fn asked_there(context: &mut Context, claim: Term) -> Option<Term> {
    let proposition = reduce_by_name(context, claim).ok()?;
    let asked = match read_decision(context, &proposition).ok()? {
        Some(Decision::Refuted) => return Some(Term::intrinsic(Intrinsic::Bool(false))),
        Some(Decision::Open { reduced, .. }) => reduced,
        Some(Decision::Held) | None => proposition,
    };

    evaluated_for_reader(context, asked)
        .ok()
        .map(|(shown, _whole)| shown)
}

/// The variable `from` names, where it is a hypothesis.
fn hypothesis(from: &Origin) -> Option<Free> {
    match from {
        Origin::Hypothesis(Some(name)) => match &**name.held() {
            Subterm::Var(var) => var.as_free().copied(),
            _ => None,
        },
        _ => None,
    }
}

/// A named value a counterexample tells parts nobody named through.
struct Told {
    /// Its name and the value found, until they are said, which is once for all its parts.
    through: Option<(Reported, Valued)>,
    /// The parts it says.
    parts: Vec<Free>,
}

/// Each value that holds a part nobody named, beside the term its reader names it by where the context stands: the terms the arms in force refine, a variable or a scrutinee that is none, and then the names a pattern gives such a part itself. Each part a match took apart in turn is read as its own case, but one of `kept`, which its value then holds as it was left.
///
/// A name a later binder took reaches nothing ([`reached_by_name`]), and neither does what the reader cannot write, as the bytes a text is read by.
fn named_values(context: &mut Context, kept: &[Free]) -> Vec<(Term, Term)> {
    let locals = context.local_binders().cloned().collect::<Vec<_>>();
    let reached = reached_by_name(context, &locals);
    let bound = locals
        .iter()
        .filter_map(|(name, _)| {
            let body = zonk_solved_term_metas(context, context.definition_body(name)?);

            nameless(&body).map(|_| (Term::free_var(name), body))
        })
        .collect::<Vec<_>>();

    let mut named = Vec::new();
    for (name, value) in context.in_force_refinements().into_iter().chain(bound) {
        // A scrutinee is held at what the arms inside it solved, so it is written over the variables, which are read ahead of it.
        let name = match &*name {
            Subterm::Var(_) => name,
            _ => Respelling::of(&named).write(&name),
        };
        let locals = locals_outside_spines(&name);
        let value = taken_apart(context, &value, kept);
        if !locals.is_empty()
            && locals.iter().all(|local| reached.contains(local))
            && parts(&value).next().is_some()
            && reader_writes(context, &name)
        {
            named.push((value, name));
        }
    }

    named
}

/// `value` with each part nobody named that an arm in force took apart read as the case it is there, until none is but those of `kept`.
fn taken_apart(context: &Context, value: &Term, kept: &[Free]) -> Term {
    let mut value = read_for_a_reader(context, value);
    loop {
        let cases = parts(&value)
            .filter(|part| !kept.contains(part))
            .filter_map(|part| Some((part, context.refinement_of(&part)?.clone())))
            .collect::<Vec<_>>();
        if cases.is_empty() {
            return value;
        }
        value = read_outside_spines(&value, &cases);
    }
}

/// The value of `named` that `part` is told through, beside its name: of those that hold it, the first of those that hold fewest parts with no literal in `given`.
fn holding<'n>(
    named: &'n [(Term, Term)],
    given: &[(Free, Term)],
    part: &Free,
) -> Option<&'n (Term, Term)> {
    named
        .iter()
        .filter(|(value, _)| parts(value).any(|held| held == *part))
        .min_by_key(|(value, _)| {
            parts(value)
                .filter(|held| !given.iter().any(|(said, _)| said == held))
                .count()
        })
}

/// The length of the run a value of `named` is, beside its number, where `atom` is the length of the run nobody named that ends it and `value` the number found for that one: the elements written ahead of it, and those it holds. `None` where `atom` is no such length, and where the run it measures ends no named one.
fn length_of_the_whole(
    named: &[(Term, Term)],
    atom: &Term,
    value: &Valued,
) -> Option<(Reported, Valued)> {
    let (Subterm::Intrinsic(Intrinsic::ListLen { list: rest, .. })
    | Subterm::Intrinsic(Intrinsic::BytesLen(rest))) = &**atom
    else {
        return None;
    };
    nameless(rest)?;
    let held = value.integer()?;

    named.iter().find_map(|(whole, name)| {
        let Subterm::Intrinsic(run) = &**whole else {
            return None;
        };
        let (ahead, after) = Sequence::of(run)?.counted(whole)?;
        if after != *rest {
            return None;
        }
        let length = Rational::from(Integer::from(ahead) + held.clone());

        Some((atom.replace_term(rest, name).into(), Valued::Number(length)))
    })
}

/// `value` with each part of `given` at its literal, reduced at every part, since a literal beneath a successor is a sum. `None` where it has no value at the type level, and a spent budget is handed up.
fn at_its_parts(
    context: &mut Context,
    value: &Term,
    given: &[(Free, Term)],
) -> Result<Option<Term>, Error> {
    normalize(context, value.substitute(given))
        .map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(value.clone(), refusal)
            })
        })
        .probed()
}

/// `written`, a literal, as a term of the type `part` is of, where it is one of it. A spent budget is handed up.
fn of_its_type(
    context: &mut Context,
    part: &Free,
    written: &Lowered,
) -> Result<Option<Term>, Error> {
    let Some(type_) = context.assumption(part).cloned() else {
        return Ok(None);
    };

    Ok(check(context, written, &type_)?.ok())
}

/// Each part nobody named that a value of `named` holds and one of `atoms` reads a field off, beside the literal of its fields, each a part of its own that nobody named, and such a read put as that part: with `p.0` and `p.1` found, `some(p)` is told as `some((0, 2))`. They come in the order to put them in, a part ahead of what stands in it. One whose fields the reader may not open is left as it is.
fn opened_by_fields(
    context: &mut Context,
    named: &[(Term, Term)],
    mut atoms: Vec<&mut Reported>,
) -> Result<Vec<(Free, Term)>, Error> {
    let mut held = named
        .iter()
        .flat_map(|(value, _)| parts(value))
        .collect::<HashSet<_>>();
    let mut opened = Vec::new();
    while let Some(part) = atoms
        .iter()
        .find_map(|atom| read_off_a_part(atom.held()).filter(|part| held.contains(part)))
    {
        held.remove(&part);
        let Some(type_) = context.assumption(&part).cloned() else {
            continue;
        };
        let reduced = reduce_with(context, &type_)?;
        let Layout::Fields(telescope, structure) = layout(context, &reduced)? else {
            continue;
        };
        let mut fields = Vec::with_capacity(telescope.len());
        let mut cursor = telescope.cursor();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            let field = context.fresh(None);
            let value = Term::free_var(&field);
            context.assume(&field, &domain);
            cursor.advance(value.clone());
            let read = field_read(Term::free_var(&part), structure.as_ref(), fields.len());
            for atom in &mut atoms {
                if read_off_a_part(atom.held()) == Some(part) {
                    atom.rewrite(|held| held.replace_term(&read, &value));
                }
            }
            held.insert(field);
            fields.push(value);
        }
        opened.push((part, literal_of(structure, fields)));
    }

    Ok(opened)
}

/// The part nobody named that `term` is a field of, or a field of a field.
fn read_off_a_part(term: &Term) -> Option<Free> {
    let mut read = term;
    while let Subterm::Proj(Proj { head, .. }) = &**read {
        if let Some(part) = nameless(head) {
            return Some(part);
        }
        read = head;
    }

    None
}

/// The local `term` is, where it is one nobody named.
fn nameless(term: &Term) -> Option<Free> {
    match &**term {
        Subterm::Var(var) => var.as_free().filter(|local| !local.nameable()).copied(),
        _ => None,
    }
}

/// The locals nobody named that `term` holds.
fn parts(term: &Term) -> impl Iterator<Item = Free> + use<> {
    locals_outside_spines(term)
        .into_iter()
        .filter(|local| !local.nameable())
}

/// `facts` as a report lists them, each once and none that says nothing ([`says_nothing`]): two hypotheses may state one fact, as a structure update's base and the term it stands for do.
///
/// Asked of the facts a search considered, and again of those facts as they are shown: `x <= 4` and `y <= 4` may be one to their reader, or `4 <= 4`, once what an arm solved is read.
fn listed(facts: impl IntoIterator<Item = (Origin, Reported)>) -> Vec<(Origin, Reported)> {
    let mut listed = Vec::new();
    for fact in facts {
        if !says_nothing(fact.1.held()) && !listed.contains(&fact) {
            listed.push(fact);
        }
    }

    listed
}

/// The facts of `facts` a report names, each with where it came from: those a reader can act on, a disequality's two cases, and what a search ran out of its cap over ([`Facts::run_over`]), as [`listed`] lists them.
pub(super) fn considered(facts: &Facts) -> Vec<(Origin, Reported)> {
    // A disequality read as the two cases its sides' order makes is a fact of neither alone, and is named with the scope's.
    let cases = facts
        .splits()
        .iter()
        .flat_map(Split::facts)
        .filter(|fact| fact.origin.named().is_some());
    let scope = facts
        .facts()
        .iter()
        .filter(|fact| fact.origin.is_reported());
    let run_over = facts
        .run_over()
        .iter()
        .filter(|(origin, _)| origin.named().is_some())
        .map(|(origin, stated)| (origin, stated));
    let considered = listed(
        scope
            .chain(cases)
            .map(|fact| (&fact.origin, &fact.stated))
            .chain(run_over)
            .map(|(origin, stated)| (origin.clone(), Reported::from(stated.clone()))),
    );
    // The guards are read innermost first, from the arm the bound stands in outwards; a report names them as the program writes them, outermost first, after the hypotheses.
    let (guards, others): (Vec<_>, Vec<_>) = considered
        .into_iter()
        .partition(|(origin, _)| matches!(origin, Origin::Guard { .. } | Origin::Key { .. }));
    others.into_iter().chain(guards.into_iter().rev()).collect()
}

/// What the procedure that proves a bound from the facts in scope says of a written goal that is a bound, for the goal's report: the procedure is what would have filled the goal had it been left out, so it answers the goal too.
#[derive(Clone, Debug)]
pub enum Answer {
    /// The bound holds, by reduction or from the facts in scope, which are named as a refusal names those it considered.
    Follows(Vec<(Origin, Reported)>),
    /// It does not, and why.
    Refused(Box<Refusal>),
}

impl Answer {
    /// Every term the answer spells, for the reader's spelling to cover.
    pub fn terms(&self) -> impl Iterator<Item = &Reported> {
        let (facts, refusal) = match self {
            Answer::Follows(facts) => (facts.as_slice(), None),
            Answer::Refused(refusal) => (&[][..], Some(&**refusal)),
        };
        facts
            .iter()
            .flat_map(|(from, statement)| from.terms().chain([statement]))
            .chain(refusal.into_iter().flat_map(Refusal::terms))
    }

    /// Show every term the answer spells as a report shows a term ([`goal_shown`]), as a refusal's are shown ([`Refusal::show`]), once what the answer to `goal` stopped at is looked for ([`Refusal::look_in`]).
    pub(crate) fn show(&mut self, context: &mut Context, goal: &Term) {
        match self {
            Answer::Follows(facts) => {
                for (from, statement) in facts.iter_mut() {
                    for term in from.terms_mut().chain([statement]) {
                        term.rewrite(|held| goal_shown(context, held));
                    }
                }
                *facts = listed(mem::take(facts));
            }
            Answer::Refused(refusal) => {
                refusal.look_in(context, goal);
                refusal.show(context);
            }
        }
    }

    /// [`Refusal::told`], of a refusal: nothing is kept of what a bound that holds was told.
    pub(crate) fn told(&self) -> Option<Rc<ToldConditions>> {
        match self {
            Answer::Follows(_) => None,
            Answer::Refused(refusal) => refusal.told(),
        }
    }

    /// [`Refusal::let_go_of_told`], of a refusal.
    pub(crate) fn let_go_of_told(&mut self) {
        if let Answer::Refused(refusal) = self {
            refusal.let_go_of_told();
        }
    }

    /// The definition nothing unfolds that the answer waits on, where it is a refusal that does.
    pub fn stopped(&self) -> Option<&Stopped> {
        match self {
            Answer::Follows(_) => None,
            Answer::Refused(refusal) => refusal.stopped(),
        }
    }

    /// [`Answer::terms`], each to be written over.
    pub fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let (facts, refusal): (&mut [(Origin, Reported)], _) = match self {
            Answer::Follows(facts) => (facts.as_mut_slice(), None),
            Answer::Refused(refusal) => (&mut [][..], Some(&mut **refusal)),
        };
        facts
            .iter_mut()
            .flat_map(|(from, statement)| from.terms_mut().chain([statement]))
            .chain(refusal.into_iter().flat_map(Refusal::terms_mut))
    }
}

impl SearchOutcome {
    /// A counterexample with each product left out that is nought by its factors, so that what is left to name is their values: a factor no row names is free, and takes nought beside such a product, which a value of its own then follows from. A product at any other value stays, since its factors' need not make it.
    pub fn factored(self) -> Self {
        let SearchOutcome::Counterexample(Some(mut assignment)) = self else {
            return self;
        };
        let zero = Rational::default();
        let factors = assignment
            .iter()
            .filter(|(monomial, value)| monomial.atoms().len() != 1 && *value == zero)
            .flat_map(|(monomial, _)| monomial.atoms())
            .map(|atom| Monomial::of(vec![*atom]))
            .collect::<Vec<_>>();
        for factor in factors {
            if !assignment.iter().any(|(known, _)| *known == factor) {
                assignment.push((factor, zero.clone()));
            }
        }
        let noughts = assignment
            .iter()
            .filter(|(_, value)| *value == zero)
            .flat_map(|(monomial, _)| match monomial.atoms() {
                [atom] => Some(*atom),
                _ => None,
            })
            .collect::<Vec<_>>();
        assignment.retain(|(monomial, value)| {
            monomial.atoms().len() == 1
                || *value != zero
                || !monomial.atoms().iter().any(|atom| noughts.contains(atom))
        });
        SearchOutcome::Counterexample(Some(assignment))
    }
}

/// Each atom `outcome` gives a value of its own where it is a counterexample, in the order the atoms were read.
fn valued(atoms: &Atoms, outcome: &SearchOutcome) -> Vec<(Reported, Rational)> {
    let SearchOutcome::Counterexample(Some(assignment)) = outcome else {
        return Vec::new();
    };
    let mut values = assignment
        .iter()
        .filter_map(|(monomial, value)| match monomial.atoms() {
            [atom] => Some((*atom, value)),
            _ => None,
        })
        .collect::<Vec<_>>();
    values.sort_by_key(|(atom, _)| *atom);

    values
        .into_iter()
        .map(|(atom, value)| (atoms.term(atom).clone().into(), value.clone()))
        .collect()
}

/// The first two of `valued`, the atoms a counterexample gives a value, that it gives values apart and a law of the ring holds equal, which no program tells apart ([`equal_calls`]): the search reads each call as a number of its own, and applies no law inside one. A spent budget is handed up, since it says nothing of the pairs left.
fn equal_by_a_law(
    context: &mut Context,
    valued: &[(Reported, Rational)],
) -> Result<Option<[Term; 2]>, Error> {
    for (index, (this, value)) in valued.iter().enumerate() {
        for (that, other) in &valued[index + 1..] {
            if value != other && equal_calls(context, this.held(), that.held())? {
                return Ok(Some([this.held().clone(), that.held().clone()]));
            }
        }
    }

    Ok(None)
}

/// Whether `this` and `that`, two numbers no computation makes one, are known equal at every value by the laws of the ring: both of one carrier, and one polynomial over the atoms they are read at. A spent budget is handed up, since it says nothing of the two.
pub fn equal_by_law(context: &mut Context, this: &Term, that: &Term) -> Result<bool, Error> {
    let Some(carrier) = carrier_at(context, this)? else {
        return Ok(false);
    };
    if carrier_at(context, that)? != Some(carrier) {
        return Ok(false);
    }
    let mut atoms = Atoms::default();
    let mut read = |side: &Term| -> Result<Option<Polynomial>, Error> {
        let Some(reading) = atoms.read(context, carrier, side).probed()? else {
            return Ok(None);
        };

        Polynomial::of(context, &reading)
            .probed()
            .map_err(|refusal| Error::reduce_exhausted(side.clone(), refusal))
    };
    let this = read(this)?;
    let that = read(that)?;

    Ok(this.is_some() && this == that)
}

/// Whether `this` and `that` are one function, or one operation, at arguments each the same or equal by a law of the ring ([`equal_by_law`]), so that the two are equal whatever the function is. Two terms of any other form are not asked about, and two proofs an operation holds of its bound are one.
fn equal_calls(context: &mut Context, this: &Term, that: &Term) -> Result<bool, Error> {
    let [this, that] = [this, that].map(|side| zonk_solved_term_metas(context, side));
    let pairs = match (&*this, &*that) {
        (Subterm::Apply(this), Subterm::Apply(that))
            if this.head == that.head && this.arguments.len() == that.arguments.len() =>
        {
            this.params()
                .cloned()
                .zip(that.params().cloned())
                .collect::<Vec<_>>()
        }
        (Subterm::Intrinsic(this), Subterm::Intrinsic(that)) => {
            let Some(operands) = written_congruence(this, that) else {
                return Ok(false);
            };
            let bound = this.bound_slot();
            operands
                .into_iter()
                .enumerate()
                .filter(|(slot, _)| Some(*slot) != bound)
                .map(|(_, Obligation { this, that, .. })| (this, that))
                .collect()
        }
        _ => return Ok(false),
    };

    for (this, that) in &pairs {
        let equal = this == that
            || equal_by_law(context, this, that)?
            || recurse(|| equal_calls(context, this, that))?;
        if !equal {
            return Ok(false);
        }
    }

    Ok(true)
}

/// Each atom's term and value, where every unknown is an atom, and [`Conclusion::Undecided`] where one is a product. An atom is the reduct the view read and its value the number the search found: both are written as their reader would write them once the report is made ([`Refusal::ask`]).
fn counterexample(atoms: &Atoms, assignment: &[(Monomial, Rational)]) -> Conclusion {
    if assignment
        .iter()
        .any(|(monomial, _)| monomial.atoms().len() != 1)
    {
        return Conclusion::Undecided;
    }
    // In the order the atoms were read — the goal's first — rather than the order they were eliminated in.
    let mut values = assignment
        .iter()
        .map(|(monomial, value)| (monomial.atoms()[0], value))
        .collect::<Vec<_>>();
    values.sort_by_key(|(atom, _)| *atom);

    Conclusion::Counterexample(
        values
            .into_iter()
            .map(|(atom, value)| {
                (
                    atoms.term(atom).clone().into(),
                    Valued::Number(value.clone()),
                )
            })
            .collect(),
    )
}

/// Leave out of `values`, which a program takes, each that follows from the others. An operation of the carriers' arithmetic over another atom — `List/length(xs) - 1` beside `List/length(xs)` — is what the operation makes of that one: named beside it, the two read as a contradiction to a reader who does not know how the operation is defined. Where no program takes the values, the atom is what shows it, `Nat/pow(2, n) = 1` beside `n = 1`, and stays. A call is no such operation, whatever it names inside it: the search reads it as an unknown of its own, and so does its reader.
fn leave_out_what_follows(values: &mut Vec<(Reported, Valued)>) {
    let atoms = values
        .iter()
        .map(|(atom, _)| atom.held().clone())
        .collect::<Vec<_>>();
    values.retain(|(atom, _)| {
        let atom = atom.held();

        !matches!(&**atom, Subterm::Intrinsic(_))
            || !atoms
                .iter()
                .any(|other| other != atom && atom.replace_term(other, atom) != *atom)
    });
}

/// `atom` at `value`, the number a counterexample gives it, as a reader writes the two: the character or the byte the number is read off beside its literal, where it is one's, and any other atom beside the number, which a report made of it reads at the atom's type ([`Valued::show`]).
fn given(context: &Context, atom: &Term, value: &Rational) -> (Reported, Valued) {
    if let Some(integer) = value.integer() {
        if let Some(character) = character_read(context, atom)
            && let Some(literal) = character_at(integer)
        {
            let literal = Lowered::num_lit_char(literal);
            return (character.clone().into(), Valued::Literal(literal));
        }
        if let Subterm::Intrinsic(Intrinsic::ByteToNat(byte)) = &**atom
            && let Some(literal) = byte_at(integer)
        {
            let literal = embed(&Term::intrinsic(Intrinsic::Byte(literal)));
            return (byte.clone().into(), Valued::Literal(literal));
        }
    }

    (atom.clone().into(), Valued::Number(value.clone()))
}

/// The character whose code `term` reads, where it reads one.
fn character_read<'t>(context: &Context, term: &'t Term) -> Option<&'t Term> {
    let character = Global::Authored(context.syntax().character.character.authored());
    match &**term {
        Subterm::Proj(Proj {
            head,
            field: Field::Struct(name, 0),
        }) if *name == character => Some(head),
        _ => None,
    }
}

/// The character whose code `value` is, where one has it.
fn character_at(value: &Integer) -> Option<char> {
    let code = Natural::try_from(value).ok()?;

    char::from_u32(u32::try_from(&code).ok()?)
}

/// The byte `value` counts, where one does.
fn byte_at(value: &Integer) -> Option<u8> {
    let count = Natural::try_from(value).ok()?;

    u8::try_from(&count).ok()
}

/// The type `atom`, a local or what is read out of one, is declared at. A spent budget is handed up.
fn type_of(context: &mut Context, atom: &Term) -> Result<Option<Term>, Error> {
    let type_ = synth_neutral(context, &Binders::default(), &Opened::default(), atom)
        .probed()
        .map_err(|refusal| Error::reduce_exhausted(atom.clone(), refusal))?;

    Ok(type_.flatten())
}

/// The carrier `atom` is a number of, read off its type where what it is says one. A spent budget is handed up.
fn carrier_at(context: &mut Context, atom: &Term) -> Result<Option<Integral>, Error> {
    let Some(type_) = type_of(context, atom)? else {
        return Ok(None);
    };
    let carrier = reduce_with(context, &type_).probed()?;

    Ok(carrier.as_ref().and_then(Integral::of))
}

/// Whether a program is sure to take `values`, what a counterexample gives its atoms: each is an integer, and each atom is one a program may give any value ([`any_value`]), two of them that are the same at the variables' values being given one, or reduces to its own value with the variables' put in.
///
/// What this does not confirm a report says as the search found it, since the search reads each atom as a number of its own: `x - y` at one past `x` is a value no program takes, and a call whose argument is given no value may take its value or may not. A reduction that fails confirms nothing, but for one the budget refuses, which says nothing of the values and is handed up.
///
/// Of a claim proved by cases, each value that is taken `apart` around has to be of its case at the values too. One that is a value found is, since the search was told of its case; any other is computed at them.
fn confirmed(
    context: &mut Context,
    values: &[(Reported, Valued)],
    apart: &[Match],
) -> Result<bool, Error> {
    let values = values
        .iter()
        .map(|(atom, value)| Some((atom.held().clone(), value.integer()?.clone())))
        .collect::<Option<Vec<_>>>();
    let Some(values) = values else {
        return Ok(false);
    };
    // A value read out of what the item may not open may be held to more than the search was told.
    if values
        .iter()
        .any(|(atom, _)| closed_read(context, atom).is_some())
    {
        return Ok(false);
    }

    let solutions = variables_at(context, &values)?;
    let mut given: Vec<(Term, &Integer)> = Vec::new();
    for (term, value) in &values {
        let closed = term.substitute(&solutions);
        // A character's code is a number a program gives it only where a character has it, and a byte's only where a byte counts it.
        let of_none = match &**term {
            Subterm::Intrinsic(Intrinsic::ByteToNat(_)) => byte_at(value).is_none(),
            _ => character_read(context, term).is_some() && character_at(value).is_none(),
        };
        if of_none || !any_value(context, term) {
            if !comes_to(context, &closed, value)? {
                return Ok(false);
            }
            continue;
        }
        if !matches!(&**term, Subterm::Var(_)) {
            for (other, held) in &given {
                if *held != value && may_be_one_call(context, other, &closed)? {
                    return Ok(false);
                }
            }
        }
        given.push((closed, value));
    }

    for matched in apart {
        let value = &matched.head;
        if matches!(&**value, Subterm::Var(_)) || values.iter().any(|(atom, _)| atom == value) {
            continue;
        }
        let closed = value.substitute(&solutions);
        let is = reduce_with(context, value).probed()?;
        let there = reduce_with(context, &closed).probed()?;
        // Of one the values say nothing of, computing it answers what the case itself says.
        if closed == *value || there.is_none() || there != is.map(|is| is.substitute(&solutions)) {
            return Ok(false);
        }
    }

    Ok(true)
}

/// Each variable among `values` at its value, as a literal of the carrier its binder is typed at.
pub fn variables_at(
    context: &mut Context,
    values: &[(Term, Integer)],
) -> Result<Vec<(Free, Term)>, Error> {
    let mut solutions = Vec::new();
    for (term, value) in values {
        if let Subterm::Var(var) = &**term
            && let Some(free) = var.as_free()
            && let Some(literal) = literal(context, free, value)?
        {
            solutions.push((*free, literal));
        }
    }

    Ok(solutions)
}

/// Whether `closed` reduces to `value`. A reduction that fails comes to none, but for one the budget refuses, which says nothing of the value and is handed up.
pub fn comes_to(context: &mut Context, closed: &Term, value: &Integer) -> Result<bool, Error> {
    let reduced = reduce_with(context, closed).probed()?;

    Ok(reduced.as_ref().and_then(integer).as_ref() == Some(value))
}

/// What an arm in scope says of the value it is on.
#[derive(PartialEq)]
enum ArmSays {
    /// That it is the arm's own case.
    Is(Term),
    /// That none of these constructors made it, which a catch-all is past.
    NoneOf(Rc<[Atom]>),
}

impl ArmSays {
    /// Whether one value may be what both say, said of one spelling: not where one is a case the other's catch-all is past.
    fn agrees_with(&self, other: &Self) -> bool {
        match (self, other) {
            (ArmSays::Is(is), ArmSays::NoneOf(named))
            | (ArmSays::NoneOf(named), ArmSays::Is(is)) => {
                !matches!(&**is, Subterm::Variant(made) if named.contains(&made.tag))
            }
            (ArmSays::Is(_), ArmSays::Is(_)) | (ArmSays::NoneOf(_), ArmSays::NoneOf(_)) => true,
        }
    }
}

/// Whether something in scope that the search read nothing of may rule out `values`, which are taken where nothing else is asked ([`confirmed`]): a value whose type speaks of what they are of, or an arm not seen to be the one taken at them. An arm on a variable says what the variable is, and nothing against them. What the claim's own cases are on, `apart`, is asked of them already. An arm on a call that names none of the values is not asked, though it may be one no value reaches: were it, no claim under an arm on another call would be told as failing.
///
/// **A type is asked as it reduces**, so one that computes past the values says nothing of them, and one over what an arm is on speaks of what the arm's case names. A function's is asked by what it answers. A type a program chooses may be chosen to have a value, and what else names it is then asked as well.
///
/// **An arm is computed at the values**, on the budget the report's questions have. One on what a program may answer as it likes ([`any_value`]) is taken, but where another arm says otherwise of what may be the same call, or where it is a catch-all's and the type speaks of the values.
fn may_be_ruled_out(
    context: &mut Context,
    values: &[(Reported, Valued)],
    typed: &[Term],
    apart: &[Match],
) -> Result<bool, Error> {
    // What the values are of, but for the types among it, which any value of a generic type names.
    let (mut spoken, mut generic) = (Vec::new(), Vec::new());
    for (atom, _) in values {
        for local in atom.held().mentions().locals() {
            let type_ = context.assumption(local).cloned();
            let reduced = type_
                .map(|type_| reduce_with(context, &type_).probed())
                .transpose()?
                .flatten();
            match reduced.is_some_and(|type_| matches!(&*type_, Subterm::Sort(_))) {
                true => generic.push(*local),
                false => spoken.push(*local),
            }
        }
    }
    let numbers = Names::new(spoken.iter().copied());
    let names = |term: &Term| term.mentions_any(&numbers);

    // An arm is asked through what each `let` stands for, and once however many spellings its equation has.
    let apart = apart
        .iter()
        .map(|matched| context.by_value(&matched.head))
        .collect::<Vec<_>>();
    let mut read = HashSet::new();
    let mut arms = Vec::new();
    for (name, entry) in context.visible_scrutinee_entries() {
        if !entry.withheld
            && entry.value.as_bool().is_none()
            && read.insert((name.depth(), name.equation()))
        {
            let on = context.by_value(&entry.original);
            arms.push((on, ArmSays::Is(context.by_value(&entry.value))));
        }
    }
    for (on, named) in context.passed_over() {
        arms.push((context.by_value(on), ArmSays::NoneOf(Rc::clone(named))));
    }
    arms.retain(|(on, says)| {
        let is = match says {
            ArmSays::Is(is) => Some(is),
            ArmSays::NoneOf(_) => None,
        };
        let is_solved = is.is_some() && matches!(&**on, Subterm::Var(_));

        !is_solved
            && !apart.contains(on)
            && (any_value(context, on) || names(on) || is.is_some_and(names))
    });

    // What the constructors a catch-all leaves hold is said by the type of what it is on alone.
    let mut typed = typed.to_vec();
    for (on, says) in &arms {
        if matches!(says, ArmSays::NoneOf(_)) && any_value(context, on) {
            let Some(type_) = type_of(context, on)? else {
                return Ok(true);
            };
            typed.push(type_);
        }
    }
    let mut types = Vec::with_capacity(typed.len());
    for type_ in &typed {
        let type_ = context.by_value(type_);
        types.push(reduce_with(context, &type_).probed()?.unwrap_or(type_));
    }
    // A function from a type the program chooses to one with no value may say that the one chosen has none, and so may one from a type such a function answers. So each type of the program's choosing that is reached is asked after in its turn, and each function once. What else a function takes is not asked: `(k: K, Lt(k, k)) -> False` is read as leaving `K` no value, and the report then claims less than it could.
    let mut asked = HashSet::new();
    loop {
        let names = Names::new(generic.iter().copied());
        let mut reached = Vec::new();
        for (place, type_) in types.iter().enumerate() {
            if !type_.mentions_any(&names) || !asked.insert(place) {
                continue;
            }
            let answers = answered_by(context, type_.clone())?;
            if reduces_to_false(context, &answers) {
                return Ok(true);
            }
            reached.extend(
                spine(&answers)
                    .0
                    .filter(|head| context.assumption(head).is_some()),
            );
        }
        if reached.is_empty() {
            break;
        }
        generic.extend(reached);
    }
    let mut named = Names::new(spoken.iter().copied());
    let mut at = 0;
    while let Some(type_) = types.get(at) {
        let speaks = type_.mentions_any(&named)
            || arms.iter().any(|(on, says)| {
                matches!(says, ArmSays::Is(is) if is.mentions_any(&named))
                    && type_.mentions_term(on)
            });
        if !speaks {
            at += 1;
            continue;
        }
        let answers = answered_by(context, types.swap_remove(at))?;
        let chosen = spine(&answers)
            .0
            .filter(|head| context.assumption(head).is_some() && any_value(context, &answers));
        match chosen {
            // A type passed over may name the one chosen, so each left is asked again.
            Some(head) if !spoken.contains(&head) => {
                spoken.push(head);
                named = Names::new(spoken.iter().copied());
                at = 0;
            }
            Some(_) => {}
            None if is_the_languages(context, &answers) => {}
            None => return Ok(true),
        }
    }

    let values = values
        .iter()
        .filter_map(|(atom, value)| Some((atom.held().clone(), value.integer()?.clone())))
        .collect::<Vec<_>>();
    let solutions = variables_at(context, &values)?;
    let mut answered = Vec::<(Term, Term, ArmSays)>::new();
    for (on, says) in arms {
        let there = on.substitute(&solutions);
        let says_there = match &says {
            ArmSays::Is(is) => ArmSays::Is(is.substitute(&solutions)),
            ArmSays::NoneOf(named) => ArmSays::NoneOf(Rc::clone(named)),
        };
        let is_taken = match &says_there {
            _ if any_value(context, &on) => {
                let mut is_taken = match (&says_there, values.iter().find(|(atom, _)| *atom == on))
                {
                    (ArmSays::Is(is), Some((_, value))) => comes_to(context, is, value)?,
                    _ => true,
                };
                for (other, other_there, other_says) in &answered {
                    is_taken = is_taken
                        && (*other == on && other_says.agrees_with(&says_there)
                            || *other_says == says_there
                            || !may_be_one_call(context, other_there, &there)?);
                }

                is_taken
            }
            // Where the values put nothing in either, the arm's own equation would answer for itself.
            ArmSays::Is(is) => {
                (there != on || says_there != says) && converted(context, &there, is, is)?
            }
            ArmSays::NoneOf(named) => reduce_with(context, &there).probed()?.is_some_and(
                |made| matches!(&*made, Subterm::Variant(made) if !named.contains(&made.tag)),
            ),
        };
        if !is_taken {
            return Ok(true);
        }
        if any_value(context, &on) {
            answered.push((on, there, says_there));
        }
    }

    Ok(false)
}

/// `type_` as it reduces, and where that is a function's, what the function answers past its parameters, each a name no scope holds.
fn answered_by(context: &mut Context, type_: Term) -> Result<Term, Error> {
    let mut answers = type_;
    loop {
        answers = reduce_with(context, &answers).probed()?.unwrap_or(answers);
        let Subterm::FuncType(FuncType { telescope }) = &*answers else {
            return Ok(answers);
        };
        let parameters = telescope
            .marks()
            .iter()
            .map(|_| Term::free_var(&context.fresh(None)))
            .collect::<Vec<_>>();
        answers = telescope.open(&parameters.iter().collect::<Vec<_>>());
    }
}

/// Whether `type_`, reduced, is a type of the language's own that has a value whatever else stands: a truth value's, a number's, a text's.
fn is_the_languages(context: &Context, type_: &Term) -> bool {
    match &**type_ {
        Subterm::Intrinsic(
            Intrinsic::BoolType
            | Intrinsic::NatType
            | Intrinsic::IntType
            | Intrinsic::FltType
            | Intrinsic::ByteType
            | Intrinsic::BytesType,
        ) => true,
        Subterm::StructType(structure) => literal_carriers(context).contains(&structure.name),
        _ => false,
    }
}

/// Whether a program may give `term` any value of its type, whatever it gives a term of another spelling: a local that is no member of a recursion being checked, whose calls answer what its body does, a call or a field of one, the length of a list that is one, and the number of a byte that is one.
fn any_value(context: &Context, term: &Term) -> bool {
    match &**term {
        Subterm::Var(var) => var
            .as_free()
            .is_some_and(|local| !context.is_recursive_member(local)),
        Subterm::Apply(apply) => any_value(context, &apply.head),
        Subterm::Proj(proj) => any_value(context, &proj.head),
        Subterm::Intrinsic(Intrinsic::ListLen { list, .. }) => any_value(context, list),
        Subterm::Intrinsic(Intrinsic::ByteToNat(byte)) => any_value(context, byte),
        _ => false,
    }
}

/// Whether `this` and `that`, two calls at the variables' values, may be one, which has one value: where what they are handed computes to the same, however it is written, and where either is handed what a call answers, whose value is not put there.
fn may_be_one_call(context: &mut Context, this: &Term, that: &Term) -> Result<bool, Error> {
    let [(this_root, this_handed), (that_root, that_handed)] = [spine(this), spine(that)];
    // Told apart with nothing compared: two locals', and two handed another number.
    let apart = this_root != that_root
        || this_handed.iter().zip(&that_handed).any(|(this, that)| {
            integer(this)
                .zip(integer(that))
                .is_some_and(|(this, that)| this != that)
        });
    if apart {
        return Ok(false);
    }
    if this_handed
        .into_iter()
        .chain(that_handed)
        .any(|part| holds_an_answer(context, part))
    {
        return Ok(true);
    }

    converted(context, this, that, this)
}

/// What `term`, one a program may give any value ([`any_value`]), is read out of: the local at its head, and all that is handed over on the way.
fn spine(term: &Term) -> (Option<Free>, Vec<&Term>) {
    let mut handed = Vec::new();
    let mut at = term;
    loop {
        at = match &**at {
            Subterm::Apply(apply) => {
                handed.extend(apply.params());
                &apply.head
            }
            Subterm::Proj(proj) => &proj.head,
            Subterm::Intrinsic(Intrinsic::ListLen { list, .. }) => list,
            Subterm::Intrinsic(Intrinsic::ByteToNat(byte)) => byte,
            Subterm::Var(var) => return (var.as_free().copied(), handed),
            _ => return (None, handed),
        };
    }
}

/// Whether a value a program may choose stands in `term`, other than a variable: what a call of a local answers, or a field of one.
fn holds_an_answer(context: &Context, term: &Term) -> bool {
    let mut read = HashSet::new();
    let mut pending = vec![term.clone()];
    while let Some(part) = pending.pop() {
        if !read.insert(part.identity()) {
            continue;
        }
        if !matches!(&*part, Subterm::Var(_)) && any_value(context, &part) {
            return true;
        }
        pending.extend(children(&part));
    }

    false
}

/// `value` as a literal of the carrier `free` is assumed at, a `Nat` or an `Int`, and none at any other or at a value the carrier does not hold. A spent budget is handed up.
fn literal(context: &mut Context, free: &Free, value: &Integer) -> Result<Option<Term>, Error> {
    let Some(type_) = context.assumption(free).cloned() else {
        return Ok(None);
    };
    let Some(carrier) = reduce_with(context, &type_).probed()? else {
        return Ok(None);
    };

    Ok(match &*carrier {
        Subterm::Intrinsic(Intrinsic::NatType) => Natural::try_from(value)
            .ok()
            .map(|value| Term::intrinsic(Intrinsic::Nat(Nat::new(value)))),
        Subterm::Intrinsic(Intrinsic::IntType) => {
            Some(Term::intrinsic(Intrinsic::Int(value.clone())))
        }
        _ => None,
    })
}

/// The integer a `Nat` or `Int` literal is.
fn integer(term: &Term) -> Option<Integer> {
    match &**term {
        Subterm::Intrinsic(Intrinsic::Nat(nat)) => nat.to_natural().map(Integer::from),
        Subterm::Intrinsic(Intrinsic::Int(value)) => Some(value.clone()),
        _ => None,
    }
}
