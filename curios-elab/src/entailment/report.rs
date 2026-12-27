//! What a refused bound's report says about the procedure: the facts it considered, each with where it came from, the propositions in scope it could not read that may bear on it, and an assignment of the atoms that satisfies the facts and falsifies the goal where the search produced one.
//!
//! Terms, not strings: the report is spelled where it is displayed, for the reader the bound's own spelling is for, so a fact reads as the author would write it. What the check of a proof the procedure wrote said is the one thing said otherwise ([`Conclusion::Rejected`]): it is about the compiler, so it is said where the check stands, in Curios/Core proper, as a certifier refusal is.

use {
    super::{Facts, Origin, Rational, Respelling, names_beneath},
    crate::{
        Atoms, Binders, Context, Error, HeldFrames, Integral, Monomial, Opened, Polynomial,
        Reported, goal_shown, is_prop, reduce_with, synth_neutral, zonk_solved_term_metas,
    },
    curios_analysis::{Obligation, written_congruence},
    curios_common::{Said, recurse},
    curios_core::{Build, Field, Free, Global, Intrinsic, Nat, Probe, Proj, Subterm, Term},
    curios_num::{Integer, Natural},
    curios_surface::{Lowered, Numeral, Spellable, Spelling, embed},
    std::{rc::Rc, slice},
};

/// Why the procedure proved nothing: what its search left, and what the report of it has yet to ask (`Asks`), which a refusal nobody shows never asks.
#[derive(Clone, Debug, Default)]
pub struct Refusal {
    /// The facts it considered, each spelled as the comparison it states, beside where it came from. That a natural is at least zero, and what an operation defines, are left out: they hold of every program, and naming them buries the facts a reader can act on.
    considered: Vec<(Origin, Reported)>,
    /// The propositions in scope it could not read that may bear on the bound: each stating a decision the view does not open, and each it does not read at all that mentions a local the bound does.
    unread: Vec<(Origin, Reported)>,
    /// What the search concluded.
    conclusion: Conclusion,
    /// Whether the bound was an empty proposition, which only a contradiction among the facts proves: a counterexample then shows them all holding, not a goal failing.
    absurd: bool,
    /// Whether the counterexample is one a program is sure to take (`confirmed`): a report states any other, with the heading above it, as what the search found, each atom read as a number of its own.
    confirmed: bool,
    /// Of a bound that is a conjunction, the conjunct the rest of the refusal is about: the first one not proved, at the depth its conjunction nests it.
    conjunct: Option<Box<Reported>>,
    /// Where that conjunct stands: the half refused of each conjunction it is nested in, the innermost first.
    halves: Vec<Half>,
    /// The decision the bound asks for, as the bound spells it, where it is one: what a guard that decides the bound writes.
    goal: Option<Box<Reported>>,
    /// The flow out of the judgment of the bound that concluded with this refusal, where a hearing drew one ([`Held::flow_out`](curios_tracing::Held::flow_out)): what the judgment of the hole the bound leaves ends, reading the refusal beneath itself.
    flow: Option<u64>,
    /// What the report asks past what the search left, until it is made ([`Refusal::show`]): none where the bound was not searched.
    asks: Option<Box<Asks>>,
    /// Whether the budget the report asked on was spent before each question had its answer.
    unanswered: bool,
}

/// What the report of a refused search asks that reading what the search left does not answer, held as [`Pending`](crate::Pending) holds any other report's: computing it where the search refuses would spend the budget the bound is judged on, for words that may never be read.
#[derive(Clone, Debug)]
struct Asks {
    /// The frames the bound was searched on, which its questions are asked on: the reader of a report that holds another's refusal stands elsewhere.
    frames: HeldFrames,
    /// The statements the reader passed over that mention a local the bound does, each beside where it came from: which of them are propositions is asked.
    passed: Vec<(Origin, Reported)>,
    /// Each reduct an operand was read through, beside the operand as stated: what an atom is written as, and beneath which its other names are looked for ([`names_beneath`]).
    spelled: Vec<[Reported; 2]>,
    /// Each atom a counterexample gives a value of its own, whatever products it values beside them, in the order the atoms were read: two of them apart may be equal by a law of the ring ([`equal_by_a_law`]).
    valued: Vec<(Reported, Rational)>,
}

/// One of the two sides of a conjunction.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Half {
    First,
    Second,
}

/// The search's conclusion, as the report states it.
#[derive(Clone, Debug, Default, PartialEq)]
pub enum Conclusion {
    /// Nothing was searched: the goal is no decision the fragment reads.
    #[default]
    Unsearched,
    /// Every atom a value that satisfies the facts and falsifies the goal, each as its reader writes the two ([`Valued`]): empty where the search read no atom, as a case no fact speaks of.
    Counterexample(Vec<(Reported, Valued)>),
    /// Two calls the search found values for apart, which a law of the ring holds equal: one function at arguments that are the same or one number by a law. No program takes such values, so none is named.
    Equal(Box<EqualCalls>),
    /// Values that satisfy the facts and falsify the goal, over a product they do not make of its factors': the search reads a product as an unknown of its own, and a value it gives one may be no product of its factors', so it decided nothing and names no value. So too where the search over no product, which would name the atoms' values, ran out of its cap.
    Undecided,
    /// The search ran out of its cap, a count of derived rows.
    Exhausted(usize),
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
    /// What a proof written from the facts where the context stands comes to where its check refused it, saying `checked`.
    fn of_unchecked(context: &Context, checked: Said) -> Self {
        match context.call_in_two_equations() {
            Some(call) => Conclusion::Recursive(call.into()),
            None => Conclusion::Rejected(checked),
        }
    }
}

/// What a counterexample gives an atom.
#[derive(Clone, Debug, PartialEq)]
pub enum Valued {
    /// The literal its reader writes the value by.
    Literal(Lowered),
    /// The number the search found, an integer or a fraction, where nothing says a literal of the atom's type is it.
    Number(Rational),
}

impl Valued {
    /// The value as a report writes it.
    pub fn spelled(&self, spelling: &Rc<Spelling>) -> String {
        match self {
            Valued::Literal(literal) => literal.spelled(spelling).to_string(),
            Valued::Number(number) => number.to_string(),
        }
    }

    /// The integer the search found, where it found one and no literal has been written for it.
    fn integer(&self) -> Option<&Integer> {
        match self {
            Valued::Number(number) => number.integer(),
            Valued::Literal(_) => None,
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
    Exhausted(usize),
    Unwritten,
    Rejected(Said),
}

impl Refusal {
    pub fn considered(&self) -> &[(Origin, Reported)] {
        &self.considered
    }

    pub fn unread(&self) -> &[(Origin, Reported)] {
        &self.unread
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

    pub fn conjunct(&self) -> Option<&Reported> {
        self.conjunct.as_deref()
    }

    /// The half refused of each conjunction the bound is, the outermost first.
    pub fn halves(&self) -> impl Iterator<Item = Half> + '_ {
        self.halves.iter().rev().copied()
    }

    pub fn goal(&self) -> Option<&Reported> {
        self.goal.as_deref()
    }

    pub fn flow(&self) -> Option<u64> {
        self.flow
    }

    pub fn unanswered(&self) -> bool {
        self.unanswered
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

    /// Whether the refusal says anything at all: a bound the procedure read nothing in reports exactly as it would with no procedure. A conjunction's refusal names the conjunct it is about, so it says that much.
    pub fn is_silent(&self) -> bool {
        self.considered.is_empty()
            && self.unread.is_empty()
            && self.conclusion == Conclusion::Unsearched
            && self.conjunct.is_none()
    }

    /// A refusal of a proof that was written and did not check, `checked` being what its check said, with nothing else to say.
    pub(super) fn rejected(checked: Said) -> Self {
        Refusal {
            conclusion: Conclusion::Rejected(checked),
            ..Refusal::default()
        }
    }

    /// [`Refusal::rejected`], of a proof written from the facts where the context stands, which may be refused for what no proof there can do yet ([`Conclusion::Recursive`]).
    pub(super) fn unchecked(context: &Context, checked: Said) -> Self {
        Refusal {
            conclusion: Conclusion::of_unchecked(context, checked),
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
            .chain(values.iter().map(|(atom, _)| atom))
            .chain(wanted)
            .chain(law)
            .chain(self.conjunct.as_deref())
            .chain(self.goal.as_deref())
    }

    /// [`Refusal::terms`], each to be written over, and those the report has yet to ask of (`Asks`).
    pub fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let Self {
            considered,
            unread,
            conclusion,
            conjunct,
            goal,
            asks,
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
            .chain(values.iter_mut().map(|(atom, _)| atom))
            .chain(wanted)
            .chain(law)
            .chain(conjunct.as_deref_mut())
            .chain(goal.as_deref_mut())
            .chain(asks.iter_mut().flat_map(|asks| {
                let Asks {
                    frames: _,
                    passed,
                    spelled,
                    valued,
                } = &mut **asks;

                passed
                    .iter_mut()
                    .flat_map(|(from, statement)| from.terms_mut().chain([statement]))
                    .chain(spelled.iter_mut().flatten())
                    .chain(valued.iter_mut().map(|(atom, _)| atom))
            }))
    }

    /// Ask what the report asks past what the search left, and show every term the refusal spells as a report shows a term ([`goal_shown`]), the context standing where the report's reader does. A refusal is made while its bound is tried, in an attempt that may be dropped, so both wait for the report that holds it.
    ///
    /// The questions are asked on the frames the bound was searched on, and on a budget of their own: a value long to compute takes nothing from what the rest of the report is shown on.
    pub(crate) fn show(&mut self, context: &mut Context) {
        if let Some(asks) = self.asks.take() {
            let Asks {
                frames,
                passed,
                spelled,
                valued,
            } = *asks;
            let spelled = spelled
                .iter()
                .map(|[reduct, stated]| (reduct.held().clone(), stated.held().clone()))
                .collect::<Vec<_>>();
            let asked = context.aside_whole(|context| {
                context.standing_on(&frames, |context| {
                    self.ask(context, passed, &spelled, &valued)
                })
            });
            self.unanswered = asked.is_err();
        }
        if let Conclusion::Counterexample(values) = &mut self.conclusion {
            for (atom, value) in values {
                value.show(context, atom.held());
            }
        }
        for term in self.terms_mut() {
            term.rewrite(|held| goal_shown(context, held));
        }
    }

    /// Ask which of the statements `passed` over are propositions, what else the atoms of the values the search found are written as ([`names_beneath`]), whether a law of the ring holds two of those atoms equal ([`equal_by_a_law`]), and, where none is known to, whether a program takes the values ([`confirmed`]): the last two, which may take longest to compute, after the others, so that they cost the report no answer but their own. A failure is a spent budget's, and what was answered before it stands: the values are then told as the search found them.
    fn ask(
        &mut self,
        context: &mut Context,
        passed: Vec<(Origin, Reported)>,
        spelled: &[(Term, Term)],
        valued: &[(Reported, Rational)],
    ) -> Result<(), Error> {
        // Held and not returned on, since the values are written whatever it left unanswered.
        let told = passed.into_iter().try_for_each(|(from, statement)| {
            if is_prop(context, statement.held())
                .probed()?
                .unwrap_or(false)
            {
                self.unread.push((from, statement));
            }

            Ok::<_, Error>(())
        });
        if valued.is_empty() && !matches!(self.conclusion, Conclusion::Counterexample(_)) {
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
        let taken = match equal {
            Ok(_) => confirmed(context, values),
            Err(error) => Err(error),
        };
        self.confirmed = matches!(taken, Ok(true));
        if self.confirmed {
            leave_out_what_follows(values);
        }
        for (atom, value) in values {
            if let Valued::Number(number) = &*value {
                let told = given(context, atom.held(), number);
                (*atom, *value) = told;
            }
            atom.rewrite(|atom| respelling.write(atom));
        }

        told.and(named.map(drop)).and(taken.map(drop))
    }

    /// The refusal of a search over `facts`, read over `atoms`, that ended in `outcome` where the context stands, `passed` being the statements the reader passed over that mention a local the bound does.
    pub(super) fn of(
        context: &mut Context,
        facts: &Facts,
        atoms: &Atoms,
        outcome: SearchOutcome,
        absurd: bool,
        passed: Vec<(Origin, Reported)>,
    ) -> Self {
        let outcome = outcome.factored();
        let valued = valued(atoms, &outcome);
        let conclusion = match outcome {
            SearchOutcome::Counterexample(Some(assignment)) => counterexample(atoms, &assignment),
            SearchOutcome::Counterexample(None) => Conclusion::Undecided,
            SearchOutcome::Exhausted(cap) => Conclusion::Exhausted(cap),
            SearchOutcome::Unwritten => Conclusion::Unwritten,
            SearchOutcome::Rejected(checked) => Conclusion::of_unchecked(context, checked),
        };
        let spelled = facts
            .spelled()
            .iter()
            .map(|(reduct, stated)| [reduct.clone().into(), stated.clone().into()])
            .collect();

        Refusal {
            considered: considered(facts),
            unread: facts
                .unread()
                .iter()
                .filter(|(from, _)| from.is_reported())
                .map(|(from, statement)| (from.clone(), statement.clone().into()))
                .collect(),
            conclusion,
            absurd,
            asks: Some(Box::new(Asks {
                frames: context.hold_frames(),
                passed,
                spelled,
                valued,
            })),
            ..Refusal::default()
        }
    }
}

/// The facts of `facts` a report names, each with where it came from: those a reader can act on, and a disequality's two cases, each once.
pub(super) fn considered(facts: &Facts) -> Vec<(Origin, Reported)> {
    // A fact two hypotheses state as one, as a structure update's base and the term it stands for do, is listed once.
    let mut considered: Vec<(Origin, Reported)> = Vec::new();
    // A disequality read as the two cases its sides' order makes is a fact of neither alone, and is named with the scope's.
    let cases = facts
        .splits()
        .iter()
        .flat_map(|split| split.holds().iter().chain(split.fails()))
        .filter(|fact| fact.origin.named().is_some());
    let scope = facts
        .facts()
        .iter()
        .filter(|fact| fact.origin.is_reported());
    for fact in scope.chain(cases) {
        let stated = (fact.origin.clone(), Reported::from(fact.stated.clone()));
        if !considered.contains(&stated) {
            considered.push(stated);
        }
    }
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
    Refused(Refusal),
}

impl Answer {
    /// Every term the answer spells, for the reader's spelling to cover.
    pub fn terms(&self) -> impl Iterator<Item = &Reported> {
        let (facts, refusal) = match self {
            Answer::Follows(facts) => (facts.as_slice(), None),
            Answer::Refused(refusal) => (&[][..], Some(refusal)),
        };
        facts
            .iter()
            .flat_map(|(from, statement)| from.terms().chain([statement]))
            .chain(refusal.into_iter().flat_map(Refusal::terms))
    }

    /// Show every term the answer spells as a report shows a term ([`goal_shown`]), as a refusal's are shown ([`Refusal::show`]).
    pub(crate) fn show(&mut self, context: &mut Context) {
        match self {
            Answer::Follows(facts) => {
                for (from, statement) in facts {
                    for term in from.terms_mut().chain([statement]) {
                        term.rewrite(|held| goal_shown(context, held));
                    }
                }
            }
            Answer::Refused(refusal) => refusal.show(context),
        }
    }

    /// [`Answer::terms`], each to be written over.
    pub fn terms_mut(&mut self) -> impl Iterator<Item = &mut Reported> {
        let (facts, refusal): (&mut [(Origin, Reported)], _) = match self {
            Answer::Follows(facts) => (facts.as_mut_slice(), None),
            Answer::Refused(refusal) => (&mut [][..], Some(refusal)),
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
    let character = Global::Authored(context.syntax().character.character.qualifier());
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

/// The carrier `atom` is a number of, read off its type where what it is says one. A spent budget is handed up.
fn carrier_at(context: &mut Context, atom: &Term) -> Result<Option<Integral>, Error> {
    let type_ = synth_neutral(context, &Binders::default(), &Opened::default(), atom)
        .probed()
        .map_err(|refusal| Error::reduce_exhausted(atom.clone(), refusal))?
        .flatten();
    let Some(type_) = type_ else {
        return Ok(None);
    };
    let carrier = reduce_with(context, &type_).probed()?;

    Ok(carrier.as_ref().and_then(Integral::of))
}

/// Whether a program is sure to take `values`, what a counterexample gives its atoms: each is an integer, and each atom is one a program may give any value ([`any_value`]), two of them that are the same at the variables' values being given one, or reduces to its own value with the variables' put in.
///
/// What this does not confirm a report says as the search found it, since the search reads each atom as a number of its own: `x - y` at one past `x` is a value no program takes, and a call whose argument is given no value may take its value or may not. A reduction that fails confirms nothing, but for one the budget refuses, which says nothing of the values and is handed up.
fn confirmed(context: &mut Context, values: &[(Reported, Valued)]) -> Result<bool, Error> {
    let values = values
        .iter()
        .map(|(atom, value)| Some((atom.held().clone(), value.integer()?.clone())))
        .collect::<Option<Vec<_>>>();
    let Some(values) = values else {
        return Ok(false);
    };

    // Each variable at its value, as a literal of the carrier its binder is typed at.
    let mut solutions: Vec<(Free, Term)> = Vec::new();
    for (term, value) in &values {
        if let Subterm::Var(var) = &**term
            && let Some(free) = var.as_free()
            && let Some(literal) = literal(context, free, value)?
        {
            solutions.push((*free, literal));
        }
    }

    let mut given: Vec<(Term, &Integer)> = Vec::new();
    for (term, value) in &values {
        let closed = term.substitute(&solutions);
        // A character's code is a number a program gives it only where a character has it, and a byte's only where a byte counts it.
        let of_none = match &**term {
            Subterm::Intrinsic(Intrinsic::ByteToNat(_)) => byte_at(value).is_none(),
            _ => character_read(context, term).is_some() && character_at(value).is_none(),
        };
        if of_none || !any_value(term) {
            let reduced = reduce_with(context, &closed).probed()?;
            if reduced.as_ref().and_then(integer).as_ref() != Some(value) {
                return Ok(false);
            }
            continue;
        }
        let alone = matches!(&**term, Subterm::Var(_))
            || given
                .iter()
                .all(|(other, held)| *other != closed || *held == value);
        if !alone {
            return Ok(false);
        }
        given.push((closed, value));
    }

    Ok(true)
}

/// Whether a program may give `term` any value of its type, whatever it gives a term of another spelling: a local, a call or a field of one, the length of a list that is one, and the number of a byte that is one.
fn any_value(term: &Term) -> bool {
    match &**term {
        Subterm::Var(_) => true,
        Subterm::Apply(apply) => any_value(&apply.head),
        Subterm::Proj(proj) => any_value(&proj.head),
        Subterm::Intrinsic(Intrinsic::ListLen { list, .. }) => any_value(list),
        Subterm::Intrinsic(Intrinsic::ByteToNat(byte)) => any_value(byte),
        _ => false,
    }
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
