//! A statement rewritten by the equations assumed beside it: where one side of an equation stands in the statement, the other is put in its place, and the proof of one form is carried to the other by the match a reader would write.
//!
//! ```text
//! ((side: Option(Nat), equal: Eq()(g(y), side), held: Holds(fits(g(y)))) -> Holds(fits(side)) => match equal | refl() => held end)(some(x), e, h)
//! ```
//!
//! **An equation is read one way, from the term it replaces to what it puts for it** ([`Stated::equation`]), an arm's from what it matched to its case, and a statement is rewritten until none applies or as many as [`Rewrites`] allows have been made of it. **A value that leads back to what it replaces is counted at each place it is put at**: `n`, equated with `f(n) + 1`, holds one `n` each time, and a `q` equated with `(f(q.0), q.1)` twice as many, so counted as one rewrite each it would be written out until nothing holds it.
//!
//! **What stands nowhere in a statement as it is written is looked for in what each call of it computes to** ([`unfolded_where`]): `valid(p)`, whose body matches on `p.age`, says nothing of `p.age` in the call. A match on an equation looks for its side in its goal by the same question.
//!
//! **A rewrite that does not check is not made.** A place whose type holds the term rewritten is stated of it alone, as the type of an argument after it may be, so the function that carries the proof is checked here and the statement left as it was where it is refused. A refusal of a statement that does make sense of any value is a mistake of what is written here, and is noted as one.

use {
    super::{
        converted, elaborates, equation_of, global, in_scope, judged, proved_as, submit,
        submit_inferred,
    },
    crate::{
        Context, Error, Mode, abstract_occurrences, children, is_prop, reduce_with, unfolded_with,
        zonk_solved_term_metas,
    },
    curios_common::{Plicity, recurse},
    curios_core::{
        Apply, Atom, Bound, Build, Cost, Free, Global, Intrinsic, Layer, Nat, Sequence, Subterm,
        Term, Traverse, Visit, value_former,
    },
    curios_rules::another_case,
    curios_surface::{Lowered, Spellable, Spelling, SyntaxRegistry, embed},
    curios_tracing::profile,
    std::{
        cmp::Ordering,
        collections::{HashMap, HashSet},
        rc::Rc,
    },
};

/// How many rewrites are made of one statement, over all it comes to.
const REWRITES: usize = 32;

/// The rewrites made of a statement, over all it came to.
#[derive(Clone)]
pub struct Rewrites {
    left: usize,
    /// The sides they replaced, each by its hash, universe levels apart, and at how many places it stood the last time.
    replaced: HashMap<u64, usize>,
    /// Whether one of those sides came back by way of what was put for it ([`leads_back`]).
    led_back: bool,
}

impl Rewrites {
    pub fn none() -> Self {
        Self {
            left: REWRITES,
            replaced: HashMap::new(),
            led_back: false,
        }
    }

    /// Those of a part of the statement, or `None` where none is left for it. Its taking is one of them where a side came back, and none otherwise.
    ///
    /// A part is smaller than the values it is of, and a value that is computed ends, so what both sides write is read to its end however long it is. A `t` that is `up(t)` by way of another fact never ends, and each rewrite writes out twice as much of it as the one before.
    pub fn of_a_part(&self) -> Option<Self> {
        let taken = usize::from(self.led_back);

        self.left.checked_sub(taken).map(|left| Self {
            left,
            ..self.clone()
        })
    }

    /// Those left once `equation`, one of `equations`, has replaced its side at `places` of the statement, or `None` where it asks for more than are left.
    ///
    /// It takes one, or one for each place where the side leads back to itself and stands at more than it was last replaced at. `n`, which is `f(n) + 1`, stands where it stood, and each time says more of what it is. A `q` that is `(f(q.0), q.1)` stands at twice as many each time, and thirty-two times would write the value out four thousand million times.
    fn once_replaced(
        &self,
        equations: &[Equation],
        equation: &Equation,
        places: usize,
    ) -> Option<Self> {
        let side = equation.side.hash_up_to_universes();
        let before = self.replaced.get(&side);
        let led_back = before.is_some() && leads_back(equations, side);
        let taken = match before {
            Some(before) if led_back && places > *before => places,
            _ => 1,
        };

        self.left.checked_sub(taken).map(|left| {
            let mut replaced = self.replaced.clone();
            replaced.insert(side, places);

            Self {
                left,
                replaced,
                led_back: self.led_back || led_back,
            }
        })
    }
}

/// An equation a statement is rewritten by: `side` is `case`, two terms of `carrier`, as `proof` shows.
pub struct Equation {
    /// The fact it is, or that was rewritten to it.
    pub of: usize,
    pub carrier: Term,
    pub side: Term,
    /// What the side computes to, which is what of it stands in what a call computes to.
    pub computed: Term,
    pub case: Term,
    pub proof: Term,
}

impl Equation {
    /// Whether `other` puts the same term for the same one.
    pub fn states(&self, other: &Equation) -> bool {
        self.side.hash_up_to_universes() == other.side.hash_up_to_universes()
            && self.case.hash_up_to_universes() == other.case.hash_up_to_universes()
    }
}

/// A part of two values built alike: a case's payload, a structure's field, a tuple's slot, or, of two runs, an element or what follows the elements. The place it stands at, and what stands there in the arm's case and in the value.
pub struct Part {
    pub place: usize,
    /// Of two runs, how many elements both begin with, what follows them standing at the place past the last. `None` of any other value.
    pub elements: Option<usize>,
    pub name: Term,
    pub part: Term,
}

/// A fact as it reads so far: what `proof` proves, and the rewrites that led to it.
#[derive(Clone)]
pub struct Stated {
    pub of: usize,
    pub statement: Term,
    pub proof: Term,
    pub rewrites: Rewrites,
    /// Whether its parts are facts of their own ([`Stated::parts`]), which say all it does.
    pub apart: bool,
}

impl Stated {
    /// The equation the fact has come to, in the one form an equation is read in: what is replaced on the left, and what replaces it on the right. `None` where it states none, or none a statement is rewritten by: of two proofs, which are one value, of two values, and of a term with itself.
    ///
    /// **Which side is replaced is a matter of the two sides alone** ([`turned`]), so an equation and the same one written the other way round are one. Where it is the right one, the proof is turned here by the symmetry of equality, once, and no reader after this asks which way round it is.
    pub fn equation(&self, context: &mut Context) -> Result<Option<Equation>, Error> {
        let reduced = reduce_with(context, &self.statement)?;
        let family = Global::Authored(context.syntax().equality.family.authored());
        let Some([carrier, left, right]) = equation_of(family, &reduced) else {
            return Ok(None);
        };
        if is_prop(context, carrier)? {
            return Ok(None);
        }
        let (from, to) = (reduce_with(context, left)?, reduce_with(context, right)?);
        let Some(turned) = turned(context, &from, &to) else {
            return Ok(None);
        };
        if !turned {
            return Ok(Some(Equation {
                of: self.of,
                carrier: carrier.clone(),
                side: left.clone(),
                computed: from,
                case: right.clone(),
                proof: self.proof.clone(),
            }));
        }
        let sym = context.syntax().equality.sym;
        if !in_scope(context, &[sym]) {
            return Ok(None);
        }
        let written = Lowered::apply(global(sym), [embed(&self.proof)]);

        Ok(submit_inferred(context, &written)?.map(|proof| Equation {
            of: self.of,
            carrier: carrier.clone(),
            side: right.clone(),
            computed: to,
            case: left.clone(),
            proof: zonk_solved_term_metas(context, &proof),
        }))
    }

    /// Whether the fact equates two values that are no proofs: what it says of them is told by its equation, by their parts, or by their being of two cases.
    pub fn equates_values(&self, context: &mut Context) -> Result<bool, Error> {
        Ok(match self.sides(context)? {
            Some([carrier, ..]) => !is_prop(context, &carrier)?,
            None => false,
        })
    }

    /// The parts of the two values the fact equates that are not one as written, where the two are built alike: `w` and `n`, of `some(n)` and `some(w)`, or of `[n]` and `[w, ..t]`, what an arm names ahead of what it is, so that an equation of the two puts the value for the name. None of two proofs, which are one value whatever each was built from.
    pub fn parts(&self, context: &mut Context) -> Result<Vec<Part>, Error> {
        let Some([carrier, side, case]) = self.sides(context)? else {
            return Ok(Vec::new());
        };
        let Some([held, names]) = held_alike(context, &side, &case)? else {
            return Ok(Vec::new());
        };
        if is_prop(context, &carrier)? {
            return Ok(Vec::new());
        }
        let elements = begun(&side).map(|_| names.len() - 1);

        Ok(names
            .into_iter()
            .zip(held)
            .enumerate()
            .filter(|(_, (name, part))| name != part)
            .map(|(place, (name, part))| Part {
                place,
                elements,
                name,
                part,
            })
            .collect())
    }

    /// The type of the two values the fact equates and the constructed value the first of them is, or `None` where it is none.
    pub fn built(&self, context: &mut Context) -> Result<Option<(Term, Term)>, Error> {
        Ok(self
            .sides(context)?
            .filter(|[_, side, _]| is_built(side))
            .map(|[carrier, side, _]| (carrier, side)))
    }

    /// The type of the two values the fact equates and the two, each as it reduces, or `None` where it is no equation.
    fn sides(&self, context: &mut Context) -> Result<Option<[Term; 3]>, Error> {
        let reduced = reduce_with(context, &self.statement)?;
        let family = Global::Authored(context.syntax().equality.family.authored());
        let Some([carrier, side, case]) = equation_of(family, &reduced) else {
            return Ok(None);
        };

        Ok(Some([
            carrier.clone(),
            reduce_with(context, side)?,
            reduce_with(context, case)?,
        ]))
    }

    /// A proof of `goal` where the fact puts a variable in its own value, `t` and `one(t)`: the match on its proof, which leaves no arm to write, the variable being a part of the value. Where it stands there otherwise, `t` and `one(g(t))`, the match has an arm and this answers `None`.
    pub fn coming_round(&self, context: &mut Context, goal: &Term) -> Result<Option<Term>, Error> {
        let Some([_, side, case]) = self.sides(context)? else {
            return Ok(None);
        };
        if !names_variable(&side, &case) && !names_variable(&case, &side) {
            return Ok(None);
        }

        proved_as(context, goal, self.absurd(context, goal))
    }

    /// A proof of `goal` where the fact equates two values of different cases, `none()` and `some(1)`: the match on its proof, which leaves no arm to write.
    pub fn refuting(&self, context: &mut Context, goal: &Term) -> Result<Option<Term>, Error> {
        let Some([_, side, case]) = self.sides(context)? else {
            return Ok(None);
        };
        if !another_case(context, &side, &case, &[])? {
            return Ok(None);
        }

        submit(context, &self.absurd(context, goal), goal)
    }

    /// The match on the fact's proof with no arm written, at `goal`.
    fn absurd(&self, context: &Context, goal: &Term) -> Lowered {
        Lowered::induct_match_marked(
            Global::Authored(context.syntax().equality.family.authored()),
            embed(&self.proof),
            embed(goal),
            Vec::<(Atom, Vec<(Plicity, Free)>, Lowered)>::new(),
            None,
        )
    }
}

/// Whether `value` is built of parts: a case, a structure's literal, a tuple, or a run that begins with an element.
fn is_built(value: &Term) -> bool {
    matches!(
        &**value,
        Subterm::Variant(_) | Subterm::Struct(_) | Subterm::Tuple(_)
    ) || begun(value).is_some()
}

/// What `this` and `that` hold place by place, where the two are built alike: two values of one case, two literals of one structure, two tuples, or two runs that each begin with an element, by every element both begin with and by what follows those ([`begun`]).
///
/// **Two runs are taken apart at once, a step spent for each element.** Element by element, what follows each would be a fact of its own that writes the rest of both, the square of their length. And a run may begin with as many elements as a literal counts, each made as it is read.
fn held_alike(
    context: &mut Context,
    this: &Term,
    that: &Term,
) -> Result<Option<[Vec<Term>; 2]>, Error> {
    Ok(match (&**this, &**that) {
        (Subterm::Variant(this), Subterm::Variant(that)) if this.tag == that.tag => {
            Some([this.payload.clone(), that.payload.clone()])
        }
        (Subterm::Struct(this), Subterm::Struct(that)) if this.name == that.name => {
            Some([this.fields.clone(), that.fields.clone()])
        }
        (Subterm::Tuple(this), Subterm::Tuple(that)) if this.fields.len() == that.fields.len() => {
            Some([this.fields.clone(), that.fields.clone()])
        }
        _ => {
            let mut held = [Vec::new(), Vec::new()];
            let mut rests = [this.clone(), that.clone()];
            while let [Some([one, after]), Some([other, beyond])] =
                [begun(&rests[0]), begun(&rests[1])]
            {
                context.spend(Cost::STEP).map_err(|error| {
                    Error::from_reduce(error, |refusal| {
                        Error::reduce_exhausted(this.clone(), refusal)
                    })
                })?;
                held[0].push(one);
                held[1].push(other);
                rests = [after, beyond];
            }
            if held[0].is_empty() {
                return Ok(None);
            }
            for (held, rest) in held.iter_mut().zip(rests) {
                held.push(rest);
            }

            Some(held)
        }
    })
}

/// The first element of `run`, a list or a `Bytes` known to begin with one, beside what follows it: `n` and `[]` of `[n]`, `w` and `t` of `[w, ..t]`.
fn begun(run: &Term) -> Option<[Term; 2]> {
    let Subterm::Intrinsic(intrinsic) = &**run else {
        return None;
    };
    let read = Sequence::of(intrinsic)?
        .carrier()
        .uncons(Subterm::Intrinsic(intrinsic.clone()));

    match read {
        Layer::Cons {
            head: Some(first),
            tail,
        } => Some([first, tail]),
        Layer::Cons { head: None, .. } | Layer::Empty | Layer::Stuck(_) => None,
    }
}

/// Whether `variable` is one, and `value` another term that names it.
fn names_variable(value: &Term, variable: &Term) -> bool {
    match &**variable {
        Subterm::Var(var) => var
            .as_free()
            .is_some_and(|name| value != variable && value.mentions_free(name)),
        _ => false,
    }
}

/// One rewrite: `met`, standing in a statement, put for `place` there, and the function that carries a proof along the equation, taking the case, the equation's proof and the proof carried.
pub struct Rewrite {
    pub by: usize,
    pub carry: Term,
}

impl Rewrite {
    /// `proof`, of the statement this rewrite carries a proof from, as one of the statement it carries it to.
    pub fn carried(&self, equations: &[Equation], proof: Term) -> Term {
        let by = &equations[self.by];

        Term::apply(
            self.carry.clone(),
            [by.case.clone(), by.proof.clone(), proof],
        )
    }
}

/// Which form of a statement a proof is carried from.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Carried {
    /// From the statement as it stood to the one rewritten: a hypothesis's proof.
    Onward,
    /// From the one rewritten to the statement as it stood: a bound's.
    Back,
}

/// `statement` rewritten by `equations`, but for those of the fact `own`, which it states, until none applies or none is left, beside the rewrites made, in order, which `rewrites` counts among those made of it before. An equation whose rewrite did not check is not tried of the statement again.
pub fn rewritten(
    context: &mut Context,
    equations: &[Equation],
    own: Option<usize>,
    statement: &Term,
    carried: Carried,
    rewrites: &mut Rewrites,
) -> Result<(Term, Vec<Rewrite>), Error> {
    let mut statement = statement.clone();
    let mut made = Vec::new();
    let mut refused = HashSet::new();
    while rewrites.left > 0 {
        let untried = equations
            .iter()
            .enumerate()
            .filter(|(by, equation)| own != Some(equation.of) && !refused.contains(by))
            .collect::<Vec<_>>();
        let standing = Standing::of(context, &statement)?;
        let Some((by, met)) = standing.first_met(context, &untried)? else {
            match opened(context, &standing, &untried)? {
                Some(opened) => statement = opened,
                None => break,
            }
            continue;
        };
        let equation = &equations[by];
        let Some(counted) = rewrites.once_replaced(equations, equation, places(&statement, &met))
        else {
            refused.insert(by);
            continue;
        };
        let place = context.fresh(None);
        let motive = abstract_occurrences(&statement, &[(met.clone(), place)]);
        let Some(carry) = carry(context, equation, &met, place, &motive, carried)? else {
            refused.insert(by);
            continue;
        };
        statement = motive.substitute(&[(place, equation.case.clone())]);
        made.push(Rewrite { by, carry });
        *rewrites = counted;
    }

    Ok((statement, made))
}

/// Whether what `equations` put for `side`, given by its hash, leads back to it: a case of one that replaces it holds it, or holds the side of another whose case does.
///
/// It is asked of the side and of no one equation: where `x` is `node(f(b))`, `b` is `c` and `f(c)` holds `x`, the first leads back only once the second has rewritten it, and stands beside what it came to.
fn leads_back(equations: &[Equation], side: u64) -> bool {
    let replaces = |equation: &Equation| equation.side.hash_up_to_universes() == side;
    let mut put = HashSet::new();
    let mut pending = Vec::new();
    for (place, equation) in equations.iter().enumerate() {
        if replaces(equation) {
            put.insert(place);
            pending.push(&equation.case);
        }
    }
    while let Some(case) = pending.pop() {
        for (place, equation) in equations.iter().enumerate() {
            if !holds(case, &equation.side) && !holds(case, &equation.computed) {
                continue;
            }
            if replaces(equation) {
                return true;
            }
            if put.insert(place) {
                pending.push(&equation.case);
            }
        }
    }

    false
}

/// `statement` with what each of `equations` puts in it, over all it comes to, and no proof carried: for asking whether two statements speak of one thing, never for proving either. A side is looked for as it is written and as it computes, and no call is opened or converted for it.
pub fn put_in(
    context: &mut Context,
    equations: &[Equation],
    statement: &Term,
) -> Result<Term, Error> {
    let mut statement = statement.clone();
    if equations.is_empty() {
        return Ok(statement);
    }
    let mut rewrites = Rewrites::none();
    let mut refused = HashSet::new();
    while rewrites.left > 0 {
        let standing = Standing::of(context, &statement)?;
        let untried = equations
            .iter()
            .enumerate()
            .filter(|(by, _)| !refused.contains(by));
        let Some((by, met)) = standing.written(untried) else {
            break;
        };
        let Some(counted) =
            rewrites.once_replaced(equations, &equations[by], places(&statement, &met))
        else {
            refused.insert(by);
            continue;
        };
        let place = context.fresh(None);
        statement = abstract_occurrences(&statement, &[(met, place)])
            .substitute(&[(place, equations[by].case.clone())]);
        rewrites = counted;
    }

    Ok(statement)
}

/// The statement `standing` reads, with the first call it holds that the side of one of `equations` stands in once unfolded put for what it unfolds to, or `None` where there is none ([`unfolded_where`]): `valid(p)`, whose body matches on `p.age`, says of `p.age` what a program that writes the match out would. One at a time: a recursion's call may come to several more of its own, each holding the side again, and [`REWRITES`] ends what is rewritten and not what is unfolded.
fn opened(
    context: &mut Context,
    standing: &Standing,
    equations: &[(usize, &Equation)],
) -> Result<Option<Term>, Error> {
    let mut met = false;

    unfolded_where(context, &standing.statement, |context, call| {
        if met || !standing.calls.contains(call) {
            return Ok(None);
        }
        let Some(unfolded) = unfolding(context, call)? else {
            return Ok(None);
        };
        met = Standing::of(context, &unfolded)?
            .first_met(context, equations)?
            .is_some();

        Ok(met.then_some(unfolded))
    })
}

/// `term` with each call it holds put for what `opened` answers of it, asked once of each, or `None` where that is nothing of any. What it answers is what the call computes to ([`unfolding`]), so the two are one by computing: what is of one type is of the other, and a proof of either is one of the other. What is put for a call is not looked into: a recursion that goes on beside what is sought would be unfolded for ever.
pub fn unfolded_where(
    context: &mut Context,
    term: &Term,
    mut opened: impl FnMut(&mut Context, &Term) -> Result<Option<Term>, Error>,
) -> Result<Option<Term>, Error> {
    let mut asked = HashSet::new();
    let mut places = Vec::<(Term, Free)>::new();
    let mut put = Vec::new();
    for call in calls(term) {
        if !asked.insert(call.clone()) {
            continue;
        }
        if let Some(unfolded) = opened(context, &call)? {
            let place = context.fresh(None);
            places.push((call, place));
            put.push((place, unfolded));
        }
    }

    Ok((!places.is_empty()).then(|| abstract_occurrences(term, &places).substitute(&put)))
}

/// Whether `side`, one of an equation's, is a value or closed. Put for another it says nothing a term is rewritten by, and what a call computes to may hold it whatever the call is handed: `Holds(b)` is `Eq()(b, true)`.
pub fn value_or_closed(side: &Term) -> bool {
    value_former(side) || !side.has_local_free()
}

/// Whether a call that names a local stands in `term`, under no binder of its own: one that may compute to a term holding a side that names one.
pub fn holds_a_call(term: &Term) -> bool {
    calls(term).iter().any(Term::has_local_free)
}

/// Each call standing in `term`, beside what it computes to, where that is another term ([`unfolding`]).
pub fn unfoldings(context: &mut Context, term: &Term) -> Result<Vec<(Term, Term)>, Error> {
    let mut unfoldings = Vec::new();
    for call in calls(term) {
        if let Some(unfolded) = unfolding(context, &call)? {
            unfoldings.push((call, unfolded));
        }
    }

    Ok(unfoldings)
}

/// Each call standing in `term`, under no binder of its own, ahead of the ones it holds.
pub fn calls(term: &Term) -> Vec<Term> {
    let mut read = HashSet::new();
    let mut pending = vec![term.clone()];
    let mut calls = Vec::new();
    while let Some(part) = pending.pop() {
        if !read.insert(part.identity()) {
            continue;
        }
        pending.extend(children(&part));
        if part.reach() == 0 && called(&part).is_some() {
            calls.push(part);
        }
    }

    calls
}

/// What `call` computes to, past every call reduction keeps, or `None` where that is `call`.
pub fn unfolding(context: &mut Context, call: &Term) -> Result<Option<Term>, Error> {
    let reduced = reduce_with(context, call)?;
    let unfolded = unfolded_with(context, &reduced)?;

    Ok((unfolded != *call).then_some(unfolded))
}

/// What stands in a statement under no binder of its own, but for the proof an operation holds of its bound: each term by its form, universe levels apart, and the calls among them.
struct Standing {
    statement: Term,
    forms: HashMap<u64, Term>,
    calls: Vec<Term>,
}

impl Standing {
    /// `statement` read once for every equation it is asked about, each node charged.
    fn of(context: &mut Context, statement: &Term) -> Result<Self, Error> {
        let mut standing = Self {
            statement: statement.clone(),
            forms: HashMap::new(),
            calls: Vec::new(),
        };
        let mut read = HashSet::new();
        let mut pending = vec![statement.clone()];
        while let Some(term) = pending.pop() {
            if !read.insert(term.identity()) {
                continue;
            }
            context.spend(Cost::STEP).map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::reduce_exhausted(statement.clone(), refusal)
                })
            })?;
            // The proof an operation holds of its bound is one value however it is written: rewritten, it would say nothing more, and the operation would hold a proof of another bound than its own.
            let proof = match &*term {
                Subterm::Intrinsic(operation) => operation.bound().map(Term::identity),
                _ => None,
            };
            pending.extend(
                children(&term)
                    .into_iter()
                    .filter(|part| Some(part.identity()) != proof),
            );
            if term.reach() == 0 {
                standing
                    .forms
                    .entry(term.hash_up_to_universes())
                    .or_insert_with(|| term.clone());
                if called(&term).is_some() {
                    standing.calls.push(term);
                }
            }
        }

        Ok(standing)
    }

    /// The first of `equations` whose side stands in the statement as it is written or as it computes, by its place, and what stands there.
    fn written<'e>(
        &self,
        equations: impl IntoIterator<Item = (usize, &'e Equation)>,
    ) -> Option<(usize, Term)> {
        equations.into_iter().find_map(|(by, equation)| {
            [&equation.side, &equation.computed]
                .into_iter()
                .find_map(|side| self.forms.get(&side.hash_up_to_universes()))
                .map(|met| (by, met.clone()))
        })
    }

    /// The first of `equations` whose side stands in the statement, by its place, and what stands there: the side as it is written or as it computes, or, where no equation's does, a call of the same function that converts with one. Conversion is asked of every call beside every side, so it is asked last, and once of a side two equations share.
    fn first_met(
        &self,
        context: &mut Context,
        equations: &[(usize, &Equation)],
    ) -> Result<Option<(usize, Term)>, Error> {
        let written = self.written(equations.iter().copied());
        if written.is_some() {
            return Ok(written);
        }
        let mut asked = HashSet::new();
        for (by, equation) in equations {
            let side = called(&equation.side);
            if side.is_none() || !asked.insert(equation.side.hash_up_to_universes()) {
                continue;
            }
            for call in &self.calls {
                if called(call) == side
                    && converted(context, call, &equation.side, &self.statement)?
                {
                    return Ok(Some((*by, call.clone())));
                }
            }
        }

        Ok(None)
    }
}

/// The facts `equations` are of, each behind those whose side stands in what its own puts. Rewritten in that order, each meets the others at what they have come to, so a chain is followed one link a fact whichever way round it is written.
pub fn settled_first(context: &mut Context, equations: &[Equation]) -> Result<Vec<usize>, Error> {
    fn place(at: usize, leads: &[Vec<usize>], met: &mut HashSet<usize>, placed: &mut Vec<usize>) {
        if met.insert(at) {
            for &next in &leads[at] {
                recurse(|| place(next, leads, met, placed));
            }
            placed.push(at);
        }
    }

    let mut leads = Vec::with_capacity(equations.len());
    for equation in equations {
        let case = Standing::of(context, &equation.case)?;
        leads.push(
            equations
                .iter()
                .enumerate()
                .filter(|(_, other)| {
                    other.of != equation.of
                        && case.forms.contains_key(&other.side.hash_up_to_universes())
                })
                .map(|(at, _)| at)
                .collect::<Vec<_>>(),
        );
    }
    let (mut met, mut placed) = (HashSet::new(), Vec::new());
    for at in 0..equations.len() {
        place(at, &leads, &mut met, &mut placed);
    }

    Ok(placed.into_iter().map(|at| equations[at].of).collect())
}

/// Whether an equation of `left` and `right`, each as it computes, is read with `right` the side replaced, or `None` where neither is.
///
/// A value replaces and is never replaced, and what names no local is as good as one. Of two others the one that holds the other is replaced, since the rewrite would lead back to itself the other way round, and where neither does the one that comes after ([`order`]). Two it tells nothing between are no equation to rewrite by: read as each is written, two such equations would undo each other.
fn turned(context: &Context, left: &Term, right: &Term) -> Option<bool> {
    match (value_or_closed(left), value_or_closed(right)) {
        (true, true) => None,
        (true, false) => Some(true),
        (false, true) => Some(false),
        (false, false) => match (holds(left, right), holds(right, left)) {
            (true, true) => None,
            (true, false) => Some(false),
            (false, true) => Some(true),
            (false, false) => match order(left, right, &context.syntax()) {
                Ordering::Less => Some(true),
                Ordering::Equal => None,
                Ordering::Greater => Some(false),
            },
        },
    }
}

/// Which of two terms comes after the other: the larger, of two as large the one that does at the first place they differ, and of two names there the local bound later or the declaration later in the alphabet. Where the two there differ in no part, as `n + k` and `n * k` do, it is the one Curios/Core writes later in the alphabet ([`node_text`]).
///
/// The order of Knuth and Bendix, over terms with no variable to put anything for: a local is a name here.
///
/// **It is read off what a program writes**, never off how a term is held or numbered beyond that, so an edit elsewhere turns no equation round; and what stands around two terms keeps it, `f(a)` coming after `f(b)` where `a` does after `b`, so two equations do not rewrite a statement back and forth. Two that differ in nothing it reads it tells nothing between.
///
/// **A pair of nodes is read once.** The first difference ends the walk, so a pair it comes to again is one that told nothing. Without it, two graphs that differ in nothing the order reads would be walked as the trees they stand for.
fn order(this: &Term, that: &Term, syntax: &SyntaxRegistry) -> Ordering {
    fn ordered(
        this: &Term,
        that: &Term,
        syntax: &SyntaxRegistry,
        sizes: &mut HashMap<usize, u64>,
        read: &mut HashSet<(usize, usize)>,
    ) -> Ordering {
        if !read.insert((this.identity(), that.identity())) {
            return Ordering::Equal;
        }
        let [mine, theirs] = [this, that].map(|term| size(term, sizes));
        if mine != theirs {
            return mine.cmp(&theirs);
        }
        match (&**this, &**that) {
            (Subterm::Var(this), Subterm::Var(that)) => {
                return this
                    .as_free()
                    .cmp(&that.as_free())
                    .then_with(|| this.as_bound().cmp(&that.as_bound()));
            }
            (Subterm::Instance(this), Subterm::Instance(that)) => return this.name.cmp(&that.name),
            _ => {}
        }
        let (mine, theirs) = (children(this), children(that));
        for (this, that) in mine.iter().zip(&theirs) {
            if this.hash_up_to_universes() == that.hash_up_to_universes() {
                continue;
            }
            let order = recurse(|| ordered(this, that, syntax, sizes, read));
            if order.is_ne() {
                return order;
            }
        }

        mine.len()
            .cmp(&theirs.len())
            .then_with(|| match (&**this, &**that) {
                (Subterm::Proj(this), Subterm::Proj(that)) => {
                    this.field.slot().cmp(&that.field.slot())
                }
                (Subterm::Variant(this), Subterm::Variant(that)) => {
                    this.tag.as_string().cmp(&that.tag.as_string())
                }
                (Subterm::Intrinsic(this), Subterm::Intrinsic(that)) => match (this, that) {
                    (Intrinsic::Bool(this), Intrinsic::Bool(that)) => this.cmp(that),
                    (Intrinsic::Byte(this), Intrinsic::Byte(that)) => this.cmp(that),
                    (Intrinsic::Int(this), Intrinsic::Int(that)) => this.cmp(that),
                    // By their bits, which tell every two apart, as no comparison of floats does.
                    (Intrinsic::Flt(this), Intrinsic::Flt(that)) => {
                        this.to_bits().cmp(&that.to_bits())
                    }
                    (Intrinsic::Bytes(this), Intrinsic::Bytes(that)) => this.cmp(that),
                    (Intrinsic::Nat(Nat::Succ(this, _)), Intrinsic::Nat(Nat::Succ(that, _))) => {
                        this.cmp(that)
                    }
                    _ => Ordering::Equal,
                },
                _ => Ordering::Equal,
            })
            .then_with(|| node_text(this, syntax).cmp(&node_text(that, syntax)))
    }

    ordered(this, that, syntax, &mut HashMap::new(), &mut HashSet::new())
}

/// The node `term` is, as Curios/Core writes it with one word for each of its parts: which operation it is, whose type, or what a match asks for. The parts are left out because a part two places share would be written twice, and what they are is read before this.
fn node_text(term: &Term, syntax: &SyntaxRegistry) -> String {
    let node: Subterm = (**term).traverse(&mut Visit::rewriting(Box::new(|_, _| {
        Some(Term::type_ground())
    })));

    Term::from(node)
        .spelled(&Rc::new(Spelling::core_text(syntax)))
        .to_string()
}

/// How many nodes `term` is written with, each counted where it stands: a node two places share is written twice. `known` keeps what each came to, by its identity, so a node is counted once.
pub fn size(term: &Term, known: &mut HashMap<usize, u64>) -> u64 {
    if let Some(size) = known.get(&term.identity()) {
        return *size;
    }
    let counted = children(term).iter().fold(1, |counted: u64, child| {
        counted.saturating_add(recurse(|| size(child, known)))
    });
    known.insert(term.identity(), counted);

    counted
}

/// At how many places `part` stands in `term` as it is written, universe levels apart: one that two places share stands at both.
pub fn places(term: &Term, part: &Term) -> usize {
    fn counted(term: &Term, wanted: u64, known: &mut HashMap<usize, usize>) -> usize {
        if term.hash_up_to_universes() == wanted {
            return 1;
        }
        if let Some(counted) = known.get(&term.identity()) {
            return *counted;
        }
        let places = children(term).iter().fold(0, |places: usize, child| {
            places.saturating_add(recurse(|| counted(child, wanted, known)))
        });
        known.insert(term.identity(), places);

        places
    }

    counted(term, part.hash_up_to_universes(), &mut HashMap::new())
}

/// Whether `part` stands in `term` as it is written, universe levels apart.
pub fn holds(term: &Term, part: &Term) -> bool {
    let wanted = part.hash_up_to_universes();
    let mut read = HashSet::new();
    let mut pending = vec![term.clone()];
    while let Some(term) = pending.pop() {
        if term.hash_up_to_universes() == wanted {
            return true;
        }
        if read.insert(term.identity()) {
            pending.extend(children(&term));
        }
    }

    false
}

/// What `term` calls and with how many arguments, universe levels apart, where it is a call.
fn called(term: &Term) -> Option<(u64, usize)> {
    match &**term {
        Subterm::Apply(Apply { head, arguments }) => {
            Some((head.hash_up_to_universes(), arguments.len()))
        }
        _ => None,
    }
}

/// The function that carries a proof of `motive`, a statement over `place`, between `met` and the case of `equation`, or `None` where it does not check.
fn carry(
    context: &mut Context,
    equation: &Equation,
    met: &Term,
    place: Free,
    motive: &Term,
    carried: Carried,
) -> Result<Option<Term>, Error> {
    profile!("entailment::carry");
    let [equal, held, answer] = [(); 3].map(|()| context.fresh(None));
    let family = Lowered::apply_marked(
        global(context.syntax().equality.family),
        [(Plicity::Implicit, embed(&equation.carrier))],
    );
    let stood = embed(&motive.substitute(&[(place, met.clone())]));
    let (from, to) = match carried {
        Carried::Onward => (stood, embed(motive)),
        Carried::Back => (embed(motive), stood),
    };
    let result = Lowered::hole(context.mint_metavar());
    let matched = Lowered::induct_match_marked(
        Global::Authored(context.syntax().equality.family.authored()),
        Lowered::free_var(&equal),
        result,
        [(
            Atom::from("refl"),
            Vec::<(Plicity, Free)>::new(),
            Lowered::free_var(&held),
        )],
        None,
    );
    let equated = Lowered::apply(family, [embed(met), Lowered::free_var(&place)]);
    let function = Lowered::func(
        [
            (place, embed(&equation.carrier)),
            (equal, equated.clone()),
            (held, from),
        ],
        Lowered::let_(&answer, to, matched, Lowered::free_var(&answer)),
    );

    Ok(match judged(context, &function, Mode::Infer)? {
        Ok(function) => Some(zonk_solved_term_metas(context, &function)),
        Err(checked) => {
            // Whether the statement says anything of a value other than `met`, and `met` anything where the function stands, is a question, and no is an answer: one that matches on a value whose own type names `met` does not, nor does a `met` met in an arm that holds a proof only that arm gives. Where both do, the function is this module's mistake.
            let over = Lowered::func(
                [(place, embed(&equation.carrier)), (equal, equated)],
                embed(motive),
            );
            if elaborates(context, &over)? {
                context.note_unchecked(checked);
            }

            None
        }
    })
}
