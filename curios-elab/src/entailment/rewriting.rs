//! A statement rewritten by the equations assumed beside it: where one side of an equation stands in the statement, the other is put in its place, and the proof of one form is carried to the other by the match a reader would write.
//!
//! ```text
//! ((side: Option(Nat), equal: Eq()(g(y), side), held: Holds(fits(g(y)))) -> Holds(fits(side)) => match equal | refl() => held end)(some(x), e, h)
//! ```
//!
//! **An equation is read one way, from the term it is recorded under to what it says that term is**, and a statement is rewritten until none applies or [`REWRITES`] have been made of it: an equation whose case holds what it matched would never end.
//!
//! **What stands nowhere in a statement as it is written is looked for in what each call of it computes to** ([`unfoldings`]): `valid(p)`, whose body matches on `p.age`, says nothing of `p.age` in the call.
//!
//! **A rewrite that does not check is not made.** A place whose type holds the term rewritten is stated of it alone, as the type of an argument after it may be, so the function that carries the proof is checked here and the statement left as it was where it is refused.

use {
    super::{converted, equation_of, global, stated},
    crate::{
        Context, Error, abstract_occurrences, children, is_prop, reduce_with, unfolded_with,
        zonk_solved_term_metas,
    },
    curios_analysis::another_case,
    curios_common::Plicity,
    curios_core::{Apply, Atom, Bound, Build, Free, Global, Subterm, Term, Variant, value_former},
    curios_surface::{Lowered, embed},
    std::collections::HashSet,
};

/// How many rewrites are made of one statement, over all it comes to.
pub const REWRITES: usize = 32;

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

/// A part of two values one constructor built: the place it stands at, and what stands there in the arm's case and in the value.
pub struct Part {
    pub place: usize,
    pub name: Term,
    pub part: Term,
}

/// A fact as it reads so far: what `proof` proves, and how many rewrites it has left.
#[derive(Clone)]
pub struct Stated {
    pub of: usize,
    pub statement: Term,
    pub proof: Term,
    pub left: usize,
    /// Whether its parts are facts of their own ([`Stated::parts`]), which say all it does.
    pub apart: bool,
}

impl Stated {
    /// The equation the fact has come to, its side as it reduces, or `None` where that side is a value or closed: a value put for another says nothing a statement is rewritten by.
    pub fn equation(&self, context: &mut Context) -> Result<Option<Equation>, Error> {
        let reduced = reduce_with(context, &self.statement)?;
        let family = Global::Authored(context.syntax().equality.family.qualifier());
        let Some([carrier, side, case]) = equation_of(family, &reduced) else {
            return Ok(None);
        };
        let side = reduce_with(context, side)?;
        if value_former(&side) || !side.has_local_free() {
            return Ok(None);
        }

        Ok(Some(Equation {
            of: self.of,
            carrier: carrier.clone(),
            computed: side.clone(),
            side,
            case: case.clone(),
            proof: self.proof.clone(),
        }))
    }

    /// The parts of the two values the fact equates that are not one as written, where one constructor built both: `w` and `n`, of `some(n)` and `some(w)`, what an arm names ahead of what it is, so that an equation of the two puts the value for the name. None of two proofs, which are one value whatever each was built from.
    pub fn parts(&self, context: &mut Context) -> Result<Vec<Part>, Error> {
        let Some([carrier, side, case]) = self.sides(context)? else {
            return Ok(Vec::new());
        };
        let (Subterm::Variant(side), Subterm::Variant(case)) = (&*side, &*case) else {
            return Ok(Vec::new());
        };
        if side.tag != case.tag || is_prop(context, &carrier)? {
            return Ok(Vec::new());
        }

        Ok(case
            .payload
            .iter()
            .zip(&side.payload)
            .enumerate()
            .filter(|(_, (name, part))| name != part)
            .map(|(place, (name, part))| Part {
                place,
                name: name.clone(),
                part: part.clone(),
            })
            .collect())
    }

    /// The type of the two values the fact equates and the constructed value the first of them is, or `None` where it is none.
    pub fn built(&self, context: &mut Context) -> Result<Option<(Term, Variant)>, Error> {
        Ok(self
            .sides(context)?
            .and_then(|[carrier, side, _]| match &*side {
                Subterm::Variant(side) => Some((carrier, side.clone())),
                _ => None,
            }))
    }

    /// The type of the two values the fact equates and the two, each as it reduces, or `None` where it is no equation.
    fn sides(&self, context: &mut Context) -> Result<Option<[Term; 3]>, Error> {
        let reduced = reduce_with(context, &self.statement)?;
        let family = Global::Authored(context.syntax().equality.family.qualifier());
        let Some([carrier, side, case]) = equation_of(family, &reduced) else {
            return Ok(None);
        };

        Ok(Some([
            carrier.clone(),
            reduce_with(context, side)?,
            reduce_with(context, case)?,
        ]))
    }

    /// A proof of `goal` where the fact equates two values of different cases, `none()` and `some(1)`: the match on its proof, which leaves no arm to write.
    pub fn refuting(&self, context: &mut Context, goal: &Term) -> Result<Option<Term>, Error> {
        let reduced = reduce_with(context, &self.statement)?;
        let family = Global::Authored(context.syntax().equality.family.qualifier());
        let Some([_, side, case]) = equation_of(family, &reduced) else {
            return Ok(None);
        };
        let (side, case) = (reduce_with(context, side)?, reduce_with(context, case)?);
        if !another_case(context, &side, &case, &[])? {
            return Ok(None);
        }
        let absurd = Lowered::induct_match_marked(
            family,
            embed(&self.proof),
            embed(goal),
            Vec::<(Atom, Vec<(Plicity, Free)>, Lowered)>::new(),
            None,
        );

        stated(context, &absurd)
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

/// `statement` rewritten by `equations`, but for those of the fact `own`, which it states, until none applies or none of `left` are, beside the rewrites made, in order. An equation whose rewrite did not check is not tried of the statement again.
pub fn rewritten(
    context: &mut Context,
    equations: &[Equation],
    own: Option<usize>,
    statement: &Term,
    carried: Carried,
    left: &mut usize,
) -> Result<(Term, Vec<Rewrite>), Error> {
    let mut statement = statement.clone();
    let mut made = Vec::new();
    let mut refused = HashSet::new();
    'made: while *left > 0 {
        for (by, equation) in equations.iter().enumerate() {
            if own == Some(equation.of) || refused.contains(&by) {
                continue;
            }
            let Some(met) = met_in(context, &statement, equation)? else {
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
            *left -= 1;
            continue 'made;
        }
        let untried = equations
            .iter()
            .enumerate()
            .filter(|(by, equation)| own != Some(equation.of) && !refused.contains(by))
            .map(|(_, equation)| equation)
            .collect::<Vec<_>>();
        match opened(context, &statement, &untried)? {
            Some(opened) => statement = opened,
            None => break,
        }
    }

    Ok((statement, made))
}

/// `statement` with a call it holds put for what it unfolds to, where the side of one of `equations` stands in that, or `None` where none does: `valid(p)`, whose body matches on `p.age`, says of `p.age` what a program that writes the match out would. The two are one by computing, so a proof of either is one of the other.
fn opened(
    context: &mut Context,
    statement: &Term,
    equations: &[&Equation],
) -> Result<Option<Term>, Error> {
    for (call, unfolded) in unfoldings(context, statement)? {
        for equation in equations {
            if met_in(context, &unfolded, equation)?.is_some() {
                let place = context.fresh(None);

                return Ok(Some(
                    abstract_occurrences(statement, &[(call, place)])
                        .substitute(&[(place, unfolded)]),
                ));
            }
        }
    }

    Ok(None)
}

/// Each call standing in `term`, under no binder of its own, beside what it computes to, past every call reduction keeps, where that is another term.
pub fn unfoldings(context: &mut Context, term: &Term) -> Result<Vec<(Term, Term)>, Error> {
    let mut read = HashSet::new();
    let mut pending = vec![term.clone()];
    let mut unfoldings = Vec::new();
    while let Some(part) = pending.pop() {
        if !read.insert(part.identity()) {
            continue;
        }
        pending.extend(children(&part));
        if part.reach() == 0 && called(&part).is_some() {
            let reduced = reduce_with(context, &part)?;
            let unfolded = unfolded_with(context, &reduced)?;
            if unfolded != part {
                unfoldings.push((part, unfolded));
            }
        }
    }

    Ok(unfoldings)
}

/// A term standing in `statement`, under no binder of its own, that the side of `equation` is: as it is written or as it computes, universe levels apart, or a call of the same function that converts with it.
fn met_in(
    context: &mut Context,
    statement: &Term,
    equation: &Equation,
) -> Result<Option<Term>, Error> {
    let sides = [&equation.side, &equation.computed].map(Term::hash_up_to_universes);
    let called = called(&equation.side);
    let mut read = HashSet::new();
    let mut pending = vec![statement.clone()];
    while let Some(term) = pending.pop() {
        if !read.insert(term.identity()) {
            continue;
        }
        if term.reach() == 0
            && (sides.contains(&term.hash_up_to_universes())
                || called.is_some()
                    && self::called(&term) == called
                    && converted(context, &term, &equation.side, statement)?)
        {
            return Ok(Some(term));
        }
        pending.extend(children(&term));
    }

    Ok(None)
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
        Global::Authored(context.syntax().equality.family.qualifier()),
        Lowered::free_var(&equal),
        result,
        [(
            Atom::from("refl"),
            Vec::<(Plicity, Free)>::new(),
            Lowered::free_var(&held),
        )],
        None,
    );
    let function = Lowered::func(
        [
            (place, embed(&equation.carrier)),
            (
                equal,
                Lowered::apply(family, [embed(met), Lowered::free_var(&place)]),
            ),
            (held, from),
        ],
        Lowered::let_(&answer, to, matched, Lowered::free_var(&answer)),
    );

    Ok(stated(context, &function)?.map(|function| zonk_solved_term_metas(context, &function)))
}
