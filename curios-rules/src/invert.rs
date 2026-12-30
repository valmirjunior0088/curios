//! *Inversion*. A case of an inductive match is specialized by the most-general solution of its index equations, `actual indices ~ case targets`, the Goguen–McBride–McKinna step: the solution pins a case's binders to the values they are forced to take (`m + 1 ~ n + 1` pins `m := n`), refines the outer variables the scrutinee's indices name (`n + 1 ~ 1` refines `n := 0`), or proves the case unreachable outright (`0` against `n + 1`) — which is what lets the arm be omitted, checker-verified, with no `impossible` keyword.
//!
//! # One problem, one rule set
//!
//! The equations are solved as one problem, in order, over one set of flexible variables, one for each index, its two sides the scrutinee's and the case's:
//!
//! - **Deletion.** An equation whose sides are one value however their variables come out is removed ([`compared`]): one term on both sides, and two values built alike of parts that are, two inhabitants of a proposition among them, at which inversion decides nothing.
//! - **Solution.** A flexible variable on one side is solved to the other where the equation is homogeneous, no equation its type names standing ([`Unifier::homogeneous`]), the variable is not among the locals that side reaches through what is in force ([`Unifier::reaches`]), and the value fits it ([`fits_its_variable`]). Where both sides are flexible variables the scrutinee's is refined to the case's, and the case's is solved instead where that does not fit. Every equation after a solution, and every solution before it, is read through it.
//! - **Conflict.** Two values never one, by how they are built: constructors of a relevant family under different tags, two literals that differ, or such a pair at one place beneath what both are built alike by. No value reaches the case.
//! - **Anything else stands**, without taking its siblings with it: it specializes nothing, and keeps the arm mandatory. No equation is read twice but to compare two values: one that stands may hold two that a later solution tells apart, so each is compared once more at the end, through every solution.
//!
//! **A value met inside itself stands like any other.** That no finite value is its own proper part is a theorem, which a program proves of a family by its `size`; numbers and words have theirs in their successors and lengths, which the elaborator's prover reads.
//!
//! Two values built alike whose parts are neither one nor apart say an equation for each part, and nothing here reads one: the elaborator writes it, at the arm's head, as a match on an equation (`curios-elab/src/elaborate/match_/steps.rs`).
//!
//! Each equation names the ones before it that its index's type names ([`named_before`]): its two sides are at one type only once none of those stands, the condition a solution waits on.
//!
//! **Two operations are taken apart by their constructors and by no law.** Two literals are one or two, nought is no successor, two successors share the ones both have, and two words are read by the elements they open with (`curios_core::peel_intrinsic`, `peel_sequence`). `m + k ~ n + k` is undecided, though the two sums are one where `m` and `n` are: a case that needs it is matched at a variable index, beside an equation its author proves.
//!
//! Each side is read as the arm's typing reads it, by its checker's judgment reduction ([`Judge::force_asking`]): an index that is a guard in force up to conversion is read as the guard's case value, as the arm's typing reads it. The rules themselves ask conversion nothing: a pair the reading leaves that conversion alone holds equal is undecided, which neither specializes nor excuses anything, and two forms the walk tells apart are never convertible.
//!
//! # Shared, not duplicated
//!
//! Both checkers run *this* unifier. It is a total function of finished terms, and it runs post-zonk on both sides, each handing the indices as the certifier reads them, so a second implementation would be a second run of the same function on the same input rather than a second opinion. They share its composition too: [`solve_indices`] is the one substitution an arm is specialized by, so what the arm learns about its indices is computed by one function whichever checker asks. What each side supplies for itself is its judgment's reduction, its refinements in force, a judgment of sorts and the type a lookup reads, through [`Judge`] — see that module for the line, and for the concession borrowing a judgment represents.

#[cfg(test)]
mod tests;

use {
    crate::{Driver, Judge, locals_beneath},
    curios_common::Keyed,
    curios_core::{
        Build, Cost, Deduction, Enter, Entry, Field, Free, Func, FuncType, Global, Match, Names,
        Peeled, Proj, Subterm, Telescope, Term, peel_intrinsic, peel_sequence,
    },
    curios_tracing::profile,
    std::{
        collections::{BTreeSet, HashSet},
        mem,
    },
};

/// The payload binders an index target set *determines* — the singleton rung's side condition, shared by both checkers exactly as the unifier below is: a total function of the targets alone, so a second copy would be a second run rather than a second opinion.
///
/// A binder is determined when matching a value against the target recovers it, which holds when the target *is* the binder and in no other case.
///
/// It does **not** hold for a binder under anything else. `blur(a)` is an arbitrary function of `a`: knowing its value recovers nothing, since `blur` need not be injective and in the case that motivated this rule is the constant zero. Reading occurrence as determination — asking only whether `a` appears anywhere in the target — is the mistake, and it is the difference between a singleton and a proposition with a payload a program can read.
///
/// A constructor application reads like it should qualify, since constructors are injective, and this walk deliberately does not descend into one. At a `Prop`-sorted family that would be unsound, since irrelevance denies precisely the injectivity it assumes — `mk(a : Nat) : (Tag/t(a))` would report `a` as recovered although `Tag/t(0)` and `Tag/t(7)` are the same value, which is a payload a program can read out of a proposition and from there a closed inhabitant of `False`. And an elaborated target is stored as an application of the constructor's *function wrapper*, never as a saturated variant, so a descent into variants would reach nothing. Descending needs the sort condition *and* targets normalized to variant form; without both, not descending is the stricter guard.
///
/// Total by construction: a target this cannot decompose contributes nothing, so a shape nobody anticipated yields *fewer* determined binders and a stricter guard, never a looser one.
///
/// Each binder is answered with the first index position that pins it, because that is where a value of the family carries it. Both large-elimination guards ask only *whether* a binder is pinned; erasure asks *where*, since a `Prop` family's constructor is deleted and a pinned payload survives only as the scrutinee's index at that position.
pub fn pinned_by_targets(targets: &[Term]) -> Pinned {
    let mut pinned: Vec<(Free, usize)> = Vec::new();
    for (position, target) in targets.iter().enumerate() {
        // Anything but a bare binder — an application, a constructor's included, as well as a projection, an intrinsic, or a stuck match — determines nothing.
        if let Subterm::Var(var) = &**target
            && let Some(binder) = var.as_free()
            && !pinned.iter().any(|(pinned, _)| pinned == binder)
        {
            pinned.push((*binder, position));
        }
    }
    Pinned(pinned)
}

/// The payload binders [`pinned_by_targets`] found determined, each at the first index position whose target it is.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Pinned(Vec<(Free, usize)>);

impl Pinned {
    /// Whether the targets determine `binder`.
    pub fn contains(&self, binder: &Free) -> bool {
        self.position(binder).is_some()
    }

    /// The index position a value of the family carries `binder` at, when the targets determine it.
    pub fn position(&self, binder: &Free) -> Option<usize> {
        self.0
            .iter()
            .find(|(pinned, _)| pinned == binder)
            .map(|(_, position)| *position)
    }
}

/// Whether the targets determine every one of `binders`: the one shape of a proposition's constructor a match may take apart into data, since a value of the family then holds nothing its indices do not state. A payload that is itself a proof is no exception: the arm would be handed the proof the match was given, and a match that hands its proof on has read it.
pub fn wholly_pinned(binders: &[Free], targets: &[Term]) -> bool {
    let pinned = pinned_by_targets(targets);

    binders.iter().all(|binder| pinned.contains(binder))
}

/// What a scrutinee's indices `actuals` state of a wholly pinned constructor: its payload, each of `binders` read off the first index position that pins it, and the indices of the instance it builds at that payload. A match on such a proposition puts that instance beside the scrutinee's, by its checker's conversion: where the two are one the proof can be no other value, and the match is its arm at that payload with the proof unreduced. `None` where a target pins some binder at no position.
pub fn pinned_instance(
    binders: &[Free],
    targets: &[Term],
    actuals: &[Term],
) -> Option<(Vec<Term>, Vec<Term>)> {
    let pinned = pinned_by_targets(targets);
    let read = binders
        .iter()
        .map(|binder| Some((*binder, actuals.get(pinned.position(binder)?)?.clone())))
        .collect::<Option<Vec<_>>>()?;
    let built = targets
        .iter()
        .map(|target| target.substitute(&read))
        .collect();

    Some((read.into_iter().map(|(_, value)| value).collect(), built))
}

/// The outcome of inversion: the solution of a case's index equations, or a definite clash that makes the case unreachable.
pub enum Invert {
    /// The equations' most-general solution.
    Solved(Solved),
    Impossible,
}

/// The flexible variables the index equations of a case solved.
#[derive(Debug, Default)]
pub struct Solved {
    /// Each variable with its value, as one idempotent substitution, a value being its side of the equation as it reduces.
    pub solutions: Vec<(Free, Term)>,
    /// The side each was read off, in their order, as the index was written: what a checker types in the solution's place.
    pub written: Vec<Term>,
}

/// Open a constructor's instantiated telescope with `vars` and read the index targets it terminates in.
pub fn case_target_indices(telescope: Telescope<Vec<Term>>, vars: &[Term]) -> Vec<Term> {
    match telescope.open_params(vars) {
        Telescope::Done(targets) => *targets,
        Telescope::Cons(..) => unreachable!("telescope arity matches the binder count"),
    }
}

/// The unifier: `actuals ~ targets`, one equation per index position, solved as one problem over the flexible variables `flex` by the rules the module states. A solution of a case's binders alone, which a constructor a goal admits (`suggest`) and a value's case (`another_case`) ask for, takes the binders as `flex`; an arm is specialized by [`solve_indices`], which adds the outer variables.
///
/// `indices` is the family's index telescope at the scrutinee's parameters, what the equations are read at: an equation whose type names an earlier one solves nothing while that one stands. `None` where the caller holds no telescope, each equation then read as naming every one before it.
pub fn invert_indices<J: Judge>(
    judge: &mut J,
    indices: Option<&Telescope<()>>,
    actuals: &[Term],
    targets: &[Term],
    flex: &[Free],
) -> Result<Invert, J::Error> {
    profile!("invert_indices");
    let named = match indices {
        Some(indices) => named_before(judge, indices),
        None => (0..actuals.len())
            .map(|position| (0..position).collect())
            .collect(),
    };
    let equations = actuals
        .iter()
        .zip(targets)
        .zip(named)
        .map(|((actual, target), names)| Equation {
            actual: actual.clone(),
            target: target.clone(),
            names,
            stands: true,
        })
        .collect();

    Unifier::new(&*judge, flex, equations).solve(judge)
}

/// The most-general solution of `actuals ~ targets` for one case, as one idempotent substitution, each equation read at `indices`, the family's index telescope at the scrutinee's parameters: what an arm is specialized by, computed here so both checkers compute it by one function.
///
/// The flexible variables are the case's `binders` and the outer variables, the locals the actual indices name (`locals_beneath`), never a top-level name, whose meaning no case can refine: a local carrying a definition contributes the locals its definition names instead, which is what the index mentions read by value. Each checker hands the indices as the certifier reads them, so the outer variables are one set of locals to both.
///
/// `Impossible` where the equations definitely clash, which makes the case unreachable.
pub fn solve_indices<J: Judge>(
    judge: &mut J,
    indices: &Telescope<()>,
    actuals: &[Term],
    targets: &[Term],
    binders: &[Free],
) -> Result<Invert, J::Error> {
    let mut flex = binders.to_vec();
    for local in locals_beneath(judge, actuals) {
        if !flex.contains(&local) {
            flex.push(local);
        }
    }

    invert_indices(judge, Some(indices), actuals, targets, &flex)
}

/// Whether `value` may stand for the variable `name` everywhere `name` stands, held to the variable's own type ([`fits_its_type`]). A solution both checkers apply alike, the elaborator through its store and the certifier by binding, is one whose value has the variable's own type, which depends on nothing about where the variable was bound; one left out keeps the variable as it stands, an answer both read alike. A variable the judge holds no type for is solved to nothing: every caller opens a case with its binders assumed, and where one did not, whether the value fits the variable's type is a question nothing answers.
fn fits_its_variable<J: Judge>(judge: &mut J, name: &Free, value: &Term) -> Result<bool, J::Error> {
    let Some(type_) = judge.assumption(name).cloned() else {
        return Ok(false);
    };

    Ok(fits_its_type(judge, &type_, value)? != Some(false))
}

/// Whether `value` has `type_`, the type a variable it would be solved for is declared at, where the equation's own type does not say so. The equation is homogeneous, its two sides at one type, and the variable is checked at that type by subsumption, so its own type may sit below it, while the value is typed at it. Subsumption holds a sort below another by its level, and a function type below another by its answer (`documentation/design/theory/subsumption-is-a-relation-not-a-traversal-order.md`), so: where `type_` is a sort, the value is a type whose own sort `type_` may not hold, and it fits only where the judge holds it below; where `type_` is a function type, the value is applied to its parameters, assumed beneath it ([`Judge::under_parameters`]), and fits where what it answers fits the type's answer there. Any other type is the equation's by conversion, which the value inhabits.
///
/// `None` where `type_` is neither a sort nor a function's into one: such a variable is at the equation's own type, and nothing is asked of its value here.
pub fn fits_its_type<J: Judge>(
    judge: &mut J,
    type_: &Term,
    value: &Term,
) -> Result<Option<bool>, J::Error> {
    let forced = judge.force(type_)?;

    match &*forced {
        Subterm::Sort(_) => judge.sort_below(value, &forced).map(Some),
        Subterm::FuncType(FuncType { telescope }) => {
            judge.under_parameters(telescope, |judge, arguments, answer| {
                // The answer as the value writes it: a lambda's own body, unreduced.
                let applied = match &**value {
                    Subterm::Func(Func { telescope }) if telescope.len() == arguments.len() => {
                        let refs = arguments
                            .iter()
                            .map(|argument| &argument.term)
                            .collect::<Vec<_>>();
                        telescope.open(&refs)
                    }
                    _ => Term::apply_marked(
                        value.clone(),
                        arguments
                            .into_iter()
                            .map(|argument| (argument.plicity, argument.term)),
                    ),
                };

                // A type may be its own function's answer, where a solution leads back to its variable ([`Unifier::reaches`]).
                judge.level(&answer, |judge| fits_its_type(judge, &answer, &applied))
            })
        }
        _ => Ok(None),
    }
}

/// For each entry of `telescope`, the positions of the entries before it that its type names, read off the telescope opened at fresh binders, so an entry naming none reads none whatever its type comes to.
fn named_before<D: Driver>(driver: &mut D, telescope: &Telescope<()>) -> Vec<Vec<usize>> {
    let mut cursor = telescope.cursor();
    let mut binders = Vec::<Free>::new();
    let mut named = Vec::new();
    while let Some(Entry { hint, domain, .. }) = cursor.entry() {
        named.push(
            binders
                .iter()
                .enumerate()
                .filter(|(_, binder)| domain.mentions_free(binder))
                .map(|(position, _)| position)
                .collect(),
        );
        let binder = driver.fresh(hint);
        cursor.advance(Term::free_var(&binder));
        binders.push(binder);
    }

    named
}

/// Whether the family `name` is relevant, read off the sort it is declared into: `Some(false)` at `Prop`, and `None` where the registry cannot answer for it, which licenses no clash.
pub fn relevance<D: Driver>(driver: &D, name: &Global) -> Option<bool> {
    let declaration = driver.induct_decl(name)?;

    Some(!declaration.result_sort().is_prop())
}

/// The locals the scrutinees of the matches in `value` name.
fn locals_taken_apart(value: &Term) -> Vec<Free> {
    let mut taken = Vec::new();
    let mut seen = HashSet::new();
    value.walk(
        &mut (),
        |_, term| {
            if !term.has_local_free() || !seen.insert(term.clone()) {
                return Enter::Skip(());
            }
            if let Subterm::Match(Match { head, .. }) = &**term {
                taken.extend(head.mentions().locals().copied());
            }

            Enter::Descend
        },
        |_, _, _| (),
    );

    taken
}

/// What two values are to one another by how they are built, whatever their variables stand for.
pub enum Alike {
    One,
    /// Never one.
    Apart,
    Undecided,
}

/// `this` against `that`, each part of either forced as a judgment forces it. Nothing is solved, so what a pair comes to rests on no other pair, and one met again is not read again.
///
/// **Two constructors are told apart where their family is relevant**: irrelevance makes every two inhabitants of a proposition one value, so a tag read there would contradict conversion. Relevance is read off the sort the family is declared into, and a family the registry does not answer for is undecided: the tag's license is the declared sort.
pub fn compared<J: Judge>(judge: &mut J, this: &Term, that: &Term) -> Result<Alike, J::Error> {
    let mut left = vec![(this.clone(), that.clone())];
    let mut met = HashSet::new();
    let mut alike = Alike::One;
    while let Some(pair) = left.pop() {
        if !met.insert(Keyed::new(pair.clone())) {
            continue;
        }
        let this = judge.force_asking(&pair.0)?;
        let that = judge.force_asking(&pair.1)?;
        if this == that {
            continue;
        }
        match (&*this, &*that) {
            (Subterm::Intrinsic(a), Subterm::Intrinsic(b)) => {
                let read = match peel_sequence(a, b, &mut |cost| judge.charge(cost, &this))? {
                    Some(read) => Some(read),
                    None => peel_intrinsic(a, b)
                        .map(|read| read.map(|(left, right)| Peeled::Rest(left, right))),
                };
                match read {
                    Some(Deduction::Equal) => {}
                    Some(Deduction::Impossible) => return Ok(Alike::Apart),
                    Some(Deduction::Equivalent(Peeled::Rest(a, b))) => left.push((a, b)),
                    Some(Deduction::Equivalent(Peeled::Heads { heads, tails })) => {
                        left.extend([tails, heads]);
                    }
                    Some(Deduction::Undecided) | None => alike = Alike::Undecided,
                }
            }
            (Subterm::Variant(a), Subterm::Variant(b)) if a.name == b.name => {
                match relevance(&*judge, &a.name) {
                    None => alike = Alike::Undecided,
                    Some(false) => {}
                    Some(true) if a.tag != b.tag => return Ok(Alike::Apart),
                    Some(true) => left.extend(in_order(&a.payload, &b.payload)),
                }
            }
            (Subterm::Tuple(a), Subterm::Tuple(b)) if a.fields.len() == b.fields.len() => {
                left.extend(in_order(&a.fields, &b.fields));
            }
            (Subterm::Struct(a), Subterm::Struct(b)) if a.name == b.name => {
                left.extend(in_order(&a.fields, &b.fields));
            }
            _ => alike = Alike::Undecided,
        }
    }

    Ok(alike)
}

/// The pairs `these` and `those` make, the first of them the last, which a stack answers first.
fn in_order(these: &[Term], those: &[Term]) -> impl Iterator<Item = (Term, Term)> {
    these.iter().cloned().zip(those.iter().cloned()).rev()
}

/// One equation's outcome.
enum Step {
    /// Its variable solved, or its sides one.
    Ok,
    /// It stands.
    Aside,
    /// A definite clash: the case is unreachable.
    Clash,
}

/// The equation at one index: its two sides, the scrutinee's first, and the positions of the ones before it that its index's type names.
///
/// **An equation is homogeneous once none it names stands** ([`Unifier::homogeneous`]), its two sides then at one type: the precondition Agda's solution rule states (`isHom`), and Cockx and Devriese's.
struct Equation {
    actual: Term,
    target: Term,
    names: Vec<usize>,
    stands: bool,
}

/// One problem's state: the variables it may solve, what the arms in force refine, the solutions found so far, and the equation at each index.
///
/// **Solutions are kept as found.** A solution is not substituted through the equations after it: each side is read through the ones there are when it is met.
struct Unifier<'f> {
    flex: &'f [Free],
    refined: Vec<(Term, Term)>,
    solutions: Vec<(Free, Term)>,
    written: Vec<Term>,
    equations: Vec<Equation>,
}

impl<'f> Unifier<'f> {
    fn new<J: Judge>(judge: &J, flex: &'f [Free], equations: Vec<Equation>) -> Self {
        Self {
            flex,
            refined: judge.refined(),
            solutions: Vec::new(),
            written: Vec::new(),
            equations,
        }
    }

    /// Every position in order, once, and then what stands compared through every solution.
    fn solve<J: Judge>(mut self, judge: &mut J) -> Result<Invert, J::Error> {
        for position in 0..self.equations.len() {
            match self.unify(judge, position)? {
                Step::Ok => self.equations[position].stands = false,
                Step::Aside => {}
                Step::Clash => return Ok(Invert::Impossible),
            }
        }
        for position in 0..self.equations.len() {
            if !self.equations[position].stands {
                continue;
            }
            let sides = self.sides(judge, position)?;
            if let Alike::Apart = self.compared(judge, sides)? {
                return Ok(Invert::Impossible);
            }
        }

        Ok(Invert::Solved(Solved {
            solutions: self.idempotent(),
            written: self.written,
        }))
    }

    /// Whether no equation the one at `position` names stands, so its two sides are at one type ([`Equation`]).
    fn homogeneous(&self, position: usize) -> bool {
        !self.equations[position]
            .names
            .iter()
            .any(|named| self.equations[*named].stands)
    }

    /// The equation at `position`. A solution is taken only where the equation is homogeneous, the scrutinee's side refined to the case's where both are variables, and the case's solved where that refinement does not fit or would reach its own variable.
    fn unify<J: Judge>(&mut self, judge: &mut J, position: usize) -> Result<Step, J::Error> {
        let [actual, target] = self.sides(judge, position)?;
        let variables = [self.flexible(&actual), self.flexible(&target)];
        if variables == [None, None] {
            return Ok(match self.compared(judge, [actual, target])? {
                Alike::One => Step::Ok,
                Alike::Apart => Step::Clash,
                Alike::Undecided => Step::Aside,
            });
        }
        if variables[0] == variables[1] {
            return Ok(Step::Ok);
        }
        if self.homogeneous(position) {
            let equation = &self.equations[position];
            let written = [equation.target.clone(), equation.actual.clone()];
            let values = [&target, &actual].into_iter().zip(written);
            for (variable, (value, written)) in variables.into_iter().zip(values) {
                if let Some(name) = variable
                    && self.solve_one(judge, name, value)?
                {
                    self.written.push(written);

                    return Ok(Step::Ok);
                }
            }
        }

        Ok(Step::Aside)
    }

    /// The two sides of the equation at `position`, the scrutinee's first, each forced, and a solved variable read as its value.
    fn sides<J: Judge>(&self, judge: &mut J, position: usize) -> Result<[Term; 2], J::Error> {
        let Equation { actual, target, .. } = &self.equations[position];

        Ok([self.read(judge, actual)?, self.read(judge, target)?])
    }

    /// Two sides against one another ([`compared`]), through every solution found so far.
    fn compared<J: Judge>(&self, judge: &mut J, sides: [Term; 2]) -> Result<Alike, J::Error> {
        let [this, that] = sides.map(|side| self.resolved(&side));

        compared(judge, &this, &that)
    }

    /// `term` forced as a judgment forces it ([`Judge::force_asking`]), and a solved variable it forces to read as its value, forced in turn: no solution reaches its own variable, so the reading ends. A field read whose root is solved is read as the solution's field, which reduction takes from there.
    fn read<J: Judge>(&self, judge: &mut J, term: &Term) -> Result<Term, J::Error> {
        let mut followed = Vec::new();
        let mut term = self.forced(judge, term)?;
        while !followed.contains(&term)
            && let Some(value) = self
                .solution_of(&term)
                .or_else(|| self.reads_a_solution(&term).then_some(&term))
        {
            let value = self.forced(judge, value)?;
            followed.push(mem::replace(&mut term, value));
        }

        Ok(term)
    }

    /// `term` forced once, a solved root's field read off its solution. **Charged, for whoever reads a term may be read without end**: a solution may lead back to its own variable ([`Unifier::reaches`]), alone or beneath a constructor in each part of itself, and a judge may remember what it forced and charge nothing for it.
    fn forced<J: Judge>(&self, judge: &mut J, term: &Term) -> Result<Term, J::Error> {
        judge.charge(Cost::STEP, term)?;
        judge.force_asking(&self.rooted(term))
    }

    /// `term` with the solutions substituted where it is a projection whose head names one: the field of a solved root, which reduction reads off the solution.
    fn rooted(&self, term: &Term) -> Term {
        match &**term {
            Subterm::Proj(_) => self.resolved(term),
            _ => term.clone(),
        }
    }

    /// Whether `term` is a field of a variable a solution was found for, which [`Unifier::forced`] reads off the solution. Reduction may come to one from a term that names no solved variable.
    fn reads_a_solution(&self, term: &Term) -> bool {
        match &**term {
            Subterm::Proj(Proj {
                head,
                field: Field::Tuple(_) | Field::Struct(..),
            }) => self.solution_of(head).is_some() || self.reads_a_solution(head),
            _ => false,
        }
    }

    fn solution_of(&self, term: &Term) -> Option<&Term> {
        let Subterm::Var(var) = &**term else {
            return None;
        };
        let name = var.as_free()?;
        self.solutions
            .iter()
            .find(|(solved, _)| solved == name)
            .map(|(_, value)| value)
    }

    /// The flexible variable `term` is, where it is one no solution was found for: [`Unifier::read`] reads a solved one as its value, and leaves standing one that leads back to itself, which is not solved twice.
    fn flexible(&self, term: &Term) -> Option<Free> {
        let Subterm::Var(var) = &**term else {
            return None;
        };
        let name = var.as_free()?;
        (self.flex.contains(name) && self.solution_of(term).is_none()).then_some(*name)
    }

    /// Solve `name` to `value`, where `value` is no metavariable, does not reach `name`, and fits it.
    fn solve_one<J: Judge>(
        &mut self,
        judge: &mut J,
        name: Free,
        value: &Term,
    ) -> Result<bool, J::Error> {
        if matches!(&**value, Subterm::Metavar(_)) || self.reaches(&*judge, value, &name) {
            return Ok(false);
        }
        if !fits_its_variable(judge, &name, value)? {
            return Ok(false);
        }
        self.solutions.push((name, value.clone()));

        Ok(true)
    }

    /// The occurs check, read through what is in force: whether `name` is among the locals `value` reaches — those it names, closed under the solutions found, the definitions in scope ([`Driver::unfold`]), and every refinement in force whose refined term names one, its value's locals joining ([`Driver::refined`]).
    ///
    /// **Where the value takes a local apart, what that local's type names is read too** ([`Driver::named_by_the_type`]), closed under the solutions, the definitions and the types of the locals. Typing goes down its term, and types what is no part of it in one place, the arms of a match, which solve what the scrutinee's type names: with `x` bound to `match a | kept(k) => k end` over `a: Kept(x)`, that match would be typed inside its own typing. A value with no match in it is typed once, whatever the types of its locals name, as `s.x` is over `s: S(x)`. No refinement is followed from a type: a call that takes a type names it beside each value it takes, and would lead from any other value of that type to what the call came to.
    ///
    /// **What it finds is a circle, and what it does not find is no proof that there is none.** It follows names, and an equation in force may answer a form that shares no name with its key: one stuck on a loop, one a name of an outer arm stands in, one that holds another proof. A solution may then lead back to its own variable. Nothing false follows, the two being one value in the arm, and whoever follows solutions is charged for it.
    ///
    /// A solution that reaches its own variable ties a cycle, as `t := node(p.0)` does where an arm refined `p.0` to `node(t)`, which the certifier would read back to `t` by name. The closure reduces nothing, and it may refuse a value naming a local some refined term names without the value naming that term, which leaves an equation undecided and nothing worse.
    fn reaches<D: Driver>(&self, driver: &D, value: &Term, name: &Free) -> bool {
        let solved = self
            .solutions
            .iter()
            .map(|(name, value)| (Term::free_var(name), value.clone()));
        let stands_for = self
            .refined
            .iter()
            .cloned()
            .chain(solved)
            .collect::<Vec<_>>();

        reached(driver, &stands_for, value, name)
    }

    /// `term` with every solution substituted until it names none: as many rounds as the longest chain of solutions, which no solution reaching its own variable bounds by their count.
    fn resolved(&self, term: &Term) -> Term {
        let solved = Names::new(self.solutions.iter().map(|(name, _)| *name));
        let mut term = term.clone();
        for _ in 0..self.solutions.len() {
            if !term.mentions_any(&solved) {
                break;
            }
            term = term.substitute(&self.solutions);
        }

        term
    }

    /// The solutions as one idempotent substitution: each round substitutes every solution into every value, so a chain of them is resolved in as many rounds as it is long, and no chain is longer than the solutions are many, none reaching its own variable.
    fn idempotent(&self) -> Vec<(Free, Term)> {
        let solved = Names::new(self.solutions.iter().map(|(name, _)| *name));
        let mut solutions = self.solutions.clone();
        for _ in 0..solutions.len() {
            if !solutions
                .iter()
                .any(|(_, value)| value.mentions_any(&solved))
            {
                break;
            }
            let round = solutions.clone();
            for (_, value) in &mut solutions {
                *value = value.substitute(&round);
            }
        }

        solutions
    }
}

/// Whether `name` is among the locals `value` reaches: those it names, closed under the definitions in scope and under `stands_for`, each a term beside what is put for it.
pub fn reached<D: Driver>(
    driver: &D,
    stands_for: &[(Term, Term)],
    value: &Term,
    name: &Free,
) -> bool {
    let mut pending = value.mentions().locals().copied().collect::<Vec<_>>();
    let mut seen = BTreeSet::new();

    while let Some(local) = pending.pop() {
        if local == *name {
            return true;
        }
        if !seen.insert(local) {
            continue;
        }
        if let Some(definition) = driver.unfold(&local) {
            pending.extend(definition.mentions().locals().copied());
        }
        for (term, standing) in stands_for {
            if term.mentions_free(&local) {
                pending.extend(standing.mentions().locals().copied());
            }
        }
    }

    // The terms are walked only where the type of a local they name leads there at all.
    typed_over(driver, stands_for, seen.iter().copied(), name) && {
        let bound = seen
            .iter()
            .flat_map(|local| bound_to(driver, stands_for, local))
            .chain([value])
            .flat_map(locals_taken_apart);
        typed_over(driver, stands_for, bound, name)
    }
}

/// Whether the type of one of `locals` leads to `name`: whether it is among the locals their types name, closed under what each is bound to and the types of the locals.
fn typed_over<D: Driver>(
    driver: &D,
    stands_for: &[(Term, Term)],
    locals: impl Iterator<Item = Free>,
    name: &Free,
) -> bool {
    let mut pending = locals.collect::<Vec<_>>();
    let mut seen = BTreeSet::new();
    while let Some(local) = pending.pop() {
        if local == *name {
            return true;
        }
        if seen.insert(local) {
            for bound in bound_to(driver, stands_for, &local) {
                pending.extend(bound.mentions().locals().copied());
            }
            pending.extend(driver.named_by_the_type(&local));
        }
    }

    false
}

/// What `local` is bound to: what is put for it, and its definition in scope.
fn bound_to<'t, D: Driver>(
    driver: &'t D,
    stands_for: &'t [(Term, Term)],
    local: &Free,
) -> impl Iterator<Item = &'t Term> {
    let put = stands_for
        .iter()
        .find(|(term, _)| matches!(&**term, Subterm::Var(var) if var.as_free() == Some(local)))
        .map(|(_, standing)| standing);

    put.into_iter().chain(driver.unfold(local))
}
