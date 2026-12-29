//! *Inversion*. A case of an inductive match is specialized by the most-general solution of its index equations, `actual indices ~ case targets`, the Goguen–McBride–McKinna step: the solution pins a case's binders to the values they are forced to take (`m + 1 ~ n + 1` pins `m := n`), refines the outer variables the scrutinee's indices name (`n + 1 ~ 1` refines `n := 0`), or proves the case unreachable outright (`0` against `n + 1`) — which is what lets the arm be omitted, checker-verified, with no `impossible` keyword.
//!
//! # One problem, one rule set
//!
//! The equations are solved as one problem, in order, over one set of flexible variables, each equation keeping its two sides, the scrutinee's and the case's, through everything done to it:
//!
//! - **Deletion.** An equation whose sides the walk meets as one value is removed: one term on both sides, a pair the peel answers `Equal`, and two inhabitants of a proposition, at which inversion decides nothing.
//! - **Solution.** A flexible variable on one side is solved to the other where the equation is homogeneous, no equation its type names standing ([`At`]), the variable is not among the locals that side reaches through what is in force ([`Unifier::reaches`]), and the value fits it ([`fits_its_variable`]). Where both sides are flexible variables the scrutinee's is refined to the case's, the orientation `curios_core::goal_at` reads a variable actual index in, and the case's is solved instead where that does not fit. Every equation after a solution, and every solution before it, is read through it.
//! - **A field read.** Where neither side is a flexible variable, a field read is solved as a variable is ([`Unifier::field_root`]): a positional projection whose head is a flexible variable or another field read, solved to the other side where the equation is homogeneous, that side does not reach the read's root, and where the value's sort fits the field's at a field that is a type ([`Unifier::solve_field`]). Where both sides are field reads the scrutinee's is refined to the case's, and a field read met against a value that holds it as a proper part is a cycle. A field read is no binder: it is handed back as an equation, which each checker assumes in the arm as an arm on that field read assumes its own, and a root solved after one of its fields turns that field's equation into one between the solution's field and the value.
//! - **Injectivity.** Two applications of one constructor of a relevant family, two tuples of one arity, two literals of one structure, a pair the peel reduces to another, and two words that each start with a known element ([`Peeled::Heads`]) become an equation per component.
//! - **Eta.** A tuple or structure literal the rules above leave undecided, against a side a lookup types at the literal's record ([`Judge::looked_up`]), is one equation per slot: the literal's field against the side's projection, a hidden field among them ([`Unifier::take_apart`]).
//! - **Conflict.** Two constructors of a relevant family under different tags, and a pair the peel answers `Impossible`, make the case unreachable.
//! - **Cycle.** A flexible variable not solved to a value that holds it as a proper part — beneath a layer injectivity takes apart, a struct literal's among them, or as a chunk of a longer word, or under a successor — makes the case unreachable too, no finite value being its own proper part. A proof is met in no cycle, two proofs of one proposition being one value ([`Unifier::cycles`]).
//! - **Anything else is undecided.** It stands aside without taking its siblings with it and is read again after a later solution; what is still undecided at the end specializes nothing, and keeps the arm mandatory.
//!
//! Each equation is read at the entry of the telescope it stands at — the family's indices, a constructor's payload, a structure's fields, a tuple type — and names the equations before it that entry's type names ([`components`]): its two sides are at one type only once none of those stands, the condition a solution waits on.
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
        Bound, Build, Cost, Deduction, Enter, Entry, Field, Free, Func, FuncType, Global,
        Intrinsic, Match, Names, Nat, Peeled, Proj, StructType, Subterm, Telescope, Term,
        TupleType, Universes, peel_intrinsic, peel_sequence, sequence_contents,
    },
    curios_tracing::profile,
    std::{
        collections::{BTreeSet, HashMap, HashSet},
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
    /// The equations' most-general solution: `variables`, the flexible variables it solved, as one idempotent substitution, and `fields`, each field read it equated with a value, read through `variables`.
    Solved {
        variables: Vec<(Free, Term)>,
        fields: Vec<(Term, Term)>,
    },
    Impossible,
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
    Unifier::new(&*judge, flex).solve(judge, indices, actuals, targets)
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

/// Whether `value` may stand for the variable `name` everywhere `name` stands, held to the variable's own type ([`fits_its_type`]). A solution both checkers apply alike, the elaborator through its store and the certifier by binding, is one whose value has the variable's own type, which depends on nothing about where the variable was bound; one left out keeps the variable as it stands, an answer both read alike. A variable the judge holds no type for is solved to nothing, as a field whose type is not read is ([`field_fits`]): every caller opens a case with its binders assumed, and where one did not, whether the value fits the variable's type is a question nothing answers.
fn fits_its_variable<J: Judge>(judge: &mut J, name: &Free, value: &Term) -> Result<bool, J::Error> {
    let Some(type_) = judge.assumption(name).cloned() else {
        return Ok(false);
    };

    fits_its_type(judge, &type_, value)
}

/// Whether `value` may stand for the field read `read` everywhere it stands, held to the field's own type ([`fits_its_type`]) as [`fits_its_variable`] holds a variable to its. The field's type is read off its root's, each projection opening the record or the structure it reads at the projections of the same head before it; a field whose type that reading does not reach is solved to nothing.
fn field_fits<J: Judge>(judge: &mut J, read: &Term, value: &Term) -> Result<bool, J::Error> {
    let Some(type_) = field_type(judge, read)? else {
        return Ok(false);
    };

    fits_its_type(judge, &type_, value)
}

/// Whether `value` has `type_`, the type a variable or a field read it would be solved for is declared at, where the equation's own type does not say so. The equation is homogeneous, its two sides at one type ([`Unifier::homogeneous`]), and the variable or the read is checked at that type by subsumption, so its own type may sit below it, while the value is typed at it. Subsumption holds a sort below another by its level, and a function type below another by its answer (`documentation/design/theory/subsumption-is-a-relation-not-a-traversal-order.md`), so: where `type_` is a sort, the value is a type whose own sort `type_` may not hold, and it fits only where the judge holds it below; where `type_` is a function type, the value is applied to its parameters, assumed beneath it ([`Judge::under_parameters`]), and fits where what it answers fits the type's answer there. Any other type is the equation's by conversion, which the value inhabits.
fn fits_its_type<J: Judge>(judge: &mut J, type_: &Term, value: &Term) -> Result<bool, J::Error> {
    let forced = judge.force(type_)?;

    match &*forced {
        Subterm::Sort(_) => judge.sort_below(value, &forced),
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
        _ => Ok(true),
    }
}

/// The type `term`, a variable or a positional projection of one, is declared at: a variable's assumption, and a projection's field type in the record or the structure its head's type forces to, opened at the head's projections before it. `None` where the reading reaches no such type.
fn field_type<J: Judge>(judge: &mut J, term: &Term) -> Result<Option<Term>, J::Error> {
    let (head, index) = match &**term {
        Subterm::Var(var) => {
            return Ok(var
                .as_free()
                .and_then(|name| judge.assumption(name).cloned()));
        }
        Subterm::Proj(Proj {
            head,
            field: Field::Tuple(index) | Field::Struct(_, index),
        }) => (head, *index),
        _ => return Ok(None),
    };
    let Some(head_type) = field_type(judge, head)? else {
        return Ok(None);
    };

    match &*judge.force(&head_type)? {
        Subterm::TupleType(TupleType { telescope }) => {
            let mut cursor = telescope.cursor();
            for position in 0..index {
                if cursor.entry().is_none() {
                    return Ok(None);
                }
                cursor.advance(Term::proj(head.clone(), position));
            }

            Ok(cursor.entry().map(|entry| entry.domain))
        }
        Subterm::StructType(StructType {
            name,
            universes,
            params,
        }) => {
            let Some(fields) = struct_fields(&*judge, name, universes, params) else {
                return Ok(None);
            };
            let mut cursor = fields.cursor();
            for position in 0..index {
                if cursor.entry().is_none() {
                    return Ok(None);
                }
                cursor.advance(Term::proj_struct(head.clone(), *name, position));
            }

            Ok(cursor.entry().map(|entry| entry.domain))
        }
        _ => Ok(None),
    }
}

/// The field telescope of the structure `name` at `universes` and `params`, as a literal of it lays its fields out, a hidden one included. `None` where the registry holds no such structure or the instance does not fit it.
fn struct_fields<D: Driver>(
    driver: &D,
    name: &Global,
    universes: &Universes,
    params: &[Term],
) -> Option<Telescope<()>> {
    let declaration = driver.struct_decl(name)?;
    if declaration.param_count() != params.len() {
        return None;
    }
    let arity = declaration
        .universe_context
        .read_at(&declaration.arity, universes)
        .ok()?;

    Some(arity.open(&params.iter().collect::<Vec<_>>()))
}

/// What each component of a record is read at, one per entry of its `telescope`: the entry's type opened at the scrutinee's `components` before it, and the positions of the entries before it that type names, read off the telescope opened at fresh binders, so an entry naming none reads none whatever the components are. Past the telescope, a component is read at no type and naming every one before it, as [`unread`] reads one.
fn components<B: Bound, D: Driver>(
    driver: &mut D,
    telescope: &Telescope<B>,
    components: &[Term],
) -> Vec<(Option<Term>, Vec<usize>)> {
    let mut cursor = telescope.cursor();
    let mut binders = Vec::new();
    let mut read = Vec::new();
    while let Some(Entry {
        hint,
        domain: type_,
        ..
    }) = cursor.entry()
    {
        if read.len() == components.len() {
            break;
        }
        let named = binders
            .iter()
            .enumerate()
            .filter(|(_, binder)| type_.mentions_free(binder))
            .map(|(position, _)| position)
            .collect();
        let binder = driver.fresh(hint);
        cursor.advance(Term::free_var(&binder));
        binders.push(binder);
        read.push((type_, named));
    }
    let opened = binders
        .into_iter()
        .zip(components.iter().cloned())
        .collect::<Vec<_>>();
    let mut read = read
        .into_iter()
        .map(|(type_, named)| (Some(type_.substitute(&opened)), named))
        .collect::<Vec<_>>();
    let past = unread(components.len());
    read.extend(past.into_iter().skip(read.len()));

    read
}

/// `count` components read at no type, each naming every one before it: what a component is read at where no telescope states its type, which no solution may run ahead of.
fn unread(count: usize) -> Vec<(Option<Term>, Vec<usize>)> {
    (0..count)
        .map(|position| (None, (0..position).collect()))
        .collect()
}

/// Whether the family `name` is relevant, read off the sort it is declared into: `Some(false)` at `Prop`, and `None` where the registry cannot answer for it, which licenses neither injectivity nor a clash.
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

/// One equation's outcome inside the walk.
enum Step {
    /// Decided without a clash: every part of it solved, deleted, or set aside where it stands.
    Ok,
    /// Taken apart, every part but this last one read without a clash: what is left of it to read.
    Last(Equation),
    /// Undecided as it stands, and set aside to be read again after a later solution.
    Aside,
    /// A definite clash: the case is unreachable.
    Clash,
}

/// One equation of the problem: its two sides, the scrutinee's first, and what it is read at.
struct Equation {
    actual: Term,
    target: Term,
    at: At,
}

/// What an equation is read at: its identity among the problem's equations, the type its sides inhabit as the scrutinee's side states it, where one is read, and the equations before it that type names.
///
/// **An equation is homogeneous once none it names stands** ([`Unifier::homogeneous`]), its two sides then at one type: the precondition Agda's solution rule states (`isHom`), and Cockx and Devriese's. An equation stands while it or a part it was taken apart into is set aside, a part that meets a pair unified before it standing where that pair's equation does. A solution is taken only of a homogeneous equation, since a value at the type its own side states may be no value of its variable's: over `{A: Type, a: A}`, `({Nat, Nat}, (m, n)) ~ ({Bool, Bool}, (true, false))` leaves its first component standing, and `m` is no `true`. A clash and a cycle need no such condition: where the equations before one hold, its two sides are at one type, and where they cannot, neither can the case.
#[derive(Clone)]
struct At {
    id: usize,
    type_: Option<Term>,
    names: Vec<usize>,
}

/// One problem's state: the variables it may solve, what the arms in force refine, the solutions found so far, the field reads equated so far with the equation each solved, how many of either the problem has found, the equations set aside, the pairs of terms it has unified, each of which answered `Ok` as the equation it names, and for each equation its holders, the one it is a part of and every later one of its pair, and how many hold it standing: itself where it is set aside, and each equation it holds that stands.
///
/// **Solutions are kept as found.** A solution is not substituted through the equations after it: the walk reads a solved variable as its value where it meets one, so a pair once unified stays unified as solutions grow, and an index that holds a term twice is walked once for it and not once per path. A pair is keyed by its two terms, so what a problem reads, and what it spends reading it, is the same whichever of its equal parts are one node. The solutions are made one idempotent substitution at the end.
struct Unifier<'f> {
    flex: &'f [Free],
    refined: Vec<(Term, Term)>,
    solutions: Vec<(Free, Term)>,
    fields: Vec<(Term, Term, At)>,
    found: usize,
    aside: Vec<Equation>,
    unified: HashMap<Keyed<(Term, Term)>, usize>,
    holders: Vec<Vec<usize>>,
    standing: Vec<usize>,
}

impl<'f> Unifier<'f> {
    fn new<J: Judge>(judge: &J, flex: &'f [Free]) -> Self {
        Self {
            flex,
            refined: judge.refined(),
            solutions: Vec::new(),
            fields: Vec::new(),
            found: 0,
            aside: Vec::new(),
            unified: HashMap::new(),
            holders: Vec::new(),
            standing: Vec::new(),
        }
    }

    /// Every position in order, read at the index telescope, then what was set aside, read again after each pass that solved a variable or a field read until one solves none: each such pass solves one, a field read once solved reading as its value or, its root solved after it, being one no longer, so there are no more of them than there are flexible variables and field reads of them in the problem.
    ///
    /// An equation read again stands until it is: those after it in the pass still name it, so none is solved ahead of an equation its type names.
    fn solve<J: Judge>(
        mut self,
        judge: &mut J,
        indices: Option<&Telescope<()>>,
        actuals: &[Term],
        targets: &[Term],
    ) -> Result<Invert, J::Error> {
        let read = match indices {
            Some(indices) => components(judge, indices, actuals),
            None => unread(actuals.len()),
        };
        let step = match self.unify_all(judge, None, actuals, targets, read)? {
            Step::Last(last) => self.unify(judge, last)?,
            step => step,
        };
        if let Step::Clash = step {
            return Ok(Invert::Impossible);
        }

        let mut read_at = 0;
        while !self.aside.is_empty() && self.found > read_at {
            read_at = self.found;
            for equation in mem::take(&mut self.aside) {
                self.stand(equation.at.id, false);
                if let Step::Clash = self.unify(judge, equation)? {
                    return Ok(Invert::Impossible);
                }
            }
        }

        let fields = mem::take(&mut self.fields);
        let variables = self.idempotent();
        let fields = fields
            .into_iter()
            .map(|(read, value, _)| (read, value.substitute(&variables)))
            .collect();

        Ok(Invert::Solved { variables, fields })
    }

    /// A new equation's identity, a part of `parent` where it is one's.
    fn equation(&mut self, parent: Option<usize>) -> usize {
        self.holders.push(parent.into_iter().collect());
        self.standing.push(0);

        self.standing.len() - 1
    }

    /// The equation `id` set aside where `aside`, and taken up again where not. An equation tells its holders where it starts to stand and where it stops, and at no other time, so one held along many paths is counted once by each of its holders.
    fn stand(&mut self, id: usize, aside: bool) {
        let mut told = vec![id];
        while let Some(id) = told.pop() {
            let turned = match aside {
                true => {
                    self.standing[id] += 1;
                    self.standing[id] == 1
                }
                false => {
                    self.standing[id] -= 1;
                    self.standing[id] == 0
                }
            };
            if turned {
                told.extend(&self.holders[id]);
            }
        }
    }

    /// The equation `id` is of a pair the equation `unified` unified before it, and stands where that one does.
    fn meet_again(&mut self, unified: usize, id: usize) {
        self.holders[unified].push(id);
        if self.stands(unified) {
            self.stand(id, true);
        }
    }

    /// Whether no equation `at` names stands, so its two sides are at one type ([`At`]).
    fn homogeneous(&self, at: &At) -> bool {
        !at.names.iter().any(|named| self.stands(*named))
    }

    /// Whether the equation `id`, or one it holds, is set aside.
    fn stands(&self, id: usize) -> bool {
        self.standing[id] > 0
    }

    /// One equation and every part of it: `Ok`, or `Clash` where one of them clashes.
    ///
    /// Depth is bought with stack, as every walk over data-shaped depth buys it: this walk, `unify_node` and `unify_all` descend a pair of index terms one level per constructor or tuple layer, forcing both sides at each. Without the bracket the native stack goes first and the process dies, which is no refusal ([The soundness board](../../documentation/design/soundness/the-soundness-board.md)). What is not nesting takes no stack: an equation's last part is read in the loop of the equation it is a part of, so two words are read a generator at a time, however long, and only their elements by calls of their own. What is read of two sequences is charged ([`Judge::charge`]), and so is a level deeper than any before it ([`Judge::level`]): a solution may lead back to its own variable, and the budget alone then ends the walk.
    fn unify<J: Judge>(&mut self, judge: &mut J, equation: Equation) -> Result<Step, J::Error> {
        let actual = equation.actual.clone();

        judge.level(&actual, |judge| self.unify_within(judge, equation))
    }

    /// The loop of [`Unifier::unify`]. An equation taken apart is unified once its last part is read, the innermost first, so a pair met beneath itself is read and never answered by itself.
    fn unify_within<J: Judge>(
        &mut self,
        judge: &mut J,
        mut equation: Equation,
    ) -> Result<Step, J::Error> {
        let mut apart = Vec::new();
        loop {
            let id = equation.at.id;
            let pair = Keyed::new((equation.actual.clone(), equation.target.clone()));
            if let Some(&unified) = self.unified.get(&pair) {
                self.meet_again(unified, id);
                break;
            }
            match self.unify_node(judge, &equation)? {
                Step::Ok => {
                    self.unified.insert(pair, id);
                    break;
                }
                Step::Last(last) => {
                    apart.push((pair, id));
                    equation = last;
                }
                Step::Aside => {
                    self.set_aside(equation);
                    break;
                }
                Step::Clash => return Ok(Step::Clash),
            }
        }
        self.unified.extend(apart.into_iter().rev());

        Ok(Step::Ok)
    }

    fn set_aside(&mut self, equation: Equation) {
        self.stand(equation.at.id, true);
        self.aside.push(equation);
    }

    /// One equation, its scrutinee's side first: both sides forced, and a solved variable read as its value. A solution is taken only where the equation is homogeneous ([`At`]).
    fn unify_node<J: Judge>(
        &mut self,
        judge: &mut J,
        equation: &Equation,
    ) -> Result<Step, J::Error> {
        let actual = self.read(judge, &equation.actual)?;
        let target = self.read(judge, &equation.target)?;
        let at = &equation.at;

        match self.unify_sides(judge, at, &actual, &target)? {
            Step::Aside if self.homogeneous(at) => self.take_apart(judge, at, &actual, &target),
            step => Ok(step),
        }
    }

    /// Solution, the field read's, the cycle rule, and deletion, conflict and injectivity, between the two sides of the equation `at` as [`Unifier::read`] reads them.
    fn unify_sides<J: Judge>(
        &mut self,
        judge: &mut J,
        at: &At,
        actual: &Term,
        target: &Term,
    ) -> Result<Step, J::Error> {
        let homogeneous = self.homogeneous(at);

        // Solution, the scrutinee's side refined to the case's where both are variables, and the case's solved where that refinement does not fit or would reach its own variable.
        match (self.flexible(actual), self.flexible(target)) {
            (Some(this), Some(that)) if this == that => Ok(Step::Ok),
            (Some(this), Some(that)) => Ok(
                match homogeneous
                    && (self.solve_one(judge, this, target)?
                        || self.solve_one(judge, that, actual)?)
                {
                    true => Step::Ok,
                    false => Step::Aside,
                },
            ),
            (Some(this), None) => self.solve_or_cycle(judge, homogeneous, this, target),
            (None, Some(that)) => self.solve_or_cycle(judge, homogeneous, that, actual),
            // A field read, where no flexible variable stands on either side, so every equation the variable rule solves is solved as it was.
            (None, None) => match (self.is_open_read(actual), self.is_open_read(target)) {
                (false, false) => self.decompose(judge, at, actual, target),
                _ if actual == target => Ok(Step::Ok),
                (true, true) => Ok(
                    match homogeneous && self.solve_field(judge, at, actual, target)? {
                        true => Step::Ok,
                        false => Step::Aside,
                    },
                ),
                (true, false) => self.solve_field_or_cycle(judge, at, actual, target),
                (false, true) => self.solve_field_or_cycle(judge, at, target, actual),
            },
        }
    }

    /// Solve `name` to `value` where the equation is `homogeneous`, or, where `value` holds `name` as a proper part, the cycle rule's clash.
    fn solve_or_cycle<J: Judge>(
        &mut self,
        judge: &mut J,
        homogeneous: bool,
        name: Free,
        value: &Term,
    ) -> Result<Step, J::Error> {
        if homogeneous && self.solve_one(judge, name, value)? {
            return Ok(Step::Ok);
        }
        if self.cycles(judge, value, &Term::free_var(&name))? {
            return Ok(Step::Clash);
        }

        Ok(Step::Aside)
    }

    /// Solve the field read `read` to `value` where the equation `at` is homogeneous, or, where `value` holds `read` as a proper part, the cycle rule's clash.
    fn solve_field_or_cycle<J: Judge>(
        &mut self,
        judge: &mut J,
        at: &At,
        read: &Term,
        value: &Term,
    ) -> Result<Step, J::Error> {
        if self.homogeneous(at) && self.solve_field(judge, at, read, value)? {
            return Ok(Step::Ok);
        }
        if self.cycles(judge, value, read)? {
            return Ok(Step::Clash);
        }

        Ok(Step::Aside)
    }

    /// Solve the field read `read` to `value`, where `value` is no metavariable, does not reach `read`'s root through what is in force and the field reads equated so far, and fits the field ([`field_fits`]). A field read is no binder, so its solution is an equation the arm assumes, handed back beside the variables: read as its value wherever the problem meets it again. It keeps the equation `at` it solved, which its root solved after it turns back into one ([`Unifier::solve_one`]).
    fn solve_field<J: Judge>(
        &mut self,
        judge: &mut J,
        at: &At,
        read: &Term,
        value: &Term,
    ) -> Result<bool, J::Error> {
        let root = self
            .field_root(read)
            .expect("a field read stands on a flexible root");
        if matches!(&**value, Subterm::Metavar(_)) || self.reaches(&*judge, value, &root) {
            return Ok(false);
        }
        if !field_fits(judge, read, value)? {
            return Ok(false);
        }
        self.fields.push((read.clone(), value.clone(), at.clone()));
        self.found += 1;

        Ok(true)
    }

    /// The root of the field read `term`, where it is one: a positional projection whose head is a flexible variable or, in turn, a field read. A projection by a label is no field read here, since no reader of the finished term spells one. [`Unifier::read`] has already read a solved root's projection as the solution's.
    fn field_root(&self, term: &Term) -> Option<Free> {
        let Subterm::Proj(Proj {
            head,
            field: Field::Tuple(_) | Field::Struct(..),
        }) = &**term
        else {
            return None;
        };

        self.flexible(head).or_else(|| self.field_root(head))
    }

    /// Whether `term` is a field read no value was found for, as [`Unifier::flexible`] answers of a variable.
    fn is_open_read(&self, term: &Term) -> bool {
        self.field_solution_of(term).is_none() && self.field_root(term).is_some()
    }

    /// The equation `at` between the numbers or words `this` and `that`, `actual` being the first, by what peeling them says.
    fn peel<J: Judge>(
        &mut self,
        judge: &mut J,
        at: &At,
        actual: &Term,
        this: &Intrinsic,
        that: &Intrinsic,
    ) -> Result<Step, J::Error> {
        let read = peel_sequence(this, that, &mut |cost| judge.charge(cost, actual))?;
        let verdict = read.or_else(|| {
            peel_intrinsic(this, that)
                .map(|verdict| verdict.map(|(left, right)| Peeled::Rest(left, right)))
        });
        match verdict {
            Some(Deduction::Equal) => Ok(Step::Ok),
            Some(Deduction::Impossible) => Ok(Step::Clash),
            Some(Deduction::Equivalent(Peeled::Rest(left, right))) => {
                let read = vec![(at.type_.clone(), Vec::new())];
                self.unify_all(judge, Some(at), &[left], &[right], read)
            }
            // A free monoid cancels a generator: two words that each start with a known element are one value exactly where the two elements are one and so are the words after them. The element is read at no type a telescope states, the rest at the word's.
            Some(Deduction::Equivalent(Peeled::Heads { heads, tails })) => {
                let read = vec![(None, Vec::new()), (at.type_.clone(), Vec::new())];
                self.unify_all(
                    judge,
                    Some(at),
                    &[heads.0, tails.0],
                    &[heads.1, tails.1],
                    read,
                )
            }
            Some(Deduction::Undecided) | None => Ok(Step::Aside),
        }
    }

    /// Deletion, conflict and injectivity, between two sides neither of which is a flexible variable, of the equation `at`. Each part injectivity takes apart is read at its entry of the telescope its layer states — a constructor's payload, a structure's fields, the tuple type the equation is read at — naming what the equation names and the parts before it its entry names.
    fn decompose<J: Judge>(
        &mut self,
        judge: &mut J,
        at: &At,
        actual: &Term,
        target: &Term,
    ) -> Result<Step, J::Error> {
        match (&**actual, &**target) {
            (Subterm::Metavar(_), _) | (_, Subterm::Metavar(_)) => Ok(Step::Aside),

            // One term on both sides is one value, the same rigid variable among them: what decides an equation a later one's type names, `List(Nat) ~ List(Nat)` among the indices `(A: Type, a: A)`.
            _ if actual == target => Ok(Step::Ok),

            (Subterm::Intrinsic(this), Subterm::Intrinsic(that)) => {
                if !self.names_a_solution(actual, target) {
                    return self.peel(judge, at, actual, this, that);
                }

                // A peel compares its atoms as written, so a pair naming a solved variable is read through the solutions first: as often as there are solutions, one that leads back to its own variable ([`Unifier::reaches`]) being named again after each reading.
                let (mut actual, mut target) = (actual.clone(), target.clone());
                for _ in 0..self.solutions.len() {
                    if !self.names_a_solution(&actual, &target) {
                        break;
                    }
                    actual = self.forced_through(judge, &actual)?;
                    target = self.forced_through(judge, &target)?;
                }

                match (&*actual, &*target) {
                    _ if actual == target => Ok(Step::Ok),
                    (Subterm::Intrinsic(this), Subterm::Intrinsic(that)) => {
                        self.peel(judge, at, &actual, this, that)
                    }
                    _ => self.decompose(judge, at, &actual, &target),
                }
            }

            (Subterm::Variant(a), Subterm::Variant(t)) => {
                // A different inductive is incomparable; but two *different constructors* of the same inductive definitely clash — even though they legitimately differ in payload arity, so the tag check must precede the arity check (which is then just defensive: equal tags share an arity).
                if a.name != t.name {
                    return Ok(Step::Aside);
                }
                // Injectivity and tag disjointness are claims about values a program can tell apart, and a proposition's inhabitants are not: proof irrelevance makes every one of them definitionally equal. Deciding this equation by either claim contradicts conversion — `Two/a()` against `Two/b()` reads as a clash while conversion calls them the same value, and `Tag/t(a)` against `Tag/t(7)` manufactures the *relevant* equation `a := 7` from a premise that `Tag/t(0)` satisfies equally. Both are inconsistent, and each would be a closed inhabitant of `False`: the first through a vacuous elimination, the second through the singleton rung of the large-elimination guard. So the equation is deleted — the two sides really are equal — and it yields nothing: no clash, no equations. That is strictly the refusing direction, since an arm a clash would excuse stays mandatory and a variable forced only here stays unsolved.
                //
                // Only a variant can reach this: an `Intrinsic` carrier is a relevant type, and a `Prop`-sorted tuple or structure has none but non-informative components, so decomposing one yields equations between proofs, which any inhabitant satisfies.
                // Read off the sort the family is declared into, which its entry holds as a sort and no term that comes to one, so a proposition to conversion is one here: read as relevant, the clash below would excuse an arm that irrelevance says is reachable.
                // A family the registry cannot answer for is set aside rather than read as relevant: the tag test's license is the declared sort, so a lookup that answers nothing licenses nothing — falling through to the clash would decide the strong verdict out of blindness, the one direction the analyses on this seam never take.
                match relevance(&*judge, &a.name) {
                    None => return Ok(Step::Aside),
                    Some(false) => return Ok(Step::Ok),
                    Some(true) => {}
                }
                if a.tag != t.tag {
                    return Ok(Step::Clash);
                }
                if a.payload.len() != t.payload.len() {
                    return Ok(Step::Aside);
                }
                // The payload is read at the scrutinee's parameters: where the case's are others, the equation names the one that tells them apart, so no part of it is solved while that one stands.
                let payload = judge
                    .induct_decl(&a.name)
                    .and_then(|declaration| declaration.instantiate(&a.tag, &a.params));
                let read = match payload {
                    Some(payload) => components(judge, &payload, &a.payload),
                    None => unread(a.payload.len()),
                };
                self.unify_all(judge, Some(at), &a.payload, &t.payload, read)
            }

            (Subterm::Tuple(a), Subterm::Tuple(t)) => {
                if a.fields.len() != t.fields.len() {
                    return Ok(Step::Aside);
                }
                let read = match &at.type_ {
                    Some(type_) => match &*self.read(judge, type_)? {
                        Subterm::TupleType(TupleType { telescope }) => {
                            components(judge, telescope, &a.fields)
                        }
                        _ => unread(a.fields.len()),
                    },
                    None => unread(a.fields.len()),
                };
                self.unify_all(judge, Some(at), &a.fields, &t.fields, read)
            }

            // Two literals of one structure are one value exactly where their fields are, as two tuples are: a structure is the record its fields make. One declared at `Prop` holds proofs alone, every field of it a proposition, so its equations are between proofs, which any inhabitant satisfies, and the arm needs no sort test, as the tuple's needs none.
            (Subterm::Struct(a), Subterm::Struct(t)) => {
                if a.name != t.name || a.fields.len() != t.fields.len() {
                    return Ok(Step::Aside);
                }
                let read = match struct_fields(&*judge, &a.name, &a.universes, &a.params) {
                    Some(fields) => components(judge, &fields, &a.fields),
                    None => unread(a.fields.len()),
                };
                self.unify_all(judge, Some(at), &a.fields, &t.fields, read)
            }

            _ => Ok(Step::Aside),
        }
    }

    /// Eta, Agda's `EtaExpandEquation`: a tuple or structure literal on one side of an equation the rules leave undecided, where a lookup types the other at the literal's record ([`Judge::looked_up`]), is one equation per slot, the literal's field against the other side's projection at it, a hidden field among them, each read at the record's entry for the slot. It is conversion's line ([`Subterm::is_literal_of`]): a literal is compared with a side a lookup types at the literal's own type, and no rule takes a literal's eta by its shape, so no projection is written of a side whose type is no such record.
    ///
    /// Tried after the rules that stand, as Agda tries it after its solution and injectivity rules, so `p ~ (q, 1)` solves `p` and `p ~ ((p, 1), 2)` clashes, and only of a homogeneous equation, whose solution waits for it whole. It ends: each step takes a strictly smaller part of the literal apart, and the other side is projected, never taken apart. Where a solution leads back to its own variable a literal may hold itself, and the budget ends it.
    fn take_apart<J: Judge>(
        &mut self,
        judge: &mut J,
        at: &At,
        actual: &Term,
        target: &Term,
    ) -> Result<Step, J::Error> {
        let record = |term: &Term| matches!(&**term, Subterm::Tuple(_) | Subterm::Struct(_));
        let (literal, other, scrutinees) = match (record(actual), record(target)) {
            (true, false) => (actual, target, true),
            (false, true) => (target, actual, false),
            _ => return Ok(Step::Aside),
        };
        if matches!(&**other, Subterm::Metavar(_)) {
            return Ok(Step::Aside);
        }
        let Some(type_) = judge.looked_up(other)? else {
            return Ok(Step::Aside);
        };
        let type_ = self.read(judge, &type_)?;
        if !literal.is_literal_of(&type_) {
            return Ok(Step::Aside);
        }

        let (fields, telescope, projections) = match (&**literal, &*type_) {
            (Subterm::Tuple(tuple), Subterm::TupleType(TupleType { telescope })) => {
                let projections = (0..tuple.fields.len())
                    .map(|slot| Term::proj(other.clone(), slot))
                    .collect::<Vec<_>>();
                (&tuple.fields, telescope.clone(), projections)
            }
            (
                Subterm::Struct(value),
                Subterm::StructType(StructType {
                    name,
                    universes,
                    params,
                }),
            ) => {
                let Some(fields) = struct_fields(&*judge, name, universes, params) else {
                    return Ok(Step::Aside);
                };
                let projections = (0..value.fields.len())
                    .map(|slot| Term::proj_struct(other.clone(), *name, slot))
                    .collect::<Vec<_>>();
                (&value.fields, fields, projections)
            }
            _ => return Ok(Step::Aside),
        };
        if telescope.len() != fields.len() {
            return Ok(Step::Aside);
        }

        let (actuals, targets) = match scrutinees {
            true => (fields.clone(), projections),
            false => (projections, fields.clone()),
        };
        let read = components(judge, &telescope, &actuals);
        self.unify_all(judge, Some(at), &actuals, &targets, read)
    }

    /// The equations of components, each its own: one that stands aside leaves its siblings to be decided, and only a clash ends them. Each is a part of `parent`, where it is one's, read as `read` reads it ([`components`]): at its type, naming what `parent` names and the components before it its entry names. The last is handed back unread ([`Step::Last`]), nothing being left to do here once it is read.
    fn unify_all<J: Judge>(
        &mut self,
        judge: &mut J,
        parent: Option<&At>,
        actuals: &[Term],
        targets: &[Term],
        read: Vec<(Option<Term>, Vec<usize>)>,
    ) -> Result<Step, J::Error> {
        let mut ids = Vec::with_capacity(actuals.len());
        let mut last = None;
        for ((actual, target), (type_, named)) in actuals.iter().zip(targets).zip(read) {
            if let Some(before) = last.take()
                && let Step::Clash = self.unify(judge, before)?
            {
                return Ok(Step::Clash);
            }
            let id = self.equation(parent.map(|parent| parent.id));
            let names = parent
                .into_iter()
                .flat_map(|parent| parent.names.iter().copied())
                .chain(named.iter().map(|position| ids[*position]))
                .collect();
            ids.push(id);
            last = Some(Equation {
                actual: actual.clone(),
                target: target.clone(),
                at: At { id, type_, names },
            });
        }

        Ok(last.map_or(Step::Ok, Step::Last))
    }

    /// `term` forced as a judgment forces it ([`Judge::force_asking`]), and a solved variable or field read it forces to read as its value, forced in turn. **Each solution is followed once**: one may lead back to its own variable ([`Unifier::reaches`]), which then stands as itself, the two being one value in the arm, as a run of reduction that comes back to where it was takes no equation's answer more ([`weak_head`](crate::weak_head())). A field read whose root is solved is read as the solution's field, which reduction takes from there.
    fn read<J: Judge>(&self, judge: &mut J, term: &Term) -> Result<Term, J::Error> {
        let mut followed = Vec::new();
        let mut term = self.forced(judge, term)?;
        while !followed.contains(&term)
            && let Some(value) = self
                .solution_of(&term)
                .or_else(|| self.field_solution_of(&term))
                .or_else(|| self.reads_a_solution(&term).then_some(&term))
        {
            let value = self.forced(judge, value)?;
            followed.push(mem::replace(&mut term, value));
        }

        Ok(term)
    }

    /// `term` with the solutions substituted all through it, forced and charged as [`Unifier::forced`] is.
    fn forced_through<J: Judge>(&self, judge: &mut J, term: &Term) -> Result<Term, J::Error> {
        judge.charge(Cost::STEP, term)?;
        judge.force_asking(&self.resolved(term))
    }

    /// `term` forced once, a solved root's field read off its solution. **Charged, for whoever reads a term may be read without end**: a solution may lead back to its own variable ([`Unifier::reaches`]), alone or beneath a constructor in each part of itself, and a judge may remember what it forced and charge nothing for it.
    fn forced<J: Judge>(&self, judge: &mut J, term: &Term) -> Result<Term, J::Error> {
        judge.charge(Cost::STEP, term)?;
        judge.force_asking(&self.rooted(term))
    }

    /// `term` with the solutions substituted where it is a projection whose head names one: the field of a solved root, which reduction reads off the solution.
    fn rooted(&self, term: &Term) -> Term {
        match &**term {
            Subterm::Proj(_) if self.names_a_solution(term, term) => self.resolved(term),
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

    fn field_solution_of(&self, term: &Term) -> Option<&Term> {
        self.fields
            .iter()
            .find(|(read, ..)| read == term)
            .map(|(_, value, _)| value)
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
        self.found += 1;

        // A root solved after one of its fields turns that field's equation into one between the solution's field and the value, read again with what is set aside, at what it was read at.
        let (turned, kept) = mem::take(&mut self.fields)
            .into_iter()
            .partition::<Vec<_>, _>(|(read, ..)| read.mentions_free(&name));
        self.fields = kept;
        for (read, value, at) in turned {
            self.set_aside(Equation {
                actual: self.resolved(&read),
                target: value,
                at,
            });
        }

        Ok(true)
    }

    /// The occurs check, read through what is in force: whether `name` is among the locals `value` reaches — those it names, closed under the solutions found, the definitions in scope ([`Driver::unfold`]), every refinement in force whose refined term names one, its value's locals joining ([`Driver::refined`]), and every field read equated so far that names one, its value's locals joining as well.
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
        let read = self
            .fields
            .iter()
            .map(|(read, value, _)| (read.clone(), value.clone()));
        let stands_for = self
            .refined
            .iter()
            .cloned()
            .chain(read)
            .chain(solved)
            .collect::<Vec<_>>();

        reached(driver, &stands_for, value, name)
    }

    /// The cycle rule: whether `value`, which `named` — a flexible variable or a field read — was not solved to, holds `named` as a proper part ([`Unifier::holds`]), so that no value of `named` is `value` and the case is unreachable.
    ///
    /// **A proof is met in no cycle.** Two proofs of one proposition are one value, so a proof that holds `h` is `h` wherever their two propositions are one: `(h, h)` and a literal of a structure of proofs as much as `wrap(h)`. The rule is asked where an equation the type names still stands, so `(P, h) ~ ({P, P}, (h, h))`, read as a cycle, would refute that two propositions that imply one another are one. What is asked is the type of `named`: the value it would have to be is at that type, and so is a proof where `named` is one. A type no sort is read of is not known to be data's, and the equation stands undecided.
    fn cycles<J: Judge>(
        &self,
        judge: &mut J,
        value: &Term,
        named: &Term,
    ) -> Result<bool, J::Error> {
        if !self.holds(judge, value, named)? {
            return Ok(false);
        }
        let Some(type_) = field_type(judge, named)? else {
            return Ok(false);
        };

        Ok(judge.is_proposition(&type_)? == Some(false))
    }

    /// Whether `value` holds `named` as a proper part, as it is written.
    ///
    /// The walk goes beneath the layers injectivity takes apart: a constructor of a relevant family, a tuple, a struct literal, and an element a word spells out, each part read as the walk reads a pair, forced and through the solutions. Met beneath one, `named` is a proper part of `value`. At the top, a word that spells out an element is longer than a chunk of it, and a successor of `named` is greater than `named`, however many it is under. That a sum is no smaller than its summand is a law, and no cycle is read off one. Anything else stops the walk: an application or a projection, whose value is no part of it as written; a proposition's constructor, which irrelevance identifies with any other proof; and a word's chunk beneath nothing, which may be the whole word.
    fn holds<J: Judge>(&self, judge: &mut J, value: &Term, named: &Term) -> Result<bool, J::Error> {
        let mut pending = vec![(value.clone(), false)];
        let mut seen = HashMap::new();

        while let Some((part, beneath)) = pending.pop() {
            if beneath && part == *named {
                return Ok(true);
            }
            if seen.insert(part.identity(), part.clone()).is_some() {
                continue;
            }

            let parts = match &*part {
                Subterm::Variant(variant) if relevance(&*judge, &variant.name) == Some(true) => {
                    variant.payload.clone()
                }
                Subterm::Tuple(tuple) => tuple.fields.clone(),
                Subterm::Struct(literal) => literal.fields.clone(),
                Subterm::Intrinsic(_) => {
                    let resolved = self.resolved(&part);
                    if !beneath && Nat::succeeds(&resolved, named) {
                        return Ok(true);
                    }
                    let Some(contents) = (match &*resolved {
                        Subterm::Intrinsic(intrinsic) => sequence_contents(intrinsic),
                        _ => None,
                    }) else {
                        continue;
                    };
                    if beneath || contents.spelled {
                        for chunk in &contents.chunks {
                            if self.read(judge, chunk)? == *named {
                                return Ok(true);
                            }
                        }
                    }
                    contents.elements
                }
                _ => Vec::new(),
            };
            for each in parts {
                pending.push((self.read(judge, &each)?, true));
            }
        }

        Ok(false)
    }

    /// Whether either side names a variable solved so far.
    fn names_a_solution(&self, actual: &Term, target: &Term) -> bool {
        let solved = Names::new(self.solutions.iter().map(|(name, _)| *name));
        actual.mentions_any(&solved) || target.mentions_any(&solved)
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
    fn idempotent(self) -> Vec<(Free, Term)> {
        let solved = Names::new(self.solutions.iter().map(|(name, _)| *name));
        let mut solutions = self.solutions;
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
