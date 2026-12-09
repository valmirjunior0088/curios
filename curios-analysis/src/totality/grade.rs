//! Grading a call: what its arguments are, measured against the caller's parameters under what the arms enclosing it established.
//!
//! Shared by every walk that finds calls — the elaborator's discovery [`Walk`](super::Walk), and the certifier's own typing walk — so a call is graded by one function whichever walk met it. What a walk contributes is its [`SizeContext`], built as it enters and leaves arms, and the arguments it saw at the call.

use {
    super::{APPLICATIONS_LIMIT, Call, Carriers, Case, PartShape, Segment, Shape, Tag, part_calls},
    crate::{Driver, constructed, forceable, relevance},
    curios_common::recurse,
    curios_core::{
        Bound, Build, CallMatrix, Free, FreeMonoid, Global, Intrinsic, Layer, Mention, Nat, Probe,
        Proj, Size, Struct, Subterm, Term, Tuple, Variant,
    },
    curios_num::Natural,
    curios_tracing::profile,
    std::collections::{BTreeMap, BTreeSet, HashMap},
};

/// How a binder stands to the parameters of the member whose body holds it, each parameter it is graded against beside the relation it bears to it: what a summary hands a lambda's binder ([`binder_bounds`]).
pub type Standing = Vec<(Free, Size)>;

/// Whether shape reading may force `term`.
///
/// [`forceable`] answers the two halves every analysis on this seam shares — whether the head could move, and whether the term is closed enough to reduce. This adds totality's own, and it is what bounds the read in place of a step count: **a term that holds a group is not read.** While a recursion is graded, a group whose totality is undecided stands for nothing: the group graded is opened over names no driver defines ([`open_parts`](super::open_parts)), and so is a group its bodies hold where the walk enters them, but a group written in a term a size is read through is one nothing has classified yet, which forcing the term would unfold, without end where it does not descend. One reached by unfolding a definition descends, since an item that encloses a group that does not descend is filed `Unfounded` and defined with no value, so the read stops on its own terms and never by spending the budget.
fn readable(term: &Term) -> bool {
    forceable(term) && !term.has_group()
}

/// How deep a refinement chain may be expanded.
///
/// Each nested `match` on a binder introduced by an outer arm adds one level — `/std/Str/utf8`'s `advanced` reaches three — so this is generous. It exists only so a pathological or cyclic refinement map cannot loop.
pub const EXPAND_FUEL: usize = 16;

/// The binder an arm refines for the size order, read off its scrutinee: the arm's case stands for what a binder scrutinee is within the arm. Where the scrutinee is an expression no binder stands for the case, and the case's own binders stand below the expression's value instead (`below_scrutinee`).
///
/// **An index inversion's solutions are no part of it.** A solution is an equation conversion concluded — [`solve_indices`](crate::solve_indices) is the one analysis that borrows a driver's conversion — and at a `Prop`-sorted type conversion is proof irrelevance, which every proof of a proposition satisfies. A target holding a proposition's constructor is therefore one spelling of the scrutinee among all of them, and a payload read below the binder through it grades below a value no reduction took apart. The size order reads what reduction took apart and nothing conversion concluded, which is the line [`Driver::force`] already draws by reducing plainly.
///
/// Both drivers read it here, so the rule has one home. What each supplies for itself is the case's shape: the discovery walk builds one from the binders it minted, and the certifier reads the arm's own spelling of the case value.
pub fn refined_by_arm(scrutinee: &Term) -> Option<Free> {
    match &**scrutinee {
        Subterm::Var(var) => var.as_free().cloned(),
        _ => None,
    }
}

/// The case the scrutinee `head` already is where it stands. A nominal match reads it as a value of its family as written ([`constructed`]), a binder standing for its argument read as that argument ([`SizeContext::stand`]), and only at a family whose constructors a value tells apart: at a proposition, irrelevance makes every case one value, and the certifier types each arm of a proposition's match. A binder an enclosing arm refined is read so by no nominal match, since a shape keeps no family to ask that of. Every other match reads it as the size context does ([`SizeContext::standing_case`]).
pub fn standing<D: Driver>(
    driver: &D,
    context: &SizeContext,
    head: &Term,
    nominal: bool,
) -> Option<Case> {
    if !nominal {
        return context.standing_case(head);
    }
    let (family, tag) = constructed(driver, context.argument_of(head))?;

    (relevance(driver, &family) == Some(true)).then_some(Case::Tag(Tag::Variant(tag)))
}

/// Whether the arm at `value`, its case's value as the arm states it, is one no reduction takes where the match on `head` stands: `head` already is another case than `value` is (`standing`). Its calls are none the term makes, which both checkers read so: the shared walk leaves the arm unwalked, and the certifier's typed walk types it recording no call.
pub fn ruled_out<D: Driver>(driver: &D, context: &SizeContext, head: &Term, value: &Term) -> bool {
    let Some(case) = context.standing_case(value) else {
        return false;
    };
    let nominal = matches!(case, Case::Tag(Tag::Variant(_)));

    standing(driver, context, head, nominal).is_some_and(|stands| stands != case)
}

/// The case a literal of `carrier` is as written: its identity, or a layer over whatever follows, which is not read.
fn written_layer(carrier: FreeMonoid, carriers: Carriers, term: &Term) -> Option<Case> {
    match carrier.uncons(Term::unwrap_or_clone(term.clone())) {
        Layer::Empty => Some(Case::Tag(Tag::Empty(carriers))),
        Layer::Cons { .. } => Some(Case::Run(carriers)),
        Layer::Stuck(_) => None,
    }
}

/// The shape each binder an arm opens stands at where its scrutinee is an expression, the expression read as `scrutinee`: strictly below the value the expression reads at or below, a case's binders being its value's children. `None` where the expression reads at or below no value a call is measured against, and the binders stand for nothing.
///
/// A case of an expression takes apart the expression's value as a case of a binder takes apart the binder's, so its binders stand below that value as a binder's payloads stand below the binder: a payload of a case on `x.next` is below `x`. The expression is read as a graded call reads its arguments, so nothing an index inversion concluded enters through it.
pub fn below_scrutinee(scrutinee: &Shape) -> Option<Shape> {
    match scrutinee {
        Shape::Atom(_) => Some(Shape::smaller(scrutinee.clone())),
        Shape::Smaller(below) | Shape::AtMost(below) => Some(Shape::Smaller(below.clone())),
        Shape::Node(..) | Shape::UnaryRun { .. } | Shape::ElemRun { .. } | Shape::Opaque => None,
    }
}

/// What the arms enclosing a position have established about the binders in scope: what each has been refined to, which are known nonzero, which boolean arms enclose it, and which are constructor payloads.
///
/// Built by whichever walk reaches the position — entered on the way into an arm and left on the way out, so knowledge never escapes the branch that established it — and read by [`grade`] at each call.
#[derive(Default)]
pub struct SizeContext {
    /// What each binder has been refined to by the arms enclosing the position being walked.
    refined: BTreeMap<Free, Shape>,
    /// The binders an enclosing `switch`'s default arm has established are not zero, its keys having named zero.
    ///
    /// This is what makes an arithmetic decrease sound rather than merely plausible: `n / k` is below `n` only when `n` is nonzero, and without the guard `let loop(n: Nat) -> Nat => loop(n / 10);` would be accepted while looping forever at zero.
    nonzero: BTreeSet<Free>,
    /// The boolean arms enclosing the position, innermost last: each scrutinee as written, with the case its arm took. What one rules zero out of is asked where a decrease needs it ([`Grader::nonzero`]), of the binder the decrease holds at `Nat`.
    guards: Vec<(Term, bool)>,
    /// The binders the enclosing arms on a proposition bound as constructor payloads.
    ///
    /// An application whose head is one of these reads as the payload itself, which is what grades `below(y, r)` below the `intro(x, below)` an arm refined the scrutinee to. A head bound anywhere else — a parameter, a lambda binder, a payload of a datum, which general recursion may have built — is not in the set and reads as any other application does.
    payloads: BTreeSet<Free>,
    /// What each binder of a lambda applied on the spot stands for, where a checker types the body with the binder in place rather than substituting the argument, as the certifier does: the argument as written, which a nominal match reads its scrutinee through (`standing`).
    arguments: BTreeMap<Free, Term>,
    /// The binders of a lambda a call hands a parameter its callee applies as a summary states ([`Applications`](curios_core::Applications)), each with how it stands to the caller's parameters it was graded against: what an application of the parameter hands it, wherever the callee applies it.
    assumed: BTreeMap<Free, Standing>,
    /// One entry per scope [`SizeContext::enter`] has opened and [`SizeContext::exit`] has yet to close.
    scopes: Vec<Undo>,
}

/// What one [`SizeContext::enter`] changed, so its [`SizeContext::exit`] puts back exactly that and nothing else.
///
/// Recorded on the way in rather than recomputed on the way out, because only the entering side can tell the difference that matters: a binder an outer arm had already refined, or already knew nonzero, must be left standing as that outer arm left it.
pub struct Undo {
    /// The refined binders, each with what it stood for before, empty when the scope refined nothing.
    refined: Vec<(Free, Option<Shape>)>,
    /// The binders this scope added to `nonzero`, empty when it added none — an already-known binder included.
    nonzero: Vec<Free>,
    /// Whether this scope pushed a boolean arm onto `guards`.
    guarded: bool,
    /// The binders this scope added to `payloads`, empty when it added none.
    payloads: Vec<Free>,
    /// The binders this scope assumed bounds of, each with what it stood for before.
    assumed: Vec<(Free, Option<Standing>)>,
    /// The binders this scope said stand for an argument, each with what it stood for before.
    arguments: Vec<(Free, Option<Term>)>,
}

impl SizeContext {
    /// The case `term` already is where it stands, read without reducing: a binder as the arms, the `let`s and the redexes around it left it standing, the binders it stands for followed and nothing beneath its head read, and a constructed value or a literal by its head as written. A term that computes its case shows none, as the certifier's rule for an arm never taken computes none.
    pub(super) fn standing_case(&self, term: &Term) -> Option<Case> {
        match &**term {
            Subterm::Var(var) => {
                let mut binder = var.as_free()?;
                for _ in 0..EXPAND_FUEL {
                    match self.refined.get(binder)? {
                        Shape::Atom(next) => binder = next,
                        shape => return shape.case(),
                    }
                }
                None
            }
            Subterm::Variant(Variant { tag, .. }) => Some(Case::Tag(Tag::Variant(tag.clone()))),
            Subterm::Intrinsic(Intrinsic::Bool(value)) => Some(Case::Tag(Tag::Bool(*value))),
            Subterm::Intrinsic(Intrinsic::Nat(_)) => {
                written_layer(FreeMonoid::Unary, Carriers::Unary, term)
            }
            Subterm::Intrinsic(Intrinsic::Bytes(_)) => {
                written_layer(FreeMonoid::Bytes, Carriers::Bytes, term)
            }
            Subterm::Intrinsic(Intrinsic::List { .. }) => {
                written_layer(FreeMonoid::List, Carriers::List, term)
            }
            _ => None,
        }
    }

    /// Enter an arm that establishes `binder` is `value`, that `nonzero` cannot be zero, and that `payloads` are the constructor's payloads — each where given.
    ///
    /// `value` is read as a shape against the context as it stands before the arm, which is where the value was built. A read the budget refuses opens nothing, so the refusal leaves the context as balanced as it found it.
    pub fn enter<D: Driver>(
        &mut self,
        driver: &mut D,
        refine: Option<(Free, &Term)>,
        nonzero: Option<Free>,
        payloads: Vec<Free>,
    ) -> Result<(), D::Error> {
        let refine = match refine {
            Some((binder, value)) => {
                let shape = Grader::new(driver, self).shape_of(value)?;
                Some((binder, shape))
            }
            None => None,
        };
        self.open(refine, nonzero, payloads);
        Ok(())
    }

    /// Enter a lambda's binder applied on the spot to `argument`: refined to the argument's shape as [`SizeContext::enter`] refines it, and standing for the argument as written (`SizeContext::argument_of`).
    pub fn stand<D: Driver>(
        &mut self,
        driver: &mut D,
        binder: Free,
        argument: &Term,
    ) -> Result<(), D::Error> {
        self.enter(driver, Some((binder, argument)), None, Vec::new())?;
        let previous = self.arguments.insert(binder, argument.clone());
        self.scopes
            .last_mut()
            .expect("the entry above opened a scope")
            .arguments
            .push((binder, previous));
        Ok(())
    }

    /// `term`, or where it is a binder standing for an argument ([`SizeContext::stand`]), that argument, followed to the end.
    pub(super) fn argument_of<'t>(&'t self, term: &'t Term) -> &'t Term {
        let mut at = term;
        while let Subterm::Var(var) = &**at
            && let Some(argument) = var.as_free().and_then(|free| self.arguments.get(free))
        {
            at = argument;
        }
        at
    }

    /// Enter an arm whose scrutinee is an expression: each of `binders`, the case's own, stands below the value `scrutinee` reads at or below (`below_scrutinee`), `scrutinee` read against the context as it stands before the arm. A read the budget refuses opens nothing, as [`SizeContext::enter`]'s does.
    pub fn enter_below<D: Driver>(
        &mut self,
        driver: &mut D,
        scrutinee: &Term,
        binders: &[Free],
    ) -> Result<(), D::Error> {
        let shape = Grader::new(driver, self).shape_of(scrutinee)?;
        let refines = below_scrutinee(&shape)
            .map(|below| {
                binders
                    .iter()
                    .map(|binder| (*binder, below.clone()))
                    .collect::<Vec<_>>()
            })
            .unwrap_or_default();
        self.open(refines, None, Vec::new());
        Ok(())
    }

    /// [`SizeContext::enter`] with each refinement already a shape — the discovery walk builds an arm's shape from the binders it opened.
    ///
    /// The three kinds of scoped knowledge open together because they close together: a `switch`'s default arm refines nothing *and* rules out zero, an arm on a proposition refines its scrutinee *and* binds payloads, and one bracket is one thing to keep balanced instead of three.
    pub(super) fn open(
        &mut self,
        refines: impl IntoIterator<Item = (Free, Shape)>,
        nonzero: Option<Free>,
        payloads: Vec<Free>,
    ) {
        // A binder that stands for another, bare — a lambda's binder applied on the spot to it — is one value with it wherever the lambda's body runs, so a case refining the one refines the other in the same bracket.
        let mut refined = Vec::new();
        for (binder, shape) in refines {
            let mut next = Some(binder);
            while let Some(binder) = next.take() {
                next = match self.refined.get(&binder) {
                    Some(Shape::Atom(stood_for))
                        if *stood_for != binder
                            && !refined.iter().any(|(seen, _)| seen == stood_for) =>
                    {
                        Some(*stood_for)
                    }
                    _ => None,
                };
                let previous = self.refined.insert(binder, shape.clone());
                refined.push((binder, previous));
            }
        }
        // Zero ruled out of a binder is ruled out of what it stands for bare, in the same bracket, for the reason a case refining the one refines the other.
        let mut ruled = Vec::new();
        let mut next = nonzero;
        while let Some(atom) = next.take() {
            if self.nonzero.insert(atom) {
                ruled.push(atom);
            }
            next = match self.refined.get(&atom) {
                Some(Shape::Atom(stood_for))
                    if *stood_for != atom && !ruled.contains(stood_for) =>
                {
                    Some(*stood_for)
                }
                _ => None,
            };
        }
        let nonzero = ruled;
        let payloads = payloads
            .into_iter()
            .filter(|binder| self.payloads.insert(*binder))
            .collect();

        self.scopes.push(Undo {
            refined,
            nonzero,
            guarded: false,
            payloads,
            assumed: Vec::new(),
            arguments: Vec::new(),
        });
    }

    /// Open a scope inside a boolean arm of `scrutinee` that took `taken`. Nothing is read here: the scrutinee is asked only where a decrease under the arm needs its operand nonzero, which is where that operand is known to be a `Nat`.
    pub fn guard(&mut self, scrutinee: &Term, taken: bool) {
        self.guards.push((scrutinee.clone(), taken));
        self.scopes.push(Undo {
            refined: Vec::new(),
            nonzero: Vec::new(),
            guarded: true,
            payloads: Vec::new(),
            assumed: Vec::new(),
            arguments: Vec::new(),
        });
    }

    /// Open a scope in which each of `bounds`' binders stands to the caller's parameters as it states ([`binder_bounds`]): the body of a lambda handed where its callee applies it.
    pub fn assume(&mut self, bounds: Vec<(Free, Standing)>) {
        let assumed = bounds
            .into_iter()
            .map(|(binder, bound)| (binder, self.assumed.insert(binder, bound)))
            .collect();
        self.scopes.push(Undo {
            refined: Vec::new(),
            nonzero: Vec::new(),
            guarded: false,
            payloads: Vec::new(),
            assumed,
            arguments: Vec::new(),
        });
    }

    /// Close the innermost open scope, putting back exactly what its [`SizeContext::enter`] recorded.
    pub fn exit(&mut self) {
        let undo = self
            .scopes
            .pop()
            .expect("every exit is bracketed with its own enter");

        for (binder, previous) in undo.refined.into_iter().rev() {
            match previous {
                Some(previous) => self.refined.insert(binder, previous),
                None => self.refined.remove(&binder),
            };
        }
        for atom in undo.nonzero {
            self.nonzero.remove(&atom);
        }
        if undo.guarded {
            self.guards.pop();
        }
        for binder in undo.payloads {
            self.payloads.remove(&binder);
        }
        for (binder, previous) in undo.arguments.into_iter().rev() {
            match previous {
                Some(previous) => self.arguments.insert(binder, previous),
                None => self.arguments.remove(&binder),
            };
        }
        for (binder, previous) in undo.assumed.into_iter().rev() {
            match previous {
                Some(previous) => self.assumed.insert(binder, previous),
                None => self.assumed.remove(&binder),
            };
        }
    }

    /// Whether every scope entered has been left.
    pub fn is_balanced(&self) -> bool {
        self.scopes.is_empty()
    }

    /// How many scopes are open — a mark [`SizeContext::exit_to`] returns to.
    pub fn depth(&self) -> usize {
        self.scopes.len()
    }

    /// Close every scope opened since `depth` was the [`SizeContext::depth`], innermost first — for a walk that brackets scopes by marks rather than pairing each entry with its exit.
    pub fn exit_to(&mut self, depth: usize) {
        while self.scopes.len() > depth {
            self.exit();
        }
    }
}

/// Grade a call from the member whose parameters are `params` to a member taking `callee_arity` parameters, with `arguments`, under `context`: each argument against each parameter, as strictly smaller, equal, or unrelated.
pub fn grade<D: Driver>(
    driver: &mut D,
    context: &SizeContext,
    caller: usize,
    params: &[Free],
    callee: usize,
    callee_arity: usize,
    arguments: &[Term],
) -> Result<Call, D::Error> {
    profile!("grade");
    let mut grader = Grader::new(driver, context);
    let mut matrix = CallMatrix::unknown(params.len(), callee_arity);

    let expanded = params
        .iter()
        .map(|param| grader.expand(param, EXPAND_FUEL))
        .collect::<Vec<_>>();
    // A binder a summary bounds is graded against as a parameter is, and what an argument is of it composes with where it stands to the caller's: `f(c)` with `c` below `t` is below `t`, and so is a payload an arm takes `c` apart into.
    let bounded = context
        .assumed
        .iter()
        .filter_map(|(binder, bound)| {
            let rows = bound
                .iter()
                .filter_map(|(param, size)| Some((params.iter().position(|p| p == param)?, *size)))
                .collect::<Vec<_>>();
            (!rows.is_empty()).then(|| (grader.expand(binder, EXPAND_FUEL), rows))
        })
        .collect::<Vec<_>>();

    for (column, argument) in arguments.iter().enumerate().take(callee_arity) {
        let shape = grader.shape_of(argument)?;
        for (row, parameter) in expanded.iter().enumerate() {
            matrix.set(row, column, shape.against(parameter));
        }
        for (binder, rows) in &bounded {
            let below = shape.against(binder);
            for (row, bound) in rows {
                let through = below.compose(*bound);
                matrix.set(*row, column, matrix.entry(*row, column).join(through));
            }
        }
    }

    Ok(Call {
        caller,
        callee,
        matrix,
    })
}

/// How a callee applies one argument a call hands it, graded against the caller's parameters: every application of the argument itself, and of each field path of it, as the callee's summary states them ([`Applications`](curios_core::Applications)).
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Applied {
    pub itself: Vec<CallMatrix>,
    pub fields: Vec<(Vec<usize>, Vec<CallMatrix>)>,
}

impl Applied {
    /// What the value at `slot` of a record handed here is handed: the applications of that field, and of each path under it.
    pub fn field(&self, slot: usize) -> Applied {
        let mut field = Applied::default();
        for (path, applied) in &self.fields {
            match path.split_first() {
                Some((first, [])) if *first == slot => field.itself.extend(applied.iter().cloned()),
                Some((first, rest)) if *first == slot => {
                    field.fields.push((rest.to_vec(), applied.clone()))
                }
                _ => {}
            }
        }
        field
    }

    /// What a record is handed where the field at `path` of it is handed this: each application of that field, and of each path under it, at `path` followed by its own. The inverse of [`Applied::field`].
    pub fn under(&self, path: &[usize]) -> Applied {
        if path.is_empty() {
            return self.clone();
        }
        let mut fields = Vec::with_capacity(self.fields.len() + 1);
        if !self.itself.is_empty() {
            fields.push((path.to_vec(), self.itself.clone()));
        }
        for (rest, applied) in &self.fields {
            fields.push(([path, rest.as_slice()].concat(), applied.clone()));
        }
        Applied {
            itself: Vec::new(),
            fields,
        }
    }

    /// Whether nothing applies the argument or any field of it.
    pub fn is_empty(&self) -> bool {
        self.itself.is_empty() && self.fields.iter().all(|(_, applied)| applied.is_empty())
    }

    /// What an argument two routes reach is handed, `own` by the call it is an argument of and `within` by the definition that call's application is handed to in turn: every application either states, and nothing where either states nothing. A route that states nothing may run the argument in a way no summary holds, whatever the other states, so the argument is then walked as any term is, every call in it counted. The one statement of it, for both checkers.
    pub fn by_both(own: Option<Applied>, within: Option<Applied>) -> Option<Applied> {
        Some(within?.beside(own?))
    }

    /// `self` with every application `other` states beside its own.
    pub fn beside(mut self, other: Applied) -> Applied {
        self.itself.extend(other.itself);
        for (path, applied) in other.fields {
            match self.fields.iter_mut().find(|(at, _)| *at == path) {
                Some((_, held)) => held.extend(applied),
                None => self.fields.push((path, applied)),
            }
        }
        self
    }
}

/// What becomes of the record a call of a definition's leading lambdas answers, for [`handed`]: where nothing reads it as a callee's summary states, it escapes, and any field lambda of it may be called at anything.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Answer {
    /// Nothing states what becomes of it.
    Escapes,
    /// It is handed to a definition whose summary states how it applies what it is handed ([`handed_within`]), which says which of its parts are called.
    Held,
}

/// What a call of `callee` along `steps`, from a member whose parameters are `params`, hands each argument the steps apply at a parameter the parts the call runs apply as their summaries state ([`Applications`](curios_core::Applications)): every matrix grading an application of that parameter, or of a field of it, against `params`, through what the call hands each part under `context`.
///
/// The parts are read off the path as a member's are ([`part_calls`]): the part the path reaches, with the leading lambdas where the path follows a field, since they answer the record the field is read from; and where the path reaches no field lambda and the record it stands at escapes, every field lambda under where it stands, at arguments nothing is known of past the ones the path hands it. A path that stops at a field no part lies at is a call of the leading lambdas alone, whose summary states what they put there.
///
/// `None` at a position a part the call runs summarizes nothing at, and at every position where nothing is filed of `callee`; an [`Applied`] holding nothing at one every part the call runs states and none applies.
pub fn handed<D: Driver>(
    driver: &mut D,
    context: &SizeContext,
    params: &[Free],
    callee: &Global,
    steps: &[Segment],
    answer: Answer,
) -> Result<Vec<Option<Applied>>, D::Error> {
    let arguments = steps
        .iter()
        .flat_map(Segment::arguments)
        .cloned()
        .collect::<Vec<_>>();
    let mut handed = vec![None; arguments.len()];
    let Some(applications) = driver.applications(callee) else {
        return Ok(handed);
    };
    let shapes = applications
        .parts()
        .iter()
        .map(|part| PartShape {
            member: 0,
            path: part.path().to_vec(),
            arity: part.arity(),
        })
        .collect::<Vec<_>>();
    let Some(base) = shapes.iter().position(|shape| shape.path.is_empty()) else {
        return Ok(handed);
    };
    let mut runs = part_calls(&shapes, 0, steps);
    if answer == Answer::Held {
        runs.retain(|(part, _)| *part == base);
    }
    // Each part the call runs, with how many of the call's arguments it is handed: the leading lambdas' where they answer the record, all of them where the path reaches a part, and those before where the record escapes.
    let runs = runs
        .into_iter()
        .map(|(part, given)| (&applications.parts()[part], given.len()))
        .collect::<Vec<_>>();
    let applies = |position: usize| {
        runs.iter().any(|(part, count)| {
            position < *count
                && (part.of(position).is_some_and(|applied| !applied.is_empty())
                    || part
                        .fields_of(position)
                        .any(|(_, applied)| !applied.is_empty()))
        })
    };
    // A position every part the call runs states, and none applies, is handed as applied nowhere, with no call to grade.
    for (position, handed) in handed.iter_mut().enumerate() {
        let mut running = runs
            .iter()
            .filter(|(_, count)| position < *count)
            .peekable();
        if !applies(position)
            && running.peek().is_some()
            && running.all(|(part, _)| part.of(position).is_some())
        {
            *handed = Some(Applied::default());
        }
    }
    if !(0..arguments.len()).any(applies) {
        return Ok(handed);
    }
    let call = grade(driver, context, 0, params, 0, arguments.len(), &arguments)?.matrix;
    for (position, handed) in handed.iter_mut().enumerate() {
        if !applies(position) {
            continue;
        }
        let mut gathered = Some(Applied::default());
        for (part, count) in runs.iter().filter(|(_, count)| position < *count) {
            // What the call hands the part: the arguments it is handed up to its parameters, and nothing past them; an argument past them goes to what the part answers, which no summary states.
            let count = (*count).min(part.arity());
            let into = call
                .first(count)
                .beside(&CallMatrix::unknown(params.len(), part.arity() - count))
                .expect("the same rows");
            let through = |applied: &[CallMatrix]| {
                applied
                    .iter()
                    .map(|application| into.compose(application))
                    .collect::<Option<Vec<_>>>()
            };
            let reached = part.of(position).and_then(through).and_then(|itself| {
                let fields = part
                    .fields_of(position)
                    .map(|(path, applied)| Some((path.to_vec(), through(applied)?)))
                    .collect::<Option<Vec<_>>>()?;
                Some(Applied { itself, fields })
            });
            gathered = gathered
                .zip(reached)
                .map(|(held, reached)| held.beside(reached));
        }
        *handed = gathered;
    }

    Ok(handed)
}

/// What an application of `callee` to `given`, every argument its leading lambdas take, hands each of them where the application is itself handed to a definition that applies it as `applied` grades against `params`, under `context`: `List`'s witness applied to a member, handed to `List`'s witness in turn.
///
/// Each application of a field of what the application answers is a call of `callee`'s part at that path: the leading lambdas' parameters handed `given`, graded as a call's are, and the field lambda's after them as the application grades them. What that part's summary states it applies of a parameter is what the argument there is handed in turn, through that call ([`Applications`](curios_core::Applications)). A field no part lies at holds what the leading lambdas put there as they answered, every use of an argument in making it stated in their own summary, which the application's own call hands ([`handed`]), so applying it hands the argument nothing more.
///
/// `None` where this says nothing of the application, which is then walked as it was: where what it answers is itself applied, a call of no part, where nothing is filed of `callee`, and where `given` does not fill its leading lambdas. `None` at a position where it claims nothing, the argument there walked as any term is: where a part its application reaches does not fill it or does not see every use of the parameter, and where the applications outgrow their bound.
pub fn handed_within<D: Driver>(
    driver: &mut D,
    context: &SizeContext,
    params: &[Free],
    callee: &Global,
    given: &[Term],
    applied: &Applied,
) -> Result<Option<Vec<Option<Applied>>>, D::Error> {
    if !applied.itself.is_empty() {
        return Ok(None);
    }
    let Some(applications) = driver.applications(callee) else {
        return Ok(None);
    };
    let Some(leading) = applications
        .part(&[])
        .filter(|leading| leading.arity() == given.len())
    else {
        return Ok(None);
    };
    let own = grade(driver, context, 0, params, 0, given.len(), given)?.matrix;

    let mut handed = vec![Some(Applied::default()); given.len()];
    let applied = applied
        .fields
        .iter()
        .filter(|(_, matrices)| !matrices.is_empty());
    for (path, matrices) in applied {
        let part = applications.part(path);
        // The calls of the part this field's applications make.
        let calls = part.and_then(|part| {
            matrices
                .iter()
                .map(|matrix| {
                    own.beside(matrix)
                        .filter(|call| call.columns() == part.arity())
                })
                .collect::<Option<Vec<_>>>()
        });
        for (position, slot) in handed.iter_mut().enumerate() {
            let through = match (part, &calls) {
                // A field no part lies at holds what the leading lambdas put there, whose own summary states every use of the argument in making it.
                (None, _) => leading.of(position).map(|_| Applied::default()),
                (Some(_), None) => None,
                (Some(part), Some(calls)) => {
                    let through = |applied: &[CallMatrix]| {
                        calls
                            .iter()
                            .flat_map(|call| {
                                applied.iter().map(|application| call.compose(application))
                            })
                            .collect::<Option<BTreeSet<_>>>()
                            .filter(|matrices| matrices.len() <= APPLICATIONS_LIMIT)
                            .map(|matrices| matrices.into_iter().collect::<Vec<_>>())
                    };
                    part.of(position).and_then(through).and_then(|itself| {
                        let fields = part
                            .fields_of(position)
                            .map(|(path, applied)| Some((path.to_vec(), through(applied)?)))
                            .collect::<Option<Vec<_>>>()?;
                        Some(Applied { itself, fields })
                    })
                }
            };
            *slot = slot
                .take()
                .zip(through)
                .map(|(held, through)| held.beside(through));
        }
    }

    Ok(Some(handed))
}

/// How each of `binders`, a lambda's handed where its callee applies it as `handed` grades, stands to `params`: at each parameter, what every application establishes of the binder at its place, and nothing where one hands it less than that.
pub fn binder_bounds(
    handed: &[CallMatrix],
    params: &[Free],
    binders: &[Free],
) -> Vec<(Free, Standing)> {
    binders
        .iter()
        .enumerate()
        .map(|(column, binder)| {
            let bound = params
                .iter()
                .enumerate()
                .filter_map(|(row, param)| {
                    let size = handed
                        .iter()
                        .map(|application| match column < application.columns() {
                            true => application.entry(row, column),
                            false => Size::Unknown,
                        })
                        .min()
                        .unwrap_or(Size::Unknown);
                    (size != Size::Unknown).then_some((*param, size))
                })
                .collect::<Vec<_>>();
            (*binder, bound)
        })
        .filter(|(_, bound)| !bound.is_empty())
        .collect()
}

/// The reader of terms as sizes: a checker to force through, the context the arms established, and what it has read.
pub struct Grader<'a, D: Driver> {
    driver: &'a mut D,
    context: &'a SizeContext,
    /// The shape of each term read so far. The context stands for as long as the reader does, so a term reads as one shape however often it is met: an argument that holds a subterm twice — sixty `let`s each pairing the one before it with itself, handed whole to the member — is read in its size, where a reading per occurrence builds every path through it.
    read: HashMap<Term, Shape>,
}

impl<'a, D: Driver> Grader<'a, D> {
    /// A reader under `context` that has read nothing.
    pub fn new(driver: &'a mut D, context: &'a SizeContext) -> Self {
        Self {
            driver,
            context,
            read: HashMap::new(),
        }
    }

    /// The value a binder currently stands for, following the refinements the enclosing arms established.
    pub fn expand(&self, var: &Free, fuel: usize) -> Shape {
        if fuel == 0 {
            return Shape::Atom(*var);
        }
        match self.context.refined.get(var) {
            None => Shape::Atom(*var),
            Some(shape) => self.expand_shape(shape, fuel - 1),
        }
    }

    fn expand_shape(&self, shape: &Shape, fuel: usize) -> Shape {
        // With room to recurse: a shape is as deep as the value it was read off.
        recurse(|| match shape {
            Shape::Atom(var) => self.expand(var, fuel),
            // Left as read: the value each holds was read where its operand stood, and a refinement made since is no part of that claim.
            Shape::Smaller(_) | Shape::AtMost(_) => shape.clone(),
            Shape::Opaque => Shape::Opaque,
            Shape::Node(tag, kids) => Shape::node(
                tag.clone(),
                kids.iter().map(|kid| self.expand_shape(kid, fuel)),
            ),
            // Rebuilt through the constructors so a tail that expands into a run of the same carrier merges back into one canonical run.
            Shape::UnaryRun { count, tail } => {
                Shape::unary_run(count.clone(), self.expand_shape(tail, fuel))
            }
            Shape::ElemRun {
                carrier,
                heads,
                tail,
            } => Shape::elem_run(
                *carrier,
                heads
                    .iter()
                    .map(|head| self.expand_shape(head, fuel))
                    .collect(),
                self.expand_shape(tail, fuel),
            ),
        })
    }

    /// Read a term as a constructor tree.
    ///
    /// A constructor, a free-monoid layer, and a recognised arithmetic decrease read directly; everything else goes to [`Grader::unfolded_shape`], which sees through the definitions standing between a term and its shape. That fallback carries most of what the size order knows — an operator resolves a witness, so even `n - 1` reaches here as a projection — and it is not bounded by a step count; see [`readable`] for what bounds it instead.
    ///
    /// Each term is read once ([`Grader::read`]): a binder is looked up as it stands, and anything else is remembered.
    pub fn shape_of(&mut self, term: &Term) -> Result<Shape, D::Error> {
        if let Subterm::Var(var) = &**term {
            return Ok(match var.as_free() {
                Some(free) => self.expand(free, EXPAND_FUEL),
                None => Shape::Opaque,
            });
        }
        if let Some(read) = self.read.get(term) {
            return Ok(read.clone());
        }
        // With room to recurse: a value is read to its depth, a field of a record reading the record and then its fields, each of which may be a field read again.
        let shape = recurse(|| self.shape_read(term))?;
        self.read.insert(term.clone(), shape.clone());

        Ok(shape)
    }

    /// [`Grader::shape_of`] for a term that is no binder and has not been read.
    fn shape_read(&mut self, term: &Term) -> Result<Shape, D::Error> {
        Ok(match &**term {
            Subterm::Variant(Variant { tag, payload, .. }) => {
                let kids = self.shapes_of(payload)?;
                Shape::node(Tag::Variant(tag.clone()), kids)
            }

            Subterm::Struct(Struct { name, fields, .. }) => {
                let kids = self.shapes_of(fields)?;
                Shape::node(Tag::Struct(*name), kids)
            }

            Subterm::Tuple(Tuple { fields, .. }) => {
                let kids = self.shapes_of(fields)?;
                Shape::node(Tag::Tuple, kids)
            }

            Subterm::Intrinsic(Intrinsic::Bool(value)) => Shape::node(Tag::Bool(*value), []),

            Subterm::Intrinsic(Intrinsic::Nat(_)) => self.monoid_shape(FreeMonoid::Unary, term)?,

            Subterm::Intrinsic(
                Intrinsic::Bytes(_)
                | Intrinsic::BytesAppend { .. }
                | Intrinsic::BytesConcat { .. }
                | Intrinsic::BytesSlice { .. },
            ) => self.monoid_shape(FreeMonoid::Bytes, term)?,

            Subterm::Intrinsic(
                Intrinsic::List { .. }
                | Intrinsic::ListAppend { .. }
                | Intrinsic::ListConcat { .. }
                | Intrinsic::ListSlice { .. },
            ) => self.monoid_shape(FreeMonoid::List, term)?,

            // An element a list read hands out is one of the list's, below it as a case of the list hands one out; read out of a list literal it is whichever element the index picks, which nothing here reads.
            Subterm::Intrinsic(Intrinsic::ListGet { list, .. }) => {
                let list = self.shape_of(list)?;
                below_scrutinee(&list).unwrap_or(Shape::Opaque)
            }

            // Arithmetic descent. Both operations are monotone and floor-like on Core's unbounded `Nat` — `NatDiv` folds through `Natural` division and `NatSub` truncates at zero — so each is below its left operand whenever that operand is nonzero.
            Subterm::Intrinsic(Intrinsic::NatDiv {
                dividend: left,
                divisor: right,
                ..
            }) => self.arithmetic_shape(left, right, &Natural::from(2usize))?,

            Subterm::Intrinsic(Intrinsic::NatSub(left, right)) => {
                self.arithmetic_shape(left, right, &Natural::from(1usize))?
            }

            // A record is the node of its fields, by eta, so a field of one is strictly below it, and a field of a proof record ranks below the record as each of its least derivation's premises does: a projection of a record literal reads as its field, and one of a binder, or of what is already below one, as below that binder. A field applied is read no further, a record being no family whose function-typed fields sizing keeps below it.
            Subterm::Proj(Proj { head, field }) => {
                let slot = field.slot();
                match self.shape_of(head)? {
                    Shape::Node(Tag::Tuple | Tag::Struct(_), kids) if slot < kids.len() => {
                        kids[slot].clone()
                    }
                    atom @ Shape::Atom(_) => Shape::smaller(atom),
                    Shape::Smaller(below) => Shape::Smaller(below),
                    _ => self.unfolded_shape(term)?,
                }
            }

            // An application of a proposition's constructor payload reads as the payload it came from: a function-typed payload of a proof is a branching node whose children are its applications, so `below(y, r)` grades below `intro(x, below)` for the reason `below` does. The head is read through the same refinement expansion a parameter gets, so a payload bound by a nested pattern reads the same. Any other head — a parameter, a lambda binder, a global — falls through to unfolding.
            Subterm::Apply(_) => {
                if let Some(Mention::Local(free)) = term.head_name()
                    && self.context.payloads.contains(&free)
                {
                    return Ok(self.expand(&free, EXPAND_FUEL));
                }
                self.unfolded_shape(term)?
            }

            _ => self.unfolded_shape(term)?,
        })
    }

    /// Each of `terms` read as a shape, in order.
    fn shapes_of(&mut self, terms: &[Term]) -> Result<Vec<Shape>, D::Error> {
        terms.iter().map(|term| self.shape_of(term)).collect()
    }

    /// Read `left op right` as below the value `left` is, or at most it.
    ///
    /// `least` is the smallest literal right-hand operand that makes the operation strictly decreasing: `2` for division, because `n / 1` is `n`, and `1` for subtraction, because `n - 0` is `n`. A non-literal operand or an operand below `least` reads as unread. A left side known nonzero — a binder an arm ruled zero out of, a successor run, or already a decrease — makes a decrease; any other is at most what it was, as a fixed point at zero.
    fn arithmetic_shape(
        &mut self,
        left: &Term,
        right: &Term,
        least: &Natural,
    ) -> Result<Shape, D::Error> {
        let Some(divisor) = right.as_nat().and_then(|nat| nat.to_natural()) else {
            return Ok(Shape::Opaque);
        };
        if divisor < *least {
            return Ok(Shape::Opaque);
        }
        let shape = self.shape_of(left)?;
        // `n` itself, and an arm has ruled out zero.
        if let Shape::Atom(atom) = &shape
            && self.nonzero(atom)?
        {
            return Ok(Shape::smaller(shape));
        }
        Ok(match shape {
            // A successor run is not zero by its shape: `n` where an arm refined it to `pred + 1`, or what a case equation rewrote it to.
            run @ Shape::UnaryRun { .. } => Shape::smaller(run),
            // Already below `below`, or at most `above`, and these operations never grow: dividing or subtracting again keeps it so.
            Shape::Smaller(below) => Shape::Smaller(below),
            Shape::AtMost(above) => Shape::AtMost(above),
            Shape::Opaque => Shape::Opaque,
            // Not known nonzero, so possibly zero, where the operation is a fixed point, and never above `left`: what a parameter `left` is below is above it too. A case equation is where this is met, `(x + 1) - 2` cancelling to `x - 1` before it is read.
            operand => Shape::at_most(operand),
        })
    }

    /// Decode a whole free-monoid prefix into one packed run over the shape of whatever stops the peel.
    ///
    /// The run mirrors the carrier's own representation instead of re-expanding it: a `Nat`'s successor count is read wholesale off the packed spine, and a `Bytes`/`List` prefix is peeled breadth-wise into one head vector. One node per layer would recurse — in construction and in every later comparison — as deep as the literal is large, and a `Nat` literal's value is unbounded by the source that spelled it.
    fn monoid_shape(&mut self, carrier: FreeMonoid, term: &Term) -> Result<Shape, D::Error> {
        let carriers = match carrier {
            FreeMonoid::Unary => {
                return match &**term {
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) => {
                        Ok(Shape::node(Tag::Empty(Carriers::Unary), []))
                    }
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(spine, inner))) => {
                        Ok(Shape::unary_run(spine.clone(), self.shape_of(inner)?))
                    }
                    _ => self.unfolded_shape(term),
                };
            }
            FreeMonoid::Bytes => Carriers::Bytes,
            FreeMonoid::List => Carriers::List,
        };

        let mut heads = Vec::new();
        let mut rest = Term::unwrap_or_clone(term.clone());
        loop {
            match carrier.uncons(rest) {
                Layer::Empty => {
                    break Ok(Shape::elem_run(
                        carriers,
                        heads,
                        Shape::node(Tag::Empty(carriers), []),
                    ));
                }
                Layer::Cons { head, tail } => {
                    if let Some(head) = head {
                        heads.push(self.shape_of(&head)?);
                    }
                    rest = Term::unwrap_or_clone(tail);
                }
                Layer::Stuck(stuck) => {
                    let stuck = Term::from(stuck);
                    let tail = match heads.is_empty() {
                        // Nothing peeled: the whole term is what stuck, and dispatching it back through `shape_of` would land right here again — force it instead.
                        true => self.unfolded_shape(&stuck)?,
                        // The remainder after a peeled prefix is an arbitrary term — a binder, another literal spelling, an application — and gets the full dispatch.
                        false => self.shape_of(&stuck)?,
                    };
                    break Ok(Shape::elem_run(carriers, heads, tail));
                }
            }
        }
    }

    /// Unfold weak-head steps until the term reads as a shape, or stops moving.
    ///
    /// Definitions stand between a term and its constructor shape, and no enumeration of *which* closes the set: witness projections (an operator resolves a witness, so `n - 1` arrives as `(w).0(n, 1)`), `/sys` intrinsic wrappers and ordinary definitions all do. Unfolding is uniform over all of them because δ and β preserve meaning: a decrease visible after unfolding is a decrease in the term's value.
    ///
    /// There is no step count. Termination rests on what this pass is handed rather than on a budget: every walk that grades a call has typed the terms it reads before asking — the discovery walk runs after the bodies are checked, and the certifier grades a call once its arguments are — positivity refuses a negative occurrence, and the universe hierarchy refuses `Type : Type` — so a well-typed rec-free term normalizes. [`readable`] keeps `rec` out, and the checker's own reduction budget remains the backstop for anything that still fails to settle: the force is a [`Probe`], so a term with no reading is opaque and the budget's refusal propagates as the analysis's own.
    ///
    /// A count here would bound *re-entries* rather than unfoldings: [`Driver::force`] is a full weak-head normalization, so it walks an entire forwarder chain in one call. The stated condition above is what bounds the read instead, and no verdict in the corpus depends on a number.
    fn unfolded_shape(&mut self, term: &Term) -> Result<Shape, D::Error> {
        if !readable(term) {
            return Ok(Shape::Opaque);
        }
        let Some(reduced) = self.driver.force_graded(term).probed()? else {
            return Ok(Shape::Opaque);
        };
        if reduced == *term {
            return Ok(Shape::Opaque);
        }
        self.shape_of(&reduced)
    }

    /// Whether the arms enclosing the position rule zero out of `atom`, the operand of a decrease: a `switch`'s default arm whose keys named zero, or a boolean arm whose scrutinee, `atom` put to zero, computes the case the arm did not take. Were `atom` zero in such an arm, its scrutinee would be that value, which is not the arm's case; so it is not zero there, whatever else the arm holds.
    ///
    /// A binder standing bare for `atom` is the same value, so zero is put for it too. Asked by reduction alone, through the same [`Probe`] [`Grader::shape_of`] reads a size through, and no relation is read off the scrutinee's spelling: the false arm of `n < 10` and of `n == 0`, the true arm of `n != 0`, of `n > 0` and of `i < n` for `n`, and a guard a definition of the program computes are read alike. It is asked only here, of an operand its operation holds at `Nat`, which is what makes zero a value of its type; a scrutinee whose value at zero is stuck rules nothing out.
    fn nonzero(&mut self, atom: &Free) -> Result<bool, D::Error> {
        let context = self.context;
        if context.nonzero.contains(atom) {
            return Ok(true);
        }
        let zero = Term::intrinsic(Intrinsic::Nat(Nat::Zero));
        for (scrutinee, taken) in context.guards.iter().rev() {
            let same: Vec<(Free, Term)> = scrutinee
                .mentions()
                .locals()
                .filter(|binder| {
                    *binder == atom
                        || matches!(self.expand(binder, EXPAND_FUEL), Shape::Atom(stood) if stood == *atom)
                })
                .map(|binder| (*binder, zero.clone()))
                .collect();
            if same.is_empty() {
                continue;
            }
            let at_zero = scrutinee.substitute(&same);
            // Not [`readable`]'s gate, whose [`forceable`] reads an intrinsic as weak-head normal, as a builder leaves one: zero put for an operand makes a redex no builder folded, `NatEql(0, 0)`, so the scrutinee is forced whatever its head, under the rest of the gate.
            if at_zero.reach() != 0 || at_zero.has_group() {
                continue;
            }
            let Some(reduced) = self.driver.force_graded(&at_zero).probed()? else {
                continue;
            };
            if reduced.as_bool() == Some(!taken) {
                return Ok(true);
            }
        }
        Ok(false)
    }
}
