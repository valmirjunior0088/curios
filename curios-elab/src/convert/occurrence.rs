//! Reading a term for the shapes solving branches on: an abstraction of a subject's occurrences, a term rebuilt by the types its places state, and the three metavariable tests that decide whether a problem can be attempted at all.

use {
    crate::{
        Context, Error, KeyHead, MatchWaits, waits_on_unsolved_metavar, zonk_solved_term_metas,
    },
    curios_common::recurse,
    curios_core::{
        Apply, Bound, Build, Free, Intrinsic, Metavar, Nat, Probe, Subterm, Term, Traverse, Visit,
    },
    std::collections::HashMap,
};

/// Replace every occurrence of a subject term in `t` — matched by the same term equality conversion uses, at any depth (binder names are entropy-fresh, so a free-named subject cannot be captured by an inner scope) — with its birth binder's name. Top-down: an outer match wins and is not descended into. Subjects are pairwise distinct by construction, so the match is unambiguous.
///
/// Memoized on node identity: the answer at a node is a function of the node and the subjects alone, and a candidate is a reduct, whose tree can be exponential in its depth.
pub fn abstract_occurrences(t: &Term, subjects: &[(Term, Free)]) -> Term {
    if let Some((_, name)) = subjects.iter().find(|(s, _)| s == t) {
        return Term::free_var(name);
    }

    let owned = subjects.to_vec();
    t.traverse(&mut Visit::rewriting_shared(Box::new(
        move |_, term: &Term| {
            owned
                .iter()
                .find(|(s, _)| s == term)
                .map(|(_, name)| Term::free_var(name))
        },
    )))
}

/// `Some(metavar)` iff `term` is an unsolved bare metavariable head. (`reduce` already resolves solved metavariables, so a metavariable surviving to weak-head normal form is necessarily unsolved.)
pub fn as_metavar(term: &Term) -> Option<&Metavar> {
    match &**term {
        Subterm::Metavar(metavar) => Some(metavar),
        _ => None,
    }
}

/// `true` iff a match scrutinee is stuck on a metavariable itself — bare, or an application headed by one. This is the side that could not reduce, so its stuck layer may trail the partner's; decomposing across that misalignment is what the match-match gate above forbids.
pub fn flex_scrutinee(term: &Term) -> bool {
    match &**term {
        Subterm::Metavar(_) => true,
        Subterm::Apply(apply) => matches!(&*apply.head, Subterm::Metavar(_)),
        _ => false,
    }
}

/// The variables a metavariable is applied to, where the application is a pattern: each argument, read through the solutions already committed, is a local variable no other argument shares and no entry of the metavariable's own spine names. `None` otherwise: a repeated variable, or one the spine carries as well, leaves more than one abstraction, and a global is no binder to abstract.
pub fn pattern_variables(context: &Context, metavar: &Metavar, apply: &Apply) -> Option<Vec<Free>> {
    let mut variables = Vec::with_capacity(apply.arguments.len());
    for argument in apply.params() {
        let argument = zonk_solved_term_metas(context, argument);
        let Subterm::Var(var) = &*argument else {
            return None;
        };
        let name = *var.as_free()?;
        if variables.contains(&name) {
            return None;
        }
        variables.push(name);
    }

    let carried = metavar.spine.iter().any(|entry| {
        let entry = zonk_solved_term_metas(context, entry);
        variables.iter().any(|name| entry.mentions_free(name))
    });

    (!variables.is_empty() && !carried).then_some(variables)
}

/// `true` iff `term` — already in weak-head normal form, so anything foldable has folded — is stuck on an unsolved metavariable as conversion reads one ([`waits_on_unsolved_metavar`]): a `match` waits on anything its node mentions, a metavariable in the scrutinee folding it once solved, and one in an arm making the arm compare equal. A structural mismatch against such a term is undecided rather than definite, so the drain parks it watching the metavariables instead of failing; a stuck comparison with *no* unsolved metavariable anywhere in these positions keeps its hard mismatch, since nothing could ever wake it.
///
/// The metavariable-headed application is the case [`Convert::imitate_flex_apply`](super::Convert::imitate_flex_apply) states the rule for and only covers against a nominal type: `?f(a) ≡ t` against a *value* `t` has no imitation to try, but refuting nothing proves nothing either — a constant solution could still exist, and pinning `a` later may expose an abstraction. A hard mismatch here would make `Eq/cong(?, h)` report "type mismatch" for a hole standing exactly where the function belongs.
///
/// A call whose head no metavariable holds is stuck on none, and an arm's equation may answer it all the same once its open argument is solved ([`awaits_an_equation`]).
pub fn blocked_on_unsolved_metavar(context: &Context, term: &Term) -> bool {
    waits_on_unsolved_metavar(context, term, MatchWaits::OnItsNode)
        || awaits_an_equation(context, term)
}

/// Whether an equation some arm assumes may answer `term`, or what it is a call or a projection of, once what it holds open is solved: `f(?x)` is apart from `0` at every `?x`, but in an arm that says `f(3)` is `0`.
///
/// **Only where an equation is about what the call is headed by** ([`KeyHead`]), as the arm wrote its scrutinee or as what it wrote comes to. With none, no solution makes the two one, and a pair that waited would be told as undecided for the mismatch it is. Nothing is reduced to ask: a scrutinee that comes to such a call by its definition, `read(f, 3)` where `read(f, n)` is `f(n)`, is read as reduction settled it when it left `term` stuck.
fn awaits_an_equation(context: &Context, term: &Term) -> bool {
    if !context.has_scrutinee_refinements() {
        return false;
    }

    let mut term = term;
    loop {
        let head = match &**term {
            Subterm::Apply(apply) => &apply.head,
            Subterm::Proj(projection) => &projection.head,
            _ => return false,
        };
        if !context.any_unsolved([term]) {
            return false;
        }
        if KeyHead::of(term).is_some_and(|head| {
            context.scrutinee_head_refined(head) || context.scrutinee_comes_to(head)
        }) {
            return true;
        }
        term = head;
    }
}

/// How many nodes `term` is written with, as a tree: one that two places share is counted at each, so a list of one term three times is larger than its tail. What a pattern takes apart a step at a time counts each step, as a list does its elements: a run of bytes its bytes, and a natural number what it says, `n + 2` two more than `n`. A count past the largest `u64` is that.
///
/// Memoized on node identity, since the tree can be exponential in its depth.
pub fn written_size(term: &Term) -> u64 {
    fn sized(term: &Term, known: &mut HashMap<usize, u64>) -> u64 {
        if let Some(size) = known.get(&term.identity()) {
            return *size;
        }
        let own = match &**term {
            Subterm::Intrinsic(Intrinsic::Bytes(run)) => 1 + run.len() as u64,
            Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(steps, _))) => {
                u64::try_from(steps).unwrap_or(u64::MAX)
            }
            _ => 1,
        };
        let size = children(term).iter().fold(own, |size, child| {
            size.saturating_add(recurse(|| sized(child, known)))
        });
        known.insert(term.identity(), size);

        size
    }

    sized(term, &mut HashMap::new())
}

/// `term` with `parts` for the terms it holds one level down, in the order [`children`] answers them.
fn with_parts(term: &Term, parts: Vec<Term>) -> Term {
    let mut parts = parts.into_iter();
    let mut rebuild = Visit::rewriting(Box::new(move |_, _| parts.next()));
    let rebuilt: Subterm = (**term).traverse(&mut rebuild);

    Term::from(rebuilt).occurring_at(term.extent())
}

/// A part of a term, at the place it stands.
pub struct PartAtType<'t> {
    pub part: &'t Term,
    /// The type the place states ([`Context::parts_at_types`]).
    pub type_: &'t Term,
    /// Whether it stands in an arm of a match of the term's own, on whose case a proof may rest: such a proof is none outside the arm.
    pub in_arm: bool,
}

/// `term` with what `put` answers of a part in the place of that part, asked of each that names no binder of `term`'s, at a place that states a type which names none either. A part it answers nothing of is read into.
///
/// A proof is told from another by its place and never by its term, since every bound a guard decides is proved by one term: so a part is replaced where it stands, and not wherever its like does.
pub fn with_parts_at_types(
    context: &mut Context,
    term: &Term,
    put: impl FnMut(&mut Context, &PartAtType) -> Result<Option<Term>, Error>,
) -> Result<Term, Error> {
    let mut walk = AtTypes {
        put,
        walked: HashMap::new(),
    };

    walk.term(context, term, false)
}

/// `term`, which stands under a binder it names, as its places are asked their types: each part that names one is a name of its own, joined to `standing`, so a type that reads such a part names it. The head of a call is taken so along its path, since a call's type is read off what stands at the root.
///
/// Nothing is opened, so a node costs its own parts however many binders it stands under. What it gives up is the types a bound function's own arguments stand at, that function being a name nothing is known of.
fn standing_for_binders(context: &mut Context, term: &Term, standing: &mut Vec<Free>) -> Term {
    let called = term.inward().is_some();
    let parts = children(term)
        .into_iter()
        .enumerate()
        .map(|(place, part)| match part.reach() {
            0 => part,
            _ if called && place == 0 && part.inward().is_some() => {
                recurse(|| standing_for_binders(context, &part, standing))
            }
            _ => {
                let name = context.fresh(None);
                standing.push(name);
                Term::free_var(&name)
            }
        })
        .collect();

    with_parts(term, parts)
}

/// The walk [`with_parts_at_types`] makes.
struct AtTypes<F> {
    put: F,
    /// What each node came to, by its identity and by whether it stands in an arm: what is put at a place is said by the node that holds the place, so a node comes to one thing wherever it stands.
    walked: HashMap<(usize, bool), Term>,
}

impl<F> AtTypes<F>
where
    F: FnMut(&mut Context, &PartAtType) -> Result<Option<Term>, Error>,
{
    fn term(&mut self, context: &mut Context, term: &Term, in_arm: bool) -> Result<Term, Error> {
        let at = (term.identity(), in_arm);
        if let Some(walked) = self.walked.get(&at) {
            return Ok(walked.clone());
        }
        let walked = recurse(|| self.parts(context, term, in_arm))?;
        self.walked.insert(at, walked.clone());

        Ok(walked)
    }

    fn parts(&mut self, context: &mut Context, term: &Term, in_arm: bool) -> Result<Term, Error> {
        let mut standing = Vec::new();
        let asked = match term.reach() {
            0 => term.clone(),
            _ => standing_for_binders(context, term, &mut standing),
        };
        // Where reduction refuses the question no type is known: such a part is read into, and nothing is put for it.
        let mut typed = context
            .parts_at_types(&asked)
            .probed()
            .map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::reduce_exhausted(asked.clone(), refusal)
                })
            })?
            .unwrap_or_default();
        // The first part of a match is its scrutinee, which stands in none of its arms.
        let matches = matches!(&**term, Subterm::Match(_));
        let mut parts = children(term);
        let mut moved = false;
        for (place, part) in parts.iter_mut().enumerate() {
            let in_arm = in_arm || (matches && place > 0);
            let type_ = typed
                .iter()
                .position(|(identity, _)| *identity == part.identity())
                .map(|at| typed.remove(at).1);
            let put = match type_ {
                Some(type_)
                    if part.reach() == 0
                        && !standing.iter().any(|name| type_.mentions_free(name)) =>
                {
                    let placed = PartAtType {
                        part,
                        type_: &type_,
                        in_arm,
                    };

                    (self.put)(context, &placed)?
                }
                _ => None,
            };
            let walked = match put {
                Some(put) => put,
                None => self.term(context, part, in_arm)?,
            };
            moved |= walked.identity() != part.identity();
            *part = walked;
        }

        Ok(match moved {
            true => with_parts(term, parts),
            false => term.clone(),
        })
    }
}

/// The terms `term` holds one level down.
pub fn children(term: &Term) -> Vec<Term> {
    let mut children = Vec::new();
    Bound::any_term(&**term, &mut |child: &Term| {
        children.push(child.clone());
        false
    });

    children
}
