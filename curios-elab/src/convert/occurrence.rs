//! Reading a term for the shapes solving branches on: an abstraction of a subject's occurrences, and the three metavariable tests that decide whether a problem can be attempted at all.

use {
    crate::{Context, KeyHead, MatchWaits, waits_on_unsolved_metavar, zonk_solved_term_metas},
    curios_core::{Apply, Bound, Build, Free, Metavar, Subterm, Term, Traverse, Visit},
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
/// **Only where an equation is about what the call is headed by** ([`KeyHead`]), as the arm wrote its scrutinee. With none, no solution makes the two one, and a pair that waited would be told as undecided for the mismatch it is. Nothing is reduced to ask, so a scrutinee that comes to such a call only by its definition, `small(3)` where `small(n)` is `f(n)`, is not seen here.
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
        if KeyHead::of(term).is_some_and(|head| context.scrutinee_head_refined(head)) {
            return true;
        }
        term = head;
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
