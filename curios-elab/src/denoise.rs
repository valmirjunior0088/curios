//! Contracting, for display, each redex of a term that unfolds no name: a lambda applied where it stands, a `match` on a value and a projection of a literal ([`contract_redexes`], [`contracted_redexes`]).
//!
//! No name is given back here, since none is lost: a recursive call stands under its name whatever was unfolded to reach it ([`curios_core::Member`]). How a witness reads — left out where resolution would restore it, a method projected off it spelled as its call or operator — is what resolution answers where the report's reader stands, so it is settled where a report is made, standing there ([`written`](fn@crate::written)).

#[cfg(test)]
mod tests;

use {
    super::Context,
    curios_analysis::{AsReduced, contracted},
    curios_common::recurse,
    curios_core::{
        Apply, Build, Enter, Func, Intrinsic, Match, NodeMemo, ReduceError, Subterm, Term,
        Traverse, Visit, reduce_intrinsic,
    },
    std::{
        cell::RefCell,
        collections::{HashMap, HashSet},
        rc::Rc,
    },
};

/// `term` with every redex that unfolds no name contracted, until none is left ([`contract_redexes`]): the scrutinee of each `match` that is an operation of `/sys` first taken through that operation ([`scrutinees_folded`]), so `p + 1`, which elaboration writes as a sum where a natural's successor arm is taken, is the successor the arms tell apart. Display-only, and what a fold builds is charged to `context`.
pub fn contracted_redexes(context: &mut Context, term: &Term) -> Result<Term, ReduceError> {
    let mut term = term.clone();
    loop {
        let contracted = contract_redexes(&scrutinees_folded(context, &term)?);
        if contracted == term {
            return Ok(term);
        }
        term = contracted;
    }
}

/// `term` with the scrutinee of each `match` it holds that is an operation of `/sys` taken through that operation's own fold, its operands as they stand ([`AsReduced`]): no name is unfolded, and an operation the fold leaves as it was stays.
fn scrutinees_folded(context: &mut Context, term: &Term) -> Result<Term, ReduceError> {
    let mut operations: Vec<(Term, Intrinsic)> = Vec::new();
    term.walk(
        &mut HashSet::new(),
        |seen, node| {
            if !seen.insert(node.identity()) {
                return Enter::Skip(());
            }
            if let Subterm::Match(Match { head, .. }) = &**node
                && let Subterm::Intrinsic(operation) = &**head
            {
                operations.push((head.clone(), operation.clone()));
            }
            Enter::Descend
        },
        |_, _, _| (),
    );
    let mut folded = HashMap::new();
    for (head, operation) in operations {
        let value = Term::from(reduce_intrinsic(&mut AsReduced(&mut *context), &operation)?);
        if value != head {
            folded.insert(head.identity(), value);
        }
    }
    if folded.is_empty() {
        return Ok(term.clone());
    }
    // Memoized on node identity, as the contraction is and for its reason.
    let mut visit = Visit::rewriting_shared(Box::new(move |_, node: &Term| {
        folded.get(&node.identity()).cloned()
    }));

    Ok(term.traverse(&mut visit))
}

/// `term` with every redex that unfolds no name contracted: a lambda that is applied where it stands, `((a, b) => f(a, b))(x, y)` spelled `f(x, y)`, and a `match` on a value or a projection of a literal by the step a reduction takes ([`contracted`]). Display-only.
///
/// A reduct holds such a redex wherever reduction stopped above it. A definition unfolded at an argument that is itself a function leaves that function's value applied under the binders reduction did not enter: `Ord/Trans(Ord/le_by(ord))` unfolds to a bound over `((a, b) => Ordering/is_le(ord(a, b)))(x, y)`. A reader would not have written the redex, and it does not read back: a lambda's parameters take their types from an annotation or from the position it is checked at, and an applied lambda has neither.
pub fn contract_redexes(term: &Term) -> Term {
    Contractions::default().of(term)
}

/// What one contraction made of each node it met: a term's parts are contracted before its own redex is, and what that redex gives is contracted in turn, all through this one table.
///
/// **Kept by node, and not by the term.** Two equal terms may name their binders apart and stand at different places, and a report shows each as it was written.
///
/// **A result is filed as its own contraction.** Substitution gives each occurrence of a variable a root node of its own over the value's parts, so a value put at two places is looked at again for its two roots alone.
#[derive(Clone, Default)]
struct Contractions(Rc<RefCell<NodeMemo>>);

impl Contractions {
    /// `term` contracted.
    fn of(&self, term: &Term) -> Term {
        let known = self.0.borrow().get(term);
        if let Some(known) = known {
            return known;
        }

        let contracted = recurse(|| {
            let beneath = self.beneath(term);
            match stepped(&beneath) {
                Some(reduct) => self.of(&reduct),
                None => beneath,
            }
        });
        let mut known = self.0.borrow_mut();
        known.put(term, contracted.clone());
        if contracted.identity() != term.identity() {
            known.put(&contracted, contracted.clone());
        }

        contracted
    }

    /// `term` with each of its parts contracted.
    fn beneath(&self, term: &Term) -> Term {
        let parts = self.clone();
        let mut visit = Visit::rewriting(Box::new(move |_, part| Some(parts.of(part))));

        term.rebuilt((**term).traverse(&mut visit))
    }
}

/// `term` with its own redex contracted, its parts as they stand, where it is one: a lambda applied to every argument it takes, or a redex [`contracted`] knows.
fn stepped(term: &Term) -> Option<Term> {
    let Subterm::Apply(Apply { head, arguments }) = &**term else {
        return contracted(term);
    };
    let Subterm::Func(Func { telescope }) = &**head else {
        return None;
    };
    if arguments.len() < telescope.len() {
        return None;
    }
    let (taken, rest) = arguments.split_at(telescope.len());
    let taken = taken
        .iter()
        .map(|argument| &argument.term)
        .collect::<Vec<_>>();
    let body = telescope.open(&taken);

    Some(match rest.is_empty() {
        true => body,
        false => Term::apply_marked(
            body,
            rest.iter()
                .map(|argument| (argument.plicity, argument.term.clone())),
        ),
    })
}
