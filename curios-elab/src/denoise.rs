//! Folding an unfolded top-level `rec` back into its definitions' names: for display ([`refold_recs`]), and exactly, for a term the elaborator commits ([`named_members`]). And contracting, for display, each redex that unfolds no name: a lambda applied where it stands, a `match` on a value and a projection of a literal ([`contract_redexes`], [`contracted_redexes`]).
//!
//! A report evaluates a term its reader cannot write as it is held, and normalizing `double(p + 1)` unfolds the global through its structural group, which carries no name: the report would then spell `rec #0: (n: Nat) -> Nat = n => …; #0(p) + 2` where the author wrote `double`. [`refold_recs`] recognizes a `Rec` node whose group is one the context defined and spells its tail with each member as the definition it is: `double(p) + 2`. An instance reduction opened is named at the levels it was opened at, as a committed term names it, so two calls apart in a level alone are two spellings where a report shows universes; any other group is compared up to its levels and sorts, so an instance of a universe-polymorphic group, at any levels and sorts, is the group it instantiates, and its members are named at no instance. This lives here rather than in the printer because the group to recognize is the *elaborated* one, which only the context holds; the lowered module the formatter has is a different structure, and on an error path there is no elaborated module at all.
//!
//! A witness is not folded here. How one reads — left out where resolution would restore it, a method projected off it spelled as its call or operator — is what resolution answers where the report's reader stands, under the binders and arms between, so it is settled where a report is made, standing there ([`written`](fn@crate::written)).

#[cfg(test)]
mod tests;

use {
    super::Context,
    crate::{DefinedGroup, EveryPosition},
    curios_analysis::{AsReduced, contracted},
    curios_common::recurse,
    curios_core::{
        Apply, Build, Enter, Func, Global, Intrinsic, Match, NodeMemo, RecGroup, ReduceError,
        Subterm, Term, Traverse, Universes, Visit, reduce_intrinsic,
    },
    std::{
        cell::RefCell,
        collections::{HashMap, HashSet},
        rc::Rc,
    },
};

/// Spell every unfolded top-level `rec` in `term` by its definitions' names. Display-only — see the module documentation. The table of groups is gathered only when the term holds a `Rec` node at all, which a mismatch rarely does.
pub fn refold_recs(context: &Context, term: &Term) -> Term {
    if !term.mentions_rec() {
        return term.clone();
    }
    // An instance reduction opened is named first, at its levels: known up to its levels alone, two instances of one group would be one spelling.
    let term = &named_members(context, term);
    if !term.mentions_rec() {
        return term.clone();
    }
    // Each group as its definition states it, standing for the group it heads: an opened instance is apart from it in its levels and sorts alone, a sort it leaves to its caller among them.
    let table: Rc<Vec<(Term, Vec<Global>)>> = Rc::new(
        context
            .rec_definitions()
            .into_iter()
            .map(|DefinedGroup { group, names }| (Term::rec_proj(group, 0), names))
            .collect(),
    );
    refold_with(&table, term)
}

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
    let mut visit = Visit::rewriting_shared(
        |_, _| None,
        Box::new(move |_, node: &Term| folded.get(&node.identity()).cloned()),
    );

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
        let mut visit =
            Visit::rewriting(|_, _| None, Box::new(move |_, part| Some(parts.of(part))));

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

/// `term` with every member of a top-level `rec` group it holds spelled by the member's name, at the universe instance it stands at: how a term the elaborator commits — a metavariable's solution, a proof it wrote — names a recursive definition it calls.
///
/// Reduction opens a name to its group to see whether a call computes, and a call that does not compute stays headed by the group. Committed so, a solution holds a copy of the callee: re-validating it elaborates the callee's every member again, the certifier is handed the copy, and a copy that elaboration rebuilt under another spelling of one of its goals is another term to conversion, which unfolds the two side by side. The name is what the author wrote, and reduction opens it to the same group again.
///
/// Exact, where [`refold_recs`] is display's: a group is recognized by reduction's own record of the name it opened it from in the declaration in progress ([`Context::member_names`]), so the names are the definitions the declaration unfolded, none read back off the copy. A group neither records — a local `rec`, a group no name of this declaration's unfolded to — stands as it was.
pub fn named_members(context: &Context, term: &Term) -> Term {
    if !term.mentions_rec() {
        return term.clone();
    }
    // The groups the term holds, each beside the terms naming its members, gathered before the rewrite, which owns what it reads. A node is entered once, and a recognized group is not entered at all: its members name one another by position.
    let mut found: (HashSet<Term>, Vec<(RecGroup, Vec<Term>)>) = (HashSet::new(), Vec::new());
    term.walk(
        &mut found,
        |(seen, groups), node| {
            if !seen.insert(node.clone()) {
                return Enter::Skip(());
            }
            let Subterm::Rec(block) = &**node else {
                return Enter::Descend;
            };
            let group = block.group();
            if groups.iter().any(|(known, _)| known == group) {
                return Enter::Skip(());
            }
            match members_named(context, group) {
                Some(members) => {
                    groups.push((group.clone(), members));
                    Enter::Skip(())
                }
                None => Enter::Descend,
            }
        },
        |_, _, _| (),
    );
    let (_, groups) = found;
    if groups.is_empty() {
        return term.clone();
    }
    named_with(&Rc::new(groups), term)
}

/// The terms naming `group`'s members, in member order: each member's global at the instance `group` stands at, where reduction opened the group, or the one it is an instance of, from a name in the declaration in progress ([`Context::member_names_at`]), and none otherwise.
///
/// A member named inside the declaration that defines its group stands at no instance, as any self-reference does until the declaration's parameters are stamped on it. A definition generalized over a level is opened at an instance wherever another declaration names it, its own parameters included where that declaration is generalized over the same levels, and its members are named at that instance: named at none, the name would denote no instance of its scheme, and left as the group, the term would hold the copy this spelling exists to spare it.
fn members_named(context: &Context, group: &RecGroup) -> Option<Vec<Term>> {
    let (names, universes) = context.member_names_at(group)?;

    Some(
        names
            .iter()
            .map(|name| Term::instance(*name, universes.clone()))
            .collect(),
    )
}

fn named_with(table: &Rc<Vec<(RecGroup, Vec<Term>)>>, term: &Term) -> Term {
    let captured = Rc::clone(table);
    // Memoized on node identity, as the display's refold is and for its reason.
    let mut visit = Visit::rewriting_shared(
        |_, _| None,
        Box::new(move |_, term| {
            let Subterm::Rec(block) = &**term else {
                return None;
            };
            let (group, tail) = (block.group(), block.tail());
            let (_, members) = captured.iter().find(|(known, _)| known == group)?;
            let refs = members.iter().collect::<Vec<_>>();
            // The opened tail is named in turn, since a substituted node is not descended into.
            Some(named_with(&captured, &tail.open(&refs)))
        }),
    );
    term.traverse(&mut visit)
}

fn refold_with(table: &Rc<Vec<(Term, Vec<Global>)>>, term: &Term) -> Term {
    let captured = Rc::clone(table);
    // Memoized on node identity: a refold reads the node and the fixed table alone, and a report can materialize a reduct, whose tree can be exponential in its depth.
    let mut visit = Visit::rewriting_shared(
        |_, _| None,
        Box::new(move |_, term| refold_node(&captured, term)),
    );
    term.traverse(&mut visit)
}

/// The node-level refold: a `Rec` whose group the table knows, apart from one it holds in its levels and sorts alone, opens its tail over the members' names, and the opened tail is refolded in turn, since a substituted node is not descended into. The group is found by its hash up to its universes, and a candidate taken where the walk conversion reads levels by pairs the two ([`Term::level_differences`]).
fn refold_node(table: &Rc<Vec<(Term, Vec<Global>)>>, term: &Term) -> Option<Term> {
    let Subterm::Rec(block) = &**term else {
        return None;
    };
    let (group, tail) = (block.group(), block.tail());
    let held = Term::rec_proj(group.clone(), 0);
    let (_, names) = table.iter().find(|(known, _)| {
        known.hash_up_to_universes() == held.hash_up_to_universes()
            && known
                .level_differences(&held, |_| false, &EveryPosition)
                .is_some()
    })?;
    if names.len() != group.length() {
        return None;
    }
    let members = names
        .iter()
        .map(|name| Term::instance(*name, Universes::default()))
        .collect::<Vec<_>>();
    let refs = members.iter().collect::<Vec<_>>();
    Some(refold_with(table, &tail.open(&refs)))
}
