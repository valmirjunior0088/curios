//! Contracting, for display, each redex of a term that unfolds no name: a lambda applied where it stands, a `match` on a value, a projection of a literal, and a line that only states the type of the value it is ([`contract_redexes`], [`contracted_redexes`]). What elaboration writes ahead of a match it was handed is left out with them: a match its own arm repeats, and a line nobody named that is read once ([`Contractions::as_handed`]).
//!
//! No name is given back here, since none is lost: a recursive call stands under its name whatever was unfolded to reach it ([`curios_core::Member`]). How a witness reads — left out where resolution would restore it, a method projected off it spelled as its call or operator — is what resolution answers where the report's reader stands, so it is settled where a report is made, standing there ([`written`](fn@crate::written)).

#[cfg(test)]
mod tests;

use {
    super::Context,
    curios_common::{Plicity, recurse},
    curios_core::{
        Apply, Build, Cases, Cost, Enter, Free, Func, Global, Hearing, InductArm, Intrinsic, Match,
        Member, NodeMemo, Proj, ReduceError, Reducer, Subterm, Term, Traverse, Universes, Visit,
        reduce_intrinsic,
    },
    curios_rules::contracted,
    std::{
        cell::RefCell,
        collections::{HashMap, HashSet},
        mem,
        rc::Rc,
    },
};

/// `term` with every redex that unfolds no name contracted, until none is left but those that stand ([`contract_redexes`]): the scrutinee of each `match` that is an operation of `/sys` first taken through that operation ([`scrutinees_folded`]), so `p + 1`, which elaboration writes as a sum where a natural's successor arm is taken, is the successor the arms tell apart. Display-only, and what a fold builds is charged to `context`.
pub fn contracted_redexes(context: &mut Context, term: &Term) -> Result<Term, ReduceError> {
    let part = context.fresh(None);
    let mut term = term.clone();
    loop {
        let contracted = contract_redexes(&scrutinees_folded(context, &term)?, part);
        if contracted == term {
            return Ok(term);
        }
        term = contracted;
    }
}

/// [`contracted_redexes`], the redexes at the head of `term` contracted whatever they copy: what a side of a comparison is read by, which was taken to its head to be compared.
pub fn contracted_at_head(context: &mut Context, term: &Term) -> Result<Term, ReduceError> {
    let contracted = contracted_redexes(context, term)?;

    Ok(Contractions::over(context.fresh(None)).at_head(&contracted))
}

/// A reducer that takes every term as reduced already, for a report's own fold of an operation it shows: no operand of it is reduced and no name unfolded, and what the fold builds is charged to the context.
struct AsWritten<'a, 's>(&'a mut Context<'s>);

impl Reducer for AsWritten<'_, '_> {
    fn member(&self, _: &Global, _: &Universes) -> Option<Member> {
        None
    }

    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError> {
        Ok(term)
    }

    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError> {
        Ok(term)
    }

    fn reduce_forced(&mut self, term: Term) -> Result<Term, ReduceError> {
        Ok(term)
    }

    fn spend(&mut self, cost: Cost) -> Result<(), ReduceError> {
        Reducer::spend(self.0, cost)
    }

    fn fresh_binder(&mut self, hint: Option<&str>) -> Free {
        Reducer::fresh_binder(self.0, hint)
    }

    fn hearing(&self) -> Option<Rc<Hearing>> {
        Reducer::hearing(self.0)
    }

    fn equations_in_force(&self) -> bool {
        Reducer::equations_in_force(self.0)
    }
}

/// `term` with the scrutinee of each `match` it holds that is an operation of `/sys` taken through that operation's own fold, its operands as they stand ([`AsWritten`]): no name is unfolded, and an operation the fold leaves as it was stays.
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
        let value = Term::from(reduce_intrinsic(&mut AsWritten(&mut *context), &operation)?);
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

/// `term` with every redex that unfolds no name contracted: a lambda that is applied where it stands, `((a, b) => f(a, b))(x, y)` spelled `f(x, y)`, and a `match` on a value or a projection of a literal by the step a reduction takes ([`contracted`]). One that would copy a `match` stands ([`Contractions::copies_a_match`]). `part` is a binder `term` does not name. Display-only.
///
/// A reduct holds such a redex wherever reduction stopped above it. A definition unfolded at an argument that is itself a function leaves that function's value applied under the binders reduction did not enter: `Ord/Trans(Ord/le_by(ord))` unfolds to a bound over `((a, b) => Ordering/is_le(ord(a, b)))(x, y)`, which nobody wrote and which says less than the call it comes to.
///
/// **What a redex comes to may say more than its reader can use.** It says a part once for each use of the part's binder, where the redex says it once. A part that is a name or a numeral is short however often it is said, and a call is, but where it holds what another redex copied. One that holds a `match` is most often what another redex came to, and holds its own part twice already, so a nest of them would double at each level. Left standing, a redex reads back: the head of a call is written with its parameters' types.
pub fn contract_redexes(term: &Term, part: Free) -> Term {
    Contractions::over(part).of(term)
}

/// What one contraction made of each node it met: a term's parts are contracted before its own redex is, and what that redex gives is contracted in turn, all through this one table.
///
/// **Kept by node, and not by the term.** Two equal terms may name their binders apart and stand at different places, and a report shows each as it was written.
///
/// **A result is filed as its own contraction.** Substitution gives each occurrence of a variable a root node of its own over the value's parts, so a value put at two places is looked at again for its two roots alone.
#[derive(Clone)]
struct Contractions {
    made: Rc<RefCell<NodeMemo>>,
    /// Whether each node asked about holds a `match`, by its address, beside the node, which keeps the address its own.
    matches: Rc<RefCell<HashMap<usize, (Term, bool)>>>,
    /// A binder no term here names, put in a part's place to see where a redex puts the part.
    part: Free,
}

impl Contractions {
    fn over(part: Free) -> Self {
        Self {
            made: Rc::default(),
            matches: Rc::default(),
            part,
        }
    }

    /// `term` contracted.
    fn of(&self, term: &Term) -> Term {
        let known = self.made.borrow().get(term);
        if let Some(known) = known {
            return known;
        }

        let contracted = recurse(|| {
            let beneath = self.beneath(term);
            match stepped(&beneath) {
                Some(reduct) if !self.copies_a_match(&beneath) => self.of(&reduct),
                _ => match self.as_handed(&beneath) {
                    Some(handed) => self.of(&handed),
                    None => beneath,
                },
            }
        });
        let mut known = self.made.borrow_mut();
        known.put(term, contracted.clone());
        if contracted.identity() != term.identity() {
            known.put(&contracted, contracted.clone());
        }

        contracted
    }

    /// The match elaboration was handed, where `term` is one it wrote ahead of that, to take what an equation says of a part ([`Equated`](crate::Equated)): the arm of a match that the arm repeats ([`repeated_by_its_arm`]), or, for a line that nobody named and one place reads, what follows it with its value there, where that says the same ([`says_the_same_there`]).
    fn as_handed(&self, term: &Term) -> Option<Term> {
        let Subterm::Let(block) = &**term else {
            return repeated_by_its_arm(term);
        };
        let [line] = block.bindings() else {
            return None;
        };
        let tail = block.tail();
        if tail.hint(0).is_some() || !tail.uses(0) {
            return None;
        }
        let read = tail.open(&[&Term::free_var(&self.part)]);

        says_the_same_there(&read, &self.part, line.value()).then(|| tail.open(&[line.value()]))
    }

    /// `term` with each of its parts contracted.
    fn beneath(&self, term: &Term) -> Term {
        let parts = self.clone();
        let mut visit = Visit::rewriting(Box::new(move |_, part| Some(parts.of(part))));

        term.rebuilt((**term).traverse(&mut visit))
    }

    /// `term`, contracted, with the redexes at its head contracted too: its own, and those at the head of a call, a projection or a `match`.
    fn at_head(&self, term: &Term) -> Term {
        let headed = match &**term {
            Subterm::Apply(call) => Subterm::Apply(Apply {
                head: recurse(|| self.at_head(&call.head)),
                ..call.clone()
            }),
            Subterm::Proj(read) => Subterm::Proj(Proj {
                head: recurse(|| self.at_head(&read.head)),
                ..read.clone()
            }),
            Subterm::Match(on) => Subterm::Match(Match {
                head: recurse(|| self.at_head(&on.head)),
                ..on.clone()
            }),
            _ => return term.clone(),
        };
        let headed = term.rebuilt(headed);

        match stepped(&headed) {
            Some(reduct) => recurse(|| self.at_head(&self.of(&reduct))),
            None => headed,
        }
    }

    /// Whether contracting `redex` puts a part it is handed, an argument of its lambda or a part of the value its `match` is on, in two places, where the part holds a `match`.
    ///
    /// It is read off the redex alone, so a contraction made again leaves standing what the first one left. A lambda that takes a `use` copies whatever it is handed: no program writes one applied where it stands, so left standing it would make a term its reader cannot write.
    fn copies_a_match(&self, redex: &Term) -> bool {
        let put_twice = |redex: Subterm| {
            stepped(&Term::from(redex)).is_some_and(|reduct| way_to(&reduct, &self.part).is_none())
        };
        match &**redex {
            Subterm::Apply(Apply { head, arguments }) => {
                let takes_a_use = match &**head {
                    Subterm::Func(function) => function.plicities().contains(&Plicity::Witness),
                    _ => false,
                };

                !takes_a_use
                    && (0..arguments.len()).any(|at| {
                        let mut handed = arguments.clone();
                        let argument =
                            mem::replace(&mut handed[at].term, Term::free_var(&self.part));

                        self.holds_a_match(&argument)
                            && put_twice(Subterm::Apply(Apply {
                                head: head.clone(),
                                arguments: handed,
                            }))
                    })
            }
            Subterm::Match(on) => {
                let mut parts = Vec::new();
                on.head.any_child_term(&mut |part| {
                    parts.push(part.clone());
                    false
                });

                parts.iter().any(|part| {
                    let (asked, place) = (part.identity(), Term::free_var(&self.part));
                    let mut visit = Visit::rewriting(Box::new(move |_, held: &Term| {
                        Some(match held.identity() == asked {
                            true => place.clone(),
                            false => held.clone(),
                        })
                    }));

                    self.holds_a_match(part)
                        && put_twice(Subterm::Match(Match {
                            head: on.head.rebuilt((*on.head).traverse(&mut visit)),
                            ..on.clone()
                        }))
                })
            }
            _ => false,
        }
    }

    /// Whether a `match` stands anywhere in `term`, each node read once for all the parts asked about.
    fn holds_a_match(&self, term: &Term) -> bool {
        term.walk(
            &mut *self.matches.borrow_mut(),
            |known, node| match (&**node, known.get(&node.identity())) {
                (Subterm::Match(_), _) => Enter::Skip(true),
                (_, Some((_, holds))) => Enter::Skip(*holds),
                (_, None) => Enter::Descend,
            },
            |known, node, mut parts| {
                let holds = parts.any(|holds| holds);
                known.insert(node.identity(), (node.clone(), holds));
                holds
            },
        )
    }
}

/// The one arm of a match that goes on to match what the scrutinee waits on, naming nothing it takes:
///
/// ```text
/// match (match h | refl() => Eq/refl() end) | refl() => match h | refl() => b end end
/// ```
///
/// Both are stuck where `h` is and nowhere else, each match on the way to `h` answering a built value, so the outer says nothing the inner does not. It is what a step is ahead of a match on `h`, which takes a part of the equation `h` proves.
fn repeated_by_its_arm(term: &Term) -> Option<Term> {
    let (head, arm) = in_one_arm(term)?;
    if (0..arm.arity()).any(|place| arm.body().uses(place)) {
        return None;
    }
    let nobody = Term::prop();
    let body = arm.open(&vec![&nobody; arm.arity()]);
    let (repeated, _) = in_one_arm(&body)?;
    let mut waited_on = head;
    while waited_on != repeated {
        let (head, arm) = in_one_arm(waited_on)?;
        if !matches!(&**arm.body().body(), Subterm::Variant(_)) {
            return None;
        }
        waited_on = head;
    }

    Some(body)
}

/// The scrutinee of a match on a family and its arm, where it has one and no other.
fn in_one_arm(term: &Term) -> Option<(&Term, &InductArm)> {
    match &**term {
        Subterm::Match(Match {
            head,
            cases:
                Cases::Induct {
                    cases,
                    default: None,
                    ..
                },
            ..
        }) => match cases.as_slice() {
            [(_, arm)] => Some((head, arm)),
            _ => None,
        },
        _ => None,
    }
}

/// The nodes of `term` down to the one place `binder` stands in, itself the last, or `None` where it stands in two: read off the names each node keeps, down to the first node two parts of which name it.
fn way_to(term: &Term, binder: &Free) -> Option<Vec<Term>> {
    let mut way = vec![term.clone()];
    loop {
        let at = way.last().expect("the way begins at a term");
        let mut naming = Vec::new();
        at.any_child_term(&mut |part| {
            if part.mentions_free(binder) {
                naming.push(part.clone());
            }
            naming.len() == 2
        });
        if naming.len() == 2 {
            return None;
        }
        match naming.pop() {
            Some(only) => way.push(only),
            None => return Some(way),
        }
    }
}

/// Whether `value` says where `binder` stands in `term` what it says outside it: `binder` stands in one place there, and in no arm of a match on what `value` holds. In the arm of `match e | refl() => b end`, `e` is `refl()`, and what was read off the equation it proved is read off `e` no more.
fn says_the_same_there(term: &Term, binder: &Free, value: &Term) -> bool {
    way_to(term, binder).is_some_and(|way| {
        !way.iter().any(|node| {
            matches!(&**node, Subterm::Match(on) if !on.head.mentions_free(binder) && value.mentions_term(&on.head))
        })
    })
}

/// `term` with its own redex contracted, its parts as they stand, where it is one: a lambda applied to every argument it takes, a line that is its value, `let answer: T = v; answer`, or a redex [`contracted`] knows.
pub fn stepped(term: &Term) -> Option<Term> {
    let (head, arguments) = match &**term {
        Subterm::Apply(Apply { head, arguments }) => (head, arguments),
        Subterm::Let(block) => {
            let [line] = block.bindings() else {
                return None;
            };

            return (block.tail().open(&[line.value()]) == *line.value())
                .then(|| line.value().clone());
        }
        _ => return contracted(term),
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
