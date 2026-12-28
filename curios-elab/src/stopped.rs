//! What a refused judgment stopped at: a definition nothing unfolds, looked for where the judgment stopped and nowhere else, so that a refusal blames no definition it merely writes.
//!
//! A definition stands for itself where its recursion is not shown to end, and where a goal is written in it. Whatever waits on one is refused whichever way it is asked, so every report that names one makes this look and says what it found in one account ([`Error::Stopped`](crate::Error::Stopped)).

use {
    crate::{Context, Loop, RouteStep, reduce_forced},
    curios_analysis::{Undescended, stopped_at, unfold_kept_call, unfold_spelling},
    curios_common::recurse,
    curios_core::{
        Deduction, Free, Global, Intrinsic, Nat, Operand, Peeled, ReduceError, Subterm, Term,
        Totality, peel_intrinsic, peel_sequence,
    },
    std::collections::{HashSet, VecDeque},
};

/// A definition nothing unfolds, which a refused judgment stopped at, as its report names it.
#[derive(Clone, Debug)]
pub struct Stopped {
    pub definition: Global,
    /// The definition the report writes that unfolds to a term naming `definition`, where the report does not write it itself.
    pub through: Option<Global>,
    pub held: Held,
}

/// Why nothing unfolds a definition.
#[derive(Clone, Debug)]
pub enum Held {
    /// Its recursion is not shown to end, for the reason its grading gives where it is of the unit refused: another unit's calls are written where the report does not stand.
    Loop(Option<Box<Undescended>>),
    /// A goal is written in it.
    Goal,
}

/// What a look found, before it is told of what its report writes.
pub struct Stop {
    definition: Global,
    /// The local the definition's group names it by, where it is a member of one the declaration refused holds.
    local: Option<Free>,
    /// Whether a goal is written in it, where it is no recursion.
    goal: bool,
}

/// A look at what a judgment stopped at. A term is read once: one whose parts share their nodes holds a part once for each path to it, and to walk each path takes as long as there are paths.
pub struct Look<'l, 's> {
    context: &'l mut Context<'s>,
    read: HashSet<Term>,
}

impl<'l, 's> Look<'l, 's> {
    pub fn new(context: &'l mut Context<'s>) -> Self {
        Self {
            context,
            read: HashSet::new(),
        }
    }

    /// What `term` comes to a stop at once reduced: at its head, and where that is an operation, at what stops an operand it computes with. A type, a function and the proof of its bound an operation is handed stop nothing.
    ///
    /// A budget spent on the way finds nothing, which the report says of itself ([`Error::shown`](crate::Error::shown)).
    pub fn of(&mut self, term: &Term) -> Option<Stop> {
        if !self.read.insert(term.clone()) {
            return None;
        }
        recurse(|| {
            let reduced = reduce_forced(self.context, term.clone()).ok()?;

            self.at_head(&reduced).or_else(|| {
                let opened = self.opened(&reduced)?;

                self.of(&opened)
            })
        })
    }

    /// What the bound `bound` comes to a stop at: beneath each side of the equation a decision's bound is, and at its own head where it is none.
    pub fn of_bound(&mut self, bound: &Term) -> Option<Stop> {
        let reduced = reduce_forced(self.context, bound.clone()).ok()?;
        let equality = Global::Authored(self.context.syntax().equality.family.qualifier());
        match &*reduced {
            Subterm::InductType(family) if family.name == equality => {
                family.indices.iter().find_map(|side| self.beneath(side))
            }
            _ => self.of(&reduced),
        }
    }

    /// [`Look::of`] beneath what `term` builds: in a tuple's fields and a constructor's payload, which a comparison takes apart part by part.
    pub fn beneath(&mut self, term: &Term) -> Option<Stop> {
        recurse(|| {
            let reduced = reduce_forced(self.context, term.clone()).ok()?;
            let parts = match &*reduced {
                Subterm::Tuple(tuple) => &tuple.fields,
                Subterm::Variant(variant) => &variant.payload,
                _ => return self.of(&reduced),
            };
            if !self.read.insert(reduced.clone()) {
                return None;
            }

            parts.iter().find_map(|part| self.beneath(part))
        })
    }

    /// What a comparison refused along `route` stopped at: the outermost pair of it with a side that does. Two calls of one definition are compared by what they are handed, so a pair further in may be apart where the calls would not be, had they unfolded.
    ///
    /// **What comes off both sides stopped neither** ([`uncommon`]): `g(0) + 1` and `g(0) + 2` are apart at any value of `g(0)`, where `g(0) < 1` and `g(0) < 2` are one at some. And a pair its constructors answer for stopped at nothing itself ([`Look::constructed`]).
    pub fn along(&mut self, route: &[RouteStep]) -> Option<Stop> {
        route.iter().find_map(|step| {
            let [this, that] = match &step.reduced {
                Some([this, that]) => [this, that],
                None => [&step.this, &step.that],
            };
            if self.constructed(this, that).ok()? {
                return None;
            }

            uncommon(this, that)
                .into_iter()
                .flatten()
                .find_map(|part| self.of(part))
        })
    }

    /// Whether the constructors `this` and `that` open with answer for the pair, by the peels conversion reads it with: they part it, a successor against nought or an element against the end, whatever follows them; or each side opens with an element, and the two are one exactly where the elements are and what follows them is, so what was refused is a step of its own.
    fn constructed(&mut self, this: &Term, that: &Term) -> Result<bool, ReduceError> {
        let (Subterm::Intrinsic(this), Subterm::Intrinsic(that)) = (&**this, &**that) else {
            return Ok(false);
        };
        if let Some(peeled) = peel_intrinsic(this, that) {
            return Ok(matches!(peeled, Deduction::Impossible));
        }
        let peeled = peel_sequence(this, that, &mut |cost| self.context.spend(cost))?;

        Ok(matches!(
            peeled,
            Some(Deduction::Impossible | Deduction::Equivalent(Peeled::Heads { .. }))
        ))
    }

    /// What `reduced`, a normal form at its head, stops at there.
    fn at_head(&mut self, reduced: &Term) -> Option<Stop> {
        match &**stopped_at(reduced) {
            Subterm::Var(var) => self.member(var.as_free()?),
            // A member's local reduces to its slot where its definition stands, and a held side spells the slot by the local where it does not.
            Subterm::Metavar(slot) => {
                let local = *self.context.rec_slot_name(slot.id)?;

                self.member(&local)
            }
            Subterm::Instance(instance) => self.definition(&instance.name),
            // A list written out is a value, whose elements it waits on none of.
            Subterm::Intrinsic(Intrinsic::List { .. }) => None,
            Subterm::Intrinsic(operation) if !operation.is_type_former() => {
                let bound = operation.bound();
                let computed = operation
                    .signature()
                    .operands
                    .iter()
                    .zip(operation.operands())
                    .filter(|(demand, operand)| {
                        matches!(demand, Operand::At(_))
                            && bound.is_none_or(|bound| !std::ptr::eq(bound, *operand))
                    })
                    .map(|(_, operand)| operand.clone())
                    .collect::<Vec<_>>();

                computed.iter().find_map(|operand| self.of(operand))
            }
            _ => None,
        }
    }

    /// The member `local` names, where it is one of a recursion the declaration refused holds and is not shown to end.
    fn member(&self, local: &Free) -> Option<Stop> {
        let Loop { name, .. } = self.context.looping(local)?;

        Some(Stop {
            definition: *name,
            local: Some(*local),
            goal: false,
        })
    }

    /// The definition `name`, where it is finished and nothing unfolds it.
    fn definition(&self, name: &Global) -> Option<Stop> {
        let looping = || {
            self.context
                .filed_totality(name)
                .is_some_and(Totality::is_unfounded)
        };
        let goal = self.context.is_unfilled(name);

        (goal || looping()).then_some(Stop {
            definition: *name,
            local: None,
            goal,
        })
    }

    /// The `match` the call at the head of `reduced` is stuck on once opened: reduction hands such a call back as it is written, which says nothing of what the `match` waits on. `None` where no call stands there, or none that opens.
    fn opened(&mut self, reduced: &Term) -> Option<Term> {
        let mut call = reduced;
        loop {
            call = match &**call {
                Subterm::Match(matched) => &matched.head,
                Subterm::Proj(proj) => &proj.head,
                Subterm::Apply(_) => break,
                _ => return None,
            };
        }
        let kept = unfold_kept_call(self.context, call.clone()).ok()?;
        if kept != *call {
            return Some(kept);
        }

        unfold_spelling(self.context, call).ok()?
    }
}

impl Stop {
    /// This stop as a report that writes `written` names it: through the definition written that reaches it, where none of them names it. Why a recursion is not shown to end is read off its grading here, once, where it is told: making a circuit closes every call path of the recursion, and a look finds more stops than a report tells of.
    pub fn told(self, context: &Context, written: &[&Term]) -> Stopped {
        let Self {
            definition,
            local,
            goal,
        } = self;
        let named = written.iter().any(|term| {
            local.is_some_and(|local| term.mentions_free(&local))
                || term.first_declaration(|name| *name == definition).is_some()
        });
        let through = match named {
            true => None,
            false => written.iter().find_map(|term| {
                term.first_declaration(|name| reaches(context, name, &definition))
            }),
        };

        let graded = || match local {
            Some(local) => context
                .looping(&local)
                .map(|member| (&*member.graded, member.place)),
            None => context.graded(&definition),
        };
        let held = match goal {
            true => Held::Goal,
            false => Held::Loop(
                graded()
                    .and_then(|(graded, place)| graded.undescended(Some(place)))
                    .map(Box::new),
            ),
        };

        Stopped {
            definition,
            through,
            held,
        }
    }
}

/// The parts of `this` and `that`, the sides of a refused pair, between the ends they share: what comes off both alike leaves them apart whatever it is worth. A number added to either stops nothing, and is left out.
///
/// An end is shared as it is written, as conversion pairs two sums' addends in their order: that they may be added in another is a law, which it reads none of.
fn uncommon<'t>(this: &'t Term, that: &'t Term) -> [Vec<&'t Term>; 2] {
    let mut sides = [this, that];
    loop {
        sides = sides.map(without_successors);
        if sides[0] == sides[1] {
            return [Vec::new(), Vec::new()];
        }
        let [these, those] = sides.map(parts_of);
        sides = match between_shared_ends(&these, &those) {
            // The one part left of each may share ends of its own.
            [[part], [other]] if these.len().max(those.len()) > 1 => [part, other],
            parts => return parts.map(<[_]>::to_vec),
        };
    }
}

/// `term` with the successors it opens with taken off.
fn without_successors(mut term: &Term) -> &Term {
    while let Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(_, inner))) = &**term {
        term = inner;
    }

    term
}

/// What `term` adds or joins, in order, or itself where it does neither.
///
/// A sum is read as one written without parentheses is made: a left operand is opened where it is a sum too, and a right one is an addend whatever it is. So a sum that holds one node as both its operands many times over is read in its depth, and not in its paths.
fn parts_of(term: &Term) -> Vec<&Term> {
    if let Subterm::Intrinsic(
        Intrinsic::ListConcat { operands, .. } | Intrinsic::BytesConcat { operands },
    ) = &**term
    {
        return operands.iter().collect();
    }

    let mut parts = Vec::new();
    let mut left = term;
    while let Subterm::Intrinsic(
        Intrinsic::NatAdd(before, last) | Intrinsic::IntAdd(before, last),
    ) = &**left
    {
        parts.push(last);
        left = before;
    }
    parts.push(left);
    parts.reverse();

    parts
}

/// `these` and `those` with the terms both open with taken off, and then those both close with.
fn between_shared_ends<'p, 't>(
    these: &'p [&'t Term],
    those: &'p [&'t Term],
) -> [&'p [&'t Term]; 2] {
    let ahead = these
        .iter()
        .zip(those)
        .take_while(|(this, that)| this == that)
        .count();
    let [these, those] = [&these[ahead..], &those[ahead..]];
    let behind = these
        .iter()
        .rev()
        .zip(those.iter().rev())
        .take_while(|(this, that)| this == that)
        .count();

    [
        &these[..these.len() - behind],
        &those[..those.len() - behind],
    ]
}

/// Whether what `from` unfolds to names `to`, through the bodies of definitions closed over something not shown to end, each read once: any other reaches neither a loop nor a definition a goal is written in.
fn reaches(context: &Context, from: &Global, to: &Global) -> bool {
    let open = |name: &Global| {
        context
            .filed_totality(name)
            .is_none_or(|totality| !totality.is_total())
    };
    if !open(from) {
        return false;
    }

    let mut read = HashSet::from([*from]);
    let mut pending = VecDeque::from([*from]);
    while let Some(name) = pending.pop_front() {
        let Some(body) = context.declaration_body(&name).cloned() else {
            continue;
        };
        if body.first_declaration(|name| name == to).is_some() {
            return true;
        }
        while let Some(next) = body.first_declaration(|name| !read.contains(name) && open(name)) {
            read.insert(next);
            pending.push_back(next);
        }
    }

    false
}
