//! Why a group is not known to terminate, as a report names it ([`undescended`]): the calls of a call path that repeats without descending, read off the links the closure keeps ([`Closure::made_of`]) and the places the walk keeps.
//!
//! Found where the elaborator files a definition's verdict and stored beside it, for a refusal's report to name, which is why its types are archived; never read by a judgment: a verdict is what [`decide`](super::decide) answers, one bit, and this walks the group again, so no judgment either checker makes reads it.

use {
    super::{
        Closure, Found, Part, Unclosed, close, close_from, descending, open_parts, repeating,
        turned_at, walk_group,
    },
    crate::Driver,
    curios_common::Plicity,
    curios_core::{CallMatrix, Extent, RecGroup},
};

/// Why a group is not known to terminate.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub enum Undescended {
    /// The calls of a call path that repeats without descending.
    Circuit(Circuit),
    /// The closure outgrew its bound, so no call path of the group is shown to descend.
    Outgrown,
    /// Calls whose composite the closure cannot read, one of them graded over other than its caller's parameters, so that it claims nothing.
    Ungraded(Vec<CircuitCall>),
}

/// A call path from a part back to itself that repeats without descending: the calls the closure first made it of, in the order they are made, and what going round them once hands each parameter of the part they start at.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Circuit {
    pub calls: Vec<CircuitCall>,
    /// The composite of the calls' matrices, graded against the parameters of the part the first call runs: no power of it is smaller on any of them, since a thread descending through it is one the closure keeps, which would have descended there too.
    pub round: CallMatrix,
}

/// One call of a circuit, as the walk met it.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct CircuitCall {
    pub caller: CircuitPart,
    pub callee: CircuitPart,
    /// What the call hands the callee's parameters, graded against the caller's, as the walk graded it.
    pub matrix: CallMatrix,
    /// The term the walk read the call off, where that kept a place.
    pub at: Option<Extent>,
}

/// A part a circuit's call runs or calls: its member, by the name its group binds it at, the path of the field lambda it is in the record the member's leading lambdas answer, empty for those lambdas, and its parameters, the member's and then the field lambda's own.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct CircuitPart {
    pub member: Option<String>,
    pub path: Vec<usize>,
    pub params: Vec<CircuitParam>,
}

/// A parameter of a part a circuit names: the name its binder was written with, where one was, and whether it is hidden, a call filling it where its reader writes nothing.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct CircuitParam {
    pub name: Option<String>,
    pub hidden: bool,
}

/// Why `group` is not known to terminate, through each member `through` names, its calls found again as [`group_totality`](super::group_totality) finds them, or `None` where it descends: one answer for each entry of `through`, from one walk and one closure.
///
/// The circuit through a member is the first the closure makes through one of the member's parts where it makes one, and the first it makes otherwise, as it is through `None`: every part on a call path that repeats without descending starts one, a rotation of it, so a circuit passes a member wherever one does. The closure makes the circuit of as few calls as any path that repeats there. It is the whole one where that stays within its bound, and otherwise the one [`decide`](super::decide) makes, which holds a circuit wherever it refused the group by one.
pub fn undescended<D: Driver>(
    driver: &mut D,
    group: &RecGroup,
    through: &[Option<usize>],
) -> Result<Option<Vec<Undescended>>, D::Error> {
    let opened = open_parts(driver, group);
    let Found { calls, places } = walk_group(driver, &opened)?;
    let named = |index: usize| {
        group
            .iter()
            .next()
            .and_then(|scopes| scopes.body.hint(index))
            .map(str::to_string)
    };
    let part = |index: usize| {
        let part = &opened.parts[index];
        CircuitPart {
            member: named(part.shape.member),
            path: part.shape.path.clone(),
            params: part
                .params
                .iter()
                .zip(&part.marks)
                .map(|(param, mark)| CircuitParam {
                    name: param.hint().map(str::to_string),
                    hidden: *mark != Plicity::Explicit,
                })
                .collect(),
        }
    };
    let call = |given: usize| CircuitCall {
        caller: part(calls[given].caller),
        callee: part(calls[given].callee),
        matrix: calls[given].matrix.clone(),
        at: places[given],
    };
    let each = |answer: Undescended| Some(vec![answer; through.len()]);

    let given = descending(calls.clone());
    // Where the whole closure outgrows its bound the one `decide` makes may not, and a circuit it refuses the group by is then among it.
    let closed = close(given.clone()).or_else(|unclosed| match unclosed {
        Unclosed::Outgrown => {
            let turned_at = turned_at(&given);
            close_from(&given, |member| turned_at.contains(&member))
        }
        unmatched => Err(unmatched),
    });
    let closure = match closed {
        Ok(closure) => closure,
        Err(Unclosed::Outgrown) => return Ok(each(Undescended::Outgrown)),
        Err(Unclosed::Unmatched { mut made_of, by }) => {
            made_of.push(by);
            return Ok(each(Undescended::Ungraded(
                made_of.into_iter().map(call).collect(),
            )));
        }
    };
    if repeating(&closure).next().is_none() {
        return Ok(None);
    }

    Ok(Some(
        through
            .iter()
            .map(|member| {
                let repeats = first_repeating(&closure, &opened.parts, *member)
                    .expect("a closure with a call that repeats without descending has a first");
                let made_of = closure.made_of(repeats);
                let round = made_of[1..]
                    .iter()
                    .try_fold(calls[made_of[0]].matrix.clone(), |round, given| {
                        round.compose(&calls[*given].matrix)
                    });
                let calls = made_of.into_iter().map(call).collect();
                match round {
                    Some(round) if round.rows() == round.columns() => {
                        Undescended::Circuit(Circuit { calls, round })
                    }
                    _ => Undescended::Ungraded(calls),
                }
            })
            .collect(),
    ))
}

/// The place in `closure` of the first call that repeats without descending from one of `member`'s parts, and of the first from any part where none does.
fn first_repeating(closure: &Closure, parts: &[Part], member: Option<usize>) -> Option<usize> {
    let through = |index: &usize| {
        member.is_none_or(|member| parts[closure.calls()[*index].caller].shape.member == member)
    };
    repeating(closure)
        .find(through)
        .or_else(|| repeating(closure).next())
}
