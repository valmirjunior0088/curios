//! What the walk of a group's bodies found, kept ([`Graded`]): the group's verdict, and why it is not shown to end, as a report names it, the calls of a call path that repeats without descending, read off the links the closure keeps ([`Closure::made_of`]) and the places the walk keeps.
//!
//! The elaborator's alone, which refuses what rests on such a group and names the calls. The certifier asks for the verdict and nothing else ([`group_totality`](super::group_totality)), off the same walk and by the same [`decide`], and no judgment reads why.

use {
    super::{
        Call, Closure, Found, Unclosed, close, close_from, decide, descending, open_parts,
        repeating, turned_at, walk_group,
    },
    crate::{Driver, Reducts, forceable},
    curios_common::Plicity,
    curios_core::{CallMatrix, Extent, Probe, RecGroup, Subterm, Term, Totality},
    curios_tracing::profile,
};

/// Why a group is not shown to end.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Undescended {
    /// The calls of a call path that repeats without descending.
    Circuit(Circuit),
    /// The closure outgrew its bound, so no call path of the group is shown to end.
    Outgrown,
    /// Calls whose composite the closure cannot read, one of them graded over other than its caller's parameters, so that it claims nothing.
    Ungraded(Vec<CircuitCall>),
}

/// A call path from a part back to itself that repeats without descending: the calls the closure first made it of, in the order they are made, and what going round them once hands each parameter of the part they start at.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Circuit {
    pub calls: Vec<CircuitCall>,
    /// The composite of the calls' matrices, graded against the parameters of the part the first call runs: no power of it is smaller on any of them, since a thread descending through it is one the closure keeps, which would have descended there too.
    pub round: CallMatrix,
}

/// One call of a circuit, as the walk met it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CircuitCall {
    pub caller: CircuitPart,
    pub callee: CircuitPart,
    /// What the call hands the callee's parameters, graded against the caller's, as the walk graded it.
    pub matrix: CallMatrix,
    /// The term the walk read the call off, where that kept a place.
    pub at: Option<Extent>,
    /// The callee's parameters handed, with no size claimed, what a `match` nothing decides answers.
    pub chosen: Vec<usize>,
}

/// A part a circuit's call runs or calls: its member, by the name its group binds it at, the path of the field lambda it is in the record the member's leading lambdas answer, empty for those lambdas, and its parameters, the member's and then the field lambda's own.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct CircuitPart {
    pub member: Option<String>,
    pub path: Vec<usize>,
    pub params: Vec<CircuitParam>,
}

/// A parameter of a part a circuit names: the name its binder was written with, where one was, whether it is hidden, a call filling it where its reader writes nothing, and whether it is a proof a recursion may descend on, some case of its family handing a proof out.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct CircuitParam {
    pub name: Option<String>,
    pub hidden: bool,
    pub proof: bool,
}

/// A group graded: every call its members' parts make, as one walk found and graded them, with what a report names each by. Its verdict is read off it ([`Graded::totality`]), and so is why it does not descend ([`Graded::undescended`]), which asks nothing of the checker and so never runs out. So a declaration keeps one with what its elaboration concluded, and a circuit is made of it where a report names one: making one closes every call path of the group, which nothing pays where nothing is refused.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Graded {
    parts: Vec<GradedPart>,
    calls: Vec<Call>,
    /// Where each of `calls` was read, at its place there.
    places: Vec<Option<Extent>>,
    /// Of each of `calls`, at its place there, what [`CircuitCall::chosen`] says.
    chosen: Vec<Vec<usize>>,
}

/// A part of a graded group, by the member it is of.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
struct GradedPart {
    member: usize,
    named: CircuitPart,
}

/// `group` graded: its calls found as [`group_totality`](super::group_totality) finds them.
pub fn graded<D: Driver>(driver: &mut D, group: &RecGroup) -> Result<Graded, D::Error> {
    profile!("graded");
    let opened = open_parts(driver, group);
    let Found {
        measures,
        calls,
        places,
        handed,
        mut reducts,
    } = walk_group(driver, &opened)?;
    let named = |index: usize| {
        group
            .iter()
            .next()
            .and_then(|scopes| scopes.body.hint(index))
            .map(str::to_string)
    };
    let mut parts = Vec::with_capacity(opened.parts.len());
    for (index, part) in opened.parts.iter().enumerate() {
        let mut params = Vec::with_capacity(part.params.len());
        for (position, (param, mark)) in part.params.iter().zip(&part.marks).enumerate() {
            params.push(CircuitParam {
                name: param.hint().map(str::to_string),
                hidden: *mark != Plicity::Explicit,
                proof: measures.may_descend(driver, index, position)?,
            });
        }
        parts.push(GradedPart {
            member: part.shape.member,
            named: CircuitPart {
                member: named(part.shape.member),
                path: part.shape.path.clone(),
                params,
            },
        });
    }

    let chosen = calls
        .iter()
        .zip(&handed)
        .map(|(call, handed)| chosen(driver, &mut reducts[call.caller], call, handed))
        .collect::<Result<_, _>>()?;

    Ok(Graded {
        parts,
        calls,
        places,
        chosen,
    })
}

/// The parameters of its callee `call` hands, with no size claimed, what a `match` nothing decides answers, written there or behind a definition's name. Each of `handed` is asked of what the walk reduced for it, so a report costs the declaration's budget no more than a step for each argument a definition chooses.
fn chosen<D: Driver>(
    driver: &mut D,
    reducts: &mut Reducts,
    call: &Call,
    handed: &[Term],
) -> Result<Vec<usize>, D::Error> {
    let mut chosen = Vec::new();
    for (column, argument) in handed.iter().enumerate().take(call.matrix.columns()) {
        let claimed = call.matrix.claimed().any(|(_, at, _)| at == column);
        let computes = matches!(
            &**argument,
            Subterm::Match(_) | Subterm::Apply(_) | Subterm::Let(_)
        );
        if claimed || !computes || !forceable(argument) {
            continue;
        }
        let reduced = driver.reduce_graded(argument, reducts).probed()?;
        if matches!(reduced.as_deref(), Some(Subterm::Match(_))) {
            chosen.push(column);
        }
    }

    Ok(chosen)
}

impl Graded {
    /// Whether every recursive call path of the group descends ([`decide`]), as [`group_totality`](super::group_totality) answers.
    pub fn totality(&self) -> Totality {
        decide(self.calls.clone())
    }

    /// Why the group is not shown to end, through the member `through` names where it names one, or `None` where it descends.
    ///
    /// The circuit through a member is the first the closure makes through one of the member's parts where it makes one, and the first it makes otherwise, as it is through `None`: every part on a call path that repeats without descending starts one, a rotation of it, so a circuit passes a member wherever one does. The closure makes the circuit of as few calls as any path that repeats there. It is the whole one where that stays within its bound, and otherwise the one [`decide`] makes, which holds a circuit wherever it refused the group by one.
    pub fn undescended(&self, through: Option<usize>) -> Option<Undescended> {
        let call = |given: usize| CircuitCall {
            caller: self.parts[self.calls[given].caller].named.clone(),
            callee: self.parts[self.calls[given].callee].named.clone(),
            matrix: self.calls[given].matrix.clone(),
            at: self.places[given],
            chosen: self.chosen[given].clone(),
        };

        let given = descending(self.calls.clone());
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
            Err(Unclosed::Outgrown) => return Some(Undescended::Outgrown),
            Err(Unclosed::Unmatched { mut made_of, by }) => {
                made_of.push(by);
                return Some(Undescended::Ungraded(
                    made_of.into_iter().map(call).collect(),
                ));
            }
        };
        let repeats = self.first_repeating(&closure, through)?;

        let made_of = closure.made_of(repeats);
        let round = made_of[1..]
            .iter()
            .try_fold(self.calls[made_of[0]].matrix.clone(), |round, given| {
                round.compose(&self.calls[*given].matrix)
            });
        let calls = made_of.into_iter().map(call).collect();

        Some(match round {
            Some(round) if round.rows() == round.columns() => {
                Undescended::Circuit(Circuit { calls, round })
            }
            _ => Undescended::Ungraded(calls),
        })
    }

    /// The place in `closure` of the first call that repeats without descending from one of `member`'s parts, and of the first from any part where none does: `None` where no call does.
    fn first_repeating(&self, closure: &Closure, member: Option<usize>) -> Option<usize> {
        let through = |index: &usize| {
            member.is_none_or(|member| self.parts[closure.calls()[*index].caller].member == member)
        };
        repeating(closure)
            .find(through)
            .or_else(|| repeating(closure).next())
    }
}
