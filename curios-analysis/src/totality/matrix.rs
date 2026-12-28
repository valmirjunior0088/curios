//! A group's graded calls, and their closure under composition.
//!
//! One matrix per recursive call site grades every callee argument against every caller parameter ([`CallMatrix`], with its [`Size`](curios_core::Size) lattice, `curios-core`'s). The group is accepted when every **idempotent** matrix in the transitive closure carries a strict decrease on its diagonal — an idempotent matrix describes a call path that can repeat forever, so a decrease on it is a decrease that cannot be sustained.
//!
//! Nothing here reads a term. What a call argument *is* is [`Shape`](super::Shape)'s question, and grading one against a parameter is `Shape::against`; this module only composes the answers.

use {
    curios_core::CallMatrix,
    std::collections::{HashMap, HashSet, hash_map},
};

/// How far a group's transitive closure may outgrow one call for each ordered pair of its members.
///
/// Closure is worst-case exponential in the number of parameters: two calls that swap and rotate eight of them close to all 40 320 permutations. A group that blows past its bound is classified `Unfounded`, which is the conservative direction, and a group's calls reach it with the entries no descent passes through erased ([`decide`](super::decide)), so arguments permuted without shrinking close to nothing. The bound grows with the group ([`closure_limit`]), since members that all reach each other close to a call for every ordered pair of them whatever they descend on, and this is the room left for the matrices a pair may hold beyond its first.
pub const CLOSURE_LIMIT: usize = 4096;

/// The largest closure a group of `members` may reach: a call for each ordered pair of them, and [`CLOSURE_LIMIT`] beside.
pub fn closure_limit(members: usize) -> usize {
    CLOSURE_LIMIT.saturating_add(members.saturating_mul(members))
}

/// One graded call inside a group: from member `caller` to member `callee`, with the size relation its arguments bear to the caller's parameters.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Call {
    pub caller: usize,
    pub callee: usize,
    pub matrix: CallMatrix,
}

/// A group's calls closed under composition, each beside how the closure first made it.
#[derive(Debug)]
pub struct Closure {
    /// Every call the closure holds, in the order it made them: those of the calls it was given that start its paths, first, then each product of one more of them than the products before it.
    calls: Vec<Call>,
    /// How each call was first made, at its place in `calls`.
    made: Vec<Made>,
}

/// How the closure first made a call: given, at a place among the calls given, or the call at `extended` in the closure followed by the one given at `by`.
#[derive(Debug, Clone, Copy)]
enum Made {
    Given(usize),
    Extended { extended: usize, by: usize },
}

impl Closure {
    /// Every call the closure holds, in the order it made them: no product before every product of fewer calls.
    pub fn calls(&self) -> &[Call] {
        &self.calls
    }

    /// The places among the calls given of the calls that the call at `index` in [`Closure::calls`] was first made of, in the order they are made: its own where it was given, and a shortest product's where it was not.
    pub fn made_of(&self, index: usize) -> Vec<usize> {
        let mut factors = Vec::new();
        let mut at = index;
        loop {
            match self.made[at] {
                Made::Extended { extended, by } => {
                    factors.push(by);
                    at = extended;
                }
                Made::Given(given) => {
                    factors.push(given);
                    break;
                }
            }
        }
        factors.reverse();
        factors
    }
}

/// Why the calls close to nothing a verdict can read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Unclosed {
    /// The closure outgrew [`closure_limit`] for the members the calls name.
    Outgrown,
    /// Two calls that follow each other do not compose, the first made of the calls given at `made_of`, in order, and the second given at `by`: one is graded over other than its caller part's parameters.
    Unmatched { made_of: Vec<usize>, by: usize },
}

/// Close the call matrices transitively, or say why they close to nothing a verdict can read ([`Unclosed`]): the closure outgrew [`closure_limit`] for the members the calls name, or two calls that follow each other do not compose: a call graded over other than its caller part's parameters is one no path through the group can be read off, so the closure claims nothing rather than drop it.
///
/// The closure is what makes mutual recursion work without the analysis knowing which members were declared together: `/std/Cli/check`'s `problems` calls `beneath` which calls back, and only the composite path is a cycle.
///
/// By generator extension: every product of call matrices is a shorter product followed by its last factor, so extending each discovered element by the *generators* alone reaches the whole closure, and by those alone whose caller is the element's callee, held by their caller. So a closure costs the compositions it makes, one for each element and each generator that follows it, where composing every two elements costs `|closure|²` and trying every generator `|closure| × |calls|`. The first difference matters for a group whose closure dwarfs its calls, as one member handing its parameters on permuted closes to every permutation of them, and the second for a group of many members, where few calls follow any one. Breadth first: the calls are extended in the order they were made, so every product of fewer calls is made before any of more, and a call is first made by a shortest product, whose factors a report names ([`Closure::made_of`]). Each call is kept beside how it was first made, outside its equality, so a call made twice is one call.
pub fn close(calls: Vec<Call>) -> Result<Closure, Unclosed> {
    close_from(&calls, |_| true)
}

/// [`close`] of the call paths that start at a member `starts` holds of, alone: a call that starts elsewhere extends them and is none of them.
pub fn close_from(calls: &[Call], starts: impl Fn(usize) -> bool) -> Result<Closure, Unclosed> {
    let members = calls
        .iter()
        .flat_map(|call| [call.caller, call.callee])
        .collect::<HashSet<_>>()
        .len();
    let limit = closure_limit(members);
    let mut held = HashMap::<Call, usize>::new();
    let mut closure = Closure {
        calls: Vec::new(),
        made: Vec::new(),
    };
    // The generators, each call given taken once, by their caller, each caller's in the order given.
    let mut by_caller = HashMap::<usize, Vec<usize>>::new();
    let mut met = HashSet::new();
    for (given, call) in calls.iter().enumerate() {
        if !met.insert(call) {
            continue;
        }
        by_caller.entry(call.caller).or_default().push(given);
        if starts(call.caller) {
            held.insert(call.clone(), closure.calls.len());
            closure.calls.push(call.clone());
            closure.made.push(Made::Given(given));
        }
    }

    let mut extended = 0;
    while extended < closure.calls.len() {
        let callee = closure.calls[extended].callee;
        for &by in by_caller.get(&callee).into_iter().flatten() {
            let (first, second) = (&closure.calls[extended], &calls[by]);
            let Some(matrix) = first.matrix.compose(&second.matrix) else {
                return Err(Unclosed::Unmatched {
                    made_of: closure.made_of(extended),
                    by,
                });
            };
            let product = Call {
                caller: first.caller,
                callee: second.callee,
                matrix,
            };
            if let hash_map::Entry::Vacant(slot) = held.entry(product) {
                closure.calls.push(slot.key().clone());
                closure.made.push(Made::Extended { extended, by });
                slot.insert(closure.calls.len() - 1);
                if closure.calls.len() > limit {
                    return Err(Unclosed::Outgrown);
                }
            }
        }
        extended += 1;
    }

    Ok(closure)
}
