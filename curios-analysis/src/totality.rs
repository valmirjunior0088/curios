//! Size-change termination: which recursions descend.
//!
//! Curios keeps general recursion. What it cannot keep is a judgment that unfolds a recursion whose end nothing shows: the unfolding may never finish, and one step of `def flip(b: Bool) -> Bool => Bool/not(flip(b));` holds a truth value equal to its negation. So the members of a group that descends unfold, and those of one that does not stand for nothing and owe a value of what they answer. This module supplies the fact both checkers decide that by: whether a recursive group terminates on every call path.
//!
//! A group is accepted by the size-change principle (Lee–Jones–Ben-Amram, in the shape Abel's `foetus` gave it for dependent types). Each recursive call contributes a **call matrix** grading every callee argument against every caller parameter as strictly smaller, equal, or unrelated. The matrices are closed transitively under composition, and the group is accepted when every **idempotent** matrix in that closure carries a strict decrease on its diagonal — an idempotent matrix describes a call path that can repeat forever, so a decrease on it is a decrease that cannot be sustained. Before they are closed, the entries no descent can pass through are erased ([`decide`]): a descending thread stays, from some call on, among argument positions that reach each other, so the erasing moves no verdict, and it keeps arguments that permute among themselves without shrinking from closing to a matrix for each permutation.
//!
//! Size-change rather than structural recursion because the standard library needs it. `/std/List/sort_by`'s `merge` descends on *either* of two lists depending on the arm, and `/std/Cli/check`'s `problems` and `beneath` close only across their two members, as `/std/Cli/parse`'s `command` and `chosen`, `/std/Cli`'s `variables` and `variables_of`, and `/std/Tui`'s `asked` and `all` do. A rule keyed to one designated argument rejects all of them, and a fold cannot express them either, because a fold cannot short-circuit. `problems` is reached by a type — `/std/Cli/WellFormed` is `Clear(check/problems(command, version))`, a proposition every `Cli` holds a proof of — so a structural rule would leave a declared command line's type unformed.
//!
//! **Match refinement is part of the size order, not an optimization.** A parameter scrutinized by an enclosing arm is expanded through that arm's constructor before it is compared, so in `merge`'s `[y, ..ys]` arm the tail `ys` grades *smaller* than `b`, and in an arm that refined `x` to the empty run a literal `0x[]` argument grades *equal* to `x` rather than unknown. Without that, matrices of calls that cannot follow each other compose to one with no decrease anywhere on its diagonal, and the group is rejected on a call path that cannot actually occur; most of `/std`'s recursive groups would be.
//!
//! **An application of a proposition's constructor payload is a child of the constructor, and that is the whole of what lets a proof recurse along an accessibility predicate.** The size order reads a value as a finite tree, and a function-typed payload of a proof is a branching node whose children are its applications, so `below(y, r)` sits below `intro(x, below)` for the reason `below` itself does. The premise is that the payload's value *is* a finite tree: a proof's case is read as the last step of a least derivation of its proposition, and a proof that names a recursion not shown to end is read with the value the recursion's type has in its place, which is such a tree. A datum's payload has no such premise, since general recursion builds one under a lambda, `def wrap(n: Nat) -> W => W/node((k) => wrap(n))`, whose every application hands back a `W` no smaller, so an arm of a family at `Type` binds its payloads below the scrutinee and reads no application of one as below it. Agda's structural order states the rule for any function-typed constructor argument, every definition there being total; Rocq's guard keys it to the payload's codomain, and so does the walk here: it keeps the size of a proof whose type names what it proves, and of no other ([`measure`]).
//!
//! # Shared, not duplicated
//!
//! Both checkers run *this* engine, through [`Driver`]: it is a total function of post-zonk terms, so a second implementation would be a second run of the same function on the same input rather than a second opinion. What each makes of the verdict is one rule as well: a member of a group that is `Total` unfolds, and one of any other stands for nothing in every judgment, a type or a proof as a number. A classification short of `Total` is no error: a group that does not descend is a program, a corecursive or a productive one among them, and what it owes is that each member's type has a value, which refuses `def f : False = f` and which the certifier alone asks.
//!
//! # Discovery, grading, and closure are three things
//!
//! Finding a group's calls, grading each against its caller's parameters, and closing the graded calls into a verdict are separate here. [`grade()`] reads one call's arguments under a [`SizeContext`] — what the arms enclosing it established — and [`decide`] closes a group's calls and demands a descent on every cycle. [`group_totality`] is one way to feed them: the discovery walk, which traverses member bodies for calls on its own. A walk that meets calls another way, while typing the bodies, grades and closes them with the same two functions, so the two differ only in how calls are found.

mod matrix;
pub use matrix::Call;
use matrix::*;

mod circuit;
pub use circuit::{Circuit, CircuitCall, CircuitParam, CircuitPart, Graded, Undescended, graded};

mod part;
use part::*;
pub use part::{
    FieldPlace, GroupParts, PartShape, Peeled, Segment, Stored, TOTALITY_PARTS, base_part,
    call_path, group_parts, handed_member, part_calls, peel, stored_calls,
};

mod measure;
pub use measure::Measures;

mod shape;
use shape::*;

mod grade;
use grade::*;
pub use grade::{
    Answer, Applied, SizeContext, Standing, binder_bounds, grade, handed, handed_within,
    refined_by_arm, ruled_out,
};

#[cfg(test)]
mod tests;

use {
    crate::{Driver, relevance},
    curios_common::{recurse, strongly_connected},
    curios_core::{
        Advance, Applications, Arity, Bound, Build, CallMatrix, Carrier, Cases, Extent, Field,
        FieldApplications, Free, Func, FuncType, Global, InductType, Intrinsic, Many, Match, Names,
        One, PartApplications, Probe, Proj, RecGroup, Scope, Size, Struct, StructType, Subterm,
        Telescope, Term, Totality, Tuple, TupleType, Two, Variant,
    },
    curios_num::Natural,
    curios_tracing::profile,
    std::{
        collections::{BTreeMap, BTreeSet, HashMap, HashSet, hash_map},
        slice,
    },
};

/// Whether every recursive call path in `group` descends, discovering the calls by walking its member bodies: `Total` where it does, and `Unfounded` where it does not, a group's verdict being of its own recursion alone.
///
/// This is the whole of size-change termination over a group's bodies: collect one matrix per call site, close them under composition, and demand a decrease on the diagonal of every idempotent result — [`decide`]. A group with no recursive call at all closes to nothing and is accepted.
pub fn group_totality<D: Driver>(driver: &mut D, group: &RecGroup) -> Result<Totality, D::Error> {
    profile!("group_totality");
    let opened = open_parts(driver, group);
    Ok(decide(walk_group(driver, &opened)?.calls))
}

/// Every call of the parts `opened`, found by walking each in turn for the calls it makes, and where each was read.
fn walk_group<D: Driver>(driver: &mut D, opened: &Opened) -> Result<Found, D::Error> {
    let shapes = opened
        .parts
        .iter()
        .map(|part| part.shape.clone())
        .collect::<Vec<_>>();
    let arities = shapes.iter().map(|shape| shape.arity).collect();
    let named = Names::new(opened.members.iter().copied());
    let mut found = Found {
        measures: Measures::of(driver, &opened.parts)?,
        calls: Vec::new(),
        places: Vec::new(),
    };
    for (index, part) in opened.parts.iter().enumerate() {
        let mut walk = Walk {
            driver,
            members: &opened.members,
            named: &named,
            stored: &opened.stored,
            parts: &shapes,
            arities: &arities,
            caller: index,
            params: &part.params,
            types: &part.types,
            measures: found.measures.within(index, &part.params),
            arguments: HashMap::new(),
            context: SizeContext::default(),
            walked: HashMap::new(),
            calls: Vec::new(),
            places: Vec::new(),
            tracked: None,
        };
        walk.walk(part)?;
        found.calls.extend(walk.calls);
        found.places.extend(walk.places);
    }

    Ok(found)
}

/// A group's calls as its walk found them ([`walk_group`]), each beside where it was read, and what its parts' parameters are measured by.
struct Found {
    measures: Measures,
    calls: Vec<Call>,
    places: Vec<Option<Extent>>,
}

/// How many matrices a parameter's applications may close to before the parameter is summarized as used otherwise: the conservative direction, as a closure past its bound is `Unfounded`.
const APPLICATIONS_LIMIT: usize = 64;

/// How each part of each member of `group` applies its parameters ([`Applications`]): for a parameter at a position no part uses otherwise than as the head of an application, a field of it applied, or handed on unchanged, itself or a field of it — at that position to a member taking a parameter there, called or itself handed where its callee applies it, or to a definition whose summary applies what it is handed — every application of it the part makes, graded against the part's parameters, and every one reached through a path of the group's calls, graded through the path. A member's leading lambdas are one part, and each field lambda of the record under them another ([`PartShape`]), over the member's parameters and then its own; each states what its own call applies, the leading lambdas' what they apply as they answer the record whatever a field lambda applies, which a reader of a path into a field adds to the field's ([`handed`]).
///
/// **Only where every use is seen.** A use the walk cannot follow — the parameter stored, returned, handed to a definition that states nothing of it, handed to a member at another position or past its parameters, or named in a type its body writes anywhere but on a parameter of the part — leaves the position unsummarized in every part, and a call through it is graded as it is without a summary. A callee's applications at a place are counted in a part's summary only where the part hands its parameter on there; a member call handing that place something other than the parameter, from a part that hands the parameter on there in another call, hands the callee another function, whose applications the summary then counts as well: more matrices claim less, never more.
///
/// **Only where a parameter can be applied.** A group whose every part is a member's leading lambdas, none of a type that is applied or projected, summarizes nothing and its bodies are not walked, as [`definition_applications`] reads a definition: a walk of a body full of written proofs costs what the proofs weigh, and finds nothing a summary could state.
pub fn group_applications<D: Driver>(
    driver: &mut D,
    group: &RecGroup,
) -> Result<Vec<Applications>, D::Error> {
    profile!("group_applications");
    let Opened {
        parts,
        stored,
        members,
        ..
    } = open_parts(driver, group);
    if apply_nothing(driver, &parts)? {
        return Ok(vec![Applications::default(); members.len()]);
    }
    summaries(driver, &members, parts, &stored)
}

/// How a definition that is no recursive group applies its parameters, as [`group_applications`] reads a member's: `None` where it states nothing of any parameter ([`Applications::states_nothing`]), and where no parameter of its leading lambdas is of a type that is applied or projected, whose body is not walked.
pub fn definition_applications<D: Driver>(
    driver: &mut D,
    body: &Term,
) -> Result<Option<Applications>, D::Error> {
    profile!("definition_applications");
    let Some(parts) = open_definition(driver, body)? else {
        return Ok(None);
    };
    let applications = summaries(driver, &[], parts, &[])?;
    Ok(applications
        .into_iter()
        .next()
        .filter(|applications| !applications.states_nothing()))
}

/// The summaries of the members whose parts are `parts` and whose fields store what `stored` says, walked as parts of the group whose members stand for `members` where there is one, and as parts of the lone member of no group where `members` is empty ([`group_applications`]).
fn summaries<D: Driver>(
    driver: &mut D,
    members: &[Free],
    parts: Vec<Part>,
    stored: &[Stored],
) -> Result<Vec<Applications>, D::Error> {
    let shapes = parts
        .iter()
        .map(|part| part.shape.clone())
        .collect::<Vec<_>>();
    let arities = shapes.iter().map(|shape| shape.arity).collect::<Vec<_>>();
    let named = Names::new(members.iter().copied());
    let measures = Measures::of(driver, &parts)?;

    let mut calls = Vec::new();
    let mut uses = Vec::new();
    for (index, part) in parts.iter().enumerate() {
        let mut walk = Walk {
            driver,
            members,
            named: &named,
            stored,
            parts: &shapes,
            arities: &arities,
            caller: index,
            params: &part.params,
            types: &part.types,
            measures: measures.within(index, &part.params),
            arguments: HashMap::new(),
            context: SizeContext::default(),
            walked: HashMap::new(),
            calls: Vec::new(),
            places: Vec::new(),
            tracked: Some(Tracked::new(arities[index])),
        };
        walk.walk(part)?;
        calls.extend(walk.calls);
        uses.push(walk.tracked.expect("a tracking walk keeps its record"));
    }

    let width = arities.iter().copied().max().unwrap_or(0);
    let seen = (0..width)
        .map(|position| {
            uses.iter()
                .all(|used| !used.escaped.get(position).copied().unwrap_or(false))
        })
        .collect::<Vec<_>>();
    let closed = close(calls).ok();

    // Every member has a part, its leading lambdas, so the members are counted off the parts.
    let count = shapes
        .iter()
        .map(|shape| shape.member + 1)
        .max()
        .unwrap_or(0);
    Ok((0..count)
        .map(|member| {
            let summaries = member_parts(&shapes, member)
                .map(|part| {
                    let mut fields = Vec::new();
                    let applied = (0..arities[part])
                        .map(|position| {
                            let closed = closed.as_ref().filter(|_| seen[position])?;
                            // The applications of the parameter, or of its field at `path`, the part's own call makes: its own, and each reached through a path of the group's calls, a field read out of a member's record calling the leading lambdas that answered it too ([`part_calls`]). A callee's applications at the parameter's place are composed only into a part that hands the parameter on there, being of what it handed, and a field is applied through such a call as the parameter is. What the leading lambdas apply as they answer the record a field lambda is called on is theirs, which a reader of the path adds ([`handed`]).
                            let reached = |path: Option<&[usize]>| {
                                let mut matrices = BTreeSet::new();
                                for applied in uses[part].at(position, path) {
                                    matrices.insert(applied.over(arities[part]));
                                }
                                let handed = uses[part].handed[position];
                                for call in closed
                                    .calls()
                                    .iter()
                                    .filter(|call| handed && call.caller == part)
                                {
                                    for applied in uses[call.callee].at(position, path) {
                                        let through = call.matrix.compose(&applied)?;
                                        matrices.insert(through.over(arities[part]));
                                    }
                                }
                                (matrices.len() <= APPLICATIONS_LIMIT)
                                    .then(|| matrices.into_iter().collect::<Vec<_>>())
                            };
                            let own = reached(None)?;
                            let paths = uses
                                .iter()
                                .flat_map(|used| used.paths(position))
                                .collect::<BTreeSet<_>>();
                            let mut found = Vec::new();
                            for path in paths {
                                let applied = reached(Some(&path))?;
                                found.push(FieldApplications {
                                    position,
                                    path,
                                    applied,
                                });
                            }
                            fields.extend(found);
                            Some(own)
                        })
                        .collect();
                    // Filed whatever it states: a reader takes a field no part lies at for one the leading lambdas filled, whose uses their own summary states, so a part left out would be read as applying nothing.
                    PartApplications::new(shapes[part].path.clone(), applied, fields)
                })
                .collect();
            Applications::new(summaries)
        })
        .collect())
}

/// What a walk summarizing its member's parameters found of each ([`group_applications`]): the matrices of its applications and of its fields', and whether it is used otherwise.
struct Tracked {
    applied: Vec<Vec<CallMatrix>>,
    /// Each field path of a parameter applied, with the matrix grading that application.
    fields: Vec<Vec<(Vec<usize>, CallMatrix)>>,
    /// Whether a parameter is handed on at its own place to a member taking one there: the place the summary composes the group's calls through, a callee's applications there being of what this part handed it.
    handed: Vec<bool>,
    escaped: Vec<bool>,
}

impl Tracked {
    fn new(params: usize) -> Self {
        Self {
            applied: vec![Vec::new(); params],
            fields: vec![Vec::new(); params],
            handed: vec![false; params],
            escaped: vec![false; params],
        }
    }

    /// The matrices of the applications of the parameter at `position`, or, given `path`, of its field there.
    fn at(&self, position: usize, path: Option<&[usize]>) -> Vec<CallMatrix> {
        match path {
            None => self.applied.get(position).cloned().unwrap_or_default(),
            Some(path) => self
                .fields
                .get(position)
                .into_iter()
                .flatten()
                .filter(|(at, _)| at == path)
                .map(|(_, matrix)| matrix.clone())
                .collect(),
        }
    }

    /// Each field path of the parameter at `position` applied.
    fn paths(&self, position: usize) -> Vec<Vec<usize>> {
        self.fields
            .get(position)
            .into_iter()
            .flatten()
            .map(|(path, _)| path.clone())
            .collect()
    }
}

/// A parameter's field applied, read off its path's steps: the fields projected first, at least one, and every step after them arguments, at least one — `e.0(x, y)`, `e.1.0(y)`. A path any other way, a field of what an application answers among them, is no such application.
fn field_application(steps: &[Segment]) -> Option<(Vec<usize>, Vec<Term>)> {
    let fields = steps
        .iter()
        .take_while(|step| matches!(step, Segment::Field(_)))
        .map(|step| match step {
            Segment::Field(slot) => *slot,
            Segment::Arguments(_) => unreachable!("taken while fields"),
        })
        .collect::<Vec<_>>();
    let rest = &steps[fields.len()..];
    if fields.is_empty()
        || rest.is_empty()
        || rest.iter().any(|step| matches!(step, Segment::Field(_)))
    {
        return None;
    }
    let arguments = rest.iter().flat_map(Segment::arguments).cloned().collect();
    Some((fields, arguments))
}

/// Whether `calls`, every graded call of one group, close to no call path that can repeat forever without a strict decrease: `Total` where they do, `Unfounded` where they do not.
///
/// The closure and the verdict are shared by every walk that finds a group's calls, whichever walk met them.
///
/// **The paths closed are those that start at a member `turned_at` picks**, since every cycle passes one of them and a path that repeats without descending does so from each member it passes. Let the path from a member `p` compose to `G`, idempotent and claiming no decrease on its diagonal, and pass `s`: `A` from `p` to `s` and then `B` back, `G = AB`. Then `BGA` is a path from `s` to itself, idempotent as `G` is, and a decrease on its diagonal would be a thread `B`, `G`, `A` closes at a parameter of `p`, so one on the diagonal of `ABG`, which is `G`. So the verdict is the whole closure's wherever that stays within its bound, and is reached where only the whole one outgrows it.
pub fn decide(calls: Vec<Call>) -> Totality {
    profile!("decide");
    let calls = descending(calls);
    // Two calls that follow each other and do not compose; claim nothing.
    if !compose(&calls) {
        return Totality::Unfounded;
    }
    let turned_at = turned_at(&calls);
    match close_from(&calls, |member| turned_at.contains(&member)) {
        Ok(closure) if repeating(&closure).next().is_none() => Totality::Total,
        // The closure outgrew its bound; claim nothing.
        _ => Totality::Unfounded,
    }
}

/// Whether every two of `calls` that follow each other compose: whether each hands its callee as many arguments as the calls the callee makes are graded over parameters. Asked of them all, since the paths [`decide`] closes meet only what follows a cycle's member.
fn compose(calls: &[Call]) -> bool {
    let mut graded_over = BTreeMap::<usize, BTreeSet<usize>>::new();
    for call in calls {
        let rows = call.matrix.rows();
        graded_over.entry(call.caller).or_default().insert(rows);
    }

    calls.iter().all(|call| {
        graded_over
            .get(&call.callee)
            .is_none_or(|rows| rows.iter().all(|rows| *rows == call.matrix.columns()))
    })
}

/// Members every cycle of `calls` passes one of: the callee of each call that is called at least as often as the call's caller, by the distinct calls of each. A cycle comes back to where it began, so it holds such a call. A member that hundreds call back is then alone, where each of them would be taken otherwise.
///
/// **Read off the calls as a set.** Which members are taken decides how many paths [`decide`] closes, so whether they stay within the bound. Neither the place a member stands at in its group, which its name gives it, nor a call written twice, which typing meets twice and a walk that passes over a `let`'s copies once, moves which are taken, so none moves the verdict.
fn turned_at(calls: &[Call]) -> BTreeSet<usize> {
    let mut called = BTreeMap::<usize, usize>::new();
    let mut met = HashSet::new();
    for call in calls.iter().filter(|call| met.insert(*call)) {
        *called.entry(call.callee).or_default() += 1;
    }

    calls
        .iter()
        .filter(|call| called.get(&call.callee) >= called.get(&call.caller))
        .map(|call| call.callee)
        .collect()
}

/// The places in `closure`'s calls, in the order it made them, of each call from a part to itself that may repeat forever without descending: an idempotent one with no decrease on its diagonal, and one whose matrix is not square, graded over other than the part's parameters, so that it claims nothing, as a closure that cannot compose it does.
fn repeating(closure: &Closure) -> impl Iterator<Item = usize> + '_ {
    closure
        .calls()
        .iter()
        .enumerate()
        .filter_map(|(index, call)| {
            let repeats = call.caller == call.callee
                && (call.matrix.rows() != call.matrix.columns()
                    || (call.matrix.is_idempotent() && !call.matrix.descends()));
            repeats.then_some(index)
        })
}

/// `calls` with each entry kept only where a descent can pass through it: where the caller's parameter it grades against and the callee's argument it grades lie in one strongly connected component of the graph whose nodes are each part's parameters and whose edges are the entries the calls claim ([`strongly_connected()`]), and that component holds an entry that is `Less`. Every other entry claims nothing.
///
/// **No verdict within the bound moves.** A group descends where every infinite run of its calls carries a thread through their entries that descends infinitely often (Lee, Jones and Ben-Amram), and such a thread is a walk in this graph: from some call on it stays in the one component it ends in, whose entries hold its decreases. Every entry it takes from there on is kept, so the calls kept carry a descending thread wherever the calls given did; and an entry erased claims nothing, so it can make a group refused, never accepted. What it spares is the closure's size: calls that permute arguments no call shrinks close to a matrix for each permutation, and erased they close to none.
fn descending(calls: Vec<Call>) -> Vec<Call> {
    let entries = |call: &Call| {
        let (caller, callee) = (call.caller, call.callee);
        call.matrix
            .claimed()
            .map(move |(row, column, size)| ((caller, row), (callee, column), size))
            .collect::<Vec<_>>()
    };
    let mut successors = BTreeMap::<(usize, usize), Vec<(usize, usize)>>::new();
    for call in &calls {
        for (from, to, _) in entries(call) {
            successors.entry(from).or_default().push(to);
        }
    }
    let components = strongly_connected(successors.keys().copied(), |position| {
        successors.get(&position).into_iter().flatten().copied()
    });
    let mut component = BTreeMap::new();
    for (id, positions) in components.iter().enumerate() {
        for &position in positions {
            component.insert(position, id);
        }
    }
    let descends = calls
        .iter()
        .flat_map(entries)
        .filter(|(from, to, size)| *size == Size::Less && component[from] == component[to])
        .map(|(from, _, _)| component[&from])
        .collect::<BTreeSet<_>>();

    calls
        .into_iter()
        .map(|call| {
            let (caller, callee) = (call.caller, call.callee);
            Call {
                matrix: call.matrix.retained(|row, column| {
                    let within = component[&(caller, row)];
                    within == component[&(callee, column)] && descends.contains(&within)
                }),
                ..call
            }
        })
        .collect()
}

/// One member body's traversal: it finds the recursive calls, and has [`grade()`] grade each under the context its arms built.
struct Walk<'a, D: Driver> {
    driver: &'a mut D,
    /// The names the group's members stand for, which the walk reads as its callees, and none where it walks a definition that is no group, whose calls are all of other declarations ([`open_parts`]).
    members: &'a [Free],
    /// The same names, as a term's cache of what it mentions is asked them.
    named: &'a Names,
    /// The fields of the group's records that store a member.
    stored: &'a [Stored],
    /// The group's parts, which a call's path is read against ([`part_calls`]).
    parts: &'a [PartShape],
    /// Each part's arity — the columns a call to it is graded over.
    arities: &'a Vec<usize>,
    /// The part whose runs are walked, and its parameters: its member's, and a field lambda's after them.
    caller: usize,
    params: &'a [Free],
    /// The declared types of the leading lambdas' parameters, the first of `params`.
    types: &'a [Term],
    /// What a call keeps a size of, told each name as the walk opens it.
    measures: Measures,
    /// What each binder of a lambda applied on the spot is read as where a size is ([`Walk::graded`]): its argument, read so itself. A name is minted once, so none is taken back.
    arguments: HashMap<Free, Term>,
    /// What the arms enclosing the position being walked have established, entered on the way into an arm and left on the way out.
    context: SizeContext,
    /// The `let` values the walk is past, in a later binding of their `let` or in its tail, each walked where its `let` binds it, and how many `let`s bind each. The walk reads a later binding and the tail with each binder standing for its value, so they hold a copy at every use; a copy is the value's calls again, with the same arguments, and what held where the `let` binds it still holds wherever one stands. So the matrix graded at the binding describes every copy, and a copy is passed over. Scoped to the `let`: past it the same term is another position, read under what holds there.
    walked: HashMap<Term, usize>,
    calls: Vec<Call>,
    /// Where each of `calls` was read, at its place there: the term the walk read it off, where that kept a place.
    places: Vec<Option<Extent>>,
    /// The record of its part's parameters a walk for [`group_applications`] keeps, and `None` for a walk deciding descent alone, which grades nothing but the group's calls and so spends exactly what the decision does.
    tracked: Option<Tracked>,
}

impl<D: Driver> Walk<'_, D> {
    /// Record a call to member `callee` with `arguments`, graded against the caller's parameters under what the enclosing arms established, read at `at`.
    fn call(
        &mut self,
        callee: usize,
        arguments: &[Term],
        at: Option<Extent>,
    ) -> Result<(), D::Error> {
        let sizes = self.all_graded(arguments);
        let call = grade(
            self.driver,
            &mut self.context,
            self.caller,
            self.params,
            callee,
            self.arities[callee],
            &sizes,
        )?;
        let call = self.measures.kept(call, arguments);
        self.calls.push(call);
        self.places.push(at);
        Ok(())
    }

    /// Have `binder`, of a lambda applied on the spot, whose type is written `type_`, stand for `argument` where a size is read, and nowhere else.
    fn stand_for(&mut self, binder: Free, type_: &Term, argument: &Term) -> Result<(), D::Error> {
        self.measures
            .stand_for(self.driver, binder, type_, argument)?;
        let argument = self.graded(argument);
        self.arguments.insert(binder, argument);

        Ok(())
    }

    /// `term` as a size is read off it: each binder of a lambda applied on the spot that it names read as its argument, as the certifier's typing reads one.
    fn graded(&self, term: &Term) -> Term {
        if self.arguments.is_empty() || !term.has_local_free() {
            return term.clone();
        }
        let arguments = term
            .mentions()
            .locals()
            .filter_map(|name| Some((*name, self.arguments.get(name)?.clone())))
            .collect::<Vec<_>>();

        term.substitute(&arguments)
    }

    /// Each of `terms` as a size is read off it ([`Walk::graded`]).
    fn all_graded(&self, terms: &[Term]) -> Vec<Term> {
        terms.iter().map(|term| self.graded(term)).collect()
    }

    /// `steps`, each argument as a size is read off it ([`Walk::graded`]).
    fn steps_graded(&self, steps: &[Segment]) -> Vec<Segment> {
        steps
            .iter()
            .map(|step| match step {
                Segment::Arguments(arguments) => Segment::Arguments(self.all_graded(arguments)),
                Segment::Field(slot) => Segment::Field(*slot),
            })
            .collect()
    }

    /// Where a walk summarizing its member's parameters keeps a record, the position of `name` among them.
    fn tracked_position(&self, name: Option<&Free>) -> Option<usize> {
        let tracked = self.tracked.as_ref()?;
        self.params
            .iter()
            .position(|param| Some(param) == name)
            .filter(|position| *position < tracked.escaped.len())
    }

    /// Where `term` is a parameter a summarizing walk keeps a record of, or a field of one, `e.1.0`: the parameter's position, and the slots the term projects out of it, in order.
    fn tracked_path(&self, term: &Term) -> Option<(usize, Vec<usize>)> {
        let (root, steps) = call_path(term);
        let Subterm::Var(var) = &*root else {
            return None;
        };
        let position = self.tracked_position(var.as_free())?;
        let slots = steps
            .iter()
            .map(|step| match step {
                Segment::Field(slot) => Some(*slot),
                Segment::Arguments(_) => None,
            })
            .collect::<Option<Vec<_>>>()?;
        Some((position, slots))
    }

    /// Whether `term` names a parameter a summarizing walk keeps a record of.
    fn names_tracked(&self, term: &Term) -> bool {
        self.tracked.is_some() && self.params.iter().any(|param| term.mentions_free(param))
    }

    /// The member of the group walked that `term` is, where it is one, by the name the member stands for.
    fn member(&self, term: &Term) -> Option<usize> {
        member_named(self.members, term)
    }

    /// Record an application of the parameter at `position` to `arguments`, or of its field at `path`, graded against the member's parameters under what the enclosing arms established.
    fn applied(
        &mut self,
        position: usize,
        path: Option<Vec<usize>>,
        arguments: &[Term],
    ) -> Result<(), D::Error> {
        let sizes = self.all_graded(arguments);
        let graded = grade(
            self.driver,
            &mut self.context,
            self.caller,
            self.params,
            self.caller,
            sizes.len(),
            &sizes,
        )?;
        self.recorded(position, path, graded.matrix);
        Ok(())
    }

    /// Record an application a list operation makes of the parameter at `position`, its function operand, on each element of `list`: the element below `list` as `list` stands to the member's parameters, and the rest of its `arity` arguments, a fold's accumulator, claiming nothing.
    fn element_applied(
        &mut self,
        position: usize,
        list: &Term,
        arity: usize,
    ) -> Result<(), D::Error> {
        let list = self.graded(list);
        let graded = grade(
            self.driver,
            &mut self.context,
            self.caller,
            self.params,
            self.caller,
            1,
            slice::from_ref(&list),
        )?;
        let mut matrix = CallMatrix::unknown(self.params.len(), arity);
        for row in 0..self.params.len() {
            matrix.set(row, 0, Size::Less.compose(graded.matrix.entry(row, 0)));
        }
        self.recorded(position, None, matrix);
        Ok(())
    }

    /// Keep `matrix`, an application of the parameter at `position` or of its field at `path`, in the record a summarizing walk keeps, claiming only what stands against a datum: a proof has no size past the member that takes it apart ([`measure`]).
    fn recorded(&mut self, position: usize, path: Option<Vec<usize>>, matrix: CallMatrix) {
        let matrix = self.measures.against_data(self.caller, matrix);
        if let Some(tracked) = &mut self.tracked {
            match path {
                None => tracked.applied[position].push(matrix),
                Some(path) => tracked.fields[position].push((path, matrix)),
            }
        }
    }

    /// Record that each parameter `handed` lists is handed on at its own place, where a summarizing walk keeps a record of its parameters.
    fn record_handed_on(&mut self, handed: &[(usize, &Term)]) {
        if let Some(tracked) = &mut self.tracked {
            for (position, _) in handed {
                if let Some(slot) = tracked.handed.get_mut(*position) {
                    *slot = true;
                }
            }
        }
    }

    /// Whether the field at `path` of the parameter at `position`, read as a value, holds nothing that can be applied: its type, read off the parameter's declared type field by field, is a carrier that holds no other value. Any other type, or one the walk cannot read, may hold a function, and the read is a use.
    fn reads_no_function(&mut self, position: usize, path: &[usize]) -> Result<bool, D::Error> {
        let (Some(declared), Some(param)) = (self.types.get(position), self.params.get(position))
        else {
            return Ok(false);
        };
        let mut type_ = declared.clone();
        let mut value = Term::free_var(param);
        for &slot in path {
            let forced = self.driver.force(&type_)?;
            let Subterm::StructType(StructType {
                name,
                universes,
                params,
            }) = &*forced
            else {
                return Ok(false);
            };
            let field = Field::Struct(*name, slot);
            let Some(declaration) = self.driver.struct_decl(name) else {
                return Ok(false);
            };
            let Ok(Some(read)) = declaration.at(universes).field_type(params, &value, &field)
            else {
                return Ok(false);
            };
            type_ = read;
            value = Term::from(Subterm::Proj(Proj { head: value, field }));
        }
        let forced = self.driver.force(&type_)?;
        Ok(matches!(
            &*forced,
            Subterm::Intrinsic(
                Intrinsic::NatType
                    | Intrinsic::IntType
                    | Intrinsic::BoolType
                    | Intrinsic::ByteType
                    | Intrinsic::FltType
                    | Intrinsic::BytesType
            )
        ))
    }

    /// Record a use of `name` the walk does not follow, where it is a parameter a summarizing walk keeps a record of.
    fn escaped(&mut self, name: Option<&Free>) {
        if let Some(position) = self.tracked_position(name)
            && let Some(tracked) = &mut self.tracked
        {
            tracked.escaped[position] = true;
        }
    }

    /// Walk a lambda handed where its callee applies it as `handed` grades: each entry type, then the body with every binder standing to this member's parameters as [`binder_bounds`] reads them.
    fn walk_handed(
        &mut self,
        telescope: Telescope<Term>,
        handed: &[CallMatrix],
    ) -> Result<(), D::Error> {
        let mut cursor = telescope.cursor();
        let mut binders = Vec::new();
        while let Some(curios_core::Entry { domain: entry, .. }) = cursor.entry() {
            self.walk_term(&entry)?;
            binders.push(cursor.advance_fresh(|hint| self.driver.fresh(hint)));
        }
        let body = cursor.body().expect("a cursor past every entry");
        // A lambda its callee applies nowhere, every use of it seen, runs nowhere through the call, so its body makes no call there.
        if handed.is_empty() {
            return Ok(());
        }
        self.context
            .assume(binder_bounds(handed, self.params, &binders));
        let walked = self.walk_term(&body);
        self.context.exit();
        walked
    }

    /// Walk an argument a call hands where its callee applies it as `applied` grades, and as any term where nothing applies it: a lambda's binders stand as its applications establish ([`Walk::walk_handed`]), a record literal hands each field what its path is applied with, a member of this group, named bare or applied to its own arguments, makes the calls of its parts each application reaches ([`handed_member`]), and a definition applied to its leading lambdas' arguments hands them what its parts apply of them ([`Walk::walk_within`]).
    fn walk_argument(
        &mut self,
        argument: &Term,
        applied: Option<&Applied>,
    ) -> Result<(), D::Error> {
        let Some(applied) = applied else {
            return self.walk_term(argument);
        };
        // A parameter handed whole, or a field of one, is applied where the callee applies what it is handed, as its summary states, through this call: those applications are this member's own, already graded against its parameters ([`handed`]), of the parameter at the path the argument projects, and of its fields at that path continued.
        if let Some((position, projected)) = self.tracked_path(argument) {
            let at = |path: &[usize]| {
                let at = [projected.as_slice(), path].concat();
                (!at.is_empty()).then_some(at)
            };
            for matrix in &applied.itself {
                self.recorded(position, at(&[]), matrix.clone());
            }
            for (path, matrices) in &applied.fields {
                for matrix in matrices {
                    self.recorded(position, at(path), matrix.clone());
                }
            }
            return Ok(());
        }
        match &**argument {
            Subterm::Func(Func { telescope, .. }) => {
                return self.walk_handed(telescope.clone(), &applied.itself);
            }
            Subterm::Struct(Struct { params, fields, .. }) => {
                self.walks(params)?;
                return self.walk_fields(fields, applied);
            }
            Subterm::Tuple(Tuple { fields, .. }) => return self.walk_fields(fields, applied),
            _ => {}
        }
        let (root, steps) = call_path(argument);
        let member = self.member(&root);
        // The member's own arguments, then the fields projected after them: a member's field handed on is the member at the longer path, what the callee applies of it applied of that path.
        let called = steps
            .iter()
            .take_while(|step| matches!(step, Segment::Arguments(_)))
            .count();
        let path = steps[called..]
            .iter()
            .map(|step| match step {
                Segment::Field(slot) => Some(*slot),
                Segment::Arguments(_) => None,
            })
            .collect::<Option<Vec<_>>>();
        let given = steps[..called]
            .iter()
            .flat_map(|step| step.arguments().iter().cloned())
            .collect::<Vec<_>>();
        let (Some(path), Some(member)) = (path, member) else {
            return match called == steps.len() {
                true => self.walk_within(argument, &root, &steps, &given, applied),
                false => self.walk_term(argument),
            };
        };
        let applied = &applied.under(&path);
        let base = base_part(self.parts, member);
        let sizes = self.all_graded(&given);
        let graded = match given.len() {
            0 => None,
            count if count == self.arities[base] => Some(
                grade(
                    self.driver,
                    &mut self.context,
                    self.caller,
                    self.params,
                    base,
                    count,
                    &sizes,
                )?
                .matrix,
            ),
            _ => return self.walk_term(argument),
        };
        let rows = self.params.len();
        for (callee, matrix) in handed_member(self.parts, member, rows, graded.as_ref(), applied) {
            let call = Call {
                caller: self.caller,
                callee,
                matrix,
            };
            let call = self.measures.kept(call, &given);
            self.calls.push(call);
            self.places.push(argument.extent());
        }
        // A parameter the member is handed at its own place, where its arguments fill its leading lambdas, is the member's parameter there, whose applications the summary reaches through the calls above, as it reaches one a call hands on: a witness that hands itself, applied to its own parameters, to a container's publishes how it applies them.
        let (handed, rest): (Vec<_>, Vec<_>) =
            given.iter().enumerate().partition(|(position, argument)| {
                graded.is_some()
                    && self.tracked.is_some()
                    && matches!(&***argument, Subterm::Var(var) if var.as_free() == self.params.get(*position))
            });
        self.record_handed_on(&handed);
        let rest = rest
            .into_iter()
            .map(|(_, argument)| argument.clone())
            .collect::<Vec<_>>();
        self.walks(&rest)
    }

    /// Walk an application of a definition to every argument its leading lambdas take, `given`, where it is handed to a definition that applies it as `applied` grades: each argument is handed what the part each application reaches applies of it ([`handed_within`]), beside what the application's own call hands it, and is walked as any term is where either claims nothing ([`Applied::by_both`]). An argument any other way is walked as it stands.
    fn walk_within(
        &mut self,
        argument: &Term,
        root: &Term,
        steps: &[Segment],
        given: &[Term],
        applied: &Applied,
    ) -> Result<(), D::Error> {
        let (Subterm::Instance(instance), [Segment::Arguments(_)]) = (&**root, steps) else {
            return self.walk_term(argument);
        };
        let sizes = self.all_graded(given);
        let Some(within) = handed_within(
            self.driver,
            &mut self.context,
            self.params,
            &instance.name,
            &sizes,
            applied,
        )?
        else {
            return self.walk_term(argument);
        };
        let own = handed(
            self.driver,
            &mut self.context,
            self.params,
            &instance.name,
            &[Segment::Arguments(sizes)],
            Answer::Held,
        )?;
        for ((argument, own), within) in given.iter().zip(own).zip(within) {
            let handed = Applied::by_both(own, within);
            // An application nests as deep as the type it is the witness of is written.
            recurse(|| self.walk_argument(argument, handed.as_ref()))?;
        }
        Ok(())
    }

    /// Walk `callee` applied to `given`, held at a field of the record this part answers: the leading lambdas answer it held, and its parts are this member's ([`Held`]). A parameter, or a field of one, is handed what the leading lambdas apply of it, and what those parts apply of it is graded where they run ([`Walk::walk_held`]). Any other argument is walked as it stands, a member among them: those parts apply it where their field lambdas run, which no part of this member grades, so every call it can make is recorded here, where the record is answered, which every call reaching one of those parts reaches too.
    fn walk_answering(&mut self, callee: &Global, given: &[Term]) -> Result<(), D::Error> {
        let steps = [Segment::Arguments(given.to_vec())];
        let handed = handed(
            self.driver,
            &mut self.context,
            self.params,
            callee,
            &steps,
            Answer::Held,
        )?;
        for (argument, applied) in given.iter().zip(handed) {
            let applied = applied.filter(|_| self.tracked_path(argument).is_some());
            recurse(|| self.walk_argument(argument, applied.as_ref()))?;
        }
        Ok(())
    }

    /// Walk a part a field holds by reference, the call of its definition's part: each argument that is a parameter, a field of one or the part's own is handed what that part applies of it. Any other argument is walked where the record is answered ([`Walk::walk_answering`]), whose leading lambdas every call reaching this part reaches too, so this part makes no call of the group.
    fn walk_held(&mut self, held: &Held) -> Result<(), D::Error> {
        let own = self.params[self.params.len() - held.own..]
            .iter()
            .map(Term::free_var)
            .collect::<Vec<_>>();
        let mut steps = vec![Segment::Arguments(held.given.clone())];
        steps.extend(held.path.iter().map(|slot| Segment::Field(*slot)));
        if !own.is_empty() {
            steps.push(Segment::Arguments(own.clone()));
        }
        let handed = handed(
            self.driver,
            &mut self.context,
            self.params,
            &held.callee,
            &steps,
            Answer::Escapes,
        )?;
        for (argument, applied) in held.given.iter().chain(&own).zip(handed) {
            if self.tracked_path(argument).is_some() {
                recurse(|| self.walk_argument(argument, applied.as_ref()))?;
            }
        }
        Ok(())
    }

    /// Walk a field that stores a member where its record is answered: every call it makes, there and by the parts it makes ([`stored_calls`]), what it hands the member graded once. A parameter it hands the member at its own place is the member's parameter there, which those parts hand on ([`Walk::hand_stored`]). Any other argument is walked as it stands, as a held definition's is ([`Walk::walk_answering`]): the member's parts apply it where they run, which no part of the holder grades, so every call it can make is recorded here, which every call reaching one of those parts reaches too.
    fn walk_stored(&mut self, stored: &Stored) -> Result<(), D::Error> {
        let graded = grade(
            self.driver,
            &mut self.context,
            self.caller,
            self.params,
            stored.named,
            stored.given.len(),
            &stored.given,
        )?;
        for call in stored_calls(self.parts, stored, &graded.matrix) {
            let call = self.measures.kept(call, &stored.given);
            self.calls.push(call);
            self.places.push(stored.at);
        }
        let (handed, rest): (Vec<_>, Vec<_>) =
            stored.given.iter().enumerate().partition(|(position, argument)| {
                self.tracked.is_some()
                    && matches!(&***argument, Subterm::Var(var) if var.as_free() == self.params.get(*position))
            });
        self.record_handed_on(&handed);
        let rest = rest
            .into_iter()
            .map(|(_, argument)| argument.clone())
            .collect::<Vec<_>>();
        self.walks(&rest)
    }

    /// Where a summarizing walk keeps a record, what a part a field makes by storing a member hands on: each of the holder's parameters the field hands the member at its own place, and each of the part's own where it stands at one place in the part and in the member's, as it does where the holder takes as many parameters as the field hands the member. Any other parameter of its own is the member's part's at another place, where no summary looks, so it is used otherwise.
    fn hand_stored(&mut self, stored: &Stored) {
        let holder = self.arities[stored.holder];
        let aligned = holder == stored.given.len();
        for position in 0..self.params.len() {
            let param = self.params[position];
            let handed = match position < holder {
                true => matches!(
                    stored.given.get(position).map(|argument| &**argument),
                    Some(Subterm::Var(var)) if var.as_free() == Some(&param)
                ),
                false => aligned,
            };
            if handed {
                if let Some(tracked) = &mut self.tracked {
                    tracked.handed[position] = true;
                }
            } else if position >= holder {
                self.escaped(Some(&param));
            }
        }
    }

    /// Walk a record literal's fields where a callee applies the record as `applied` grades, each handed what its own path is applied with.
    fn walk_fields(&mut self, fields: &[Term], applied: &Applied) -> Result<(), D::Error> {
        for (slot, field) in fields.iter().enumerate() {
            self.walk_argument(field, Some(&applied.field(slot)))?;
        }
        Ok(())
    }

    /// The reader of terms as sizes, under the context this walk has built so far.
    fn grader(&mut self) -> Grader<'_, D> {
        Grader::new(self.driver, &mut self.context)
    }

    /// One fresh binder per position of a scope, carrying the written hints so a shape reads in the user's own names.
    fn binders<A: Arity>(&mut self, scope: &Scope<A>) -> Vec<Free> {
        (0..scope.arity())
            .map(|index| self.driver.fresh(scope.hint(index)))
            .collect()
    }

    /// Open a runtime-arity scope — an inductive arm, a `let` tail — against fresh binders.
    ///
    /// The three openers here stay separate on purpose. `Scope<A>::open` takes `A::Params`, a *fixed-size* type per arity, which is what stops a two-binder arm from being opened at three terms; collapsing them would mean a slice-taking opener in `curios-core` that re-admits exactly that mistake, to save three lines apiece.
    fn open_many(&mut self, scope: &Scope<Many>) -> (Vec<Free>, Term) {
        let binders = self.binders(scope);
        let terms = binders.iter().map(Term::free_var).collect::<Vec<_>>();
        let refs = terms.iter().collect::<Vec<_>>();
        let body = scope.open(&refs);
        (binders, body)
    }

    /// Open the predecessor arm of the `Nat` case split.
    fn open_one(&mut self, scope: &Scope<One>) -> (Vec<Free>, Term) {
        let binders = self.binders(scope);
        let terms = binders.iter().map(Term::free_var).collect::<Vec<_>>();
        let body = scope.open(&[&terms[0]]);
        (binders, body)
    }

    /// Open the `(head, tail)` arm of the `Bytes`/`List` case splits.
    fn open_two(&mut self, scope: &Scope<Two>) -> (Vec<Free>, Term) {
        let binders = self.binders(scope);
        let terms = binders.iter().map(Term::free_var).collect::<Vec<_>>();
        let body = scope.open(&[&terms[0], &terms[1]]);
        (binders, body)
    }

    /// Find the recursive calls in what `part`'s call runs, tracking the refinements that make their arguments comparable: its terms, each definition its record holds answered held ([`Walk::walk_answering`]), each field of it that stores a member ([`Walk::walk_stored`]), and, for a part a field holds or makes, its call of that definition's part ([`Walk::walk_held`]) or what it hands the member's ([`Walk::hand_stored`]).
    ///
    /// Scope discipline holds by construction: an arm's refinement is taken on by [`Walk::scoped`], which walks the body and puts it back, so no path can drop a refinement or carry one out.
    fn walk(&mut self, part: &Part) -> Result<(), D::Error> {
        self.walks(&part.runs)?;
        for (callee, given) in &part.answers {
            self.walk_answering(callee, given)?;
        }
        if let Some(held) = &part.held {
            self.walk_held(held)?;
        }
        let stored = self.stored;
        for place in &part.stores {
            self.walk_stored(&stored[*place])?;
        }
        if let Some(place) = part.stored {
            self.hand_stored(&stored[place]);
        }
        // The types a body writes on the part's own parameters hold calls the certifier's typing records, so the walk that decides descent counts them too, last, so a circuit through what runs is the one a report names. A walk for a summary leaves them: it states what a part applies where it runs, and a type runs nowhere.
        if self.tracked.is_none() {
            self.walks(&part.domains)?;
        }

        assert!(self.context.is_balanced(), "the walk left a scope open");
        Ok(())
    }

    /// Walk one term, scheduling its children by descending into them.
    ///
    /// Guarded by [`recurse`] because a member body nests as deep as the source that spelled it, and a generated term is bounded by nothing this analysis controls.
    ///
    /// **Arms are reached one at a time, and that is what makes this walk faithful.** Every arm's guard read, shape read, binder minting and body materialization happens in the arm's own call, never batched ahead of it — because those are effects on the checker driving the analysis: [`Driver::force`] spends a reduction budget and [`Driver::fresh`] mints an identity, so the order the arms are reached in *is* the order those effects land in. A differently-ordered spend against a nearly exhausted budget reads a different shape, which would be a verdict change with no cause in the term. The recursion gives that ordering.
    fn walk_term(&mut self, term: &Term) -> Result<(), D::Error> {
        recurse(|| self.step(term))
    }

    /// Take on what an arm establishes, walk its body under it, and put it back.
    fn scoped(
        &mut self,
        refines: impl IntoIterator<Item = (Free, Shape)>,
        nonzero: Option<Free>,
        payloads: Vec<Free>,
        body: &Term,
    ) -> Result<(), D::Error> {
        self.context.open(refines, nonzero, payloads);
        self.walk_term(body)?;
        self.context.exit();
        Ok(())
    }

    /// Walk `body`, an arm whose case opens `binders`, under what the case establishes: the binder its scrutinee is stands at the case's `shape`, and where the scrutinee `head` is an expression, each of `binders` stands below it ([`SizeContext::enter_below`]), read in the arm's own call. On a proposition `payloads` are the case's payloads too.
    fn walk_case(
        &mut self,
        head: &Term,
        scrutinee: Option<Free>,
        shape: Shape,
        binders: &[Free],
        payloads: Vec<Free>,
        body: &Term,
    ) -> Result<(), D::Error> {
        if scrutinee.is_some() {
            return self.scoped(refine(scrutinee, shape), None, payloads, body);
        }
        self.context
            .enter_below(self.driver, self.params, head, binders)?;
        self.scoped(None, None, payloads, body)?;
        self.context.exit();
        Ok(())
    }

    /// Walk each of `terms`, in order.
    fn walks<'t>(&mut self, terms: impl IntoIterator<Item = &'t Term>) -> Result<(), D::Error> {
        for term in terms {
            self.walk_term(term)?;
        }
        Ok(())
    }

    /// Remember `value` as walked, where it is worth remembering: one that names a member, or names a parameter a summarizing walk keeps a record of. A copy of it is passed over ([`step`](Self::step)) until it is forgotten; any other value is passed over as it stands.
    fn remember(&mut self, value: &Term) -> bool {
        let worth = value.mentions_any(self.named) || self.names_tracked(value);
        if worth {
            *self.walked.entry(value.clone()).or_default() += 1;
        }

        worth
    }

    /// Forget one remembering of each of `values`.
    fn forget(&mut self, values: &[Term]) {
        for value in values {
            if let hash_map::Entry::Occupied(mut standing) = self.walked.entry(value.clone()) {
                *standing.get_mut() -= 1;
                if *standing.get() == 0 {
                    standing.remove();
                }
            }
        }
    }

    /// Walk a lambda's telescope applied to `arguments`: each entry type, then the body, over a fresh name for each binder, which stands for its argument where a size is read ([`Walk::stand_for`]). A binder past the last argument stands for nothing, as `walk_terms` leaves one; an argument past the last binder stays applied to the body, which may be a lambda in its turn.
    fn walk_redex(
        &mut self,
        telescope: Telescope<Term>,
        arguments: &[Term],
    ) -> Result<(), D::Error> {
        let mut remaining = arguments.iter();
        let mut cursor = telescope.cursor();
        while let Some(curios_core::Entry { domain: entry, .. }) = cursor.entry() {
            self.walk_term(&entry)?;
            let binder = cursor.advance_fresh(|hint| self.driver.fresh(hint));
            if let Some(argument) = remaining.next() {
                self.stand_for(binder, &entry, argument)?;
            }
        }

        let body = cursor.body().expect("a cursor past every entry");
        let leftover = remaining.cloned().collect::<Vec<_>>();
        match leftover.is_empty() {
            true => self.walk_term(&body),
            false => self.walk_term(&Term::apply(body, leftover)),
        }
    }

    /// Walk a `Func`/`FuncType` telescope: each entry, then the terminal.
    ///
    /// A loop rather than a recursion, because a telescope is a list and this iterates it. Each binder is minted only after the entry before it has been walked.
    fn walk_terms(&mut self, telescope: Telescope<Term>) -> Result<(), D::Error> {
        let mut cursor = telescope.cursor();
        while let Some(curios_core::Entry { domain: entry, .. }) = cursor.entry() {
            self.walk_term(&entry)?;
            cursor.advance_fresh(|hint| self.driver.fresh(hint));
        }
        let terminal = cursor.body().expect("a cursor past every entry");
        self.walk_term(&terminal)
    }

    /// [`Walk::walk_terms`] for a `TupleType`, which has no terminal to walk — a tuple type's payload is its fields.
    fn walk_units(&mut self, telescope: Telescope<()>) -> Result<(), D::Error> {
        let mut cursor = telescope.cursor();
        while let Some(curios_core::Entry { domain: entry, .. }) = cursor.entry() {
            self.walk_term(&entry)?;
            cursor.advance_fresh(|hint| self.driver.fresh(hint));
        }
        Ok(())
    }

    /// Walk a match's arms, in order, each under what it establishes.
    ///
    /// Nothing is read ahead: an arm's guard, shape and binders are taken in the arm's own call, which is the ordering [`Walk::walk_term`] documents.
    ///
    /// **An arm of another case than the one the scrutinee already is holds no call.** No reduction takes it where it stands, so the term makes none of the calls it writes, and the arm is not walked, as the certifier types no such arm. The scrutinee is read as it stands ([`standing`]), so nothing is forced for it; a default arm states no case and is always walked.
    ///
    /// **What an arm establishes is established of the scrutinee as a size is read off it** ([`Walk::graded`]), and whether a proof has a size at all is asked of it as it is `written`.
    fn walk_arms(&mut self, written: &Term, cases: &Cases) -> Result<(), D::Error> {
        let head = &self.graded(written);
        let scrutinee = refined_by_arm(head);
        let nominal = matches!(cases, Cases::Induct { .. });
        let stands = standing(&*self.driver, &self.context, head, nominal);
        let reached = |case: Case| stands.as_ref().is_none_or(|stands| *stands == case);

        match cases {
            // A boolean arm carries no binder, but the case it took can still settle that a binder its scrutinee names is not zero — which is what an arithmetic decrease on it needs. The arm records its scrutinee with the case it took, and a decrease under it asks ([`Grader::nonzero`]), because what an arm establishes depends on which way it went.
            Cases::Bool {
                false_case,
                true_case,
            } => {
                for (taken, body) in [(false, false_case), (true, true_case)] {
                    if !reached(Case::Bool(taken)) {
                        continue;
                    }
                    let shape = Shape::node(Tag::Bool(taken), []);
                    self.context.guard(head, taken);
                    self.scoped(refine(scrutinee, shape), None, Vec::new(), body)?;
                    self.context.exit();
                }
            }

            Cases::Switch { keys, default } => {
                for (literal, body) in keys.literals() {
                    let shape = self.grader().shape_of(&literal)?;
                    if shape.case().is_some_and(|case| !reached(case)) {
                        continue;
                    }
                    self.scoped(refine(scrutinee, shape), None, Vec::new(), body)?;
                }
                // The default arm stands for every value *not* enumerated, so it refines the scrutinee to nothing — but enumerating zero is exactly what rules zero out everywhere else.
                let atom = scrutinee.filter(|_| keys.names_zero());
                self.scoped(None, atom, Vec::new(), default)?;
            }

            // A proposition's arm binds the constructor's payloads, whether or not the scrutinee is a binder the arm can refine: what an application of one reads as is a fact about the payload, not about what it was projected from. A datum's arm binds none, since general recursion may build its function-typed payload under a lambda, and an application of one is no smaller value; the binders still refine the scrutinee, so a payload itself stays below it. A proof no size is kept of is taken apart into parts that have none, so its arm is read as one that establishes nothing ([`measure`]).
            Cases::Induct {
                family,
                cases,
                default,
                stated,
            } => {
                let datum = relevance(&*self.driver, family) == Some(true);
                for (tag, case) in cases {
                    if !reached(Case::Constructor(*family, tag.clone())) {
                        continue;
                    }
                    let (binders, body) = self.open_many(case.body());
                    let sized =
                        self.measures
                            .takes_apart(self.driver, family, tag, written, &binders)?;
                    if !sized {
                        self.walk_term(&body)?;
                        continue;
                    }
                    let shape = Shape::node(
                        tag_of(&*self.driver, family, tag),
                        binders.iter().map(|b| Shape::Atom(*b)),
                    );
                    let payloads = match datum {
                        true => Vec::new(),
                        false => binders.clone(),
                    };
                    self.walk_case(head, scrutinee, shape, &binders, payloads, &body)?;
                }
                if let Some(default) = default {
                    self.walk_term(default)?;
                }
                // The instance a match states is no type position to pass over: where the match fires, its arm is opened at the payload this instance's indices state, so a call in one is a call the reduct holds.
                if let Some(stated) = stated {
                    self.walk_term(stated)?;
                }
            }

            // The cons arm binds the generator and the tail; the scrutinee is the generator consed onto the tail.
            Cases::FreeMonoid { carrier } => match carrier {
                Carrier::Nat {
                    empty_case,
                    cons_case,
                } => {
                    if reached(Case::Empty(Carriers::Unary)) {
                        self.empty_arm(&scrutinee, Carriers::Unary, empty_case)?;
                    }
                    if reached(Case::Run(Carriers::Unary)) {
                        let (binders, body) = self.open_one(cons_case);
                        let shape =
                            Shape::unary_run(Natural::from(1usize), Shape::Atom(binders[0]));
                        self.walk_case(head, scrutinee, shape, &binders, Vec::new(), &body)?;
                    }
                }
                Carrier::Bytes {
                    empty_case,
                    cons_case,
                    ..
                } => {
                    if reached(Case::Empty(Carriers::Bytes)) {
                        self.empty_arm(&scrutinee, Carriers::Bytes, empty_case)?;
                    }
                    if reached(Case::Run(Carriers::Bytes)) {
                        self.elem_cons(head, scrutinee, Carriers::Bytes, cons_case)?;
                    }
                }
                Carrier::List {
                    elem,
                    empty_case,
                    cons_case,
                } => {
                    self.walk_term(elem)?;
                    if reached(Case::Empty(Carriers::List)) {
                        self.empty_arm(&scrutinee, Carriers::List, empty_case)?;
                    }
                    if reached(Case::Run(Carriers::List)) {
                        self.elem_cons(head, scrutinee, Carriers::List, cons_case)?;
                    }
                }
            },
        }
        Ok(())
    }

    /// The identity arm of a free-monoid eliminator, refining the scrutinee to that carrier's empty value — a shape stated without opening anything.
    fn empty_arm(
        &mut self,
        scrutinee: &Option<Free>,
        carriers: Carriers,
        empty_case: &Term,
    ) -> Result<(), D::Error> {
        let shape = Shape::node(Tag::Empty(carriers), []);
        self.scoped(refine(*scrutinee, shape), None, Vec::new(), empty_case)
    }

    /// The cons arm of a `Bytes`/`List` case split of `head`, binding the generator and the tail.
    fn elem_cons(
        &mut self,
        head: &Term,
        scrutinee: Option<Free>,
        carriers: Carriers,
        cons_case: &Scope<Two>,
    ) -> Result<(), D::Error> {
        let (binders, body) = self.open_two(cons_case);
        let shape = Shape::elem_run(
            carriers,
            vec![Shape::Atom(binders[0])],
            Shape::Atom(binders[1]),
        );
        self.walk_case(head, scrutinee, shape, &binders, Vec::new(), &body)
    }

    fn step(&mut self, term: &Term) -> Result<(), D::Error> {
        // A call is a member reference, a member's name ([`open_parts`]), so a term that names no member holds no call, and what an arm inside it establishes is scoped to that arm: there is nothing in it for the walk to find or to carry out. Asked of the node's own caches, so a value a `let` puts at every use costs one question each. And a `let`'s value walked where it is bound is passed over in the tail — see `walked`.
        if (!term.mentions_any(self.named) && !self.names_tracked(term))
            || self.walked.contains_key(term)
        {
            return Ok(());
        }

        match &**term {
            // A member reference at the head of a spine is a call with those arguments; anywhere else it is a call of each of its parts the analysis cannot grade, which an all-unknown matrix records faithfully ([`part_calls`]) — save where it is handed to a definition that applies it as its summary states, which the application arm below grades through each application.
            Subterm::Var(_) if self.member(term).is_some() => {
                let index = self.member(term).expect("a member");
                for (part, given) in part_calls(self.parts, index, &[]) {
                    self.call(part, &given, term.extent())?;
                }
                Ok(())
            }

            // A parameter named where nothing above took it as an application's head or handed it on is a use the walk does not follow.
            Subterm::Var(var) => {
                self.escaped(var.as_free());
                Ok(())
            }

            // Nothing here can contain a call.
            Subterm::Sort(_) | Subterm::Instance(_) | Subterm::Metavar(_) => Ok(()),

            // A call is read off its path: a member of this group, its own arguments, a field of the record its leading lambdas answer, the field's arguments — the parts it reaches ([`part_calls`]) are the callees.
            Subterm::Apply(apply) => {
                let (spine_head, steps) = call_path(term);
                let projected = steps.iter().any(|step| matches!(step, Segment::Field(_)));
                let arguments = steps
                    .iter()
                    .flat_map(Segment::arguments)
                    .cloned()
                    .collect::<Vec<_>>();
                if let Some(member) = self.member(&spine_head) {
                    for (part, given) in part_calls(self.parts, member, &steps) {
                        self.call(part, &given, term.extent())?;
                    }
                    // A parameter handed on at its own position, where the callee takes one, is the callee's parameter there, whose applications the summary reaches through this call, whatever the path projects after the callee's own arguments: a field part's parameters open with its member's, so the parameter stands at its own place in the part the path reaches too. One handed past the callee's parameters goes to what the callee answers, or is a field lambda's own argument, which applies it where no summary looks, so it is walked as any other use.
                    let arity = self.arities[base_part(self.parts, member)];
                    let handed_on = |(position, argument): &(usize, &Term)| {
                        self.tracked.is_some()
                            && *position < arity
                            && matches!(&***argument, Subterm::Var(var) if var.as_free() == self.params.get(*position))
                    };
                    let (handed, rest): (Vec<_>, Vec<_>) =
                        arguments.iter().enumerate().partition(handed_on);
                    self.record_handed_on(&handed);
                    let rest = rest
                        .into_iter()
                        .map(|(_, argument)| argument.clone())
                        .collect::<Vec<_>>();
                    return self.walks(&rest);
                }
                // A call of a definition, or of a field lambda of the record its leading lambdas answer, that applies a parameter, or a field of one, as its summary states hands each argument there what each application of it establishes ([`Walk::walk_argument`]).
                if let Subterm::Instance(instance) = &*spine_head {
                    let sizes = self.steps_graded(&steps);
                    let handed = handed(
                        self.driver,
                        &mut self.context,
                        self.params,
                        &instance.name,
                        &sizes,
                        Answer::Escapes,
                    )?;
                    if handed.iter().any(Option::is_some) {
                        for (argument, applied) in arguments.iter().zip(handed) {
                            self.walk_argument(argument, applied.as_ref())?;
                        }
                        return Ok(());
                    }
                }
                if projected {
                    // A parameter's field applied, `e.0(x, y)`, is an application the summary states of that field.
                    if let Subterm::Var(var) = &*spine_head
                        && let Some(position) = self.tracked_position(var.as_free())
                        && let Some((path, applied)) = field_application(&steps)
                    {
                        self.applied(position, Some(path), &applied)?;
                        return self.walks(&applied);
                    }
                    self.walk_term(&apply.head)?;
                    return self.walks(apply.params());
                }
                if let Subterm::Var(var) = &*spine_head
                    && let Some(position) = self.tracked_position(var.as_free())
                {
                    self.applied(position, None, &arguments)?;
                    return self.walks(&arguments);
                }
                // A lambda at the head of a spine is graded at what it is applied to: a call in its body reads the size of each binder as its argument's, rather than as a fresh binder's nothing is below ([`Walk::stand_for`]). This is what keeps a convoy — an arm generalized over a hypothesis and applied back to it — from hiding the descent it carries. The arguments are walked on their own first, because a binder the body never uses would otherwise drop a call from the walk.
                if let Subterm::Func(Func { telescope, .. }) = &*spine_head {
                    self.walks(&arguments)?;
                    // Each argument is walked here, once, and passed over where it is met again, applied past the lambda's own binders: walked at each, a curried spine is read in the power of its length. A binder stands for its argument in no term walked, so whatever a member or a parameter among them is applied to in the body is a use the walk made of it here, claiming nothing.
                    let mut remembered = Vec::new();
                    for argument in arguments.iter() {
                        if self.remember(argument) {
                            remembered.push(argument.clone());
                        }
                    }
                    let walked = self.walk_redex(telescope.clone(), &arguments);
                    self.forget(&remembered);

                    return walked;
                }
                self.walk_term(&apply.head)?;
                self.walks(apply.params())
            }

            Subterm::Match(Match { head, goal, cases }) => {
                self.walk_term(head)?;
                self.walk_term(goal)?;
                self.walk_arms(head, cases)
            }

            Subterm::Func(Func { telescope, .. })
            | Subterm::FuncType(FuncType { telescope, .. }) => self.walk_terms(telescope.clone()),

            Subterm::TupleType(TupleType { telescope }) => self.walk_units(telescope.clone()),

            Subterm::Tuple(Tuple { fields, .. }) => self.walks(fields),

            // A path of this group's member that ends in a projection names the parts it reaches without calling them, which are calls the analysis cannot grade past the arguments it was handed.
            Subterm::Proj(Proj { head, .. }) => {
                let (root, steps) = call_path(term);
                if let Some(member) = self.member(&root) {
                    for (part, given) in part_calls(self.parts, member, &steps) {
                        self.call(part, &given, term.extent())?;
                    }
                    let arguments = steps
                        .iter()
                        .flat_map(Segment::arguments)
                        .cloned()
                        .collect::<Vec<_>>();
                    return self.walks(&arguments);
                }
                // A field of a parameter read as a value is no use where nothing read there can be applied.
                if let Some((position, path)) = self.tracked_path(term)
                    && self.reads_no_function(position, &path)?
                {
                    return Ok(());
                }
                self.walk_term(head)
            }

            Subterm::InductType(InductType {
                params, indices, ..
            }) => self.walks(params.iter().chain(indices)),

            Subterm::Variant(Variant {
                params, payload, ..
            }) => self.walks(params.iter().chain(payload)),

            Subterm::StructType(StructType { params, .. }) => self.walks(params),

            Subterm::Struct(Struct { params, fields, .. }) => {
                self.walks(params.iter().chain(fields))
            }

            Subterm::Intrinsic(intrinsic) => {
                // A list operation applies its function operand to each element of its list, so a parameter standing there is applied, as a summary states it, to something below the list.
                let elementwise = match intrinsic {
                    Intrinsic::ListMap {
                        from,
                        to,
                        list,
                        function,
                    } => Some((list, function, 1, vec![from, to, list])),
                    Intrinsic::ListFold {
                        element,
                        result,
                        list,
                        init,
                        function,
                    } => Some((list, function, 2, vec![element, result, list, init])),
                    _ => None,
                };
                if let Some((list, function, arity, rest)) = elementwise
                    && let Subterm::Var(var) = &**function
                    && let Some(position) = self.tracked_position(var.as_free())
                {
                    self.element_applied(position, list, arity)?;
                    return self.walks(&rest.into_iter().cloned().collect::<Vec<_>>());
                }
                let mut terms = Vec::new();
                intrinsic.any_term(&mut |child| {
                    terms.push(child.clone());
                    false
                });
                self.walks(&terms)
            }

            // A binding's type and value, and then the tail, are each walked with its value put for every binder before them: typing reads a `let`'s binder as its value, where it reads a lambda's as nothing it is applied to ([`Walk::stand_for`]), so a binder aliasing an arm's payload is below the scrutinee exactly as the payload is. Binding `i` is stored under the `i` binders before it, so it is instantiated at the values already in hand before it is walked, as the certifier checks it against the binders before it: a call in a binding's value reads what an earlier binding stands for as a call in the tail does.
            Subterm::Let(block) => {
                let (bindings, tail) = (block.bindings(), block.tail());
                let mut values: Vec<Term> = Vec::with_capacity(bindings.len());
                // Only a value that names a member, or a parameter a summarizing walk keeps a record of, is worth remembering: the rest are passed over as they stand. A copy of one names the parameter again with the same arguments, applied or used otherwise where the `let` binds it. Counted, since two `let`s may bind one term and the inner one leaves first.
                let mut remembered: Vec<Term> = Vec::new();
                let mut walked = Ok(());
                for binding in bindings {
                    let refs = values.iter().collect::<Vec<_>>();
                    let type_ = binding.type_().instantiate(&refs);
                    let value = binding.value().instantiate(&refs);
                    walked = self.walks([&type_, &value]);
                    if walked.is_err() {
                        break;
                    }
                    if self.remember(&value) {
                        remembered.push(value.clone());
                    }
                    values.push(value);
                }
                if walked.is_ok() {
                    let refs = values.iter().collect::<Vec<_>>();
                    walked = self.walk_term(&tail.open(&refs));
                }
                self.forget(&remembered);

                walked
            }
        }
    }
}

/// What an arm refines, for a scrutinee that may not be a binder at all — a match on anything else establishes nothing to remember.
fn refine(scrutinee: Option<Free>, shape: Shape) -> Option<(Free, Shape)> {
    scrutinee.map(|scrutinee| (scrutinee, shape))
}

/// What a value of `type_` answers once applied to everything it takes: `type_` reduced, and past every function type it reduces to, each binder opened over a fresh identity, the codomain reduced again. `None` where a reduction has no value.
///
/// **Reduced at every step rather than read.** A declared type is a term like any other, so `U` — a definition whose value is `Type` — answers a sort only once forced, and so does `(n : Nat) -> U`: an alias is not a different claim.
///
/// Each binder is opened over a fresh identity before the walk descends past it, because a scope's body carries loose indices and reducing one would be reducing a term that is not there. Nothing is assumed at those binders: reduction meets an unknown name as a stuck neutral, which is all this needs. The reduction is a [`Probe`], so the budget's refusal is no answer at all and propagates.
pub fn codomain<D: Driver>(driver: &mut D, type_: &Term) -> Result<Option<Term>, D::Error> {
    // Peeling to a codomain answers the same question about a smaller type, so it iterates rather than re-entering: an arrow's spine is as long as its type is written.
    let mut type_ = type_.clone();

    loop {
        let Some(reduced) = driver.force(&type_).probed()? else {
            return Ok(None);
        };
        let Subterm::FuncType(FuncType { telescope, .. }) = &*reduced else {
            return Ok(Some(reduced));
        };
        let mut cursor = telescope.cursor();
        while !cursor.is_done() {
            cursor.advance_fresh(|hint| driver.fresh(hint));
        }
        type_ = cursor.body().expect("a cursor past every entry");
    }
}

/// What a weak-head normal form waits on: what it applies, eliminates or projects, followed down to a variable, a metavariable or an intrinsic operation, or nothing where it reaches a former, a value or anything else no solution or definition could move. A type stuck on a member not shown to end waits on that member, which only the head and the scrutinee say: a name an argument, a spine or an arm holds is no reason it is stuck.
pub fn blocker(reduced: &Term) -> Option<&Term> {
    let stopped = stopped_at(reduced);

    matches!(
        &**stopped,
        Subterm::Var(_) | Subterm::Metavar(_) | Subterm::Intrinsic(_)
    )
    .then_some(stopped)
}

/// Where what `term` applies, eliminates or projects ends, followed down as [`blocker`] follows it: the name, the operation, the former or the value nothing further is read of.
pub fn stopped_at(term: &Term) -> &Term {
    let mut term = term;
    loop {
        term = match &**term {
            Subterm::Apply(apply) => &apply.head,
            Subterm::Match(matched) => &matched.head,
            Subterm::Proj(proj) => &proj.head,
            _ => return term,
        };
    }
}
