//! What both checkers share about an arm's case equation and the scrutinee it is recorded under: which spellings of a scrutinee carry one, which term one is recorded under, which value of a scrutinee is another case than an arm's, how far a dispatch is opened to resolve its spelling, which recorded equation a probe could reach, and which terms an equation answers.

#[cfg(test)]
mod tests;

use {
    crate::{Driver, Invert, Judge, WeakHeadHost, invert_indices, may_be_one},
    curios_common::recurse,
    curios_core::{
        Apply, Atom, Bound, Build, Cases, Free, Func, Global, Instance, Intrinsic, Keys, Match,
        Mention, Nat, ReduceError, Reducer, Subterm, Telescope, Term, Variant, value_former,
    },
    std::{
        collections::{HashMap, HashSet},
        mem, slice,
    },
};

/// How many application layers a dispatched scrutinee is opened through to reach the spelling it resolves to: each step consumes one layer of an elaborated dispatch, and a spine that has not settled in this many is not a dispatch.
///
/// One number because the checkers answer the same occurrences at the same point only while they resolve the same spellings: the certifier's `resolved_spelling`, the elaborator's `spine_whnf` and its `open_until` all stop here.
pub const RESOLVED_SPELLING_LAYERS: usize = 16;

/// Whether an arm's case equation may be recorded under `spelling` — the scrutinee as the certifier is handed it, local definitions substituted, or a spelling a dispatch resolves it to: only where it mentions a local or a loop, a definition not shown to end, which `names_a_loop` tells of it, and is no value former ([`value_former`]).
///
/// **An equation states what a stuck scrutinee is.** A value former, a constructor's node, a structure, a tuple or a type, is its own case, which reduction reads off it, so an equation under one teaches nothing, and one whose value is its key would answer that key with itself for as long as the budget lasts: an inner match over a scrutinee an outer arm solved to a constructor with no fields, `T/a(A)` of a family with a parameter, is one. A constructor written as a call of its definition, `Option/some(n)`, is an application and no value former here, so an equation is recorded under it.
///
/// **What a checker remembers for the whole declaration is why.** A term that names neither reduces to its case rather than sticking, so an arm under one is either the arm reduction takes or dead, and an equation about one would leave its reduct, which the declaration keeps, resting on what the arm's exit retracts. A term that names a loop sticks as one that names a local does, since no checker unfolds the loop, and what is read of it while an equation about one is in view is cleared with the equations in force ([`WeakHeadHost::of_the_scope`]).
///
/// **Both checkers call it, and the elaborator on the certifier's spelling.** An equation one checker records and the other does not reads one arm two ways, and the arm is always a dead one: a proof the elaborator accepted there, under a guard over a top-level name, a global's projection, a local definition of a closed term or a dispatch whose method ignores its locals, is one the certifier refuses.
pub fn records_case_equation(spelling: &Term, names_a_loop: impl Fn(&Term) -> bool) -> bool {
    !value_former(spelling) && (spelling.has_local_free() || names_a_loop(spelling))
}

/// The equation recorded where an arm assumes `scrutinee` is `case`: a key and what it stands for, `stands` answering what an equation in force gives a term as written and `same` the caller's identity of two spellings. `None` where nothing is recorded: the two sides come to one term already, no spelling met can be a key, or the scrutinee would stand for a value always read through it.
///
/// **It is recorded between the ends of its two sides.** Each side is followed through the equations in force to the last term it stands for. The scrutinee's end is made to stand for the case where it can be a key (`can_be_a_key`), so a case found for one of two equal terms reaches both; else the case's end is made to stand for the scrutinee's, so a case already found for the scrutinee is kept; else the scrutinee as written takes the case's end, and answers before what it stood for.
///
/// **Where the key is another term, each checker records the equation under the scrutinee too**, where it may be ([`recorded_as_written`]): a case an arm learned of it then answers for it after a later equation hides the one at the key.
///
/// **No recorded equation is keyed at a term its value stands for as written.** What a key is made to stand for is a term no equation in force is keyed at, so withholding one brings back none that leads round; where the two ends are one term, nothing is; and an end is turned to no value that holds it. The scrutinee as written may take a case that holds it, where reduction may answer without reading it there: `q.0` as a match on `k` with `q.0` in an arm. It takes none `always_read` finds it always read in, as `q.0 + k` is where a solution makes two records one: `q.0` would be read inside its own value for as long as the budget lasts, so an equation recorded there could answer no one.
///
/// **Two ways round are left to the budget.** One is a value read through its key by way of another equation, `q.0` as `p.0 + j` beside `p.0` as `q.0 + k`, or by way of a part that comes to the key once reduced: refused, `q.0` would no longer be `j` in an arm that takes `p.0` for `0`. The other is a value read through its key by way of a form an arm may answer, `q.0` as a match on `q.0 == b`: an arm that takes `q.0 == b` for `true` ends the round for its readers, and not while its own equation is settled, which withholds it. Two sides that are one term only once reduced are recorded, and the run that reads one stops where it comes back (`weak_head`).
///
/// **What is recorded holds wherever the equations it was read through do.** Those are recorded outside it, so they retract no earlier than it does.
pub fn recorded_equation(
    scrutinee: &Term,
    case: &Term,
    stands: impl Fn(&Term) -> Option<Term>,
    same: impl Fn(&Term, &Term) -> bool,
    names_a_loop: impl Fn(&Term) -> bool,
) -> Option<(Term, Term)> {
    let end = |term: &Term| {
        let mut met = vec![term.clone()];
        while let Some(next) = stands(&met[met.len() - 1])
            && !met.iter().any(|before| same(before, &next))
        {
            met.push(next);
        }
        met.pop().expect("a walk holds the term it began at")
    };
    let (last, standing) = (end(scrutinee), end(case));
    if same(&last, &standing) {
        return None;
    }

    let turns =
        |key: &Term, value: &Term| can_be_a_key(key, &names_a_loop) && !value.mentions_term(key);
    if turns(&last, &standing) {
        Some((last, standing))
    } else if turns(&standing, &last) {
        Some((standing, last))
    } else {
        recorded_as_written(scrutinee, &standing, same, names_a_loop)
            .then(|| (scrutinee.clone(), standing))
    }
}

/// Whether `scrutinee`, as it is written, may stand for `value`, `same` being the caller's identity of two spellings: where an equation may be recorded under it at all ([`records_case_equation`]), and `value` is neither it nor a value always read through it.
///
/// **Asked wherever an equation is recorded under a scrutinee**: where nothing else can be its key ([`recorded_equation`]), and by each checker beside another key.
pub fn recorded_as_written(
    scrutinee: &Term,
    value: &Term,
    same: impl Fn(&Term, &Term) -> bool,
    names_a_loop: impl Fn(&Term) -> bool,
) -> bool {
    records_case_equation(scrutinee, &names_a_loop)
        && !always_reads(value, |part| same(part, scrutinee), &names_a_loop)
}

/// Whether reduction of `value` always reads a part that `sought` says is the one: `value` itself, a part it always reads ([`always_read`]), or one of theirs. A part that names neither a local nor a loop holds no scrutinee an equation is recorded under.
fn always_reads(
    value: &Term,
    sought: impl Fn(&Term) -> bool,
    names_a_loop: impl Fn(&Term) -> bool,
) -> bool {
    let mut met = HashSet::new();
    let mut pending = vec![value];
    while let Some(part) = pending.pop() {
        if !(part.has_local_free() || names_a_loop(part)) || !met.insert(part) {
            continue;
        }
        if sought(part) {
            return true;
        }
        pending.extend(always_read(part));
    }

    false
}

/// The parts of `term` its reduction reduces whatever they are and whatever arm the reader stands in: what it matches on, what a successor stands on, both sides of a sum, a difference, a product, a quotient or a remainder, and each operand of a concatenation. Each fold reduces them before it looks at any.
///
/// **A part put here wrongly loses a fact, and one left out leaves a circle to the budget.** So nothing is read beneath a form an equation may answer as written, a projection, a call or a comparison ([`Term::head_key`]): an arm around the reader may answer it, and its parts are then read by nobody. Nor is an arm here, a payload or a list's element, nor what a match that states the proposition it eliminates is on, which that may decide alone. The operations not named read their operands too, and wait for a program that needs them.
fn always_read(term: &Term) -> Vec<&Term> {
    match &**term {
        Subterm::Match(Match { head, cases, .. }) if cases.stated().is_none() => vec![head],
        Subterm::Intrinsic(intrinsic) => match intrinsic {
            Intrinsic::Nat(Nat::Succ(_, inner)) => vec![inner],
            Intrinsic::NatAdd(left, right)
            | Intrinsic::NatSub(left, right)
            | Intrinsic::NatMul(left, right)
            | Intrinsic::IntAdd(left, right)
            | Intrinsic::IntSub(left, right)
            | Intrinsic::IntMul(left, right) => vec![left, right],
            Intrinsic::NatDiv {
                dividend, divisor, ..
            }
            | Intrinsic::NatRem {
                dividend, divisor, ..
            }
            | Intrinsic::IntDiv {
                dividend, divisor, ..
            }
            | Intrinsic::IntRem {
                dividend, divisor, ..
            } => vec![dividend, divisor],
            Intrinsic::BytesConcat { operands } | Intrinsic::ListConcat { operands, .. } => {
                operands.iter().collect()
            }
            _ => Vec::new(),
        },
        _ => Vec::new(),
    }
}

/// Whether an equation may be recorded under `term` where no arm wrote it: a spelling an equation is recorded under at all, and a form both checkers look up, a projection or one with a head key. A variable is none, being bound to its solution.
///
/// **It asks [`records_case_equation`], and a reduct that outlives the arm rests on that**: a term naming neither a local nor a loop is answered by no equation, so what each checker remembers of one for the whole declaration, the certifier's evaluation memos and the elaborator's `lasting` and `held` reducts, reads none.
fn can_be_a_key(term: &Term, names_a_loop: impl Fn(&Term) -> bool) -> bool {
    records_case_equation(term, names_a_loop)
        && !matches!(&**term, Subterm::Var(_))
        && (term.head_key().is_some() || matches!(&**term, Subterm::Proj(_)))
}

/// The tests a dispatch on `head` over `keys` is reached past at its catch-all, one a key: `head == key`, by its carrier's equality. Each is false wherever the catch-all is taken, at a literal no key names or, for a natural, at a successor floor past every key, so the catch-all is typed under each at `false`, as a lone guard's `false` arm is typed under its test.
///
/// **Both checkers read it.** A test one checker assumed and the other did not would read the catch-all two ways; each is recorded by [`records_case_equation`], as every equation is.
pub fn catch_all_tests<'c>(head: &'c Term, keys: &'c Keys) -> impl Iterator<Item = Term> + 'c {
    keys.literals().map(|(literal, _)| match keys {
        Keys::Nat(_) => Term::intrinsic(Intrinsic::NatEql(head.clone(), literal)),
        Keys::Int(_) => Term::intrinsic(Intrinsic::IntEql(head.clone(), literal)),
        // A byte's equality is its code's, as `/std/Byte`'s `==` reduces, the key's code the natural its literal folds to.
        Keys::Byte(_) => {
            let Subterm::Intrinsic(Intrinsic::Byte(key)) = &*literal else {
                unreachable!("a byte's key is a byte literal");
            };
            Term::intrinsic(Intrinsic::NatEql(
                Term::intrinsic(Intrinsic::ByteToNat(head.clone())),
                Term::intrinsic(Intrinsic::Nat(Nat::new(u32::from(*key)))),
            ))
        }
    })
}

/// The arm a dispatch over `keys` stuck at `head` takes by its keys' tests ([`catch_all_tests`]), each decided by `decide` as a literal or not at all: a key's arm where its test is `true`, the catch-all `default` where every test is `false`, and `None` where neither, so the dispatch stays stuck.
///
/// **It reads what a catch-all assumes.** A catch-all is typed under each key's test at `false`, and a value reaches it exactly where each test is false, so a dispatch on the same scrutinee inside it takes its own catch-all wherever the arm is taken; a test at `true`, a guard's, is a value that is that key. Without it, a function written over a byte's keys has no proof of what it answers past them short of an arm for each of the 256 bytes.
///
/// **Both checkers read it, each deciding a test by its own reduction**, which consults the equations in force under every spelling it meets an equation's key by, so a test is answered by both or by neither. Each asks it only where an equation is in force and `head` names a local: nothing else decides a test of a value that is no literal and no floor past every key, which a dispatch takes by its keys alone.
fn tested_arm<E>(
    keys: &Keys,
    default: &Term,
    head: &Term,
    mut decide: impl FnMut(Term) -> Result<Option<bool>, E>,
) -> Result<Option<Term>, E> {
    let mut decided = true;
    for (test, (_, arm)) in catch_all_tests(head, keys).zip(keys.literals()) {
        match decide(test)? {
            Some(true) => return Ok(Some(arm.clone())),
            Some(false) => {}
            None => decided = false,
        }
    }

    Ok(decided.then(|| default.clone()))
}

/// Whether `scrutinee`, read as reduction leaves it, is a value of another case than `case`: a literal or a constructed value that the unifier excusing an absent arm ([`invert_indices`]) finds in a definite clash with `case`. An arm at `case` under such a scrutinee is one no reduction takes. `binders` are the case's own, which the unifier may solve; a case's value names each of them once, so the answer is the same where none is named.
///
/// **Both checkers read it, each over what its own reduction answers.** The certifier types no such arm. The elaborator types every arm a reader wrote, and words its refusal of one by this; a refused arm of a match it built itself it leaves as it stands.
pub fn another_case<J: Judge>(
    judge: &mut J,
    scrutinee: &Term,
    case: &Term,
    binders: &[Free],
) -> Result<bool, J::Error> {
    if !stands_as_a_case(scrutinee) {
        return Ok(false);
    }

    Ok(matches!(
        invert_indices(
            judge,
            None,
            slice::from_ref(scrutinee),
            slice::from_ref(case),
            binders
        )?,
        Invert::Impossible
    ))
}

/// Whether `term` already is a value that names its case: a constructed value, or a literal of a carrier an elimination reads.
fn stands_as_a_case(term: &Term) -> bool {
    match &**term {
        Subterm::Variant(_) => true,
        Subterm::Intrinsic(
            Intrinsic::Bool(_)
            | Intrinsic::Int(_)
            | Intrinsic::Byte(_)
            | Intrinsic::Bytes(..)
            | Intrinsic::List { .. },
        ) => true,
        Subterm::Intrinsic(Intrinsic::Nat(_)) => Nat::is_zero(&Nat::decompose(term).1),
        _ => false,
    }
}

/// Whether a question that asks if a stuck form is one with `spelling`, what the scrutinee of an equation reduces to, may read the spelling as it was settled: where it is no case, and every one of `values`, what the equations in force stand for, is one.
///
/// **The spelling was settled in the question's view, so no equation there answers it**, and reduced again it is put to every one of them once more, at every question about it. A stuck term is its own reduct wherever it stands, so nothing is assumed of it. What the condition leaves out is a spelling reached through an answer, which is final for a run: an equation that stands for a term stuck in turn may have led to it, and a question that reduces it takes the next. The form asked about is reduced as any term is, since the question's view may hold the equation that form is the spelling of, as where that one is being settled.
pub fn reads_as_settled<'v>(spelling: &Term, values: impl IntoIterator<Item = &'v Term>) -> bool {
    !opens_as_a_case(spelling) && values.into_iter().all(opens_as_a_case)
}

/// Whether `term` is a value an elimination reads its case off as it stands: one that names its case ([`stands_as_a_case`]), a successor, or a list or bytes that open with a literal.
fn opens_as_a_case(term: &Term) -> bool {
    match &**term {
        Subterm::Intrinsic(Intrinsic::Nat(_)) if !Nat::decompose(term).0.is_zero() => true,
        Subterm::Intrinsic(
            Intrinsic::ListConcat { operands, .. } | Intrinsic::BytesConcat { operands },
        ) => operands.first().is_some_and(stands_as_a_case),
        _ => stands_as_a_case(term),
    }
}

/// The family and the constructor of the value `term` is as it is written: a constructed value's, or that of a call of a constructor's definition (`called_constructor`).
pub fn constructed<D: Driver>(driver: &D, term: &Term) -> Option<(Global, Atom)> {
    match &**term {
        Subterm::Variant(Variant { name, tag, .. }) => Some((*name, tag.clone())),
        _ => called_constructor(driver, term),
    }
}

/// A call that hands every argument to a definition whose body is a lambda answering a constructed value, as a constructor's definition is ([`Made::constructors`](curios_core::Made::constructors)), which the call is by one substitution. The body is read where the call names it and not reduced, and the name is asked of nothing else: a name beside it, its family's among them, may be one whose declaration waits on the term being read.
struct ConstructorCall<'t> {
    /// The lambda's binders, over the constructed value it answers.
    lambda: &'t Telescope<Term>,
    answer: &'t Variant,
    call: &'t Apply,
}

/// `term` as the call of a constructor's definition it is, where it is one.
fn constructor_call<'t, D: Driver>(driver: &'t D, term: &'t Term) -> Option<ConstructorCall<'t>> {
    let Subterm::Apply(call) = &**term else {
        return None;
    };
    let Subterm::Instance(Instance { name, .. }) = &*call.head else {
        return None;
    };
    let Subterm::Func(Func { telescope }) = &**driver.body(name)? else {
        return None;
    };
    let Subterm::Variant(answer) = &**telescope.terminal() else {
        return None;
    };

    (telescope.len() == call.arguments.len()).then_some(ConstructorCall {
        lambda: telescope,
        answer,
        call,
    })
}

/// The family and the constructor of the value a call of a constructor's definition builds ([`ConstructorCall`]).
fn called_constructor<D: Driver>(driver: &D, term: &Term) -> Option<(Global, Atom)> {
    constructor_call(driver, term)
        .map(|ConstructorCall { answer, .. }| (answer.name, answer.tag.clone()))
}

/// The constructed value a call of a constructor's definition builds (`ConstructorCall`): the lambda's answer with the call's arguments put for its binders, the one substitution the call is that value by.
pub fn built_by_a_call<D: Driver>(driver: &D, term: &Term) -> Option<Term> {
    constructor_call(driver, term)
        .map(|ConstructorCall { lambda, call, .. }| lambda.open(&call.params().collect::<Vec<_>>()))
}

/// Whether `term` is written as the value it is, so an elimination of it reads its case off it: a constructed value, a call of a constructor's definition ([`constructed`]), a literal, a successor, or a list or bytes whose front is written.
pub fn written_as_a_case<D: Driver>(driver: &D, term: &Term) -> bool {
    opens_as_a_case(term) || constructed(driver, term).is_some()
}

/// Whether `term` is a value, which every reader takes for what it is: a form reduction leaves as it is ([`value_former`]), a tuple and a structure among them, or one that opens as a case, a number past a floor and a list with an element ahead among them.
fn is_a_value(term: &Term) -> bool {
    value_former(term) || opens_as_a_case(term)
}

/// Whether the value `term` could be the value `case` is, by the two forms alone, with nothing reduced: one constructor built both, or both are of one carrier, a list or bytes with an element ahead of the same as a literal. Of a `case` that is no value, a call or a field read, it could be.
///
/// **A number could be any number**, `k + 1` the `0` it is past: an arm at a literal is typed at that literal, and stands under an arm that read a successor as it stands alone.
fn could_be(term: &Term, case: &Term) -> bool {
    match (&**term, &**case) {
        _ if !is_a_value(case) => true,
        (Subterm::Variant(this), Subterm::Variant(that)) => this.tag == that.tag,
        (
            Subterm::Intrinsic(Intrinsic::List { .. } | Intrinsic::ListConcat { .. }),
            Subterm::Intrinsic(Intrinsic::List { .. } | Intrinsic::ListConcat { .. }),
        )
        | (
            Subterm::Intrinsic(Intrinsic::Bytes(_) | Intrinsic::BytesConcat { .. }),
            Subterm::Intrinsic(Intrinsic::Bytes(_) | Intrinsic::BytesConcat { .. }),
        ) => true,
        (Subterm::Intrinsic(this), Subterm::Intrinsic(that)) => {
            mem::discriminant(this) == mem::discriminant(that)
        }
        (this, that) => mem::discriminant(this) == mem::discriminant(that),
    }
}

/// An equation in view as the filter in front of it reads it ([`could_answer`]).
#[derive(Clone, Copy)]
pub struct EquationInView<'e> {
    /// Which equation it is, as its checker counts them: two spellings of one are one equation.
    pub equation: [usize; 2],
    /// The spelling it is keyed on.
    pub key: &'e Term,
    /// The value it stands for.
    pub value: &'e Term,
}

/// Whether an equation standing for `value`, brought into view, leaves what the filter admits as it was, whatever else is in view ([`could_answer`]): where `value` names no binder and is written out, as a guard's `true` is. It brings none in, so it widens nothing ([`widens_the_filter`]), and it could be an arm's own whatever was recorded before it ([`first_not_an_arms_own`]).
pub fn leaves_the_filter(reducer: &impl ReadsProofs, value: &Term) -> bool {
    !value.has_local_free()
        && written_as_a_pattern(reducer, value, &|_: &Free| false, &mut HashMap::new())
}

/// What [`could_answer`] says of `asked` where each is told by its own key and value, and `None` where what the equations in view bring in decides one of them.
pub fn told_by_their_keys(
    reducer: &impl ReadsProofs,
    asked: &[EquationInView<'_>],
    candidate: &Term,
    proofs: &[Free],
) -> Option<Vec<usize>> {
    let mut admitted = Vec::new();
    for (at, equation) in asked.iter().enumerate() {
        if told_by_its_key(reducer, equation, candidate, proofs)? {
            admitted.push(at);
        }
    }

    Some(admitted)
}

/// Whether `equation` could answer `candidate`, told by its key and its value: not where `candidate` is a value it does not say which of, and where its key names every local `candidate` does but its proofs. `None` where neither tells.
fn told_by_its_key(
    reducer: &impl ReadsProofs,
    equation: &EquationInView<'_>,
    candidate: &Term,
    proofs: &[Free],
) -> Option<bool> {
    let says_which = || {
        !equation.value.has_local_free()
            && !ReadsProofs::names_a_loop(reducer, equation.value)
            && could_be(candidate, equation.value)
    };
    if is_a_value(candidate) && !says_which() {
        return Some(false);
    }
    let named = equation.key.mentions();

    candidate
        .mentions()
        .locals()
        .all(|name| named.contains(name) || proofs.contains(name))
        .then_some(true)
}

/// The places, among `asked`, of the equations that could answer `candidate`: those a reduct of whose key `candidate` could be a term conversion holds equal to, read as conversion reads it and reducing only what conversion would reduce to compare it. `in_view` is every equation such a reduct may be taken under, and `proofs` the binders `candidate` names that are themselves proofs. The reduction is the caller's, and plain.
///
/// Reduction substitutes only closed definition bodies and subterms of the term it is reducing, so it can introduce a *global* name and can drop a local, but of itself introduces no local the term did not already mention. An equation in view does, through the value it stands for: under `g(y)` assumed `some(x)`, a guard `pick(g(y), k)` is spelled `k(x)`. So a form is held to the binders the key names and those the equations in view bring in among them (`reaches`), where every equation in view or withheld could be an arm's own ([`first_not_an_arms_own`]). Beside one that could not, equations can say a term of itself, and a guard answered through a binder brought in hands them a term its asker never read, which is then reduced for as long as the budget lasts: there a form is held to the binders the key names alone.
///
/// **A binder counts where conversion reads it.** Conversion compares two stuck forms part by part, reducing each part before it compares it, so a binder one names that its reduction erases is one it never reads — `f(b + 0 * c)` is `f(b)` to it, and so are `f(Pair { left = b, right = c }.left)` and `ft(Box(b + 0 * c))` — and it reads no proof: `w(a, p2) < 5` is the scrutinee `w(a, p1) < 5` under another proof of one bound. So a binder the key does not name ends the test where it stands as a variable in a part reduction has left — the candidate as reduction leaves a stuck form, and its head, a fold's operands, a projection's head and a match's scrutinee, each as reduction left it — and every other part that names one, an argument, a field, a type former's parameters and indices, a telescope's entries outside its binders, a match's goal, is reduced ([`Reducer::reduce_forced`]) and read in turn. A binder that is a proof is passed over, and so is an application of one, which is a proof too; and so is any part the checker's conversion compares at a proposition ([`ReadsProofs::proof_parts`]), asked only of a part that would otherwise end the test. Each checker says which are proofs.
///
/// **Read once for each set of locals the keys name.** A key is read for the locals it names and for nothing else, so two that name the same ones are answered alike. What reads the candidate may reduce its parts, so it is done once for each such set among `keys`, however many share it, as a chain of guards over one variable does; a key that names every local the candidate does but its proofs is admitted with nothing read.
///
/// **What conversion compares only in step passes.** A part conversion meets only by opening a binder or entering an arm — a lambda's body, a stuck match's arms, a telescope's entries beneath its binders — it compares with the other side's, both reduced in step, and stops at the first difference. Reduced one side alone it has nothing to stop it: a stuck match's arm unfolds a recursive call into a match stuck again, as `/std/Nat/log2`'s does, without end. So the walk passes it, and the comparison an admitted form is put to reads it. So does a part eta never reads: a lambda's annotations, and a struct literal's parameters, each compared with a neutral through its type.
///
/// **Elaboration's own form ends the test.** An unsolved metavariable is no Core term the certifier compares, and the elaborator's conversion holds a metavariable equal to nothing but itself inside a question, so one naming a binder the key does not is no reduct of the key. Its spine read reduced would unfold a local whose definition holds the metavariable again while a recursive definition is elaborated, which the walk, filing what it read of a part only once that part is read, would not meet again.
///
/// **A value is put to no equation but one whose case names neither a local nor a loop** (`is_a_value`), which is a rule and no filter. A value is what it is to every reader, and an equation about what comes to one says that two values are one: read as the other, it is another value in the arm than outside it, a claim that computing alone settles is refused there, and two checkers that meet the equations in another order part on it. A case that names nothing says which value a number or a list is: `5` of a `k + 1`, and a type that reads a number reads it in an arm at a literal. `none()` names the type it is of, so in a function over that type it names a local.
///
/// **Nor to one whose case it could not be** (`could_be`): `some(w)` is no `true`, no `5` and no `none()`. Such an equation says something of it only in an arm no value reaches, and asking whether its scrutinee comes to `some(w)` would work out every guard around the arm, however long it takes, for an answer that is never wanted.
///
/// The rest is a filter and not a rule: every candidate an eager key would match still passes it, because such a candidate *is* a reduct of the key. What it excludes is the traffic — every stuck form produced under a binder some other judgment opened, which is most of what a probe at a stuck reduct sees — most of it at the first such binder, standing as an operand reduction has already left, before anything is reduced.
///
/// Globals are deliberately not tested, and the asymmetry is the point: a reduct's globals are not bounded by the key's, so testing them would exclude exactly the unfoldings a settlement exists to perform.
///
/// Admitting every form proves nothing false, and costs what it puts to the equations: each stuck form of an arm settles every guard around it, at every height, so a lookup under twenty guards over other variables takes many times as long to check, and one under a guard that is dear to compute pays for computing it. Tightening it does change verdicts, silently, by dropping refinements; `curios-cert`'s `whnf::equation_scope_tests::a_reduct_that_drops_a_local_is_still_reached` is the guard on that direction.
pub fn could_answer(
    reducer: &mut impl ReadsProofs,
    asked: &[EquationInView<'_>],
    in_view: &[EquationInView<'_>],
    withheld: &[EquationInView<'_>],
    candidate: &Term,
    proofs: &[Free],
) -> Result<Vec<usize>, ReduceError> {
    if let Some(admitted) = told_by_their_keys(&*reducer, asked, candidate, proofs) {
        return Ok(admitted);
    }
    // A form no binder of which an equation brings in is held to the binders each key names: most are, their binders opened by another judgment. So is every form beside an equation that could not be an arm's own.
    let brought = candidate
        .mentions()
        .locals()
        .filter(|name| !proofs.contains(name))
        .any(|name| {
            in_view
                .iter()
                .any(|equation| equation.value.mentions().contains(name))
        })
        && first_not_an_arms_own(reducer, in_view.iter().chain(withheld)).is_none();
    let mut read = HashMap::<Vec<Free>, bool>::new();
    let mut admitted = Vec::new();
    for (at, equation) in asked.iter().enumerate() {
        if let Some(could) = told_by_its_key(&*reducer, equation, candidate, proofs) {
            if could {
                admitted.push(at);
            }
            continue;
        }
        let locals = match brought {
            true => reaches(equation, in_view),
            false => equation.key.mentions().locals().copied().collect(),
        };
        let foreign = |name: &Free| !locals.contains(name) && !proofs.contains(name);
        if !candidate.mentions().locals().any(foreign) {
            admitted.push(at);
            continue;
        }
        let could = match read.get(&locals) {
            Some(could) => *could,
            None => {
                let mut walk = Walk {
                    foreign: &foreign,
                    proofs,
                    read: HashMap::new(),
                };
                let could = walk.reads(reducer, candidate, Stands::Left)?;
                read.insert(locals, could);
                could
            }
        };
        if could {
            admitted.push(at);
        }
    }

    Ok(admitted)
}

/// The first of `recorded`, in the order they were recorded, that could not be an arm's own equation, and `None` where each could: its value written as a pattern (`written_as_a_pattern`) whose binders no spelling of its own key names and no equation recorded before it does. Two entries of one equation are two spellings of it.
///
/// **An equation whose value is a case written out over binders it alone opens is a step of evaluation**, as an arm records of its own scrutinee where the family's index pins no field of the case: a form rewritten by it is the form one step on at every value that reaches the arm, and a reduction that takes such steps alone ends where the term's own does. An equation that stands for a term read on is none: its value is a stuck form another equation answers, and round a circle of them a reduction never ends though no value reaches the arm. Nor is one whose value names a binder already named: a cycle of constructors over a recursive type, `p.0` for `link(q)` and `q.0` for `link(p)`, is written out all the way down, and a function that walks it unfolds without end.
pub fn first_not_an_arms_own<'e>(
    reducer: &impl ReadsProofs,
    recorded: impl IntoIterator<Item = &'e EquationInView<'e>>,
) -> Option<[usize; 2]> {
    let mut recorded = recorded.into_iter().collect::<Vec<_>>();
    recorded.sort_by_key(|entry| entry.equation);
    let mut named = HashSet::<Free>::new();
    for spellings in recorded.chunk_by(|one, other| one.equation == other.equation) {
        let taken = |name: &Free| {
            named.contains(name)
                || spellings
                    .iter()
                    .any(|spelling| spelling.key.mentions().contains(name))
        };
        let mut read = HashMap::new();
        let own = spellings
            .iter()
            .all(|entry| written_as_a_pattern(reducer, entry.value, &taken, &mut read));
        if !own {
            return Some(spellings[0].equation);
        }
        for entry in spellings {
            named.extend(entry.key.mentions().locals().copied());
            named.extend(entry.value.mentions().locals().copied());
        }
    }

    None
}

/// Whether `term` is written as a pattern over binders none of which is `taken`: such a binder, or a value written out over such parts all the way down — a constructed value, a tuple, a structure, a call of a constructor's definition handed every argument, a literal, a successor, a list or bytes with at most one part whose length is not written. Read as it is recorded, nothing of it reduced, and a part two values share once.
///
/// **A sum of two binders, or two lists joined, is no pattern**: it is stuck on its operands, and an equation may be recorded under it.
///
/// **The type a value carries is no part of its pattern.** A constructed value's parameters, a structure's and a list's element type are its family's as the scrutinee's type states them, whichever arm records the value, so the equation says nothing of them and no binder is read there: in a function over a type `A`, every case of an `Option(A)` names `A`. A call of a constructor's definition is read as the constructed value it builds ([`ReadsProofs::built_by_a_call`]), so the same holds of it.
fn written_as_a_pattern(
    reducer: &impl ReadsProofs,
    term: &Term,
    taken: &impl Fn(&Free) -> bool,
    read: &mut HashMap<usize, (Term, bool)>,
) -> bool {
    if let Some((_, written)) = read.get(&term.identity()) {
        return *written;
    }
    let written = recurse(|| {
        let mut all = |parts: &mut dyn Iterator<Item = &Term>| {
            let mut written = true;
            for part in parts {
                written = written && written_as_a_pattern(reducer, part, taken, read);
            }

            written
        };

        match &**term {
            Subterm::Var(var) => var.as_free().is_some_and(|name| !taken(name)),
            Subterm::Variant(variant) => all(&mut variant.payload.iter()),
            Subterm::Tuple(tuple) => all(&mut tuple.fields.iter()),
            Subterm::Struct(structure) => all(&mut structure.fields.iter()),
            Subterm::Apply(_) => reducer
                .built_by_a_call(term)
                .is_some_and(|value| all(&mut slice::from_ref(&value).iter())),
            Subterm::Intrinsic(intrinsic) => match intrinsic {
                Intrinsic::Bool(_)
                | Intrinsic::Int(_)
                | Intrinsic::Byte(_)
                | Intrinsic::Bytes(..) => true,
                Intrinsic::Nat(_) => {
                    let (_, rest) = Nat::decompose(term);
                    Nat::is_zero(&rest) || (rest != *term && all(&mut [&rest].into_iter()))
                }
                Intrinsic::NatAdd(left, right) => {
                    (!left.has_local_free() || !right.has_local_free())
                        && all(&mut [left, right].into_iter())
                }
                Intrinsic::List { items, .. } => all(&mut items.as_slice().iter()),
                Intrinsic::ListConcat { operands, .. } | Intrinsic::BytesConcat { operands } => {
                    operands
                        .iter()
                        .filter(|part| !of_written_length(part))
                        .count()
                        <= 1
                        && all(&mut operands.iter())
                }
                Intrinsic::BytesAppend { bytes, element } => all(&mut [bytes, element].into_iter()),
                Intrinsic::ListAppend { list, item, .. } => all(&mut [list, item].into_iter()),
                _ => false,
            },
            _ => false,
        }
    });
    read.insert(term.identity(), (term.clone(), written));

    written
}

/// Whether the list or bytes `term` has its length written: a literal, one an item is appended to, or a join of such.
fn of_written_length(term: &Term) -> bool {
    recurse(|| match &**term {
        Subterm::Intrinsic(Intrinsic::List { .. } | Intrinsic::Bytes(..)) => true,
        Subterm::Intrinsic(
            Intrinsic::BytesAppend { bytes: front, .. } | Intrinsic::ListAppend { list: front, .. },
        ) => of_written_length(front),
        Subterm::Intrinsic(
            Intrinsic::ListConcat { operands, .. } | Intrinsic::BytesConcat { operands },
        ) => operands.iter().all(of_written_length),
        _ => false,
    })
}

/// The binders a reduct of `equation`'s key may name: the key's own, and those the value of another equation in view names once its key names one already among them, until none brings more.
///
/// Its own equation is withheld while its spelling is settled, and brings in nothing.
///
/// **It may miss one.** An equation whose key names none of these can be spelled over one of them, by what a third brings in: under `g(y)` assumed `some(x)`, a match on `pick(g(y))` is one on `x / 2`, and answers a part of a guard over `x / 2`. What it brings in there is not followed, so a form that names it is put to no guard over `x`, whatever was asked before: a claim that rests on it by computing is refused, and a bound is proved from the two facts as hypotheses.
///
/// **An equation whose key names no local is met by every key.** It is on a loop ([`records_case_equation`]), and what tells that a guard's reduct may hold a loop is no name of the guard's: `found < 9` holds one by the name of the definition that comes to it. Left out, `k` of `found = k + 1` would never reach the guard `found < 9`, and `k + 1 < 9` be put to no equation.
///
/// **In the order they were recorded**, which `in_view` holds innermost first: a key names what an equation before it brought in, so one pass follows a chain however long.
fn reaches(equation: &EquationInView<'_>, in_view: &[EquationInView<'_>]) -> Vec<Free> {
    let mut names = equation
        .key
        .mentions()
        .locals()
        .copied()
        .collect::<Vec<_>>();
    let mut rest = in_view
        .iter()
        .rev()
        .filter(|other| other.equation != equation.equation && other.value.has_local_free())
        .collect::<Vec<_>>();
    loop {
        let unmet = rest.len();
        rest.retain(|other| {
            let met = !other.key.has_local_free()
                || other
                    .key
                    .mentions()
                    .locals()
                    .any(|name| names.contains(name));
            if met {
                for name in other.value.mentions().locals() {
                    if !names.contains(name) {
                        names.push(*name);
                    }
                }
            }

            !met
        });
        if rest.len() == unmet {
            return names;
        }
    }
}

/// Whether an equation standing for `value`, brought into view, may admit a form to an equation the filter kept it from ([`could_answer`]): where `value` names a binder one of `named_by` names, the forms asked before and the keys of the other equations in view. An arm's case names binders the arm opens, which nothing before it does.
pub fn widens_the_filter<'t>(value: &Term, named_by: impl IntoIterator<Item = &'t Term>) -> bool {
    let brought = value.mentions();

    value.has_local_free()
        && named_by
            .into_iter()
            .any(|term| term.mentions().locals().any(|name| brought.contains(name)))
}

/// What [`could_answer`] asks its checker beyond reduction: which parts of a stuck form its conversion compares at a proposition, and so reads nowhere.
pub trait ReadsProofs: Reducer {
    /// The parts of `term` this checker's conversion compares at a proposition, by their identities, typed as it types each: an application's arguments by its head's telescope, a type former's parameters and indices and a constructor's parameters by its arity, a constructor's payload and a struct literal's fields by the declaration's, each opened at the parts before it, and an operation's operands by its signature. Empty where no lookup types them, which reads every part.
    fn proof_parts(&mut self, term: &Term) -> Result<Vec<usize>, ReduceError>;

    /// The constructed value `term` builds where it is a call of a constructor's definition handed every argument ([`built_by_a_call`]), by the declarations this checker reads.
    fn built_by_a_call(&self, term: &Term) -> Option<Term>;

    /// Whether `term` names a loop, a definition not shown to end, by the verdicts this checker reads.
    fn names_a_loop(&self, term: &Term) -> bool;
}

/// How a part of a stuck form stands to reduction, which is how [`could_answer`] reads it.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Stands {
    /// As reduction left it: read as it stands, its other parts reduced.
    Left,
    /// Where conversion reduces it before comparing it: reduced and read, or passed where a binder of the form's is in reach, which conversion compares only in step.
    Unreduced,
}

/// One [`could_answer`] walk: the binders it counts, the proofs it passes over, and what it has read of each part.
///
/// **A part is read once, however many paths reach it.** A stuck form is a graph, a part shared by many of its parts, and read once per path it would be read as many times as the graph has paths, which grows with the product of its sharing. Keyed by the part's identity and how it stands, each answer is kept with the part itself, so no identity is reused while the walk holds it.
struct Walk<'w, F> {
    foreign: &'w F,
    proofs: &'w [Free],
    read: HashMap<(usize, Stands), (Term, bool)>,
}

impl<F: Fn(&Free) -> bool> Walk<'_, F> {
    /// Whether `term` reads no binder the walk counts, as [`could_answer`] reads it where it `stands`.
    fn reads(
        &mut self,
        reducer: &mut impl ReadsProofs,
        term: &Term,
        stands: Stands,
    ) -> Result<bool, ReduceError> {
        if !term.mentions().locals().any(self.foreign) {
            return Ok(true);
        }
        let at = (term.identity(), stands);
        if let Some((_, read)) = self.read.get(&at) {
            return Ok(*read);
        }
        let read = recurse(|| self.reads_part(reducer, term, stands))?;
        self.read.insert(at, (term.clone(), read));

        Ok(read)
    }

    fn reads_part(
        &mut self,
        reducer: &mut impl ReadsProofs,
        term: &Term,
        stands: Stands,
    ) -> Result<bool, ReduceError> {
        if stands == Stands::Unreduced {
            if term.reach() > 0 {
                return Ok(true);
            }
            let forced = reducer.reduce_forced(term.clone())?;
            return self.reads(reducer, &forced, Stands::Left);
        }
        match &**term {
            Subterm::Var(_) | Subterm::Metavar(_) => return Ok(false),
            _ if matches!(term.head_name(), Some(Mention::Local(head)) if self.proofs.contains(&head)) =>
            {
                return Ok(true);
            }
            _ => {}
        }
        // The parts one reduction left as they are: its head, a fold's operands, a projection's head and a match's scrutinee.
        let left = match &**term {
            Subterm::Apply(apply) => vec![apply.head.identity()],
            Subterm::Intrinsic(_) => children(term),
            Subterm::Proj(proj) => vec![proj.head.identity()],
            Subterm::Match(matched) => vec![matched.head.identity()],
            _ => Vec::new(),
        };
        // The parts conversion meets only in step, entering an arm, and the ones eta never reads: a lambda whole, its annotations and its body, a stuck match's arms, and a struct literal's parameters.
        let unread = match &**term {
            Subterm::Func(_) => children(term),
            Subterm::Match(matched) => {
                let mut read = vec![matched.head.identity(), matched.goal.identity()];
                if let Cases::Induct {
                    stated: Some(stated),
                    ..
                } = &matched.cases
                {
                    read.push(stated.identity());
                }
                children(term)
                    .into_iter()
                    .filter(|child| !read.contains(child))
                    .collect()
            }
            Subterm::Struct(record) => record.params.iter().map(Term::identity).collect(),
            _ => Vec::new(),
        };
        let mut parts = Vec::new();
        term.any_child_term(&mut |child| {
            let identity = child.identity();
            if !unread.contains(&identity) {
                let stands = match left.contains(&identity) {
                    true => Stands::Left,
                    false => Stands::Unreduced,
                };
                parts.push((child.clone(), stands));
            }
            false
        });
        // A part the checker's conversion compares at a proposition is one it reads nowhere, asked only of a part that would otherwise end the test.
        let mut proofs = None;
        for (part, stands) in parts {
            if self.reads(reducer, &part, stands)? {
                continue;
            }
            let proofs = match &mut proofs {
                Some(proofs) => proofs,
                None => proofs.insert(reducer.proof_parts(term)?),
            };
            if !proofs.contains(&part.identity()) {
                return Ok(false);
            }
        }

        Ok(true)
    }
}

/// The identities of `term`'s parts, in the order a walk of them meets them.
fn children(term: &Term) -> Vec<usize> {
    let mut children = Vec::new();
    term.any_child_term(&mut |child| {
        children.push(child.identity());
        false
    });
    children
}

/// What an arm's equation says of a term, before conversion is asked.
#[derive(Debug, PartialEq, Eq)]
pub enum Answered {
    /// The term is the equation's scrutinee, as reduction spells the two.
    Key,
    /// It is another term, and conversion would say so.
    Silent,
    /// The two may be one: the checker asks its own conversion whether they are, with the equation and every equation inside it withheld, as the key's reduced spelling was settled — under its own equation the key is its case value, and nothing would be the key.
    Asked,
}

/// What an arm's equation says of `term`, where `key` is the reduct of the scrutinee it is about. Both are as reduction leaves a stuck form, weak-head with their operands reduced.
///
/// **One rule, for both reducers.** An equation is a claim about one term, and which terms are that term is conversion's to say: the term is the key, or conversion holds the two one. **What follows from an equation and is not its key is no part of this**: that `b + a < c` is what a guard on `a + b < c` states, and that a failed `a <= b` is `b < a`, are theorems a proof cites, and reduction takes no step by either.
///
/// **Nobody has said that the two are of one type**, and conversion is asked of two terms of one: a function over the smaller types is one with the function it was cut from by eta at the larger type, and a recursion at one level with itself at another by its spine. So where a checker's conversion says yes, the checker holds the types of the two to be one as well, and a form whose type no lookup reads, a function or a tuple, is one with itself alone.
///
/// **It calls no judgment**, since it runs inside reduction, and it reads each term's form alone (`may_be_one`): what it answers `Silent` of is what conversion would refuse, so a chain of guards over one variable costs a probe a comparison of literals each.
pub fn answers(term: &Term, key: &Term) -> Answered {
    match term == key {
        true => Answered::Key,
        false => match may_be_one(term, key) {
            true => Answered::Asked,
            false => Answered::Silent,
        },
    }
}

/// Whether `term`, a stuck form an equation of reduced spelling `key` may be about ([`Answered::Asked`]), is asked about where it is stuck and not here: where it is a recursion's folded call and `key` is none.
///
/// **A call and the form its unfolding is stuck at are one term to conversion**, and whoever demands the call's value reduces to that form, which is put to the same equations by the run that reaches it, its type held to the key's there. Asked of the call as well, conversion would unfold it to find that form, and a run goes past every call on its way: of `all_below(1000, p)` under a guard on a `match`, each of a thousand calls would be run to its end.
///
/// **Beside a spelling that is a recursion's call the question is put here.** The spelling stays folded, and a form it comes to is refused beside it by the two forms alone where it is an operation or a path over a local ([`Pairing`](crate::Pairing)), so asked only further on a guard on `ev(3, n)` would not answer `od(2, n)`, the call it steps to.
pub fn sticks_further_on(reducer: &impl Reducer, term: &Term, key: &Term) -> bool {
    reducer.called_member(term).is_some() && reducer.called_member(key).is_none()
}

/// The arm a dispatch its checker's reduction left stuck takes by the equations in force about its keys' tests (`tested_arm`), each test decided by reducing it to a literal: asked only where an equation is in force and the scrutinee is the scope's ([`WeakHeadHost::of_the_scope`]), the one place a test of a value that is no literal can be decided.
pub fn tested_dispatch(
    host: &mut impl WeakHeadHost,
    stuck: &Term,
) -> Result<Option<Term>, ReduceError> {
    let Subterm::Match(Match {
        head,
        cases: Cases::Switch { keys, default },
        ..
    }) = &**stuck
    else {
        return Ok(None);
    };
    if !host.equations_in_force() || !host.of_the_scope(head) {
        return Ok(None);
    }

    tested_arm(keys, default, head, |test| Ok(host.whnf(test)?.as_bool()))
}
