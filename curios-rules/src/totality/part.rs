//! A recursive group's callable parts, and the path a call reaches one by.
//!
//! A member is called where its leading lambdas are applied, and where the body under them is a record literal — a structure's or a tuple's — each field that is a lambda is called where the member's value is projected to it and applied: `(W.0)(l)` runs the field's lambda, and nothing of the member's but its own parameters. So a group's call graph has a node for each such part, its parameters the member's followed by the field lambda's, and for each part of a definition a field holds applied to every argument its leading lambdas take, its parameters the member's followed by the part's own ([`Held`]), and for each part of a member a field stores, its parameters the holder's followed by the part's own, whose call is the member's part ([`Stored`], [`stored_calls`]); and a call is read off a path — the member, its own arguments, a field, the field's arguments — rather than off a bare variable. A part is read off a member's body as it stands: whether the record came from a `satisfy` is never asked, so a structure of handlers is graded as a witness is.

#[cfg(test)]
mod tests;

use {
    super::{Applied, Call, Measures, stopped_at},
    crate::{Driver, Reducts, arm_heads, forceable},
    curios_common::{Plicity, recurse},
    curios_core::{
        Advance, Applications, Build, CallMatrix, Entry, Extent, Free, Func, Global, Inward,
        RecGroup, Size, Struct, Subterm, Term, Tuple,
    },
    curios_tracing::sample,
    std::{collections::VecDeque, mem},
};

/// The sample of how many callable parts a group or a definition opens to, while a recorder listens.
pub const TOTALITY_PARTS: &str = "totality::parts";

/// One callable part of a recursive group: member `member`'s leading lambdas where `path` is empty, and otherwise the field of the record literal under them that `path` projects to, nested literals followed; `arity` counts the member's parameters and the field lambda's after them.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PartShape {
    pub member: usize,
    pub path: Vec<usize>,
    pub arity: usize,
}

/// Where a field lies: the member whose record holds it, and its path in the record the member's leading lambdas answer.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FieldPlace {
    pub member: usize,
    pub path: Vec<usize>,
}

/// A group's parts as both checkers read them ([`group_parts`]): each part's shape, in the order both number them, each field that holds a definition applied to every argument its leading lambdas take, whose parts are its own, each that stores a member of the group, whose parts are the member's, and what a call of a part keeps a size of.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GroupParts {
    pub shapes: Vec<PartShape>,
    pub held: Vec<FieldPlace>,
    pub stored: Vec<Stored>,
    pub measures: Measures,
}

/// A field that names a member of its group, applied to every argument its leading lambdas take, with fields projected after them or none, or to fewer lists of arguments than they take: what the field stores, read as the parts it would be written out as by eta ([`stored_calls`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Stored {
    pub place: FieldPlace,
    /// The leading lambdas of the member whose record holds the field, by their place among the parts.
    pub holder: usize,
    /// The leading lambdas of the member the field names.
    pub named: usize,
    /// What the field applies that member to, over the holder's parameters.
    pub given: Vec<Term>,
    /// Whether those fill the member's leading lambdas, by the lists of arguments they take, which a function of none takes one of. Where they do not, the field stores a function, the member applied to the rest, whose one part is the member's leading lambdas.
    pub filled: bool,
    /// Each part the field makes, beside the part of the member it is.
    pub parts: Vec<(usize, usize)>,
    /// Where the field is written, where its term kept a place: the place of every call it makes.
    pub at: Option<Extent>,
}

/// One step of a call's path past its root.
#[derive(Debug, Clone)]
pub enum Segment {
    /// Arguments applied to what the path has reached.
    Arguments(Vec<Term>),
    /// A slot projected out of it.
    Field(usize),
}

impl Segment {
    /// The arguments this step applies, none for a projection.
    pub fn arguments(&self) -> &[Term] {
        match self {
            Segment::Arguments(arguments) => arguments,
            Segment::Field(_) => &[],
        }
    }
}

/// `term` as a path: its root under every application and every elaborated projection, and the steps from the root in order, as [`Subterm::inward`] states a step.
pub fn call_path(term: &Term) -> (Term, Vec<Segment>) {
    let mut steps = Vec::new();
    let mut head = term;
    while let Some((step, inner)) = head.inward() {
        steps.push(match step {
            Inward::Applied(apply) => Segment::Arguments(apply.params().cloned().collect()),
            Inward::Field(slot) => Segment::Field(slot),
        });
        head = inner;
    }
    steps.reverse();
    (head.clone(), steps)
}

/// The calls of member `member`'s parts a path rooted at it makes, each with the arguments it hands that part.
///
/// A field is followed where the arguments before it fill exactly the part it projects out of and a part lies at the field, or a record literal holding one does; the path stops at the first field that is not, its later steps applied to what the part reached answers, so `f(x).0`, a member's result projected to a field that is no part, is the call `f(x)` it was. The calls are:
/// - the part the path reaches, with every argument it handed;
/// - where the path reaches no field lambda — the member named with its own arguments or none, or a record literal held at a field, and no field that stores it, whose calls [`stored_calls`] states — every part under where it stands, with those arguments: the record it answers escapes, and any field lambda of it may run, with anything past them;
/// - where the path followed a field out of what the member's leading lambdas answer, those too, with their arguments: the record is answered, and its fields that are no part run, before the field is read.
pub fn part_calls(
    parts: &[PartShape],
    member: usize,
    steps: &[Segment],
) -> Vec<(usize, Vec<Term>)> {
    let base = base_part(parts, member);
    let mut reached = base;
    let mut path = Vec::new();
    let mut arguments = Vec::new();
    let mut answered = None;
    let mut stopped = false;
    for step in steps {
        match step {
            Segment::Arguments(applied) => arguments.extend(applied.iter().cloned()),
            Segment::Field(slot) => {
                if arguments.len() != parts[reached].arity {
                    stopped = true;
                    break;
                }
                if reached == base && answered.is_none() {
                    answered = Some(arguments.clone());
                }
                path.push(*slot);
                match parts
                    .iter()
                    .position(|part| part.member == member && part.path == path)
                {
                    Some(part) => reached = part,
                    None if parts
                        .iter()
                        .any(|part| part.member == member && part.path.starts_with(&path)) => {}
                    None => {
                        stopped = true;
                        break;
                    }
                }
            }
        }
    }
    let escapes = !stopped && (reached == base || parts[reached].path != path);
    let mut calls = match escapes {
        true => parts
            .iter()
            .enumerate()
            .filter(|(_, part)| part.member == member && part.path.starts_with(&path))
            .map(|(part, _)| (part, arguments.clone()))
            .collect(),
        false => vec![(reached, arguments)],
    };
    if let Some(answered) = answered
        && calls.iter().all(|(part, _)| *part != base)
    {
        calls.push((base, answered));
    }
    calls
}

/// The calls a field that stores a member makes, where `given` grades what it applies the member to against its holder's parameters.
///
/// - Where the field fills them, the holder's leading lambdas call the member's: strict evaluation answers what a record holds as it answers the record, and nothing else of the member runs there. A function a field stores runs nothing there.
/// - Each part the field makes calls the part it is, the member's parameters handed what the field hands them and the part's own handed on, and the member's leading lambdas, which answer the record that part is read from. The part of a stored function calls every part of the member, claiming nothing past what its leading lambdas take, since what they answer escapes. They are the calls the field written out by eta makes, so a recursion through what a field stores is one through its expansion.
pub fn stored_calls(parts: &[PartShape], stored: &Stored, given: &CallMatrix) -> Vec<Call> {
    let arity = parts[stored.holder].arity;
    let mut calls = Vec::new();
    if stored.filled {
        calls.push(Call {
            caller: stored.holder,
            callee: stored.named,
            matrix: given.clone(),
        });
    }
    for &(part, of) in &stored.parts {
        let rows = parts[part].arity;
        let given = given.clone().over(rows);
        let mut own = CallMatrix::unknown(rows, rows - arity);
        for index in 0..rows - arity {
            own.set(arity + index, index, Size::Same);
        }
        let through = given.beside(&own).expect("the same rows");
        if stored.filled {
            calls.push(Call {
                caller: part,
                callee: of,
                matrix: through,
            });
            calls.push(Call {
                caller: part,
                callee: stored.named,
                matrix: given,
            });
            continue;
        }
        for callee in member_parts(parts, parts[of].member) {
            let rest = CallMatrix::unknown(rows, parts[callee].arity - parts[of].arity);
            calls.push(Call {
                caller: part,
                callee,
                matrix: through.beside(&rest).expect("the same rows"),
            });
        }
    }
    calls
}

/// The part member `member`'s leading lambdas are.
pub fn base_part(parts: &[PartShape], member: usize) -> usize {
    parts
        .iter()
        .position(|part| part.member == member && part.path.is_empty())
        .expect("every member's leading lambdas are a part")
}

/// The call of a part of `arity` parameters an application of its member makes where `handed` grades the application against `rows` parameters: where it hands the member's leading lambdas all their `base` parameters, `handed` with columns claiming nothing after it for the field lambda's, and a call claiming nothing otherwise.
fn handed_through(handed: &CallMatrix, base: usize, rows: usize, arity: usize) -> CallMatrix {
    match handed.columns() == base && handed.rows() == rows && arity >= base {
        true => handed
            .beside(&CallMatrix::unknown(rows, arity - base))
            .expect("the same rows"),
        false => CallMatrix::unknown(rows, arity),
    }
}

/// The calls of member `member`'s parts an argument naming it makes where its callee applies it as `applied` grades, against `rows` parameters: the member named bare where `given` is `None`, and otherwise applied to its own arguments, which `given` grades.
///
/// - Each application of the argument itself is a call of each part: of a bare member's leading lambdas with what the application hands them, where it hands them all their parameters, a field lambda's parameters after them claiming nothing; and of an applied member's answer applied further, past what any part's parameters grade.
/// - The argument is answered where it is handed: the member's leading lambdas are called with its own arguments, where those fill them, as a member of none is named bare.
/// - Each application of a field of it is a call of the part at that path, the member's own arguments then the field lambda's as the application grades them; a part under the path, or one the arguments do not reach, claims nothing.
pub fn handed_member(
    parts: &[PartShape],
    member: usize,
    rows: usize,
    given: Option<&CallMatrix>,
    applied: &Applied,
) -> Vec<(usize, CallMatrix)> {
    let base = base_part(parts, member);
    let arity = parts[base].arity;
    let mut calls = Vec::new();
    for matrix in &applied.itself {
        for part in member_parts(parts, member) {
            let call = match given {
                None => handed_through(matrix, arity, rows, parts[part].arity),
                Some(_) => CallMatrix::unknown(rows, parts[part].arity),
            };
            calls.push((part, call));
        }
    }
    let answered = match given {
        Some(given) => (given.columns() == arity && given.rows() == rows).then(|| given.clone()),
        None => (arity == 0).then(|| CallMatrix::unknown(rows, 0)),
    };
    match &answered {
        Some(answered) => calls.push((base, answered.clone())),
        None if given.is_some() => calls.push((base, CallMatrix::unknown(rows, arity))),
        None => {}
    }
    for (path, matrices) in &applied.fields {
        for part in member_parts(parts, member).filter(|part| parts[*part].path.starts_with(path)) {
            let arity = parts[part].arity;
            match (&answered, parts[part].path == *path) {
                (Some(answered), true) => {
                    for matrix in matrices {
                        let call = answered
                            .beside(matrix)
                            .filter(|call| call.columns() == arity)
                            .unwrap_or_else(|| CallMatrix::unknown(rows, arity));
                        calls.push((part, call));
                    }
                }
                _ => calls.push((part, CallMatrix::unknown(rows, arity))),
            }
        }
    }
    calls
}

/// Each part of member `member`: what a call reaching the member without following a field into it makes a call of, the record its leading lambdas answer escaping ([`part_calls`]).
pub(super) fn member_parts(parts: &[PartShape], member: usize) -> impl Iterator<Item = usize> + '_ {
    parts
        .iter()
        .enumerate()
        .filter(move |(_, part)| part.member == member)
        .map(|(part, _)| part)
}

/// A part opened for analysis: its shape, its parameters as binders, and what its call runs — a field lambda's body, or what a member's leading lambdas run besides the fields that are parts of their own, which run only where they are called.
pub(super) struct Part {
    pub shape: PartShape,
    pub params: Vec<Free>,
    /// The mark of each of `params`, as its lambda is written: a held part's own parameters are read as plain, the parts another definition files being shapes alone ([`PartShape`]).
    pub marks: Vec<Plicity>,
    /// The declared types of the member's leading lambdas' parameters, the first of `params`: a field lambda's own parameters, and a held part's, have none here.
    pub types: Vec<Term>,
    /// The types of the parameters the part's own lambdas bind, a member's leading lambdas or a field lambda, and none for a held or a stored part, whose lambdas another definition or member writes.
    pub domains: Vec<Term>,
    pub runs: Vec<Term>,
    /// The definitions a field of the record the leading lambdas answer holds, each applied to every argument its leading lambdas take, which they answer held, their parts this member's ([`Held`]).
    pub answers: Vec<(Global, Vec<Term>)>,
    /// Where a field holds the part by reference, what it is a part of.
    pub held: Option<Held>,
    /// The fields of the record the leading lambdas answer that store a member, by their places in [`Opened::stored`].
    pub stores: Vec<usize>,
    /// Where a field makes the part by storing a member, that field's place in [`Opened::stored`].
    pub stored: Option<usize>,
}

/// A part a field holds by reference: the field holds `callee` applied to `given`, every argument its leading lambdas take, and the part is `callee`'s at `path`, called with the member's arguments to those and its own `own` after them.
pub(super) struct Held {
    pub callee: Global,
    pub given: Vec<Term>,
    pub path: Vec<usize>,
    pub own: usize,
}

/// How many field lambdas' summaries a definition may file and be held at a field ([`held_application`]). A field holding one brings its parts to the record that holds it, its own held parts among them, so along a chain of records each holding the one before it at two fields they would double at each record. Past the bound the field is read as any term, the definition applied and its record escaping, so a record's parts grow with its fields and not with the routes through them.
const HELD_LIMIT: usize = 64;

/// A definition `term` applies to every argument its leading lambdas take, where it files the summaries of field lambdas, at most [`HELD_LIMIT`] of them, so a field holding it holds that definition's parts ([`group_parts`]) and the leading lambdas whose record holds it answer it held.
struct Holding {
    callee: Global,
    given: Vec<Term>,
    applications: Applications,
}

/// `term` as a [`Holding`], where it is one.
fn held_application<D: Driver>(driver: &D, term: &Term) -> Option<Holding> {
    let (root, steps) = call_path(term);
    let (Subterm::Instance(instance), [Segment::Arguments(given)]) = (&*root, steps.as_slice())
    else {
        return None;
    };
    let applications = driver.applications(&instance.name)?;
    let leading = applications.part(&[])?;
    let fields = applications
        .parts()
        .iter()
        .filter(|part| !part.path().is_empty())
        .count();
    let holds = leading.arity() == given.len() && (1..=HELD_LIMIT).contains(&fields);
    holds.then(|| Holding {
        callee: instance.name,
        given: given.clone(),
        applications,
    })
}

/// A member of a group a term names: how many lists of arguments it is applied to, the arguments, and the fields projected after them.
struct Named {
    member: usize,
    lists: usize,
    given: Vec<Term>,
    projected: Vec<usize>,
}

/// `term` as a [`Named`] member of the group whose members stand for `members`, where it is one.
fn named_member(members: &[Free], term: &Term) -> Option<Named> {
    let (root, steps) = call_path(term);
    let member = member_named(members, &root)?;
    let lists = steps
        .iter()
        .take_while(|step| matches!(step, Segment::Arguments(_)))
        .count();
    let projected = steps[lists..]
        .iter()
        .map(|step| match step {
            Segment::Field(slot) => Some(*slot),
            Segment::Arguments(_) => None,
        })
        .collect::<Option<Vec<_>>>()?;
    let given = steps[..lists]
        .iter()
        .flat_map(Segment::arguments)
        .cloned()
        .collect();

    Some(Named {
        member,
        lists,
        given,
        projected,
    })
}

/// How many lambdas lead `body`, each taking one list of a call's arguments: what tells a function of none from what it answers, which take as many arguments.
fn leading_lambdas(body: &Term) -> usize {
    let mut count = 0;
    let mut body = body;
    while let Subterm::Func(Func { telescope, .. }) = &**body {
        body = telescope.terminal();
        count += 1;
    }
    count
}

/// The member of the group whose members stand for `members` that `term` is, where it is one.
pub(super) fn member_named(members: &[Free], term: &Term) -> Option<usize> {
    let Subterm::Var(var) = &**term else {
        return None;
    };
    let name = var.as_free()?;
    members.iter().position(|member| member == name)
}

/// The parts of `group`, in the order both checkers number them: each member's leading lambdas, then the fields of the record under them, depth first, and after them the parts each field that stores a member makes ([`Opening::store`]).
///
/// **The group stands for nothing while it is graded.** Each member's body is opened over a fresh name for each member, which no driver defines, so a call of the group is a neutral every reading leaves as it stands: the reading that decides whether the group terminates unfolds none of it. Opened over names that stand for the members, a call would be unfolded wherever a size is read through it, without end where its value turns on itself.
pub(super) fn open_parts<D: Driver>(driver: &mut D, group: &RecGroup) -> Opened {
    let members = (0..group.length())
        .map(|_| driver.fresh(None))
        .collect::<Vec<_>>();
    let standing = members.iter().map(Term::free_var).collect::<Vec<_>>();
    let refs = standing.iter().collect::<Vec<_>>();
    let mut opening = Opening::default();
    let mut lists = Vec::with_capacity(group.length());
    for (member, scopes) in group.iter().enumerate() {
        let body = scopes.body.open(&refs);
        lists.push(leading_lambdas(&body));
        let peeled = peel(driver, body);
        opening.member(driver, &members, member, peeled);
    }
    opening.store(driver, &lists);
    let mut opened = opening.opened;
    opened.members = members;
    sample!(TOTALITY_PARTS, opened.parts.len());
    opened
}

/// The parts of a definition that is no recursive group, numbered as a group's lone member's are; `None` where no parameter of its leading lambdas is of a type that is applied or projected — a function, a structure or a tuple — so nothing of it can be summarized and its body is not walked.
pub(super) fn open_definition<D: Driver>(
    driver: &mut D,
    body: &Term,
) -> Result<Option<Vec<Part>>, D::Error> {
    let peeled = peel(driver, body.clone());
    if !any_applicable(driver, &peeled.types)? {
        return Ok(None);
    }
    let mut opening = Opening::default();
    opening.member(driver, &[], 0, peeled);
    let parts = opening.opened.parts;
    sample!(TOTALITY_PARTS, parts.len());
    Ok(Some(parts))
}

/// Whether any of `types` may be one that is applied or projected — a function, a structure or a tuple — which is what a summary of applications can state anything of.
///
/// **Read as it is written, no recursion opened ([`Driver::reduce_written`]), as what measures a parameter reads it.** This decides whether a body is walked and nothing else, so what a type counts to is never worked out for it. One left waiting, on a case or on a recursion, may be any of the three, and the body is walked.
pub(super) fn any_applicable<D: Driver>(driver: &mut D, types: &[Term]) -> Result<bool, D::Error> {
    let mut reducts = Reducts::default();
    for type_ in types {
        // A type no arm of which is applied or projected is settled before anything is run ([`arm_heads`]).
        if arm_heads(&*driver, type_).is_some_and(|heads| !heads.function && !heads.product) {
            continue;
        }
        let written = match forceable(type_) {
            true => driver.reduce_written(type_, &mut reducts)?,
            false => type_.clone(),
        };
        let applicable = match &*written {
            Subterm::FuncType(_)
            | Subterm::StructType(_)
            | Subterm::TupleType(_)
            | Subterm::Match(_) => true,
            // A call of a recursion left unopened may come to any of the three. A variable applied is a type nothing here takes apart.
            Subterm::Apply(_) | Subterm::Instance(_) | Subterm::Proj(_) => !matches!(
                &**stopped_at(&written),
                Subterm::Var(_) | Subterm::Metavar(_)
            ),
            _ => false,
        };
        if applicable {
            return Ok(true);
        }
    }
    Ok(false)
}

/// Whether `parts` can state nothing of any parameter: each is a member's leading lambdas, whose parameters' types are declared, and none of those is of a type that is applied or projected ([`any_applicable`]). A field lambda's parameters, a held part's and a stored member's are declared nowhere a part keeps, so a group that has one is walked.
pub(super) fn apply_nothing<D: Driver>(driver: &mut D, parts: &[Part]) -> Result<bool, D::Error> {
    for part in parts {
        let leading = part.shape.path.is_empty()
            && part.held.is_none()
            && part.stored.is_none()
            && part.types.len() == part.params.len();
        if !leading || any_applicable(driver, &part.types)? {
            return Ok(false);
        }
    }
    Ok(true)
}

/// What a call of `group` is graded over and where a path leads, what a field of its members' records holds, and what a call keeps a size of: a proof's at the instance its parameter's type writes, the group's members standing for `names` in it, as they do where the caller reads its bodies.
pub fn group_parts<D: Driver>(
    driver: &mut D,
    group: &RecGroup,
    names: &[Free],
) -> Result<GroupParts, D::Error> {
    let Opened {
        members,
        parts,
        held,
        stored,
    } = open_parts(driver, group);
    let standing = members
        .into_iter()
        .zip(names.iter().map(Term::free_var))
        .collect::<Vec<_>>();
    let measures = Measures::of(driver, &parts)?.stated_at(&standing);

    Ok(GroupParts {
        shapes: parts.into_iter().map(|part| part.shape).collect(),
        held,
        stored,
        measures,
    })
}

/// A body's leading lambdas peeled ([`peel`]): a binder minted for each parameter, its mark and its type over the binders before it, and the body under them.
pub struct Peeled {
    pub params: Vec<Free>,
    pub marks: Vec<Plicity>,
    pub types: Vec<Term>,
    pub body: Term,
}

/// Peel `body`'s leading lambdas, minting one binder per parameter, with each parameter's mark and its type over the binders before it: what a member's parameters are, which totality grades its calls against and strict positivity summarizes its unfolding over.
///
/// A member with no lambda — `def inf : F = F/more(inf)`, or any of `/std/Json/decode`'s nullary parsers — has no parameter, and its self-call therefore contributes a 0×0 matrix. That matrix is idempotent and has no diagonal to descend on, so a nullary self-call is rejected, which is exactly right: nothing about it can get smaller.
pub fn peel<D: Driver>(driver: &mut D, mut body: Term) -> Peeled {
    let mut params = Vec::new();
    let mut marks = Vec::new();
    let mut types = Vec::new();
    while let Subterm::Func(Func { telescope, .. }) = &*body {
        let mut cursor = telescope.cursor();
        while let Some(Entry {
            mark,
            domain: type_,
            ..
        }) = cursor.entry()
        {
            marks.push(mark);
            types.push(type_);
            params.push(cursor.advance_fresh(|hint| driver.fresh(hint)));
        }
        let inner = cursor.body().expect("a cursor past every entry");
        body = inner;
    }
    Peeled {
        params,
        marks,
        types,
        body,
    }
}

/// A field that names a member as it is met, until [`Opening::store`] reads it: the leading lambdas whose record holds it, its path in that record, and the field itself.
struct Naming {
    owner: usize,
    path: Vec<usize>,
    field: Term,
    named: Named,
}

/// The parts of a group or of a definition as they are opened, with what its records' fields hold and store.
#[derive(Default)]
pub(super) struct Opened {
    pub parts: Vec<Part>,
    /// Each field that holds a definition ([`Holding`]).
    pub held: Vec<FieldPlace>,
    /// Each field that stores a member of the group.
    pub stored: Vec<Stored>,
    /// The names the group's members stand for in its parts, one a member, none for a definition that is no group.
    pub members: Vec<Free>,
}

/// What opens the parts of a group or of a definition: those opened so far, and the fields met that name a member, which [`Opening::store`] reads once every member's parts are.
#[derive(Default)]
struct Opening {
    opened: Opened,
    naming: Vec<Naming>,
}

impl Opening {
    /// Push member `member`'s parts: its leading lambdas, `peeled`, and the fields of the record their body answers, the group's members standing for `members` in it.
    fn member<D: Driver>(
        &mut self,
        driver: &mut D,
        members: &[Free],
        member: usize,
        peeled: Peeled,
    ) {
        let Peeled {
            params,
            marks,
            types,
            body,
        } = peeled;
        let body = &body;
        let owner = self.opened.parts.len();
        self.opened.parts.push(Part {
            domains: types.clone(),
            types,
            shape: PartShape {
                member,
                path: Vec::new(),
                arity: params.len(),
            },
            params,
            marks,
            runs: Vec::new(),
            answers: Vec::new(),
            held: None,
            stores: Vec::new(),
            stored: None,
        });
        self.record(driver, members, owner, &[], body);
    }

    /// Hand part `owner`, a member's leading lambdas, what `body`, at `path` in what they answer, runs where that part is called: itself, unless it is a record literal, whose parameters and fields that are no part it runs, each field that is a lambda pushed as a part, each that is a record literal followed in turn, and each that holds a definition applied to every argument its leading lambdas take answered held, that definition's parts pushed as parts under the field ([`held_application`]). A field that names a member, one of `members`, is left to [`Opening::store`], which every member's parts come before.
    fn record<D: Driver>(
        &mut self,
        driver: &mut D,
        members: &[Free],
        owner: usize,
        path: &[usize],
        body: &Term,
    ) {
        let (held, fields): (&[Term], &[Term]) = match &**body {
            Subterm::Struct(Struct { params, fields, .. }) => (params, fields),
            Subterm::Tuple(Tuple { fields, .. }) => (&[], fields),
            _ => {
                self.opened.parts[owner].runs.push(body.clone());
                return;
            }
        };
        let member = self.opened.parts[owner].shape.member;
        self.opened.parts[owner].runs.extend(held.iter().cloned());
        for (slot, field) in fields.iter().enumerate() {
            let mut at = path.to_vec();
            at.push(slot);
            match &**field {
                Subterm::Func(_) => {
                    let own = peel(driver, field.clone());
                    let mut params = self.opened.parts[owner].params.clone();
                    params.extend(own.params);
                    let mut marks = self.opened.parts[owner].marks.clone();
                    marks.extend(own.marks);
                    let part = self.opened.parts.len();
                    self.push_under(owner, at, params, marks, vec![own.body], None);
                    self.opened.parts[part].domains = own.types;
                }
                Subterm::Struct(_) | Subterm::Tuple(_) => {
                    recurse(|| self.record(driver, members, owner, &at, field))
                }
                _ => {
                    if let Some(named) = named_member(members, field) {
                        self.naming.push(Naming {
                            owner,
                            path: at,
                            field: field.clone(),
                            named,
                        });
                    } else if let Some(holding) = held_application(driver, field) {
                        self.hold(driver, owner, &at, holding);
                        self.opened.held.push(FieldPlace { member, path: at });
                    } else {
                        self.opened.parts[owner].runs.push(field.clone());
                    }
                }
            }
        }
    }

    /// Push the parts of the definition the field at `path` of part `owner`'s record holds, and have `owner` answer it held.
    fn hold<D: Driver>(&mut self, driver: &mut D, owner: usize, path: &[usize], holding: Holding) {
        let Holding {
            callee,
            given,
            applications,
        } = holding;
        for part in applications
            .parts()
            .iter()
            .filter(|part| !part.path().is_empty())
        {
            let leading = applications
                .part(&[])
                .expect("a definition whose fields have parts has its own")
                .arity();
            let own = part
                .arity()
                .checked_sub(leading)
                .expect("a field's part takes its definition's parameters before its own");
            let mut params = self.opened.parts[owner].params.clone();
            params.extend((0..own).map(|_| driver.fresh(None)));
            let mut marks = self.opened.parts[owner].marks.clone();
            marks.extend(std::iter::repeat_n(Plicity::Explicit, own));
            let held = Held {
                callee,
                given: given.clone(),
                path: part.path().to_vec(),
                own,
            };
            self.push_under(
                owner,
                [path, part.path()].concat(),
                params,
                marks,
                Vec::new(),
                Some(held),
            );
        }
        self.opened.parts[owner].answers.push((callee, given));
    }

    /// Make what each field that names a member stores ([`Stored`]). A holder's are made once those of the members its fields fill are, so what a field makes is whole, by a count of what each holder waits on and a queue of those that wait on nothing: every member and field is read once. A field is left as any term its record runs where it stores nothing ([`Opening::store_field`]), and where what it names names its holder back, through any fields: each of those fields calls the leading lambdas it names, so the circle is a recursion of theirs.
    fn store<D: Driver>(&mut self, driver: &mut D, lists: &[usize]) {
        let mut members = vec![Vec::new(); lists.len()];
        for (part, opened) in self.opened.parts.iter().enumerate() {
            members[opened.shape.member].push(part);
        }
        let mut fields = lists.iter().map(|_| Vec::new()).collect::<Vec<_>>();
        let mut waits = vec![0usize; lists.len()];
        let mut awaited = vec![Vec::new(); lists.len()];
        for naming in mem::take(&mut self.naming) {
            let holder = self.opened.parts[naming.owner].shape.member;
            if naming.named.lists == lists[naming.named.member] {
                waits[holder] += 1;
                awaited[naming.named.member].push(holder);
            }
            fields[holder].push(naming);
        }
        let mut ready = (0..lists.len())
            .filter(|member| waits[*member] == 0)
            .collect::<VecDeque<_>>();
        while let Some(member) = ready.pop_front() {
            for naming in mem::take(&mut fields[member]) {
                self.store_field(driver, lists, &mut members, naming);
            }
            for holder in mem::take(&mut awaited[member]) {
                waits[holder] -= 1;
                if waits[holder] == 0 {
                    ready.push_back(holder);
                }
            }
        }
        for naming in fields.into_iter().flatten() {
            self.opened.parts[naming.owner].runs.push(naming.field);
        }
    }

    /// Make the parts of the field `naming` is: where it fills the leading lambdas of the member it names, one for each part the member has under the fields it projects, [`HELD_LIMIT`] of them at most; and where it applies the member to fewer lists than they take, one for those lambdas, applied to the rest. `members` holds each member's parts, its leading lambdas first, which the field's join. Any other field is one its record runs.
    fn store_field<D: Driver>(
        &mut self,
        driver: &mut D,
        lists: &[usize],
        members: &mut [Vec<usize>],
        naming: Naming,
    ) {
        let Naming {
            owner,
            path,
            field,
            named,
        } = naming;
        let base = members[named.member][0];
        let takes = self.opened.parts[base].shape.arity;
        let filled = named.lists == lists[named.member];
        let (of, fits) = match filled {
            true => {
                let under = members[named.member][1..]
                    .iter()
                    .copied()
                    .filter(|part| {
                        self.opened.parts[*part]
                            .shape
                            .path
                            .starts_with(&named.projected)
                    })
                    .collect::<Vec<_>>();
                (under, named.given.len() == takes)
            }
            false => (
                vec![base],
                named.lists < lists[named.member]
                    && named.projected.is_empty()
                    && named.given.len() <= takes,
            ),
        };
        if !fits || !(1..=HELD_LIMIT).contains(&of.len()) {
            self.opened.parts[owner].runs.push(field);
            return;
        }
        let place = self.opened.stored.len();
        let member = self.opened.parts[owner].shape.member;
        let mut parts = Vec::with_capacity(of.len());
        for of in of {
            let own = self.opened.parts[of].shape.arity - named.given.len();
            let under = &self.opened.parts[of].shape.path[named.projected.len()..];
            let at = [path.as_slice(), under].concat();
            let mut params = self.opened.parts[owner].params.clone();
            params.extend((0..own).map(|_| driver.fresh(None)));
            let mut marks = self.opened.parts[owner].marks.clone();
            marks.extend_from_slice(&self.opened.parts[of].marks[named.given.len()..]);
            let part = self.opened.parts.len();
            self.push_under(owner, at, params, marks, Vec::new(), None);
            self.opened.parts[part].stored = Some(place);
            members[member].push(part);
            parts.push((part, of));
        }
        self.opened.parts[owner].stores.push(place);
        self.opened.stored.push(Stored {
            place: FieldPlace { member, path },
            holder: owner,
            named: base,
            given: named.given,
            filled,
            parts,
            at: field.extent(),
        });
    }

    /// Push a part of part `owner`'s member at `path`, over `params` marked `marks`, its own after the member's.
    fn push_under(
        &mut self,
        owner: usize,
        path: Vec<usize>,
        params: Vec<Free>,
        marks: Vec<Plicity>,
        runs: Vec<Term>,
        held: Option<Held>,
    ) {
        self.opened.parts.push(Part {
            shape: PartShape {
                member: self.opened.parts[owner].shape.member,
                path,
                arity: params.len(),
            },
            params,
            marks,
            types: self.opened.parts[owner].types.clone(),
            domains: Vec::new(),
            runs,
            answers: Vec::new(),
            held,
            stores: Vec::new(),
            stored: None,
        });
    }
}
