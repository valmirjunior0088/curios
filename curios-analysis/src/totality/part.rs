//! A recursive group's callable parts, and the path a call reaches one by.
//!
//! A member is called where its leading lambdas are applied, and where the body under them is a record literal — a structure's or a tuple's — each field that is a lambda is called where the member's value is projected to it and applied: `(W.0)(l)` runs the field's lambda, and nothing of the member's but its own parameters. So a group's call graph has a node for each such part, its parameters the member's followed by the field lambda's, and for each part of a definition a field holds applied to every argument its leading lambdas take, its parameters the member's followed by the part's own ([`Held`]); and a call is read off a path — the member, its own arguments, a field, the field's arguments — rather than off a bare variable. A part is read off a member's body as it stands: whether the record came from a `satisfy` is never asked, so a structure of handlers is graded as a witness is.

#[cfg(test)]
mod tests;

use {
    super::Applied,
    crate::Driver,
    curios_core::{
        Advance, Applications, CallMatrix, Free, Func, Global, Inward, PartApplications, RecGroup,
        Struct, Subterm, Term, Tuple,
    },
};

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

/// A group's parts as both checkers read them ([`group_parts`]): each part's shape, in the order both number them, and each field that holds a definition applied to every argument its leading lambdas take, whose parts are its own.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GroupParts {
    pub shapes: Vec<PartShape>,
    pub held: Vec<FieldPlace>,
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
/// - where the path reaches no field lambda — the member named with its own arguments or none, or a record literal held at a field — every part under where it stands, with those arguments: the record it answers escapes, and any field lambda of it may run, with anything past them;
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
    /// The declared types of the member's leading lambdas' parameters, the first of `params`: a field lambda's own parameters, and a held part's, have none here.
    pub types: Vec<Term>,
    pub runs: Vec<Term>,
    /// The definitions a field of the record the leading lambdas answer holds, each applied to every argument its leading lambdas take, which they answer held, their parts this member's ([`Held`]).
    pub answers: Vec<(Global, Vec<Term>)>,
    /// Where a field holds the part by reference, what it is a part of.
    pub held: Option<Held>,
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

/// The parts of `group`, in the order both checkers number them: each member's leading lambdas, then the fields of the record under them, depth first.
pub(super) fn open_parts<D: Driver>(driver: &mut D, group: &RecGroup) -> Opened {
    let mut opened = Opened::default();
    for member in 0..group.length() {
        let (params, types, body) = peel(driver, group.member_body(member));
        opened.member(driver, member, params, types, &body);
    }
    curios_tracing::sample!("totality::parts", opened.parts.len());
    opened
}

/// The parts of a definition that is no recursive group, numbered as a group's lone member's are; `None` where no parameter of its leading lambdas is of a type that is applied or projected — a function, a structure or a tuple — so nothing of it can be summarized and its body is not walked.
pub(super) fn open_definition<D: Driver>(
    driver: &mut D,
    body: &Term,
) -> Result<Option<Vec<Part>>, D::Error> {
    let (params, types, body) = peel(driver, body.clone());
    let mut applicable = false;
    for type_ in &types {
        if matches!(
            &*driver.force(type_)?,
            Subterm::FuncType(_) | Subterm::StructType(_) | Subterm::TupleType(_)
        ) {
            applicable = true;
            break;
        }
    }
    if !applicable {
        return Ok(None);
    }
    let mut opened = Opened::default();
    opened.member(driver, 0, params, types, &body);
    curios_tracing::sample!("totality::parts", opened.parts.len());
    Ok(Some(opened.parts))
}

/// What a call of `group` is graded over and where a path leads, and what a field of its members' records holds.
pub fn group_parts<D: Driver>(driver: &mut D, group: &RecGroup) -> GroupParts {
    let Opened { parts, held } = open_parts(driver, group);
    GroupParts {
        shapes: parts.into_iter().map(|part| part.shape).collect(),
        held,
    }
}

/// Peel `body`'s leading lambdas, minting one binder per parameter, with each parameter's type over the binders before it: what a member's parameters are, which totality grades its calls against and strict positivity summarizes its unfolding over.
///
/// A member with no lambda — `rec inf : F = F/more(inf)`, or any of `/std/Json/decode`'s nullary parsers — has no parameter, and its self-call therefore contributes a 0×0 matrix. That matrix is idempotent and has no diagonal to descend on, so a nullary self-call is rejected, which is exactly right: nothing about it can get smaller.
pub fn peel<D: Driver>(driver: &mut D, mut body: Term) -> (Vec<Free>, Vec<Term>, Term) {
    let mut params = Vec::new();
    let mut types = Vec::new();
    while let Subterm::Func(Func { telescope, .. }) = &*body {
        let mut cursor = telescope.cursor();
        while let Some((_, type_)) = cursor.entry() {
            types.push(type_);
            params.push(cursor.advance_fresh(|hint| driver.fresh(hint)));
        }
        let inner = cursor.body().expect("a cursor past every entry");
        body = inner;
    }
    (params, types, body)
}

/// The parts of a group or of a definition as they are opened, and each field that holds a definition ([`Holding`]).
#[derive(Default)]
pub(super) struct Opened {
    pub parts: Vec<Part>,
    pub held: Vec<FieldPlace>,
}

impl Opened {
    /// Push member `member`'s parts: its leading lambdas, binding `params`, and the fields of the record `body`, under them, answers.
    fn member<D: Driver>(
        &mut self,
        driver: &mut D,
        member: usize,
        params: Vec<Free>,
        types: Vec<Term>,
        body: &Term,
    ) {
        let owner = self.parts.len();
        self.parts.push(Part {
            types,
            shape: PartShape {
                member,
                path: Vec::new(),
                arity: params.len(),
            },
            params,
            runs: Vec::new(),
            answers: Vec::new(),
            held: None,
        });
        self.record(driver, owner, &[], body);
    }

    /// Hand part `owner`, a member's leading lambdas, what `body`, at `path` in what they answer, runs where that part is called: itself, unless it is a record literal, whose parameters and fields that are no part it runs, each field that is a lambda pushed as a part, each that is a record literal followed in turn, and each that holds a definition applied to every argument its leading lambdas take answered held, that definition's parts pushed as parts under the field ([`held_application`]).
    fn record<D: Driver>(&mut self, driver: &mut D, owner: usize, path: &[usize], body: &Term) {
        let (held, fields): (&[Term], &[Term]) = match &**body {
            Subterm::Struct(Struct { params, fields, .. }) => (params, fields),
            Subterm::Tuple(Tuple { fields, .. }) => (&[], fields),
            _ => {
                self.parts[owner].runs.push(body.clone());
                return;
            }
        };
        let member = self.parts[owner].shape.member;
        self.parts[owner].runs.extend(held.iter().cloned());
        for (slot, field) in fields.iter().enumerate() {
            let mut at = path.to_vec();
            at.push(slot);
            match &**field {
                Subterm::Func(_) => {
                    let (own, _, inner) = peel(driver, field.clone());
                    let mut params = self.parts[owner].params.clone();
                    params.extend(own);
                    self.push_under(owner, at, params, vec![inner], None);
                }
                Subterm::Struct(_) | Subterm::Tuple(_) => self.record(driver, owner, &at, field),
                _ => match held_application(driver, field) {
                    Some(holding) => {
                        self.hold(driver, owner, &at, holding);
                        self.held.push(FieldPlace { member, path: at });
                    }
                    None => self.parts[owner].runs.push(field.clone()),
                },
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
        let leading = applications.part(&[]).map_or(0, PartApplications::arity);
        for part in applications
            .parts()
            .iter()
            .filter(|part| !part.path().is_empty())
        {
            let own = part.arity().saturating_sub(leading);
            let mut params = self.parts[owner].params.clone();
            params.extend((0..own).map(|_| driver.fresh(None)));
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
                Vec::new(),
                Some(held),
            );
        }
        self.parts[owner].answers.push((callee, given));
    }

    /// Push a part of part `owner`'s member at `path`, over `params`, its own after the member's.
    fn push_under(
        &mut self,
        owner: usize,
        path: Vec<usize>,
        params: Vec<Free>,
        runs: Vec<Term>,
        held: Option<Held>,
    ) {
        self.parts.push(Part {
            shape: PartShape {
                member: self.parts[owner].shape.member,
                path,
                arity: params.len(),
            },
            params,
            types: self.parts[owner].types.clone(),
            runs,
            answers: Vec::new(),
            held,
        });
    }
}
