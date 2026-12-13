//! Where a proof obtains a proposition, and whether what it obtains it from is a value: the reading both checkers' proof totality asks of a proof that names a local, each over its own driver and its own record ([Totality of the erased program](../../documentation/design/soundness/totality-of-the-erased-program.md)).
//!
//! **A proof obtains a proposition only from a value.** Strict evaluation hands every variable a value, but a function value may not return where it is applied, and erasure deletes the proof that applied it: a proof obtaining `False` from `f(0)`, `f` a function the program handed it, never runs `f`, and the program acts on what the proof claimed. A proof obtains a proposition from a term ([`Obtaining`]) by a match with no arm, a match refining an index, an arm using a payload its constructor holds as a proof, a projection of a proof field, a lemma handed it at a parameter the lemma's body obtains from, and a law handed it.
//!
//! **What is no value.** An application of a function no checker judged — a local bound outside the proof, or a field of one, answering a type no total term is known to inhabit ([`known_inhabited`]) — a variable the reading bound to a part of one, and an application of anything but a proof that is handed one, which the program computes argument first. At a type no total term is known to inhabit, one more: an application or an operation handed such a function, or a lambda applying or handing one, which it may apply where the proof reads no application of it, as `List/get(List/map(xs, g), 0)` applies `g`. The checker answers the type, off the operation's signature or the declaration's ([`Judge::answered_type`]), since what a total term inhabits decides whether an answer exists whatever the function does; and an argument that is a type, a proof or a scalar hands the part nothing to apply, the first two deleted by erasure unevaluated and the last holding no function and no part of what one answered. A variable, a lambda, a type and a proof's application are values: strict evaluation computed the first, and erasure deletes the last unevaluated.
//!
//! **What a checker did not say is no value.** The reading is handed, for each head a proof applies that is rooted at a local — the local, or a field projected out of it — what the checker's own typing found it to be ([`LocalHead`]); a head it says nothing of reads as a function no checker judged and as a law at once, so a gap refuses. Which half of the erased program a function's result belongs to is a judgment, each checker's own ([`Driver`] answers none), and whether a total term inhabits a datum's type is read off declarations, here, once.
//!
//! **A lemma is read by what it obtains from.** Both checkers withhold a proof's body from reduction, so a call of a definition is read by what its checker filed of it ([`Obtains`], [`Driver::obtains`]), which [`definition_obtains`] and [`group_obtains`] read off its body: a lemma handed what is no value obtains from it where its body obtains from that parameter, and a definition with nothing filed obtains from every argument and is no value where it is handed one. A field of a computed definition's value applied, as a law read out of a witness is, is read as it reduces: by the call its field holds, so a law is a value and obtains what its lemma does whether a proof names the lemma or the witness that cites it.
//!
//! **Under a binder the reading reads by name.** A part the reading reaches under a binder the proof writes is read without reducing, its bound variables values, and the type of one is asked over fresh variables: whatever an arm's body or a lambda's obtains from its own binders, both checkers read where they typed it, a proof position of its own with those binders in scope. An arm on a scrutinee that is no value is opened, its binders bound to parts of what is none, and so is a `let` binding one; each such binder is read as the application it is a part of, which a refusal through it names.

use {
    crate::{Driver, Judge, forceable},
    curios_common::recurse,
    curios_core::{
        Advance, Atom, Bound, Build, Carrier, Cases, Entry, Exhaustion, Field, Free, Func,
        FuncType, Global, InductArm, InductDecl, Instance, LetBinding, Match, Obtains, Quality,
        RecGroup, Subterm, Telescope, Term, TupleType,
    },
    curios_tracing::profile,
    std::{
        collections::{HashMap, HashSet},
        iter,
    },
};

/// How a proof obtains a proposition from a term.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Obtaining {
    /// A match with no arm: the term's type has no case.
    NoArm,
    /// A match refining an index of the term's family.
    Index,
    /// An arm using a payload that may be a proof: one whose declared type is not known to type none.
    Payload,
    /// A projection of a field that may be a proof: a structure's whose declared type is not known to type none, or any slot of a tuple's.
    Field,
    /// The lemma handed the term at a parameter its body obtains from.
    Lemma(Global),
    /// A law handed the term, whose body no checker read.
    Law,
}

/// Where a proof obtains a proposition from no value: how, and what is none, the application of a function no checker judged, whether the proof takes it apart or a part of it the reading bound. The function itself stands for it where the proof writes no application of it, handed to what may apply it, and where the application names what only the reading opened.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FromNoValue {
    pub obtaining: Obtaining,
    pub applied: Term,
}

/// What a head rooted at a local is, as a checker's typing found it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LocalHead {
    /// Its application is a value: it is no function, or one answering a type, or data a total term is known to inhabit.
    Value,
    /// A function no checker judged, answering data no total term is known to inhabit: its application is no value.
    Unjudged,
    /// A function answering a proposition, whose body no checker read: handed what is no value, it obtains from it.
    Law,
}

/// The local a head is rooted at, through the fields projected out of it.
pub fn local_root(term: &Term) -> Option<&Free> {
    let mut head = term;
    loop {
        match &**head {
            Subterm::Var(var) => return var.as_free(),
            Subterm::Proj(projection) => head = &projection.head,
            _ => return None,
        }
    }
}

/// Every head rooted at a local that `terms` hold, each once, in the order they are met: a local, and each field projected out of one, read through every binder each term writes. A part the terms share is read once, so an item's proofs, each a part of the one around it, are read in their own size.
pub fn local_heads<'t>(terms: impl IntoIterator<Item = &'t Term>) -> Vec<Term> {
    let mut found = Vec::new();
    let mut seen = HashSet::new();
    let mut visited = HashSet::new();
    for term in terms {
        collect_heads(term, &mut found, &mut seen, &mut visited);
    }
    found
}

fn collect_heads(
    term: &Term,
    found: &mut Vec<Term>,
    seen: &mut HashSet<Term>,
    visited: &mut HashSet<Term>,
) {
    recurse(|| {
        if !term.has_local_free() || !visited.insert(term.clone()) {
            return;
        }
        if local_root(term).is_some() {
            if seen.insert(term.clone()) {
                found.push(term.clone());
            }
            if let Subterm::Proj(projection) = &**term {
                collect_heads(&projection.head, found, seen, visited);
            }
            return;
        }
        term.any_child_term(&mut |child| {
            collect_heads(child, found, seen, visited);
            false
        });
    });
}

/// Whether a total term is known to inhabit `type_`, read off declarations with nothing marked: an intrinsic carrier, whatever it is of, and never an operation that answers a type, which stands for whatever it would answer; a function type answering such a type; a tuple of such types; a family at no index and not at `Prop` with a constructor whose every payload is such a type; a record not at `Prop` whose every field is such a type. No proposition is one, so neither is a payload or a field that is a proof. The least fixpoint, so `W`, whose one constructor needs a `W`, is not one, and a type variable never is.
pub fn known_inhabited<D: Driver>(driver: &mut D, type_: &Term) -> Result<bool, D::Error> {
    Inhabitation {
        driver,
        visiting: HashSet::new(),
    }
    .inhabited(type_)
}

/// One reading of [`known_inhabited`]: the declarations it is inside, each read as none while it is.
struct Inhabitation<'a, D: Driver> {
    driver: &'a mut D,
    visiting: HashSet<Global>,
}

impl<D: Driver> Inhabitation<'_, D> {
    fn inhabited(&mut self, type_: &Term) -> Result<bool, D::Error> {
        recurse(|| {
            let type_ = forced(self.driver, type_)?;
            Ok(match &*type_ {
                Subterm::Intrinsic(carrier) => carrier.is_type_former(&self.driver.syntax()),
                Subterm::FuncType(FuncType { telescope }) => {
                    let terminal = past_every_entry(self.driver, telescope);
                    self.inhabited(&terminal)?
                }
                Subterm::TupleType(TupleType { telescope }) => self.entries(telescope.clone())?,
                Subterm::InductType(family) => {
                    let Some(declaration) = self.driver.induct_decl(&family.name).cloned() else {
                        return Ok(false);
                    };
                    if !family.indices.is_empty()
                        || declaration.index_count() > 0
                        || at_prop(declaration.result_sort())
                        || !self.visiting.insert(family.name)
                    {
                        return Ok(false);
                    }
                    let mut any = false;
                    for tag in declaration.constructor_order() {
                        let Some(payload) = declaration.instantiate(tag, &family.params) else {
                            continue;
                        };
                        if self.entries(payload)? {
                            any = true;
                            break;
                        }
                    }
                    self.visiting.remove(&family.name);
                    any
                }
                Subterm::StructType(record) => {
                    let Some(declaration) = self.driver.struct_decl(&record.name).cloned() else {
                        return Ok(false);
                    };
                    if at_prop(&declaration.result_sort) || !self.visiting.insert(record.name) {
                        return Ok(false);
                    }
                    let params = record.params.iter().collect::<Vec<_>>();
                    let fields = declaration.arity.open(&params);
                    let answer = self.entries(fields)?;
                    self.visiting.remove(&record.name);
                    answer
                }
                _ => false,
            })
        })
    }

    /// Whether every entry of `telescope`, each read over fresh variables for those before it, is a type a total term is known to inhabit.
    fn entries<B: Bound>(&mut self, telescope: Telescope<B>) -> Result<bool, D::Error> {
        let mut cursor = telescope.cursor();
        while let Some(Entry { domain: entry, .. }) = cursor.entry() {
            if !self.inhabited(&entry)? {
                return Ok(false);
            }
            cursor.advance_fresh(|hint| self.driver.fresh(hint));
        }
        Ok(true)
    }
}

/// Whether `sort` is `Prop`.
fn at_prop(sort: &Term) -> bool {
    matches!(&**sort, Subterm::Sort(sort) if sort.quality.is_prop())
}

/// What a telescope's terminal is past every entry, each read as a fresh variable.
fn past_every_entry<D: Driver, B: Bound>(driver: &mut D, telescope: &Telescope<B>) -> B {
    let mut cursor = telescope.cursor();
    while cursor.entry().is_some() {
        cursor.advance_fresh(|hint| driver.fresh(hint));
    }
    cursor.body().expect("a cursor past every entry")
}

/// `term` forced where it can be, and as it stands where forcing refuses for any reason but the budget's.
fn forced<D: Driver>(driver: &mut D, term: &Term) -> Result<Term, D::Error> {
    if !forceable(term) {
        return Ok(term.clone());
    }
    match driver.force(term) {
        Ok(forced) => Ok(forced),
        Err(error) if error.is_exhausted() => Err(error),
        Err(_) => Ok(term.clone()),
    }
}

/// Where `term`, a proof, obtains a proposition from no value, as the checkers reduce it: the first place found, or `None` where it obtains every proposition from a value. `heads` answers what the checker found each head rooted at a local to be, `None` where it found nothing.
///
/// The budget's refusal is handed back; any other failure to reduce a part reads it as it stands.
pub fn obtained_from_no_value<D: Judge>(
    driver: &mut D,
    term: &Term,
    heads: &dyn Fn(&Term) -> Option<LocalHead>,
) -> Result<Option<FromNoValue>, D::Error> {
    profile!("obtained_from_no_value");
    let mut reading = Reading::new(driver, heads);
    let Some(FromNoValue { obtaining, applied }) = reading.obtained(term)? else {
        return Ok(None);
    };
    let applied = reading.as_written(applied);

    Ok(Some(FromNoValue { obtaining, applied }))
}

/// The first head rooted at a local that `arguments` hold and the checker found a function no checker judged. A head it found nothing of is no such finding here: it is no application, so the gap a refusal of an applied head closes is not open, and a local an arm restates is found nothing of by the two typings that disagree.
fn handed_unjudged<'t>(
    arguments: impl Iterator<Item = &'t Term>,
    heads: &dyn Fn(&Term) -> Option<LocalHead>,
) -> Option<Term> {
    local_heads(arguments)
        .into_iter()
        .find(|head| heads(head) == Some(LocalHead::Unjudged))
}

/// Whether a proof's body `body` obtains a proposition from each parameter of its leading lambdas, in order: a parameter bound to a proof never, since what built it is read where it was built.
pub fn definition_obtains<D: Judge>(driver: &mut D, body: &Term) -> Result<Vec<bool>, D::Error> {
    profile!("definition_obtains");
    let summary = |_: &Term| Some(LocalHead::Value);
    let (params, proofs, body) = peel(driver, body.clone());
    let mut reading = Reading::new(driver, &summary);
    reading.parameters(&params, &proofs, &body)
}

/// What applying each member of `group` is ([`Obtains`]), `proofs` saying which members are proofs: each proof's summary read off its body as [`definition_obtains`] reads one, a call of the group read by what its members obtain from so far, from nothing up to where no member obtains from more.
pub fn group_obtains<D: Judge>(
    driver: &mut D,
    group: &RecGroup,
    proofs: &[bool],
) -> Result<Vec<Obtains>, D::Error> {
    profile!("group_obtains");
    let members = (0..group.length())
        .map(|_| driver.fresh(None))
        .collect::<Vec<_>>();
    let named = members.iter().map(Term::free_var).collect::<Vec<_>>();
    let refs = named.iter().collect::<Vec<_>>();
    let mut opened = Vec::with_capacity(group.length());
    for scopes in group.iter() {
        opened.push(peel(driver, scopes.body.open(&refs)));
    }

    let mut summaries = opened
        .iter()
        .zip(proofs)
        .map(|((params, ..), proof)| match proof {
            true => Obtains::Proof(vec![false; params.len()]),
            false => Obtains::Computed,
        })
        .collect::<Vec<_>>();
    let summary = |_: &Term| Some(LocalHead::Value);
    loop {
        let mut moved = false;
        for (member, (params, marks, body)) in opened.iter().enumerate() {
            if !proofs[member] {
                continue;
            }
            let table = members
                .iter()
                .copied()
                .zip(summaries.iter().cloned())
                .collect::<Vec<_>>();
            let mut reading = Reading::new(driver, &summary);
            reading.members = table;
            let read = Obtains::Proof(reading.parameters(params, marks, body)?);
            if read != summaries[member] {
                summaries[member] = read;
                moved = true;
            }
        }
        if !moved {
            return Ok(summaries);
        }
    }
}

/// `body`'s leading lambdas peeled, minting a binder for each parameter: the parameters, whether each binds a proof, and the body under them.
fn peel<D: Driver>(driver: &mut D, mut body: Term) -> (Vec<Free>, Vec<bool>, Term) {
    let mut params = Vec::new();
    let mut proofs = Vec::new();
    while let Subterm::Func(Func { telescope, .. }) = &*body {
        proofs.extend(telescope.proofs());
        let mut cursor = telescope.cursor();
        while cursor.entry().is_some() {
            params.push(cursor.advance_fresh(|hint| driver.fresh(hint)));
        }
        body = cursor.body().expect("a cursor past every entry");
    }
    (params, proofs, body)
}

/// One reading of a proof: what the checker found each head rooted at a local to be, the variables it bound to parts of what is no value, each with the application it is a part of, the group a summary is read over, and what it found of each part, so a part shared across the proof is read once. Each binder is minted once for what it stands for, a part of an origin at its place or the value a `let` binds, so a reading that meets one origin again, beneath another arm, holds the same binders and finds the term it already read.
struct Reading<'a, D: Judge> {
    driver: &'a mut D,
    heads: &'a dyn Fn(&Term) -> Option<LocalHead>,
    tainted: HashMap<Free, Term>,
    members: Vec<(Free, Obtains)>,
    obtained: HashMap<Term, Option<FromNoValue>>,
    canonical: HashMap<(Term, usize), Free>,
    bound: HashMap<Term, Free>,
    nonvalues: HashMap<Term, Option<Term>>,
    payloads: HashMap<(Global, Atom), Vec<bool>>,
    fields: HashMap<Global, Vec<bool>>,
}

impl<'a, D: Judge> Reading<'a, D> {
    fn new(driver: &'a mut D, heads: &'a dyn Fn(&Term) -> Option<LocalHead>) -> Self {
        Self {
            driver,
            heads,
            tainted: HashMap::new(),
            members: Vec::new(),
            obtained: HashMap::new(),
            canonical: HashMap::new(),
            bound: HashMap::new(),
            nonvalues: HashMap::new(),
            payloads: HashMap::new(),
            fields: HashMap::new(),
        }
    }

    /// Whether `body` obtains from each of `params`, each read alone as no value: a proof parameter never.
    fn parameters(
        &mut self,
        params: &[Free],
        proofs: &[bool],
        body: &Term,
    ) -> Result<Vec<bool>, D::Error> {
        let mut summary = Vec::with_capacity(params.len());
        for (position, param) in params.iter().enumerate() {
            if proofs.get(position).copied().unwrap_or(false) {
                summary.push(false);
                continue;
            }
            self.tainted = HashMap::from([(*param, Term::free_var(param))]);
            self.obtained.clear();
            self.nonvalues.clear();
            summary.push(self.obtained(body)?.is_some());
        }
        Ok(summary)
    }

    /// What is filed of applying `head` ([`Filed`]): a member's of the group a summary is read over, and a top-level name's its checker filed: a definition's by its judgment, and a former's or a constructor's as computed, applying one taking nothing apart.
    fn filed(&self, head: &Term) -> Filed {
        match &**head {
            Subterm::Var(var) => var
                .as_free()
                .and_then(|name| self.members.iter().find(|(member, _)| member == name))
                .map_or(Filed::NoDefinition, |(_, obtains)| {
                    Filed::Summary(obtains.clone())
                }),
            Subterm::Instance(Instance { name, .. }) => match self.driver.obtains(name) {
                Some(obtains) => Filed::Summary(obtains),
                None => Filed::Nothing,
            },
            _ => Filed::NoDefinition,
        }
    }

    /// The first application of a function no checker judged that `term` computes, itself or through a variable the reading bound to a part of one, or the function where `term` only hands it on: `None` where `term` is a value.
    fn nonvalue(&mut self, term: &Term) -> Result<Option<Term>, D::Error> {
        recurse(|| {
            if !term.has_local_free() {
                return Ok(None);
            }
            if let Some(found) = self.nonvalues.get(term) {
                return Ok(found.clone());
            }
            self.nonvalues.insert(term.clone(), None);
            let found = match &**term {
                Subterm::Var(var) => var
                    .as_free()
                    .and_then(|free| self.tainted.get(free))
                    .cloned(),
                Subterm::Apply(apply) => match self.filed(&apply.head) {
                    // A proof's application is a value, erased unevaluated; a computed one, or one nothing is filed of, is none where what it is handed may not return.
                    Filed::Summary(Obtains::Proof(_)) => None,
                    Filed::Summary(Obtains::Computed) | Filed::Nothing => {
                        match self.first_nonvalue(apply.params())? {
                            Some(found) => Some(found),
                            None => self.handed_uninhabited(term, apply.params())?,
                        }
                    }
                    Filed::NoDefinition => match local_root(&apply.head) {
                        Some(root) => match self.tainted.get(root) {
                            Some(origin) => Some(origin.clone()),
                            None => match (self.heads)(&apply.head) {
                                Some(LocalHead::Law) => None,
                                Some(LocalHead::Value) => {
                                    match self.first_nonvalue(apply.params())? {
                                        Some(found) => Some(found),
                                        None => self.handed_uninhabited(term, apply.params())?,
                                    }
                                }
                                Some(LocalHead::Unjudged) | None => Some(term.clone()),
                            },
                        },
                        None => match self.reduced_field(term)? {
                            Some(reduct) => self.nonvalue(&reduct)?,
                            // A law's application is a value, erased unevaluated, whatever it is handed, which [`Reading::handed_at`] reads.
                            None if self.heads_a_law(&apply.head) => None,
                            None => match self.nonvalue(&apply.head)? {
                                Some(found) => Some(found),
                                None => match self.first_nonvalue(apply.params())? {
                                    Some(found) => Some(found),
                                    None => self.handed_uninhabited(term, apply.params())?,
                                },
                            },
                        },
                    },
                },
                Subterm::Func(_)
                | Subterm::Instance(_)
                | Subterm::Sort(_)
                | Subterm::FuncType(_)
                | Subterm::TupleType(_)
                | Subterm::InductType(_)
                | Subterm::StructType(_) => None,
                // An operation may apply what it is handed, as a definition's call may: a map applies its function to each element.
                Subterm::Intrinsic(_) => {
                    let mut parts = Vec::new();
                    evaluated_parts(term, &mut |part| {
                        parts.push(part.clone());
                        false
                    });
                    match self.first_nonvalue(parts.iter())? {
                        Some(found) => Some(found),
                        None => self.handed_uninhabited(term, parts.iter())?,
                    }
                }
                _ => {
                    let mut found = Ok(None);
                    evaluated_parts(term, &mut |part| {
                        found = self.nonvalue(part);
                        !matches!(found, Ok(None))
                    });
                    found?
                }
            };
            self.nonvalues.insert(term.clone(), found.clone());
            Ok(found)
        })
    }

    /// Whether `head` is a field projected out of a definition filed a proof: a law of a record of laws, a proof itself.
    fn heads_a_law(&self, head: &Term) -> bool {
        field_of_definition(head)
            .is_some_and(|name| matches!(self.driver.obtains(&name), Some(Obtains::Proof(_))))
    }

    /// `term` as it reduces, where it applies a field of a computed definition's value ([`field_of_definition`]) and reduces: a law read out of a witness is the proof its field holds, the lemma's call where the witness cites one, and it is a value or none as that term is, whichever of the two a proof spells. `None` for any other term, and for one that does not reduce.
    fn reduced_field(&mut self, term: &Term) -> Result<Option<Term>, D::Error> {
        let Subterm::Apply(apply) = &**term else {
            return Ok(None);
        };
        let Some(name) = field_of_definition(&apply.head) else {
            return Ok(None);
        };
        if !matches!(self.driver.obtains(&name), Some(Obtains::Computed)) {
            return Ok(None);
        }
        let reduct = forced(self.driver, term)?;

        Ok((reduct != *term).then_some(reduct))
    }

    /// Where `term`, an application or an operation of `arguments` each a value, is none all the same: where it is handed a function no checker judged, a lambda applying or handing one among them, which it may apply where the proof reads no application of it, at a type no total term is known to inhabit. The function is the answer, the head the application would be of. At a type a total term inhabits, what it answers is that term's kind, `List/length(List/map(xs, f))` a natural whatever `f` does; and an argument that is a type, a proof or a scalar hands it nothing to apply ([`Reading::hands_nothing`]).
    fn handed_uninhabited<'t>(
        &mut self,
        term: &Term,
        arguments: impl Iterator<Item = &'t Term>,
    ) -> Result<Option<Term>, D::Error> {
        for argument in arguments {
            let Some(handed) = handed_unjudged(iter::once(argument), self.heads) else {
                continue;
            };
            if !self.hands_nothing(argument)? {
                return Ok((!self.inhabits(term)?).then_some(handed));
            }
        }
        Ok(None)
    }

    /// Whether `argument` hands a callee nothing a function no checker judged is or answered: a type, a lambda answering one as a motive does, and a proof, each deleted by erasure unevaluated; and a carrier with no type operand, a natural or a boolean, which holds no function and no part of what one answered. Each is read off what the checker answers of it ([`Judge::answered_type`]); under a lambda, over fresh variables. A proof is one by the sort of its type where no case of that type stands yet, `Holds(b)` at an open `b` being a proposition before it is either of the two it computes to. A part of such an argument is read as what it is on its own.
    fn hands_nothing(&mut self, argument: &Term) -> Result<bool, D::Error> {
        let mut body = argument.clone();
        while let Subterm::Func(Func { telescope, .. }) = &*body {
            body = past_every_entry(self.driver, telescope);
        }
        if matches!(
            &*body,
            Subterm::Sort(_)
                | Subterm::FuncType(_)
                | Subterm::TupleType(_)
                | Subterm::InductType(_)
                | Subterm::StructType(_)
        ) {
            return Ok(true);
        }
        let Some(written) = self.answers(&body)? else {
            return Ok(false);
        };
        Ok(match &*forced(self.driver, &written)? {
            Subterm::Sort(_) => true,
            Subterm::Intrinsic(carrier) => carrier.operands().is_empty(),
            Subterm::InductType(family) => self
                .driver
                .induct_decl(&family.name)
                .is_some_and(|declaration| at_prop(declaration.result_sort())),
            Subterm::StructType(record) => self
                .driver
                .struct_decl(&record.name)
                .is_some_and(|declaration| at_prop(&declaration.result_sort)),
            _ => self.answered(&written)?.is_some_and(|sort| at_prop(&sort)),
        })
    }

    /// Whether a total term is known to inhabit the type of `term`, an application or an operation: what a value-headed local answers is ([`LocalHead::Value`]), and otherwise the type the checker answers of it, read as [`known_inhabited`] reads one. A type that does not read is none.
    fn inhabits(&mut self, term: &Term) -> Result<bool, D::Error> {
        if let Subterm::Apply(apply) = &**term
            && local_root(&apply.head).is_some()
        {
            return Ok((self.heads)(&apply.head) == Some(LocalHead::Value));
        }
        let Some(answered) = self.answered(term)? else {
            return Ok(false);
        };
        match known_inhabited(self.driver, &answered) {
            Ok(inhabited) => Ok(inhabited),
            Err(error) if error.is_exhausted() => Err(error),
            Err(_) => Ok(false),
        }
    }

    /// The type the checker answers of `term` where it is an operation or a call of a declaration ([`Judge::answered_type`]), as the checker writes it: `None` where it reads none. A field of a computed definition's value applied is asked as it reduces ([`Reading::reduced_field`]), a call of a declaration where its field holds one. A part under a binder the proof writes is asked over fresh variables, its type being what that type is at every value bound there. Only the budget's refusal is handed back.
    fn answers(&mut self, term: &Term) -> Result<Option<Term>, D::Error> {
        let bound = (0..term.reach())
            .map(|_| Term::free_var(&self.driver.fresh(None)))
            .collect::<Vec<_>>();
        let term = term.instantiate(&bound.iter().collect::<Vec<_>>());
        let reduct = self.reduced_field(&term)?;
        match self.driver.answered_type(reduct.as_ref().unwrap_or(&term)) {
            Ok(answered) => Ok(answered),
            Err(error) if error.is_exhausted() => Err(error),
            Err(_) => Ok(None),
        }
    }

    /// The type [`Reading::answers`] reads, reduced to its head.
    fn answered(&mut self, term: &Term) -> Result<Option<Term>, D::Error> {
        match self.answers(term)? {
            Some(answered) => Ok(Some(forced(self.driver, &answered)?)),
            None => Ok(None),
        }
    }

    /// The first of `terms` that is no value.
    fn first_nonvalue<'t>(
        &mut self,
        terms: impl Iterator<Item = &'t Term>,
    ) -> Result<Option<Term>, D::Error> {
        for term in terms {
            if let Some(found) = self.nonvalue(term)? {
                return Ok(Some(found));
            }
        }
        Ok(None)
    }

    /// Where `term` obtains a proposition from no value, read as it reduces, then part by part. A term that reduces is read by its reduct alone, which is the proof it is: what a redex drops is no part of it, as a computing definition handed what is none and answering a proof of its own obtains nothing from it, and what it hands on is read where the reduct holds it. A term that does not is read as it stands.
    fn obtained(&mut self, term: &Term) -> Result<Option<FromNoValue>, D::Error> {
        recurse(|| {
            if !term.has_local_free() {
                return Ok(None);
            }
            let key = term.clone();
            if let Some(found) = self.obtained.get(&key) {
                return Ok(found.clone());
            }
            self.obtained.insert(key.clone(), None);
            let reduct = forced(self.driver, term)?;
            let found = match self.obtaining_at(&reduct)? {
                Some(found) => Some(found),
                None => self.obtained_in_parts(&reduct)?,
            };
            self.obtained.insert(key, found.clone());
            Ok(found)
        })
    }

    /// Where `term` itself obtains a proposition from no value.
    fn obtaining_at(&mut self, term: &Term) -> Result<Option<FromNoValue>, D::Error> {
        let subject = match &**term {
            Subterm::Match(Match {
                head,
                cases: Cases::Induct { .. },
                ..
            }) => head,
            Subterm::Proj(projection) => &projection.head,
            Subterm::Apply(apply) => return self.handed_at(&apply.head, apply.params()),
            _ => return Ok(None),
        };
        let Some(applied) = self.nonvalue(subject)? else {
            return Ok(None);
        };
        let obtaining = match &**term {
            Subterm::Match(Match {
                cases:
                    Cases::Induct {
                        family,
                        cases,
                        default,
                        ..
                    },
                ..
            }) => self.match_obtaining(family, cases, default)?,
            Subterm::Proj(projection) => match &projection.field {
                Field::Struct(name, index) => self
                    .field_proofs(name)?
                    .get(*index)
                    .is_none_or(|proof| *proof)
                    .then_some(Obtaining::Field),
                // A tuple's slot is read as a proof's, its type out of reach here.
                _ => Some(Obtaining::Field),
            },
            _ => None,
        };
        Ok(obtaining.map(|obtaining| FromNoValue { obtaining, applied }))
    }

    /// How a match on the family `family` with `cases` and `default` obtains a proposition from its scrutinee: with no arm, refining an index, or using a payload that may be a proof. A split with every case standing obtains nothing: whatever the scrutinee is, a case holds.
    fn match_obtaining(
        &mut self,
        family: &Global,
        cases: &[(Atom, InductArm)],
        default: &Option<Term>,
    ) -> Result<Option<Obtaining>, D::Error> {
        if cases.is_empty() {
            return Ok(default.is_none().then_some(Obtaining::NoArm));
        }
        let Some(declaration) = self.driver.induct_decl(family).cloned() else {
            return Ok(Some(Obtaining::Index));
        };
        if declaration.index_count() > 0 {
            return Ok(Some(Obtaining::Index));
        }
        for (tag, arm) in cases {
            let proofs = self.payload_proofs(&declaration, family, tag)?;
            if (0..arm.arity())
                .any(|index| proofs.get(index) != Some(&false) && arm.body().uses(index))
            {
                return Ok(Some(Obtaining::Payload));
            }
        }
        Ok(None)
    }

    /// Which of `tag`'s payload binders may bind a proof ([`Proofs`]), read once for each case of a reading.
    fn payload_proofs(
        &mut self,
        declaration: &InductDecl,
        family: &Global,
        tag: &Atom,
    ) -> Result<Vec<bool>, D::Error> {
        if let Some(known) = self.payloads.get(&(*family, tag.clone())) {
            return Ok(known.clone());
        }
        let mut proofs = Proofs::new(self.driver);
        let (params, _) = proofs.parameters(declaration.arity().clone());
        let answer = match declaration.instantiate(tag, &params) {
            Some(payload) => proofs.binders(payload)?,
            None => Vec::new(),
        };
        self.payloads.insert((*family, tag.clone()), answer.clone());
        Ok(answer)
    }

    /// Which fields of the structure `name` may be proofs ([`Proofs`]), read once for each structure of a reading: every field of one with no declaration held reads as one.
    fn field_proofs(&mut self, name: &Global) -> Result<Vec<bool>, D::Error> {
        if let Some(known) = self.fields.get(name) {
            return Ok(known.clone());
        }
        let answer = match self.driver.struct_decl(name).cloned() {
            Some(declaration) => {
                let mut proofs = Proofs::new(self.driver);
                let (_, fields) = proofs.parameters(declaration.arity.clone());
                proofs.binders(fields)?
            }
            None => Vec::new(),
        };
        self.fields.insert(*name, answer.clone());
        Ok(answer)
    }

    /// Where applying `head` to `arguments` obtains from what is no value: a lemma's at a parameter its body obtains from, a definition's nothing is filed of at any, and a law's, whose body no checker read, at any.
    fn handed_at<'t>(
        &mut self,
        head: &Term,
        arguments: impl Iterator<Item = &'t Term>,
    ) -> Result<Option<FromNoValue>, D::Error> {
        let (filed, obtaining) = match self.filed(head) {
            Filed::Summary(Obtains::Computed) => return Ok(None),
            Filed::Summary(obtains) => (Some(obtains), obtaining_by(head)),
            Filed::Nothing => (None, obtaining_by(head)),
            Filed::NoDefinition => match local_root(head) {
                Some(root) if self.tainted.contains_key(root) => return Ok(None),
                Some(_) => match (self.heads)(head) {
                    Some(LocalHead::Law) | None => (None, Obtaining::Law),
                    Some(LocalHead::Value) | Some(LocalHead::Unjudged) => return Ok(None),
                },
                // A field of a definition's value: a computed definition's is read as it reduces, and any other's as a law's.
                None => match field_of_definition(head) {
                    Some(name) => match self.driver.obtains(&name) {
                        Some(Obtains::Computed) => return Ok(None),
                        _ => (None, Obtaining::Law),
                    },
                    None => return Ok(None),
                },
            },
        };
        for (position, argument) in arguments.enumerate() {
            let obtains = filed.as_ref().is_none_or(|filed| filed.from(position));
            if obtains && let Some(applied) = self.nonvalue(argument)? {
                return Ok(Some(FromNoValue { obtaining, applied }));
            }
        }
        Ok(None)
    }

    /// Where a part of `term` obtains a proposition from no value: an arm on a scrutinee that is none opened over its binders bound to parts of it, a `let` binding one opened likewise, and any other part as it stands.
    fn obtained_in_parts(&mut self, term: &Term) -> Result<Option<FromNoValue>, D::Error> {
        match &**term {
            Subterm::Match(Match { head, cases, .. })
                if matches!(cases, Cases::Induct { .. } | Cases::FreeMonoid { .. }) =>
            {
                let Some(origin) = self.nonvalue(head)? else {
                    return self.obtained_in_each_part(term);
                };
                if let Some(found) = self.obtained(head)? {
                    return Ok(Some(found));
                }
                let mut opened = Vec::new();
                match cases {
                    Cases::Induct { cases, default, .. } => {
                        for (_, arm) in cases {
                            let binders = self.taint(arm.arity(), &origin);
                            let refs = binders.iter().collect::<Vec<_>>();
                            opened.push(arm.open(&refs));
                        }
                        opened.extend(default.iter().cloned());
                    }
                    Cases::FreeMonoid { carrier } => match carrier {
                        Carrier::Nat {
                            empty_case,
                            cons_case,
                        } => {
                            let binders = self.taint(1, &origin);
                            opened.push(empty_case.clone());
                            opened.push(cons_case.open(&[&binders[0]]));
                        }
                        Carrier::Bytes {
                            empty_case,
                            cons_case,
                            ..
                        }
                        | Carrier::List {
                            empty_case,
                            cons_case,
                            ..
                        } => {
                            let binders = self.taint(2, &origin);
                            opened.push(empty_case.clone());
                            opened.push(cons_case.open(&[&binders[0], &binders[1]]));
                        }
                    },
                    _ => {}
                }
                for body in &opened {
                    if let Some(found) = self.obtained(body)? {
                        return Ok(Some(found));
                    }
                }
                Ok(None)
            }
            Subterm::Let(block) if self.binds_a_nonvalue(block.bindings())? => {
                let mut binders: Vec<Term> = Vec::new();
                for binding in block.bindings() {
                    let refs = binders.iter().collect::<Vec<_>>();
                    let value = binding.value().instantiate(&refs);
                    if let Some(found) = self.obtained(&value)? {
                        return Ok(Some(found));
                    }
                    let binder = match self.bound.get(&value) {
                        Some(binder) => *binder,
                        None => {
                            let binder = self.driver.fresh(None);
                            self.bound.insert(value.clone(), binder);
                            binder
                        }
                    };
                    if let Some(origin) = self.nonvalue(&value)? {
                        self.tainted.insert(binder, origin);
                    }
                    binders.push(Term::free_var(&binder));
                }
                let refs = binders.iter().collect::<Vec<_>>();
                let tail = block.tail().open(&refs);
                self.obtained(&tail)
            }
            _ => self.obtained_in_each_part(term),
        }
    }

    /// Where a part of `term` the program evaluates obtains a proposition from no value, each read as it stands.
    fn obtained_in_each_part(&mut self, term: &Term) -> Result<Option<FromNoValue>, D::Error> {
        let mut found = Ok(None);
        evaluated_parts(term, &mut |part| {
            found = self.obtained(part);
            !matches!(found, Ok(None))
        });
        found
    }

    /// `applied`, an application found to be no value, where the proof's own scope writes it, and the function it applies where it names a binder the reading passed under or opened, which that scope does not hold.
    fn as_written(&self, applied: Term) -> Term {
        let opened = applied.reach() != 0
            || self
                .canonical
                .values()
                .chain(self.bound.values())
                .any(|binder| applied.mentions_free(binder));
        match &*applied {
            Subterm::Apply(apply) if opened => apply.head.clone(),
            _ => applied,
        }
    }

    /// Whether any of a `let`'s `bindings`, read as they stand, is no value.
    fn binds_a_nonvalue(&mut self, bindings: &[LetBinding]) -> Result<bool, D::Error> {
        for binding in bindings {
            if self.nonvalue(binding.value())?.is_some() {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// The binders for the first `count` parts of what applying `origin` answers, which is no value: each minted at the first reading of its place and the same at every reading after.
    fn taint(&mut self, count: usize, origin: &Term) -> Vec<Term> {
        (0..count)
            .map(|at| {
                let binder = match self.canonical.get(&(origin.clone(), at)) {
                    Some(binder) => *binder,
                    None => {
                        let binder = self.driver.fresh(None);
                        self.canonical.insert((origin.clone(), at), binder);
                        binder
                    }
                };
                self.tainted.insert(binder, origin.clone());
                Term::free_var(&binder)
            })
            .collect()
    }
}

/// Which binders of a declaration may bind a proof, read off their declared types, each binder before standing for a fresh variable of its declared type. Only a binder whose type is known to type no proof binds none, so a type the reading cannot place — a variable at a sort whose quality is a parameter, a family whose sort is — reads as a proof's.
///
/// **Not the marks a checker states of its binders.** A mark states a binder it cannot decide as binding no proof, since a proof left unmarked costs the closed machine a reduction and changes no reduct; what a proof obtains is read the other way, a proof read as data letting it obtain from what is none.
struct Proofs<'a, D: Driver> {
    driver: &'a mut D,
    kinds: HashMap<Free, Term>,
}

impl<'a, D: Driver> Proofs<'a, D> {
    fn new(driver: &'a mut D) -> Self {
        Self {
            driver,
            kinds: HashMap::new(),
        }
    }

    /// The variables `telescope`'s binders stand for, each of its declared type, and its body over them.
    fn parameters<B: Bound>(&mut self, telescope: Telescope<B>) -> (Vec<Term>, B) {
        let mut cursor = telescope.cursor();
        let mut params = Vec::new();
        while let Some(Entry { domain: entry, .. }) = cursor.entry() {
            let binder = cursor.advance_fresh(|hint| self.driver.fresh(hint));
            self.kinds.insert(binder, entry);
            params.push(Term::free_var(&binder));
        }
        (params, cursor.body().expect("a cursor past every entry"))
    }

    /// Whether each binder of `telescope` may bind a proof, in order.
    fn binders<B: Bound>(&mut self, telescope: Telescope<B>) -> Result<Vec<bool>, D::Error> {
        let mut cursor = telescope.cursor();
        let mut proofs = Vec::new();
        while let Some(Entry { domain: entry, .. }) = cursor.entry() {
            proofs.push(!self.types_no_proof(&entry)?);
            let binder = cursor.advance_fresh(|hint| self.driver.fresh(hint));
            self.kinds.insert(binder, entry);
        }
        Ok(proofs)
    }

    /// Whether `type_` is known to type no proof: a sort, an intrinsic carrier, a family or a record its declaration places at `Type`, a variable or an application of one whose declared type answers a sort at `Type`, a function type answering such a type, and a tuple of such types.
    fn types_no_proof(&mut self, type_: &Term) -> Result<bool, D::Error> {
        recurse(|| {
            let type_ = forced(self.driver, type_)?;
            Ok(match &*type_ {
                Subterm::Sort(_) => true,
                Subterm::Intrinsic(carrier) => carrier.is_type_former(&self.driver.syntax()),
                Subterm::FuncType(FuncType { telescope }) => {
                    let (_, terminal) = self.parameters(telescope.clone());
                    self.types_no_proof(&terminal)?
                }
                Subterm::TupleType(TupleType { telescope }) => {
                    !self.binders(telescope.clone())?.contains(&true)
                }
                Subterm::InductType(family) => self
                    .driver
                    .induct_decl(&family.name)
                    .is_some_and(|declaration| at_type(declaration.result_sort())),
                Subterm::StructType(record) => self
                    .driver
                    .struct_decl(&record.name)
                    .is_some_and(|declaration| at_type(&declaration.result_sort)),
                Subterm::Var(_) => self.answers_a_type(&type_)?,
                Subterm::Apply(apply) => self.answers_a_type(&apply.head)?,
                _ => false,
            })
        })
    }

    /// Whether `head` is a variable this reading bound whose declared type answers, past every parameter, a sort at `Type`.
    fn answers_a_type(&mut self, head: &Term) -> Result<bool, D::Error> {
        let kind = match &**head {
            Subterm::Var(var) => var.as_free().and_then(|free| self.kinds.get(free)).cloned(),
            _ => None,
        };
        let Some(kind) = kind else {
            return Ok(false);
        };
        let mut kind = forced(self.driver, &kind)?;
        while let Subterm::FuncType(FuncType { telescope }) = &*kind {
            let (_, terminal) = self.parameters(telescope.clone());
            kind = forced(self.driver, &terminal)?;
        }
        Ok(at_type(&kind))
    }
}

/// Whether `sort` is a sort at `Type`.
fn at_type(sort: &Term) -> bool {
    matches!(&**sort, Subterm::Sort(sort) if matches!(sort.quality, Quality::Type))
}

/// The definition `head` projects a field out of the value of, through its applications and fields: what a law of a witness is read by.
fn field_of_definition(head: &Term) -> Option<Global> {
    let Subterm::Proj(_) = &**head else {
        return None;
    };
    let mut inner = head;
    loop {
        match &**inner {
            Subterm::Proj(projection) => inner = &projection.head,
            Subterm::Apply(apply) => inner = &apply.head,
            Subterm::Instance(Instance { name, .. }) => return Some(*name),
            _ => return None,
        }
    }
}

/// The parts of `term` a proof computes, stopping at the first `visit` answers true for: every child but a type's, a binder's type, a match's goal and a family's or record's parameters.
fn evaluated_parts(term: &Term, visit: &mut dyn FnMut(&Term) -> bool) -> bool {
    match &**term {
        Subterm::Sort(_)
        | Subterm::Var(_)
        | Subterm::Instance(_)
        | Subterm::FuncType(_)
        | Subterm::TupleType(_)
        | Subterm::InductType(_)
        | Subterm::StructType(_) => false,
        Subterm::Func(Func { telescope, .. }) => visit(telescope.terminal()),
        Subterm::Variant(variant) => variant.payload.iter().any(&mut *visit),
        Subterm::Struct(record) => record.fields.iter().any(&mut *visit),
        Subterm::Match(Match { head, cases, .. }) => {
            visit(head)
                || match cases {
                    Cases::Bool {
                        false_case,
                        true_case,
                    } => visit(false_case) || visit(true_case),
                    Cases::Switch { keys, default } => {
                        keys.bodies().any(&mut *visit) || visit(default)
                    }
                    Cases::Induct { cases, default, .. } => {
                        cases.iter().any(|(_, arm)| visit(arm.body().body()))
                            || default.as_ref().is_some_and(&mut *visit)
                    }
                    Cases::FreeMonoid { carrier } => match carrier {
                        Carrier::Nat {
                            empty_case,
                            cons_case,
                        } => visit(empty_case) || visit(cons_case.body()),
                        Carrier::Bytes {
                            empty_case,
                            cons_case,
                            ..
                        }
                        | Carrier::List {
                            empty_case,
                            cons_case,
                            ..
                        } => visit(empty_case) || visit(cons_case.body()),
                    },
                }
        }
        Subterm::Let(block) => {
            block
                .bindings()
                .iter()
                .any(|binding| visit(binding.value()))
                || visit(block.tail().body())
        }
        Subterm::Rec(block) => {
            block.group().iter().any(|member| visit(member.body.body()))
                || visit(block.tail().body())
        }
        _ => term.any_child_term(&mut |part| visit(part)),
    }
}

/// What is filed of applying a head ([`Reading::filed`]).
enum Filed {
    /// What applying a definition obtains from ([`Obtains`]).
    Summary(Obtains),
    /// A definition nothing is filed of, which obtains from every argument and is no value where it is handed one.
    Nothing,
    /// No definition: a local's head, or any other term, read by a rule of its own.
    NoDefinition,
}

/// How a definition's application `head` heads obtains a proposition: a lemma's, by its name, and a law's where it is a member of the group a summary is read over.
fn obtaining_by(head: &Term) -> Obtaining {
    match &**head {
        Subterm::Instance(Instance { name, .. }) => Obtaining::Lemma(*name),
        _ => Obtaining::Law,
    }
}
