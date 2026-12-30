//! What a size is kept of: a datum's, and a proof's by the family it proves an instance of, that instance kept beside it.
//!
//! **A datum is as large as the data in it, a proof in it counting nothing. A proof is below another only where a case hands it out at a type that names a proposition, or a function that answers one, and it counts only where a call hands it to a parameter a member writes at that same proposition.**
//!
//! **Why.** Two propositions that imply one another may be one ([Nothing tells two equivalent propositions apart](../../../documentation/design/theory/nothing-tells-two-equivalent-propositions-apart.md)), so what a proof is made of is no fact of what it proves: a proof of `Wrap(Y)` holds one of `Y`, and `Y` may be `Wrap(Y)`. What is counted is the least number of steps a proof takes through the propositions that declarations name, which is one number whatever a parameter stands for. A step to a variable is not counted, and a proof cast to another proposition has left the count, so a proof is asked for its name wherever it is taken apart and wherever it is handed on.
//!
//! **A proof is asked for its name as it is written, whatever is put for it.** A function applied where it stands is typed as it is written: its body may take `q: X` apart as a proof of `Deep(n + 1)`, `X` equated with that, where `q` is applied to a proof of `Deep(n)`. So each parameter of such a function keeps a name, measured by the type it is written at over the names before it, and the argument is put for it only where a size is read.
//!
//! **A datum keeps its size through any cast.** No proposition stands where a `Type` is wanted, so what a parameter for a datum is handed is one, and no proof in it moves its size.
//!
//! **The instance is kept beside the family, and the shared walk compares the family alone.** An arm's equations may make a type read as the same family at another instance, `Deep(n + 1)` where the proof was given its size at `Deep(n)`. The walk types nothing, so it cannot tell. It keeps the instance, which is the type as it reduces with no equation in force, and hands it out ([`Measures::proves`], [`Measures::applies`], [`Measures::takes`]) for the certifier to compare where typing takes the proof.

use {
    super::{Call, Part, codomain},
    crate::{Driver, Reducts, forceable, relevance},
    curios_common::recurse,
    curios_core::{
        Advance, Apply, Atom, Bound, Build, CallMatrix, Entry, Free, FuncType, Global, InductType,
        Instance, Match, Probe, Quality, Sort, StructType, Subterm, Telescope, Term, TupleType,
        Universes, instantiate_universes,
    },
    std::{collections::HashMap, rc::Rc},
};

/// What a value is measured by, read off its type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum Measure {
    /// A datum, by the data in it.
    Datum,
    /// A proof of a family applied: the family, and the type proved, the family at its parameters and indices.
    Proof(Global, Term),
    /// A function that answers such a proof, which is measured where it is applied: the family, and the function's type, whose answer is that family at its parameters and indices.
    Proofs(Global, Term),
    /// Any other proof, and a value whose type does not say which of the two it is: by nothing.
    Nothing,
}

impl Measure {
    /// This measure, its type with each of `solutions` put for its name.
    fn stated_at(&self, solutions: &[(Free, Term)]) -> Self {
        match self {
            Self::Proof(family, type_) => Self::Proof(*family, type_.substitute(solutions)),
            Self::Proofs(family, type_) => Self::Proofs(*family, type_.substitute(solutions)),
            Self::Datum | Self::Nothing => self.clone(),
        }
    }

    /// This measure, its type at `universes`: by nothing where they do not instantiate it, which withholds a size.
    fn at_universes(self, universes: &Universes) -> Self {
        match self {
            Self::Proof(family, type_) => instantiate_universes(&type_, universes)
                .map_or(Self::Nothing, |type_| Self::Proof(family, type_)),
            Self::Proofs(family, type_) => instantiate_universes(&type_, universes)
                .map_or(Self::Nothing, |type_| Self::Proofs(family, type_)),
            Self::Datum | Self::Nothing => self,
        }
    }

    /// The type this is kept with, a proof's instance or the type of a function that answers one.
    fn type_(&self) -> Option<&Term> {
        match self {
            Self::Proof(_, type_) | Self::Proofs(_, type_) => Some(type_),
            Self::Datum | Self::Nothing => None,
        }
    }

    /// Whether this and `other` are of one family, both a proof's or both a function's that answers one.
    fn of_one_family(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Proof(this, _), Self::Proof(that, _))
            | (Self::Proofs(this, _), Self::Proofs(that, _)) => this == that,
            _ => false,
        }
    }
}

/// The parameters of a part, or the payloads of a case: their names, which the types of those after them are stated over, and what each is measured by.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(super) struct Measured {
    pub names: Vec<Free>,
    pub measures: Vec<Measure>,
}

/// What a call keeps a size of, as one reading of a group's bodies knows it: each parameter of each part by the type it is written at, and each name a proof's size is kept of, told as the reading opens it. A name is minted once, so none is taken back.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Measures {
    parts: Rc<[Measured]>,
    proofs: HashMap<Free, Measure>,
}

impl Measures {
    /// Those of `parts`, no name told yet.
    pub(super) fn of<D: Driver>(driver: &mut D, parts: &[Part]) -> Result<Self, D::Error> {
        Ok(Self::over(part_measures(driver, parts)?))
    }

    /// Those of parts whose parameters are named and measured by `parts`, no name told yet.
    pub(super) fn over(parts: Vec<Measured>) -> Self {
        Self {
            parts: parts.into(),
            proofs: HashMap::new(),
        }
    }

    /// These, each of `solutions` put for its name in the types the parts are stated with.
    pub(super) fn stated_at(self, solutions: &[(Free, Term)]) -> Self {
        let parts = self
            .parts
            .iter()
            .map(|Measured { names, measures }| Measured {
                names: names.clone(),
                measures: measures
                    .iter()
                    .map(|measure| measure.stated_at(solutions))
                    .collect(),
            })
            .collect();

        Self { parts, ..self }
    }

    /// These, `params` standing for the parameters of `part`.
    pub(super) fn within(&self, part: usize, params: &[Free]) -> Self {
        let mut within = self.clone();
        for (position, param) in params.iter().enumerate() {
            within.bind(part, &params[..position], *param);
        }

        within
    }

    /// Whether the parameter of `part` at `position` is a proof that some case of its family hands a proof out of, which a recursion may descend on. An equation is none, its one case handing out what it equates.
    pub(super) fn may_descend<D: Driver>(
        &self,
        driver: &mut D,
        part: usize,
        position: usize,
    ) -> Result<bool, D::Error> {
        let Measure::Proof(family, instance) = &self.parts[part].measures[position] else {
            return Ok(false);
        };
        let tags = driver
            .induct_decl(family)
            .map(|declaration| declaration.constructor_order().cloned().collect::<Vec<_>>())
            .unwrap_or_default();
        for tag in &tags {
            let payloads = payload_measures(driver, instance, tag)?;
            if payloads
                .measures
                .iter()
                .any(|payload| matches!(payload, Measure::Proof(..) | Measure::Proofs(..)))
            {
                return Ok(true);
            }
        }

        Ok(false)
    }

    /// `name` stands for the parameter of `part` that follows those `before` stands for.
    pub fn bind(&mut self, part: usize, before: &[Free], name: Free) {
        if let Some(measure) = self.parameter(part, before.len(), &variables(before)) {
            self.keep(name, measure);
        }
    }

    /// What the parameter of `part` at `position` is measured by, `arguments` put for the parameters before it, each of which has one.
    fn parameter(&self, part: usize, position: usize, arguments: &[Term]) -> Option<Measure> {
        let Measured { names, measures } = &self.parts[part];
        let solutions = names
            .iter()
            .copied()
            .zip(arguments.iter().cloned())
            .take(position)
            .collect::<Vec<_>>();

        Some(measures.get(position)?.stated_at(&solutions))
    }

    /// Whether the case `tag` of `family`, which hands out `binders`, establishes a size: a datum's does, and a proof's where `scrutinee`, as it is written, is known to prove `family`, each of `binders` keeping one where the declaration names what it proves, at the instance the declaration writes, over the parameters `scrutinee` is kept at. The case of any other proof establishes none, of the proof or of what it hands out.
    pub fn takes_apart<D: Driver>(
        &mut self,
        driver: &mut D,
        family: &Global,
        tag: &Atom,
        scrutinee: &Term,
        binders: &[Free],
    ) -> Result<bool, D::Error> {
        if relevance(&*driver, family) == Some(true) {
            return Ok(true);
        }
        let Some(Measure::Proof(proved, instance)) = self.measured(scrutinee) else {
            return Ok(false);
        };
        if proved != *family {
            return Ok(false);
        }
        let Measured { names, measures } = payload_measures(driver, &instance, tag)?;
        let solutions = names
            .into_iter()
            .zip(variables(binders))
            .collect::<Vec<_>>();
        for (binder, measure) in binders.iter().zip(measures) {
            self.keep(*binder, measure.stated_at(&solutions));
        }

        Ok(true)
    }

    /// `binder`, a `let`'s, stands for `value`, which typing reads it as: a proof of what `value` proves, at the instance `value` is kept at, whatever type the `let` writes.
    pub fn bind_value(&mut self, binder: Free, value: &Term) {
        if let Some(measure) = self.measured(value) {
            self.keep(binder, measure);
        }
    }

    /// `binder`, of a lambda applied on the spot, is written at `type_` and applied to `argument`.
    ///
    /// **The lambda is read as it is typed, whatever it is applied to.** An arm of its body may solve a binder's type by an equation with another proposition, so the binder keeps the size of a proof only where `type_`, over the names of the binders before it, says that it proves what `argument` is known to: `q: X`, applied to a proof of `Deep(n)`, is a proof of nothing with a name, though `X` is applied to `Deep(n)`. It keeps it at the instance `type_` writes, `Deep(x)` where `x` stands for `n`, since that is the one typing takes the binder at.
    pub fn stand_for<D: Driver>(
        &mut self,
        driver: &mut D,
        binder: Free,
        type_: &Term,
        argument: &Term,
    ) -> Result<(), D::Error> {
        if let Some((_, own)) = self.handed_at(driver, type_, argument)? {
            self.keep(binder, own);
        }

        Ok(())
    }

    /// The type the size of `argument` is kept with, and the one a binder of a lambda applied on the spot, written at `type_`, takes it at, over the names of the binders before it: `None` where the binder keeps none ([`Measures::stand_for`]).
    pub fn handed<D: Driver>(
        &self,
        driver: &mut D,
        type_: &Term,
        argument: &Term,
    ) -> Result<Option<(Term, Term)>, D::Error> {
        let Some((kept, own)) = self.handed_at(driver, type_, argument)? else {
            return Ok(None);
        };

        Ok(kept.type_().cloned().zip(own.type_().cloned()))
    }

    /// What `argument` is measured by and what a binder written at `type_` is, where the two are of one family.
    fn handed_at<D: Driver>(
        &self,
        driver: &mut D,
        type_: &Term,
        argument: &Term,
    ) -> Result<Option<(Measure, Measure)>, D::Error> {
        let Some(kept) = self.measured(argument) else {
            return Ok(None);
        };
        let own = Reader::new(driver).measure(type_)?;

        Ok(own.of_one_family(&kept).then_some((kept, own)))
    }

    /// `call`, whose first columns grade `arguments`, as they are written, claiming only what a size is kept of: a datum at a parameter for one, against what its caller holds as one, and a proof at a parameter of the family it is known to prove, against a proof.
    pub fn kept(&self, call: Call, arguments: &[Term]) -> Call {
        let (holds, takes) = (
            &self.parts[call.caller].measures,
            &self.parts[call.callee].measures,
        );
        let matrix = call
            .matrix
            .retained(|row, column| match (&holds[row], &takes[column]) {
                (Measure::Datum, Measure::Datum) => true,
                (Measure::Proof(..), taken @ Measure::Proof(..)) => arguments
                    .get(column)
                    .and_then(|argument| self.measured(argument))
                    .is_some_and(|kept| kept.of_one_family(taken)),
                _ => false,
            });

        Call { matrix, ..call }
    }

    /// `matrix`, graded against the parameters of `part`, claiming only what stands against a datum.
    pub(super) fn against_data(&self, part: usize, matrix: CallMatrix) -> CallMatrix {
        let holds = &self.parts[part].measures;

        matrix.retained(|row, _| holds[row] == Measure::Datum)
    }

    /// The instance the size of the proof `term` is kept at, a family applied: a name's, or what applying a named function answers. A proof written any other way has left the count, one read out of a record, built again or answered by a definition among them.
    pub fn proves(&self, term: &Term) -> Option<Term> {
        match self.measured(term)? {
            Measure::Proof(_, instance) => Some(instance),
            _ => None,
        }
    }

    /// The function `term` applies, where a size is kept of what it answers, and the type that size is kept with.
    pub fn applies(&self, term: &Term) -> Option<(Free, Term)> {
        let Subterm::Apply(apply) = &**term else {
            return None;
        };
        let Subterm::Var(var) = &*apply.head else {
            return None;
        };
        let function = var.as_free()?;
        match self.proofs.get(function)? {
            Measure::Proofs(_, type_) => Some((*function, type_.clone())),
            _ => None,
        }
    }

    /// The instance the parameter of `part` at `position` takes a proof at, where a proof's size counts there: its own, stated at `arguments`, which a call hands the parameters in order and which reach it.
    pub fn takes(&self, part: usize, position: usize, arguments: &[Term]) -> Option<Term> {
        match self.parameter(part, position, arguments)? {
            Measure::Proof(_, instance) => Some(instance),
            _ => None,
        }
    }

    /// What `term` is measured by where a proof's size is kept of it as it is written, a function that answers one included.
    fn measured(&self, term: &Term) -> Option<Measure> {
        match &**term {
            Subterm::Var(var) => self.proofs.get(var.as_free()?).cloned(),
            Subterm::Apply(apply) => {
                let Subterm::Var(var) = &*apply.head else {
                    return None;
                };
                let Measure::Proofs(family, type_) = self.proofs.get(var.as_free()?)? else {
                    return None;
                };
                let Subterm::FuncType(FuncType { telescope }) = &**type_ else {
                    return None;
                };
                let arguments = apply.params().collect::<Vec<_>>();

                (telescope.len() == arguments.len())
                    .then(|| Measure::Proof(*family, telescope.open(&arguments)))
            }
            _ => None,
        }
    }

    /// Keep a size of what `name` stands for, where `measure` is a proof's or a function's that answers one.
    fn keep(&mut self, name: Free, measure: Measure) {
        if matches!(measure, Measure::Proof(..) | Measure::Proofs(..)) {
            self.proofs.insert(name, measure);
        }
    }
}

/// The parameters of each of `parts`, and what each is measured by.
///
/// A held or a stored part keeps no type of its own parameters, and each is taken for a datum's here: such a part only hands it on, to a member's parameter or to a definition that states how it applies its own, and it is measured there.
fn part_measures<D: Driver>(driver: &mut D, parts: &[Part]) -> Result<Vec<Measured>, D::Error> {
    let mut reader = Reader::new(driver);
    let mut measured = Vec::with_capacity(parts.len());
    for part in parts {
        let own = match part.shape.path.is_empty() {
            true => &[],
            false => part.domains.as_slice(),
        };
        let mut measures = Vec::with_capacity(part.params.len());
        for (param, type_) in part.params.iter().zip(part.types.iter().chain(own)) {
            measures.push(reader.measure(type_)?);
            reader.declared.insert(*param, type_.clone());
        }
        measures.resize(part.params.len(), Measure::Datum);
        measured.push(Measured {
            names: part.params.clone(),
            measures,
        });
    }

    Ok(measured)
}

/// The payloads of the case `tag` of `instance`, a family applied, by the names the types of those after them are stated over, and what each is measured by, as the declaration writes it.
///
/// **Read over parameters of the declaration's own, and stated at the instance's after.** So a payload at a parameter is measured by nothing, whatever stands for it where the case is met: `wrap(a: A)` hands out a proof with no size at every `A`.
fn payload_measures<D: Driver>(
    driver: &mut D,
    instance: &Term,
    tag: &Atom,
) -> Result<Measured, D::Error> {
    let Subterm::InductType(InductType {
        name,
        universes,
        params,
        ..
    }) = &**instance
    else {
        return Ok(Measured::default());
    };
    let Some(declaration) = driver.induct_decl(name).cloned() else {
        return Ok(Measured::default());
    };
    let Some(case) = declaration.constructor(tag) else {
        return Ok(Measured::default());
    };
    let mut reader = Reader::new(driver);
    let (_, own) = reader.opened(declaration.arity());
    let (types, payloads) = reader.opened(&case.open(&variables(&own)));
    let solutions = own
        .into_iter()
        .zip(params.iter().cloned())
        .collect::<Vec<_>>();
    let mut measures = Vec::with_capacity(types.len());
    for type_ in &types {
        let measure = reader.measure(type_)?.at_universes(universes);
        measures.push(measure.stated_at(&solutions));
    }

    Ok(Measured {
        names: payloads,
        measures,
    })
}

/// Each of `names` as a term.
fn variables(names: &[Free]) -> Vec<Term> {
    names.iter().map(Term::free_var).collect()
}

/// The reader of types as measures.
struct Reader<'a, D: Driver> {
    driver: &'a mut D,
    reducts: Reducts,
    /// The type each name met so far is declared at.
    declared: HashMap<Free, Term>,
    /// The measure of each type read so far: a type is a graph, read once at each node.
    read: HashMap<Term, Measure>,
}

impl<'a, D: Driver> Reader<'a, D> {
    fn new(driver: &'a mut D) -> Self {
        Self {
            driver,
            reducts: Reducts::default(),
            declared: HashMap::new(),
            read: HashMap::new(),
        }
    }

    /// What a value of `type_` is measured by.
    fn measure(&mut self, type_: &Term) -> Result<Measure, D::Error> {
        if let Some(measure) = self.read.get(type_) {
            return Ok(measure.clone());
        }
        let measure = recurse(|| self.measure_read(type_))?;
        self.read.insert(type_.clone(), measure.clone());

        Ok(measure)
    }

    /// [`Reader::measure`] for a type not read yet. It is reduced as it is written, no recursion opened ([`Driver::reduce_written`]), so what a type counts to is never worked out to measure a value of it, and a binder it names of a lambda applied on the spot stands for itself.
    fn measure_read(&mut self, type_: &Term) -> Result<Measure, D::Error> {
        let reduced = match forceable(type_) {
            true => self
                .driver
                .reduce_written(type_, &mut self.reducts)
                .probed()?,
            false => None,
        };
        let type_ = reduced.unwrap_or_else(|| type_.clone());

        Ok(match &*type_ {
            Subterm::Sort(_) => Measure::Datum,
            Subterm::Intrinsic(former) if former.is_type_former() => Measure::Datum,
            Subterm::InductType(InductType { name, .. }) => match relevance(&*self.driver, name) {
                Some(true) => Measure::Datum,
                Some(false) => Measure::Proof(*name, type_.clone()),
                None => Measure::Nothing,
            },
            Subterm::StructType(StructType { name, .. }) => match self.driver.struct_decl(name) {
                Some(declaration) if !declaration.result_sort.is_prop() => Measure::Datum,
                _ => Measure::Nothing,
            },
            // A tuple that holds a datum is one, and so is the empty one; a tuple of proofs alone is a proof, of nothing with a name.
            Subterm::TupleType(TupleType { telescope }) => {
                let (fields, _) = self.opened(telescope);
                let mut datum = fields.is_empty();
                for field in &fields {
                    datum = datum || self.measure(field)? == Measure::Datum;
                }
                match datum {
                    true => Measure::Datum,
                    false => Measure::Nothing,
                }
            }
            Subterm::FuncType(FuncType { telescope }) => {
                let (domains, binders) = self.opened(telescope);
                let answer = telescope.open(&variables(&binders).iter().collect::<Vec<_>>());
                match self.measure(&answer)? {
                    Measure::Datum => Measure::Datum,
                    Measure::Proof(family, instance) => {
                        let entries = telescope
                            .marks()
                            .into_iter()
                            .zip(binders)
                            .zip(domains)
                            .map(|((mark, binder), domain)| (mark, binder, domain));

                        Measure::Proofs(family, Term::func_type_marked(entries, instance))
                    }
                    Measure::Proofs(..) | Measure::Nothing => Measure::Nothing,
                }
            }
            _ => match self.waits_for_data(&type_)? {
                true => Measure::Datum,
                false => Measure::Nothing,
            },
        })
    }

    /// Whether `type_`, which its reduction left waiting, is a type of data by what states its sort: the goal of the case it waits on, the type a name at its head is declared at, or the signature of a recursion called there.
    fn waits_for_data(&mut self, type_: &Term) -> Result<bool, D::Error> {
        let mut head = type_;
        while let Subterm::Apply(Apply { head: inner, .. }) = &**head {
            head = inner;
        }
        let stated = match &**head {
            Subterm::Match(Match { goal, .. }) => Some(goal.clone()),
            Subterm::Var(var) => var
                .as_free()
                .and_then(|name| self.declared.get(name).cloned()),
            Subterm::Instance(Instance { name, universes }) => self
                .driver
                .member(name, universes)
                .map(|member| member.recursion().member_type(member.index())),
            _ => None,
        };
        let Some(stated) = stated else {
            return Ok(false);
        };

        Ok(codomain(self.driver, &stated)?.is_some_and(|sort| {
            matches!(
                &*sort,
                Subterm::Sort(Sort {
                    quality: Quality::Type,
                    ..
                })
            )
        }))
    }

    /// The types `telescope` binds, and a name for each, declared at it.
    fn opened<B: Bound>(&mut self, telescope: &Telescope<B>) -> (Vec<Term>, Vec<Free>) {
        let mut cursor = telescope.cursor();
        let (mut types, mut binders) = (Vec::new(), Vec::new());
        while let Some(Entry { domain, .. }) = cursor.entry() {
            let binder = cursor.advance_fresh(|hint| self.driver.fresh(hint));
            self.declared.insert(binder, domain.clone());
            types.push(domain);
            binders.push(binder);
        }

        (types, binders)
    }
}
