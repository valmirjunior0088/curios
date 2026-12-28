//! What a size is kept of: a datum's, and a proof's by the name of what it proves.
//!
//! **A datum is as large as the data in it, a proof in it counting nothing. A proof is below another only where a case hands it out at a type that names a proposition, or a function that answers one, and it counts only where a call hands it to a parameter a member writes at that same proposition.**
//!
//! **Why.** Two propositions that imply one another may be one ([Nothing tells two equivalent propositions apart](../../../documentation/design/theory/nothing-tells-two-equivalent-propositions-apart.md)), so what a proof is made of is no fact of what it proves: a proof of `Wrap(Y)` holds one of `Y`, and `Y` may be `Wrap(Y)`. What is counted is the least number of steps a proof takes through the propositions that declarations name, which is one number whatever a parameter stands for. A step to a variable is not counted, and a proof cast to another proposition has left the count, so a proof is asked for its name wherever it is taken apart and wherever it is handed on.
//!
//! **A proof is asked for its name as it is written, whatever is put for it.** A function applied where it stands is typed as it is written: its body may take `q: X` apart as a proof of `Deep(n + 1)`, `X` equated with that, where `q` is applied to a proof of `Deep(n)`. So each parameter of such a function keeps a name, measured by the type it is written at over the names before it, and the argument is put for it only where a size is read.
//!
//! **A datum keeps its size through any cast.** No proposition stands where a `Type` is wanted, so what a parameter for a datum is handed is one, and no proof in it moves its size.

use {
    super::{Call, Part, codomain},
    crate::{Driver, Reducts, forceable, relevance},
    curios_common::recurse,
    curios_core::{
        Advance, Apply, Atom, Bound, Build, CallMatrix, Entry, Free, FuncType, Global, InductType,
        Instance, Match, Probe, Quality, Sort, StructType, Subterm, Telescope, Term, TupleType,
    },
    std::{collections::HashMap, rc::Rc},
};

/// What a value is measured by, read off its type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum Measure {
    /// A datum, by the data in it.
    Datum,
    /// A proof of a family applied, by the family.
    Proof(Global),
    /// A function that answers such a proof, which is measured where it is applied.
    Proofs(Global),
    /// Any other proof, and a value whose type does not say which of the two it is: by nothing.
    Nothing,
}

/// What a call keeps a size of, as one reading of a group's bodies knows it: each parameter of each part by the type it is written at, and each name a proof's size is kept of, told as the reading opens it. A name is minted once, so none is taken back.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Measures {
    parts: Rc<[Vec<Measure>]>,
    proofs: HashMap<Free, Measure>,
}

impl Measures {
    /// Those of `parts`, no name told yet.
    pub(super) fn of<D: Driver>(driver: &mut D, parts: &[Part]) -> Result<Self, D::Error> {
        Ok(Self::over(part_measures(driver, parts)?))
    }

    /// Those of parts whose parameters are measured by `parts`, no name told yet.
    pub(super) fn over(parts: Vec<Vec<Measure>>) -> Self {
        Self {
            parts: parts.into(),
            proofs: HashMap::new(),
        }
    }

    /// These, `params` standing for the parameters of `part`.
    pub(super) fn within(&self, part: usize, params: &[Free]) -> Self {
        let mut within = self.clone();
        for (position, param) in params.iter().enumerate() {
            within.bind(part, position, *param);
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
        let Measure::Proof(family) = &self.parts[part][position] else {
            return Ok(false);
        };
        let tags = driver
            .induct_decl(family)
            .map(|declaration| declaration.constructor_order().cloned().collect::<Vec<_>>())
            .unwrap_or_default();
        for tag in &tags {
            let payloads = payload_measures(driver, family, tag)?;
            if payloads
                .iter()
                .any(|payload| matches!(payload, Measure::Proof(_) | Measure::Proofs(_)))
            {
                return Ok(true);
            }
        }

        Ok(false)
    }

    /// `name` stands for the parameter of `part` at `position`.
    pub fn bind(&mut self, part: usize, position: usize, name: Free) {
        if let Some(measure) = self.parts[part].get(position).cloned() {
            self.keep(name, measure);
        }
    }

    /// Whether the case `tag` of `family`, which hands out `binders`, establishes a size: a datum's does, and a proof's where `scrutinee`, as it is written, is known to prove `family`, each of `binders` keeping one where the declaration names what it proves. The case of any other proof establishes none, of the proof or of what it hands out.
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
        if self.proves(scrutinee) != Some(*family) {
            return Ok(false);
        }
        for (binder, measure) in binders.iter().zip(payload_measures(driver, family, tag)?) {
            self.keep(*binder, measure);
        }

        Ok(true)
    }

    /// `binder`, a `let`'s, stands for `value`, which typing reads it as: a proof of what `value` proves.
    pub fn bind_value(&mut self, binder: Free, value: &Term) {
        if let Some(measure) = self.measured(value) {
            self.keep(binder, measure);
        }
    }

    /// `binder`, of a lambda applied on the spot, is written at `type_` and applied to `argument`.
    ///
    /// **The lambda is read as it is typed, whatever it is applied to.** An arm of its body may solve a binder's type by an equation with another proposition, so the binder keeps the size of a proof only where `type_`, over the names of the binders before it, says that it proves what `argument` is known to: `q: X`, applied to a proof of `Deep(n)`, is a proof of nothing with a name, though `X` is applied to `Deep(n)`.
    pub fn stand_for<D: Driver>(
        &mut self,
        driver: &mut D,
        binder: Free,
        type_: &Term,
        argument: &Term,
    ) -> Result<(), D::Error> {
        if let Some(measure) = self.measured(argument)
            && Reader::new(driver).measure(type_)? == measure
        {
            self.keep(binder, measure);
        }

        Ok(())
    }

    /// `call`, whose first columns grade `arguments`, as they are written, claiming only what a size is kept of: a datum at a parameter for one, against what its caller holds as one, and a proof at a parameter of the family it is known to prove, against a proof.
    pub fn kept(&self, call: Call, arguments: &[Term]) -> Call {
        let (holds, takes) = (&self.parts[call.caller], &self.parts[call.callee]);
        let matrix = call
            .matrix
            .retained(|row, column| match (&holds[row], &takes[column]) {
                (Measure::Datum, Measure::Datum) => true,
                (Measure::Proof(_), Measure::Proof(family)) => arguments
                    .get(column)
                    .is_some_and(|argument| self.proves(argument) == Some(*family)),
                _ => false,
            });

        Call { matrix, ..call }
    }

    /// `matrix`, graded against the parameters of `part`, claiming only what stands against a datum.
    pub(super) fn against_data(&self, part: usize, matrix: CallMatrix) -> CallMatrix {
        let holds = &self.parts[part];

        matrix.retained(|row, _| holds[row] == Measure::Datum)
    }

    /// The family `term` is known to prove as it is written: a name's, or what applying a named function answers. A proof written any other way has left the count, one read out of a record, built again or answered by a definition among them.
    fn proves(&self, term: &Term) -> Option<Global> {
        match self.measured(term)? {
            Measure::Proof(family) => Some(family),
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
                match self.proofs.get(var.as_free()?)? {
                    Measure::Proofs(family) => Some(Measure::Proof(*family)),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// Keep a size of what `name` stands for, where `measure` is a proof's or a function's that answers one.
    fn keep(&mut self, name: Free, measure: Measure) {
        if matches!(measure, Measure::Proof(_) | Measure::Proofs(_)) {
            self.proofs.insert(name, measure);
        }
    }
}

/// What each parameter of each of `parts` is measured by.
///
/// A held or a stored part keeps no type of its own parameters, and each is taken for a datum's here: such a part only hands it on, to a member's parameter or to a definition that states how it applies its own, and it is measured there.
fn part_measures<D: Driver>(driver: &mut D, parts: &[Part]) -> Result<Vec<Vec<Measure>>, D::Error> {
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
        measured.push(measures);
    }

    Ok(measured)
}

/// What each payload of the case `tag` of `family` is measured by, as the declaration writes it: over parameters of its own, so a payload at one is measured by nothing, whatever stands for it where the case is met.
fn payload_measures<D: Driver>(
    driver: &mut D,
    family: &Global,
    tag: &Atom,
) -> Result<Vec<Measure>, D::Error> {
    let Some(declaration) = driver.induct_decl(family).cloned() else {
        return Ok(Vec::new());
    };
    let Some(case) = declaration.constructor(tag) else {
        return Ok(Vec::new());
    };
    let mut reader = Reader::new(driver);
    let (_, params) = reader.opened(declaration.arity());
    let (types, _) = reader.opened(&case.open(&params));

    types.iter().map(|type_| reader.measure(type_)).collect()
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
                Some(false) => Measure::Proof(*name),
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
                let (_, binders) = self.opened(telescope);
                let answer = telescope.open(&binders.iter().collect::<Vec<_>>());
                match self.measure(&answer)? {
                    Measure::Datum => Measure::Datum,
                    Measure::Proof(family) => Measure::Proofs(family),
                    Measure::Proofs(_) | Measure::Nothing => Measure::Nothing,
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
    fn opened<B: Bound>(&mut self, telescope: &Telescope<B>) -> (Vec<Term>, Vec<Term>) {
        let mut cursor = telescope.cursor();
        let (mut types, mut binders) = (Vec::new(), Vec::new());
        while let Some(Entry { domain, .. }) = cursor.entry() {
            let binder = cursor.advance_fresh(|hint| self.driver.fresh(hint));
            self.declared.insert(binder, domain.clone());
            types.push(domain);
            binders.push(Term::free_var(&binder));
        }

        (types, binders)
    }
}
