//! What a size is kept of: a datum's, and a proof's by the name of what it proves.
//!
//! **A datum is as large as the data in it, a proof in it counting nothing. A proof is below another only where a case hands it out at a type that names a proposition, or a function that answers one, and it counts only where a call hands it to a parameter a member writes at that same proposition.**
//!
//! **Why.** Two propositions that imply one another may be one ([Nothing tells two equivalent propositions apart](../../../documentation/design/theory/nothing-tells-two-equivalent-propositions-apart.md)), so what a proof is made of is no fact of what it proves: a proof of `Wrap(Y)` holds one of `Y`, and `Y` may be `Wrap(Y)`. What is counted is the least number of steps a proof takes through the propositions that declarations name, which is one number whatever a parameter stands for. A step to a variable is not counted, and a proof cast to another proposition has left the count, so a proof is asked for its name wherever it is taken apart and wherever it is handed on.
//!
//! **A datum keeps its size through any cast.** No proposition stands where a `Type` is wanted, so what a parameter for a datum is handed is one, and no proof in it moves its size.

use {
    super::{Part, codomain},
    crate::{Driver, Reducts, forceable, relevance},
    curios_common::recurse,
    curios_core::{
        Advance, Apply, Atom, Bound, Build, Entry, Free, FuncType, Global, InductType, Instance,
        Match, Probe, Quality, Sort, StructType, Subterm, Telescope, Term, TupleType,
    },
    std::collections::HashMap,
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

/// Each of `names` that stands for a proof of a family applied, or for a function that answers one, with its measure.
pub(super) fn proofs(
    names: &[Free],
    measures: &[Measure],
) -> impl Iterator<Item = (Free, Measure)> {
    names
        .iter()
        .copied()
        .zip(measures.iter().cloned())
        .filter(|(_, measure)| matches!(measure, Measure::Proof(_) | Measure::Proofs(_)))
}

/// What each parameter of each of `parts` is measured by.
///
/// A held or a stored part keeps no type of its own parameters, and each is taken for a datum's here: such a part only hands it on, to a member's parameter or to a definition that states how it applies its own, and it is measured there.
pub(super) fn part_measures<D: Driver>(
    driver: &mut D,
    parts: &[Part],
) -> Result<Vec<Vec<Measure>>, D::Error> {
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
pub(super) fn payload_measures<D: Driver>(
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

    /// [`Reader::measure`] for a type not read yet. It is reduced as an argument is for its size, no recursion opened ([`Driver::reduce_graded`]), so what a type counts to is never worked out to measure a value of it.
    fn measure_read(&mut self, type_: &Term) -> Result<Measure, D::Error> {
        let reduced = match forceable(type_) {
            true => self
                .driver
                .reduce_graded(type_, &mut self.reducts)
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
