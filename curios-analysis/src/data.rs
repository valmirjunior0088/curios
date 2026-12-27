//! Whether a value of a type holds no type: what makes a value a datum, which strict positivity reads past.
//!
//! A type is data where its weak-head form is an intrinsic carrier whose element types are data, a tuple or function type whose parts are data, or an occurrence of a family outside the declarations analysed whose every payload, read at the arguments the occurrence gives, is data — never a sort and never a variable. No part of a value of such a type is a type, and no Curios term computes on a type, so a value standing where data is expected is one value at every instance of the declaration's type parameters, which is why a type parameter inside one is no occurrence ([`crate::positivity_vectors`]).
//!
//! A family's answer is computed once an analysis, as the parameters that must be data for its payloads to be: a payload naming no parameter is data or not whatever the arguments, and one naming a parameter as a type asks that parameter's argument. It is the least such answer, climbed to from needing none ([`crate::Climbs`]): a family met again while it is being classified is read at the estimate so far, and the reading is taken again until it finds nothing more. `Mix(T) | base(x: T) | step(y: Mix(Type))` needs its `T` at the first reading, and at the second finds a `Type` where it needs data, so it is data at no argument.
//!
//! **The least answer is enough, and is one whichever family is asked first.** A value is finite, so whatever stands inside one stands at some depth of it, and an answer the reading adds nothing to covers every depth: each payload of a value is data under what the family it belongs to needs, and so is each payload of that. Families that hold one another are climbed one inside the other, which comes to the least fixpoint of them together.

use {
    crate::{Climbing, Climbs, Declarations, Driver, binders, climb, forceable, labelled},
    curios_common::{Keyed, recurse},
    curios_core::{
        Advance, Build, Entry, Free, FuncType, Global, InductType, Intrinsic, StructType, Subterm,
        Term, TupleType,
    },
    std::{collections::BTreeSet, mem},
};

/// What a type needs of the variables standing for a family's parameters to be data: nothing it can have, or each of a set of them to be data.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Need {
    Never,
    Given(BTreeSet<usize>),
}

impl Need {
    fn join(self, other: Need) -> Need {
        match (self, other) {
            (Need::Given(mut left), Need::Given(right)) => {
                left.extend(right);
                Need::Given(left)
            }
            _ => Need::Never,
        }
    }
}

/// The classification one analysis keeps: the declarations it analyses, none of which is data, and what each family it has classified needs, by the position of the parameter.
pub struct Data<'d> {
    declarations: Declarations<'d>,
    families: Climbs<Global, Need>,
}

impl<'d> Data<'d> {
    /// The classification of an analysis of `declarations`, nothing computed yet.
    pub fn new(declarations: Declarations<'d>) -> Self {
        Self {
            declarations,
            families: Climbs::default(),
        }
    }

    /// The declarations the analysis this classification is part of analyses.
    pub fn declarations(&self) -> Declarations<'d> {
        self.declarations
    }

    /// Whether `type_` is data. A reduction the driver refuses answers no, and is kept in `refused` for the analysis to report.
    pub fn is_data<D: Driver>(
        &mut self,
        driver: &mut D,
        type_: &Term,
        refused: &mut Option<D::Error>,
    ) -> bool {
        let mut reading = Reading {
            driver,
            data: self,
            placeholders: Vec::new(),
            refused,
        };
        reading.need(type_) == Need::Given(BTreeSet::new())
    }
}

/// One question put to the classification: the variables standing for the parameters of the family being classified, by position.
struct Reading<'a, 'd, D: Driver> {
    driver: &'a mut D,
    data: &'a mut Data<'d>,
    placeholders: Vec<Free>,
    refused: &'a mut Option<D::Error>,
}

impl<D: Driver> Climbing for Reading<'_, '_, D> {
    type Key = Global;
    type Found = Need;

    fn climbs(&mut self) -> &mut Climbs<Global, Need> {
        &mut self.data.families
    }
}

impl<D: Driver> Reading<'_, '_, D> {
    /// What `type_` needs, with room to recurse: a type nests as deep as its reader wrote it.
    fn need(&mut self, type_: &Term) -> Need {
        recurse(|| self.need_within(type_))
    }

    /// [`Reading::need`], one level of it.
    fn need_within(&mut self, type_: &Term) -> Need {
        let type_ = match forceable(type_) {
            false => type_.clone(),
            true => match self.driver.force(type_) {
                Ok(reduced) => reduced,
                Err(error) => {
                    self.refused.get_or_insert(error);
                    return Need::Never;
                }
            },
        };

        match &*type_ {
            Subterm::Var(var) => match var
                .as_free()
                .and_then(|free| self.placeholders.iter().position(|held| held == free))
            {
                Some(position) => Need::Given(BTreeSet::from([position])),
                None => Need::Never,
            },
            // A carrier whose values hold no type is data whatever is asked of it ([`Intrinsic::values_carrier`]); a list holds its elements, and a handle, a latch, a box and a description of an effect, which no operation of the algebra is over, are read here.
            Subterm::Intrinsic(intrinsic) => match (intrinsic.values_carrier(), intrinsic) {
                (Some(carrier), _) if !carrier.holds_types() => Need::Given(BTreeSet::new()),
                (_, Intrinsic::HandleType | Intrinsic::LatchType) => Need::Given(BTreeSet::new()),
                (
                    _,
                    Intrinsic::ListType(element)
                    | Intrinsic::IoType(element)
                    | Intrinsic::BoxType(element),
                ) => self.need(element),
                _ => Need::Never,
            },
            Subterm::FuncType(FuncType { telescope, .. }) => {
                let mut need = Need::Given(BTreeSet::new());
                let mut cursor = telescope.cursor();
                while let Some(Entry { domain, .. }) = cursor.entry() {
                    need = need.join(self.need(&domain));
                    cursor.advance_fresh(|hint| self.driver.fresh(hint));
                }
                let codomain = cursor.body().expect("a cursor past every entry");
                need.join(self.need(&codomain))
            }
            Subterm::TupleType(TupleType { telescope }) => {
                let mut need = Need::Given(BTreeSet::new());
                let mut cursor = telescope.cursor();
                while let Some(Entry { domain: field, .. }) = cursor.entry() {
                    need = need.join(self.need(&field));
                    cursor.advance_fresh(|hint| self.driver.fresh(hint));
                }
                need
            }
            Subterm::InductType(InductType { name, params, .. })
            | Subterm::StructType(StructType { name, params, .. }) => {
                let Need::Given(required) = self.family(name) else {
                    return Need::Never;
                };
                required
                    .iter()
                    .fold(
                        Need::Given(BTreeSet::new()),
                        |need, position| match params.get(*position) {
                            Some(argument) => need.join(self.need(argument)),
                            None => Need::Never,
                        },
                    )
            }
            _ => Need::Never,
        }
    }

    /// What `name` needs of its parameters: a family of the declarations analysed can have none of it, being what the analysis is deciding.
    fn family(&mut self, name: &Global) -> Need {
        let declarations = self.data.declarations;
        if declarations.induct(name).is_some() || declarations.struct_(name).is_some() {
            return Need::Never;
        }
        let key = Keyed::new(*name);
        if let Some(need) = self.data.families.known(&key) {
            return need;
        }

        let (arity, payloads) = match (self.driver.induct_decl(name), self.driver.struct_decl(name))
        {
            (Some(declaration), _) => {
                let declaration = declaration.clone();
                let params = binders(self.driver, declaration.arity());
                let arguments = params.iter().map(Term::free_var).collect::<Vec<_>>();
                let mut payloads = Vec::new();
                for (_, constructor) in declaration.constructors() {
                    let payload = constructor.open(&arguments);
                    payloads.extend(
                        labelled(self.driver, &payload)
                            .into_iter()
                            .map(|(_, type_)| type_),
                    );
                }
                (params, payloads)
            }
            (None, Some(declaration)) => {
                let declaration = declaration.clone();
                let params = binders(self.driver, &declaration.arity);
                let arguments = params.iter().map(Term::free_var).collect::<Vec<_>>();
                let payloads = labelled(self.driver, &declaration.fields_at(&arguments))
                    .into_iter()
                    .map(|(_, type_)| type_)
                    .collect();
                (params, payloads)
            }
            (None, None) => return Need::Never,
        };

        climb(
            self,
            key,
            Need::Given(BTreeSet::new()),
            |reading, estimate| {
                let outer = mem::replace(&mut reading.placeholders, arity.clone());
                let need = payloads.iter().fold(estimate.clone(), |need, payload| {
                    need.join(reading.need(payload))
                });
                reading.placeholders = outer;

                need
            },
        )
    }
}
