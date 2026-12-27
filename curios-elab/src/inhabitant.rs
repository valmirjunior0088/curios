//! The inhabitant of a member of a recursion not shown to end: a value of what the member answers, found here and written beside it, which the certifier types ([A recursion not shown to end answers a type that has a value](../../documentation/design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)).
//!
//! **A search, and nothing rests on it.** What it finds is elaborated whole at the member's type, as written code is, and typed again by the certifier; one that falls short refuses a program and admits none.
//!
//! **It runs before the declaration's levels close, while the members are locals**, so a value that fits only where one level is no higher than another states that of the declaration, as an arm of the member answering it does. What the type's formers build is tried before what the scope gives, so a level is tied to a parameter's only where nothing else is a value.

use {
    crate::{
        Context, Entailed, Error, Expectation, Mode, Outcome, Trivial, convert_outcome, elaborate,
        entail, is_prop, reduce_with, subsume_outcome, trivially_inhabited, zonk_solved_term_metas,
    },
    curios_common::{Plicity, recurse},
    curios_core::{
        Bound, Build, Cost, Entry, Exhaustion, Free, FuncType, Global, InductType, Intrinsic, Nat,
        Quality, ReduceError, StructType, Subterm, Telescope, Term, TupleType,
    },
    curios_num::{Binary, Floating},
    curios_surface::embed,
    std::collections::HashMap,
};

/// The inhabitant of a member at `type_`: a function literal over the carriers of effects its value rests on, elaborated, holding no hole. `None` where none is found. It names none of `barred`, the member's own local and those of the members after it, which have no value yet.
pub fn inhabitant(
    context: &mut Context,
    barred: &[Free],
    type_: &Term,
) -> Result<Option<Term>, Error> {
    let mut search = Search {
        barred,
        opened: Vec::new(),
        carriers: Vec::new(),
        entered: Vec::new(),
        applying: Vec::new(),
        made: HashMap::new(),
    };
    let Some(value) = search.value(context, type_)? else {
        return Ok(None);
    };
    let carriers = search.carriers;

    fitted(
        context,
        &Term::func_marked(carriers.clone(), value),
        &Term::func_type_marked(carriers, type_.clone()),
    )
}

/// `candidate` elaborated at `type_` as written code is, what that solves kept; `None`, and all of it undone, where it is refused or a hole of it stands open.
fn fitted(context: &mut Context, candidate: &Term, type_: &Term) -> Result<Option<Term>, Error> {
    let candidate = embed(&zonk_solved_term_metas(context, candidate));

    kept_where_found(context, |context| {
        let elaborated = context.with_oracle(|context| {
            elaborate(
                context,
                &candidate,
                Mode::Check(Expectation::own(type_.clone())),
            )
        });
        match elaborated {
            Ok((value, _)) => {
                let value = zonk_solved_term_metas(context, &value);
                Ok((!value.has_metavar()).then_some(value))
            }
            Err(refusal) if refusal.is_exhausted() => Err(refusal),
            Err(_) => Ok(None),
        }
    })
}

/// What `find` finds, with what finding it solved: all of that undone where it finds nothing or is refused.
fn kept_where_found<T>(
    context: &mut Context,
    find: impl FnOnce(&mut Context) -> Result<Option<T>, Error>,
) -> Result<Option<T>, Error> {
    let mark = context.solution_mark();
    let found = find(context);
    if !matches!(found, Ok(Some(_))) {
        context.rollback_solutions(mark);
    }
    context.end_solutions(mark);

    found
}

struct Search<'b> {
    /// The members no value names.
    barred: &'b [Free],
    /// The parameters of the functions being built, outermost first, each at its type: what the scope gives.
    opened: Vec<(Plicity, Free, Term)>,
    /// Each carrier of an effect a value rests on, as the local standing for it at its type.
    carriers: Vec<(Plicity, Free, Term)>,
    /// The families and structures being built, each by its name and the instance asked, entered where [`enters`] lets it be.
    entered: Vec<(Global, Term)>,
    /// The parameters being applied, each set aside while its arguments are built.
    applying: Vec<Free>,
    /// The value made of each type asked so far, those that name a parameter since left dropped as it is.
    made: HashMap<Term, Term>,
}

/// A step from a parameter to a part of what it holds.
enum Step {
    Component(usize),
    Field(Global, usize),
    /// Applied over the function type's telescope, a hole for each argument, which the comparison with the type asked may have solved.
    Applied(Telescope<Term>, Vec<Term>),
}

impl Search<'_> {
    /// Whether `term` names a member no value may.
    fn is_barred(&self, term: &Term) -> bool {
        self.barred.iter().any(|name| term.mentions_free(name))
    }

    /// A value of `type_`: for a proposition the prover's, then one its formers build, then one the scope gives.
    fn value(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        recurse(|| {
            if let Some(made) = self.made(context, type_)? {
                return Ok(Some(made));
            }
            let reduced = reduce_with(context, type_)?;

            self.given(context, &reduced)
        })
    }

    /// A value of `type_` the scope is not asked for: for a proposition the prover's, and otherwise one its formers build.
    ///
    /// **One is made once for each type.** A structure that holds another twice would otherwise build it twice at each level, and one of sixty levels more often than any budget allows; the value is one term, held at both places, so what is built grows with the types and not with the paths through them.
    fn made(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        if let Some(made) = self.made.get(type_) {
            return Ok(Some(made.clone()));
        }
        step(context, type_)?;
        let reduced = reduce_with(context, type_)?;
        let proof = match is_prop(context, &reduced)? {
            true => self.proof(context, type_)?,
            false => None,
        };
        let made = match proof {
            Some(proof) => Some(proof),
            None => self.built(context, &reduced)?,
        };
        if let Some(made) = &made
            && !type_.has_metavar()
        {
            let made = zonk_solved_term_metas(context, made);
            if !made.has_metavar() {
                self.made.insert(type_.clone(), made);
            }
        }

        Ok(made)
    }

    /// The proof an omitted one of `type_` would be filled with.
    fn proof(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        kept_where_found(context, |context| {
            let proof = match trivially_inhabited(context, type_)? {
                Trivial::Proof(proof) => proof,
                Trivial::Reduct(reduced) => match entail(context, type_, &reduced)? {
                    Entailed::Proved(proof) => proof,
                    Entailed::Refused(_) => return Ok(None),
                },
            };
            let proof = zonk_solved_term_metas(context, &proof);

            Ok((!self.is_barred(&proof)).then_some(proof))
        })
    }

    /// A value of `type_`, reduced, built from its formers.
    fn built(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        match &**type_ {
            Subterm::Intrinsic(carrier) => {
                let literal = match carrier {
                    Intrinsic::BoolType => Intrinsic::Bool(false),
                    Intrinsic::NatType => Intrinsic::Nat(Nat::new(0usize)),
                    Intrinsic::ByteType => Intrinsic::Byte(0),
                    Intrinsic::IntType => Intrinsic::Int(0.into()),
                    Intrinsic::FltType => Intrinsic::Flt(Floating::zero(false)),
                    Intrinsic::BytesType => Intrinsic::Bytes(Binary::empty()),
                    Intrinsic::ListType(element) => Intrinsic::List {
                        element: element.clone(),
                        items: Vec::new().into(),
                    },
                    Intrinsic::IoType(_)
                    | Intrinsic::BoxType(_)
                    | Intrinsic::LatchType
                    | Intrinsic::HandleType => return Ok(Some(self.carrier(context, type_))),
                    // An operation standing unreduced, a type among them, is no former.
                    _ => return Ok(None),
                };

                Ok(Some(Term::intrinsic(literal)))
            }
            // `{}` is data, so a value of `Type` alone: one at a sort the declaration leaves to its caller has none at `Prop`.
            Subterm::Sort(sort) if matches!(sort.quality, Quality::Type) => {
                Ok(Some(Term::tuple_type_unit()))
            }
            Subterm::FuncType(FuncType { telescope }) => self.function(context, telescope),
            Subterm::TupleType(TupleType { telescope }) => {
                Ok(self.entries(context, telescope, None)?.map(Term::tuple))
            }
            Subterm::InductType(family) => self.entering(family.name, type_, |search| {
                search.constructed(context, family, type_)
            }),
            Subterm::StructType(record) => {
                let fields = fields_of(context, record)?;
                let built = self.entering(record.name, type_, |search| {
                    search.entries(context, &fields, None)
                })?;

                Ok(built.map(|fields| {
                    Term::struct_at(
                        record.name,
                        record.universes.clone(),
                        record.params.clone(),
                        fields,
                    )
                }))
            }
            _ => Ok(None),
        }
    }

    /// A lambda over `telescope`, its parameters given while what it answers is built.
    fn function(
        &mut self,
        context: &mut Context,
        telescope: &Telescope<Term>,
    ) -> Result<Option<Term>, Error> {
        let around = self.opened.len();
        let answered = context.with_frame(|context| {
            let mut cursor = telescope.cursor();
            while let Some(Entry { mark, domain, .. }) = cursor.entry() {
                let binder = context.advance_assumed(&mut cursor, &domain);
                self.opened.push((mark, binder, domain));
            }
            let answer = cursor.body().expect("a cursor past every entry");

            let value = self.value(context, &answer)?;

            Ok::<_, Error>(value.map(|value| zonk_solved_term_metas(context, &value)))
        });
        let parameters = self.opened.split_off(around);
        self.made.retain(|_, made| {
            !parameters
                .iter()
                .any(|(_, binder, _)| made.mentions_free(binder))
        });

        Ok(answered?.map(|value| Term::func_marked(parameters, value)))
    }

    /// The local standing for `carrier`, an effect's, at the parameters opened around it: the one value taken without a term, as the certifier takes it.
    fn carrier(&mut self, context: &mut Context, carrier: &Term) -> Term {
        let name = context.fresh(None);
        let local = Term::free_var(&name);
        let (type_, value) = match self.opened.is_empty() {
            true => (carrier.clone(), local),
            false => (
                Term::func_type_marked(self.opened.clone(), carrier.clone()),
                Term::apply_marked(
                    local,
                    self.opened
                        .iter()
                        .map(|(mark, binder, _)| (*mark, Term::free_var(binder))),
                ),
            ),
        };
        self.carriers.push((Plicity::Explicit, name, type_));

        value
    }

    /// Build within `former` at `instance`, where it may be entered.
    fn entering<T>(
        &mut self,
        former: Global,
        instance: &Term,
        within: impl FnOnce(&mut Self) -> Result<Option<T>, Error>,
    ) -> Result<Option<T>, Error> {
        if !enters(&self.entered, former, instance) {
            return Ok(None);
        }
        self.entered.push((former, instance.clone()));
        let built = within(self);
        self.entered.pop();

        built
    }

    /// The first constructor of `family` that targets `type_`, the instance asked, and whose payload is built.
    fn constructed(
        &mut self,
        context: &mut Context,
        family: &InductType,
        type_: &Term,
    ) -> Result<Option<Term>, Error> {
        let tags = context
            .induct_decl(&family.name)
            .expect("a family a type names is declared")
            .constructor_order()
            .cloned()
            .collect::<Vec<_>>();
        for tag in tags {
            let payload = context
                .induct_facet(&family.name, &family.universes, |at| {
                    at.payload(&tag, &family.params)
                        .expect("a tag of the declaration's own order")
                })
                .expect("a family a type names is declared")
                .map_err(Error::from)?;
            let (holes, targets) = holes(context, &payload);
            let target = Term::induct_type_at(
                family.name,
                family.universes.clone(),
                family.params.clone(),
                targets,
            );
            let built = self.fitting(
                context,
                |context| compared(context, &Term::type_ground(), &target, type_),
                |search, context| search.entries(context, &payload, Some(&holes)),
            )?;
            if let Some(payload) = built {
                return Ok(Some(Term::variant_at(
                    family.name,
                    family.universes.clone(),
                    family.params.clone(),
                    tag,
                    payload,
                )));
            }
        }

        Ok(None)
    }

    /// What `build` builds where `compare` holds, which solves what of it the comparison settles. One that waits on a part not built yet, an index that applies one, is asked again at what was built, and what does not hold then is no value.
    fn fitting<T>(
        &mut self,
        context: &mut Context,
        compare: impl Fn(&mut Context) -> Result<Outcome, Error>,
        build: impl FnOnce(&mut Self, &mut Context) -> Result<Option<T>, Error>,
    ) -> Result<Option<T>, Error> {
        kept_where_found(context, |context| {
            let before = compare(context)?;
            if matches!(before, Outcome::Mismatch(_)) {
                return Ok(None);
            }
            let Some(built) = build(self, context)? else {
                return Ok(None);
            };
            let holds = matches!(before, Outcome::Converts)
                || matches!(compare(context)?, Outcome::Converts);

            Ok(holds.then_some(built))
        })
    }

    /// A value of each entry of `telescope`, each type read at the values before it. `holes` holds an unknown for each where a comparison was made over them: one it solved is that entry's value, and one it left open is solved to the value found.
    fn entries<B: Bound>(
        &mut self,
        context: &mut Context,
        telescope: &Telescope<B>,
        holes: Option<&[Term]>,
    ) -> Result<Option<Vec<Term>>, Error> {
        let mut values = Vec::new();
        let mut cursor = telescope.cursor();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            let hole = holes.map(|holes| zonk_solved_term_metas(context, &holes[values.len()]));
            let value = match hole {
                Some(solved) if !solved.has_metavar() => {
                    (!self.is_barred(&solved)).then_some(solved)
                }
                Some(open) => match self.value(context, &domain)? {
                    // One that rests on a carrier names a local the hole was not born under, and stands in the literal alone.
                    Some(value) if self.rests_on_a_carrier(&value) => Some(value),
                    Some(value) => matches!(
                        compared(context, &domain, &open, &value)?,
                        Outcome::Converts
                    )
                    .then_some(value),
                    None => None,
                },
                None => self.value(context, &domain)?,
            };
            let Some(value) = value else {
                return Ok(None);
            };
            cursor.advance(value.clone());
            values.push(value);
        }

        Ok(Some(values))
    }

    fn rests_on_a_carrier(&self, value: &Term) -> bool {
        self.carriers
            .iter()
            .any(|(_, name, _)| value.mentions_free(name))
    }

    /// A value of `type_`, reduced, the scope gives, the innermost parameter's first.
    fn given(&mut self, context: &mut Context, type_: &Term) -> Result<Option<Term>, Error> {
        for (_, name, own) in self.opened.clone().into_iter().rev() {
            if self.applying.contains(&name) {
                continue;
            }
            let part = Term::free_var(&name);
            let mut reached = Reached {
                root: name,
                opened: Vec::new(),
                path: Vec::new(),
            };
            if let Some(value) = self.part(context, &mut reached, part, &own, type_)? {
                return Ok(Some(value));
            }
        }

        Ok(None)
    }

    /// `part`, at `own`, where it is a value of `type_`, and otherwise the first of its fields, its components or its answers that is one.
    fn part(
        &mut self,
        context: &mut Context,
        reached: &mut Reached,
        part: Term,
        own: &Term,
        type_: &Term,
    ) -> Result<Option<Term>, Error> {
        recurse(|| {
            step(context, own)?;
            let itself = self.fitting(
                context,
                |context| {
                    subsume_outcome(context, own, type_, None, None)
                        .map_err(|error| spent_comparing(error, own, type_))
                },
                |search, context| search.along(context, reached),
            )?;
            if itself.is_some() {
                return Ok(itself);
            }

            let own = reduce_with(context, own)?;
            match &*own {
                Subterm::StructType(record) if enters(&reached.opened, record.name, &own) => {
                    let fields = fields_of(context, record)?;
                    reached.opened.push((record.name, own.clone()));
                    let found = self.within(context, reached, &fields, type_, |index| {
                        (
                            Step::Field(record.name, index),
                            Term::proj_struct(part.clone(), record.name, index),
                        )
                    });
                    reached.opened.pop();

                    found
                }
                Subterm::TupleType(TupleType { telescope }) => {
                    self.within(context, reached, telescope, type_, |index| {
                        (Step::Component(index), Term::proj(part.clone(), index))
                    })
                }
                Subterm::FuncType(FuncType { telescope }) => {
                    let (holes, answer) = holes(context, telescope);
                    let applied = Term::apply_marked(
                        part,
                        telescope.marks().into_iter().zip(holes.iter().cloned()),
                    );
                    reached.path.push(Step::Applied(telescope.clone(), holes));
                    let found = self.part(context, reached, applied, &answer, type_);
                    reached.path.pop();

                    found
                }
                _ => Ok(None),
            }
        })
    }

    /// [`Search::part`] over the entries of `fields`, `step` saying how each is read off the part that holds them.
    fn within<B: Bound>(
        &mut self,
        context: &mut Context,
        reached: &mut Reached,
        fields: &Telescope<B>,
        type_: &Term,
        step: impl Fn(usize) -> (Step, Term),
    ) -> Result<Option<Term>, Error> {
        let mut cursor = fields.cursor();
        let mut index = 0;
        while let Some(Entry { domain, .. }) = cursor.entry() {
            let (taken, held) = step(index);
            reached.path.push(taken);
            let found = self.part(context, reached, held.clone(), &domain, type_);
            reached.path.pop();
            if let Some(value) = found? {
                return Ok(Some(value));
            }
            cursor.advance(held);
            index += 1;
        }

        Ok(None)
    }

    /// The part `reached` stands at, each function on the way applied to a value of each parameter.
    fn along(&mut self, context: &mut Context, reached: &Reached) -> Result<Option<Term>, Error> {
        self.applying.push(reached.root);
        let mut part = Some(Term::free_var(&reached.root));
        for step in &reached.path {
            let Some(held) = part else { break };
            part = match step {
                Step::Component(index) => Some(Term::proj(held, *index)),
                Step::Field(record, index) => Some(Term::proj_struct(held, *record, *index)),
                Step::Applied(telescope, holes) => {
                    match self.entries(context, telescope, Some(holes)) {
                        Ok(arguments) => arguments.map(|arguments| {
                            Term::apply_marked(held, telescope.marks().into_iter().zip(arguments))
                        }),
                        Err(refusal) => {
                            self.applying.pop();
                            return Err(refusal);
                        }
                    }
                }
            };
        }
        self.applying.pop();

        Ok(part)
    }
}

/// Where a walk of what a parameter holds stands.
struct Reached {
    /// The parameter.
    root: Free,
    /// The structures opened on the way, as [`Search::entered`] holds those being built.
    opened: Vec<(Global, Term)>,
    /// The steps from the parameter to the part.
    path: Vec<Step>,
}

/// Charge the declaration one step of the search, taken at `type_`: reducing what it reads is charged by reduction, and a type that reduces to itself would be searched for nothing.
fn step(context: &Context, type_: &Term) -> Result<(), Error> {
    context.spend(Cost::STEP).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(type_.clone(), refusal)
        })
    })
}

/// The fields of `record`, a structure a type names, at its instance.
fn fields_of(context: &mut Context, record: &StructType) -> Result<Telescope<()>, Error> {
    context
        .struct_facet(&record.name, &record.universes, |at| {
            at.fields_at(&record.params)
        })
        .expect("a structure a type names is declared")
        .map_err(Error::from)
}

/// A hole for each entry of `telescope`, and what it ends in at them.
fn holes<B: Bound>(context: &mut Context, telescope: &Telescope<B>) -> (Vec<Term>, B) {
    let mut holes = Vec::new();
    let mut cursor = telescope.cursor();
    while let Some(Entry { domain, .. }) = cursor.entry() {
        let hole = context.fresh_hole_metavar(domain, None);
        holes.push(hole.clone());
        cursor.advance(hole);
    }

    (holes, cursor.body().expect("a cursor past every entry"))
}

/// What comparing `one` with `another` at `type_` tells, what it solves kept.
fn compared(
    context: &mut Context,
    type_: &Term,
    one: &Term,
    another: &Term,
) -> Result<Outcome, Error> {
    convert_outcome(context, type_, one, another)
        .map_err(|error| spent_comparing(error, one, another))
}

fn spent_comparing(error: ReduceError, one: &Term, another: &Term) -> Error {
    Error::from_reduce(error, |refusal| {
        Error::convert_exhausted(one.clone(), another.clone(), refusal)
    })
}

/// Whether `former` may be entered at `instance` inside the `entered` ones: anywhere where none of them is it, and otherwise at a proper part of the instance it was last entered at, so each former's instances shrink along a path of the search and the search ends. Met again at the same instance it is data that never ends, which has no value.
fn enters(entered: &[(Global, Term)], former: Global, instance: &Term) -> bool {
    entered
        .iter()
        .rev()
        .find(|(name, _)| *name == former)
        .is_none_or(|(_, outer)| outer != instance && outer.mentions_term(instance))
}
