//! The type of a finished term, read off it rather than judged.
//!
//! Erasure is directed by types. The walk carries the type each expression was checked against, and an elimination's head has none to carry: a call's callee, a projection's record, a match's scrutinee. Its type is read here — from what a name was assumed at, by opening a head's telescope at the arguments an application supplies, from the field a projection selects, from what a constructor or a literal states of itself.
//!
//! Nothing is checked. The term is certified, and judging it again would run the certifier's rules over what they already accepted. Every rule here is the type half of the certifier's, with the checks left where they were made, and what it asks of a name, a neutral or a type's head it asks of the certifier that accepted the term ([`inferred`], [`reduced`]).
//!
//! **A term's type is read once per item, and once per arm.** A chain of eliminations asks for the type of each prefix of itself — the call for its callee's, the callee for its own head's — so an answer is kept ([`Readings`](super::Readings)) rather than read again at every level above it. A name is minted once and assumed at one type, so what is kept about a term holds wherever the term stands, but in an arm: there the certifier binds a variable the case solves to its value and reads every type by value, so an arm is read with nothing kept from outside it and keeps nothing past it (`Eraser::in_arm`). A type kept across two arms would read one arm's family in the other, which shares its tags and widths and is not the row its value was built at (`curios`'s `tests::codegen::specialize`).

use {
    super::{Eraser, function_type},
    crate::{
        Error, advance_assumed, erased, inferred, is_proof, reduced, registered_family,
        registered_record,
    },
    curios_cert::Reader,
    curios_common::recurse,
    curios_core::{Bound, Build},
    curios_tracing::profile,
    std::rc::Rc,
};

impl Eraser<'_> {
    /// Whether a value of type `type_` carries nothing at run time: a type, a proof, or a function that ultimately answers one, read past its parameters, each opened as a binder, to the half the certifier classifies its end in. The empty tuple is none of them, so `{}`, `{ .., {} }` and `X -> {}` are kept.
    ///
    /// **One reading's answer.** A domain that is a variable here is a type where the variable is instantiated at a universe, so a `false` says only that this reading keeps the value, and decides what a slot holds, never whether the slot is there; a `true` holds at every instantiation, since a sort, a proposition and a function into one stay what they are under any substitution.
    ///
    /// **Read once a telescope.** The answer is the end's, so a function type and every codomain its walk passes on the way to its end have the one answer, and each is filed with it beside the item's types ([`Readings`](super::Readings)): a curried chain applied in turn asks it of each partial application's type, the arrows that remain, which its first reading has filed.
    pub fn is_erasable(
        &mut self,
        context: &mut Reader,
        type_: &curios_core::Term,
    ) -> Result<bool, Error> {
        if let Some(&known) = self.readings.erasable.get(type_) {
            return Ok(known);
        }
        // Past the memo, so the span counts the readings it did not answer.
        profile!("erase::is_erasable");

        let mut passed = Vec::new();
        let erasable = context.scoped(|context| -> Result<bool, Error> {
            let mut type_ = type_.clone();
            loop {
                let function = match &*type_ {
                    // A function type's half is its end's, whatever its parameters are at. Asked of it whole, the question would read the sort of each parameter's type.
                    curios_core::Subterm::FuncType(function) => Some(function.clone()),
                    _ => {
                        // Where no run comes, a value is kept as one of any other type is.
                        let Some(half) = erased(context, &type_)? else {
                            return Ok(false);
                        };
                        if half.is_some() {
                            passed.push(type_);
                            return Ok(true);
                        }
                        function_type(context, &type_)?
                    }
                };
                passed.push(type_);
                let Some(curios_core::FuncType { telescope }) = function else {
                    return Ok(false);
                };
                let mut cursor = telescope.cursor();
                while let Some(curios_core::Entry { domain, .. }) = cursor.entry() {
                    advance_assumed(context, &mut cursor, &domain);
                }
                type_ = cursor.body().expect("a cursor past every entry");
                if let Some(&known) = self.readings.erasable.get(&type_) {
                    return Ok(known);
                }
            }
        })?;
        for type_ in passed {
            self.readings.erasable.insert(type_, erasable);
        }

        Ok(erasable)
    }

    /// The mask of a tuple at `type_`, a tuple type at its head: a flag for each member, `true` where the member is a proof and a value of the type has no field for it, as a structure's row says it of the fields its declaration drops ([`ProductRow`](crate::ProductRow)). Construction, projection and the shape a value states are read by this one answer.
    ///
    /// A member that is a type is kept, where a declaration drops one: it is a variable where another site reads the tuple, so a mask that dropped it would be a reading's and not the type's ([`is_proof`]).
    ///
    /// **Read once a type**, beside the item's other readings, so taking a tuple of many members apart asks after each member once and not at each projection. In an arm it is read again, as every type is: an equation in force there may state the sort of a member that has none outside it, and another arm's another sort of the same member.
    pub fn tuple_mask(
        &mut self,
        context: &mut Reader,
        type_: &curios_core::Term,
    ) -> Result<Rc<[bool]>, Error> {
        if let Some(known) = self.readings.masks.get(type_) {
            return Ok(known.clone());
        }
        // Past the memo, so the span counts the readings it did not answer.
        profile!("erase::tuple_mask");

        let curios_core::Subterm::TupleType(curios_core::TupleType { telescope }) = &**type_ else {
            unreachable!("erase: the mask of a type that is no tuple's")
        };
        let mask = context.scoped(|context| -> Result<Rc<[bool]>, Error> {
            let mut mask = Vec::with_capacity(telescope.len());
            let mut cursor = telescope.cursor();
            while let Some(curios_core::Entry { domain, .. }) = cursor.entry() {
                mask.push(is_proof(context, &domain)?);
                advance_assumed(context, &mut cursor, &domain);
            }

            Ok(mask.into())
        })?;
        self.readings.masks.insert(type_.clone(), mask.clone());

        Ok(mask)
    }

    /// The type `term` has, read at most once for the item being erased.
    pub fn type_of(
        &mut self,
        context: &mut Reader,
        term: &curios_core::Term,
    ) -> Result<curios_core::Term, Error> {
        if let Some(known) = self.readings.types.get(term) {
            return Ok(known.clone());
        }
        // Past the memo, so the span counts the readings it did not answer.
        profile!("erase::type_of");

        let type_ = recurse(|| self.read_type(context, term))?;
        self.readings.types.insert(term.clone(), type_.clone());

        Ok(type_)
    }

    /// One reading. A step is charged for each, as the certifier charges its typing walk, so the budget bounds this one too.
    fn read_type(
        &mut self,
        context: &mut Reader,
        term: &curios_core::Term,
    ) -> Result<curios_core::Term, Error> {
        context
            .spend(curios_core::Cost::STEP)
            .map_err(|refusal| Error::reducing(term, refusal))?;

        match &**term {
            curios_core::Subterm::Apply(apply) => {
                let head_type = self.type_of(context, &apply.head)?;
                let reduced = reduced(context, &head_type)?;
                let curios_core::Subterm::FuncType(curios_core::FuncType { telescope, .. }) =
                    &*reduced
                else {
                    unreachable!("erase: applied a non-function");
                };
                let arguments = apply.params().collect::<Vec<_>>();
                assert_eq!(
                    arguments.len(),
                    telescope.len(),
                    "erase: application arity disagrees with the function type",
                );

                Ok(telescope.open(&arguments))
            }
            // Erasure runs on an elaborated term, whose every projection is a slot: the field says how the fields before it are read.
            curios_core::Subterm::Proj(curios_core::Proj { head, field }) => {
                let head_type = self.type_of(context, head)?;
                let field_type = match &*reduced(context, &head_type)? {
                    curios_core::Subterm::TupleType(curios_core::TupleType { telescope }) => {
                        telescope.field_type_from(head, field)
                    }
                    curios_core::Subterm::StructType(curios_core::StructType {
                        name,
                        universes,
                        params,
                    }) => registered_record(context, name)
                        .at(universes)
                        .field_type(params, head, field)?,
                    _ => unreachable!("erase: projected a non-tuple/struct"),
                };

                Ok(field_type.expect("erase: projection out of range"))
            }
            // The Π over the lambda's own telescope, its codomain the body's type under those binders.
            curios_core::Subterm::Func(func) => self.lambda_type(context, func),
            // The Σ over the components' types: non-dependent, as a tuple no type was stated for is.
            curios_core::Subterm::Tuple(curios_core::Tuple { fields, .. }) => {
                let mut entries = Vec::with_capacity(fields.len());
                for field in fields {
                    entries.push((context.fresh(None), self.type_of(context, field)?));
                }

                Ok(curios_core::Term::tuple_type(entries))
            }
            curios_core::Subterm::Struct(value) => {
                Ok(curios_core::Subterm::StructType(curios_core::StructType {
                    name: value.name,
                    universes: value.universes.clone(),
                    params: value.params.clone(),
                })
                .into())
            }
            // The family at the value's parameters and at the index targets its constructor's signature ends in.
            curios_core::Subterm::Variant(curios_core::Variant {
                name,
                universes,
                params,
                tag,
                payload,
            }) => {
                let indices = registered_family(context, name)
                    .at(universes)
                    .constructor(tag)
                    .expect("erase: constructor instantiates at its inductive's parameters")?
                    .open(params)
                    .open(&payload.iter().collect::<Vec<_>>());

                Ok(curios_core::Subterm::InductType(curios_core::InductType {
                    name: *name,
                    universes: universes.clone(),
                    params: params.clone(),
                    indices,
                })
                .into())
            }
            // An elimination's type is its goal.
            curios_core::Subterm::Match(curios_core::Match { goal, .. }) => Ok(goal.clone()),
            // Each binding substituted away, which is the rule reduction uses, so the type names nothing the `let` bound.
            curios_core::Subterm::Let(block) => {
                let (bindings, tail) = (block.bindings(), block.tail());
                let mut values = Vec::<curios_core::Term>::with_capacity(bindings.len());
                for binding in bindings {
                    let value = binding
                        .value()
                        .instantiate(&values.iter().collect::<Vec<_>>());
                    values.push(value);
                }

                self.type_of(context, &tail.open(&values.iter().collect::<Vec<_>>()))
            }
            curios_core::Subterm::Intrinsic(intrinsic) => match intrinsic.signature().produced {
                curios_core::Produced::Fixed(type_) => Ok(type_),
                curios_core::Produced::Sort => inferred(context, term),
            },
            curios_core::Subterm::Sort(_)
            | curios_core::Subterm::FuncType(_)
            | curios_core::Subterm::TupleType(_)
            | curios_core::Subterm::InductType(_)
            | curios_core::Subterm::StructType(_) => inferred(context, term),
            // A name, or a declaration at an instance: what it was assumed or defined at, as the certifier reads it.
            curios_core::Subterm::Var(_) | curios_core::Subterm::Instance(_) => {
                inferred(context, term)
            }
            curios_core::Subterm::Metavar(_) => {
                unreachable!("metavariable survived zonking into erasure")
            }
        }
    }

    fn lambda_type(
        &mut self,
        context: &mut Reader,
        func: &curios_core::Func,
    ) -> Result<curios_core::Term, Error> {
        context.scoped(|context| {
            let mut domains = Vec::with_capacity(func.telescope.len());
            let mut cursor = func.telescope.cursor();
            while let Some(curios_core::Entry { domain, .. }) = cursor.entry() {
                let name = advance_assumed(context, &mut cursor, &domain);
                domains.push((name, domain));
            }
            let body = cursor.body().expect("a cursor past every entry");
            let output = self.type_of(context, &body)?;

            Ok(curios_core::Term::func_type_marked(
                func.plicities()
                    .iter()
                    .zip(domains)
                    .map(|(&plicity, (name, domain))| (plicity, name, domain)),
                output,
            ))
        })
    }
}
