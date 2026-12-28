//! A host call's crossing: the row a `foreign` declaration's type is, the options a row takes and answers, and the lane every row that returns carries.
//!
//! **A declaration states its type, and what crosses is read off it here**, where the function that calls the host is built and nowhere before: each operand and each result is looked up among the types the wire's words make ([`curios_surface::wire_type`]), at its head as the certifier reduces it, so no judgment reads a host's words and none can disagree with what is called. A type no word writes is refused ([`Error::Unworded`]), since Core holds more types than cross.
//!
//! An option crosses as its element's list would, holding the one value `some` holds, so below this a call takes and answers a list where its row states an option; the conversion to and from `/sys/Option` is made here, beside the call, where the family is known.
//!
//! The lane is `curios_abi::LANE_IN` and `curios_abi::LANE_OUT`: a call is made with no token, and where it answers a token instead of a reply, its description suspends on the token's handle, asks again with the token once it is ready, and is cancelled by cutting the call with its token through the same row, which answers the token again until what the call asked for has ended. A call that asks again or cuts sends fillers for the row's operands, which its answerer does not read once a token is given. The suspension itself is one shape every row shares ([`curios_anf::SuspensionOperation::Later`]), so all a row defines is its call.

use {
    super::{Eraser, Outcome},
    crate::{Error, Sorts, advance_assumed, function_type, open_opaque, reduced},
    curios_abi::{ForeignFunction, WireResults, WireReturn, WireSignature, WireType},
    curios_cert::Reader,
    curios_core::Build,
    curios_num::{Binary, Floating, Integer, Natural},
    std::sync::Arc,
};

/// The option a row states in one of its places: `/sys/Option`'s family at the sorts its instance states, and its two constructors.
#[derive(Debug, Clone, Copy)]
struct OptionFamily {
    id: curios_anf::FamilyId,
    some: curios_anf::ConstructorId,
    none: curios_anf::ConstructorId,
}

impl Eraser<'_> {
    /// The description a call of the row `function` over `operands` is, each operand as it crosses ([`Eraser::crossing`]): the performance of a row that returns, or, for a row that does not, a description whose performance ends the program.
    pub fn host_call(
        &mut self,
        context: &mut Reader,
        function: &Arc<ForeignFunction>,
        operands: Vec<curios_anf::Atom>,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        let signature = function.signature();
        let results = signature.returns.types();
        // An option crosses as its element's list would, so one the row answers is converted beside the call, at the instance the row states for it.
        let crossed = results
            .iter()
            .map(|wire| self.crossed(context, wire))
            .collect::<Result<Vec<_>, _>>()?;
        let foreign = self.builder.foreign(Arc::clone(function));
        let described = format!("io/{}", function.name());

        // A diverging call never yields a value, so the thunk's block is sealed by the terminator rather than by a return. Code after the *force* is dead; code after the construction is not.
        if function.diverges() {
            return self.thunk(hint.or(Some(described.as_str())), move |_| {
                Ok(Outcome::Diverged(curios_anf::Terminator::Halt {
                    foreign,
                    operands,
                }))
            });
        }
        Ok(Outcome::Emitted(self.lane_call(
            foreign,
            operands,
            &signature.params,
            &results,
            &crossed,
            hint.unwrap_or(described.as_str()),
        )))
    }

    /// Bind the `foreign` declaration `foreign` to the function a call of it calls: the row its type is, made under the path it is declared at, which is what a host is asked for.
    pub fn erase_foreign(
        &mut self,
        context: &mut Reader,
        foreign: &curios_core::Foreign,
    ) -> Result<(), Error> {
        let name = foreign.name;
        let path = name
            .qualifier()
            .expect("a `foreign` is declared at a path, which a witness has none of");
        let function = Arc::new(ForeignFunction {
            name: path.join(),
            signature: context.scoped(|context| self.signature_crossed(context, foreign))?,
        });
        let symbol = name.faithful().to_string();
        let declaring = curios_anf::Declaring::of(Some(*path));
        let (called, _) = self.minting(Some(declaring), |lowering| {
            lowering.with_owner(symbol.clone(), |lowering| {
                context.scoped(|context| {
                    lowering.host_function(context, &symbol, &foreign.signature, &function)
                })
            })
        });
        self.environment.bind(name, called?);

        Ok(())
    }

    /// The function `named` whose call is a call of the row `function`, a parameter for each binder of `operands`, the type of what is called: what a `foreign` declaration is bound to, and what a program is handed where its entry takes a call no declaration states ([`crate::erase_program`]). A call that does not return takes the type it is wanted at ahead of what crosses, which no host is handed.
    fn host_function<B: curios_core::Bound>(
        &mut self,
        context: &mut Reader,
        named: &str,
        operands: &curios_core::Telescope<B>,
        function: &Arc<ForeignFunction>,
    ) -> Result<curios_anf::Atom, Error> {
        let handed = self.builder.reserve_function();
        let mut params = Vec::with_capacity(operands.len());
        let mut cursor = operands.cursor();
        while let Some(curios_core::Entry { domain, .. }) = cursor.entry() {
            advance_assumed(context, &mut cursor, &domain);
            let param = self.builder.value(None);
            self.state(context, param, &domain)?;
            params.push(param);
        }
        let crossing = params.split_at(usize::from(function.diverges())).1;
        let wires = &function.signature().params;
        assert_eq!(
            crossing.len(),
            wires.len(),
            "what a call takes is what its row does"
        );

        self.builder.open_block();
        let operands = crossing
            .iter()
            .zip(wires)
            .map(|(param, wire)| self.crossing(context, wire, curios_anf::Atom::Value(*param)))
            .collect::<Result<Vec<_>, _>>()?;
        let called = self.host_call(context, function, operands, None)?;
        let body = self.seal(called);

        self.builder
            .define_function(handed, Some(named.to_string()), params, body);
        self.builder.let_functions(vec![handed]);

        Ok(curios_anf::Atom::Function(handed))
    }

    /// `entry`, a function of a call of the row `function`, as its type `expected` states it, applied to that call: what it answers, beside the type it answers it at.
    pub fn handed(
        &mut self,
        context: &mut Reader,
        entry: curios_anf::Atom,
        expected: &curios_core::Term,
        function: &Arc<ForeignFunction>,
    ) -> Result<(curios_anf::Atom, curios_core::Term), Error> {
        let type_ = function_type(context, expected)?
            .filter(|type_| type_.telescope.len() == 1)
            .expect("an entry handed a host call is a function of it");
        let binders = open_opaque(context, type_.telescope.clone());
        let answered = type_.telescope.open(&binders.iter().collect::<Vec<_>>());
        assert!(
            matches!(
                &*reduced(context, &answered)?,
                curios_core::Subterm::Intrinsic(curios_core::Intrinsic::IoType(_))
            ),
            "what an entry answers of the call it is handed is a description"
        );
        // The call is at the type the entry takes it at, which states a binder for each operand.
        let taken = type_
            .telescope
            .entry_type(0)
            .expect("an entry of one parameter");
        let call = function_type(context, taken)?
            .expect("an entry takes a host call at the function type it has");
        let call = self.host_function(context, function.name(), &call.telescope, function)?;

        Ok((self.applied(entry, vec![call]), answered))
    }

    /// `atom`, an operand of a host call, as `wire` crosses it.
    pub fn crossing(
        &mut self,
        context: &mut Reader,
        wire: &WireType,
        atom: curios_anf::Atom,
    ) -> Result<curios_anf::Atom, Error> {
        Ok(match self.crossed(context, wire)? {
            Some(family) => self.option_crossing(atom, family),
            None => atom,
        })
    }

    /// How a value of `wire` crosses: as the option the row states, where the wire admits none, read at the instance [`curios_surface::wire_term`] gives it; as itself otherwise.
    fn crossed(
        &mut self,
        context: &mut Reader,
        wire: &WireType,
    ) -> Result<Option<OptionFamily>, Error> {
        if !wire.admits_null() {
            return Ok(None);
        }
        let option = curios_surface::wire_term(wire, &self.syntax);
        let curios_core::Subterm::InductType(curios_core::InductType {
            name, universes, ..
        }) = &*option
        else {
            unreachable!("erase: an option is its family at an instance")
        };
        let syntax = self.syntax.option;
        let sorts = Sorts::of(&universes.qualities);

        Ok(Some(OptionFamily {
            id: self.induct_family(context, self.named(*name, sorts))?,
            some: self.outcome_constructor(context, (name, sorts), syntax.some)?,
            none: self.outcome_constructor(context, (name, sorts), syntax.none)?,
        }))
    }

    /// The list `option` crosses as: none of a value for `none`, and the one `some` holds.
    fn option_crossing(
        &mut self,
        option: curios_anf::Atom,
        family: OptionFamily,
    ) -> curios_anf::Atom {
        let value = self.builder.value(None);
        let held = self.block(|lowering| {
            lowering.let_atom(curios_anf::Rhs::Sequence {
                operation: curios_anf::SequenceOp::ListBuild,
                operands: vec![curios_anf::Atom::Value(value)],
            })
        });
        let empty = self.block(|lowering| lowering.empty_list());

        self.let_atom(curios_anf::Rhs::MatchVariant {
            family: family.id,
            scrutinee: option,
            arms: vec![curios_anf::VariantArm {
                constructor: family.some,
                bindings: vec![value],
                block: held,
            }],
            default: Some(empty),
        })
    }

    /// The option `list`, what one crossed as, reads back as: `none` for an empty list, and `some` of its first value otherwise.
    fn option_crossed(&mut self, list: curios_anf::Atom, family: OptionFamily) -> curios_anf::Atom {
        let element = self.builder.value(None);
        let suffix = self.builder.value(None);
        let empty = self.block(|lowering| {
            lowering.let_atom(curios_anf::Rhs::Construct {
                constructor: family.none,
                fields: Vec::new(),
            })
        });
        let held = self.block(|lowering| {
            lowering.let_atom(curios_anf::Rhs::Construct {
                constructor: family.some,
                fields: vec![curios_anf::Atom::Value(element)],
            })
        });

        self.let_atom(curios_anf::Rhs::UnconsSequence {
            grain: curios_anf::SequenceGrain::List,
            scrutinee: list,
            empty,
            cons: curios_anf::UnconsSequenceStep {
                element,
                suffix,
                block: held,
            },
        })
    }

    fn empty_list(&mut self) -> curios_anf::Atom {
        self.let_atom(curios_anf::Rhs::Sequence {
            operation: curios_anf::SequenceOp::ListBuild,
            operands: Vec::new(),
        })
    }

    /// Intern `constant` and hand back its atom.
    fn constant_atom(&mut self, constant: curios_anf::Constant) -> curios_anf::Atom {
        curios_anf::Atom::Constant(self.builder.constant(constant))
    }

    /// A value of `wire` standing where an operand's answerer reads none: the call that asks again or cuts, which names its call by the token alone.
    fn filler(&mut self, wire: WireType) -> curios_anf::Atom {
        match wire {
            WireType::Nat => self.constant_atom(curios_anf::Constant::Nat(Natural::zero())),
            WireType::Int => self.constant_atom(curios_anf::Constant::Int(Integer::from(0u8))),
            WireType::Bool => self.constant_atom(curios_anf::Constant::Bool(false)),
            WireType::Byte => self.constant_atom(curios_anf::Constant::Byte(0)),
            WireType::Flt => self.constant_atom(curios_anf::Constant::Flt(Floating::zero(false))),
            WireType::Bytes => self.constant_atom(curios_anf::Constant::Bytes(Binary::empty())),
            WireType::Handle => self.constant_atom(curios_anf::Constant::Handle(0)),
            WireType::List(_) | WireType::Option(_) => self.empty_list(),
        }
    }

    /// The performance of a call of the row `foreign`, which returns: the description that calls it over `operands` with no token, answering what it answers, or where it answers a token, waiting for it.
    ///
    /// Two functions are defined beside the call. `step(operands, token, cut)` is the description that calls the row with the lane `(token, cut)`, and answers the row's answer, its options read back, where the call answers no token; where it answers one, the suspension [`curios_anf::SuspensionOperation::Later`] builds on it, which every row shares. `again(token, cut)` is `step` over fillers, since a call that names its token is not read for its operands.
    fn lane_call(
        &mut self,
        foreign: curios_anf::ForeignId,
        operands: Vec<curios_anf::Atom>,
        params: &[WireType],
        results: &[WireType],
        crossed: &[Option<OptionFamily>],
        name: &str,
    ) -> curios_anf::Atom {
        let step = self.builder.reserve_function();
        let again = self.builder.reserve_function();

        let parameters = params
            .iter()
            .map(|_| self.builder.value(None))
            .collect::<Vec<_>>();
        let token = self.builder.value(None);
        let cut = self.builder.value(None);
        let body = self.block(|lowering| {
            lowering.description(name, |lowering| {
                let arguments = parameters
                    .iter()
                    .chain([&token, &cut])
                    .map(|&value| curios_anf::Atom::Value(value))
                    .collect();
                let reply = lowering.let_atom(curios_anf::Rhs::Foreign {
                    foreign,
                    operands: arguments,
                });
                let lane = match results.len() {
                    0 => reply,
                    width => lowering.field(reply, width + 1, width),
                };
                let element = lowering.builder.value(None);
                let suffix = lowering.builder.value(None);
                let answered =
                    lowering.block(|lowering| lowering.answered(reply, results, crossed));
                let pending = lowering.block(|lowering| {
                    lowering.let_atom(curios_anf::Rhs::Suspension {
                        operation: curios_anf::SuspensionOperation::Later,
                        operands: vec![lane, curios_anf::Atom::Function(again)],
                    })
                });

                lowering.let_atom(curios_anf::Rhs::UnconsSequence {
                    grain: curios_anf::SequenceGrain::List,
                    scrutinee: lane,
                    empty: answered,
                    cons: curios_anf::UnconsSequenceStep {
                        element,
                        suffix,
                        block: pending,
                    },
                })
            })
        });
        self.builder.define_function(
            step,
            Some(format!("{name}/step")),
            parameters.into_iter().chain([token, cut]).collect(),
            body,
        );

        let token = self.builder.value(None);
        let cut = self.builder.value(None);
        let body = self.block(|lowering| {
            let fillers = params
                .iter()
                .map(|&wire| lowering.filler(wire))
                .chain([curios_anf::Atom::Value(token), curios_anf::Atom::Value(cut)])
                .collect();

            lowering.applied(curios_anf::Atom::Function(step), fillers)
        });
        self.builder
            .define_function(again, Some(format!("{name}/again")), vec![token, cut], body);
        // What runs a crossing, and so no part of any definition's evaluation.
        for function in [step, again] {
            self.builder
                .assign_role(function, curios_anf::Role::Machinery);
        }
        // Closed over nothing, so they are items of their own: a description of a call names `again`, and one copied out of the declaration that made it still reaches it.
        self.builder.hoist_functions(vec![step, again]);

        let none = self.empty_list();
        let asking = self.constant_atom(curios_anf::Constant::Bool(false));
        self.applied(
            curios_anf::Atom::Function(step),
            operands.into_iter().chain([none, asking]).collect(),
        )
    }

    /// Field `index` of `product`, a tuple `width` wide.
    fn field(&mut self, product: curios_anf::Atom, width: usize, index: usize) -> curios_anf::Atom {
        let schema = self.tuple_schema(width);

        self.let_atom(curios_anf::Rhs::Project {
            schema,
            product,
            field: u32::try_from(index).expect("a row's results fit a field index"),
        })
    }

    /// What a call of a row answering `results` answers, read out of `reply`, which holds those results and then the lane: the unit for none, the one result for one, and the record of them for several, each option among them read back from the list it crossed as, as `crossed` says for each.
    fn answered(
        &mut self,
        reply: curios_anf::Atom,
        results: &[WireType],
        crossed: &[Option<OptionFamily>],
    ) -> curios_anf::Atom {
        let width = results.len() + 1;
        let mut read = Vec::with_capacity(results.len());

        for (index, family) in crossed.iter().enumerate() {
            let field = self.field(reply, width, index);

            read.push(match family {
                Some(family) => self.option_crossed(field, *family),
                None => field,
            });
        }

        match read.len() {
            0 => self.unit(),
            1 => read.remove(0),
            fields => {
                let schema = self.tuple_schema(fields);

                self.let_atom(curios_anf::Rhs::Product {
                    schema,
                    fields: read,
                })
            }
        }
    }
}

impl Eraser<'_> {
    /// What crosses to a host and back where the declaration `foreign` is called: the wire type each operand's type is, and each result's. A call that answers the type its first operand is wanted it at, and does not return.
    fn signature_crossed(
        &self,
        context: &mut Reader,
        foreign: &curios_core::Foreign,
    ) -> Result<WireSignature, Error> {
        let mut operands = Vec::with_capacity(foreign.signature.len());
        let mut cursor = foreign.signature.cursor();
        while let Some(curios_core::Entry { domain, .. }) = cursor.entry() {
            operands.push((advance_assumed(context, &mut cursor, &domain), domain));
        }
        let answer = cursor.body().expect("a cursor past every entry");
        let answer = reduced(context, &answer)?;

        let wanted = operands
            .first()
            .is_some_and(|(binder, _)| answer == curios_core::Term::free_var(binder));
        let params = operands
            .iter()
            .skip(usize::from(wanted))
            .map(|(_, type_)| self.wire_crossed(context, foreign.name, type_))
            .collect::<Result<_, _>>()?;
        let returns = match wanted {
            true => WireReturn::Never,
            false => WireReturn::Answers(self.results_crossed(context, foreign.name, &answer)?),
        };

        Ok(WireSignature { params, returns })
    }

    /// The results a call of `declared` answers at `answer`, a type at its head: none at the unit type, the fields of a tuple type that labels two or more, each under a label of its own, and one at any other type.
    fn results_crossed(
        &self,
        context: &mut Reader,
        declared: curios_core::Global,
        answer: &curios_core::Term,
    ) -> Result<WireResults, Error> {
        let curios_core::Subterm::TupleType(curios_core::TupleType { telescope }) = &**answer
        else {
            return Ok(WireResults::single(
                self.wire_crossed(context, declared, answer)?,
            ));
        };
        let unworded = || Error::Unworded {
            declared,
            type_: Box::new(answer.clone()),
        };

        let mut fields = Vec::<(String, WireType)>::with_capacity(telescope.len());
        let mut cursor = telescope.cursor();
        while let Some(curios_core::Entry { hint, domain, .. }) = cursor.entry() {
            advance_assumed(context, &mut cursor, &domain);
            let label = hint.ok_or_else(unworded)?.to_string();
            // A host in JavaScript answers a record by its labels, so two alike are one field to it.
            if fields.iter().any(|(held, _)| *held == label) {
                return Err(unworded());
            }
            fields.push((label, self.wire_crossed(context, declared, &domain)?));
        }
        let mut fields = fields.into_iter();
        match (fields.next(), fields.next()) {
            (None, _) => Ok(WireResults::none()),
            (Some(first), Some(second)) => Ok(WireResults::record(first, second, fields.collect())),
            (Some(_), None) => Err(unworded()),
        }
    }

    /// The wire type a value of `type_` crosses as, for a call of `declared`: the one whose word makes the type, read at its head and at the head of an element it is of, so a type written through a name is the type it is.
    fn wire_crossed(
        &self,
        context: &mut Reader,
        declared: curios_core::Global,
        type_: &curios_core::Term,
    ) -> Result<WireType, Error> {
        let head = reduced(context, type_)?;
        let read = match &*head {
            curios_core::Subterm::Intrinsic(curios_core::Intrinsic::ListType(element)) => {
                curios_core::Term::intrinsic(curios_core::Intrinsic::ListType(reduced(
                    context, element,
                )?))
            }
            curios_core::Subterm::InductType(family) => {
                let params = family
                    .params
                    .iter()
                    .map(|param| reduced(context, param))
                    .collect::<Result<Vec<_>, _>>()?;

                curios_core::Subterm::InductType(curios_core::InductType {
                    params,
                    ..family.clone()
                })
                .into()
            }
            _ => head.clone(),
        };

        curios_surface::wire_type(&read, &self.syntax).ok_or_else(|| Error::Unworded {
            declared,
            type_: Box::new(type_.clone()),
        })
    }
}
