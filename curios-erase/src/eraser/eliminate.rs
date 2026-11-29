//! Eliminations: the semantic identity each Core elimination selects.
//!
//! Each Core elimination erases to its most precise erased form — `SwitchBool`, `Switch` (a `Nat` case split's too, one key and a default), first-class `UnconsSequence` over the sequence itself, one peel, and schema-carrying `MatchVariant` whose arms bind the payload directly. A sequence's peel names no read: how a sequence is taken apart belongs to the lowering that performs it, and this crate names no index, window or length at all — see [A lowering names the elimination it performs](../../../documentation/design/compilation/a-lowering-names-the-elimination-it-performs.md).
//!
//! The scrutinee is erased exactly once, and every arm is erased under the refinement it was elaborated under, keyed on the *original* head term: arm bodies were elaborated against reductions keyed on that term, and erasure re-types what it walks, so refining an alias in its place loses them. No elimination therefore re-derives a Core term from its head — the `Nat` case split computes its predecessor from the erased operand, and the sequence forms bind their element and suffix as values the peel fills. `List/fold`'s loop peels its list as a case split does, aliasing its compound operands on the Core side first — a fresh variable defined as the operand, its label mapped to the once-erased atom — so its step reads each once. Arm-side refinement is typing-only: it reproduces the context the arm was elaborated in and emits nothing.

use {
    super::{Demanded, Eraser, Outcome, demanded_type},
    crate::{Error, Sorts, emitted, reduced, refine},
    curios_analysis::{case_target_indices, pinned_by_targets},
    curios_cert::Reader,
    curios_num::{Binary, Natural},
    std::collections::HashMap,
};

/// The `List`/`Bytes` carrier a sequence case split eliminates: the carrier-specific reads, so the split's erasure stays carrier-agnostic.
#[derive(Clone, Copy)]
enum SeqCarrier<'a> {
    List { element: &'a curios_core::Term },
    Bytes,
}

impl SeqCarrier<'_> {
    fn grain(self) -> curios_anf::SequenceGrain {
        match self {
            SeqCarrier::List { .. } => curios_anf::SequenceGrain::List,
            SeqCarrier::Bytes => curios_anf::SequenceGrain::Bytes,
        }
    }

    /// The type of the sequence eliminated, which the form states: a list of its element, or `Bytes`.
    fn sequence_type(self) -> curios_core::Term {
        curios_core::Term::intrinsic(match self {
            SeqCarrier::List { element } => curios_core::Intrinsic::ListType(element.clone()),
            SeqCarrier::Bytes => curios_core::Intrinsic::BytesType,
        })
    }

    /// The type of the element the cons arm binds — the list element type, or `Byte` for a packed binary.
    fn element_type(self) -> curios_core::Term {
        match self {
            SeqCarrier::List { element } => element.clone(),
            SeqCarrier::Bytes => curios_core::Term::intrinsic(curios_core::Intrinsic::ByteType),
        }
    }

    /// The empty sequence — the value the empty arm refines the scrutinee to.
    fn empty_value(self) -> curios_core::Term {
        match self {
            SeqCarrier::List { element } => {
                curios_core::Term::intrinsic(curios_core::Intrinsic::List {
                    element: element.clone(),
                    items: vec![],
                })
            }
            SeqCarrier::Bytes => {
                curios_core::Term::intrinsic(curios_core::Intrinsic::Bytes(Binary::empty()))
            }
        }
    }

    /// The cons value `head :: tail` — the monoid operation on a singleton and the tail, the same shape elaboration checked the arm under, so the arm refines the scrutinee to the term it was elaborated against.
    fn cons_value(self, head: &curios_core::Term, tail: &curios_core::Term) -> curios_core::Term {
        match self {
            SeqCarrier::List { element } => {
                curios_core::Term::intrinsic(curios_core::Intrinsic::ListConcat {
                    element: element.clone(),
                    operands: vec![
                        curios_core::Term::intrinsic(curios_core::Intrinsic::List {
                            element: element.clone(),
                            items: vec![head.clone()],
                        }),
                        tail.clone(),
                    ],
                })
            }
            SeqCarrier::Bytes => {
                curios_core::Term::intrinsic(curios_core::Intrinsic::BytesConcat {
                    operands: vec![
                        curios_core::Term::intrinsic(curios_core::Intrinsic::BytesAppend {
                            bytes: curios_core::Term::intrinsic(curios_core::Intrinsic::Bytes(
                                Binary::empty(),
                            )),
                            element: head.clone(),
                        }),
                        tail.clone(),
                    ],
                })
            }
        }
    }
}

/// Where a match stands: its scrutinee, the goal it is typed at, and the hint of the binding its value goes to. Every elimination form is erased against one.
#[derive(Clone, Copy)]
struct Site<'a> {
    head: &'a curios_core::Term,
    goal: &'a curios_core::Term,
    hint: Option<&'a str>,
}

/// The match-wide data an inductive elimination threads to each arm. The goal is read at the case's target indices and value in an enumerated arm, and as it stands in the default.
struct InductMatch<'a> {
    head: &'a curios_core::Term,
    goal: &'a curios_core::Term,
    /// The scrutinee's type, the family at its universes, parameters and actual indices.
    family: &'a curios_core::InductType,
}

impl InductMatch<'_> {
    /// The scrutinee's family as the registry holds it, read by reference.
    fn family<'c>(&self, context: &'c Reader) -> &'c curios_core::InductDecl {
        context
            .induct_decl(&self.family.name)
            .expect("erase: scrutinee type names a registered inductive")
    }

    /// The payload of `tag`'s case at the scrutinee's parameters and universes: that one constructor of the family instantiated.
    fn payload(
        &self,
        context: &Reader,
        tag: &curios_core::Atom,
    ) -> Result<curios_core::Telescope<Vec<curios_core::Term>>, Error> {
        self.family(context)
            .at(&self.family.universes)
            .payload(tag, &self.family.params)
            .expect("erase: constructor instantiates at its inductive's parameters")
            .map_err(Error::from)
    }
}

impl Eraser<'_> {
    /// Erase a match by its elimination form.
    pub fn erase_match(
        &mut self,
        context: &mut Reader,
        m: &curios_core::Match,
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        let curios_core::Match { head, goal, cases } = m;
        let site = Site { head, goal, hint };

        match cases {
            curios_core::Cases::Bool {
                false_case,
                true_case,
            } => self.erase_bool(context, site, false_case, true_case),
            curios_core::Cases::Switch { keys, default } => {
                self.erase_switch(context, site, keys, default)
            }
            // The instance a match states is a type, which erasure reads nothing of.
            curios_core::Cases::Induct { cases, default, .. } => {
                self.erase_induct(context, site, cases, default.as_ref())
            }
            curios_core::Cases::FreeMonoid {
                carrier:
                    curios_core::Carrier::Nat {
                        empty_case,
                        cons_case,
                    },
            } => self.erase_nat_split(context, site, empty_case, cons_case),
            curios_core::Cases::FreeMonoid {
                carrier:
                    curios_core::Carrier::List {
                        elem,
                        empty_case,
                        cons_case,
                    },
            } => self.erase_seq_split(
                context,
                site,
                SeqCarrier::List { element: elem },
                empty_case,
                cons_case,
            ),
            curios_core::Cases::FreeMonoid {
                carrier:
                    curios_core::Carrier::Bytes {
                        empty_case,
                        cons_case,
                    },
            } => self.erase_seq_split(context, site, SeqCarrier::Bytes, empty_case, cons_case),
        }
    }

    /// Erase the scrutinee exactly once. A variable head passes through; a compound head is walked once, then aliased on the Core side — a fresh variable defined as the head, mapped to the erased operand — so every Core term later re-derived from the head resolves to the same operand.
    fn scrutinee_operand(
        &mut self,
        context: &mut Reader,
        head: &curios_core::Term,
        head_type: &curios_core::Term,
    ) -> Result<Result<(curios_core::Term, curios_anf::Atom), Outcome>, Error> {
        let atom = match self.walk(context, head, head_type, Some("scrutinee"))? {
            Outcome::Emitted(atom) => atom,
            diverged => return Ok(Err(diverged)),
        };
        if matches!(&**head, curios_core::Subterm::Var(_)) {
            return Ok(Ok((head.clone(), atom)));
        }
        let name = context.fresh(None);
        context.bind(&name, head_type, head);
        self.environment.bind(name, atom);
        Ok(Ok((curios_core::Term::free_var(&name), atom)))
    }

    /// Open a fresh block, erase `body` as a tail refined by `head = value` and typed at the goal at `value`, and seal it — the leaf-arm shape with no payload binders.
    fn refined_arm(
        &mut self,
        context: &mut Reader,
        head: &curios_core::Term,
        value: &curios_core::Term,
        goal: &curios_core::Term,
        body: &curios_core::Term,
    ) -> Result<curios_anf::BlockId, Error> {
        let expected = curios_core::goal_at(goal, head, &[], &[], value);
        self.builder.open_block();
        let outcome = self.in_arm(context, |lowering, context| {
            refine(context, head, value)?;
            lowering.walk(context, body, &expected, None)
        })?;
        Ok(self.seal(outcome))
    }

    /// Open a fresh block, erase `body` as a tail typed at `expected` without refining the scrutinee, and seal it — the catch-all default, which stands for no one case, and `List/fold`'s initial value.
    fn open_arm(
        &mut self,
        context: &mut Reader,
        expected: &curios_core::Term,
        body: &curios_core::Term,
    ) -> Result<curios_anf::BlockId, Error> {
        self.builder.open_block();
        let outcome = self.walk(context, body, expected, None)?;
        Ok(self.seal(outcome))
    }

    /// A dependent `Bool` elimination — a first-class `SwitchBool`, distinct from a `Nat` dispatch.
    fn erase_bool(
        &mut self,
        context: &mut Reader,
        site: Site<'_>,
        false_case: &curios_core::Term,
        true_case: &curios_core::Term,
    ) -> Result<Outcome, Error> {
        let Site { head, goal, hint } = site;
        // The form states its scrutinee's type, so none is read.
        let head_type = curios_core::Term::intrinsic(curios_core::Intrinsic::BoolType);
        let scrutinee = emitted!(self.walk(context, head, &head_type, Some("scrutinee"))?);

        let if_false = self.refined_arm(
            context,
            head,
            &curios_core::Term::intrinsic(curios_core::Intrinsic::Bool(false)),
            goal,
            false_case,
        )?;
        let if_true = self.refined_arm(
            context,
            head,
            &curios_core::Term::intrinsic(curios_core::Intrinsic::Bool(true)),
            goal,
            true_case,
        )?;

        Ok(self.bind(
            hint,
            curios_anf::Rhs::SwitchBool {
                scrutinee,
                if_false,
                if_true,
            },
        ))
    }

    /// A sparse dispatch — `Switch`, keyed by its carrier as Core's is: each case refines the scrutinee to its key; the default sees the unrefined head.
    fn erase_switch(
        &mut self,
        context: &mut Reader,
        site: Site<'_>,
        keys: &curios_core::Keys,
        default: &curios_core::Term,
    ) -> Result<Outcome, Error> {
        let Site { head, goal, hint } = site;
        let scrutinee = emitted!(self.walk(context, head, &keys.carrier(), Some("scrutinee"))?);

        let mut blocks = Vec::new();
        for (literal, body) in keys.literals() {
            blocks.push(self.refined_arm(context, head, &literal, goal, body)?);
        }
        // A key crosses whole, as the value it is compared with does: Core dispatches on a `Natural` or an `Integer` and so does `curios-anf`'s switch, and which keys a branch table indexes is decided where the table is built. A byte's dispatch is erased as its code's, the erased alphabet's explicit conversion, `ByteToNat`, ahead of a natural's switch.
        let (scrutinee, keys) = match keys {
            curios_core::Keys::Nat(keyed) => (
                scrutinee,
                curios_anf::Keys::Nat(cases(keyed.arms(), blocks)),
            ),
            curios_core::Keys::Int(keyed) => (
                scrutinee,
                curios_anf::Keys::Int(cases(keyed.arms(), blocks)),
            ),
            curios_core::Keys::Byte(keyed) => {
                let code = emitted!(self.bind(
                    Some("code"),
                    curios_anf::Rhs::Operation {
                        operation: curios_anf::Operation::ByteToNat,
                        operands: vec![scrutinee],
                    },
                ));
                let codes = keyed
                    .arms()
                    .iter()
                    .map(|(key, body)| (Natural::from(u32::from(*key)), body.clone()))
                    .collect::<Vec<_>>();

                (code, curios_anf::Keys::Nat(cases(&codes, blocks)))
            }
        };

        let default_expected = goal.clone();
        let default = self.open_arm(context, &default_expected, default)?;

        Ok(self.bind(
            hint,
            curios_anf::Rhs::Switch {
                scrutinee,
                keys,
                default,
            },
        ))
    }

    /// A `Nat` case split: a single-key dispatch whose default computes the predecessor from the erased operand, its successor arm erased under `head = pred + 1`, the refinement it was elaborated under. The predecessor is computed only where the arm reads it — the walk resolves a name through the environment and never walks a reduct, so a predecessor the arm does not mention needs no value.
    fn erase_nat_split(
        &mut self,
        context: &mut Reader,
        site: Site<'_>,
        empty_case: &curios_core::Term,
        cons_case: &curios_core::Scope<curios_core::One>,
    ) -> Result<Outcome, Error> {
        let Site { head, goal, hint } = site;
        let head_type = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
        let scrutinee = emitted!(self.walk(context, head, &head_type, Some("scrutinee"))?);

        let zero = self.refined_arm(
            context,
            head,
            &curios_core::Term::intrinsic(curios_core::Intrinsic::Nat(curios_core::Nat::new(
                0usize,
            ))),
            goal,
            empty_case,
        )?;

        let pred_hint = cons_case.first_hint().map(str::to_string);
        let pred_label = context.fresh(pred_hint.as_deref());
        let pred_var = curios_core::Term::free_var(&pred_label);
        let successor = curios_core::Term::intrinsic(curios_core::Intrinsic::nat_add(
            pred_var.clone(),
            curios_core::Term::intrinsic(curios_core::Intrinsic::Nat(curios_core::Nat::new(
                1usize,
            ))),
        ));

        self.builder.open_block();
        let outcome = self.in_arm(context, |lowering, context| {
            context.assume(
                &pred_label,
                &curios_core::Term::intrinsic(curios_core::Intrinsic::NatType),
            );
            if cons_case.uses(0) {
                let one = curios_anf::Atom::Constant(
                    lowering
                        .builder
                        .constant(curios_anf::Constant::Nat(Natural::one())),
                );
                let predecessor = emitted!(lowering.bind(
                    pred_hint.as_deref(),
                    curios_anf::Rhs::Operation {
                        operation: curios_anf::Operation::NatSub,
                        operands: vec![scrutinee, one],
                    },
                ));
                lowering.environment.bind(pred_label, predecessor);
            }
            refine(context, head, &successor)?;

            let peeled = cons_case.open(&[&pred_var]);
            let expected = curios_core::goal_at(goal, head, &[], &[], &successor);
            lowering.walk(context, &peeled, &expected, None)
        })?;
        let default = self.seal(outcome);

        Ok(self.bind(
            hint,
            curios_anf::Rhs::Switch {
                scrutinee,
                keys: curios_anf::Keys::Nat(vec![curios_anf::Case {
                    key: Natural::zero(),
                    block: zero,
                }]),
                default,
            },
        ))
    }

    /// The `List/fold` intrinsic as the loop `/std/Bytes/fold` is written as, `go(z, acc) = match z | [] => acc | [h, ..t] => go(t, f(h, acc))`: a peel and a call in its tail, which the lowering makes a loop whose suffix is a window. The loop is built here rather than spelled by the library, so the type level keeps the intrinsic's laws; it is part of the evaluation of the definition it is erased in, whose verdict marks it ([`curios_anf::Role::Evaluation`]).
    ///
    /// The list and the stepper are aliased once through `scrutinee_operand`, so a compound operand is erased before the loop rather than once per turn, and the initial value is erased ahead of it, where its first turn reads it.
    pub fn erase_list_fold(
        &mut self,
        context: &mut Reader,
        element: &curios_core::Term,
        result: &curios_core::Term,
        [
            (list, list_demand),
            (init, init_demand),
            (function, function_demand),
        ]: [Demanded<'_>; 3],
        hint: Option<&str>,
    ) -> Result<Outcome, Error> {
        let list_type = demanded_type(context, &list_demand);
        let (_, list) = match self.scrutinee_operand(context, list, &list_type)? {
            Ok(pair) => pair,
            Err(diverged) => return Ok(diverged),
        };
        let function_type = demanded_type(context, &function_demand);
        let (function, _) = match self.scrutinee_operand(context, function, &function_type)? {
            Ok(pair) => pair,
            Err(diverged) => return Ok(diverged),
        };
        let init_type = demanded_type(context, &init_demand);
        let initial = match self.walk(context, init, &init_type, None)? {
            Outcome::Emitted(atom) => atom,
            diverged @ Outcome::Diverged(_) => return Ok(diverged),
        };

        let turn = self.builder.reserve_function();
        let element_label = context.fresh(None);
        let accumulator_label = context.fresh(None);
        let rest = self.builder.value(Some("z".to_string()));
        let accumulator = self.builder.value(Some("acc".to_string()));
        let head = self.builder.value(Some("h".to_string()));
        let suffix = self.builder.value(Some("t".to_string()));
        self.state(context, rest, &list_type)?;
        self.state(context, accumulator, result)?;
        self.environment
            .bind(element_label, curios_anf::Atom::Value(head));
        self.environment
            .bind(accumulator_label, curios_anf::Atom::Value(accumulator));

        self.builder.open_block();
        self.builder.open_block();
        let empty =
            self.builder
                .seal_block(curios_anf::Terminator::Return(curios_anf::Atom::Value(
                    accumulator,
                )));
        self.builder.open_block();
        let outcome = context.scoped(|context| {
            context.assume(&element_label, element);
            context.assume(&accumulator_label, result);
            let body = curios_core::Term::apply(
                function.clone(),
                [
                    curios_core::Term::free_var(&element_label),
                    curios_core::Term::free_var(&accumulator_label),
                ],
            );
            self.walk(context, &body, result, None)
        })?;
        let cons = match outcome {
            Outcome::Emitted(next) => {
                let call = self.builder.let_value(
                    None,
                    curios_anf::Rhs::Apply {
                        callee: curios_anf::Atom::Function(turn),
                        arguments: vec![curios_anf::Atom::Value(suffix), next],
                    },
                );
                self.builder
                    .seal_block(curios_anf::Terminator::Return(curios_anf::Atom::Value(
                        call,
                    )))
            }
            Outcome::Diverged(terminator) => self.builder.seal_block(terminator),
        };
        let peeled = self.builder.let_value(
            None,
            curios_anf::Rhs::UnconsSequence {
                grain: curios_anf::SequenceGrain::List,
                scrutinee: curios_anf::Atom::Value(rest),
                empty,
                cons: curios_anf::UnconsSequenceStep {
                    element: head,
                    suffix,
                    block: cons,
                },
            },
        );
        let body =
            self.builder
                .seal_block(curios_anf::Terminator::Return(curios_anf::Atom::Value(
                    peeled,
                )));
        let name = self.derived_hint();
        self.builder
            .define_function(turn, name, vec![rest, accumulator], body);
        self.builder.let_functions(vec![turn]);

        Ok(self.bind(
            hint,
            curios_anf::Rhs::Apply {
                callee: curios_anf::Atom::Function(turn),
                arguments: vec![list, initial],
            },
        ))
    }

    /// A `List`/`Bytes` case split: a first-class `UnconsSequence` binding the element and the suffix. It hands the reads to `curios-anf`'s lowering rather than emitting them, which is what keeps a window's operand convention out of this crate.
    ///
    /// The peel binds *names* for the element and the suffix rather than writing `get`/`slice` terms into the arm and letting the walk typecheck them. That is a typing requirement, not a style choice: both reads are bounded operations, and the bound each would carry — `0 < len` for the element, `1 <= len` for the window — is exactly what the dispatch establishes, so at the point the terms would be constructed there is no proof to hand them.
    ///
    /// The binders are opaque assumptions of the element and sequence types rather than the reads themselves, so the connection back to the scrutinee is restored by the refinement the arm was elaborated under: it is erased under `head = [element, ..suffix]`. Erasure re-types what it walks, and a proof in the arm may need the scrutinee at its case — `len(suffix) < len(head)` is decided only there.
    ///
    /// **The reads are not emitted here at all.** `UnconsSequence` is one peel, and how a peel is performed belongs to the lowering that performs it — `into_cps`'s `emit_peel`. Open-coding it here would make this crate hold a window's operand convention, which is the lowering's.
    fn erase_seq_split(
        &mut self,
        context: &mut Reader,
        site: Site<'_>,
        carrier: SeqCarrier<'_>,
        empty_case: &curios_core::Term,
        cons_case: &curios_core::Scope<curios_core::Two>,
    ) -> Result<Outcome, Error> {
        let Site { head, goal, hint } = site;
        let head_type = carrier.sequence_type();
        let sequence = emitted!(self.walk(context, head, &head_type, Some("scrutinee"))?);

        let empty = self.refined_arm(context, head, &carrier.empty_value(), goal, empty_case)?;

        let element_hint = cons_case.first_hint().map(str::to_string);
        let suffix_hint = cons_case.second_hint().map(str::to_string);
        let element_label = context.fresh(element_hint.as_deref());
        let suffix_label = context.fresh(suffix_hint.as_deref());
        let element = self.builder.value(element_hint);
        let suffix = self.builder.value(suffix_hint);

        self.environment
            .bind(element_label, curios_anf::Atom::Value(element));
        self.environment
            .bind(suffix_label, curios_anf::Atom::Value(suffix));

        self.builder.open_block();
        let outcome = self.in_arm(context, |lowering, context| {
            let element_var = curios_core::Term::free_var(&element_label);
            let suffix_var = curios_core::Term::free_var(&suffix_label);
            context.assume(&element_label, &carrier.element_type());
            // An element is a read no producer names the carrier of, so it states the register its element type names.
            lowering.state(context, element, &carrier.element_type())?;
            context.assume(&suffix_label, &head_type);

            let cons_value = carrier.cons_value(&element_var, &suffix_var);
            refine(context, head, &cons_value)?;

            let peeled = cons_case.open(&[&element_var, &suffix_var]);
            let expected = curios_core::goal_at(goal, head, &[], &[], &cons_value);
            lowering.walk(context, &peeled, &expected, None)
        })?;
        let cons_block = self.seal(outcome);

        Ok(self.bind(
            hint,
            curios_anf::Rhs::UnconsSequence {
                grain: carrier.grain(),
                scrutinee: sequence,
                empty,
                cons: curios_anf::UnconsSequenceStep {
                    element,
                    suffix,
                    block: cons_block,
                },
            },
        ))
    }

    /// A nominal inductive elimination — a schema-carrying `MatchVariant` whose arms bind the payload positionally. A constructor with no arm is covered by the default or, absent one, trapped by an `Unreachable` arm; an erasable (proof/type) scrutinee has no runtime tag and reduces to its single live arm. A vacuous elimination (no arms, no default) is unreachable code and diverges without erasing the head.
    fn erase_induct(
        &mut self,
        context: &mut Reader,
        site: Site<'_>,
        cases: &[(curios_core::Atom, curios_core::InductArm)],
        default: Option<&curios_core::Term>,
    ) -> Result<Outcome, Error> {
        let Site { head, goal, hint } = site;
        if cases.is_empty() && default.is_none() {
            return Ok(Outcome::Diverged(curios_anf::Terminator::Unreachable));
        }

        let head_type = self.type_of(context, head)?;
        let head_type = reduced(context, &head_type)?;
        let curios_core::Subterm::InductType(family) = &*head_type else {
            unreachable!("erase: inductive match scrutinee checked by elaborate")
        };
        // Each arm reads its one constructor at the scrutinee's universes ([`InductMatch::payload`]), and the row is the family's at the sorts they state.
        let name = self.named(family.name, Sorts::of(&family.universes.qualities));
        let m = InductMatch { head, goal, family };

        // A proof/type scrutinee carries no runtime tag; its subsingleton elimination reduces to its single live arm, erased inline.
        if self.is_erasable(context, &head_type)? {
            return self.erase_erasable_scrutinee(context, &m, cases, default);
        }

        let family = self.induct_family(context, name)?;
        let scrutinee = emitted!(self.walk(context, head, &head_type, Some("scrutinee"))?);

        // Each arm found by its tag once, rather than the arms searched again at every constructor: a match of many cases erases in its size.
        let by_tag = cases
            .iter()
            .rev()
            .map(|(tag, arm)| (tag, arm))
            .collect::<HashMap<_, _>>();
        // A constructor the default covers is no arm, and is read of the family only where one is written: with a default the written arms alone, in the order the family declares them; without one every constructor, a missing one a dead arm.
        let walked = {
            let family = m.family(context);
            match default {
                Some(_) => {
                    let mut written = cases
                        .iter()
                        .filter_map(|(tag, _)| Some((family.constructor_index(tag)?, tag.clone())))
                        .collect::<Vec<_>>();
                    written.sort_unstable_by_key(|&(index, _)| index);
                    written.dedup_by_key(|&mut (index, _)| index);
                    written
                }
                None => family.constructor_order().cloned().enumerate().collect(),
            }
        };
        let mut arms = Vec::new();
        for (index, tag) in &walked {
            let arm = by_tag.get(tag).copied();
            let row = self.induct_constructor(context, name, *index)?;
            let (constructor, mask) = (row.id, row.mask);
            match arm {
                Some(arm) => {
                    // Erasure opens the arm positionally; plicity is irrelevant.
                    let arm =
                        self.variant_arm(context, &m, (tag, arm.body()), &mask, constructor)?;
                    arms.push(arm);
                }
                // A missing constructor without a default is provably impossible: an `Unreachable` arm, still declaring its payload binders to satisfy the constructor's arity.
                None => {
                    let bindings = mask
                        .iter()
                        .filter(|&&erased| !erased)
                        .map(|_| self.builder.value(None))
                        .collect();
                    self.builder.open_block();
                    let block = self.builder.seal_block(curios_anf::Terminator::Unreachable);
                    arms.push(curios_anf::VariantArm {
                        constructor,
                        bindings,
                        block,
                    });
                }
            }
        }

        let default = default
            .map(|default| self.default_arm(context, &m, default))
            .transpose()?;

        Ok(self.bind(
            hint,
            curios_anf::Rhs::MatchVariant {
                family,
                scrutinee,
                arms,
                default,
            },
        ))
    }

    /// One constructor arm: bind its payload (a kept field to a fresh value in payload order, an erased field to the unit constant), refine the scrutinee and indices, and erase the body as a tail at the goal at its case.
    fn variant_arm(
        &mut self,
        context: &mut Reader,
        m: &InductMatch<'_>,
        (tag, scope): (&curios_core::Atom, &curios_core::Scope<curios_core::Many>),
        mask: &[bool],
        constructor: curios_anf::ConstructorId,
    ) -> Result<curios_anf::VariantArm, Error> {
        let hints = scope
            .hint_iter()
            .map(|label| label.map(str::to_string))
            .collect::<Vec<_>>();
        let labels = hints
            .iter()
            .map(|label| context.fresh(label.as_deref()))
            .collect::<Vec<_>>();
        let vars = labels
            .iter()
            .map(curios_core::Term::free_var)
            .collect::<Vec<_>>();

        let mut bindings = Vec::new();
        let mut kept = Vec::new();
        for (((label, hint), var), &erased) in labels.iter().zip(hints).zip(&vars).zip(mask) {
            if erased {
                let unit = self.unit();
                self.environment.bind(label, unit);
            } else {
                let value = self.builder.value(hint);
                self.environment.bind(label, curios_anf::Atom::Value(value));
                bindings.push(value);
                kept.push((var, value));
            }
        }

        self.builder.open_block();
        let outcome = self.in_arm(context, |lowering, context| {
            // An arm whose case the indices rule out is one the certifier typed nothing of, and one no value reaches.
            let Some(expected) = refine_arm(context, m, tag, &labels, &vars)? else {
                return Ok(Outcome::Diverged(curios_anf::Terminator::Unreachable));
            };
            // A payload is a read no producer names the carrier of — a polymorphic slot hands back a reference — so each binder states the register its type names at this instantiation, which the arm's frame now assumes.
            for (var, value) in &kept {
                let type_ = lowering.type_of(context, var)?;
                lowering.state(context, *value, &type_)?;
            }
            let body = scope.open(&vars.iter().collect::<Vec<_>>());
            lowering.walk(context, &body, &expected, None)
        })?;
        let block = self.seal(outcome);

        Ok(curios_anf::VariantArm {
            constructor,
            bindings,
            block,
        })
    }

    /// The catch-all default: binds nothing and sees the unrefined head, so it is typed at the goal as it stands.
    fn default_arm(
        &mut self,
        context: &mut Reader,
        m: &InductMatch<'_>,
        default: &curios_core::Term,
    ) -> Result<curios_anf::BlockId, Error> {
        let expected = m.goal.clone();
        self.open_arm(context, &expected, default)
    }

    /// A match on an erasable (proof/type) scrutinee: no runtime tag, so the subsingleton elimination reduces to its single live arm, erased inline in the current block. The head is never erased (it is a dropped value), and neither is the constructor it stood for, so a payload binder the index targets pin resolves to the scrutinee's actual index at the position that pins it, which is every payload of a match into data. One no index pins is met only in a match into a proposition, whose value nothing reads, and is the unit constant.
    fn erase_erasable_scrutinee(
        &mut self,
        context: &mut Reader,
        m: &InductMatch<'_>,
        cases: &[(curios_core::Atom, curios_core::InductArm)],
        default: Option<&curios_core::Term>,
    ) -> Result<Outcome, Error> {
        // No enumerated arm — a bare `_` ladder over a subsingleton: the default is the single live result and binds nothing.
        let Some((tag, scope)) = cases.iter().next() else {
            let default = default.expect("erase: erasable match with no arms has a default");
            let expected = m.goal.clone();
            return self.walk(context, default, &expected, None);
        };

        let telescope = m.payload(context, tag)?;
        let labels = scope
            .hint_iter()
            .map(|label| context.fresh(label))
            .collect::<Vec<_>>();
        let vars = labels
            .iter()
            .map(curios_core::Term::free_var)
            .collect::<Vec<_>>();

        // The index is walked here, before the arm's frame: inside it the actual index is refined to its target, which is the very binder being bound.
        let pinned = pinned_by_targets(&case_target_indices(telescope.clone(), &vars));
        for (label, hint) in labels.iter().zip(scope.hint_iter()) {
            let atom = match pinned.position(label) {
                Some(position) => {
                    let index = &m.family.indices[position];
                    let index_type = self.type_of(context, index)?;
                    match self.is_erasable(context, &index_type)? {
                        true => self.unit(),
                        false => emitted!(self.walk(context, index, &index_type, hint)?),
                    }
                }
                None => self.unit(),
            };
            self.environment.bind(label, atom);
        }

        self.in_arm(context, |lowering, context| {
            let Some(expected) = refine_arm(context, m, tag, &labels, &vars)? else {
                return Ok(Outcome::Diverged(curios_anf::Terminator::Unreachable));
            };
            let body = scope.open(&vars.iter().collect::<Vec<_>>());
            lowering.walk(context, &body, &expected, None)
        })
    }

    /// Run `arm` in a frame of its own, as an arm whose case it puts in force is checked, with none of the readings kept for the item in hand ([`Readings`](super::Readings)): there the certifier binds a variable the case solves to its value and reads every type by value, so a type read outside the arm is not the one the certifier reads in it, and one read under the case is not the walk's once the arm is left.
    fn in_arm<T>(
        &mut self,
        context: &mut Reader,
        arm: impl FnOnce(&mut Self, &mut Reader) -> T,
    ) -> T {
        let outer = std::mem::take(&mut self.readings);
        let outcome = context.scoped(|context| arm(self, context));
        self.readings = outer;

        outcome
    }
}

/// Enter the arm of `tag`, its payload under `labels`, as the certifier checked it, and hand back the arm body's expected type: `None` where the scrutinee's indices rule the case out, which the certifier typed nothing of. Typing-only: it touches the reader's frame and emits nothing.
fn refine_arm(
    context: &mut Reader,
    m: &InductMatch<'_>,
    tag: &curios_core::Atom,
    labels: &[curios_core::Free],
    vars: &[curios_core::Term],
) -> Result<Option<curios_core::Term>, Error> {
    debug_assert_eq!(
        labels.len(),
        vars.len(),
        "a binder for each payload variable"
    );
    let entered = context
        .enter_arm(m.family, m.head, tag, labels)
        .map_err(|refusal| Error::reading(m.head, refusal))?;
    if entered.ruled_out {
        return Ok(None);
    }

    Ok(Some(curios_core::goal_at(
        m.goal,
        m.head,
        &m.family.indices,
        &entered.targets,
        &entered.value,
    )))
}

/// Each of `arms`' keys beside the block its arm erased to, `blocks` being those blocks in key order.
fn cases<K: Clone>(
    arms: &[(K, curios_core::Term)],
    blocks: Vec<curios_anf::BlockId>,
) -> Vec<curios_anf::Case<K>> {
    arms.iter()
        .zip(blocks)
        .map(|((key, _), block)| curios_anf::Case {
            key: key.clone(),
            block,
        })
        .collect()
}
