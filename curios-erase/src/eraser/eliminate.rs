//! Eliminations: the semantic identity each Core elimination selects.
//!
//! Each Core elimination erases to its most precise erased form — `SwitchBool`, `Switch` (a `Nat` case split's too, one key and a default), first-class `UnconsSequence` over the sequence itself, one peel, and schema-carrying `MatchVariant` whose arms bind the payload directly. A sequence's peel names no read: how a sequence is taken apart belongs to the lowering that performs it, and a match's erasure names no index, window or length at all — see [A lowering names the elimination it performs](../../../documentation/design/compilation/a-lowering-names-the-elimination-it-performs.md).
//!
//! The scrutinee is erased exactly once, and every arm is erased under the refinement it was elaborated under, keyed on the *original* head term: arm bodies were elaborated against reductions keyed on that term, and erasure re-types what it walks, so refining an alias in its place loses them. No elimination therefore re-derives a Core term from its head — the `Nat` case split computes its predecessor from the erased operand, and the sequence forms bind their element and suffix as values the peel fills. `List/fold`'s loop peels its list as a case split does, aliasing its compound operands on the Core side first — a fresh variable defined as the operand, its label mapped to the once-erased atom — so its step reads each once. Arm-side refinement is typing-only: it reproduces the context the arm was elaborated in and emits nothing.

use {
    super::{Demanded, Eraser, Outcome, demanded_type},
    crate::{Error, Sorts, emitted, reduced, registered_family},
    curios_analysis::{case_target_indices, pinned_by_targets},
    curios_cert::{Arm, Reader},
    curios_core::Build,
    curios_num::Natural,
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
    /// The scrutinee's indices as the match states them, which is the arm's own text: what a payload is computed from, so a binder around the match that is named nowhere in that text is read by nothing. The type's own, where the match states no instance.
    indices: &'a [curios_core::Term],
}

impl InductMatch<'_> {
    /// The scrutinee's family as the registry holds it, read by reference.
    fn family<'c>(&self, context: &'c Reader) -> &'c curios_core::InductDecl {
        registered_family(context, &self.family.name)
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
            curios_core::Cases::Induct {
                cases,
                default,
                stated,
                ..
            } => self.erase_induct(context, site, cases, default.as_ref(), stated.as_ref()),
            curios_core::Cases::FreeMonoid { carrier } => match carrier {
                curios_core::Carrier::Nat {
                    empty_case,
                    cons_case,
                } => self.erase_nat_split(context, site, carrier, empty_case, cons_case),
                curios_core::Carrier::List {
                    elem,
                    empty_case,
                    cons_case,
                } => self.erase_seq_split(
                    context,
                    site,
                    carrier,
                    SeqCarrier::List { element: elem },
                    empty_case,
                    cons_case,
                ),
                curios_core::Carrier::Bytes {
                    empty_case,
                    cons_case,
                } => self.erase_seq_split(
                    context,
                    site,
                    carrier,
                    SeqCarrier::Bytes,
                    empty_case,
                    cons_case,
                ),
            },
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

    /// Open a fresh block, erase `body` as the tail of `arm` ([`Eraser::in_arm`]), and seal it — an arm with no payload binders.
    fn bare_arm(
        &mut self,
        context: &mut Reader,
        Site { head, goal, .. }: Site<'_>,
        arm: Arm<'_>,
        body: &curios_core::Term,
    ) -> Result<curios_anf::BlockId, Error> {
        self.builder.open_block();
        let outcome = self.in_arm(
            context,
            (head, goal),
            arm,
            &[],
            |lowering, context, expected| lowering.kept_operand(context, body, expected, None),
        )?;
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

        let if_false = self.bare_arm(
            context,
            site,
            Arm::Literal(&curios_core::Term::intrinsic(curios_core::Intrinsic::Bool(
                false,
            ))),
            false_case,
        )?;
        let if_true = self.bare_arm(
            context,
            site,
            Arm::Literal(&curios_core::Term::intrinsic(curios_core::Intrinsic::Bool(
                true,
            ))),
            true_case,
        )?;

        self.bind_stated(
            context,
            hint,
            curios_anf::Rhs::SwitchBool {
                scrutinee,
                if_false,
                if_true,
            },
            goal,
        )
    }

    /// A sparse dispatch — `Switch`, keyed by its carrier as Core's is: each case stands at its key, and the default past every one of them.
    fn erase_switch(
        &mut self,
        context: &mut Reader,
        site: Site<'_>,
        dispatched: &curios_core::Keys,
        default: &curios_core::Term,
    ) -> Result<Outcome, Error> {
        let Site { head, goal, hint } = site;
        let scrutinee =
            emitted!(self.walk(context, head, &dispatched.carrier(), Some("scrutinee"))?);

        let mut blocks = Vec::new();
        for (literal, body) in dispatched.literals() {
            blocks.push(self.bare_arm(context, site, Arm::Literal(&literal), body)?);
        }
        // A key crosses whole, as the value it is compared with does: Core dispatches on a `Natural` or an `Integer` and so does `curios-anf`'s switch, and which keys a branch table indexes is decided where the table is built. A byte's dispatch is erased as its code's, the erased alphabet's explicit conversion, `ByteToNat`, ahead of a natural's switch.
        let (scrutinee, keys) = match dispatched {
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

        let default = self.bare_arm(context, site, Arm::PastKeys(dispatched), default)?;

        self.bind_stated(
            context,
            hint,
            curios_anf::Rhs::Switch {
                scrutinee,
                keys,
                default,
            },
            goal,
        )
    }

    /// A `Nat` case split: a single-key dispatch whose default computes the predecessor from the erased operand, its successor arm erased under `head = pred + 1`, the refinement it was elaborated under. The predecessor is computed only where the arm reads it — the walk resolves a name through the environment and never walks a reduct, so a predecessor the arm does not mention needs no value.
    fn erase_nat_split(
        &mut self,
        context: &mut Reader,
        site: Site<'_>,
        carrier: &curios_core::Carrier,
        empty_case: &curios_core::Term,
        cons_case: &curios_core::Scope<curios_core::One>,
    ) -> Result<Outcome, Error> {
        let Site { head, goal, hint } = site;
        let head_type = curios_core::Term::intrinsic(curios_core::Intrinsic::NatType);
        let scrutinee = emitted!(self.walk(context, head, &head_type, Some("scrutinee"))?);

        let zero = self.bare_arm(context, site, Arm::Empty(carrier), empty_case)?;

        let pred_hint = cons_case.first_hint().map(str::to_string);
        let pred_label = context.fresh(pred_hint.as_deref());

        self.builder.open_block();
        let outcome = self.in_arm(
            context,
            (head, goal),
            Arm::Generated(carrier),
            &[pred_label],
            |lowering, context, expected| {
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

                let peeled = cons_case.open(&[&curios_core::Term::free_var(&pred_label)]);
                lowering.kept_operand(context, &peeled, expected, None)
            },
        )?;
        let default = self.seal(outcome);

        self.bind_stated(
            context,
            hint,
            curios_anf::Rhs::Switch {
                scrutinee,
                keys: curios_anf::Keys::Nat(vec![curios_anf::Case {
                    key: Natural::zero(),
                    block: zero,
                }]),
                default,
            },
            goal,
        )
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
            self.in_body(|lowering| lowering.walk(context, &body, result, None))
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

        self.bind_stated(
            context,
            hint,
            curios_anf::Rhs::Apply {
                callee: curios_anf::Atom::Function(turn),
                arguments: vec![list, initial],
            },
            result,
        )
    }

    /// A `List`/`Bytes` case split: a first-class `UnconsSequence` binding the element and the suffix. It hands the reads to explication (`curios-explicate`'s `explicate_peel`) rather than emitting them, which is what keeps a window's operand convention out of this crate.
    ///
    /// The peel binds *names* for the element and the suffix rather than writing `get`/`slice` terms into the arm and letting the walk typecheck them. That is a typing requirement, not a style choice: both reads are bounded operations, and the bound each would carry — `0 < len` for the element, `1 <= len` for the window — is exactly what the dispatch establishes, so at the point the terms would be constructed there is no proof to hand them.
    ///
    /// The binders are opaque assumptions of the element and sequence types rather than the reads themselves, so the connection back to the scrutinee is restored by the refinement the arm was elaborated under: it is erased under `head = [element, ..suffix]`. Erasure re-types what it walks, and a proof in the arm may need the scrutinee at its case — `len(suffix) < len(head)` is decided only there.
    fn erase_seq_split(
        &mut self,
        context: &mut Reader,
        site: Site<'_>,
        eliminated: &curios_core::Carrier,
        carrier: SeqCarrier<'_>,
        empty_case: &curios_core::Term,
        cons_case: &curios_core::Scope<curios_core::Two>,
    ) -> Result<Outcome, Error> {
        let Site { head, goal, hint } = site;
        let head_type = carrier.sequence_type();
        let sequence = emitted!(self.walk(context, head, &head_type, Some("scrutinee"))?);

        let empty = self.bare_arm(context, site, Arm::Empty(eliminated), empty_case)?;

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
        let outcome = self.in_arm(
            context,
            (head, goal),
            Arm::Generated(eliminated),
            &[element_label, suffix_label],
            |lowering, context, expected| {
                // An element is a read no producer names the carrier of, so it states the register its element type names.
                lowering.state(context, element, &carrier.element_type())?;

                let peeled = cons_case.open(&[
                    &curios_core::Term::free_var(&element_label),
                    &curios_core::Term::free_var(&suffix_label),
                ]);
                lowering.kept_operand(context, &peeled, expected, None)
            },
        )?;
        let cons_block = self.seal(outcome);

        self.bind_stated(
            context,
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
            goal,
        )
    }

    /// A nominal inductive elimination — a schema-carrying `MatchVariant` whose arms bind the payload positionally. A constructor with no arm is covered by the default or, absent one, trapped by an `Unreachable` arm; an erasable (proof/type) scrutinee has no runtime tag and reduces to its single live arm. A vacuous elimination (no arms, no default) is unreachable code and diverges without erasing the head.
    fn erase_induct(
        &mut self,
        context: &mut Reader,
        site: Site<'_>,
        cases: &[(curios_core::Atom, curios_core::InductArm)],
        default: Option<&curios_core::Term>,
        stated: Option<&curios_core::Term>,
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
        let indices = match stated.map(|stated| &**stated) {
            Some(curios_core::Subterm::InductType(stated)) => &stated.indices,
            _ => &family.indices,
        };
        let m = InductMatch {
            head,
            goal,
            family,
            indices,
        };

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
            .map(|default| self.bare_arm(context, site, Arm::Otherwise, default))
            .transpose()?;

        self.bind_stated(
            context,
            hint,
            curios_anf::Rhs::MatchVariant {
                family,
                scrutinee,
                arms,
                default,
            },
            goal,
        )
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
        let outcome = self.in_arm(
            context,
            (m.head, m.goal),
            Arm::Constructor {
                family: m.family,
                tag,
            },
            &labels,
            |lowering, context, expected| {
                // A payload is a read no producer names the carrier of — a polymorphic slot hands back a reference — so each binder states what its type says of it at this instantiation, which the arm's frame now assumes.
                for (var, value) in &kept {
                    let type_ = lowering.type_of(context, var)?;
                    lowering.state(context, *value, &type_)?;
                }
                let body = scope.open(&vars.iter().collect::<Vec<_>>());
                lowering.kept_operand(context, &body, expected, None)
            },
        )?;
        let block = self.seal(outcome);

        Ok(curios_anf::VariantArm {
            constructor,
            bindings,
            block,
        })
    }

    /// A match on an erasable (proof/type) scrutinee: no runtime tag, so the subsingleton elimination reduces to its single live arm, erased inline in the current block. The head is never erased (it is a dropped value), and neither is the constructor it stood for, so a payload binder the index targets pin resolves to the index the match states at the position that pins it, computed only where the arm names the binder, which is every payload of a match into data. A match into a proposition is walked nowhere, its value being a proof.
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
            return self.kept_operand(context, default, &expected, None);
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
        for (position, (label, hint)) in labels.iter().zip(scope.hint_iter()).enumerate() {
            // Left unbound, never bound to a stand-in: a read this missed stops the compiler rather than answering a value the program did not compute.
            if !scope.body().uses(position) {
                continue;
            }
            let index = pinned
                .position(label)
                .expect("erase: an index pins each payload of a proposition matched into data");
            let index = &m.indices[index];
            let index_type = self.type_of(context, index)?;
            // Computed where a kept position first reads it, and once: the arm names the payload in its types and its proofs as well, so a side they alone name is computed by nothing, as is one only a branch not taken reads.
            let value = self.builder.value(hint.map(str::to_string));
            self.builder.open_block();
            // No one wrote the index here: the elaborator found it, as it finds a hidden argument.
            let computed = self.in_block(|lowering| {
                lowering.in_hidden(true, |lowering| {
                    lowering.kept_operand(context, index, &index_type, None)
                })
            })?;
            let init = self.seal(computed);
            let group = self.builder.rec_group(Vec::new(), vec![(value, init)]);
            self.builder.let_rec(group);
            self.environment.bind(label, curios_anf::Atom::Value(value));
        }

        self.in_arm(
            context,
            (m.head, m.goal),
            Arm::Constructor {
                family: m.family,
                tag,
            },
            &labels,
            |lowering, context, expected| {
                let body = scope.open(&vars.iter().collect::<Vec<_>>());
                lowering.kept_operand(context, &body, expected, None)
            },
        )
    }

    /// Run `arm` in a frame of its own, as an arm whose case it puts in force is checked, with none of the readings kept for the item in hand ([`Readings`](super::Readings)): there the certifier binds a variable the case solves to its value and reads every type by value, so a type read outside the arm is not the one the certifier reads in it, and one read under the case is not the walk's once the arm is left.
    ///
    /// An arm no value takes is one the certifier typed nothing of, or refused and withdrew the refusal of, so nothing in it is read: it is the unreachable block it runs as.
    fn in_arm(
        &mut self,
        context: &mut Reader,
        (head, goal): (&curios_core::Term, &curios_core::Term),
        arm: Arm<'_>,
        binders: &[curios_core::Free],
        read: impl FnOnce(&mut Self, &mut Reader, &curios_core::Term) -> Result<Outcome, Error>,
    ) -> Result<Outcome, Error> {
        let outer = std::mem::take(&mut self.readings);
        let entered = self.in_block(|lowering| {
            context.arm(
                head,
                goal,
                arm,
                binders,
                lowering.withdrew,
                |context, expected| read(lowering, context, expected),
            )
        });
        self.readings = outer;

        match entered.map_err(|refusal| Error::reading(head, refusal))? {
            Some(outcome) => outcome,
            None => Ok(Outcome::Diverged(curios_anf::Terminator::Unreachable)),
        }
    }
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
