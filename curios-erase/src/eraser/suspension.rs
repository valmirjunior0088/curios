//! The erasure of a description that may suspend: the suspension a forced description answers in place of its value, the test after every force a performance goes on from, and the loop that resumes a suspension through its frames.
//!
//! A bind forces its action and tests what it answers. A value goes on into the continuation, whose description is forced in tail position as it was before descriptions could suspend; a suspension goes back out with the continuation appended to its frames. Resuming one runs what it holds first — the rest of the description that suspended, or a suspension nested in it — then applies the frames in order, and wraps the frames still to run around anything that suspends again rather than concatenating them, so a resume costs what it runs and not the depth it resumes into.
//!
//! The resume loop has no definition a description could name, so it is emitted where it is needed: beside each `Io/advance`, and once beside the entry, which hands the host a suspension it can advance without knowing its frames. A program that never builds a suspension never reaches either, since `curios-anf` takes the value arm of every test in it before anything is optimized.

use {
    super::Eraser,
    crate::{Error, Sorts, inferred, reduced},
    curios_cert::Reader,
    curios_core::Build,
};

/// What a latch's poll answers: `/std/Option`'s family, with `some` where the latch is tripped and `none` where it is not.
#[derive(Debug, Clone, Copy)]
pub struct Polled {
    pub family: curios_anf::FamilyId,
    pub some: curios_anf::ConstructorId,
    pub none: curios_anf::ConstructorId,
}

impl Eraser<'_> {
    /// Bind `rhs` in the innermost open block and hand back its value.
    pub fn let_atom(&mut self, rhs: curios_anf::Rhs) -> curios_anf::Atom {
        curios_anf::Atom::Value(self.builder.let_value(None, rhs))
    }

    fn suspension(
        &mut self,
        operation: curios_anf::SuspensionOperation,
        operands: Vec<curios_anf::Atom>,
    ) -> curios_anf::Atom {
        self.let_atom(curios_anf::Rhs::Suspension {
            operation,
            operands,
        })
    }

    pub fn applied(
        &mut self,
        callee: curios_anf::Atom,
        arguments: Vec<curios_anf::Atom>,
    ) -> curios_anf::Atom {
        self.let_atom(curios_anf::Rhs::Apply { callee, arguments })
    }

    /// Force a description: apply the closure it erased to at no arguments.
    fn forced(&mut self, description: curios_anf::Atom) -> curios_anf::Atom {
        self.applied(description, Vec::new())
    }

    /// A block of its own, returning what `body` computes in it.
    pub fn block(
        &mut self,
        body: impl FnOnce(&mut Self) -> curios_anf::Atom,
    ) -> curios_anf::BlockId {
        self.builder.open_block();
        let answer = body(self);
        self.builder
            .seal_block(curios_anf::Terminator::Return(answer))
    }

    /// Branch on whether `answer` is a suspension, into the arm `suspended` builds or the one `otherwise` builds.
    ///
    /// The test is bound immediately before the switch, and a caller returns the switch as it is: the shape in which `curios-anf`, finding nothing in the program that can suspend, puts the value arm in the switch's place.
    fn on_suspension(
        &mut self,
        answer: curios_anf::Atom,
        suspended: impl FnOnce(&mut Self) -> curios_anf::Atom,
        otherwise: impl FnOnce(&mut Self) -> curios_anf::Atom,
    ) -> curios_anf::Atom {
        let test = self.suspension(curios_anf::SuspensionOperation::Is, vec![answer]);
        let if_false = self.block(otherwise);
        let if_true = self.block(suspended);
        self.let_atom(curios_anf::Rhs::SwitchBool {
            scrutinee: test,
            if_false,
            if_true,
        })
    }

    /// The handles, the latches and the cancel of `suspension`, read in that order.
    fn waiting(&mut self, suspension: curios_anf::Atom) -> [curios_anf::Atom; 3] {
        [
            curios_anf::SuspensionOperation::On,
            curios_anf::SuspensionOperation::Filled,
            curios_anf::SuspensionOperation::Cancel,
        ]
        .map(|operation| self.suspension(operation, vec![suspension]))
    }

    /// The performance of `Io/suspend(on, tripped, cancel, rest)`: the suspension itself.
    pub fn perform_suspend(
        &mut self,
        on: curios_anf::Atom,
        tripped: curios_anf::Atom,
        cancel: curios_anf::Atom,
        rest: curios_anf::Atom,
    ) -> curios_anf::Atom {
        self.suspension(
            curios_anf::SuspensionOperation::New,
            vec![on, tripped, cancel, rest],
        )
    }

    /// The performance of `Io/bind(action, continuation)`: force the action, then force what the continuation makes of its value in tail position — or, where the action suspended, answer that suspension with the continuation as its last frame.
    pub fn perform_bind(
        &mut self,
        action: curios_anf::Atom,
        continuation: curios_anf::Atom,
    ) -> curios_anf::Atom {
        let answer = self.forced(action);
        self.on_suspension(
            answer,
            |lowering| {
                lowering.suspension(
                    curios_anf::SuspensionOperation::Carry,
                    vec![answer, continuation],
                )
            },
            |lowering| {
                let next = lowering.applied(continuation, vec![answer]);
                lowering.forced(next)
            },
        )
    }

    /// The performance of `Io/advance(action, done, suspended)`: force the action and hand its value to `done`, or the handles, the latches, the cancel and a description resuming it to `suspended`, forcing the description either makes in tail position.
    pub fn perform_advance(
        &mut self,
        action: curios_anf::Atom,
        done: curios_anf::Atom,
        suspended: curios_anf::Atom,
    ) -> curios_anf::Atom {
        let answer = self.forced(action);
        self.on_suspension(
            answer,
            |lowering| {
                let resume = lowering.resumption();
                let [on, tripped, cancel] = lowering.waiting(answer);
                let rest = lowering.description("io/rest", |lowering| {
                    lowering.applied(curios_anf::Atom::Function(resume), vec![answer])
                });
                let next = lowering.applied(suspended, vec![on, tripped, cancel, rest]);
                lowering.forced(next)
            },
            |lowering| {
                let next = lowering.applied(done, vec![answer]);
                lowering.forced(next)
            },
        )
    }

    /// What the entry hands the host for `answer`, the forced program: its value, or a suspension the host advances without knowing its frames or reading its latches. `polled` is how a latch's poll answers.
    pub fn yield_to_host(&mut self, answer: curios_anf::Atom, polled: Polled) -> curios_anf::Atom {
        self.on_suspension(
            answer,
            |lowering| {
                let resume = lowering.resumption();
                let surface = lowering.surfacing(resume, polled);
                lowering.applied(curios_anf::Atom::Function(surface), vec![answer])
            },
            |_| answer,
        )
    }

    /// The family `option`, a type of `/sys/Option`, is at the sorts its instance states, and its two constructors: what a latch's poll answers, and what a host call's option crosses as.
    pub fn polled(
        &mut self,
        context: &mut Reader,
        option: &curios_core::Term,
    ) -> Result<Polled, Error> {
        let curios_core::Subterm::InductType(curios_core::InductType {
            name, universes, ..
        }) = &**option
        else {
            unreachable!("erase: an option is its family at an instance")
        };
        let syntax = context.syntax().option;
        let sorts = Sorts::of(&universes.qualities);
        Ok(Polled {
            family: self.induct_family(context, self.named(*name, sorts))?,
            some: self.outcome_constructor(context, (syntax.family, sorts), syntax.some)?,
            none: self.outcome_constructor(context, (syntax.family, sorts), syntax.none)?,
        })
    }

    /// What a poll of a latch the entry's suspension waits on answers: the option of `{}`, whose latches `Io/suspend` takes, at the sort the certifier reads `{}` in.
    pub fn suspended_poll(&mut self, context: &mut Reader) -> Result<Polled, Error> {
        let unit = curios_core::Term::tuple_type_unit();
        let sort = inferred(context, &unit)?;
        let curios_core::Subterm::Sort(curios_core::Sort { quality, level }) =
            &*reduced(context, &sort)?
        else {
            unreachable!("erase: a type's type is a sort")
        };
        let option = curios_core::Term::induct_type_at(
            curios_core::Global::Authored(context.syntax().option.family.qualifier()),
            curios_core::Universes {
                levels: vec![level.clone()],
                qualities: vec![*quality],
            },
            vec![unit],
            Vec::<curios_core::Term>::new(),
        );

        self.polled(context, &option)
    }

    /// `answer`, or where it is a suspension, what `surface` makes of it.
    fn surfaced(
        &mut self,
        surface: curios_anf::FunctionId,
        answer: curios_anf::Atom,
    ) -> curios_anf::Atom {
        self.on_suspension(
            answer,
            |lowering| lowering.applied(curios_anf::Atom::Function(surface), vec![answer]),
            |_| answer,
        )
    }

    /// Whether `latch` is tripped: its poll, read as the option `polled` names and answered as a boolean.
    pub fn tripped(&mut self, latch: curios_anf::Atom, polled: Polled) -> curios_anf::Atom {
        let poll = self.let_atom(curios_anf::Rhs::Cell {
            operation: curios_anf::CellOperation::Poll {
                some: polled.some,
                none: polled.none,
            },
            operands: vec![latch],
        });
        let untripped = self.block(|lowering| lowering.boolean(false));
        let tripped = self.block(|lowering| lowering.boolean(true));

        self.let_atom(curios_anf::Rhs::MatchVariant {
            family: polled.family,
            scrutinee: poll,
            arms: vec![curios_anf::VariantArm {
                constructor: polled.none,
                bindings: Vec::new(),
                block: untripped,
            }],
            default: Some(tripped),
        })
    }

    /// Whether a latch of `latches` is tripped: a scan over them, polling each in turn and stopping at the first tripped one.
    fn any_tripped(&mut self, latches: curios_anf::Atom, polled: Polled) -> curios_anf::Atom {
        let scan = self.builder.reserve_function();
        let held = self.builder.value(None);
        let element = self.builder.value(None);
        let suffix = self.builder.value(None);
        let body = self.block(|lowering| {
            let empty = lowering.block(|lowering| lowering.boolean(false));
            let cons = lowering.block(|lowering| {
                let poll = lowering.let_atom(curios_anf::Rhs::Cell {
                    operation: curios_anf::CellOperation::Poll {
                        some: polled.some,
                        none: polled.none,
                    },
                    operands: vec![curios_anf::Atom::Value(element)],
                });
                let untripped = lowering.block(|lowering| {
                    lowering.applied(
                        curios_anf::Atom::Function(scan),
                        vec![curios_anf::Atom::Value(suffix)],
                    )
                });
                let tripped = lowering.block(|lowering| lowering.boolean(true));
                lowering.let_atom(curios_anf::Rhs::MatchVariant {
                    family: polled.family,
                    scrutinee: poll,
                    arms: vec![curios_anf::VariantArm {
                        constructor: polled.none,
                        bindings: Vec::new(),
                        block: untripped,
                    }],
                    default: Some(tripped),
                })
            });
            lowering.let_atom(curios_anf::Rhs::UnconsSequence {
                grain: curios_anf::SequenceGrain::List,
                scrutinee: curios_anf::Atom::Value(held),
                empty,
                cons: curios_anf::UnconsSequenceStep {
                    element,
                    suffix,
                    block: cons,
                },
            })
        });
        self.builder
            .define_function(scan, Some("io/any_tripped".to_string()), vec![held], body);
        // Part of surfacing a suspension, which runs a performance: no definition's evaluation.
        self.builder.assign_role(scan, curios_anf::Role::Machinery);
        self.builder.let_functions(vec![scan]);
        self.applied(curios_anf::Atom::Function(scan), vec![latches])
    }

    fn boolean(&mut self, value: bool) -> curios_anf::Atom {
        curios_anf::Atom::Constant(self.builder.constant(curios_anf::Constant::Bool(value)))
    }

    /// Define a description named `name` in the innermost open block, its performance what `body` computes, and hand it back.
    pub fn description(
        &mut self,
        name: &str,
        body: impl FnOnce(&mut Self) -> curios_anf::Atom,
    ) -> curios_anf::Atom {
        let function = self.builder.reserve_function();
        let block = self.block(body);
        self.builder
            .define_function(function, Some(name.to_string()), Vec::new(), block);
        self.builder
            .assign_role(function, curios_anf::Role::Performance);
        self.builder.let_functions(vec![function]);
        curios_anf::Atom::Function(function)
    }

    /// Define the resume loop in the innermost open block and hand back `resume(suspension)`: run what the suspension holds first, then its frames through `frames(answer, pending)`, which applies each in turn and wraps those still pending around whatever suspends.
    fn resumption(&mut self) -> curios_anf::FunctionId {
        let resume = self.builder.reserve_function();
        let frames = self.builder.reserve_function();

        let suspension = self.builder.value(None);
        let held = curios_anf::Atom::Value(suspension);
        let body = self.block(|lowering| {
            let next = lowering.suspension(curios_anf::SuspensionOperation::Next, vec![held]);
            let test = lowering.suspension(curios_anf::SuspensionOperation::Is, vec![next]);
            let if_false = lowering.block(|lowering| lowering.forced(next));
            let if_true = lowering
                .block(|lowering| lowering.applied(curios_anf::Atom::Function(resume), vec![next]));
            let first = lowering.let_atom(curios_anf::Rhs::SwitchBool {
                scrutinee: test,
                if_false,
                if_true,
            });
            let pending = lowering.suspension(curios_anf::SuspensionOperation::Frames, vec![held]);
            lowering.applied(curios_anf::Atom::Function(frames), vec![first, pending])
        });
        self.builder.define_function(
            resume,
            Some("io/resume".to_string()),
            vec![suspension],
            body,
        );

        let answer = self.builder.value(None);
        let pending = self.builder.value(None);
        let body = self.block(|lowering| {
            let answered = curios_anf::Atom::Value(answer);
            let empty = lowering.block(|_| answered);
            let frame = lowering.builder.value(None);
            let later = lowering.builder.value(None);
            let cons = lowering.block(|lowering| {
                lowering.on_suspension(
                    answered,
                    |lowering| {
                        let [on, tripped, cancel] = lowering.waiting(answered);
                        lowering.suspension(
                            curios_anf::SuspensionOperation::Build,
                            vec![
                                on,
                                tripped,
                                cancel,
                                answered,
                                curios_anf::Atom::Value(pending),
                            ],
                        )
                    },
                    |lowering| {
                        let next = lowering.applied(curios_anf::Atom::Value(frame), vec![answered]);
                        let resumed = lowering.forced(next);
                        lowering.applied(
                            curios_anf::Atom::Function(frames),
                            vec![resumed, curios_anf::Atom::Value(later)],
                        )
                    },
                )
            });
            lowering.let_atom(curios_anf::Rhs::UnconsSequence {
                grain: curios_anf::SequenceGrain::List,
                scrutinee: curios_anf::Atom::Value(pending),
                empty,
                cons: curios_anf::UnconsSequenceStep {
                    element: frame,
                    suffix: later,
                    block: cons,
                },
            })
        });
        self.builder.define_function(
            frames,
            Some("io/frames".to_string()),
            vec![answer, pending],
            body,
        );
        // What runs a performance, and so no part of any definition's evaluation: a suspension resumed through its frames may never stop resuming.
        for function in [resume, frames] {
            self.builder
                .assign_role(function, curios_anf::Role::Machinery);
        }

        self.builder.let_functions(vec![resume, frames]);
        resume
    }

    /// Define `surface(suspension)` in the innermost open block: the suspension around no frames, with a rest that resumes it through `resume` and a cancel that performs its own, each surfacing in turn whatever suspension it answers.
    ///
    /// A suspension whose latch is already tripped is resumed here instead, and what it answers surfaced in turn: the host reads no latch, and the rest can go on at once, so a yield costs no turn of the host. Nothing of the program runs while the host waits, so a latch still empty stays so.
    fn surfacing(
        &mut self,
        resume: curios_anf::FunctionId,
        polled: Polled,
    ) -> curios_anf::FunctionId {
        let surface = self.builder.reserve_function();
        let suspension = self.builder.value(None);
        let held = curios_anf::Atom::Value(suspension);
        let body = self.block(|lowering| {
            let [on, tripped, cancel] = lowering.waiting(held);
            let woken = lowering.any_tripped(tripped, polled);
            let waiting = lowering.block(|lowering| {
                let rest = lowering.description("io/rest", |lowering| {
                    let answer = lowering.applied(curios_anf::Atom::Function(resume), vec![held]);
                    lowering.surfaced(surface, answer)
                });
                let cancel = lowering.description("io/cancel", |lowering| {
                    let answer = lowering.forced(cancel);
                    lowering.surfaced(surface, answer)
                });
                let none = lowering.let_atom(curios_anf::Rhs::Sequence {
                    operation: curios_anf::SequenceOp::ListBuild,
                    operands: Vec::new(),
                });
                lowering.suspension(
                    curios_anf::SuspensionOperation::Build,
                    vec![on, tripped, cancel, rest, none],
                )
            });
            let ready = lowering.block(|lowering| {
                let answer = lowering.applied(curios_anf::Atom::Function(resume), vec![held]);
                lowering.surfaced(surface, answer)
            });
            lowering.let_atom(curios_anf::Rhs::SwitchBool {
                scrutinee: woken,
                if_false: waiting,
                if_true: ready,
            })
        });
        self.builder.define_function(
            surface,
            Some("io/surface".to_string()),
            vec![suspension],
            body,
        );
        self.builder
            .assign_role(surface, curios_anf::Role::Machinery);
        self.builder.let_functions(vec![surface]);
        surface
    }
}
