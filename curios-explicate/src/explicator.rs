//! The walk that decides what to write: one pass over the erased arena, statement by statement and block by block, in continuation-passing order.
//!
//! Every method here answers "what does this construct become", and hands the answer to the [`Explication`] that writes it or the [`Layout`](super::Layout) that shapes it. The split is what keeps this file about control flow alone — nothing below mints a CPS value or lays out a row, and nothing there descends into a block.

use {
    super::{
        Explication, FamilyEncoding, KnotMember, ScalarExplication, SequenceExplication,
        SequenceFacts, box_op, cell_op, operation_explication, sequence_census,
        sequence_explication, sequence_len_op,
    },
    curios_abi::ForeignFunction,
    curios_common::recurse,
    curios_num::Natural,
    std::{
        collections::{BTreeMap, BTreeSet},
        sync::Arc,
    },
};

pub struct Explicator<'a> {
    source: &'a curios_anf::Module,
    /// Whether a call of each source function, its result unread, may simply not happen, and given which of the values it applies — the conjunction of the carried termination verdict and this stage's effect summary.
    droppable: BTreeMap<curios_anf::FunctionId, Option<BTreeSet<curios_anf::ValueId>>>,
    /// Use counts over the finished arena, read only to decline writing a binding nothing reads. The module does not change during explication, so one analysis taken at entry stays exact throughout.
    analysis: curios_anf::Analysis,
    /// The sequence-usage census's verdicts, read at every construction site to settle the stores into indexed-only fields.
    facts: SequenceFacts,
    /// The CPS module being built, and what each erased name has become in it.
    explication: Explication<'a>,
    /// The step every bind's suspension arm calls, built at the first and bound at the top of the entry.
    carry: Option<curios_cps::FunctionId>,
    /// The step every host call answered later suspends through, built and bound as `carry` is.
    later: Option<curios_cps::FunctionId>,
    /// The top-level statements explicated by need ([`explicated_by_need`]).
    by_need: BTreeSet<curios_anf::StatementId>,
}

/// What runs when a knot's member is first forced.
#[derive(Clone, Copy)]
enum Initializer {
    /// A recursive group's computed member: its block.
    Block(curios_anf::BlockId),
    /// A top-level statement explicated by need: the statement, which binds the member it computes.
    Statement(curios_anf::StatementId),
}

/// The top-level statements a program computes where it first reads them: each `let` that computes ([`curios_anf::Rhs::computes`]), and each that reads a value one before it binds or a top-level group's computed member, which binding it where it stands would force. Every other is bound where it stands: an alias or a construction over what is bound ahead can neither diverge nor trap, so no program tells it from one computed by need.
fn explicated_by_need(source: &curios_anf::Module) -> BTreeSet<curios_anf::StatementId> {
    let mut by_need = BTreeSet::new();
    let mut needed = BTreeSet::new();
    for &item in source.items() {
        match source.statement(item).expect("live item") {
            curios_anf::Statement::Let { result, rhs } => {
                let reads_needed = rhs.operands().iter().any(
                    |atom| matches!(atom, curios_anf::Atom::Value(value) if needed.contains(value)),
                );
                if rhs.computes() || reads_needed {
                    by_need.insert(item);
                    needed.insert(*result);
                }
            }
            curios_anf::Statement::Rec { group } => {
                let group = source.rec_group(*group).expect("live group");
                needed.extend(group.values.iter().map(|member| member.value));
            }
            curios_anf::Statement::Functions { .. } => {}
        }
    }
    by_need
}

/// Where a `let` stands in its block: the value it binds, and what follows it — the statements after it, the terminator closing the block and the continuation the block delivers to. What a binding becomes is read off all four together: one nothing follows but its own return delivers straight to the target, and every other opens a continuation for the rest.
#[derive(Clone, Copy)]
struct Site<'a> {
    result: curios_anf::ValueId,
    rest: &'a [curios_anf::StatementId],
    terminator: &'a curios_anf::Terminator,
    target: curios_cps::ContinuationId,
}

impl<'a> Explicator<'a> {
    /// Open an explication over a verified arena module: the two analyses it consults are taken once here, because the module does not change while it runs.
    pub fn new(source: &'a curios_anf::Module) -> Self {
        Self {
            source,
            droppable: curios_anf::droppable_functions(source),
            analysis: curios_anf::Analysis::analyze(source),
            facts: sequence_census(source),
            explication: Explication::new(source),
            carry: None,
            later: None,
            by_need: explicated_by_need(source),
        }
    }

    /// Run explication and hand over the CPS module it built.
    pub fn finish(mut self) -> curios_cps::Module {
        let main = self.explication.reserve_function();
        let return_cont = self.explication.reserve_continuation();
        let entry = self
            .source
            .entry()
            .expect("a finalized module has an entry");
        let entry = self.source.block(entry).expect("live entry block").clone();
        let mut statements: Vec<curios_anf::StatementId> = self.source.items().to_vec();
        statements.extend(&entry.statements);
        let mut body = self.explicate_statements(&statements, &entry.terminator, return_cont);
        // Each closes over nothing, so binding it ahead of everything puts it in scope of every bind and every call.
        for step in [self.carry, self.later].into_iter().flatten() {
            body = self.explication.add_node(curios_cps::Node::LetFun {
                functions: vec![step],
                body,
            });
        }
        self.explication.define_function(
            main,
            curios_cps::Function {
                lineage: None,
                debug_name: Some("main".into()),
                params: Vec::new(),
                return_cont,
                body,
                // The entry is the program; nothing calls it, so whether it could be dropped is not a question.
                droppable: curios_cps::Droppable::Never,
                terminates: false,
            },
        );
        self.explication.set_entry(main);

        let module = self.explication.into_module();
        module
            .verify_unsettled()
            .unwrap_or_else(|error| panic!("explication produced invalid CPS: {error}"));
        module
    }
}

impl Explicator<'_> {
    /// Explicate a block so its result is delivered to `target`.
    fn explicate_block(
        &mut self,
        block: curios_anf::BlockId,
        target: curios_cps::ContinuationId,
    ) -> curios_cps::NodeId {
        let block: curios_anf::Block = self.source.block(block).expect("live block").clone();
        self.explicate_statements(&block.statements, &block.terminator, target)
    }

    /// Explicate a statement suffix closed by `terminator`, delivering to `target`.
    pub fn explicate_statements(
        &mut self,
        statements: &[curios_anf::StatementId],
        terminator: &curios_anf::Terminator,
        target: curios_cps::ContinuationId,
    ) -> curios_cps::NodeId {
        recurse(|| self.explicate_statements_within(statements, terminator, target))
    }

    fn explicate_statements_within(
        &mut self,
        statements: &[curios_anf::StatementId],
        terminator: &curios_anf::Terminator,
        target: curios_cps::ContinuationId,
    ) -> curios_cps::NodeId {
        // A statement forces the members it reads that its path has not, right before it runs: a member is computed where it is read, so a path that does not read it does not compute it.
        let Some((&first, rest)) = statements.split_first() else {
            let members = self.explication.unforced_members(terminator.atoms());
            return self.with_cell_reads(members, |explicator| {
                explicator.explicate_terminator(terminator, target)
            });
        };
        if self.by_need.contains(&first)
            && let Some(&curios_anf::Statement::Let { result, .. }) = self.source.statement(first)
        {
            return self.explicate_knot(
                &[],
                &[(result, Initializer::Statement(first))],
                rest,
                terminator,
                target,
            );
        }
        self.explicate_statement(first, rest, terminator, target)
    }

    /// Explicate `statement` where it stands, forcing first each member it reads that its path has not, and then `rest`.
    fn explicate_statement(
        &mut self,
        statement: curios_anf::StatementId,
        rest: &[curios_anf::StatementId],
        terminator: &curios_anf::Terminator,
        target: curios_cps::ContinuationId,
    ) -> curios_cps::NodeId {
        let statement = self
            .source
            .statement(statement)
            .expect("live statement")
            .clone();
        let members = match &statement {
            curios_anf::Statement::Let { rhs, .. } => {
                self.explication.unforced_members(rhs.operands())
            }
            curios_anf::Statement::Functions { .. } | curios_anf::Statement::Rec { .. } => {
                Vec::new()
            }
        };
        self.with_cell_reads(members, |explicator| match statement {
            curios_anf::Statement::Let { result, rhs } => explicator.explicate_let(
                &rhs,
                Site {
                    result,
                    rest,
                    terminator,
                    target,
                },
            ),
            curios_anf::Statement::Functions { functions } => {
                let functions = explicator.explicate_function_group(&functions);
                let body = explicator.explicate_statements(rest, terminator, target);
                explicator
                    .explication
                    .add_node(curios_cps::Node::LetFun { functions, body })
            }
            curios_anf::Statement::Rec { group } => {
                explicator.explicate_rec_group(group, rest, terminator, target)
            }
        })
    }

    fn explicate_terminator(
        &mut self,
        terminator: &curios_anf::Terminator,
        target: curios_cps::ContinuationId,
    ) -> curios_cps::NodeId {
        match terminator {
            curios_anf::Terminator::Return(atom) => {
                let atom = self.explication.explicate_atom(*atom);
                self.explication.jump(target, vec![atom])
            }
            curios_anf::Terminator::Halt { foreign, operands } => {
                let function = self
                    .source
                    .foreign(*foreign)
                    .expect("live foreign row")
                    .clone();
                let args = operands
                    .iter()
                    .map(|&atom| self.explication.explicate_atom(atom))
                    .collect();
                self.explication
                    .add_node(curios_cps::Node::Halt { function, args })
            }
            curios_anf::Terminator::Unreachable => {
                self.explication.add_node(curios_cps::Node::Unreachable)
            }
        }
    }

    /// What a call of `arena` must hand it to go, its result unread, over the values explication bound for what it applies: one explicated to no value of its own is one no call can hand, and the function is then kept.
    fn droppable(&self, arena: curios_anf::FunctionId) -> curios_cps::Droppable {
        let given = self
            .droppable
            .get(&arena)
            .expect("the summary has a row for every live function");
        let Some(given) = given else {
            return curios_cps::Droppable::Never;
        };
        given
            .iter()
            .map(|&value| match self.explication.explicated(value) {
                Some(curios_cps::Atom::Value(explicated)) => Some(*explicated),
                _ => None,
            })
            .collect::<Option<_>>()
            .map_or(curios_cps::Droppable::Never, curios_cps::Droppable::Given)
    }

    /// Reserve every function of a group before defining any, so a member body can reference itself and its siblings; return the CPS ids in group order.
    fn explicate_function_group(
        &mut self,
        functions: &[curios_anf::FunctionId],
    ) -> Vec<curios_cps::FunctionId> {
        let ids: Vec<curios_cps::FunctionId> = functions
            .iter()
            .map(|&arena| self.explication.bind_function(arena))
            .collect();
        for (&arena, &id) in functions.iter().zip(&ids) {
            self.define_function(arena, id);
        }
        ids
    }

    /// Define a reserved CPS function from its arena function. A body that reads a knot's computed member forces it where it reads it, at call time, unless the path that binds the function forced it already, whose value the body then captures.
    fn define_function(&mut self, arena: curios_anf::FunctionId, id: curios_cps::FunctionId) {
        let function: curios_anf::Function =
            self.source.function(arena).expect("live function").clone();
        let return_cont = self.explication.reserve_continuation();
        let params = function
            .params
            .iter()
            .map(|&param| self.explication.bind_value(param))
            .collect();
        let explicating = self.explication.explicating(function.lineage);
        let body = self.explicate_block(function.body, return_cont);
        self.explication.explicating(explicating);
        self.explication.define_function(
            id,
            curios_cps::Function {
                lineage: function.lineage,
                debug_name: function.debug_name.clone(),
                params,
                return_cont,
                body,
                droppable: self.droppable(arena),
                terminates: function.total,
            },
        );
    }

    /// Explicate a recursive group by its shape: a function-only group is a plain `LetFun` (erasure emits `Functions` for those, so this is totality); any group with a computed member is a knot tied through cells (see [`Explicator::explicate_knot`]), its function members bound beside the cells.
    fn explicate_rec_group(
        &mut self,
        group: curios_anf::RecGroupId,
        rest: &[curios_anf::StatementId],
        terminator: &curios_anf::Terminator,
        target: curios_cps::ContinuationId,
    ) -> curios_cps::NodeId {
        let mut group: curios_anf::RecGroup =
            self.source.rec_group(group).expect("live group").clone();

        // Drop computed members never referenced outside their own initializer: nothing would ever force them.
        group.values.retain(|member| {
            self.source
                .member_used_outside_init(member.value, member.init)
        });

        if group.values.is_empty() {
            let functions = self.explicate_function_group(&group.functions);
            let body = self.explicate_statements(rest, terminator, target);
            return self
                .explication
                .add_node(curios_cps::Node::LetFun { functions, body });
        }

        let values: Vec<(curios_anf::ValueId, Initializer)> = group
            .values
            .iter()
            .map(|member| (member.value, Initializer::Block(member.init)))
            .collect();
        self.explicate_knot(&group.functions, &values, rest, terminator, target)
    }

    /// Tie a knot by need: a recursive group's, `functions` beside its computed `values`, or a top-level statement's, a knot of its own. Every computed member gets an empty write-once result cell, a box holding what forcing it does next, a cycle function and a forcing function. All storage is made before closures are bound, each box holding its member's cycle, and every box is set to its member's initializer before any forcing read. The force answers a filled result; otherwise it reads the box, sets the cycle there, runs what it read and fills the result, so a force that reaches its own member again runs the cycle and reports `Cycle`. A read of a member calls its force right before the statement that reads it, on each path that reads it and no earlier on it (see [`Explicator::with_cell_reads`]), so an arm that does not read a member does not compute it.
    ///
    /// Forcing on first use is what the language means by a recursive value and by a top-level one, and what the compile-time evaluator does for a closed knot and an item — `force_toplevel` treats either as a CAF with a cycle guard — so the erased program agrees with both on every forward reference, whatever the verifier can or cannot see through. What makes by need *sound* is that an initializer performs no effect, in a group or at the top level, since a term of a type that is no `Io` runs none (`documentation/design/theory/effects-are-descriptions-and-the-carrier-has-no-eliminator.md`): running it later, or not at all, is unobservable, and the only behaviours forcing can move are a trap and divergence, which it only delays.
    ///
    /// Function members are explicated before any member is forced, so each forces what it reads at its own read, as any function does (see [`Explicator::define_function`]), and a member that forward-references a computed value is served by the cell however it is reached — called directly, escaped as a closure, or copied by a later pass into a closure the initializers build. That uniformity is the point: patching only *escaping* member closures at a ready point would miss a closure born inside an initializer that merely *calls* a member — `wrap((n) => helper(n))` beside `helper(n) = first(n)` — which would capture the computed value before it exists, where nothing below the CPS verifier's lexical scope rules could see it.
    fn explicate_knot(
        &mut self,
        functions: &[curios_anf::FunctionId],
        values: &[(curios_anf::ValueId, Initializer)],
        rest: &[curios_anf::StatementId],
        terminator: &curios_anf::Terminator,
        target: curios_cps::ContinuationId,
    ) -> curios_cps::NodeId {
        let members: Vec<KnotMember> = values
            .iter()
            .map(|&(value, _)| {
                let knot = KnotMember {
                    result: self.explication.add_value(None),
                    next: self.explication.add_value(None),
                    cycle: self.explication.reserve_function(),
                    force: self.explication.reserve_function(),
                };
                self.explication.note_knot_member(value, knot);
                knot
            })
            .collect();
        for (&(value, _), knot) in values.iter().zip(&members) {
            let hint = self.explication.arena_value_name(value);
            self.explication.define_cycle(*knot, hint.clone());
            self.explication.define_force(*knot, hint);
        }

        // The members are in the map before any body below is explicated, so a read of a computed sibling — from a function member, a thunk, or the rest — forces it where it stands.
        let functions = self.explicate_function_group(functions);
        let thunks: Vec<curios_cps::FunctionId> = values
            .iter()
            .map(|&(value, init)| self.define_thunk(value, init))
            .collect();

        let mut body = self.explicate_statements(rest, terminator, target);

        // Set every box to its initializer before the body can force any member.
        for (knot, thunk) in members.iter().zip(&thunks).rev() {
            let after_set = self.explication.reserve_continuation();
            self.explication.define_continuation(
                after_set,
                curios_cps::Continuation {
                    lineage: self.explication.lineage(),
                    debug_name: Some("knot/set".into()),
                    params: Vec::new(),
                    body,
                    terminates: false,
                },
            );
            let set = self.explication.add_node(curios_cps::Node::Box {
                op: curios_cps::BoxOp::Set,
                args: vec![
                    curios_cps::Atom::Value(knot.next),
                    curios_cps::Atom::Fun(*thunk),
                ],
                return_to: after_set,
            });
            body = self.explication.add_node(curios_cps::Node::LetCont {
                continuations: vec![after_set],
                body: set,
            });
        }

        // Binding order, outside in: the cycle functions, which capture nothing; the cells and the boxes, each box holding its cycle; the force functions, which capture only that storage; the function members, which call the force functions; the thunks, which call both.
        body = self.explication.add_node(curios_cps::Node::LetFun {
            functions: thunks,
            body,
        });
        if !functions.is_empty() {
            body = self
                .explication
                .add_node(curios_cps::Node::LetFun { functions, body });
        }
        body = self.explication.add_node(curios_cps::Node::LetFun {
            functions: members.iter().map(|knot| knot.force).collect(),
            body,
        });
        for knot in members.iter().rev() {
            let box_bound = self.explication.reserve_continuation();
            self.explication.define_continuation(
                box_bound,
                curios_cps::Continuation {
                    lineage: self.explication.lineage(),
                    debug_name: Some("knot/box".into()),
                    params: vec![knot.next],
                    body,
                    terminates: false,
                },
            );
            let made = self.explication.add_node(curios_cps::Node::Box {
                op: curios_cps::BoxOp::New,
                args: vec![curios_cps::Atom::Fun(knot.cycle)],
                return_to: box_bound,
            });
            body = self.explication.add_node(curios_cps::Node::LetCont {
                continuations: vec![box_bound],
                body: made,
            });
            let bound = self.explication.reserve_continuation();
            self.explication.define_continuation(
                bound,
                curios_cps::Continuation {
                    lineage: self.explication.lineage(),
                    debug_name: Some("knot/cell".into()),
                    params: vec![knot.result],
                    body,
                    terminates: false,
                },
            );
            let reserve = self.explication.add_node(curios_cps::Node::Cell {
                op: curios_cps::CellOp::Reserve,
                args: Vec::new(),
                return_to: bound,
            });
            body = self.explication.add_node(curios_cps::Node::LetCont {
                continuations: vec![bound],
                body: reserve,
            });
        }
        self.explication.add_node(curios_cps::Node::LetFun {
            functions: members.iter().map(|knot| knot.cycle).collect(),
            body,
        })
    }

    /// `value`'s initializer as a nullary function: what its box holds until something forces it. It forces each member it reads where it reads it, so a member it depends on is computed when it is needed — the by-need order, found by running rather than computed ahead.
    fn define_thunk(
        &mut self,
        value: curios_anf::ValueId,
        init: Initializer,
    ) -> curios_cps::FunctionId {
        let thunk = self.explication.reserve_function();
        let return_cont = self.explication.reserve_continuation();
        let body = match init {
            Initializer::Block(block) => self.explicate_block(block, return_cont),
            Initializer::Statement(statement) => {
                // The statement binds the member inside its initializer alone, and the binding goes after it, so every read outside forces.
                let body = self.explicate_statement(
                    statement,
                    &[],
                    &curios_anf::Terminator::Return(curios_anf::Atom::Value(value)),
                    return_cont,
                );
                self.explication.restore_value(value, None);
                body
            }
        };
        let hint = self.explication.arena_value_name(value);
        self.explication.define_function(
            thunk,
            curios_cps::Function {
                lineage: self.explication.lineage(),
                debug_name: hint.map(|hint| format!("{hint}/init")),
                params: Vec::new(),
                return_cont,
                body,
                // Forcing owns whether initialization is needed; dropping this call independently would leave the result empty after its initializer was consumed.
                droppable: curios_cps::Droppable::Never,
                terminates: false,
            },
        );
        thunk
    }

    /// Run `build` with each member bound to a fresh local holding its forced value, the forcing ahead of what `build` explicates, which reads the local: the statement that reads a member, what follows it on its path, the arms below them and the functions they bind. A function explicated where a member is not bound forces it at its own read, when it runs, rather than at its construction, which may be inside the initializer of the very member it names.
    fn with_cell_reads(
        &mut self,
        members: Vec<curios_anf::ValueId>,
        build: impl FnOnce(&mut Self) -> curios_cps::NodeId,
    ) -> curios_cps::NodeId {
        if members.is_empty() {
            return build(self);
        }
        let reads: Vec<(
            curios_anf::ValueId,
            curios_cps::ValueId,
            curios_cps::FunctionId,
            Option<curios_cps::Atom>,
        )> = members
            .into_iter()
            .map(|member| {
                let force = self.explication.knot_force(member);
                let local = self
                    .explication
                    .add_value(self.explication.arena_value_name(member));
                let previous = self
                    .explication
                    .stand_for(member, curios_cps::Atom::Value(local));
                (member, local, force, previous)
            })
            .collect();
        let mut body = build(self);
        for (member, _, _, previous) in &reads {
            self.explication.restore_value(*member, previous.clone());
        }
        for &(_, local, force, _) in reads.iter().rev() {
            let resume = self.explication.reserve_continuation();
            self.explication.define_continuation(
                resume,
                curios_cps::Continuation {
                    lineage: self.explication.lineage(),
                    debug_name: Some("force/resume".into()),
                    params: vec![local],
                    body,
                    terminates: false,
                },
            );
            let forcing = self.explication.add_node(curios_cps::Node::ApplyFun {
                callee: curios_cps::Callee::Known(force),
                args: Vec::new(),
                return_to: resume,
            });
            body = self.explication.add_node(curios_cps::Node::LetCont {
                continuations: vec![resume],
                body: forcing,
            });
        }
        body
    }

    fn explicate_let(&mut self, rhs: &curios_anf::Rhs, site: Site<'_>) -> curios_cps::NodeId {
        let Site {
            result,
            rest,
            terminator,
            target,
        } = site;
        match rhs {
            // Aliasing binds an already-computed atom: record the mapping and continue; no CPS node is needed.
            curios_anf::Rhs::Alias(atom) => {
                let atom = self.explication.explicate_atom(*atom);
                self.explication.stand_for(result, atom);
                self.explicate_statements(rest, terminator, target)
            }
            curios_anf::Rhs::Operation {
                operation,
                operands,
            } => self.explicate_operation(*operation, operands, site),
            curios_anf::Rhs::Sequence {
                operation,
                operands,
            } => {
                let args: Vec<curios_cps::Atom> = operands
                    .iter()
                    .map(|&atom| self.explication.explicate_atom(atom))
                    .collect();
                match sequence_explication(*operation, args.len()) {
                    SequenceExplication::List => {
                        self.straight(site, move |bound, next| curios_cps::Node::LetValue {
                            result: bound,
                            value: curios_cps::ValueExpr::List(args),
                            next,
                        })
                    }
                    SequenceExplication::Intrinsic(op) => {
                        self.straight(site, move |bound, next| curios_cps::Node::LetIntrinsic {
                            result: bound,
                            op,
                            args,
                            next,
                        })
                    }
                }
            }
            curios_anf::Rhs::Apply { callee, arguments } => {
                let Some(callee) = self.explication.explicate_callee(*callee, arguments.len())
                else {
                    return self.explication.add_node(curios_cps::Node::Unreachable);
                };
                let args = arguments
                    .iter()
                    .map(|&atom| self.explication.explicate_atom(atom))
                    .collect();
                self.split(1, site, |return_to| curios_cps::Node::ApplyFun {
                    callee,
                    args,
                    return_to,
                })
            }
            curios_anf::Rhs::Product { schema, fields } => {
                // A shared row stays a structural tuple: it is the row a multi-result split also builds, and that site names no schema to agree with.
                let places = match self.explication.is_shared(*schema) {
                    true => (0..fields.len()).collect(),
                    false => self.explication.product_slots(*schema),
                };
                let width = match self.explication.is_shared(*schema) {
                    true => fields.len(),
                    false => self.explication.product_width(*schema),
                };
                // One writer, so every slot is filled and no filler is ever placed.
                let mut atoms = vec![curios_cps::Atom::Filler; width];
                let mut marked = vec![false; width];
                for (field, &atom) in fields.iter().enumerate() {
                    atoms[places[field]] = self.explication.explicate_atom(atom);
                    marked[places[field]] = self.facts.indexed_only_product(*schema, field);
                }
                let settles = self.explication.settle_stores(&marked, &mut atoms);
                let value = match self.explication.is_shared(*schema) {
                    true => curios_cps::ValueExpr::Tuple(atoms),
                    false => curios_cps::ValueExpr::Row(
                        self.explication.product_identity(*schema),
                        atoms,
                    ),
                };
                let bound = self.explication.bind_value(result);
                let next = self.explicate_statements(rest, terminator, target);
                let node = self.explication.add_node(curios_cps::Node::LetValue {
                    result: bound,
                    value,
                    next,
                });
                self.explication.wrap_settles(settles, node)
            }
            curios_anf::Rhs::Construct {
                constructor,
                fields,
            } => {
                let encoding = self
                    .explication
                    .family_encoding(self.explication.constructor_family(*constructor));
                let mut atoms = fields
                    .iter()
                    .map(|&atom| self.explication.explicate_atom(atom))
                    .collect::<Vec<_>>();
                let marked = (0..fields.len())
                    .map(|field| self.facts.indexed_only_constructor(*constructor, field))
                    .collect::<Vec<_>>();
                let settles = self.explication.settle_stores(&marked, &mut atoms);
                let bare = matches!(encoding, FamilyEncoding::Collapsed) && atoms.len() <= 1
                    || matches!(encoding, FamilyEncoding::Immediate { constructor: bare } if bare == *constructor);
                let node = if bare {
                    let atom = atoms.into_iter().next().unwrap_or_else(|| {
                        curios_cps::Atom::Literal(curios_cps::Literal::Nat(Natural::zero()))
                    });
                    self.explication.stand_for(result, atom);
                    self.explicate_statements(rest, terminator, target)
                } else {
                    let value = self.explication.constructor_row(*constructor, atoms);
                    self.straight(site, |result, next| curios_cps::Node::LetValue {
                        result,
                        value,
                        next,
                    })
                };
                self.explication.wrap_settles(settles, node)
            }
            curios_anf::Rhs::Project {
                schema,
                product,
                field,
            } => {
                let op = match self.explication.is_shared(*schema) {
                    true => curios_cps::Intrinsic::TupleGet(*field as usize),
                    false => curios_cps::Intrinsic::RowGet(
                        self.explication.product_identity(*schema),
                        self.explication.product_slots(*schema)[*field as usize],
                    ),
                };
                let product = self.explication.explicate_atom(*product);
                self.straight(site, move |bound, next| curios_cps::Node::LetIntrinsic {
                    result: bound,
                    op,
                    args: vec![product],
                    next,
                })
            }
            curios_anf::Rhs::MatchVariant {
                family,
                scrutinee,
                arms,
                default,
            } => self.explicate_match_variant(*family, *scrutinee, arms, *default, site),
            curios_anf::Rhs::SwitchBool {
                scrutinee,
                if_false,
                if_true,
            } => {
                let scrutinee = self.explication.explicate_atom(*scrutinee);
                let keys = curios_anf::Keys::Nat(vec![
                    curios_anf::Case {
                        key: Natural::zero(),
                        block: *if_false,
                    },
                    curios_anf::Case {
                        key: Natural::one(),
                        block: *if_true,
                    },
                ]);
                self.explicate_switch(scrutinee, &keys, None, site)
            }
            curios_anf::Rhs::Switch {
                scrutinee,
                keys,
                default,
            } => {
                let scrutinee = self.explication.explicate_atom(*scrutinee);
                self.explicate_switch(scrutinee, keys, Some(*default), site)
            }
            curios_anf::Rhs::UnconsSequence {
                grain,
                scrutinee,
                empty,
                cons,
            } => self.explicate_uncons_sequence(*grain, *scrutinee, *empty, cons, site),
            curios_anf::Rhs::Cell {
                operation,
                operands,
            } => {
                let op = cell_op(*operation);
                let args = operands
                    .iter()
                    .map(|&atom| self.explication.explicate_atom(atom))
                    .collect();
                if let curios_anf::CellOperation::Poll { some, none } = operation {
                    let (join, fresh) = self.open_join(site);
                    let some = (*some, self.holds_value(*some));
                    return self.explicate_outcome(
                        join,
                        fresh,
                        2,
                        &[(*none, false), some],
                        |return_to| curios_cps::Node::Cell {
                            op,
                            args,
                            return_to,
                        },
                    );
                }
                self.split(op.result_arity(), site, |return_to| {
                    curios_cps::Node::Cell {
                        op,
                        args,
                        return_to,
                    }
                })
            }
            curios_anf::Rhs::Box {
                operation,
                operands,
            } => {
                let op = box_op(*operation);
                let args = operands
                    .iter()
                    .map(|&atom| self.explication.explicate_atom(atom))
                    .collect();
                self.split(op.result_arity(), site, |return_to| curios_cps::Node::Box {
                    op,
                    args,
                    return_to,
                })
            }
            curios_anf::Rhs::Foreign { foreign, operands } => {
                let function = self
                    .source
                    .foreign(*foreign)
                    .expect("live foreign row")
                    .clone();
                let args = operands
                    .iter()
                    .map(|&atom| self.explication.explicate_atom(atom))
                    .collect();
                self.explicate_foreign(function, args, site)
            }
            curios_anf::Rhs::Intrinsic {
                intrinsic,
                operands,
            } => {
                let op = match intrinsic {
                    curios_anf::Intrinsic::ListMap => curios_cps::IntrinsicCall::ListMap,
                };
                // Both representations bind the list first, then the mapper; the operands transcribe in order.
                let args = operands
                    .iter()
                    .map(|&operand| self.explication.explicate_atom(operand))
                    .collect();
                self.split(1, site, |return_to| curios_cps::Node::Intrinsic {
                    op,
                    args,
                    return_to,
                })
            }
            curios_anf::Rhs::Suspension {
                operation,
                operands,
            } => self.explicate_suspension(*operation, operands, site),
        }
    }

    /// The function a bind's suspension arm calls: `carry(suspension, continuation)` answers the suspension with the continuation appended to its frames. Built on first use and kept out of line, so every bind shares the one path it rarely takes, and the path it does take stays small enough to inline — the bind-inlining with a shared slow path of Xie and Leijen's evidence passing, whose `yield_extend` this is.
    fn carry(&mut self, row: curios_cps::RowId) -> curios_cps::FunctionId {
        if let Some(carry) = self.carry {
            return carry;
        }
        // Every bind shares it, so it is made of no declaration's text, whichever function's body first asked for it.
        let explicating = self.explication.explicating(None);
        let carry = self.explication.reserve_function();
        let return_cont = self.explication.reserve_continuation();
        let suspension = self.explication.add_value(None);
        let continuation = self.explication.add_value(None);
        let built = self.explication.add_value(None);
        let appended = self.explication.add_value(None);
        let parts = [(); 5].map(|()| self.explication.add_value(None));
        let [kept @ .., frames] = parts;

        let returned = self
            .explication
            .jump(return_cont, vec![curios_cps::Atom::Value(built)]);
        let rebuilt = self.explication.add_node(curios_cps::Node::LetValue {
            result: built,
            value: curios_cps::ValueExpr::Row(
                row,
                kept.into_iter()
                    .chain([appended])
                    .map(curios_cps::Atom::Value)
                    .collect(),
            ),
            next: returned,
        });
        let mut body = self.explication.add_node(curios_cps::Node::LetIntrinsic {
            result: appended,
            op: curios_cps::Intrinsic::ListAppend,
            args: vec![
                curios_cps::Atom::Value(frames),
                curios_cps::Atom::Value(continuation),
            ],
            next: rebuilt,
        });
        for (slot, part) in parts.into_iter().enumerate().rev() {
            body = self.explication.add_node(curios_cps::Node::LetIntrinsic {
                result: part,
                op: curios_cps::Intrinsic::RowGet(row, slot),
                args: vec![curios_cps::Atom::Value(suspension)],
                next: body,
            });
        }
        self.explication.define_function(
            carry,
            curios_cps::Function {
                lineage: None,
                debug_name: Some("io/carry".into()),
                params: vec![suspension, continuation],
                return_cont,
                body,
                // It reads and builds, and nothing else: a carry nothing reads may simply not happen.
                droppable: curios_cps::Droppable::ALWAYS,
                terminates: true,
            },
        );
        self.explication.keep_out_of_line(carry);
        self.explication.explicating(explicating);
        self.carry = Some(carry);
        carry
    }

    /// The function a host call answered later suspends through: `later(token, again)` answers the suspension on the token's handle, with `again(token, true)`, the description dropping the call, as its cancel, `again(token, false)`, the one asking for its answer, as its rest, and no cells or frames. Built on first use and kept out of line, so every row's call waits in the one shape.
    fn later(&mut self, row: curios_cps::RowId) -> curios_cps::FunctionId {
        if let Some(later) = self.later {
            return later;
        }
        // Every row's call shares it, so it is made of no declaration's text, as `carry` is.
        let explicating = self.explication.explicating(None);
        let later = self.explication.reserve_function();
        let return_cont = self.explication.reserve_continuation();
        let token = self.explication.add_value(None);
        let again = self.explication.add_value(None);
        let cancel = self.explication.add_value(None);
        let rest = self.explication.add_value(None);
        let cells = self.explication.add_value(None);
        let frames = self.explication.add_value(None);
        let built = self.explication.add_value(None);

        let returned = self
            .explication
            .jump(return_cont, vec![curios_cps::Atom::Value(built)]);
        let mut body = self.explication.add_node(curios_cps::Node::LetValue {
            result: built,
            value: curios_cps::ValueExpr::Row(
                row,
                [token, cells, cancel, rest, frames]
                    .into_iter()
                    .map(curios_cps::Atom::Value)
                    .collect(),
            ),
            next: returned,
        });
        for empty in [frames, cells] {
            body = self.explication.add_node(curios_cps::Node::LetValue {
                result: empty,
                value: curios_cps::ValueExpr::List(Vec::new()),
                next: body,
            });
        }
        // The rest is asked for after the cancel, so each application's continuation holds what the one before made.
        for (made, dropping) in [(rest, 0u32), (cancel, 1u32)] {
            let made_it = self.explication.reserve_continuation();
            self.explication.define_continuation(
                made_it,
                curios_cps::Continuation {
                    lineage: self.explication.lineage(),
                    debug_name: Some("io/later/made".into()),
                    params: vec![made],
                    body,
                    terminates: false,
                },
            );
            let apply = self.explication.add_node(curios_cps::Node::ApplyFun {
                callee: curios_cps::Callee::Closure(again),
                args: vec![
                    curios_cps::Atom::Value(token),
                    curios_cps::Atom::Literal(curios_cps::Literal::Nat(Natural::from(dropping))),
                ],
                return_to: made_it,
            });
            body = self.explication.add_node(curios_cps::Node::LetCont {
                continuations: vec![made_it],
                body: apply,
            });
        }
        self.explication.define_function(
            later,
            curios_cps::Function {
                lineage: None,
                debug_name: Some("io/later".into()),
                params: vec![token, again],
                return_cont,
                body,
                // It applies a closure, whose totality is nothing this explication states.
                droppable: curios_cps::Droppable::Never,
                terminates: false,
            },
        );
        self.explication.keep_out_of_line(later);
        self.explication.explicating(explicating);
        self.later = Some(later);
        later
    }

    /// Explicate a suspension operation over the module's suspension row: a construction, a test against the row's type, or a read of one of its slots. A new suspension's frames are the empty list, and a carry and a later are calls of the one out-of-line [`carry`](Self::carry) and [`later`](Self::later).
    fn explicate_suspension(
        &mut self,
        operation: curios_anf::SuspensionOperation,
        operands: &[curios_anf::Atom],
        site: Site<'_>,
    ) -> curios_cps::NodeId {
        let row = self.explication.suspension_row();
        let mut args = operands
            .iter()
            .map(|&atom| self.explication.explicate_atom(atom))
            .collect::<Vec<_>>();
        let op = match operation {
            curios_anf::SuspensionOperation::New => {
                let frames = self.explication.add_value(None);
                args.push(curios_cps::Atom::Value(frames));
                let built = self.straight(site, move |result, next| curios_cps::Node::LetValue {
                    result,
                    value: curios_cps::ValueExpr::Row(row, args),
                    next,
                });
                return self.explication.add_node(curios_cps::Node::LetValue {
                    result: frames,
                    value: curios_cps::ValueExpr::List(Vec::new()),
                    next: built,
                });
            }
            curios_anf::SuspensionOperation::Carry => {
                let carry = self.carry(row);
                return self.split(1, site, |return_to| curios_cps::Node::ApplyFun {
                    callee: curios_cps::Callee::Known(carry),
                    args,
                    return_to,
                });
            }
            curios_anf::SuspensionOperation::Later => {
                let later = self.later(row);
                return self.split(1, site, |return_to| curios_cps::Node::ApplyFun {
                    callee: curios_cps::Callee::Known(later),
                    args,
                    return_to,
                });
            }
            curios_anf::SuspensionOperation::Build => {
                return self.straight(site, move |result, next| curios_cps::Node::LetValue {
                    result,
                    value: curios_cps::ValueExpr::Row(row, args),
                    next,
                });
            }
            curios_anf::SuspensionOperation::Is => curios_cps::Intrinsic::IsRow(row),
            curios_anf::SuspensionOperation::On => curios_cps::Intrinsic::RowGet(row, 0),
            curios_anf::SuspensionOperation::Filled => curios_cps::Intrinsic::RowGet(row, 1),
            curios_anf::SuspensionOperation::Cancel => curios_cps::Intrinsic::RowGet(row, 2),
            curios_anf::SuspensionOperation::Next => curios_cps::Intrinsic::RowGet(row, 3),
            curios_anf::SuspensionOperation::Frames => curios_cps::Intrinsic::RowGet(row, 4),
        };
        self.straight(site, move |result, next| curios_cps::Node::LetIntrinsic {
            result,
            op,
            args,
            next,
        })
    }

    /// Explicate a scalar operation to a straight-line `LetIntrinsic`. `Byte` and `Nat` share the runtime carrier, so `ByteToNat` is the identity and `NatToByte` masks to a byte.
    fn explicate_operation(
        &mut self,
        operation: curios_anf::Operation,
        operands: &[curios_anf::Atom],
        site: Site<'_>,
    ) -> curios_cps::NodeId {
        let Site {
            result,
            rest,
            terminator,
            target,
        } = site;
        match operation_explication(operation) {
            ScalarExplication::Operand => {
                let atom = self.explication.explicate_atom(operands[0]);
                self.explication.stand_for(result, atom);
                self.explicate_statements(rest, terminator, target)
            }
            ScalarExplication::LowByte => {
                let value = self.explication.explicate_atom(operands[0]);
                self.straight(site, move |bound, next| curios_cps::Node::LetIntrinsic {
                    result: bound,
                    op: curios_cps::Intrinsic::NatAnd,
                    args: vec![
                        value,
                        curios_cps::Atom::Literal(curios_cps::Literal::Nat(Natural::from(0xFFu32))),
                    ],
                    next,
                })
            }
            ScalarExplication::Intrinsic(op) => {
                let args = operands
                    .iter()
                    .map(|&atom| self.explication.explicate_atom(atom))
                    .collect();
                self.straight(site, move |bound, next| curios_cps::Node::LetIntrinsic {
                    result: bound,
                    op,
                    args,
                    next,
                })
            }
        }
    }

    // === Control splits ==================================================

    /// Open a join continuation that receives a control split's single result and runs the rest of the block; every arm delivers to it. A split in tail position — the block's last statement, whose result the block returns — delivers straight to the block's own target instead: no administrative join means a self-call in an arm returns to the function's return continuation and is genuinely tail, which is what lets CPS contify the recursion into a loop (a bodyless return continuation is not a forwarding target, so an eta join there would never collapse).
    fn open_join(&mut self, site: Site<'_>) -> (curios_cps::ContinuationId, bool) {
        let Site {
            result,
            rest,
            terminator,
            target,
        } = site;
        if rest.is_empty()
            && matches!(terminator, curios_anf::Terminator::Return(curios_anf::Atom::Value(returned)) if *returned == result)
        {
            return (target, false);
        }
        let join = self.explication.reserve_continuation();
        let parameter = self.explication.bind_value(result);
        let body = self.explicate_statements(rest, terminator, target);
        self.explication.define_continuation(
            join,
            curios_cps::Continuation {
                lineage: self.explication.lineage(),
                debug_name: Some("join".into()),
                params: vec![parameter],
                body,
                terminates: false,
            },
        );
        (join, true)
    }

    /// Build a parameterless continuation explicating `block` into `join`.
    fn plain_arm(
        &mut self,
        block: curios_anf::BlockId,
        join: curios_cps::ContinuationId,
    ) -> curios_cps::ContinuationId {
        let continuation = self.explication.reserve_continuation();
        let body = self.explicate_block(block, join);
        self.explication.define_continuation(
            continuation,
            curios_cps::Continuation {
                lineage: self.explication.lineage(),
                debug_name: Some("arm".into()),
                params: Vec::new(),
                body,
                terminates: false,
            },
        );
        continuation
    }

    /// Explicate a scalar switch: each key's block and the optional default becomes a parameterless continuation into the join, selected by one `Switch`.
    ///
    /// A `Switch` reads its scrutinee as a machine word, and a `Nat` past the word saturates to its top — so a key the i31 does not hold is not a table slot at all. Each such key is decided by an equality test on the default path instead, in key order, which leaves the table indexing only words and the saturated value matching no key. An integer's keys are each such a test, since no signed narrowing of the scrutinee indexes a table; where every key is one, the tests are entered with no `Switch` at all.
    fn explicate_switch(
        &mut self,
        scrutinee: curios_cps::Atom,
        keys: &curios_anf::Keys,
        default: Option<curios_anf::BlockId>,
        site: Site<'_>,
    ) -> curios_cps::NodeId {
        let (join, fresh) = self.open_join(site);
        let mut continuations = if fresh { vec![join] } else { Vec::new() };
        let mut cases = BTreeMap::new();
        let mut tested = Vec::new();
        match keys {
            curios_anf::Keys::Nat(arms) => {
                for arm in arms {
                    let continuation = self.plain_arm(arm.block, join);
                    continuations.push(continuation);
                    if curios_cps::nat_is_small(&arm.key) {
                        cases.insert(
                            u32::try_from(&arm.key).expect("a small natural is a word"),
                            curios_cps::Edge {
                                target: continuation,
                                args: Vec::new(),
                            },
                        );
                    } else {
                        tested.push((
                            curios_cps::Intrinsic::NatEql,
                            curios_cps::Literal::Nat(arm.key.clone()),
                            continuation,
                        ));
                    }
                }
            }
            curios_anf::Keys::Int(arms) => {
                for arm in arms {
                    let continuation = self.plain_arm(arm.block, join);
                    continuations.push(continuation);
                    tested.push((
                        curios_cps::Intrinsic::IntEql,
                        curios_cps::Literal::Int(arm.key.clone()),
                        continuation,
                    ));
                }
            }
        }
        let mut default = default.map(|block| {
            let continuation = self.plain_arm(block, join);
            continuations.push(continuation);
            curios_cps::Edge {
                target: continuation,
                args: Vec::new(),
            }
        });
        for (op, key, continuation) in tested.into_iter().rev() {
            let test = self.key_test(&scrutinee, op, key, continuation, default);
            continuations.push(test);
            default = Some(curios_cps::Edge {
                target: test,
                args: Vec::new(),
            });
        }
        let switch = match (cases.is_empty(), default) {
            (true, Some(first)) => self
                .explication
                .add_node(curios_cps::Node::ApplyCont(first)),
            (_, default) => self.explication.add_node(curios_cps::Node::Switch {
                scrutinee,
                cases,
                default,
            }),
        };
        self.explication.add_node(curios_cps::Node::LetCont {
            continuations,
            body: switch,
        })
    }

    /// A parameterless continuation deciding one switch key by `op`, the equality of the carrier the switch's keys state (`NatEql` for a natural, `IntEql` for an integer): `arm` when `scrutinee` is `key`, and `otherwise` — the next test or the switch's own default — when it is not.
    fn key_test(
        &mut self,
        scrutinee: &curios_cps::Atom,
        op: curios_cps::Intrinsic,
        key: curios_cps::Literal,
        arm: curios_cps::ContinuationId,
        otherwise: Option<curios_cps::Edge>,
    ) -> curios_cps::ContinuationId {
        let equal = self.explication.add_value(None);
        let switch = self.explication.add_node(curios_cps::Node::Switch {
            scrutinee: curios_cps::Atom::Value(equal),
            cases: BTreeMap::from([(
                1,
                curios_cps::Edge {
                    target: arm,
                    args: Vec::new(),
                },
            )]),
            default: otherwise,
        });
        let body = self.explication.add_node(curios_cps::Node::LetIntrinsic {
            result: equal,
            op,
            args: vec![scrutinee.clone(), curios_cps::Atom::Literal(key)],
            next: switch,
        });
        let continuation = self.explication.reserve_continuation();
        self.explication.define_continuation(
            continuation,
            curios_cps::Continuation {
                lineage: self.explication.lineage(),
                debug_name: Some("key".into()),
                params: Vec::new(),
                body,
                terminates: false,
            },
        );
        continuation
    }

    /// Explicate a variant match: the tag (`RowGet(row, 0)`) selects an arm through a `Switch`; each arm binds its payload from the slots its constructor's fields occupy and delivers to the join. A [`FamilyEncoding::Collapsed`] family has nothing to decide — its single arm (or the default, when the arm is absent) runs unconditionally, inline rather than behind a dispatch.
    fn explicate_match_variant(
        &mut self,
        family: curios_anf::FamilyId,
        scrutinee: curios_anf::Atom,
        arms: &[curios_anf::VariantArm],
        default: Option<curios_anf::BlockId>,
        site: Site<'_>,
    ) -> curios_cps::NodeId {
        let scrutinee = self.explication.explicate_atom(scrutinee);

        match self.explication.family_encoding(family) {
            FamilyEncoding::Collapsed => {
                let (join, fresh) = self.open_join(site);
                let body = match arms.first() {
                    Some(arm) => self.explicate_collapsed_arm(arm, scrutinee, join),
                    None => {
                        let block = default.expect("a variant match covers its family");
                        self.explicate_block(block, join)
                    }
                };
                return match fresh {
                    true => self.explication.add_node(curios_cps::Node::LetCont {
                        continuations: vec![join],
                        body,
                    }),
                    false => body,
                };
            }
            FamilyEncoding::Immediate { constructor } => {
                return self.explicate_immediate_match(
                    family,
                    constructor,
                    scrutinee,
                    arms,
                    default,
                    site,
                );
            }
            FamilyEncoding::Tagged => {}
        }

        let identity = self.explication.row_identity(family);
        let (join, fresh) = self.open_join(site);

        let mut continuations = if fresh { vec![join] } else { Vec::new() };
        let mut cases = BTreeMap::new();
        for arm in arms {
            let continuation = self.explicate_variant_arm(identity, arm, scrutinee.clone(), join);
            continuations.push(continuation);
            cases.insert(
                self.explication.constructor_tag(arm.constructor),
                curios_cps::Edge {
                    target: continuation,
                    args: Vec::new(),
                },
            );
        }
        let default = default.map(|block| {
            let continuation = self.plain_arm(block, join);
            continuations.push(continuation);
            curios_cps::Edge {
                target: continuation,
                args: Vec::new(),
            }
        });

        let tag = self.explication.add_value(None);
        let switch = self.explication.add_node(curios_cps::Node::Switch {
            scrutinee: curios_cps::Atom::Value(tag),
            cases,
            default,
        });
        let dispatch = self.explication.add_node(curios_cps::Node::LetIntrinsic {
            result: tag,
            op: curios_cps::Intrinsic::RowGet(identity, 0),
            args: vec![scrutinee],
            next: switch,
        });
        self.explication.add_node(curios_cps::Node::LetCont {
            continuations,
            body: dispatch,
        })
    }

    /// Explicate a match on a [`FamilyEncoding::Immediate`] family: an `IsImmediate` test splits immediate from struct. The immediate side is the bare-payload arm with its binder aliased to the scrutinee; the boxed side keeps the ordinary tagged dispatch minus the immediate case — elided entirely when the family has exactly one boxed constructor, since the test already decided everything.
    fn explicate_immediate_match(
        &mut self,
        family: curios_anf::FamilyId,
        immediate: curios_anf::ConstructorId,
        scrutinee: curios_cps::Atom,
        arms: &[curios_anf::VariantArm],
        default: Option<curios_anf::BlockId>,
        site: Site<'_>,
    ) -> curios_cps::NodeId {
        let (join, fresh) = self.open_join(site);
        let mut continuations = if fresh { vec![join] } else { Vec::new() };

        let default_cont = default.map(|block| {
            let continuation = self.plain_arm(block, join);
            continuations.push(continuation);
            continuation
        });

        let immediate_target = match arms.iter().find(|arm| arm.constructor == immediate) {
            Some(arm) => {
                let body = self.explicate_immediate_arm(arm, scrutinee.clone(), join);
                let continuation = self.explication.reserve_continuation();
                self.explication.define_continuation(
                    continuation,
                    curios_cps::Continuation {
                        lineage: self.explication.lineage(),
                        debug_name: Some("arm/immediate".into()),
                        params: Vec::new(),
                        body,
                        terminates: false,
                    },
                );
                continuations.push(continuation);
                continuation
            }
            None => default_cont.expect("a variant match covers its family"),
        };

        let identity = self.explication.row_identity(family);
        let boxed: Vec<curios_anf::ConstructorId> = self
            .source
            .family(family)
            .expect("live family")
            .constructors
            .iter()
            .copied()
            .filter(|&constructor| constructor != immediate)
            .collect();
        let boxed_target = match boxed.as_slice() {
            [only] => match arms.iter().find(|arm| arm.constructor == *only) {
                Some(arm) => {
                    let continuation =
                        self.explicate_variant_arm(identity, arm, scrutinee.clone(), join);
                    continuations.push(continuation);
                    continuation
                }
                None => default_cont.expect("a variant match covers its family"),
            },
            _ => {
                let mut cases = BTreeMap::new();
                for arm in arms.iter().filter(|arm| arm.constructor != immediate) {
                    let continuation =
                        self.explicate_variant_arm(identity, arm, scrutinee.clone(), join);
                    continuations.push(continuation);
                    cases.insert(
                        self.explication.constructor_tag(arm.constructor),
                        curios_cps::Edge {
                            target: continuation,
                            args: Vec::new(),
                        },
                    );
                }
                let default = default_cont.map(|continuation| curios_cps::Edge {
                    target: continuation,
                    args: Vec::new(),
                });
                let tag = self.explication.add_value(None);
                let switch = self.explication.add_node(curios_cps::Node::Switch {
                    scrutinee: curios_cps::Atom::Value(tag),
                    cases,
                    default,
                });
                let body = self.explication.add_node(curios_cps::Node::LetIntrinsic {
                    result: tag,
                    op: curios_cps::Intrinsic::RowGet(identity, 0),
                    args: vec![scrutinee.clone()],
                    next: switch,
                });
                let continuation = self.explication.reserve_continuation();
                self.explication.define_continuation(
                    continuation,
                    curios_cps::Continuation {
                        lineage: self.explication.lineage(),
                        debug_name: Some("arm/boxed".into()),
                        params: Vec::new(),
                        body,
                        terminates: false,
                    },
                );
                continuations.push(continuation);
                continuation
            }
        };

        let kind = self.explication.add_value(None);
        let switch = self.explication.add_node(curios_cps::Node::Switch {
            scrutinee: curios_cps::Atom::Value(kind),
            cases: BTreeMap::from([(
                1,
                curios_cps::Edge {
                    target: immediate_target,
                    args: Vec::new(),
                },
            )]),
            default: Some(curios_cps::Edge {
                target: boxed_target,
                args: Vec::new(),
            }),
        });
        let dispatch = self.explication.add_node(curios_cps::Node::LetIntrinsic {
            result: kind,
            op: curios_cps::Intrinsic::IsImmediate,
            args: vec![scrutinee],
            next: switch,
        });
        self.explication.add_node(curios_cps::Node::LetCont {
            continuations,
            body: dispatch,
        })
    }

    /// One collapsed arm body: a lone payload aliases the scrutinee, which *is* the payload under the collapsed encoding; a wider row projects untagged fields. Returns a body rather than a continuation because the caller inlines it with no dispatch to target it.
    ///
    /// The aliasing is sound *here* and only here. A collapsed family has one constructor, so the scrutinee is the payload on every path there is. The immediate encoding looks like the same shape and is not — its scrutinee is a scalar on one path and a tuple on the other — so it binds through [`explicate_immediate_arm`](Self::explicate_immediate_arm) instead. Sharing this function with it would miscompile a loop that does arithmetic on the payload; see [`curios_cps::Intrinsic::ImmediateGet`].
    fn explicate_collapsed_arm(
        &mut self,
        arm: &curios_anf::VariantArm,
        scrutinee: curios_cps::Atom,
        join: curios_cps::ContinuationId,
    ) -> curios_cps::NodeId {
        if let [binder] = arm.bindings.as_slice() {
            self.explication.stand_for(*binder, scrutinee);
            return self.explicate_block(arm.block, join);
        }
        let bindings: Vec<curios_cps::ValueId> = arm
            .bindings
            .iter()
            .map(|&binder| self.explication.bind_value(binder))
            .collect();
        let row = self
            .explication
            .row_identity(self.explication.constructor_family(arm.constructor));
        let places = self.explication.constructor_slots(arm.constructor);
        let mut body = self.explicate_block(arm.block, join);
        for index in (0..bindings.len()).rev() {
            body = self.explication.add_node(curios_cps::Node::LetIntrinsic {
                result: bindings[index],
                op: curios_cps::Intrinsic::RowGet(row, places[index]),
                args: vec![scrutinee.clone()],
                next: body,
            });
        }
        body
    }

    /// One immediate-encoded arm body: the payload is the scrutinee's value, bound through [`curios_cps::Intrinsic::ImmediateGet`] rather than aliased to it, so it has a definition of its own for the representation analysis to read a carrier off.
    ///
    /// Exactly one binding, always: the encoding admits only a unary constructor, so there is no wider row to project and a different shape is this explication's own contract broken rather than a program's fault.
    fn explicate_immediate_arm(
        &mut self,
        arm: &curios_anf::VariantArm,
        scrutinee: curios_cps::Atom,
        join: curios_cps::ContinuationId,
    ) -> curios_cps::NodeId {
        let [binder] = arm.bindings.as_slice() else {
            panic!("an immediate constructor binds exactly its one payload")
        };
        let bound = self.explication.bind_value(*binder);
        let body = self.explicate_block(arm.block, join);
        self.explication.add_node(curios_cps::Node::LetIntrinsic {
            result: bound,
            op: curios_cps::Intrinsic::ImmediateGet,
            args: vec![scrutinee],
            next: body,
        })
    }

    fn explicate_variant_arm(
        &mut self,
        family: curios_cps::RowId,
        arm: &curios_anf::VariantArm,
        scrutinee: curios_cps::Atom,
        join: curios_cps::ContinuationId,
    ) -> curios_cps::ContinuationId {
        let bindings: Vec<curios_cps::ValueId> = arm
            .bindings
            .iter()
            .map(|&binder| self.explication.bind_value(binder))
            .collect();
        let places = self.explication.constructor_slots(arm.constructor);
        let mut body = self.explicate_block(arm.block, join);
        for index in (0..bindings.len()).rev() {
            body = self.explication.add_node(curios_cps::Node::LetIntrinsic {
                result: bindings[index],
                op: curios_cps::Intrinsic::RowGet(family, places[index]),
                args: vec![scrutinee.clone()],
                next: body,
            });
        }
        let hint = self
            .source
            .constructor(arm.constructor)
            .expect("live constructor")
            .debug_name
            .as_deref()
            .map_or_else(|| "arm".to_string(), |name| format!("arm/{name}"));
        let continuation = self.explication.reserve_continuation();
        self.explication.define_continuation(
            continuation,
            curios_cps::Continuation {
                lineage: self.explication.lineage(),
                debug_name: Some(hint),
                params: Vec::new(),
                body,
                terminates: false,
            },
        );
        continuation
    }

    // === Peels ===========================================================

    /// Explicate a sequence case split to a length dispatch over one peel: zero takes the empty block, anything else peels the head and the suffix after it.
    ///
    /// The reads land *inside* the non-empty arm. Beside the dispatch they would run on the empty sequence too, where both are out of range — a trap where the program has an answer.
    fn explicate_uncons_sequence(
        &mut self,
        grain: curios_anf::SequenceGrain,
        scrutinee: curios_anf::Atom,
        empty: curios_anf::BlockId,
        cons: &curios_anf::UnconsSequenceStep,
        site: Site<'_>,
    ) -> curios_cps::NodeId {
        let sequence = self.explication.explicate_atom(scrutinee);
        let (join, fresh) = self.open_join(site);
        let mut continuations = if fresh { vec![join] } else { Vec::new() };

        let length = self.explication.add_value(None);
        let element = self.explication.bind_value(cons.element);
        // Declined where nothing reads it: a suffix allocates a view. CPS would drop it as unread too (`curios_cps::Intrinsic::drops_unread`).
        let suffix = (self.analysis.value_uses(cons.suffix) > 0)
            .then(|| self.explication.bind_value(cons.suffix));

        let empty_arm = self.plain_arm(empty, join);
        continuations.push(empty_arm);

        let cons_arm = self.explication.reserve_continuation();
        let cons_body = self.explicate_block(cons.block, join);
        let cons_body = self
            .explication
            .explicate_peel(grain, &sequence, element, suffix, cons_body);
        self.explication.define_continuation(
            cons_arm,
            curios_cps::Continuation {
                lineage: self.explication.lineage(),
                debug_name: Some("arm/cons".into()),
                params: Vec::new(),
                body: cons_body,
                terminates: false,
            },
        );
        continuations.push(cons_arm);

        let dispatch = self.explication.add_node(curios_cps::Node::Switch {
            scrutinee: curios_cps::Atom::Value(length),
            cases: BTreeMap::from([(
                0,
                curios_cps::Edge {
                    target: empty_arm,
                    args: Vec::new(),
                },
            )]),
            default: Some(curios_cps::Edge {
                target: cons_arm,
                args: Vec::new(),
            }),
        });
        let dispatch = self.explication.add_node(curios_cps::Node::LetCont {
            continuations,
            body: dispatch,
        });

        self.explication.add_node(curios_cps::Node::LetIntrinsic {
            result: length,
            op: sequence_len_op(grain),
            args: vec![sequence],
            next: dispatch,
        })
    }

    // === Effects =========================================================

    /// Explicate a control-splitting statement (an application, a cell, a box, an intrinsic or a host call) returning to a fresh continuation. That continuation receives the statement's results — one for value-producing forms, zero for setting a box, whose bound result is the unit carrier.
    ///
    /// The continuation is named after the operation it resumes from, read off the node `make` builds rather than passed in: where a call returns to and where an eliminator's arms converge are different things, and calling both of them `join` would leave most of the hints in a dump saying the wrong one.
    fn split(
        &mut self,
        result_arity: usize,
        site: Site<'_>,
        make: impl FnOnce(curios_cps::ContinuationId) -> curios_cps::Node,
    ) -> curios_cps::NodeId {
        let Site {
            result,
            rest,
            terminator,
            target,
        } = site;
        // The same tail bypass as `open_join`: a single-result split whose value the block immediately returns delivers to the block's target.
        if result_arity == 1
            && rest.is_empty()
            && matches!(terminator, curios_anf::Terminator::Return(curios_anf::Atom::Value(returned)) if *returned == result)
        {
            return self.explication.add_node(make(target));
        }
        let join = self.explication.reserve_continuation();
        let params = if result_arity == 0 {
            self.explication.stand_for(
                result,
                curios_cps::Atom::Literal(curios_cps::Literal::Nat(Natural::zero())),
            );
            Vec::new()
        } else {
            vec![self.explication.bind_value(result)]
        };
        let body = self.explicate_statements(rest, terminator, target);
        // The node first, so the continuation can be named after it: a caller passing its own role could name a continuation after an operation it did not build.
        let node = self.explication.add_node(make(join));
        let role = resume_role(self.explication.node(node).expect("the node just added"));
        self.explication.define_continuation(
            join,
            curios_cps::Continuation {
                lineage: self.explication.lineage(),
                debug_name: Some(role.into()),
                params,
                body,
                terminates: false,
            },
        );
        self.explication.add_node(curios_cps::Node::LetCont {
            continuations: vec![join],
            body: node,
        })
    }

    /// Whether the outcome `constructor` holds the value its operation answers: where its row keeps a field for it, and not where the row keeps none, the value being a proof there.
    fn holds_value(&self, constructor: curios_anf::ConstructorId) -> bool {
        self.source
            .constructor(constructor)
            .expect("live constructor")
            .width()
            == 1
    }

    /// Turn the guest operation's private status into an ordinary constructor before delivering its language result.
    fn explicate_outcome(
        &mut self,
        join: curios_cps::ContinuationId,
        fresh_join: bool,
        arity: usize,
        outcomes: &[(curios_anf::ConstructorId, bool)],
        make: impl FnOnce(curios_cps::ContinuationId) -> curios_cps::Node,
    ) -> curios_cps::NodeId {
        let params = (0..arity)
            .map(|_| self.explication.add_value(None))
            .collect::<Vec<_>>();
        let mut arms = Vec::new();
        let mut cases = BTreeMap::new();
        for (code, &(constructor, has_payload)) in outcomes.iter().enumerate() {
            let fields = if has_payload {
                vec![curios_cps::Atom::Value(params[1])]
            } else {
                Vec::new()
            };
            let family = self.explication.constructor_family(constructor);
            let encoding = self.explication.family_encoding(family);
            let bare = matches!(encoding, FamilyEncoding::Collapsed) && fields.len() <= 1
                || matches!(encoding, FamilyEncoding::Immediate { constructor: bare } if bare == constructor);
            let body = if bare {
                let atom = fields.into_iter().next().unwrap_or_else(|| {
                    curios_cps::Atom::Literal(curios_cps::Literal::Nat(Natural::zero()))
                });
                self.explication.jump(join, vec![atom])
            } else {
                let value = self.explication.constructor_row(constructor, fields);
                let result = self.explication.add_value(None);
                let next = self
                    .explication
                    .jump(join, vec![curios_cps::Atom::Value(result)]);
                self.explication.add_node(curios_cps::Node::LetValue {
                    result,
                    value,
                    next,
                })
            };
            let arm = self.explication.continuation_of(body);
            arms.push(arm);
            cases.insert(
                code as u32,
                curios_cps::Edge {
                    target: arm,
                    args: Vec::new(),
                },
            );
        }
        let switch = self.explication.add_node(curios_cps::Node::Switch {
            scrutinee: curios_cps::Atom::Value(params[0]),
            cases,
            default: None,
        });
        let body = self.explication.add_node(curios_cps::Node::LetCont {
            continuations: arms,
            body: switch,
        });
        let resume = self.explication.reserve_continuation();
        self.explication.define_continuation(
            resume,
            curios_cps::Continuation {
                lineage: self.explication.lineage(),
                debug_name: Some("outcome/resume".into()),
                params,
                body,
                terminates: false,
            },
        );
        let node = self.explication.add_node(make(resume));
        let mut continuations = if fresh_join { vec![join] } else { Vec::new() };
        continuations.push(resume);
        self.explication.add_node(curios_cps::Node::LetCont {
            continuations,
            body: node,
        })
    }

    /// Explicate a host call. A single-result foreign returns straight to the block's join; a multi-result foreign returns to a resume continuation that packs the results into the record tuple the consuming code projects through.
    fn explicate_foreign(
        &mut self,
        function: Arc<ForeignFunction>,
        args: Vec<curios_cps::Atom>,
        site: Site<'_>,
    ) -> curios_cps::NodeId {
        let Site {
            result,
            rest,
            terminator,
            target,
        } = site;
        let arity = function.signature().imported_results().len();
        if arity == 1 {
            return self.split(1, site, |return_to| curios_cps::Node::Foreign {
                function,
                args,
                return_to,
            });
        }

        let results: Vec<curios_cps::ValueId> = (0..arity)
            .map(|_| self.explication.add_value(None))
            .collect();
        let record = self.explication.add_value(None);
        self.explication
            .stand_for(result, curios_cps::Atom::Value(record));
        let next = self.explicate_statements(rest, terminator, target);
        let pack = self.explication.add_node(curios_cps::Node::LetValue {
            result: record,
            value: curios_cps::ValueExpr::Tuple(
                results
                    .iter()
                    .copied()
                    .map(curios_cps::Atom::Value)
                    .collect(),
            ),
            next,
        });
        let resume = self.explication.reserve_continuation();
        self.explication.define_continuation(
            resume,
            curios_cps::Continuation {
                lineage: self.explication.lineage(),
                debug_name: Some("foreign/resume".into()),
                params: results,
                body: pack,
                terminates: false,
            },
        );
        let call = self.explication.add_node(curios_cps::Node::Foreign {
            function,
            args,
            return_to: resume,
        });
        self.explication.add_node(curios_cps::Node::LetCont {
            continuations: vec![resume],
            body: call,
        })
    }

    // === Atoms and identities ============================================

    /// Bind a straight-line result: allocate its CPS value, explicate the rest of the block, and write the node `make` builds in front of it.
    fn straight(
        &mut self,
        site: Site<'_>,
        make: impl FnOnce(curios_cps::ValueId, curios_cps::NodeId) -> curios_cps::Node,
    ) -> curios_cps::NodeId {
        let Site {
            result,
            rest,
            terminator,
            target,
        } = site;
        let bound = self.explication.bind_value(result);
        let next = self.explicate_statements(rest, terminator, target);
        self.explication.add_node(make(bound, next))
    }
}

/// What a split's continuation resumes from, read off the node the split built.
fn resume_role(node: &curios_cps::Node) -> &'static str {
    match node {
        curios_cps::Node::ApplyFun { .. } => "apply/resume",
        curios_cps::Node::Cell { .. } => "cell/resume",
        curios_cps::Node::Box { .. } => "box/resume",
        curios_cps::Node::Intrinsic { .. } => "intrinsic/resume",
        curios_cps::Node::Foreign { .. } => "foreign/resume",
        _ => unreachable!("`split` builds only a call, a cell, a box, an intrinsic or a host call"),
    }
}
