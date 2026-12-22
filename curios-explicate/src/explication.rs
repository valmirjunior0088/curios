//! The CPS module under construction, and what each erased name has become in it.
//!
//! The explicator above this is a walk that decides *what* to write; this is everything the walk writes *through*. It owns the CPS module being built and the three correspondences that make a write possible — an arena value's CPS atom, an arena function's CPS identity, and a knot member's storage and forcing function — so that deciding and writing are not the same object's business.
//!
//! Nothing here descends into a block or chooses a branch. Every method either mints one CPS node, translates one erased name, answers one question about the knot, or writes a fixed instruction sequence whose shape does not depend on what it is wrapping. [`Explication::define_force`] is the largest and still obeys that rule: a knot member's forcing function is the same protocol whatever the member computes.

use {
    super::{FamilyEncoding, Layout, edge, sequence_get_op, sequence_rest_op},
    curios_common::Lineage,
    curios_num::Natural,
    std::collections::{BTreeMap, BTreeSet},
};

/// One computed member: a write-once result cell, a box holding what forcing it does next, the cycle a force that reaches it again runs, and its forcing function.
#[derive(Clone, Copy)]
pub struct KnotMember {
    pub result: curios_cps::ValueId,
    pub next: curios_cps::ValueId,
    pub cycle: curios_cps::FunctionId,
    pub force: curios_cps::FunctionId,
}

/// The CPS module being built, with the erased-to-CPS correspondence that every write consults.
pub struct Explication<'a> {
    source: &'a curios_anf::Module,
    module: curios_cps::Module,
    values: BTreeMap<curios_anf::ValueId, curios_cps::Atom>,
    functions: BTreeMap<curios_anf::FunctionId, curios_cps::FunctionId>,
    /// How many arguments each of those functions takes, by its CPS identity: what a callee is known by here, which may be reserved and not yet defined.
    arities: BTreeMap<curios_cps::FunctionId, usize>,
    /// The computed members of knots, each with its storage and its functions. A read of such a member explicates to a call of its forcing function right before the statement that reads it, so the member is computed on first use, once, and the tie is invisible to everything but this explication.
    knot_members: BTreeMap<curios_anf::ValueId, KnotMember>,
    /// What every nominal shape's CPS heap type is and what it is called, memoized across explication: rows it registers in `module`.
    layout: Layout<'a>,
    /// The lineage of the function whose body is being explicated, which every continuation and thunk made for it takes ([`Explication::explicating`]).
    lineage: Option<Lineage>,
}

impl<'a> Explication<'a> {
    /// Explicate what follows as the body of a function of `lineage`, handing back the lineage being explicated before, for the caller to put back.
    pub fn explicating(&mut self, lineage: Option<Lineage>) -> Option<Lineage> {
        std::mem::replace(&mut self.lineage, lineage)
    }

    /// The lineage of the function whose body is being explicated.
    pub fn lineage(&self) -> Option<Lineage> {
        self.lineage
    }

    pub fn new(source: &'a curios_anf::Module) -> Self {
        Self {
            source,
            module: curios_cps::Module::new(),
            values: BTreeMap::new(),
            functions: BTreeMap::new(),
            arities: BTreeMap::new(),
            knot_members: BTreeMap::new(),
            layout: Layout::new(source),
            lineage: None,
        }
    }

    /// Hand over the module built: explication is done with it.
    pub fn into_module(self) -> curios_cps::Module {
        self.module
    }

    /// Add `node` to the module, under a fresh identity.
    pub fn add_node(&mut self, node: curios_cps::Node) -> curios_cps::NodeId {
        self.module.add_node(node)
    }

    /// The node at `id`, where one stands there.
    pub fn node(&self, id: curios_cps::NodeId) -> Option<&curios_cps::Node> {
        self.module.node(id)
    }

    /// A fresh CPS value, with the hint it is printed by.
    pub fn add_value(&mut self, debug_name: Option<String>) -> curios_cps::ValueId {
        self.module.add_value(debug_name)
    }

    /// A function identity to be defined later, so a body may name it before it exists.
    pub fn reserve_function(&mut self) -> curios_cps::FunctionId {
        self.module.reserve_function()
    }

    /// Define the function reserved as `id`.
    pub fn define_function(&mut self, id: curios_cps::FunctionId, function: curios_cps::Function) {
        self.module.define_function(id, function);
    }

    /// A continuation identity to be defined later, so a jump may name it before it exists.
    pub fn reserve_continuation(&mut self) -> curios_cps::ContinuationId {
        self.module.reserve_continuation()
    }

    /// Define the continuation reserved as `id`.
    pub fn define_continuation(
        &mut self,
        id: curios_cps::ContinuationId,
        continuation: curios_cps::Continuation,
    ) {
        self.module.define_continuation(id, continuation);
    }

    /// Keep `function` out of line: no pass inlines it.
    pub fn keep_out_of_line(&mut self, function: curios_cps::FunctionId) {
        self.module.keep_out_of_line(function);
    }

    /// The module's suspension row, registered on first use.
    pub fn suspension_row(&mut self) -> curios_cps::RowId {
        self.module.suspension_row()
    }

    /// Make `entry` the module's entry function.
    pub fn set_entry(&mut self, entry: curios_cps::FunctionId) {
        self.module.set_entry(entry);
    }

    /// Reserve the CPS function an arena function explicates to, and record the mapping.
    pub fn bind_function(&mut self, arena: curios_anf::FunctionId) -> curios_cps::FunctionId {
        let id = self.module.reserve_function();
        let definition = self.source.function(arena).expect("live function");
        self.functions.insert(arena, id);
        self.arities.insert(id, definition.params.len());
        id
    }

    /// Let `arena` stand for `atom` from here on, handing back what it stood for before.
    pub fn stand_for(
        &mut self,
        arena: curios_anf::ValueId,
        atom: curios_cps::Atom,
    ) -> Option<curios_cps::Atom> {
        self.values.insert(arena, atom)
    }

    /// Put back what `arena` stood for before a scope rebound it ([`Explication::stand_for`]): `previous`, or nothing.
    pub fn restore_value(
        &mut self,
        arena: curios_anf::ValueId,
        previous: Option<curios_cps::Atom>,
    ) {
        match previous {
            Some(atom) => {
                self.values.insert(arena, atom);
            }
            None => {
                self.values.remove(&arena);
            }
        }
    }

    /// Record `knot` as the storage and forcing function of the computed member `value`.
    pub fn note_knot_member(&mut self, value: curios_anf::ValueId, knot: KnotMember) {
        self.knot_members.insert(value, knot);
    }

    /// The forcing function of the computed member `value`.
    pub fn knot_force(&self, value: curios_anf::ValueId) -> curios_cps::FunctionId {
        self.knot_members[&value].force
    }

    /// Whether every row of `schema`'s width shares it ([`Layout::is_shared`]).
    pub fn is_shared(&self, schema: curios_anf::ProductId) -> bool {
        self.layout.is_shared(schema)
    }

    /// The slot each of `schema`'s fields occupies in its heap type.
    pub fn product_slots(&mut self, schema: curios_anf::ProductId) -> Vec<usize> {
        self.layout.product_slots(&mut self.module, schema)
    }

    /// The arity every construction of `schema` carries.
    pub fn product_width(&mut self, schema: curios_anf::ProductId) -> usize {
        self.layout.product_width(&mut self.module, schema)
    }

    /// The heap type `schema` explicates to.
    pub fn product_identity(&mut self, schema: curios_anf::ProductId) -> curios_cps::RowId {
        self.layout.product_identity(&mut self.module, schema)
    }

    /// How `family`'s values are represented.
    pub fn family_encoding(&self, family: curios_anf::FamilyId) -> FamilyEncoding {
        self.layout.family_encoding(family)
    }

    /// The family `constructor` builds.
    pub fn constructor_family(
        &self,
        constructor: curios_anf::ConstructorId,
    ) -> curios_anf::FamilyId {
        self.layout.constructor_family(constructor)
    }

    /// `constructor`'s tag.
    pub fn constructor_tag(&self, constructor: curios_anf::ConstructorId) -> u32 {
        self.layout.constructor_tag(constructor)
    }

    /// The slot each of `constructor`'s relevant fields occupies in its family's heap type.
    pub fn constructor_slots(&mut self, constructor: curios_anf::ConstructorId) -> Vec<usize> {
        self.layout.constructor_slots(&mut self.module, constructor)
    }

    /// What a construction of `constructor` over `fields` is where it builds no row ([`Layout::bare_value`]).
    pub fn bare_value(
        &self,
        constructor: curios_anf::ConstructorId,
        fields: &[curios_cps::Atom],
    ) -> Option<curios_cps::Atom> {
        self.layout.bare_value(constructor, fields)
    }

    /// The row value `constructor` builds of `fields`.
    pub fn constructor_row(
        &mut self,
        constructor: curios_anf::ConstructorId,
        fields: Vec<curios_cps::Atom>,
    ) -> curios_cps::ValueExpr {
        self.layout
            .constructor_row(&mut self.module, constructor, fields)
    }

    /// The heap type `family` explicates to.
    pub fn row_identity(&mut self, family: curios_anf::FamilyId) -> curios_cps::RowId {
        self.layout.row_identity(&mut self.module, family)
    }

    /// Allocate the CPS value representing an arena value, carrying its source hint and what its type states, and record the mapping — the single choke point for every binder that names a source value.
    pub fn bind_value(&mut self, arena: curios_anf::ValueId) -> curios_cps::ValueId {
        let shape = self
            .source
            .value(arena)
            .expect("live value")
            .shape
            .and_then(|shape| match shape {
                curios_anf::BinderShape::Immediate => Some(curios_cps::BinderShape::Word),
                // An i31 or a boxed magnitude: it feeds no register and is no rope, so there is nothing to tell CPS.
                curios_anf::BinderShape::Number => None,
                curios_anf::BinderShape::Flt => Some(curios_cps::BinderShape::Float),
                curios_anf::BinderShape::Bytes => Some(curios_cps::BinderShape::Bytes),
                curios_anf::BinderShape::List => Some(curios_cps::BinderShape::List),
            });
        let value = self.module.add_value_def(curios_cps::ValueDef {
            debug_name: self.arena_value_name(arena),
            shape,
        });
        self.values.insert(arena, curios_cps::Atom::Value(value));
        value
    }

    pub fn arena_value_name(&self, id: curios_anf::ValueId) -> Option<String> {
        self.source
            .value(id)
            .expect("live value")
            .debug_name
            .clone()
    }

    /// What applying `atom` to `arguments` arguments calls, or `None` where no run arrives at the application: its callee is known here for a literal, or for a function of another arity.
    ///
    /// A value's type may be decided by an arm, a function of one argument under one and of two, or a number, under the other. Erasure under an arm's equations, and a copy that puts what a closure captured in its place, keep the other arm's application of what is known here (`documentation/design/compilation/a-read-is-no-evidence-of-what-its-operand-is.md`).
    pub fn explicate_callee(
        &self,
        atom: curios_anf::Atom,
        arguments: usize,
    ) -> Option<curios_cps::Callee> {
        match self.explicate_atom(atom) {
            curios_cps::Atom::Fun(function) => (self.arities[&function] == arguments)
                .then_some(curios_cps::Callee::Known(function)),
            curios_cps::Atom::Value(value) => Some(curios_cps::Callee::Closure(value)),
            curios_cps::Atom::Literal(_) => None,
            curios_cps::Atom::Filler => {
                unreachable!("no arena value is explicated to a filler")
            }
        }
    }

    /// What a call of a function applying `applied` must hand it to go, its result unread ([`curios_cps::Droppable::applying`]), over what each value stands for here. A knot member no force on this path has bound stands for nothing a call can hand, so a function applying one is kept.
    pub fn droppable(&self, applied: &BTreeSet<curios_anf::ValueId>) -> curios_cps::Droppable {
        let atoms = applied.iter().copied().map(curios_anf::Atom::Value);
        if !self.unforced_members(atoms.clone()).is_empty() {
            return curios_cps::Droppable::Never;
        }
        curios_cps::Droppable::applying(&self.module, atoms.map(|atom| self.explicate_atom(atom)))
    }

    pub fn explicate_atom(&self, atom: curios_anf::Atom) -> curios_cps::Atom {
        match atom {
            curios_anf::Atom::Value(value) => self
                .values
                .get(&value)
                .unwrap_or_else(|| panic!("explication lacks value {value}"))
                .clone(),
            curios_anf::Atom::Function(function) => curios_cps::Atom::Fun(
                *self
                    .functions
                    .get(&function)
                    .unwrap_or_else(|| panic!("explication lacks function {function}")),
            ),
            curios_anf::Atom::Constant(constant) => {
                curios_cps::Atom::Literal(self.explicate_constant(constant))
            }
        }
    }

    pub fn explicate_constant(&self, constant: curios_anf::ConstantId) -> curios_cps::Literal {
        match self.source.constant(constant).expect("live constant") {
            // Unit, Bool, and Byte collapse onto the Nat runtime carrier here, at the one-way door — never earlier.
            curios_anf::Constant::Unit => curios_cps::Literal::Nat(Natural::zero()),
            curios_anf::Constant::Bool(value) => {
                curios_cps::Literal::Nat(Natural::from(u32::from(*value)))
            }
            curios_anf::Constant::Nat(value) => curios_cps::Literal::Nat(value.clone()),
            curios_anf::Constant::Byte(value) => {
                curios_cps::Literal::Nat(Natural::from(u32::from(*value)))
            }
            curios_anf::Constant::Int(value) => curios_cps::Literal::Int(value.clone()),
            curios_anf::Constant::Flt(value) => curios_cps::Literal::Flt(*value),
            curios_anf::Constant::Bytes(value) => curios_cps::Literal::Bytes(value.clone()),
            // A standard stream is the small number its constant is, which its host reads back as an i31; every other handle is a reference its host makes.
            curios_anf::Constant::Handle(token) => curios_cps::Literal::Nat(Natural::from(*token)),
        }
    }

    /// A parameterless continuation over `body`, for a switch arm.
    pub fn continuation_of(&mut self, body: curios_cps::NodeId) -> curios_cps::ContinuationId {
        let continuation = self.module.reserve_continuation();
        self.module.define_continuation(
            continuation,
            curios_cps::Continuation {
                lineage: self.lineage,
                debug_name: None,
                params: Vec::new(),
                body,
                terminates: false,
            },
        );
        continuation
    }

    pub fn jump(
        &mut self,
        target: curios_cps::ContinuationId,
        args: Vec<curios_cps::Atom>,
    ) -> curios_cps::NodeId {
        self.module
            .add_node(curios_cps::Node::ApplyCont(curios_cps::Edge {
                target,
                args,
            }))
    }

    // === Functions and recursion =========================================

    /// Explicate a peel of a non-empty sequence: its head, and — where the arm reads it — the suffix after it.
    ///
    /// **The one place the compiler says how a sequence is taken apart**, `UnconsSequence`'s cons arm. A loop over a sequence peels it here too, its suffix the next turn's sequence, which the optimizer then holds as a window over the one the loop started from (`curios_cps`'s `optimize/fields.rs`).
    ///
    /// Neither read names an extent. `sequence_rest_op` takes a start and lets the value decide how much follows, so there is no count to derive.
    pub fn explicate_peel(
        &mut self,
        grain: curios_anf::SequenceGrain,
        sequence: &curios_cps::Atom,
        element: curios_cps::ValueId,
        suffix: Option<curios_cps::ValueId>,
        next: curios_cps::NodeId,
    ) -> curios_cps::NodeId {
        let next = match suffix {
            Some(suffix) => self.module.add_node(curios_cps::Node::LetIntrinsic {
                result: suffix,
                op: sequence_rest_op(grain),
                args: vec![
                    sequence.clone(),
                    curios_cps::Atom::Literal(curios_cps::Literal::Nat(Natural::one())),
                ],
                next,
            }),
            None => next,
        };

        self.module.add_node(curios_cps::Node::LetIntrinsic {
            result: element,
            op: sequence_get_op(grain),
            args: vec![
                sequence.clone(),
                curios_cps::Atom::Literal(curios_cps::Literal::Nat(Natural::zero())),
            ],
            next,
        })
    }

    /// Redirect each marked construction slot through a fresh value the caller settles: the atom is replaced in place, and the returned bindings are what [`Self::wrap_settles`] chains in front of the construction node. A store into a field the census marked indexed-only is where the value's whole future is known — it will only ever be indexed — so it is made (or proven) flat exactly there.
    pub fn settle_stores(
        &mut self,
        marked: &[bool],
        atoms: &mut [curios_cps::Atom],
    ) -> Vec<(curios_cps::ValueId, curios_cps::Atom)> {
        let mut settles = Vec::new();
        for (atom, _) in atoms.iter_mut().zip(marked).filter(|(_, marked)| **marked) {
            let settled = self.module.add_value(None);
            settles.push((settled, atom.clone()));
            *atom = curios_cps::Atom::Value(settled);
        }
        settles
    }

    /// Chain the settle bindings in front of `node`, preserving their field order.
    pub fn wrap_settles(
        &mut self,
        settles: Vec<(curios_cps::ValueId, curios_cps::Atom)>,
        node: curios_cps::NodeId,
    ) -> curios_cps::NodeId {
        settles
            .into_iter()
            .rev()
            .fold(node, |next, (result, atom)| {
                self.module.add_node(curios_cps::Node::LetIntrinsic {
                    result,
                    op: curios_cps::Intrinsic::ListSettle,
                    args: vec![atom],
                    next,
                })
            })
    }

    /// The knot members `atoms` read, in their order, that no force on the path being explicated has bound. A force binds its member to the value it answered for everything explicated after it on its path — the statements after it, the arms below them and the functions they bind — so a member a path has forced is read there as it stands, and one it has not is forced where it is read.
    pub fn unforced_members(
        &self,
        atoms: impl IntoIterator<Item = curios_anf::Atom>,
    ) -> Vec<curios_anf::ValueId> {
        let mut members = Vec::new();
        for atom in atoms {
            if let curios_anf::Atom::Value(value) = atom
                && self.knot_members.contains_key(&value)
                && !self.values.contains_key(&value)
                && !members.contains(&value)
            {
                members.push(value);
            }
        }
        members
    }

    // === Statements ======================================================

    /// What runs where a force reaches the member it is forcing: a closed function of no parameters that reports `Cycle` naming the member. The member's box holds it before its initializer is set there and again once a force has begun.
    pub fn define_cycle(&mut self, knot: KnotMember, hint: Option<String>) {
        let return_cont = self.module.reserve_continuation();
        let member = hint.clone().map(|name| self.module.add_member(name));
        let body = self
            .module
            .add_node(curios_cps::Node::Panic(curios_cps::Panic::Cycle(member)));
        self.module.define_function(
            knot.cycle,
            curios_cps::Function {
                lineage: self.lineage,
                debug_name: hint.map(|hint| format!("{hint}/cycle")),
                params: Vec::new(),
                return_cont,
                body,
                droppable: curios_cps::Droppable::Never,
                terminates: false,
            },
        );
    }

    /// Force a member through its result cell and its box. A filled result is answered as it is. Otherwise the box holds what forcing does next — the initializer, set there before any force can run — and the force sets the member's cycle there before it runs what it read, so a force that reaches its own member again runs the cycle. Setting the cycle releases the box's hold on the initializer as it starts, and this function captures only the storage, so a completed knot retains no initializer-only captures.
    pub fn define_force(&mut self, knot: KnotMember, hint: Option<String>) {
        let return_cont = self.module.reserve_continuation();
        let produced = self.module.add_value(None);
        let accepted = self.module.add_value(None);
        let returning = self.jump(return_cont, vec![curios_cps::Atom::Value(produced)]);
        let after_fill = self.module.reserve_continuation();
        self.module.define_continuation(
            after_fill,
            curios_cps::Continuation {
                lineage: self.lineage,
                debug_name: Some("knot/filled".into()),
                params: vec![accepted],
                body: returning,
                terminates: false,
            },
        );
        let fill = self.module.add_node(curios_cps::Node::Cell {
            op: curios_cps::CellOp::Fill,
            args: vec![
                curios_cps::Atom::Value(knot.result),
                curios_cps::Atom::Value(produced),
            ],
            return_to: after_fill,
        });
        let fill = self.module.add_node(curios_cps::Node::LetCont {
            continuations: vec![after_fill],
            body: fill,
        });
        let receive = self.module.reserve_continuation();
        self.module.define_continuation(
            receive,
            curios_cps::Continuation {
                lineage: self.lineage,
                debug_name: Some("knot/produced".into()),
                params: vec![produced],
                body: fill,
                terminates: false,
            },
        );
        let next = self.module.add_value(None);
        let run = self.module.add_node(curios_cps::Node::ApplyFun {
            callee: curios_cps::Callee::Closure(next),
            args: Vec::new(),
            return_to: receive,
        });
        let run = self.module.add_node(curios_cps::Node::LetCont {
            continuations: vec![receive],
            body: run,
        });
        let started = self.module.reserve_continuation();
        self.module.define_continuation(
            started,
            curios_cps::Continuation {
                lineage: self.lineage,
                debug_name: Some("knot/started".into()),
                params: Vec::new(),
                body: run,
                terminates: false,
            },
        );
        let start = self.module.add_node(curios_cps::Node::Box {
            op: curios_cps::BoxOp::Set,
            args: vec![
                curios_cps::Atom::Value(knot.next),
                curios_cps::Atom::Fun(knot.cycle),
            ],
            return_to: started,
        });
        let start = self.module.add_node(curios_cps::Node::LetCont {
            continuations: vec![started],
            body: start,
        });
        let read = self.module.reserve_continuation();
        self.module.define_continuation(
            read,
            curios_cps::Continuation {
                lineage: self.lineage,
                debug_name: Some("knot/next".into()),
                params: vec![next],
                body: start,
                terminates: false,
            },
        );
        let held = self.module.add_node(curios_cps::Node::Box {
            op: curios_cps::BoxOp::Get,
            args: vec![curios_cps::Atom::Value(knot.next)],
            return_to: read,
        });
        let held = self.module.add_node(curios_cps::Node::LetCont {
            continuations: vec![read],
            body: held,
        });
        let unforced = self.continuation_of(held);
        let cached = self.module.add_value(None);
        let forced = self.jump(return_cont, vec![curios_cps::Atom::Value(cached)]);
        let forced = self.continuation_of(forced);
        let present = self.module.add_value(None);
        let polled = self.module.add_node(curios_cps::Node::Switch {
            scrutinee: curios_cps::Atom::Value(present),
            cases: BTreeMap::from([(0, edge(unforced)), (1, edge(forced))]),
            default: None,
        });
        let polled = self.module.add_node(curios_cps::Node::LetCont {
            continuations: vec![unforced, forced],
            body: polled,
        });
        let after_poll = self.module.reserve_continuation();
        self.module.define_continuation(
            after_poll,
            curios_cps::Continuation {
                lineage: self.lineage,
                debug_name: Some("knot/polled".into()),
                params: vec![present, cached],
                body: polled,
                terminates: false,
            },
        );
        let poll = self.module.add_node(curios_cps::Node::Cell {
            op: curios_cps::CellOp::Poll,
            args: vec![curios_cps::Atom::Value(knot.result)],
            return_to: after_poll,
        });
        let body = self.module.add_node(curios_cps::Node::LetCont {
            continuations: vec![after_poll],
            body: poll,
        });
        self.module.define_function(
            knot.force,
            curios_cps::Function {
                lineage: self.lineage,
                debug_name: hint.map(|hint| format!("{hint}/force")),
                params: Vec::new(),
                return_cont,
                body,
                // The private memoization effects must survive even when this particular read's result is unused.
                droppable: curios_cps::Droppable::Never,
                terminates: false,
            },
        );
    }
}
