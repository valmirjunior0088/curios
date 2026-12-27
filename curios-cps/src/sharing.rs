//! What a module may write in place: each construction of a row into a value of that row dying beside it, and each update of a list into the list it is handed, which [`rebuild_in_place`](super::rebuild_in_place) spends ([A value costs when it is kept, not when it is named](../../documentation/design/compilation/a-value-costs-when-it-is-kept-not-when-it-is-named.md)).
//!
//! **One half proposes and the other is believed.** [`search`] states the most a module could be stated to do, writes among it; [`judgment`] walks the module and refuses what could write into an object something else holds, and the search gives that up. So a fault of the search costs a copy and never an answer. What stands here is what both read of a module: where each node sits, what is live there, and the flows below.
//!
//! **Payloads by slot.** A slot is a payload's where no write may go into a row its reads hand out, or hold, nor through one, wherever either flows, and may be stated shared by itself: a shared value stored in it leaves the construction one nothing else holds, so a leaf built over a payload read back out of another map is rebuilt, and every fork over it. A slot some such write may go through is a child's, and a shared value stored in it shares the construction, so one tree something else holds says nothing of another.
//!
//! **Constants by tag.** A constant is one global every use shares, and it reaches every parameter it is handed to and every read of a slot it is stored in, so the rows and the constructor tags of the constant data that may reach each value flow through slots, calls and returns; a value some constant of its row may be is rebuilt only within the arms of a test of its tag that rule every such tag out. A row's constructors share its slots, a leaf's payload a fork's child, so a slot is followed under the constructor that writes it and read under the one a test around the read decides.

mod handling;
use handling::*;

mod judgment;
use judgment::*;
pub use judgment::{Reason, Refused};

mod places;
use places::*;

mod search;
pub use search::Plan;
use search::*;

use {
    super::{
        Atom, Callee, ContinuationId, Copies, FunctionId, Intrinsic, Lattice, Literal, Module,
        Node, NodeId, Repr, RowId, Rules, Slot, Solver, ValueExpr, ValueId, atoms, return_edges,
    },
    std::{
        cell::RefCell,
        collections::{BTreeMap, BTreeSet},
        rc::Rc,
    },
};

/// A rebuild: the construction at `node`, of `row`, may write into `of`, writing only `slots`.
#[derive(Debug, Clone, PartialEq)]
pub struct Rebuild {
    pub node: NodeId,
    pub of: ValueId,
    pub row: RowId,
    pub slots: Vec<(usize, Atom)>,
}

/// What the module may write in place, in node order: every construction of a row it may rebuild, and every update of a list it may write into the list it was handed.
#[derive(Debug, Clone, PartialEq)]
pub struct InPlace {
    pub rows: Vec<Rebuild>,
    pub lists: Vec<NodeId>,
    /// The constructions and the updates that had a value to be written into and were refused it, with what refused it.
    pub refused: BTreeMap<NodeId, Refused>,
}

/// Judge both versions of every function that takes a value apart, before any is copied: which are worth a copy, which calls reach one, and what stands of each.
pub fn planned(module: &Module) -> Plan {
    let shape = Shape::of(module);
    let (tags, aggregates) = (constant_tags(module, &shape), aggregates(module, &shape));
    versions(&Believed::of(module, &shape, &aggregates, &tags))
}

/// What the module may write in place, over the module as `copies` of what `plan` names leave it.
pub fn in_place(module: &Module, plan: Plan, copies: &BTreeMap<FunctionId, Copies>) -> InPlace {
    let shape = Shape::of(module);
    let (tags, aggregates) = (constant_tags(module, &shape), aggregates(module, &shape));
    let believed = Believed::of(module, &shape, &aggregates, &tags);
    writes(&believed, plan.carried(copies))
}

/// The version of a function a judgment is of: its base version, or its reuse version, which may own the parameters it takes apart as a row, where the base version is only lent them.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum World {
    Base,
    Reuse,
}

/// What a value may be as far as taking it apart goes: a row or a tuple, and which of its fields, where it is a tuple, may hold one. A row's slots are followed by the row; a tuple has no name to key its fields by, so its value carries them.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
struct Aggregate {
    may_be: bool,
    fields: Fields,
    /// Whether an element of it may be a row, a tuple or a list, where it is a list.
    within: bool,
}

/// The fields of a tuple that may hold a row or a tuple: these, or any.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Fields {
    Of(BTreeSet<usize>),
    Any,
}

impl Default for Fields {
    fn default() -> Self {
        Fields::Of(BTreeSet::new())
    }
}

impl Aggregate {
    /// What a value the module cannot see into may be: anything.
    fn any() -> Self {
        Aggregate {
            may_be: true,
            fields: Fields::Any,
            within: true,
        }
    }
}

impl Lattice for Aggregate {
    fn bottom() -> Self {
        Aggregate::default()
    }

    fn join(&mut self, incoming: Self) {
        self.may_be |= incoming.may_be;
        self.within |= incoming.within;
        self.fields = match (std::mem::take(&mut self.fields), incoming.fields) {
            (Fields::Any, _) | (_, Fields::Any) => Fields::Any,
            (Fields::Of(mut left), Fields::Of(right)) => {
                left.extend(right);
                Fields::Of(left)
            }
        };
    }
}

/// The values that may be a row, a tuple or a list, which a read can take apart and a write land in: a construction of one, a list an operation answers, a read of a row's slot some construction of it stores one in, a read of a tuple's field its constructions store one in, an element of a list that may hold one, what a closure, a host, a cell, a box or an intrinsic call hands back, a parameter of a function the module does not see every caller of, and what flows from any of them through calls, jumps and returns. A number, an immediate's payload, bytes and a closure are none, so a slot holding numbers is no aggregate whatever its carrier says.
fn aggregates(module: &Module, shape: &Shape) -> BTreeSet<ValueId> {
    let arities = module.return_arities();
    let keys = shape
        .defs
        .keys()
        .map(|value| TagKey::Value(*value))
        .collect::<Vec<_>>();
    let arities = &arities;
    let anything = |node: Option<&Node>| {
        matches!(
            node,
            Some(
                Node::Cell { .. }
                    | Node::Box { .. }
                    | Node::Foreign { .. }
                    | Node::Intrinsic { .. }
                    | Node::ApplyFun {
                        callee: Callee::Closure(_),
                        ..
                    }
            )
        )
    };
    let facts = Solver::solve(keys, |rules| {
        let fact = |solver: &Solver<Aggregate, TagKey>, atom: &Atom| match atom {
            Atom::Value(value) => solver
                .fact(&TagKey::Value(*value))
                .cloned()
                .unwrap_or_default(),
            _ => Aggregate::default(),
        };
        for (value, def) in &shape.defs {
            let value = *value;
            let node = shape
                .binder
                .get(&value)
                .and_then(|binder| module.node(*binder));
            match *def {
                Def::Construction => match node {
                    Some(Node::LetValue {
                        value: ValueExpr::Row(row, atoms),
                        ..
                    }) => {
                        let (row, atoms) = (*row, atoms.clone());
                        rules.add(move |solver| {
                            solver.join(
                                TagKey::Value(value),
                                Aggregate {
                                    may_be: true,
                                    ..Aggregate::default()
                                },
                            );
                            for (index, atom) in atoms.iter().enumerate() {
                                let stored = fact(solver, atom);
                                solver.join(TagKey::Slot(Some(row), index), stored);
                            }
                        });
                    }
                    Some(Node::LetValue {
                        value: ValueExpr::Rebuilt { row, slots, .. },
                        ..
                    }) => {
                        let (row, slots) = (*row, slots.clone());
                        rules.add(move |solver| {
                            solver.join(
                                TagKey::Value(value),
                                Aggregate {
                                    may_be: true,
                                    ..Aggregate::default()
                                },
                            );
                            for (index, atom) in &slots {
                                let stored = fact(solver, atom);
                                solver.join(TagKey::Slot(Some(row), *index), stored);
                            }
                        });
                    }
                    Some(Node::LetValue {
                        value: ValueExpr::List(atoms),
                        ..
                    }) => {
                        let atoms = atoms.clone();
                        rules.add(move |solver| {
                            let within = atoms.iter().any(|atom| fact(solver, atom).may_be);
                            solver.join(
                                TagKey::Value(value),
                                Aggregate {
                                    may_be: true,
                                    within,
                                    ..Aggregate::default()
                                },
                            )
                        });
                    }
                    Some(Node::LetValue {
                        value: ValueExpr::Tuple(atoms),
                        ..
                    }) => {
                        let atoms = atoms.clone();
                        rules.add(move |solver| {
                            let fields = atoms
                                .iter()
                                .enumerate()
                                .filter(|(_, atom)| fact(solver, atom).may_be)
                                .map(|(index, _)| index)
                                .collect();
                            solver.join(
                                TagKey::Value(value),
                                Aggregate {
                                    may_be: true,
                                    fields: Fields::Of(fields),
                                    within: false,
                                },
                            );
                        });
                    }
                    _ => {}
                },
                Def::Field(of) => match node {
                    Some(Node::LetIntrinsic {
                        op: Intrinsic::RowGet(row, index),
                        ..
                    }) => {
                        let slot = TagKey::Slot(Some(*row), *index);
                        rules.add(move |solver| {
                            let read = solver.fact(&slot).cloned().unwrap_or_default();
                            solver.join(TagKey::Value(value), read);
                        });
                    }
                    Some(Node::LetIntrinsic {
                        op: Intrinsic::TupleGet(index),
                        ..
                    }) => {
                        let index = *index;
                        rules.add(move |solver| {
                            let holds = match solver
                                .fact(&TagKey::Value(of))
                                .map(|parent| &parent.fields)
                            {
                                Some(Fields::Of(fields)) => fields.contains(&index),
                                Some(Fields::Any) | None => true,
                            };
                            if holds {
                                solver.join(TagKey::Value(value), Aggregate::any());
                            }
                        });
                    }
                    _ => {}
                },
                // An element of a list that holds a row, a tuple or a list may be anything; one of a list of numbers, bytes or closures is none.
                Def::Element(of) => {
                    rules.add(move |solver| {
                        if fact(solver, &Atom::Value(of)).within {
                            solver.join(TagKey::Value(value), Aggregate::any());
                        }
                    });
                }
                // What an operation answers holds what the lists it is made of hold, and the element it writes or adds.
                Def::Holding => {
                    let held = match node {
                        Some(Node::LetIntrinsic { op, args, .. }) => args
                            .iter()
                            .enumerate()
                            .map(|(index, atom)| {
                                let element = matches!(
                                    (op, index),
                                    (Intrinsic::ListSet | Intrinsic::ListOverwrite, 2)
                                        | (Intrinsic::ListAppend, 1)
                                );
                                (element, atom.clone())
                            })
                            .collect(),
                        _ => Vec::new(),
                    };
                    rules.add(move |solver| {
                        let within = held.iter().any(|(element, atom)| {
                            let held = fact(solver, atom);
                            match element {
                                true => held.may_be,
                                false => held.within,
                            }
                        });
                        solver.join(
                            TagKey::Value(value),
                            Aggregate {
                                may_be: true,
                                within,
                                ..Aggregate::default()
                            },
                        )
                    });
                }
                Def::Other => {}
                Def::Param(function, index) => {
                    let open = shape.open.contains(&function);
                    let calls = shape.calls.get(&function).cloned().unwrap_or_default();
                    rules.add(move |solver| {
                        if open {
                            solver.join(TagKey::Value(value), Aggregate::any());
                        }
                        for call in &calls {
                            if let Some(Node::ApplyFun { args, .. }) = module.node(*call)
                                && let Some(atom) = args.get(index)
                            {
                                let handed = fact(solver, atom);
                                solver.join(TagKey::Value(value), handed);
                            }
                        }
                    });
                }
                Def::ContParam(continuation, index) => {
                    let entries = shape
                        .entries
                        .get(&continuation)
                        .cloned()
                        .unwrap_or_default();
                    let resumes = shape
                        .resumes
                        .get(&continuation)
                        .cloned()
                        .unwrap_or_default();
                    rules.add(move |solver| {
                        for entry in &entries {
                            if let Some(atom) = entry.args.get(index) {
                                let handed = fact(solver, atom);
                                solver.join(TagKey::Value(value), handed);
                            }
                        }
                        for node in &resumes {
                            let returned = match module.node(*node) {
                                Some(Node::ApplyFun {
                                    callee: Callee::Known(callee),
                                    ..
                                }) => solver
                                    .fact(&TagKey::Returned(*callee, index))
                                    .cloned()
                                    .unwrap_or_default(),
                                other if anything(other) => Aggregate::any(),
                                _ => Aggregate::default(),
                            };
                            solver.join(TagKey::Value(value), returned);
                        }
                    });
                }
            }
        }
        for (function, nodes) in &shape.returns {
            let function = *function;
            for node in nodes {
                let node = *node;
                rules.add(move |solver| {
                    let arity = arities.of(function);
                    let handed: Vec<(usize, Aggregate)> = match module.node(node) {
                        Some(Node::ApplyCont(_) | Node::Switch { .. }) => {
                            handed_back(module, function, node)
                                .into_iter()
                                .map(|(index, atom)| (index, fact(solver, atom)))
                                .collect()
                        }
                        Some(Node::ApplyFun {
                            callee: Callee::Known(callee),
                            ..
                        }) => (0..arity)
                            .map(|index| {
                                let returned = solver
                                    .fact(&TagKey::Returned(*callee, index))
                                    .cloned()
                                    .unwrap_or_default();
                                (index, returned)
                            })
                            .collect(),
                        other if anything(other) => {
                            (0..arity).map(|index| (index, Aggregate::any())).collect()
                        }
                        _ => Vec::new(),
                    };
                    for (index, handed) in handed {
                        solver.join(TagKey::Returned(function, index), handed);
                    }
                });
            }
        }
    });
    facts
        .into_iter()
        .filter_map(|(key, fact)| match key {
            TagKey::Value(value) if fact.may_be => Some(value),
            _ => None,
        })
        .collect()
}

/// A slot of a row as its sharing is followed: the row, its constructor's tag where a construction writes one and a test around a read decides it, and the slot. No tag stands for any constructor, which is a row's one where it holds no tag.
type SlotKey = (RowId, Option<u32>, usize);

/// The constructor a construction of a row writes, as far as the construction says.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Constructor {
    /// The row's one, which holds no tag.
    Only,
    /// The one a literal tag states.
    Tagged(u32),
    /// Any: the tag is no literal, so a read under each may be a read of what is written.
    Computed,
}

/// The constructor a construction of `row` over `atoms` writes.
fn written_constructor(module: &Module, row: RowId, atoms: &[Atom]) -> Constructor {
    match (module.row(row).slots.first(), atoms.first()) {
        (Some(Slot::Tag), Some(Atom::Literal(Literal::Nat(tag)))) => {
            u32::try_from(tag).map_or(Constructor::Computed, Constructor::Tagged)
        }
        (Some(Slot::Tag), _) => Constructor::Computed,
        _ => Constructor::Only,
    }
}

/// The slot the row read binding a field of `of` at `read` reads: under the tag a test around the read decides, or under any. A tuple's field is no slot.
fn slot_read(module: &Module, shape: &Shape, of: ValueId, read: NodeId) -> Option<SlotKey> {
    let Some(Node::LetIntrinsic {
        op: Intrinsic::RowGet(row, index),
        ..
    }) = module.node(read)
    else {
        return None;
    };
    Some((*row, guard(module, shape, *row, of, read), *index))
}

/// The most that may be written into a value or into a part of it, wherever either flows.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Default)]
enum Sought {
    #[default]
    Nothing,
    /// An update of the list it is, or that is an element of it: a slot that hands one out loses that update alone where it is stated shared, and its construction stays one nothing else holds.
    Update,
    /// A rebuild of the row it is, or any write into what a slot of it hands out.
    Rebuild,
}

impl Lattice for Sought {
    fn bottom() -> Self {
        Sought::default()
    }

    fn join(&mut self, incoming: Self) {
        *self = (*self).max(incoming);
    }
}

/// What is asked what may be written into it: a value, a function's result at one position, a row's slot, that slot where the construction writing it states no tag, a tuple's field, or a list's element.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Ask {
    Value(ValueId),
    Returned(FunctionId, usize),
    Slot(SlotKey),
    Unstated(RowId, usize),
    Field(usize),
    Element,
}

/// The payload slots: each slot a construction writes where no write may go into a row its reads hand out, or hold, nor through one, wherever either flows — through calls, jumps and returns, and through the slots, the tuples and the lists it is stored in again. A slot some such write may go through is a child's, shared with the construction that holds it, so one tree something else holds says nothing of another; a payload's carries its own fact, so a leaf over a payload something else holds is still a leaf nothing else holds. **What reads a part without writing asks nothing of the slot**: a value the program reads one field of may be shared in its slot for nothing. Which slots are payloads decides what the facts can prove and never whether they hold: a slot's fact covers every store into it.
fn payload_slots(module: &Module, shape: &Shape) -> BTreeSet<SlotKey> {
    let arities = module.return_arities();
    let arities = &arities;
    let keys = shape
        .defs
        .keys()
        .map(|value| Ask::Value(*value))
        .collect::<Vec<_>>();
    let sought =
        |solver: &Solver<Sought, Ask>, key: Ask| solver.fact(&key).copied().unwrap_or_default();
    let facts = Solver::solve(keys, |rules| {
        // What a write may be made into.
        rules.add(move |solver| {
            for (node, targets) in &shape.into {
                let sought = match module[*node] {
                    Node::LetIntrinsic { .. } => Sought::Update,
                    _ => Sought::Rebuild,
                };
                for value in targets {
                    solver.join(Ask::Value(*value), sought);
                }
            }
        });
        // A write into what is read out of a value goes through that value, a list's element as a row's slot.
        for (value, def) in &shape.defs {
            let (of, through) = match def {
                Def::Field(of) => (*of, Sought::Rebuild),
                Def::Element(of) => (*of, Sought::Nothing),
                _ => continue,
            };
            let value = *value;
            rules.add(move |solver| {
                let fact = sought(solver, Ask::Value(value));
                if fact != Sought::Nothing {
                    solver.join(Ask::Value(of), fact.max(through));
                }
            });
        }
        // What is asked of a parameter, a result, a slot, a field or an element is asked of what it is handed or holds.
        let hand = move |rules: &mut Rules<'_, Sought, Ask>, atom: &Atom, asked: Vec<Ask>| {
            if let Atom::Value(handed) = atom {
                let handed = *handed;
                rules.add(move |solver| {
                    for key in &asked {
                        let fact = sought(solver, *key);
                        solver.join(Ask::Value(handed), fact);
                    }
                });
            }
        };
        for (node_id, (block, _)) in &shape.place {
            let node_id = *node_id;
            let Some(node) = module.node(node_id) else {
                continue;
            };
            let function = shape.owner[block];
            let own_return = module
                .function(function)
                .map(|function| function.return_cont);
            let handed_to = |target: ContinuationId, index: usize| match Some(target) == own_return
            {
                true => Some(Ask::Returned(function, index)),
                false => module
                    .continuation(target)
                    .and_then(|target| target.params.get(index))
                    .map(|param| Ask::Value(*param)),
            };
            match node {
                Node::LetValue { value, .. } => match value {
                    ValueExpr::Row(row, atoms) => {
                        // A construction whose tag is computed may be read under any, so what any read of the slot asks is asked of what it stores.
                        let constructor = written_constructor(module, *row, atoms);
                        for (index, atom) in atoms.iter().enumerate() {
                            let asked = match constructor {
                                Constructor::Only => vec![Ask::Slot((*row, None, index))],
                                Constructor::Tagged(tag) => vec![
                                    Ask::Slot((*row, Some(tag), index)),
                                    Ask::Slot((*row, None, index)),
                                ],
                                Constructor::Computed => vec![Ask::Unstated(*row, index)],
                            };
                            hand(rules, atom, asked);
                        }
                    }
                    ValueExpr::Tuple(atoms) => {
                        for (index, atom) in atoms.iter().enumerate() {
                            hand(rules, atom, vec![Ask::Field(index)]);
                        }
                    }
                    ValueExpr::List(atoms) => {
                        for atom in atoms {
                            hand(rules, atom, vec![Ask::Element]);
                        }
                    }
                    ValueExpr::Literal(_) | ValueExpr::Rebuilt { .. } => {}
                },
                Node::LetIntrinsic {
                    result, op, args, ..
                } => {
                    let result = *result;
                    let read = match (op, args.first()) {
                        (Intrinsic::RowGet(..), Some(Atom::Value(of))) => {
                            slot_read(module, shape, *of, node_id).map_or(Vec::new(), |slot| {
                                vec![Ask::Slot(slot), Ask::Unstated(slot.0, slot.2)]
                            })
                        }
                        (Intrinsic::TupleGet(index), _) => vec![Ask::Field(*index)],
                        (Intrinsic::ListGet, _) => vec![Ask::Element],
                        _ => Vec::new(),
                    };
                    if !read.is_empty() {
                        rules.add(move |solver| {
                            let fact = sought(solver, Ask::Value(result));
                            for key in &read {
                                solver.join(*key, fact);
                            }
                        });
                    }
                    // What an operation answers may be its operand's storage, so a write into the answer is one into the operand, and the element it writes or adds is a list's.
                    if op.result_repr() == Repr::List {
                        for (index, atom) in args.iter().enumerate() {
                            let asked = match (op, index) {
                                (Intrinsic::ListSet, 2) | (Intrinsic::ListAppend, 1) => {
                                    Ask::Element
                                }
                                _ => Ask::Value(result),
                            };
                            hand(rules, atom, vec![asked]);
                        }
                    }
                }
                Node::ApplyFun {
                    callee: Callee::Known(callee),
                    args,
                    return_to,
                } => {
                    let callee = *callee;
                    if let Some(definition) = module.function(callee) {
                        for (param, atom) in definition.params.iter().zip(args) {
                            hand(rules, atom, vec![Ask::Value(*param)]);
                        }
                    }
                    // What a call's result is handed to asks of what the callee hands back, a tail call's of what its own function's callers ask.
                    let resumed = match Some(*return_to) == own_return {
                        true => (0..arities.of(function))
                            .map(|index| (index, Ask::Returned(function, index)))
                            .collect::<Vec<_>>(),
                        false => module
                            .continuation(*return_to)
                            .into_iter()
                            .flat_map(|resume| resume.params.iter().enumerate())
                            .map(|(index, param)| (index, Ask::Value(*param)))
                            .collect(),
                    };
                    rules.add(move |solver| {
                        for (index, asked) in &resumed {
                            let fact = sought(solver, *asked);
                            solver.join(Ask::Returned(callee, *index), fact);
                        }
                    });
                }
                Node::ApplyCont(edge) => {
                    for (index, atom) in edge.args.iter().enumerate() {
                        hand(
                            rules,
                            atom,
                            handed_to(edge.target, index).into_iter().collect(),
                        );
                    }
                }
                Node::Switch { cases, default, .. } => {
                    for edge in cases.values().chain(default.as_ref()) {
                        for (index, atom) in edge.args.iter().enumerate() {
                            hand(
                                rules,
                                atom,
                                handed_to(edge.target, index).into_iter().collect(),
                            );
                        }
                    }
                }
                _ => {}
            }
        }
    });
    let sought = |key: Ask| facts.get(&key).copied().unwrap_or_default();
    let mut payload = BTreeSet::new();
    for node_id in shape.place.keys() {
        if let Some(Node::LetValue {
            value: ValueExpr::Row(row, atoms),
            ..
        }) = module.node(*node_id)
        {
            let tag = match written_constructor(module, *row, atoms) {
                Constructor::Only => None,
                Constructor::Tagged(tag) => Some(tag),
                // No key names its slots, so a read of what it stores is one something may write into.
                Constructor::Computed => continue,
            };
            for index in 0..atoms.len() {
                let slot = (*row, tag, index);
                let mut fact = sought(Ask::Slot(slot));
                fact.join(sought(Ask::Slot((*row, None, index))));
                if fact != Sought::Rebuild {
                    payload.insert(slot);
                }
            }
        }
    }
    payload
}

/// A function's body or a continuation's: a chain of nodes, entered at its first.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Block {
    Body(FunctionId),
    Cont(ContinuationId),
}

/// A parameter a value may be handed to for reading alone, its holder keeping it: a known function's or a continuation's, by its place.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Receiver {
    Param(FunctionId, usize),
    ContParam(ContinuationId, usize),
}

/// Where a value is defined.
#[derive(Debug, Clone, Copy)]
enum Def {
    Param(FunctionId, usize),
    ContParam(ContinuationId, usize),
    /// A projection of a value, by a row read or a tuple read.
    Field(ValueId),
    /// An element a list read hands out of the list it reads.
    Element(ValueId),
    /// A construction or a rebuild: fresh where it is no constant.
    Construction,
    /// A list an operation answers: storage of its own, or what its list operands' storage is, holding every element they hold and the one it writes or adds.
    Holding,
    /// A literal, an operation's result: no row.
    Other,
}

/// One way a continuation is entered: the arguments a jump or a switch's edge hands it, and the switch and key where it is a case.
#[derive(Debug, Clone)]
struct Entry {
    args: Vec<Atom>,
    case: Option<(NodeId, u32)>,
}

/// Blocks a walk reached, shared with whoever asks for them again.
type Blocks = Rc<BTreeSet<Block>>;

/// The module read once: where each node sits, how each value is defined and used, and what is live where.
struct Shape {
    /// The block and the place along it of every node of a live function.
    place: BTreeMap<NodeId, (Block, usize)>,
    /// The function each block belongs to.
    owner: BTreeMap<Block, FunctionId>,
    /// The blocks a block's last node transfers to within its function.
    successors: BTreeMap<Block, Vec<Block>>,
    /// The block each continuation is defined in, and the place of the node defining it.
    defined_at: BTreeMap<ContinuationId, NodeId>,
    defs: BTreeMap<ValueId, Def>,
    /// The node binding each value a node binds.
    binder: BTreeMap<ValueId, NodeId>,
    /// The function each value belongs to.
    home: BTreeMap<ValueId, FunctionId>,
    /// The one row a value is read at, by every row read and row test of it.
    read_at: BTreeMap<ValueId, Option<RowId>>,
    /// The row reads of each value: the row and what the read binds.
    row_reads: BTreeMap<ValueId, Vec<(RowId, ValueId)>>,
    /// What is live on entry to each block.
    live_in: BTreeMap<Block, BTreeSet<ValueId>>,
    /// The last place along its block each value is named at.
    last_named: BTreeMap<(Block, ValueId), usize>,
    /// The nodes that name each value whole: that hand it on, store it, capture it or make another list of it, and do not only read a part of it, measure it or update it at an index.
    whole: BTreeMap<ValueId, Vec<NodeId>>,
    /// The known calls of each function.
    calls: BTreeMap<FunctionId, Vec<NodeId>>,
    /// The calls each continuation resumes, and the edges of a switch that enter it with their case.
    resumes: BTreeMap<ContinuationId, Vec<NodeId>>,
    entries: BTreeMap<ContinuationId, Vec<Entry>>,
    returns: BTreeMap<FunctionId, Vec<NodeId>>,
    /// The functions whose parameters callers outside the module's sight hand values to: the escaping ones and the entry.
    open: BTreeSet<FunctionId>,
    /// The values that may be constant data, each a global every use of it shares.
    constant: BTreeSet<ValueId>,
    /// The constructions of a row in each function, any of which a rebuild may become, writing into a value of that row in place.
    writes: BTreeMap<FunctionId, Vec<NodeId>>,
    /// What each construction of a row and each update of a list may be written into, as far as names say: each value read as that row on every path to the construction, or the update's list, that nothing names from there on and that a run binds again before it comes back.
    into: BTreeMap<NodeId, Vec<ValueId>>,
    /// The payload slots ([`payload_slots`]), each carrying its own sharing.
    payload: BTreeSet<SlotKey>,
    /// What the functions defined at a node capture, those nested in them included.
    captures: BTreeMap<NodeId, BTreeSet<ValueId>>,
    /// The results a function hands back as reads of one parameter ([`Shape::find_accessors`]): the parameter, and the slots its returns read.
    accessors: BTreeMap<(FunctionId, usize), (usize, BTreeSet<SlotKey>)>,
    /// The blocks reachable from a block's successors without entering another, the first of each key, where it names one, as asked.
    reach: RefCell<BTreeMap<(Option<Block>, Block), Blocks>>,
}

impl Shape {
    fn of(module: &Module) -> Self {
        let mut shape = Shape {
            place: BTreeMap::new(),
            owner: BTreeMap::new(),
            successors: BTreeMap::new(),
            defined_at: BTreeMap::new(),
            defs: BTreeMap::new(),
            binder: BTreeMap::new(),
            home: BTreeMap::new(),
            read_at: BTreeMap::new(),
            row_reads: BTreeMap::new(),
            live_in: BTreeMap::new(),
            last_named: BTreeMap::new(),
            whole: BTreeMap::new(),
            calls: BTreeMap::new(),
            resumes: BTreeMap::new(),
            entries: BTreeMap::new(),
            returns: BTreeMap::new(),
            open: module.escaping_in_bodies().as_ref().clone(),
            constant: module.constant_data(),
            writes: BTreeMap::new(),
            into: BTreeMap::new(),
            payload: BTreeSet::new(),
            captures: BTreeMap::new(),
            accessors: BTreeMap::new(),
            reach: RefCell::new(BTreeMap::new()),
        };
        shape.open.extend(module.entry());
        let mut free = BTreeMap::<FunctionId, BTreeSet<ValueId>>::new();
        let mut nested = BTreeMap::<NodeId, Vec<FunctionId>>::new();
        let mut blocks = BTreeMap::<Block, Vec<NodeId>>::new();
        for (function, definition) in module.live_functions() {
            for (index, param) in definition.params.iter().enumerate() {
                shape.defs.insert(*param, Def::Param(function, index));
                shape.home.insert(*param, function);
            }
            let mut bound = definition.params.iter().copied().collect::<BTreeSet<_>>();
            let mut named = BTreeSet::new();
            let mut work = vec![(Block::Body(function), definition.body)];
            while let Some((block, start)) = work.pop() {
                shape.owner.insert(block, function);
                let mut chain = Vec::new();
                let mut at = start;
                loop {
                    shape.place.insert(at, (block, chain.len()));
                    chain.push(at);
                    let node = &module[at];
                    if matches!(
                        node,
                        Node::LetValue {
                            value: ValueExpr::Row(..),
                            ..
                        }
                    ) {
                        shape.writes.entry(function).or_default().push(at);
                    }
                    let called = match node {
                        Node::ApplyFun {
                            callee: Callee::Closure(closure),
                            ..
                        } => Some(*closure),
                        // What every other node names is an atom of it.
                        _ => None,
                    };
                    let handed = atoms(node).into_iter().filter_map(|atom| match atom {
                        Atom::Value(value) => Some(*value),
                        Atom::Fun(_) | Atom::Literal(_) | Atom::Filler => None,
                    });
                    for value in handed.chain(called) {
                        named.insert(value);
                        shape.last_named.insert((block, value), chain.len() - 1);
                    }
                    let in_part = match node {
                        Node::LetIntrinsic { op, args, .. } => match Handling::of(*op) {
                            Handling::Part | Handling::Use => args.len(),
                            // What stood at the index an update writes may be missing, as what stood in a slot a rebuild writes may.
                            Handling::Set => 1,
                            Handling::Append | Handling::Lists => 0,
                        },
                        _ => 0,
                    };
                    for atom in atoms(node).into_iter().skip(in_part) {
                        if let Atom::Value(value) = atom {
                            shape.whole.entry(*value).or_default().push(at);
                        }
                    }
                    match node {
                        Node::LetValue {
                            result,
                            value,
                            next,
                        } => {
                            bound.insert(*result);
                            shape.home.insert(*result, function);
                            shape.binder.insert(*result, at);
                            shape.defs.insert(
                                *result,
                                match value {
                                    ValueExpr::Literal(_) => Def::Other,
                                    ValueExpr::List(_)
                                    | ValueExpr::Tuple(_)
                                    | ValueExpr::Row(..)
                                    | ValueExpr::Rebuilt { .. } => Def::Construction,
                                },
                            );
                            at = *next;
                        }
                        Node::LetIntrinsic {
                            result,
                            op,
                            args,
                            next,
                        } => {
                            bound.insert(*result);
                            shape.home.insert(*result, function);
                            shape.binder.insert(*result, at);
                            let def = match (op, args.first()) {
                                (
                                    Intrinsic::RowGet(..) | Intrinsic::TupleGet(_),
                                    Some(Atom::Value(of)),
                                ) => {
                                    if let Intrinsic::RowGet(row, _) = op {
                                        shape
                                            .row_reads
                                            .entry(*of)
                                            .or_default()
                                            .push((*row, *result));
                                    }
                                    Def::Field(*of)
                                }
                                (Intrinsic::ListGet, Some(Atom::Value(of))) => Def::Element(*of),
                                // Every operation that answers a list makes it of the lists it is handed.
                                (op, _) if op.result_repr() == Repr::List => Def::Holding,
                                _ => Def::Other,
                            };
                            shape.defs.insert(*result, def);
                            if let (
                                Intrinsic::RowGet(row, _) | Intrinsic::IsRow(row),
                                Some(Atom::Value(read)),
                            ) = (op, args.first())
                            {
                                let entry = shape.read_at.entry(*read).or_insert(Some(*row));
                                if *entry != Some(*row) {
                                    *entry = None;
                                }
                            }
                            at = *next;
                        }
                        Node::LetFun { functions, body } => {
                            nested.insert(at, functions.clone());
                            at = *body;
                        }
                        Node::LetCont {
                            continuations,
                            body,
                        } => {
                            for continuation in continuations {
                                if let Some(definition) = module.continuation(*continuation) {
                                    shape.defined_at.insert(*continuation, at);
                                    for (index, param) in definition.params.iter().enumerate() {
                                        bound.insert(*param);
                                        shape.home.insert(*param, function);
                                        shape
                                            .defs
                                            .insert(*param, Def::ContParam(*continuation, index));
                                    }
                                    work.push((Block::Cont(*continuation), definition.body));
                                }
                            }
                            at = *body;
                        }
                        terminator => {
                            let mut successors = Vec::new();
                            let mut enter = |target: ContinuationId| {
                                if target != definition.return_cont {
                                    successors.push(Block::Cont(target));
                                }
                            };
                            match terminator {
                                Node::ApplyFun {
                                    callee, return_to, ..
                                } => {
                                    if let Callee::Known(callee) = callee {
                                        shape.calls.entry(*callee).or_default().push(at);
                                    }
                                    match *return_to == definition.return_cont {
                                        true => shape.returns.entry(function).or_default().push(at),
                                        false => {
                                            shape.resumes.entry(*return_to).or_default().push(at)
                                        }
                                    }
                                    enter(*return_to);
                                }
                                Node::Foreign { return_to, .. }
                                | Node::Cell { return_to, .. }
                                | Node::Box { return_to, .. }
                                | Node::Intrinsic { return_to, .. } => {
                                    match *return_to == definition.return_cont {
                                        true => shape.returns.entry(function).or_default().push(at),
                                        false => {
                                            shape.resumes.entry(*return_to).or_default().push(at)
                                        }
                                    }
                                    enter(*return_to);
                                }
                                Node::ApplyCont(edge) => {
                                    match edge.target == definition.return_cont {
                                        true => shape.returns.entry(function).or_default().push(at),
                                        false => {
                                            shape.entries.entry(edge.target).or_default().push(
                                                Entry {
                                                    args: edge.args.clone(),
                                                    case: None,
                                                },
                                            )
                                        }
                                    }
                                    enter(edge.target);
                                }
                                Node::Switch { cases, default, .. } => {
                                    // An edge to the function's return hands its arguments back, as a jump there does, and enters no continuation.
                                    if !return_edges(terminator, definition.return_cont).is_empty()
                                    {
                                        shape.returns.entry(function).or_default().push(at);
                                    }
                                    let keyed = cases.iter().map(|(key, edge)| (Some(*key), edge));
                                    for (key, edge) in
                                        keyed.chain(default.iter().map(|edge| (None, edge)))
                                    {
                                        if edge.target != definition.return_cont {
                                            shape.entries.entry(edge.target).or_default().push(
                                                Entry {
                                                    args: edge.args.clone(),
                                                    case: key.map(|key| (at, key)),
                                                },
                                            );
                                        }
                                        enter(edge.target);
                                    }
                                }
                                _ => {}
                            }
                            shape.successors.insert(block, successors);
                            break;
                        }
                    }
                }
                blocks.insert(block, chain);
            }
            free.insert(function, named.difference(&bound).copied().collect());
        }
        // What a nested function names and binds nowhere is captured where it is defined, so a function's free values include its members'.
        loop {
            let mut changed = false;
            for (node, members) in &nested {
                let Some((block, _)) = shape.place.get(node) else {
                    continue;
                };
                let function = shape.owner[block];
                let captured = members
                    .iter()
                    .flat_map(|member| free.get(member).cloned().unwrap_or_default())
                    .filter(|value| shape.home.get(value) != Some(&function))
                    .collect::<Vec<_>>();
                let entry = free.entry(function).or_default();
                for value in captured {
                    changed |= entry.insert(value);
                }
            }
            if !changed {
                break;
            }
        }
        // A function defined at a node names what it captures there.
        for (node, members) in &nested {
            let Some(&(block, at)) = shape.place.get(node) else {
                continue;
            };
            for value in members
                .iter()
                .flat_map(|member| free.get(member).cloned().unwrap_or_default())
            {
                shape.captures.entry(*node).or_default().insert(value);
                let last = shape.last_named.entry((block, value)).or_insert(at);
                *last = (*last).max(at);
                shape.whole.entry(value).or_default().push(*node);
            }
        }
        shape.find_accessors(module);
        shape.live_in = live_in(module, &shape, &blocks);
        shape.into = shape.targets(module);
        shape.payload = payload_slots(module, &shape);
        shape
    }

    /// What each construction of a row and each update of a list may be written into ([`Shape::into`]).
    fn targets(&self, module: &Module) -> BTreeMap<NodeId, Vec<ValueId>> {
        let mut by_row = BTreeMap::<(FunctionId, RowId), Vec<ValueId>>::new();
        for (value, row) in &self.read_at {
            if let (Some(row), Some(function)) = (row, self.home.get(value)) {
                by_row.entry((*function, *row)).or_default().push(*value);
            }
        }
        let mut into = BTreeMap::new();
        for (node, (block, _)) in &self.place {
            let targets = match &module[*node] {
                Node::LetValue {
                    result,
                    value: ValueExpr::Row(row, _),
                    ..
                } if !self.constant.contains(result) => by_row
                    .get(&(self.owner[block], *row))
                    .into_iter()
                    .flatten()
                    .copied()
                    .filter(|of| {
                        !self.live_at(*node, *of)
                            && self.in_scope(*of, *node)
                            && self.read_as_row_before(*of, *row, *node)
                            && !self.returns_without_rebinding(*of, *node)
                    })
                    .collect(),
                Node::LetIntrinsic {
                    op: Intrinsic::ListSet,
                    args,
                    ..
                } => match &args[0] {
                    Atom::Value(list)
                        if !self.live_past(*node, *list)
                            && !self.returns_without_rebinding(*list, *node) =>
                    {
                        vec![*list]
                    }
                    _ => Vec::new(),
                },
                _ => Vec::new(),
            };
            if !targets.is_empty() {
                into.insert(*node, targets);
            }
        }
        into
    }

    /// Find the accessors: the results a function hands back, at every return, as a read of one parameter's slot. A tail call or an operation hands back what the function reads nothing of.
    fn find_accessors(&mut self, module: &Module) {
        let arities = module.return_arities();
        for (function, nodes) in &self.returns {
            for index in 0..arities.of(*function) {
                let reads = nodes.iter().map(|node| {
                    let handed = handed_back(module, *function, *node);
                    let read = handed.iter().filter(|(at, _)| *at == index);
                    let read = read.map(|(_, atom)| self.read_of_a_param(module, *function, atom));
                    read.collect::<Option<Vec<_>>>()
                        .filter(|read| !read.is_empty())
                });
                let Some(reads) = reads.collect::<Option<Vec<_>>>() else {
                    continue;
                };
                let (params, slots) = reads.concat().into_iter().unzip::<_, _, BTreeSet<_>, _>();
                if let [param] = params.into_iter().collect::<Vec<_>>()[..] {
                    self.accessors.insert((*function, index), (param, slots));
                }
            }
        }
    }

    /// The parameter of `function` and the slot of it that what `atom` names is bound by a read of.
    fn read_of_a_param(
        &self,
        module: &Module,
        function: FunctionId,
        atom: &Atom,
    ) -> Option<(usize, SlotKey)> {
        let Atom::Value(value) = atom else {
            return None;
        };
        let (Some(Def::Field(of)), Some(read)) = (self.defs.get(value), self.binder.get(value))
        else {
            return None;
        };
        match self.defs.get(of) {
            Some(Def::Param(home, param)) if *home == function => {
                slot_read(module, self, *of, *read).map(|slot| (*param, slot))
            }
            _ => None,
        }
    }

    /// Whether `value` is named past `node`: later along its block, or on entry to a block after it.
    fn live_past(&self, node: NodeId, value: ValueId) -> bool {
        let (block, at) = self.place[&node];
        self.last_named
            .get(&(block, value))
            .is_some_and(|last| *last > at)
            || self.successors[&block].iter().any(|successor| {
                self.live_in
                    .get(successor)
                    .is_some_and(|live| live.contains(&value))
            })
    }

    /// Whether `value` is named at `node` or past it.
    fn live_at(&self, node: NodeId, value: ValueId) -> bool {
        let (block, at) = self.place[&node];
        self.last_named
            .get(&(block, value))
            .is_some_and(|last| *last >= at)
            || self.live_past(node, value)
    }

    /// Whether `to` can run after `from` in their function on a path that never enters `closed`.
    fn reaches_outside(&self, closed: Option<Block>, from: NodeId, to: NodeId) -> bool {
        let ((from_block, from_at), (to_block, to_at)) = (self.place[&from], self.place[&to]);
        (from_block == to_block && to_at > from_at)
            || self.reached(closed, from_block).contains(&to_block)
    }

    /// Whether `to` can run after `from` while `value` is still the value `from` names: on a path that does not enter the block binding it, where a run binds it again.
    fn reaches_holding(&self, value: ValueId, from: NodeId, to: NodeId) -> bool {
        self.reaches_outside(self.home(value), from, to)
    }

    /// The block that binds `value`: its function's body, its continuation's, or the one its binder sits along.
    fn home(&self, value: ValueId) -> Option<Block> {
        match self.defs.get(&value) {
            Some(Def::Param(function, _)) => Some(Block::Body(*function)),
            Some(Def::ContParam(continuation, _)) => Some(Block::Cont(*continuation)),
            _ => self.binder.get(&value).map(|binder| self.place[binder].0),
        }
    }

    /// The blocks reachable from `block`'s successors, on paths that never enter `closed` where one is.
    fn reached(&self, closed: Option<Block>, block: Block) -> Blocks {
        if let Some(reached) = self.reach.borrow().get(&(closed, block)) {
            return reached.clone();
        }
        let mut reached = BTreeSet::new();
        let mut work = self.successors.get(&block).cloned().unwrap_or_default();
        while let Some(next) = work.pop() {
            if Some(next) != closed && reached.insert(next) {
                work.extend(self.successors.get(&next).cloned().unwrap_or_default());
            }
        }
        let reached = Rc::new(reached);
        self.reach
            .borrow_mut()
            .insert((closed, block), reached.clone());
        reached
    }

    /// Whether a run that enters `continuation` may go on to use whole what its parameter `index` is handed, or what that was read out of: through however many reads, and through the parameters that brought it, each asked where it is entered. An owned parameter takes its object from there, and what is used whole has no part missing. A constant is no object: nothing is taken from it, however it is used.
    fn used_whole_past(&self, continuation: ContinuationId, index: usize) -> bool {
        let mut entered = BTreeSet::from([(continuation, index)]);
        let mut held = BTreeSet::new();
        let mut params = vec![(continuation, index)];
        while let Some((target, index)) = params.pop() {
            let entries = self.entries.get(&target).into_iter().flatten();
            let mut handed = entries
                .filter_map(|entry| match entry.args.get(index)? {
                    Atom::Value(value) => Some(*value),
                    Atom::Fun(_) | Atom::Literal(_) | Atom::Filler => None,
                })
                .collect::<Vec<_>>();
            while let Some(value) = handed.pop() {
                if self.constant.contains(&value) || !held.insert(value) {
                    continue;
                }
                match self.defs.get(&value) {
                    Some(Def::Field(of) | Def::Element(of)) => handed.push(*of),
                    Some(Def::ContParam(target, index)) => {
                        if entered.insert((*target, *index)) {
                            params.push((*target, *index));
                        }
                    }
                    Some(Def::Param(..) | Def::Construction | Def::Holding | Def::Other) | None => {
                    }
                }
            }
        }

        entered.iter().any(|(target, _)| {
            let block = Block::Cont(*target);
            self.live_in[&block].intersection(&held).any(|value| {
                let past = self.reached(self.home(*value), block);
                let uses = self.whole.get(value).into_iter().flatten();
                uses.map(|node| self.place[node].0)
                    .any(|used| used == block || past.contains(&used))
            })
        })
    }

    /// Whether a read of `value` at `row` runs on every path to `node`, its result in scope there: the read's checked cast is what says `value` is a struct of that row, a value read as a tuple on one arm and as a row on another being either.
    fn read_as_row_before(&self, value: ValueId, row: RowId, node: NodeId) -> bool {
        self.row_reads
            .get(&value)
            .into_iter()
            .flatten()
            .any(|(read, result)| *read == row && self.in_scope(*result, node))
    }

    /// Whether a run can come back to `node` without binding `value` again: a rebuild there would write the memory the last round's rebuild handed on, and a read of it there names what the last round's read named.
    fn returns_without_rebinding(&self, value: ValueId, node: NodeId) -> bool {
        let (block, _) = self.place[&node];
        match self.home(value) {
            Some(home) => self.reached(Some(home), block).contains(&block),
            None => true,
        }
    }

    /// Whether `value` is read as a row, and as one row alone, so that a construction may be written into it.
    fn apart(&self, value: ValueId) -> bool {
        matches!(self.read_at.get(&value), Some(Some(_)))
    }

    /// Whether `value` is defined where `node` can name it: before it along a block enclosing it.
    fn in_scope(&self, value: ValueId, node: NodeId) -> bool {
        let anchor = match self.defs.get(&value) {
            Some(Def::Param(function, _)) => {
                return self
                    .place
                    .get(&node)
                    .is_some_and(|(block, _)| self.owner[block] == *function);
            }
            Some(Def::ContParam(continuation, _)) => Some((Block::Cont(*continuation), 0)),
            _ => self.binder.get(&value).map(|binder| {
                let (block, at) = self.place[binder];
                (block, at + 1)
            }),
        };
        let Some((home, from)) = anchor else {
            return false;
        };
        let mut current = node;
        loop {
            let (block, at) = self.place[&current];
            if block == home {
                return at >= from;
            }
            match block {
                Block::Cont(continuation) => match self.defined_at.get(&continuation) {
                    Some(definer) => current = *definer,
                    None => return false,
                },
                Block::Body(_) => return false,
            }
        }
    }
}

/// What is live on entry to a block, joined by union: a gain is the values a block had not held.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
struct Live {
    values: BTreeSet<ValueId>,
}

impl Lattice for Live {
    fn bottom() -> Self {
        Live::default()
    }

    fn join(&mut self, incoming: Self) {
        self.values.extend(incoming.values);
    }

    fn gain(&mut self, incoming: &Self) -> Option<Self> {
        let values = incoming
            .values
            .difference(&self.values)
            .copied()
            .collect::<BTreeSet<_>>();
        self.values.extend(&values);

        (!values.is_empty()).then_some(Live { values })
    }
}

/// What is live on entry to each block: what it names before binding, and what a block after it needs, short of what its successor binds as parameters.
///
/// A block watches each block after it and takes what that one gained, so a value crosses an edge once and a chain of blocks, each needing what the next needs, costs its links.
fn live_in(
    module: &Module,
    shape: &Shape,
    blocks: &BTreeMap<Block, Vec<NodeId>>,
) -> BTreeMap<Block, BTreeSet<ValueId>> {
    let mut named = BTreeMap::<Block, BTreeSet<ValueId>>::new();
    for (block, value) in shape.last_named.keys() {
        named.entry(*block).or_default().insert(*value);
    }
    let bound = |block: Block| -> BTreeSet<ValueId> {
        let mut bound = BTreeSet::new();
        if let Block::Cont(continuation) = block
            && let Some(definition) = module.continuation(continuation)
        {
            bound.extend(&definition.params);
        }
        for node in blocks.get(&block).into_iter().flatten() {
            if let Some(Node::LetValue { result, .. } | Node::LetIntrinsic { result, .. }) =
                module.node(*node)
            {
                bound.insert(*result);
            }
        }
        bound
    };
    let bound = blocks
        .keys()
        .map(|block| (*block, bound(*block)))
        .collect::<BTreeMap<_, _>>();
    let (named, bound) = (&named, &bound);

    Solver::solve(blocks.keys().copied(), |rules| {
        for block in blocks.keys().copied() {
            let bound = &bound[&block];
            rules.add(move |solver| {
                let named = named.get(&block).into_iter().flatten();
                let values = named
                    .filter(|value| !bound.contains(value))
                    .copied()
                    .collect();
                solver.join(block, Live { values });
            });
            for successor in &shape.successors[&block] {
                rules.watch(*successor, move |solver, gained: &Live| {
                    let values = gained.values.difference(bound).copied().collect();
                    solver.join(block, Live { values });
                });
            }
        }
    })
    .into_iter()
    .map(|(block, live)| (block, live.values))
    .collect()
}

/// Whether no constant may be `value` at `node`, where it is a value of `row`, or a list where that is `None`: none of that row reaches it, or a test of its tag around `node` rules out the tag of each that does.
fn clear_of_constants(
    module: &Module,
    shape: &Shape,
    tags: &BTreeMap<ValueId, Constants>,
    value: ValueId,
    row: Option<RowId>,
    node: NodeId,
) -> bool {
    let mut possible = tags
        .get(&value)
        .into_iter()
        .flatten()
        .filter(|constant| constant.row == row)
        .peekable();
    if possible.peek().is_none() {
        return true;
    }
    let tested = row.and_then(|row| guard(module, shape, row, value, node));
    tested.is_some() && possible.all(|constant| constant.tag.is_some() && constant.tag != tested)
}

/// What `node` hands `function`'s return, each argument with the place it is handed back at: a jump's arguments, and those of every edge of a switch that goes there, a switch's edge to the return being a return as a jump to it is.
fn handed_back(module: &Module, function: FunctionId, node: NodeId) -> Vec<(usize, &Atom)> {
    let (Some(node), Some(definition)) = (module.node(node), module.function(function)) else {
        return Vec::new();
    };
    return_edges(node, definition.return_cont)
        .into_iter()
        .flat_map(|edge| edge.args.iter().enumerate())
        .collect()
}

/// The slots a rebuild of `of` as the construction `atoms` writes: every slot but those holding what a read of `of` at that slot read, and, where a tag test says `of` was built with the tag the construction builds, the tag and the slots that constructor leaves unwritten.
fn written(
    module: &Module,
    shape: &Shape,
    of: ValueId,
    row: RowId,
    atoms: &[Atom],
    tag: Option<u32>,
) -> Vec<(usize, Atom)> {
    let same_constructor = matches!(
        (tag, atoms.first(), module.defined_row(row).and_then(|row| row.slots.first())),
        (Some(tag), Some(Atom::Literal(Literal::Nat(built))), Some(Slot::Tag)) if u32::try_from(built).ok() == Some(tag)
    );
    atoms
        .iter()
        .enumerate()
        .filter(|(index, atom)| {
            let read_back = match atom {
                Atom::Value(value) => shape.binder.get(value).is_some_and(|binder| {
                    matches!(module.node(*binder), Some(Node::LetIntrinsic { op: Intrinsic::RowGet(read, slot), args, .. })
                        if *read == row && slot == index && args.first() == Some(&Atom::Value(of)))
                }),
                _ => false,
            };
            let kept = same_constructor && (*index == 0 || matches!(atom, Atom::Filler));
            !read_back && !kept
        })
        .map(|(index, atom)| (index, atom.clone()))
        .collect()
}

/// Whether `row` holds a tag. Any other row has one constructor, and what it holds first is a word like another.
fn tagged(module: &Module, row: RowId) -> bool {
    module.row(row).slots.first() == Some(&Slot::Tag)
}

/// The constructor of `row` that `value` is of at `node`, where a test of its tag decides it: the innermost continuation around `node` entered only by cases of switches on `value`'s tag, all of one key.
fn guard(module: &Module, shape: &Shape, row: RowId, value: ValueId, node: NodeId) -> Option<u32> {
    if !tagged(module, row) {
        return None;
    }
    let mut current = node;
    loop {
        let (block, _) = shape.place[&current];
        let Block::Cont(continuation) = block else {
            return None;
        };
        let keys = shape.entries.get(&continuation).and_then(|entries| {
            entries
                .iter()
                .map(|entry| {
                    entry.case.and_then(|(switch, key)| {
                        tests_tag(module, shape, switch, value).then_some(key)
                    })
                })
                .collect::<Option<BTreeSet<_>>>()
        });
        if shape
            .resumes
            .get(&continuation)
            .is_none_or(|resumes| resumes.is_empty())
            && let Some(keys) = keys
            && keys.len() == 1
        {
            return keys.first().copied();
        }
        current = *shape.defined_at.get(&continuation)?;
    }
}

/// Whether a switch reads its case off `value`'s tag.
fn tests_tag(module: &Module, shape: &Shape, switch: NodeId, value: ValueId) -> bool {
    let Some(Node::Switch {
        scrutinee: Atom::Value(scrutinee),
        ..
    }) = module.node(switch)
    else {
        return false;
    };
    matches!(shape.defs.get(scrutinee), Some(Def::Field(of)) if *of == value)
        && shape.binder.get(scrutinee).is_some_and(|binder| {
            matches!(
                module.node(*binder),
                Some(Node::LetIntrinsic {
                    op: Intrinsic::RowGet(_, 0),
                    ..
                })
            )
        })
}

/// A constant as far as a write into it is kept off: its row, `None` for a tuple's or a list's, and the literal tag it holds first, where its row has one.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Constant {
    row: Option<RowId>,
    tag: Option<u32>,
}

/// The constant data that may reach a value.
type Constants = BTreeSet<Constant>;

/// The constant data a value may be, and that its elements may be where it is a list, at any depth: carried together through every flow, so an element read of a list is reached by what that list may hold and by nothing another list does.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
struct Possible {
    itself: Constants,
    within: Constants,
}

impl Possible {
    /// What a list holding this holds: the value and everything within it.
    fn held(self) -> Constants {
        self.itself.into_iter().chain(self.within).collect()
    }
}

impl Lattice for Possible {
    fn bottom() -> Self {
        Possible::default()
    }

    fn join(&mut self, incoming: Self) {
        self.itself.extend(incoming.itself);
        self.within.extend(incoming.within);
    }
}

/// What a flow through slots is followed at: a value, a function's result at one position, a row's slot under any constructor or a tuple's field, a row's slot under one constructor, and a row's slot as a construction whose tag is no literal writes it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum TagKey {
    Value(ValueId),
    Slot(Option<RowId>, usize),
    Under(RowId, u32, usize),
    Unstated(RowId, usize),
    Returned(FunctionId, usize),
}

/// The constant data that may reach each value, through the slots it is stored in, the lists that hold it, the calls and jumps that hand it on and the returns that hand it back. A slot is followed under the constructor a construction writes, so a read a test of its value's tag stands around is reached by what that constructor stores and by nothing a sibling stores in the slot: a leaf's payload is no fork's child.
fn constant_tags(module: &Module, shape: &Shape) -> BTreeMap<ValueId, Constants> {
    let arities = module.return_arities();
    let keys = shape
        .defs
        .keys()
        .map(|value| TagKey::Value(*value))
        .collect::<Vec<_>>();
    let (constant, arities) = (&shape.constant, &arities);
    let facts = Solver::solve(keys, |rules| {
        let possible = |solver: &Solver<Possible, TagKey>, atom: &Atom| match atom {
            Atom::Value(value) => solver
                .fact(&TagKey::Value(*value))
                .cloned()
                .unwrap_or(Possible::bottom()),
            _ => Possible::bottom(),
        };
        for node_id in shape.place.keys() {
            let node_id = *node_id;
            let Some(node) = module.node(node_id) else {
                continue;
            };
            match node {
                // A constant list is no row: no tag test rules it out, so a write never reaches what may be one. A list holds what its elements may be.
                Node::LetValue {
                    result,
                    value: ValueExpr::List(atoms),
                    ..
                } => {
                    let (result, atoms) = (*result, atoms.clone());
                    let seeded = constant.contains(&result);
                    rules.add(move |solver| {
                        let mut list = Possible::bottom();
                        if seeded {
                            list.itself.insert(Constant {
                                row: None,
                                tag: None,
                            });
                        }
                        for atom in &atoms {
                            list.within.extend(possible(solver, atom).held());
                        }
                        solver.join(TagKey::Value(result), list);
                    });
                }
                Node::LetValue { result, value, .. } => {
                    let result = *result;
                    let (row, atoms) = match value {
                        ValueExpr::Row(row, atoms) => (Some(*row), atoms.clone()),
                        ValueExpr::Tuple(atoms) => (None, atoms.clone()),
                        _ => continue,
                    };
                    if constant.contains(&result) {
                        let tag = match row.map(|row| written_constructor(module, row, &atoms)) {
                            Some(Constructor::Tagged(tag)) => Some(tag),
                            Some(Constructor::Only | Constructor::Computed) | None => None,
                        };
                        rules.add(move |solver| {
                            solver.join(
                                TagKey::Value(result),
                                Possible {
                                    itself: Constants::from([Constant { row, tag }]),
                                    within: Constants::new(),
                                },
                            )
                        });
                    }
                    let written = row.map(|row| (row, written_constructor(module, row, &atoms)));
                    rules.add(move |solver| {
                        for (index, atom) in atoms.iter().enumerate() {
                            let stored = possible(solver, atom);
                            match written {
                                Some((row, Constructor::Tagged(tag))) => {
                                    solver.join(TagKey::Under(row, tag, index), stored.clone());
                                }
                                Some((row, Constructor::Computed)) => {
                                    solver.join(TagKey::Unstated(row, index), stored.clone());
                                }
                                Some((_, Constructor::Only)) | None => {}
                            }
                            solver.join(TagKey::Slot(row, index), stored);
                        }
                    });
                }
                // An element is what its list holds. An update and an append hold what their list does and the element they write; a flattening what its operands do, in storage of its own. A window, a settle and a concatenation may answer an operand itself — the whole window, a leaf, the operand beside an empty one — so they may be what a constant list is; a constant is an exact leaf, with no room an append claims and no flattening that takes it over, and an update answers storage it was handed only where none may be one.
                Node::LetIntrinsic {
                    result,
                    op: Intrinsic::ListGet,
                    args,
                    ..
                } => {
                    let (result, list) = (*result, args.first().cloned());
                    rules.add(move |solver| {
                        if let Some(list) = &list {
                            let within = possible(solver, list).within;
                            solver.join(
                                TagKey::Value(result),
                                Possible {
                                    itself: within.clone(),
                                    within,
                                },
                            );
                        }
                    });
                }
                Node::LetIntrinsic {
                    result,
                    op:
                        op @ (Intrinsic::ListSet
                        | Intrinsic::ListAppend
                        | Intrinsic::ListFlat(_)
                        | Intrinsic::ListConcat(_)
                        | Intrinsic::ListSlice
                        | Intrinsic::ListRest
                        | Intrinsic::ListSettle),
                    args,
                    ..
                } => {
                    let (result, op, args) = (*result, *op, args.clone());
                    rules.add(move |solver| {
                        let mut answer = Possible::bottom();
                        match op {
                            Intrinsic::ListSet | Intrinsic::ListAppend => {
                                if let (Some(list), Some(item)) = (args.first(), args.last()) {
                                    answer.within.extend(possible(solver, list).within);
                                    answer.within.extend(possible(solver, item).held());
                                }
                            }
                            Intrinsic::ListFlat(_) => {
                                for list in &args {
                                    answer.within.extend(possible(solver, list).within);
                                }
                            }
                            Intrinsic::ListConcat(_) => {
                                for list in &args {
                                    answer.join(possible(solver, list));
                                }
                            }
                            _ => {
                                if let Some(list) = args.first() {
                                    answer.join(possible(solver, list));
                                }
                            }
                        }
                        solver.join(TagKey::Value(result), answer);
                    });
                }
                Node::LetIntrinsic {
                    result, op, args, ..
                } => {
                    let result = *result;
                    let slots = match (op, args.first()) {
                        (Intrinsic::RowGet(row, index), Some(Atom::Value(of))) => {
                            match slot_read(module, shape, *of, node_id) {
                                Some((row, Some(tag), index)) => vec![
                                    TagKey::Under(row, tag, index),
                                    TagKey::Unstated(row, index),
                                ],
                                _ => vec![TagKey::Slot(Some(*row), *index)],
                            }
                        }
                        (Intrinsic::RowGet(row, index), _) => {
                            vec![TagKey::Slot(Some(*row), *index)]
                        }
                        (Intrinsic::TupleGet(index), _) => vec![TagKey::Slot(None, *index)],
                        _ => continue,
                    };
                    rules.add(move |solver| {
                        for slot in &slots {
                            let read = solver.fact(slot).cloned().unwrap_or(Possible::bottom());
                            solver.join(TagKey::Value(result), read);
                        }
                    });
                }
                Node::ApplyFun {
                    callee: Callee::Known(callee),
                    args,
                    return_to,
                } => {
                    let (callee, args, return_to) = (*callee, args.clone(), *return_to);
                    rules.add(move |solver| {
                        if let Some(function) = module.function(callee) {
                            for (param, atom) in function.params.iter().zip(&args) {
                                let handed = possible(solver, atom);
                                solver.join(TagKey::Value(*param), handed);
                            }
                        }
                        if let Some(continuation) = module.continuation(return_to) {
                            for (index, param) in continuation.params.iter().enumerate() {
                                let returned = solver
                                    .fact(&TagKey::Returned(callee, index))
                                    .cloned()
                                    .unwrap_or(Possible::bottom());
                                solver.join(TagKey::Value(*param), returned);
                            }
                        }
                    });
                }
                Node::ApplyCont(edge) => {
                    let edge = edge.clone();
                    let (block, _) = shape.place[&node_id];
                    let function = shape.owner[&block];
                    let own_return = module[function].return_cont;
                    rules.add(move |solver| {
                        for (index, atom) in edge.args.iter().enumerate() {
                            let handed = possible(solver, atom);
                            match edge.target == own_return {
                                true => solver.join(TagKey::Returned(function, index), handed),
                                false => {
                                    if let Some(param) = module
                                        .continuation(edge.target)
                                        .and_then(|target| target.params.get(index))
                                    {
                                        solver.join(TagKey::Value(*param), handed);
                                    }
                                }
                            }
                        }
                    });
                }
                Node::Switch { cases, default, .. } => {
                    let edges = cases
                        .values()
                        .chain(default.as_ref())
                        .cloned()
                        .collect::<Vec<_>>();
                    let (block, _) = shape.place[&node_id];
                    let function = shape.owner[&block];
                    let own_return = module[function].return_cont;
                    rules.add(move |solver| {
                        for edge in &edges {
                            for (index, atom) in edge.args.iter().enumerate() {
                                let handed = possible(solver, atom);
                                match edge.target == own_return {
                                    true => solver.join(TagKey::Returned(function, index), handed),
                                    false => {
                                        if let Some(param) = module
                                            .continuation(edge.target)
                                            .and_then(|target| target.params.get(index))
                                        {
                                            solver.join(TagKey::Value(*param), handed);
                                        }
                                    }
                                }
                            }
                        }
                    });
                }
                _ => {}
            }
        }
        // A tail call hands back what its callee does.
        for (function, nodes) in &shape.returns {
            let function = *function;
            for node in nodes {
                if let Some(Node::ApplyFun {
                    callee: Callee::Known(callee),
                    ..
                }) = module.node(*node)
                {
                    let callee = *callee;
                    rules.add(move |solver| {
                        for index in 0..arities.of(function) {
                            let returned = solver
                                .fact(&TagKey::Returned(callee, index))
                                .cloned()
                                .unwrap_or(Possible::bottom());
                            solver.join(TagKey::Returned(function, index), returned);
                        }
                    });
                }
            }
        }
    });
    facts
        .into_iter()
        .filter_map(|(key, Possible { itself, .. })| match key {
            TagKey::Value(value) if !itself.is_empty() => Some((value, itself)),
            _ => None,
        })
        .collect()
}
