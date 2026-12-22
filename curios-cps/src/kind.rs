//! What a value in view was built as, what each place that holds one takes, and whether a node holds a value where it cannot stand.
//!
//! **Such a node stands in an arm no run takes**: the program is well typed, but a type may be decided by a value, and a body put under the arm that decides it keeps its other arm, over a value of another kind ([A read is no evidence of what its operand is](../../documentation/design/compilation/a-read-is-no-evidence-of-what-its-operand-is.md)). The shrinking pass ends the arm there and the verifier refuses one left standing, both by [`Module::misplaced`].
//!
//! **What is asked is what does harm before a run arrives, and what a pass is known to leave by mistake.** A row of constants is built once, at the start, whatever arm it stands in, so each slot casts what it is given on every run: a slot is asked of every kind. An operand and a binder that states a kind are asked of a list, a tuple and a row, which no register holds: one left there is a fold left incomplete, or a value explication routed wrongly, and the build stops at it, where the program would otherwise trap far from whatever put it there. Anything else is cast where it stands, and no run arrives there.

#[cfg(test)]
mod tests;

use {
    super::{
        Atom, BinderShape, Callee, Edge, Intrinsic, IntrinsicCall, Literal, Module, Node, Repr,
        RowId, Slot, ValueExpr, ValueId, wire_repr,
    },
    std::fmt,
};

/// What a value in view was built as.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
    /// A `Nat`, an `Int` or a word, which share one population: an i31 or a boxed magnitude.
    Number,
    Float,
    Bytes,
    List,
    Tuple,
    Row(RowId),
    /// A function of so many parameters.
    Function(usize),
}

impl Kind {
    pub fn of(value: &ValueExpr) -> Self {
        match value {
            ValueExpr::Literal(literal) => Self::of_literal(literal),
            ValueExpr::List(_) => Self::List,
            ValueExpr::Tuple(_) => Self::Tuple,
            ValueExpr::Row(row, _) | ValueExpr::Rebuilt { row, .. } => Self::Row(*row),
        }
    }

    fn of_literal(literal: &Literal) -> Self {
        match literal {
            Literal::Nat(_) | Literal::Int(_) => Self::Number,
            Literal::Flt(_) => Self::Float,
            Literal::Bytes(_) => Self::Bytes,
        }
    }
}

impl fmt::Display for Kind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Number => f.write_str("a number"),
            Self::Float => f.write_str("a float"),
            Self::Bytes => f.write_str("bytes"),
            Self::List => f.write_str("a list"),
            Self::Tuple => f.write_str("a structural tuple"),
            Self::Row(row) => write!(f, "{row}"),
            Self::Function(arity) => write!(f, "a function of {arity}"),
        }
    }
}

/// Where a node holds a value, as what the place takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Place {
    /// Read at a representation.
    Operand(Repr),
    /// Projected as a structural tuple.
    Tuple,
    /// Read as the row.
    Row(RowId),
    /// Stored in a row's slot.
    Slot(Slot),
    /// Held by a binder whose type states what it holds.
    Binder(BinderShape),
}

impl Place {
    fn takes(self, kind: Kind) -> bool {
        let reads = |repr: Repr| match kind {
            Kind::Number | Kind::Float | Kind::Bytes | Kind::Function(_) => true,
            Kind::List => matches!(repr, Repr::List | Repr::Ref),
            Kind::Tuple | Kind::Row(_) => repr == Repr::Ref,
        };
        match self {
            Self::Operand(repr) => reads(repr),
            Self::Binder(BinderShape::Word) => reads(Repr::Nat),
            Self::Binder(BinderShape::Float) => reads(Repr::Flt),
            Self::Binder(BinderShape::Bytes) => reads(Repr::Bytes),
            Self::Binder(BinderShape::List) => reads(Repr::List),
            Self::Tuple => !matches!(kind, Kind::List | Kind::Row(_)),
            Self::Row(row) => match kind {
                Kind::Row(built) => built == row,
                Kind::List | Kind::Tuple => false,
                Kind::Number | Kind::Float | Kind::Bytes | Kind::Function(_) => true,
            },
            Self::Slot(slot) => match slot {
                Slot::Tag | Slot::Nat => kind == Kind::Number,
                Slot::Flt => kind == Kind::Float,
                Slot::List => kind == Kind::List,
                Slot::Closure(arity) => kind == Kind::Function(arity),
                Slot::Row(row) => kind == Kind::Row(row),
                Slot::Opaque => true,
            },
        }
    }

    fn refuses(self, kind: Kind) -> Option<(Kind, Place)> {
        (!self.takes(kind)).then_some((kind, self))
    }
}

impl Module {
    /// A value `node` holds at a place that does not take it, with the place, `built` answering what each value in view was built as. A switch's edges are asked one at a time ([`Module::misplaced_on`]), since one may be dead where the others run.
    ///
    /// Every node is named, so a form added later says here what it does with what it is handed.
    pub(crate) fn misplaced(
        &self,
        node: &Node,
        built: &impl Fn(ValueId) -> Option<Kind>,
    ) -> Option<(Kind, Place)> {
        let ask = |atom: &Atom, place: Place| self.refused(atom, place, built);
        // A slot the row does not have is the clause's on rows to refuse.
        let store = |row: RowId, index: usize, atom: &Atom| {
            let slot = *self.defined_row(row)?.slots.get(index)?;
            ask(atom, Place::Slot(slot))
        };
        match node {
            Node::LetValue { result, value, .. } => self
                .stated(*result)
                .and_then(|place| place.refuses(Kind::of(value)))
                .or_else(|| match value {
                    ValueExpr::Row(row, atoms) => atoms
                        .iter()
                        .enumerate()
                        .find_map(|(index, atom)| store(*row, index, atom)),
                    // What a rebuild writes over is the value flow's to judge, which sees past what is in view.
                    ValueExpr::Rebuilt { row, slots, .. } => slots
                        .iter()
                        .find_map(|(index, atom)| store(*row, *index, atom)),
                    // An element and a tuple's field are held as the reference any value is, with no cast.
                    ValueExpr::Literal(_) | ValueExpr::List(_) | ValueExpr::Tuple(_) => None,
                }),
            Node::LetIntrinsic { op, args, .. } => {
                args.iter().enumerate().find_map(|(index, atom)| {
                    let place = match op {
                        Intrinsic::TupleGet(_) => Place::Tuple,
                        Intrinsic::RowGet(row, _) => Place::Row(*row),
                        _ => Place::Operand(op.operand_repr(index)),
                    };
                    ask(atom, place)
                })
            }
            Node::Switch { scrutinee, .. } => ask(scrutinee, Place::Operand(Repr::Nat)),
            Node::Foreign { function, args, .. } | Node::Halt { function, args } => args
                .iter()
                .zip(&function.signature().imported_params())
                .find_map(|(atom, wire)| ask(atom, Place::Operand(wire_repr(wire)))),
            Node::ApplyCont(edge) => self.misplaced_on(edge, built),
            Node::ApplyFun {
                callee: Callee::Known(function),
                args,
                ..
            } => self.handed(&self.function(*function)?.params, args, built),
            // A closure's arguments cross its arity's signature as references, and what is applied is cast where it is.
            Node::ApplyFun {
                callee: Callee::Closure(_),
                ..
            }
            | Node::Intrinsic {
                op: IntrinsicCall::HeapApply,
                ..
            } => None,
            Node::Intrinsic {
                op: IntrinsicCall::ListMap,
                args,
                ..
            } => ask(args.first()?, Place::Operand(Repr::List)),
            // A cell and a box hold a reference, and are themselves cast where they are used.
            Node::Cell { .. } | Node::Box { .. } => None,
            // What a function captures is held in its environment as it is held where it is bound.
            Node::LetFun { .. } | Node::LetCont { .. } => None,
            Node::Intrinsic {
                op: IntrinsicCall::Frame(_),
                ..
            }
            | Node::Panic(_)
            | Node::Unreachable => None,
        }
    }

    /// [`Module::misplaced`] of what `edge` hands its target. A return's target is no continuation, and its result is held in a register only where every return hands one.
    pub(crate) fn misplaced_on(
        &self,
        edge: &Edge,
        built: &impl Fn(ValueId) -> Option<Kind>,
    ) -> Option<(Kind, Place)> {
        self.handed(&self.continuation(edge.target)?.params, &edge.args, built)
    }

    fn handed(
        &self,
        params: &[ValueId],
        args: &[Atom],
        built: &impl Fn(ValueId) -> Option<Kind>,
    ) -> Option<(Kind, Place)> {
        params
            .iter()
            .zip(args)
            .find_map(|(param, arg)| self.refused(arg, self.stated(*param)?, built))
    }

    /// The place `value`'s binder is, where its type states what it holds.
    fn stated(&self, value: ValueId) -> Option<Place> {
        self.value(value)?.shape.map(Place::Binder)
    }

    fn refused(
        &self,
        atom: &Atom,
        place: Place,
        built: &impl Fn(ValueId) -> Option<Kind>,
    ) -> Option<(Kind, Place)> {
        let kind = match atom {
            Atom::Value(value) => built(*value)?,
            Atom::Fun(function) => Kind::Function(self.function(*function)?.params.len()),
            Atom::Literal(literal) => Kind::of_literal(literal),
            // No value, so of no kind: which places admit one is the clause's on fillers.
            Atom::Filler => return None,
        };
        place.refuses(kind)
    }
}
