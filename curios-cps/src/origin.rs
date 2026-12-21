//! Where a value comes from, followed forward: whether every flow reaching it is a tuple construction the rewrite can read fields off, and at which widths, a rope of one row a window may open, or something it cannot see through.
//!
//! The demand lattice is the backward half — how a received value is *used*. This is the forward half the value-lifetime decision separates from it: whether a parameter's every incoming edge carries a visible construction or an alias of one, which is what makes a merged flow *exclusive* and a scalar-replacement rewrite able to say what fields exist on every path. The two halves have separate tests and separate lattices, even though the eventual rewrite consumes them together.
//!
//! A region is entered by constructions but circulates through aliases: a loop arm that passes the loop's own parameter back unchanged contributes that parameter's own fact, which the fixpoint resolves to the constructions that entered it — so an every-edge-constructs reading is not expressible here by design, because it would decline exactly the loops the value-lifetime decision exists for.
//!
//! **Widths merge rather than conflict.** A structural tuple flow reached by constructions of several widths has the *set* of widths as its fact, and the rewrite travels the region at the widest of them with each narrower edge filled — which is safe for the same reason the return protocol's filler is: an edge's own width is this same fact read at that edge's argument, so nothing ever projects past what a construction carries. A family's row never needs the merge: explication pads every construction to its row's width, so a row's origin settles at one.
//!
//! A runtime-dependent structural product reaches the merge: `Shape(b)` chooses `{Nat, Nat}` or `{Nat, Nat, Nat}`, `make(b, n)` builds `(n, 2)` or `(n, 4, 5)`, and a consumer projects field zero under the corresponding `Bool` arm. A loop can carry the product while toggling `b` and rebuilding it at the other width. With `n` read from the host, the first field is no literal for call-pattern specialization to separate the flows by, so both widths reach the projecting join and scalar replacement removes the aggregate. `curios`'s `codegen::fields` fixture holds this source shape; a literal first field can specialize the merge away before this analysis sees it.
//!
//! **What the fact deliberately does not record is the discriminant.** A variant region's cheapness comes from its tag being a constant on each entry edge, but that is a *consequence* rather than an admission condition, and requiring it would decline the motivating flow: once `split_returns` delivers a constructor as fields, the resume rebuilds it with the tag in a parameter, so many of the scan region's constructions carry no literal at slot zero at all. Constant discriminants are then found by the passes that already fold them — projection forwarding through a visible construction, and jump threading over a literal switch.
//!
//! **A rope is a flow as a construction is.** What an operation answers as a text or a list, a byte string written out and a list built are ropes of their row, and a parameter is one where every edge binding it hands one, so a text a join carries as a field enters a window as the text it was. A value whose binder states a rope ([`BinderShape::rope`]) hands one whatever made it, since the statement holds in every run that reaches its scope. A slot read hands none by what made it, whatever the slot's type: under another tag the slot holds what another constructor put there, or the padding, a filler, which is no rope either, and only a statement of its binder makes it one.
//!
//! Boundaries are stated by injection rather than by omission: a resume parameter receives whatever an unsplit return interface delivers, an escaping function's parameters receive whatever unknown callers pass, the entry's parameters belong to the host, and a knot-tied value is a closure — each is seeded `Opaque` so a bottom that survives the solve means *unreached*, never *assumed constructed*.

use {
    super::{
        Atom, BinderShape, Callee, Edge, Intrinsic, Lattice, Literal, Module, Node, Repr, RowId,
        Solver, ValueExpr, ValueId,
    },
    std::collections::{BTreeMap, BTreeSet},
};

/// Which rope a value is, a text's or a list's: the row a window region reads through, unified across every operation the region contains.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WindowFamily {
    Bytes,
    List,
}

impl WindowFamily {
    /// The row of the rope `op` answers, where it answers one.
    pub fn answered_by(op: Intrinsic) -> Option<Self> {
        match op.result_repr() {
            Repr::Bytes => Some(Self::Bytes),
            Repr::List => Some(Self::List),
            Repr::Nat | Repr::Flt | Repr::Length | Repr::Number | Repr::Ref => None,
        }
    }
}

/// What flows into a value, ordered `Unreached < Constructed(_)/Row(..)/Rope(_) < Opaque`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Origin {
    /// No flow reached it — an unentered parameter or an unreachable binding.
    Unreached,
    /// Every flow reaching it is a tuple construction, or an alias of one, and these are the widths they carry. One width is an exact product; several are a merged flow, which travels as its widest construction with each narrower edge filled.
    Constructed(BTreeSet<usize>),
    /// Every flow reaching it is a [`ValueExpr::Row`] of this row, or an alias of one — all at the row's width, carried here so the rewrite needs no module access. Always settled, because explication pads every construction; a merge with a different row or with a structural tuple, which a parameter whose type a value decides takes, is `Opaque`.
    Row(RowId, usize),
    /// Every flow reaching it is a rope of this row, or an alias of one — what an operation answers, a byte string written out, a list built, or a value whose binder states one — so there is nothing of another kind for a read of its length to meet.
    Rope(WindowFamily),
    /// Some flow is neither a visible construction nor a rope — a call result, a number written out, a closure, a projection, a filler.
    Opaque,
}

impl Origin {
    /// One construction of `width`, the fact a `LetValue` tuple establishes.
    pub fn of_width(width: usize) -> Self {
        Origin::Constructed(BTreeSet::from([width]))
    }

    /// How wide a *region* of this origin travels: its widest construction, and `None` where no construction describes the flow at all.
    pub fn width(&self) -> Option<usize> {
        match self {
            Origin::Constructed(widths) => widths.last().copied(),
            Origin::Row(_, width) => Some(*width),
            Origin::Unreached | Origin::Rope(_) | Origin::Opaque => None,
        }
    }

    /// The one width every flow agrees on, and `None` where they do not.
    ///
    /// This is the fact a *site* may take a value apart by, and it is deliberately not [`Origin::width`]: a value the fixpoint reports at several widths is a merged tuple flow whose width is undecided there, so projecting it at the widest reads past whatever the narrower construction carries and traps. The widest is what a region travels at; the settled one is what an edge into that region may project. A [`Origin::Row`] flow is settled by construction — every edge carries the row width, a padded slot reads null rather than out of bounds — which is what explication's padding buys this analysis.
    pub fn settled_width(&self) -> Option<usize> {
        match self {
            Origin::Constructed(widths) => match widths.len() {
                1 => widths.last().copied(),
                _ => None,
            },
            Origin::Row(_, width) => Some(*width),
            Origin::Unreached | Origin::Rope(_) | Origin::Opaque => None,
        }
    }

    /// Whether a site may take a value of this origin apart — see [`Origin::settled_width`] for why a merged flow may not.
    pub fn is_settled(&self) -> bool {
        !matches!(self, Origin::Constructed(widths) if widths.len() > 1)
    }

    /// The row this origin's flows construct, where they are row constructions at all.
    pub fn row(&self) -> Option<RowId> {
        match self {
            Origin::Row(row, _) => Some(*row),
            Origin::Unreached | Origin::Constructed(_) | Origin::Rope(_) | Origin::Opaque => None,
        }
    }

    /// The row of the rope every flow reaching it is, where they are ropes at all.
    pub fn rope(&self) -> Option<WindowFamily> {
        match self {
            Origin::Rope(row) => Some(*row),
            Origin::Unreached | Origin::Constructed(_) | Origin::Row(..) | Origin::Opaque => None,
        }
    }
}

impl Lattice for Origin {
    fn bottom() -> Self {
        Origin::Unreached
    }

    fn join(&mut self, incoming: Self) {
        *self = match (std::mem::replace(self, Origin::Unreached), incoming) {
            (Origin::Opaque, _) | (_, Origin::Opaque) => Origin::Opaque,
            (Origin::Unreached, other) | (other, Origin::Unreached) => other,
            (Origin::Constructed(mut left), Origin::Constructed(right)) => {
                left.extend(right);
                Origin::Constructed(left)
            }
            (Origin::Row(left, width), Origin::Row(right, _)) if left == right => {
                Origin::Row(left, width)
            }
            (Origin::Rope(left), Origin::Rope(right)) if left == right => Origin::Rope(left),
            // A parameter whose type a value decides takes a row on one flow and another row, a tuple or a rope on the next: no construction either flow shares, and no one row of rope.
            (Origin::Row(..) | Origin::Rope(_), _) | (_, Origin::Row(..) | Origin::Rope(_)) => {
                Origin::Opaque
            }
        }
    }
}

/// Join `atom`'s fact into `target`: a value hands its own fact forward, or the rope its binder states in its place, a byte string written out is a rope, and anything else that is not a value is neither a construction nor a rope.
fn flow(module: &Module, solver: &mut Solver<Origin>, atom: &Atom, target: ValueId) {
    let incoming = match atom {
        Atom::Value(value) => match module
            .value(*value)
            .and_then(|definition| definition.shape)
            .and_then(BinderShape::rope)
        {
            Some(row) => Origin::Rope(row),
            None => solver.fact(value).cloned().unwrap_or(Origin::Opaque),
        },
        Atom::Literal(Literal::Bytes(_)) => Origin::Rope(WindowFamily::Bytes),
        Atom::Literal(Literal::Nat(_) | Literal::Int(_) | Literal::Flt(_))
        | Atom::Fun(_)
        | Atom::Filler => Origin::Opaque,
    };
    solver.join(target, incoming);
}

/// Push an edge's arguments into its target's parameters. A target without a definition is a return sentinel; its values are delivered through the return interface, whose resume parameters are already seeded opaque.
fn flow_edge(module: &Module, solver: &mut Solver<Origin>, edge: &Edge) {
    let Some(continuation) = module.continuation(edge.target) else {
        return;
    };
    for (atom, param) in edge.args.iter().zip(continuation.params.iter().copied()) {
        flow(module, solver, atom, param);
    }
}

/// What flows into every value, to its least fixpoint.
pub fn origins(module: &Module) -> BTreeMap<ValueId, Origin> {
    let escaping = module.escaping_in_bodies();
    let seeds = module.value_ids().collect::<Vec<_>>();

    Solver::solve(seeds, |rules| {
        // The injected boundaries: each a rule that reads nothing, so it runs once, and a join can only raise what it raised.
        for (function, definition) in module.live_functions() {
            if escaping.contains(&function) || module.entry() == Some(function) {
                rules.add(move |solver| {
                    for param in &definition.params {
                        solver.join(*param, Origin::Opaque);
                    }
                });
            }
        }

        for (_, node) in module.live_nodes() {
            rules.add(move |solver| match node {
                Node::LetValue { result, value, .. } => {
                    let origin = match value {
                        ValueExpr::Tuple(atoms) => Origin::of_width(atoms.len()),
                        ValueExpr::Row(row, atoms) => Origin::Row(*row, atoms.len()),
                        ValueExpr::List(_) => Origin::Rope(WindowFamily::List),
                        ValueExpr::Literal(Literal::Bytes(_)) => Origin::Rope(WindowFamily::Bytes),
                        ValueExpr::Literal(Literal::Nat(_) | Literal::Int(_) | Literal::Flt(_))
                        | ValueExpr::Rebuilt { .. } => Origin::Opaque,
                    };
                    solver.join(*result, origin);
                }
                Node::LetIntrinsic { result, op, .. } => {
                    let origin = match WindowFamily::answered_by(*op) {
                        Some(row) => Origin::Rope(row),
                        None => Origin::Opaque,
                    };
                    solver.join(*result, origin);
                }
                Node::ApplyFun {
                    callee,
                    args,
                    return_to,
                } => {
                    if let Some(resume) = module.continuation(*return_to) {
                        for param in &resume.params {
                            solver.join(*param, Origin::Opaque);
                        }
                    }
                    if let Callee::Known(callee) = callee
                        && let Some(function) = module.function(*callee)
                    {
                        for (atom, param) in args.iter().zip(function.params.iter().copied()) {
                            flow(module, solver, atom, param);
                        }
                    }
                }
                Node::ApplyCont(edge) => flow_edge(module, solver, edge),
                Node::Switch { cases, default, .. } => {
                    for edge in cases.values().chain(default.as_ref()) {
                        flow_edge(module, solver, edge);
                    }
                }
                Node::Foreign { return_to, .. }
                | Node::Cell { return_to, .. }
                | Node::Box { return_to, .. }
                | Node::Intrinsic { return_to, .. } => {
                    if let Some(resume) = module.continuation(*return_to) {
                        for param in &resume.params {
                            solver.join(*param, Origin::Opaque);
                        }
                    }
                }
                Node::LetFun { .. }
                | Node::LetCont { .. }
                | Node::Halt { .. }
                | Node::Panic(_)
                | Node::Unreachable => {}
            });
        }
    })
}

#[cfg(test)]
mod tests;
