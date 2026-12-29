//! A call argument or a parameter read as a constructor tree — the term the size order is a proper-subterm order on.
//!
//! Every leaf is either a binder identity minted by the traversal that built it, or a closed literal shape. That is what makes the comparison trustworthy: two trees compare equal only when they hold the same binders at the same places, and then the values they are read off are of one size. A datum's node says nothing of what built it, since its size does not turn on it, and a proof's says its constructor ([`Tag`]).
//!
//! Free-monoid layers are held as packed **runs** — [`Shape::UnaryRun`], [`Shape::ElemRun`] — mirroring the carriers' own packed representation: `Nat::Succ` carries its spine as a count and `Bytes` its bytes as a value, so a literal's shape costs its representation rather than its value. The subterm order on a run is decided by count arithmetic and suffix agreement; expanding a run into one nested node per layer would make both the construction and every comparison recurse as deep as the literal is large, which for a `Nat` is unbounded by the source that spelled it.

#[cfg(test)]
mod tests;

use {
    curios_common::recurse,
    curios_core::{Atom, Free, Global, Size},
    curios_num::Natural,
    std::rc::Rc,
};

/// What a [`Shape`] node is besides what it holds: as much of it as the size order tells two nodes apart by. Which case a value is, a constructor's name included, is [`Case`]'s to say.
///
/// Carriers are kept apart so a `Bytes` layer can never be mistaken for a `List` layer. Well-typed code could not confuse them, but the size order is only as trustworthy as the identities it compares.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Tag {
    /// A constructor of a family declared at `Type`, whichever one.
    ///
    /// **A datum is as large as what it holds, whatever built it.** It ranks by its tree, one above the largest of its parts, where a function ranks, at its type, by the least that none of its answers exceeds and a proof is a leaf. So two data over the same parts are of one size, and neither the family nor the constructor's name is asked: a list's cell rebuilt as another family's is no larger, and its tail is below both.
    Datum,
    /// A constructor of a proposition, by its family and its tag, or of a family no registry answers for.
    ///
    /// **A proof is no datum over the same parts.** It ranks by the least derivation of its proposition, one number whatever it was built from. Read as one, the proof `Held/c(f)`, which is one value with any other proof of `Held`, would be as large as the datum `W/c(f)` it was built from.
    Proof(Global, Atom),
    /// A nominal structure literal.
    Struct(Global),
    /// An anonymous tuple.
    Tuple,
    /// A free-monoid carrier's identity: zero, `0x[]`, `[]`.
    Empty(Carriers),
    /// A boolean literal.
    Bool(bool),
}

/// Which native free monoid a run or a [`Tag::Empty`] belongs to.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Carriers {
    Unary,
    Bytes,
    List,
}

/// The case a value is at its head: its constructor, its truth value, or whether a native carrier's value is the identity or holds a layer. An arm of another case is never taken at the value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Case {
    /// A constructor, by its family and its tag. Read off a value as it is written and off no shape, which keeps no constructor of a datum.
    Constructor(Global, Atom),
    /// A truth value.
    Bool(bool),
    /// A native carrier's identity.
    Empty(Carriers),
    /// One layer or more of a native carrier.
    Run(Carriers),
}

/// A call argument or a parameter, read as a constructor tree over binder atoms — the term on which the size order is a proper-subterm order.
///
/// A node shares what it holds, so a shape is copied in one step and the shape of a term that holds one subterm twice holds that subterm's shape once: a reading costs the term's graph, where a tree owned outright costs every path through it ([`Grader::shape_of`](super::Grader::shape_of)).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Shape {
    /// A binder the analysis tracks but cannot see inside.
    Atom(Free),
    /// A constructor applied to its arguments.
    Node(Tag, Rc<[Shape]>),
    /// A packed run of `Nat` successors: `count` unary layers over `tail`, the shape-level mirror of `Nat::Succ`'s packed spine. Canonical by construction — built only through [`Shape::unary_run`], so the count is nonzero and the tail is never itself a unary run.
    UnaryRun { count: Natural, tail: Rc<Shape> },
    /// A packed run of `Bytes`/`List` elements over `tail`, front first — one head shape per element, held breadth-wise. The carrier is [`Carriers::Bytes`] or [`Carriers::List`]; `Nat`'s payload-less layers are [`Shape::UnaryRun`]. Canonical by construction — built only through [`Shape::elem_run`], so the heads are nonempty and the tail is never an elem run of the same carrier.
    ElemRun {
        carrier: Carriers,
        heads: Rc<[Shape]>,
        tail: Rc<Shape>,
    },
    /// A value strictly below the value it holds, where no constructor shows it: arithmetically, `n / k` for a literal `k >= 2`, or `n - k` for a literal `k >= 1`, of an `n` known nonzero — a binder an arm ruled zero out of, or a successor run, which is nonzero by its shape; or as a field of a record, `b.i` of a binder `b` whose record no constructor in reach shows, an element read out of a list, and what either answers.
    ///
    /// It is a claim *about* another shape rather than a shape of its own, so it is inert everywhere the constructor order is read — never equal to anything, never a subterm of anything — and is consulted only by [`Shape::against`].
    Smaller(Rc<Shape>),
    /// A value at most the value it holds: `f(a)`, which no function answers larger than itself; and, of a `Nat`, `a / k` for a literal `k >= 2`, or `a - k` for a literal `k >= 1`, of an `a` not known nonzero, or `a - b` of any `a`, for a `b` that is no literal. The two saturate, so at zero the result is `a` itself, and neither grows past `a`.
    ///
    /// A claim about another shape as [`Shape::Smaller`] is, inert in the constructor order in the same way, and consulted only by [`Shape::against`].
    AtMost(Rc<Shape>),
    /// Anything else. Never equal to, and never a subterm of, anything — including another `Opaque`, since two unreadable terms are not thereby the same term.
    Opaque,
}

impl Shape {
    /// The case of a truth value or of a native carrier the shape shows at its head, where it shows one. A constructor's node shows none, the case of a nominal match being read off the value as written ([`standing`](super::standing)), and neither do a record, a binder, a claim about another shape and an unreadable term.
    pub fn case(&self) -> Option<Case> {
        match self {
            Shape::Node(Tag::Bool(value), _) => Some(Case::Bool(*value)),
            Shape::Node(Tag::Empty(carriers), _) => Some(Case::Empty(*carriers)),
            Shape::UnaryRun { .. } => Some(Case::Run(Carriers::Unary)),
            Shape::ElemRun { carrier, .. } => Some(Case::Run(*carrier)),
            Shape::Node(Tag::Datum | Tag::Proof(..) | Tag::Struct(_) | Tag::Tuple, _)
            | Shape::Atom(_)
            | Shape::Smaller(_)
            | Shape::AtMost(_)
            | Shape::Opaque => None,
        }
    }

    /// `tag` applied to `kids`.
    pub fn node(tag: Tag, kids: impl IntoIterator<Item = Shape>) -> Shape {
        Shape::Node(tag, kids.into_iter().collect())
    }

    /// A value strictly below `value`: an arithmetic decrease, a field of a record or an element of a list. Below what is itself below or at most a value, it is below that value; below what is not read, it is not read.
    pub fn smaller(value: Shape) -> Shape {
        match value {
            Shape::Opaque => Shape::Opaque,
            Shape::Smaller(held) | Shape::AtMost(held) => Shape::Smaller(held),
            value => Shape::Smaller(Rc::new(value)),
        }
    }

    /// A value at most `value`: what a function answers, or an arithmetic decrease of a `Nat` that may be zero. At most what is itself below or at most a value, it stands as that does.
    pub fn at_most(value: Shape) -> Shape {
        match value {
            Shape::Opaque | Shape::Smaller(_) | Shape::AtMost(_) => value,
            value => Shape::AtMost(Rc::new(value)),
        }
    }

    /// `count` successors over `tail`. Zero successors are the tail itself, and a run landing on another run merges, so the canonicity the comparisons assume is established here rather than at every builder.
    pub fn unary_run(count: Natural, tail: Shape) -> Shape {
        if count == Natural::from(0usize) {
            return tail;
        }
        match tail {
            Shape::UnaryRun { count: inner, tail } => Shape::UnaryRun {
                count: count + inner,
                tail,
            },
            tail => Shape::UnaryRun {
                count,
                tail: Rc::new(tail),
            },
        }
    }

    /// `heads` elements over `tail`, front first — the [`Shape::unary_run`] rule for the element carriers.
    pub fn elem_run(carrier: Carriers, heads: Vec<Shape>, tail: Shape) -> Shape {
        if heads.is_empty() {
            return tail;
        }
        match tail {
            Shape::ElemRun {
                carrier: inner,
                heads: rest,
                tail,
            } if inner == carrier => {
                let mut heads = heads;
                heads.extend(rest.iter().cloned());
                Shape::ElemRun {
                    carrier,
                    heads: heads.into(),
                    tail,
                }
            }
            tail => Shape::ElemRun {
                carrier,
                heads: heads.into(),
                tail: Rc::new(tail),
            },
        }
    }

    /// Whether these are of one size: the same value, or two data over the same parts ([`Tag::Datum`]). `Opaque` is deliberately unequal to itself: it means "not read", not "read and found identical".
    pub fn same_as(&self, other: &Shape) -> bool {
        // With room to recurse, here and in [`Shape::proper_subterm_of`]: a shape is as deep as the value it was read off.
        recurse(|| match (self, other) {
            (Shape::Atom(left), Shape::Atom(right)) => left == right,
            (Shape::Node(left, left_kids), Shape::Node(right, right_kids)) => {
                left == right
                    && left_kids.len() == right_kids.len()
                    && left_kids
                        .iter()
                        .zip(right_kids.iter())
                        .all(|(left, right)| left.same_as(right))
            }
            (
                Shape::UnaryRun {
                    count: left,
                    tail: left_tail,
                },
                Shape::UnaryRun {
                    count: right,
                    tail: right_tail,
                },
            ) => left == right && left_tail.same_as(right_tail),
            (
                Shape::ElemRun {
                    carrier: left,
                    heads: left_heads,
                    tail: left_tail,
                },
                Shape::ElemRun {
                    carrier: right,
                    heads: right_heads,
                    tail: right_tail,
                },
            ) => {
                left == right
                    && left_heads.len() == right_heads.len()
                    && left_heads
                        .iter()
                        .zip(right_heads.iter())
                        .all(|(left, right)| left.same_as(right))
                    && left_tail.same_as(right_tail)
            }
            _ => false,
        })
    }

    /// Whether `self` occurs strictly inside `whole`.
    pub fn proper_subterm_of(&self, whole: &Shape) -> bool {
        recurse(|| match whole {
            Shape::Node(_, kids) => kids
                .iter()
                .any(|kid| self.same_as(kid) || self.proper_subterm_of(kid)),
            // The proper subterms of `count` successors over `tail` are the strictly shorter runs over that same tail — `self` is one exactly when it is a unary run agreeing with `tail`, canonicity having merged any run `tail` could otherwise start with — and `tail` itself with everything inside it.
            Shape::UnaryRun { count, tail } => {
                if let Shape::UnaryRun {
                    count: mine,
                    tail: my_tail,
                } = self
                    && mine < count
                    && my_tail.same_as(tail)
                {
                    return true;
                }
                self.same_as(tail) || self.proper_subterm_of(tail)
            }
            // The proper subterms of an element run are each head with everything inside it, the strictly shorter suffix runs over the same tail, and the tail itself with everything inside it.
            Shape::ElemRun {
                carrier,
                heads,
                tail,
            } => {
                if heads
                    .iter()
                    .any(|head| self.same_as(head) || self.proper_subterm_of(head))
                {
                    return true;
                }
                if let Shape::ElemRun {
                    carrier: mine,
                    heads: my_heads,
                    tail: my_tail,
                } = self
                    && mine == carrier
                    && my_heads.len() < heads.len()
                    && my_heads
                        .iter()
                        .zip(&heads[heads.len() - my_heads.len()..])
                        .all(|(left, right)| left.same_as(right))
                    && my_tail.same_as(tail)
                {
                    return true;
                }
                self.same_as(tail) || self.proper_subterm_of(tail)
            }
            _ => false,
        })
    }

    /// This argument's size against a parameter whose expanded value is `parameter` — the whole size order, applied to one entry.
    pub fn against(&self, parameter: &Shape) -> Size {
        // An arithmetic decrease is below the value it holds, so below a parameter standing for that value and below one that value is below, and says nothing of any other.
        if let Shape::Smaller(below) = self {
            return match below.same_as(parameter) || below.proper_subterm_of(parameter) {
                true => Size::Less,
                false => Size::Unknown,
            };
        }
        // A result that never grows past the value it holds is no larger than a parameter standing for that value, and below one that value is below.
        if let Shape::AtMost(above) = self {
            if above.same_as(parameter) {
                return Size::Same;
            }
            if above.proper_subterm_of(parameter) {
                return Size::Less;
            }
            return Size::Unknown;
        }
        if self.same_as(parameter) {
            return Size::Same;
        }
        if self.proper_subterm_of(parameter) {
            return Size::Less;
        }
        Size::Unknown
    }
}
