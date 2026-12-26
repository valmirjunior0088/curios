//! The equations each [`Family`] states, for the suites that hold them: [`Family::laws`] instantiates a family at an operation and a carrier, as [`Law`]s between [`Expr`]s over variables and the constants a carrier supplies.
//!
//! **No checker reads an equation**, so none is linked into one. What conversion asks of [`TABLE`](crate::TABLE) is whether a family is declared; `curios`'s `tests::laws` spells every instance as a program, puts it to both checkers and to the carrier's semantics at closed values, and this crate's own suite holds each well formed. The match over a family names every one, so one added without its laws does not compile in the workspace's build.

use crate::{Carrier, Constant, Family, Integral, Operation, Position};

/// A term a law states: a variable of one carrier, a constant, or an operation at a carrier applied to operands.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum Expr {
    Var {
        index: usize,
        carrier: Carrier,
    },
    Constant {
        value: Constant,
        carrier: Carrier,
    },
    Apply {
        carrier: Carrier,
        operation: Operation,
        operands: Vec<Expr>,
    },
}

impl Expr {
    /// The carrier the term's value is of: a variable's or a constant's own, and an operation's result, a comparison's being the Boolean algebra whatever it compares.
    pub fn carrier(&self) -> Carrier {
        match self {
            Expr::Var { carrier, .. } | Expr::Constant { carrier, .. } => *carrier,
            Expr::Apply {
                carrier, operation, ..
            } => result_carrier(*carrier, *operation),
        }
    }
}

/// One equation a family states, from the family it instantiates.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Law {
    pub family: Family,
    pub left: Expr,
    pub right: Expr,
}

impl Family {
    /// The laws this family states of `operation` at `carrier`, each over variables numbered from zero.
    pub fn laws(self, carrier: Carrier, operation: Operation) -> Vec<Law> {
        let operand = operand_carrier(carrier, operation);
        let second = second_carrier(carrier, operation);
        let result = result_carrier(carrier, operation);
        let var = |index| Expr::Var {
            index,
            carrier: operand,
        };
        let constant = |value, carrier| Expr::Constant { value, carrier };
        let apply = |operation, operands| Expr::Apply {
            carrier,
            operation,
            operands,
        };
        let law = |left, right| Law {
            family: self,
            left,
            right,
        };
        let (x, y, z) = (var(0), var(1), var(2));
        // The variable a one-sided law stands in the second position: a shift's count, a natural at both carriers.
        let counted = Expr::Var {
            index: 0,
            carrier: second,
        };

        match self {
            Family::Unit(side, unit) => sided(side, |at_right| match at_right {
                true => law(
                    apply(operation, vec![x.clone(), constant(unit, second)]),
                    x.clone(),
                ),
                false => law(
                    apply(operation, vec![constant(unit, operand), counted.clone()]),
                    counted.clone(),
                ),
            }),
            Family::Absorber(side, absorber) => sided(side, |at_right| {
                let operands = match at_right {
                    true => vec![x.clone(), constant(absorber, second)],
                    false => vec![constant(absorber, operand), counted.clone()],
                };
                law(apply(operation, operands), constant(absorber, result))
            }),
            Family::Idempotence => vec![law(apply(operation, vec![x.clone(), x.clone()]), x)],
            Family::SelfCancellation(value) => vec![law(
                apply(operation, vec![x.clone(), x]),
                constant(value, result),
            )],
            Family::Commutativity => vec![law(
                apply(operation, vec![x.clone(), y.clone()]),
                apply(operation, vec![y, x]),
            )],
            Family::Associativity => vec![law(
                apply(
                    operation,
                    vec![apply(operation, vec![x.clone(), y.clone()]), z.clone()],
                ),
                apply(operation, vec![x, apply(operation, vec![y, z])]),
            )],
            Family::Distribution(over) => vec![
                law(
                    apply(
                        operation,
                        vec![x.clone(), apply(over, vec![y.clone(), z.clone()])],
                    ),
                    apply(
                        over,
                        vec![
                            apply(operation, vec![x.clone(), y.clone()]),
                            apply(operation, vec![x.clone(), z.clone()]),
                        ],
                    ),
                ),
                law(
                    apply(
                        operation,
                        vec![apply(over, vec![y.clone(), z.clone()]), x.clone()],
                    ),
                    apply(
                        over,
                        vec![
                            apply(operation, vec![y, x.clone()]),
                            apply(operation, vec![z, x]),
                        ],
                    ),
                ),
            ],
            Family::Negation(negation) => vec![law(
                negated(apply(operation, vec![x.clone(), y.clone()])),
                apply(negation, vec![x, y]),
            )],
            Family::SuccessorSeam(strict) => {
                let successor = Expr::Apply {
                    carrier: operand,
                    operation: Operation::Sum,
                    operands: vec![x.clone(), constant(Constant::One, operand)],
                };
                vec![law(
                    apply(operation, vec![successor, y.clone()]),
                    apply(strict, vec![x, y]),
                )]
            }
            Family::Cancellation(difference) => {
                let combined = apply(operation, vec![x.clone(), y.clone()]);
                vec![
                    law(
                        apply(difference, vec![combined.clone(), y.clone()]),
                        x.clone(),
                    ),
                    law(apply(difference, vec![combined, x]), y),
                ]
            }
            Family::Exponent(onto) => {
                let sum = |left, right| apply(Operation::Sum, vec![left, right]);
                let one = constant(Constant::One, second);
                vec![
                    law(
                        apply(operation, vec![x.clone(), constant(Constant::Zero, second)]),
                        constant(Constant::One, result),
                    ),
                    law(
                        apply(operation, vec![x.clone(), sum(y.clone(), one)]),
                        apply(onto, vec![apply(operation, vec![x.clone(), y]), x]),
                    ),
                ]
            }
            Family::InversePair => {
                let x = Expr::Var { index: 0, carrier };
                let back = Expr::Apply {
                    carrier: operand,
                    operation: Operation::Conversion { from: carrier },
                    operands: vec![x.clone()],
                };
                vec![law(apply(operation, vec![back]), x)]
            }
        }
    }
}

/// The carrier an operation's operands are of: a conversion's source, and otherwise the carrier it is declared at.
fn operand_carrier(carrier: Carrier, operation: Operation) -> Carrier {
    match operation {
        Operation::Conversion { from } => from,
        _ => carrier,
    }
}

/// The carrier an operation's second operand is of: a shift's count is a natural whatever is shifted, and every other operation's second operand is of its first's carrier.
fn second_carrier(carrier: Carrier, operation: Operation) -> Carrier {
    match operation {
        Operation::ShiftLeft | Operation::ShiftRight => Carrier::Integral(Integral::Natural),
        _ => operand_carrier(carrier, operation),
    }
}

/// The carrier an operation's result is of: a comparison's is the Boolean algebra, and every other operation's is the carrier it is declared at.
fn result_carrier(carrier: Carrier, operation: Operation) -> Carrier {
    match operation {
        Operation::Equal | Operation::Unequal | Operation::Less | Operation::AtMost => {
            Carrier::Boolean
        }
        _ => carrier,
    }
}

/// The Boolean negation, `x xor true`.
fn negated(operand: Expr) -> Expr {
    Expr::Apply {
        carrier: Carrier::Boolean,
        operation: Operation::Xor,
        operands: vec![
            operand,
            Expr::Constant {
                value: Constant::True,
                carrier: Carrier::Boolean,
            },
        ],
    }
}

/// The instances of a one-sided law at the sides named, the right first.
fn sided(side: Position, instance: impl Fn(bool) -> Law) -> Vec<Law> {
    match side {
        Position::Right => vec![instance(true)],
        Position::Left => vec![instance(false)],
        Position::Both => vec![instance(true), instance(false)],
    }
}
