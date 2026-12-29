//! The fixed infix operators of the surface grammar — arithmetic, comparison, and the two logical connectives alike.
//!
//! Nothing numeric, so nothing of `curios-num`'s: `&&` operates on anything with an `And` witness, `||` with an `Or` one and `==` with an `Eql` one, and none of the thirteen is ever evaluated as an operator — elaboration writes each as a call of its concept's method, at `Nat` as at a type of the program's own, save `&&` and `||` at `Bool`, which are a match on their first operand ([`InfixOp::settled_by`]), and the operator is gone. Every match on one is `curios-surface`'s: `SyntaxRegistry::operator_method`, picking the concept it dispatches through, or the precedence table.

/// Declares [`InfixOp`] from one variant table, so the roster, [`InfixOp::ALL`], and the spellings cannot drift apart: a new operator is written exactly once.
macro_rules! infix_ops {
    ($($variant:ident => $symbol:literal,)+) => {
        /// A fixed infix operator. The surface parser maps an operator symbol (with its precedence) onto one of these; elaboration dispatches it through its operator concept once the operand type is known (`elaborate_infix`, `curios-surface`'s `SyntaxRegistry::operator_method`). The node that holds one, `Transient::Infix`, is born in `into_core` and consumed by `elaborate`, so no stage past elaboration is handed an operator; a report names one still.
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
        #[curios_archive::archived]
        pub enum InfixOp {
            $($variant,)+
        }

        impl InfixOp {
            /// Every operator, in declaration order — the roster the reverse lookups derive from.
            pub const ALL: [InfixOp; [$(InfixOp::$variant),+].len()] =
                [$(InfixOp::$variant),+];

            /// The operator spelled `symbol`, if any — [`InfixOp::symbol`]'s reverse, for display folding. Precise because operator symbols and identifiers never overlap.
            pub fn from_symbol(symbol: &str) -> Option<Self> {
                Self::ALL.into_iter().find(|op| op.symbol() == symbol)
            }

            /// What the first operand comes out as where it settles the operator at `Bool` by itself: `false` for `&&` and `true` for `||`, the second operand being read where it comes out otherwise. `None` for an operator that reads both.
            pub const fn settled_by(self) -> Option<bool> {
                match self {
                    InfixOp::And => Some(false),
                    InfixOp::Or => Some(true),
                    InfixOp::Add
                    | InfixOp::Sub
                    | InfixOp::Mul
                    | InfixOp::Div
                    | InfixOp::Rem
                    | InfixOp::Eql
                    | InfixOp::Neq
                    | InfixOp::Lt
                    | InfixOp::Gt
                    | InfixOp::Le
                    | InfixOp::Ge => None,
                }
            }

            /// The operator's source spelling, for printing and error messages.
            pub fn symbol(self) -> &'static str {
                match self {
                    $(InfixOp::$variant => $symbol,)+
                }
            }
        }
    };
}

infix_ops! {
    Add => "+",
    Sub => "-",
    Mul => "*",
    Div => "/",
    Rem => "%",
    Eql => "==",
    Neq => "!=",
    Lt => "<",
    Gt => ">",
    Le => "<=",
    Ge => ">=",
    And => "&&",
    Or => "||",
}
