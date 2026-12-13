//! Building blocks for the `/sys` roster: the term constructors its declarations are assembled from.
//!
//! One rung below `constructors.rs`, which builds declarations out of what this builds. Nothing here knows what is in the roster, and nothing here names a declaration: everything is a term.

use {
    curios_common::Plicity,
    curios_num::{Binary, Natural},
    curios_surface::{
        Apply, Argument, FuncType, FuncTypeParam, Intrinsic, Name, Subterm, Term, TupleType,
    },
};

pub fn name(label: &str) -> Term {
    Subterm::Name(Name::from([label.to_string()])).into()
}

pub fn applied(head: Term, args: Vec<Term>) -> Term {
    Subterm::Apply(Apply {
        head,
        arguments: args
            .into_iter()
            .map(|arg| Argument {
                term: arg,
                plicity: Plicity::Explicit,
            })
            .collect(),
    })
    .into()
}

pub fn intrinsic(p: Intrinsic) -> Term {
    Subterm::Intrinsic(p).into()
}

pub fn nat() -> Term {
    intrinsic(Intrinsic::NatType)
}

pub fn bytes() -> Term {
    intrinsic(Intrinsic::BytesType)
}

// A `Bytes` literal value term, for a table the toolchain pins whole.
pub fn bytes_lit(contents: Vec<u8>) -> Term {
    intrinsic(Intrinsic::Bytes(Binary::from_bytes(contents)))
}

// A `Nat` literal value term, in the canonical form `curios_core::Nat::new` gives a closed one: `0` is bare `Zero`, anything else is `Succ(n, Zero)`.
pub fn nat_lit(n: u64) -> Term {
    match n {
        0 => intrinsic(Intrinsic::Nat(curios_core::Nat::Zero)),
        n => intrinsic(Intrinsic::Nat(curios_core::Nat::Succ(
            Natural::from(n),
            intrinsic(Intrinsic::Nat(curios_core::Nat::Zero)),
        ))),
    }
}

pub fn bool_() -> Term {
    intrinsic(Intrinsic::BoolType)
}

pub fn unit() -> Term {
    Subterm::TupleType(TupleType { fields: vec![] }).into()
}

// A function type over several explicit parameters `(domains…) -> output`, for the stepper of `List/fold`.
pub fn fn_over(domains: Vec<Term>, output: Term) -> Term {
    Subterm::FuncType(FuncType {
        params: domains
            .into_iter()
            .map(|domain| FuncTypeParam {
                plicity: Plicity::Explicit,
                binder: None,
                type_: domain,
            })
            .collect(),
        output,
    })
    .into()
}

pub fn type_() -> Term {
    Subterm::Type.into()
}

// A sort its declaration leaves to each caller: what an operand a row calls a type is declared at, the node the declaration builds taking a proposition where it takes a type.
pub fn sort() -> Term {
    Subterm::Sort.into()
}

pub fn prop() -> Term {
    Subterm::Prop.into()
}
