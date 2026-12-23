//! Curios/CPS: the arena-backed, pre-closure CPS graph Curios/ANF is explicated into, and the optimizer that rewrites it.
//!
//! `curios_explicate::explicate_module` constructs the public [`Module`], and [`optimize`](optimize()) rewrites that graph. Lowering it to WebAssembly is `curios-emit`'s, which depends on this crate rather than the reverse, so explication, which builds this IR, never builds the emitter or `curios-wasm`. [`representation`] derives which values a machine register can hold and at which carriers a function the analysis sees whole takes its parameters and hands back its results, and [`Module::entry_suspension`] derives whether the residual entry needs the turn ABI, both from the dataflow solver the passes share.
//!
//! Every CPS function owns a globally unique bodyless return continuation. Ordinary return is `ApplyCont(function.return_cont, [value])`; `Halt` is reserved for a host call that terminates the process.

mod analysis;
use analysis::*;

mod bound;
use bound::*;

mod dataflow;
use dataflow::*;

mod frames;
pub use frames::{FRAME_BUDGET, bound_frames};

mod demand;
use demand::*;

mod intrinsic;
pub use intrinsic::{Intrinsic, IntrinsicEffect, Repr};

mod kind;
use kind::*;

mod module;
pub use module::{FieldGroup, Module, ReturnArities, Row, Slot};

mod node;
use node::*;
pub use node::{
    Atom, BinderShape, BoxOp, Callee, CellOp, Continuation, ContinuationId,
    ContinuationIntroduction, Droppable, ENVELOPE_BITS, Edge, FrameOp, Function, FunctionId,
    FunctionIntroduction, IntrinsicBinding, IntrinsicCall, KnownCall, Literal, MemberId, Node,
    NodeId, Panic, Register, RowId, Switch, Transfer, UseTarget, ValueDef, ValueExpr, ValueId,
    atoms, int_is_small, nat_is_small, operands,
};

mod optimize;
use optimize::*;
pub use optimize::{CPS_OPTIMIZE, ROUND_LIMIT, Rounds, optimize};

mod origin;
use origin::*;

mod sharing;
use sharing::*;

mod print;
pub use print::Part;
use print::*;

mod rebuild;
pub use rebuild::rebuild_in_place;
#[cfg(test)]
use rebuild::write_in_place;

mod represent;
use represent::wire_repr;
pub use represent::{Representation, Storage, representation};

mod survey;
pub use survey::{Held, RefusedWrite, Twin, held, rebuilds, refused_writes};

mod value_flow;
pub use value_flow::{Ids, MayBe, ValueFlow};

mod verify;
pub use verify::VerifyError;
use verify::*;

// A namespace rather than a root export, for `curios-native`'s `test_support` reason: the path says at its use site that the caller reached for scaffolding rather than product API. This crate's own tests read it too, which the feature does not reach.
#[cfg(any(test, feature = "test-support"))]
pub mod test_support;
#[cfg(test)]
mod tests;
