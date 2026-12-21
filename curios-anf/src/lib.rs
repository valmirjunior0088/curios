//! Curios/ANF, the erased, first-order representation — the pipeline stage between `curios-erase`'s type-directed erasure and Curios/CPS, `curios-cps`'s. Types, proofs, and erasable binders are gone by construction.
//!
//! The program is flat, explicit, first-order data: a [`Module`] of arena-allocated blocks of single-operation statements over atomic operands, addressed by typed `u32` identities, with ordered top-level items plus an entry block at its top level. The alphabet is erased Core's vocabulary with its semantic identities intact, as `README.md`'s "Shapes stay distinct" decides. Functions store no capture lists; free values, uses, the call graph, and recursive components are derived on demand ([`Analysis`]).
//!
//! `curios-erase` is the sole producer, constructing through the checked [`Builder`]. It erases each declaration into a module of its own, a *fragment*, which declares what another declaration binds, and what it reads of another's rows, as an import ([`Imports`]) and verifies with no entry ([`Module::verify_fragment`]); [`Module::link`] appends fragments into one program under fresh identities, and only a program, which has no import left, is optimized or explicated. [`optimize`](optimize()) is the ANF-level optimizer (pruning by reachability, the fold of suspension tests, closed-term evaluation, literal-spine specialization, reconstruction recovery, the rebase around a monoid and the inversion of a structural recursion), and `curios_explicate::explicate_module` is the one-way door where every encoding decision is made, explicating the module into a `curios_cps::Module`.

mod id;
pub use id::{
    BlockId, ConstantId, ConstructorId, FamilyId, ForeignId, FunctionId, ProductId, RecGroupId,
    StatementId, ValueId,
};

mod atom;
pub use atom::{ArchivedAtom, ArchivedConstant, Atom, Constant};

mod operation;
pub use operation::{ArchivedOperation, Operation};

mod sequence;
pub use sequence::{
    ArchivedSequenceGrain, ArchivedSequenceOp, SequenceArity, SequenceGrain, SequenceOp,
};

mod schema;
pub use schema::{
    ArchivedBinderShape, ArchivedConstructor, ArchivedField, ArchivedFieldShape,
    ArchivedProductFields, ArchivedProductSchema, ArchivedVariantFamily, BinderShape, Constructor,
    Field, FieldShape, ProductFields, ProductSchema, VariantFamily,
};

mod node;
pub use node::{
    ArchivedBlock, ArchivedBoxOperation, ArchivedCase, ArchivedCellOperation, ArchivedFunction,
    ArchivedIntrinsic, ArchivedKeys, ArchivedRecGroup, ArchivedRecValue, ArchivedRhs, ArchivedRole,
    ArchivedStatement, ArchivedSuspensionOperation, ArchivedTerminator, ArchivedUnconsSequenceStep,
    ArchivedVariantArm, Block, BoxOperation, Case, CellOperation, Function, Intrinsic, Keys,
    RecGroup, RecValue, Rhs, Role, Statement, SuspensionOperation, Terminator, UnconsSequenceStep,
    VariantArm,
};

mod module;
pub use module::{
    ArchivedImportedFunction, ArchivedImports, ArchivedInterface, ArchivedModule, ArchivedValueDef,
    Compaction, ImportedFunction, Imports, Interface, Module, ValueDef,
};

mod verify;
use verify::*;
pub use verify::{CycleCall, CycleStep, VerifyError};

mod build;
pub use build::{Builder, Declaring, Fragment};

mod print;
pub use print::Part;
use print::*;

mod walk;
use walk::*;

mod analysis;
pub use analysis::Analysis;
use analysis::*;

// A namespace rather than a root export, for `curios-native`'s `test_support` reason: the path says at its use site that the caller reached for scaffolding rather than product API. This crate's own tests read it too, which the feature does not reach.
#[cfg(any(test, feature = "test-support"))]
pub mod test_support;

mod semantics;
use semantics::*;

mod rebindings;
use rebindings::*;

mod summary;
pub use summary::droppable_functions;
use summary::*;

mod remap;
use remap::*;

mod link;
pub use link::{Linked, Mark, Resolution, Taken};

mod optimize;
pub use optimize::{ANF_OPTIMIZE, evaluate_since, optimize};
