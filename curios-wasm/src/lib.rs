//! The compiler's wasm-GC target representation: an in-memory module builder and its binary encoder, the final stage of the pipeline. `curios-emit` lowers Curios/CPS into a [`Module`], and [`to_bytes`] produces the binary that wasmtime (`curios-native`), the browser (`curios-js`), and Binaryen (`curios-binaryen`) consume.
//!
//! Everything is symbolic: items and their cross-references use the `name!` newtypes from `names` ([`TypeName`], [`FuncName`], …), and the numeric index spaces of the binary format exist only inside the encoder, derived from declaration order at encoding time, as `README.md` decides. `types` mirrors the wasm-GC type grammar, `expr` holds the instruction set, and `module` the builder API. [`Module`] also implements `Display` and `FromStr` for the WebAssembly text format, used for stage dumps and round-trip tests.
//!
//! The modeled surface is the whole envelope the pipeline pins — every declared item, segment mode, and instruction family the feature set `curios-binaryen` masks and Wasmtime's engine enables admits, memories and tables plural and each 32- or 64-bit addressed. What is *not* modeled is what that envelope excludes: threads, SIMD, exceptions, extended constant expressions, custom page sizes, stack switching. Nothing here is emitted on a module's behalf, and the one thing asked of a module is that it stay inside the limits its engines state ([`Envelope`]), every other way to misuse the surface being the engine's validator's to refuse — see `README.md` for both decisions.

mod envelope;
use envelope::*;
pub use envelope::{Envelope, Exceeded};

mod names;
pub use names::{
    DataName, ElemName, FieldName, FuncName, GlobalName, LabelName, LocalName, MemName, TableName,
    TypeName,
};

mod types;
pub use types::{
    AbsHeapType, AddressType, ArrayType, BlockType, CompType, FieldType, FuncType, GlobalType,
    HeapType, Limits, MemType, Mutability, NumType, PackedType, RecType, RefType, ResultType,
    StorageType, StructType, SubType, TableType, ValType,
};

mod expr;
use expr::*;
pub use expr::{Expr, Instr, MemArg};

mod module;
pub use module::{
    DataMode, DataSegment, ElemList, ElemMode, ElemSegment, Export, Func, Global, Import, Module,
    Table,
};

mod writer;
pub use writer::{Names, code_sizes, to_bytes};

mod parse;

mod print;
use print::*;
