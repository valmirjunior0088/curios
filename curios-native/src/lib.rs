//! Runtime-only Curios engine: deserialize a precompiled module and run it on an embedded wasmtime, answering the rows it imports.
//!
//! **This crate is the engine, and `curios-cranelift` beside it is its compiler.** The two take Wasmtime from one row of the workspace manifest, so the version `curios` precompiles a `.cwasm` against and the version the launcher deserializes it with cannot drift, and no product code above the pair names a wasmtime type.
//!
//! Nothing is re-exported to achieve that. The wasmtime vocabulary appears in [`Lift`] and [`Lower`], the forms they are built from ([`Crosses`], [`Raw`], [`Single`], [`Within`]), and the functions they are linked as ([`Operands`], [`Results`]), which no crate outside this one implements, and in what `curios-cranelift` alone reaches for: [`shared_engine`], and the module a [`MachineCode`] is made of and hands back. Every operation another caller needs has a wasmtime-free signature: [`start_engine`], which whoever runs the engine calls before its first use, [`validate`], [`Compiled`], [`plugin_bindings`], and — under `test-support`, so it carries no link here — `test_support::GuestInstance` for driving a module by hand.
//!
//! **Runtime-only is a property of the crate, and it is checked.** No feature here reaches a compiler, so the isolated `cargo build -p curios-native` that `cargo xtask compiler launcher` runs cannot reach one. What holds it is `README.md`'s "The launcher is slim by exclusion": the guards in `curios/src/bundle/tests.rs` scan the launcher image that ships.
//!
//! [`validate`] and [`module_exports`] are here and everything that compiles is `curios-cranelift`'s, as `README.md`'s "Validation stays with the engine" decides. A module compiled there arrives as a [`MachineCode`], which only an engine makes; bytes are read back through [`MachineCode::deserialize`] alone, the one door whose caller vouches for what it hands over. Binaryen is named nowhere here and never will be — optimization belongs to the native product.

mod bundle;
pub use bundle::{
    ArchivedBundle, ArchivedBundledPlugin, Bundle, BundledPlugin, append_bundle, extract_bundle,
};

mod plugin;
use plugin::*;
pub use plugin::{DeclaredModule, plugin_bindings};

mod unlinked;
pub use unlinked::Unlinked;

mod stop;
use stop::*;
pub use stop::{Stop, fault_line};

mod host;
use host::*;

mod blocking;
use blocking::*;

mod os_host;
use os_host::*;
pub use os_host::{
    OsHost, StandardOutput, end_as_signalled, standard_error_farewell, standard_error_leaving,
    standard_error_size, standard_streams, write_standard_error,
};

mod os_child;
use os_child::*;

mod turns;
use turns::*;

mod os_file;
use os_file::*;
pub use os_file::{LastWrites, flush_to_disk};

mod os_serial;
use os_serial::*;

mod raw;
use raw::*;
pub use raw::{Array, Crosses, Nullable, Raw, Reference, Single, WasmValue, Within};

mod lift;
pub use lift::Lift;
use lift::*;

mod lower;
use lower::*;
pub use lower::{Lower, Reply};

mod linking;
use linking::*;
pub use linking::{Import, Linking, Operands, Payload, Results};

mod engine;
use engine::*;
pub use engine::{
    Compiled, ForeignBindings, Guest, GuestMap, HOST_ANSWER, HOST_CALL, HOST_LIFT, HOST_LOWER,
    MachineCode, Returned, TestEnd, module_exports, shared_engine, start_engine, validate,
};

// Deliberately a namespace rather than flattened into the root, as every crate's `test_support` is, and not for ambiguity: `curios_native::test_support::GuestInstance` says at its use site that the caller reached for scaffolding rather than product API, which a flat `curios_native::GuestInstance` beside `Compiled` would not. The path is the warning label.
#[cfg(feature = "test-support")]
pub mod test_support;
