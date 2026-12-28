//! Everything that needs a compiler behind the engine.
//!
//! Every operation here runs on the engine its caller hands it, [`shared_engine`](curios_native::shared_engine)'s, the one configuration a module is later instantiated under: [`precompile`] and [`serialize`] answer bytes, [`compile`] a [`MachineCode`], and [`engine_compatibility`] describes the engine. What of the engine spreads its work over threads runs in [`across_threads`], `curios-native`'s `validate` and `module_exports` among it. Why this is a crate beside `curios-native` rather than a feature of it, and what crosses between the two, are `README.md`'s decisions; why `validate` stays with the engine is `curios-native`'s.

mod threads;
pub use threads::across_threads;

use {
    curios_native::{MachineCode, Stop},
    curios_tracing::profile,
    std::{
        fmt,
        hash::{Hash, Hasher},
    },
    wasmtime::{Engine, Module},
};

/// Why a module was not compiled.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Uncompiled {
    /// The engine takes no such module, in the engine's own sentence, for the caller to say whose module it was.
    Module(String),
    /// The machine starts the compiler no thread to compile on, whatever the module.
    Machine(Stop),
}

impl fmt::Display for Uncompiled {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Module(said) => formatter.write_str(said),
            Self::Machine(stop) => stop.fmt(formatter),
        }
    }
}

/// AOT-compile `bytes` to the `.cwasm` payload [`MachineCode::deserialize`] reads back: what a bundle carries and a cabinet files.
pub fn precompile(engine: &Engine, bytes: &[u8]) -> Result<Vec<u8>, Uncompiled> {
    profile!("precompile");
    across_threads(|| engine.precompile_module(bytes))
        .map_err(Uncompiled::Machine)?
        .map_err(|error| Uncompiled::Module(error.to_string()))
}

/// The span [`compile`] opens.
pub const CRANELIFT_COMPILE: &str = "cranelift_compile";

/// Compile `bytes`, a WebAssembly module, to machine code this process holds. Nothing is read back, so nothing is vouched for: the machine code is what the engine made of `bytes` just now.
pub fn compile(engine: &Engine, bytes: &[u8]) -> Result<MachineCode, Uncompiled> {
    profile!(CRANELIFT_COMPILE);
    across_threads(|| Module::new(engine, bytes))
        .map_err(Uncompiled::Machine)?
        .map(MachineCode::of)
        .map_err(|error| Uncompiled::Module(error.to_string()))
}

/// Write `code` out as the `.cwasm` payload [`MachineCode::deserialize`] reads back: [`precompile`]'s bytes, for a module that is already compiled.
pub fn serialize(code: &MachineCode) -> Vec<u8> {
    code.module()
        .serialize()
        .expect("the engine writes out a module it compiled")
}

/// Fold what decides whether a `.cwasm` produced here deserializes elsewhere into `hasher`: the target triple, the ISA flags Cranelift compiled for, this engine's tunables and wasm feature set, and wasmtime's own version.
///
/// **A fold rather than a digest, because the digest is the caller's vocabulary and wasmtime is this crate's.** A payload's header has to carry this — it is the one input neither the compiler binary's digest nor any recorded source file covers, since Cranelift compiles for the host's ISA — and both halves of that sentence name a crate the other must not depend on. Handing over a [`Hasher`] to write into keeps `sha2` out of the engine's crates and `wasmtime` out of `curios`, which is where the address is assembled.
///
/// Wasmtime's own stamp inside the artifact stays the backstop. This decides where a payload is looked for; `Module::deserialize` still decides whether the bytes found there may be run, and refuses whatever this failed to separate.
pub fn engine_compatibility<H: Hasher>(engine: &Engine, hasher: &mut H) {
    engine.precompile_compatibility_hash().hash(hasher);
}
