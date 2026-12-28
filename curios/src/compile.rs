//! Optimize and precompile — the native back end, and the reason this crate exists.
//!
//! `curios` is the only product that links Cranelift (through `curios-cranelift`) and the only one that links Binaryen (via `curios-binaryen`); `curios-native` links neither, and `curios-pipeline` stays clear of both. Everything here is downstream of a `curios_wasm::Module` and indifferent to where one came from — the compiling half is `curios_pipeline::compile_with_prelude` and its siblings, next to the fold it configures.
//!
//! No wasmtime operation below is spelled here. `curios_native::validate`, `curios_cranelift::precompile` and `curios_cranelift::compile` are, because they belong with the engine whose configuration decides what a valid module is and what a `.cwasm` is compatible with; this crate names no wasmtime type at all.

use {
    curios_binaryen::NameSection,
    curios_common::{Fingerprint, Report, Said, grown},
    curios_cranelift::Uncompiled,
    curios_native::Stop,
    std::sync::LazyLock,
};

/// What decides whether a payload compiled on this machine runs on another, as a key part — computed once, since it is a property of the process, and handed to `curios-verdict`'s payload family beside every program it files.
///
/// **The payload is the cabinet's first machine-dependent artifact.** A unit is a judgment and travels wherever the compiler binary does; a payload is machine code Cranelift emitted for the host's ISA — the one input neither the compiler digest nor any recorded source file covers. `curios-cranelift` describes the engine, `curios-common`'s `Fingerprint` turns the description into a digest, and `curios-verdict` files under it; this is the one crate that names all three, so the crate that names wasmtime and the crate that names `sha2` stay apart.
///
/// **The first ask of a native command's engine.** Describing the engine builds it, so a machine that refuses one is said here, before anything is compiled or looked up, as each later ask says it.
pub fn engine() -> Result<&'static str, Box<Report>> {
    static ENGINE: LazyLock<Result<String, Stop>> = LazyLock::new(|| {
        let engine = curios_native::shared_engine()?;
        let mut fingerprint = Fingerprint::new();
        curios_cranelift::engine_compatibility(engine, &mut fingerprint);

        Ok(fingerprint.hex())
    });

    ENGINE
        .as_deref()
        .map_err(|stop| engine_refused(stop.clone()))
}

/// The machine's refusal of the engine, or of a thread to compile on, as a command reports it: about no file of the program's, since the program is not what was refused.
pub fn engine_refused(stop: Stop) -> Box<Report> {
    let mut said = Said::line(stop.tag);
    said.stating(stop.said);

    Box::new(Report::of(None, said))
}

/// Reject a malformed module before Binaryen is handed it.
///
/// Binaryen answers a module it cannot parse with a C++ `assert`, which aborts the *process*. Under `cargo test` that takes down the whole run: no failing test is named and every other test's result is lost with it. The validator is a linear pass over bytes that are about to be optimized and compiled anyway, and it names the offending function and byte offset.
///
/// A panic rather than an error: emitting a module that does not validate is the compiler's own broken contract rather than any program's fault, and no caller has a use for it. The check is wasmtime's rather than a second WasmGC validator on [`curios_wasm::Module`] — writing one would mean writing WasmGC subtyping, precisely the part a hand-rolled validator gets permissively wrong, and a validator that certifies wrongly is worse than none. What it is asked is the typing alone: the sizes every engine limits were held where the module was encoded ([`curios_wasm::Envelope`]). The gap that leaves is `curios-js`, whose browser build links neither Binaryen nor wasmtime (its dependency on the latter is a dev-dependency, for the bridge tests) and so carries an ill-typed module all the way to `WebAssembly.compile`.
///
/// Its one error is the machine's refusal, of the engine the check is asked of or of a thread to make it on.
fn validate(bytes: &[u8]) -> Result<(), Box<Report>> {
    let engine = curios_native::shared_engine().map_err(engine_refused)?;
    let validated = curios_cranelift::across_threads(|| curios_native::validate(engine, bytes))
        .map_err(engine_refused)?;
    if let Err(error) = validated {
        panic!("`into_wasm` emitted a module that does not validate: {error}");
    }

    Ok(())
}

/// Optimize `module` with Binaryen and return its bytes, carrying the names every product carries ([`curios_wasm::Names`]'s default, the module's and its functions'): what a sampler, a browser's stacks and a debugger read the emitted code by, kept through Binaryen. A module past a limit of the engines it may run on is refused before it.
pub fn optimize(module: &curios_wasm::Module) -> Result<Vec<u8>, Box<Report>> {
    let raw = curios_wasm::to_bytes(module, curios_wasm::Names::Written)
        .map_err(|exceeded| exceeded.report())?;
    validate(&raw)?;

    // Binaryen walks the module on this thread, so it is given a stage's stack.
    Ok(grown(|| curios_binaryen::optimize(raw, NameSection::Kept)))
}

/// Optimize (Binaryen) and AOT-compile (Cranelift) a module to the `.cwasm` payload a bundled executable carries and a cabinet files, which leaves this process and is read back by [`Compiled::deserialize`](curios_native::Compiled::deserialize). Uses `curios-native`'s shared engine so the precompiled artifact matches the configuration it is deserialized against.
pub fn to_cwasm(module: &curios_wasm::Module) -> Result<Vec<u8>, Box<Report>> {
    let bytes = optimize(module)?;
    let engine = curios_native::shared_engine().map_err(engine_refused)?;

    curios_cranelift::precompile(engine, &bytes).map_err(|uncompiled| match uncompiled {
        Uncompiled::Machine(stop) => engine_refused(stop),
        // The envelope was held on the module Binaryen was handed, and nothing counts the one it hands back: a refusal here is a module no engine takes, whichever of the two made it so.
        Uncompiled::Module(error) => panic!(
            "Cranelift refused the module Binaryen made of one the engines' envelope admitted: {error}"
        ),
    })
}
