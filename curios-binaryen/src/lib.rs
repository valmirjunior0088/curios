//! Wasm-level optimization via the statically linked Binaryen library.
//!
//! It is the pipeline's last stage: it consumes and produces serialized module bytes, after `curios_wasm::to_bytes`, and knows nothing about any Curios IR, as `README.md` decides.

mod sys;
use sys::*;

use {
    curios_tracing::profile,
    std::{ffi::CStr, ptr, slice, sync::Mutex},
};

/// The span [`optimize`] opens.
pub const BINARYEN_OPTIMIZE: &str = "binaryen_optimize";

/// The pass left out of those Binaryen runs at the levels [`optimize`] sets, by the name it is registered under: what it costs and what it finds are `README.md`'s to weigh.
const LEFT_OUT: &CStr = c"constraint-analysis";

/// What [`optimize`] writes of a module's names: Binaryen keeps or drops them all by one flag.
pub enum NameSection {
    /// The names survive as far as the optimizer keeps what they name, in a name section written whether or not the module carried one: an empty one where it carried none.
    Kept,
    /// No name section is written, whatever the module carried.
    Dropped,
}

/// Run Binaryen's whole-module optimizer over serialized module bytes (optimize level 2, shrink level 1, closed world, `constraint-analysis` left out) and return the re-encoded binary. The feature set is pinned to the part of what Wasmtime's engine enables that `curios-wasm` models, so the optimizer can never introduce a proposal the runtime rejects. Safe to call concurrently — Binaryen's settings are process-global and its optimizer is not thread-safe, so calls serialize behind an internal lock — but `bytes` must be a well-formed module: Binaryen aborts the process on malformed input instead of returning an error, which is acceptable only because the input always comes from `curios_wasm::to_bytes`.
///
/// It runs on the calling thread and starts none, as `README.md` decides, so a deeply nested module is walked on the caller's stack.
///
/// What becomes of the module's names is `names`, its caller's to say: the caller wrote `bytes`, and decided there which names they carry (`curios_wasm::Names`).
pub fn optimize(mut bytes: Vec<u8>, names: NameSection) -> Vec<u8> {
    profile!(BINARYEN_OPTIMIZE);
    static LOCK: Mutex<()> = Mutex::new(());
    // Taken past a poison: the lock guards no value, and each call sets every process-wide setting it reads, so one that panicked leaves nothing the next reads.
    let _guard = LOCK.lock().unwrap_or_else(|poisoned| poisoned.into_inner());

    unsafe {
        // The features `curios-wasm` models, every one of them enabled in the engine, and not `BinaryenFeatureAll`, which lets the optimizer emit proposals (exact reference types, for one) that the runtime does not accept.
        //
        // `BulkMemoryOpt` is not a choice (see its binding): a set holding bulk memory without it aborts the process the first time a pass asks.
        let features = BinaryenFeatureMutableGlobals()
            | BinaryenFeatureNontrappingFPToInt()
            | BinaryenFeatureBulkMemory()
            | BinaryenFeatureBulkMemoryOpt()
            | BinaryenFeatureSignExt()
            | BinaryenFeatureTailCall()
            | BinaryenFeatureReferenceTypes()
            | BinaryenFeatureMultivalue()
            | BinaryenFeatureMultiMemory()
            | BinaryenFeatureMemory64()
            | BinaryenFeatureGC();

        let module =
            BinaryenModuleReadWithFeatures(bytes.as_mut_ptr().cast(), bytes.len(), features);

        // Closed world lets Binaryen reshape every type no import or export reaches. It also assumes that the outside neither reads nor builds what it is handed, and the host does both, but only with flat arrays, each a public type that keeps its shape: those an import or an export is typed by, and the byte arrays a list of them holds, which no signature names, `$elems` holding `anyref`, and which Binaryen takes for public in every module (`getIgnorablePublicTypes`). A payload of any other type nested in a list would be neither.
        BinaryenSetClosedWorld(true);
        BinaryenSetOptimizeLevel(2);
        BinaryenSetShrinkLevel(1);
        BinaryenClearPassesToSkip();
        BinaryenAddPassToSkip(LEFT_OUT.as_ptr());
        // Binaryen writes names only under its debug flag.
        BinaryenSetDebugInfo(match names {
            NameSection::Kept => true,
            NameSection::Dropped => false,
        });

        BinaryenModuleOptimize(module);

        assert!(
            BinaryenModuleValidate(module),
            "Binaryen produced an invalid module"
        );

        let result = BinaryenModuleAllocateAndWrite(module, ptr::null());
        let optimized = slice::from_raw_parts(result.binary.cast(), result.binary_bytes).to_vec();

        free(result.binary);

        if !result.source_map.is_null() {
            free(result.source_map.cast());
        }

        BinaryenModuleDispose(module);

        optimized
    }
}
