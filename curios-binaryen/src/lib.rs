//! Wasm-level optimization via the statically linked Binaryen library.
//!
//! It is the pipeline's last stage: it consumes and produces serialized module bytes, after `curios_wasm::to_bytes`, and knows nothing about any Curios IR, as `README.md` decides.

mod sys;
use sys::*;

use {
    curios_tracing::profile,
    std::{ptr, slice, sync::Mutex},
};

/// The span [`optimize`] opens.
pub const BINARYEN_OPTIMIZE: &str = "binaryen_optimize";

/// Run Binaryen's whole-module optimizer over serialized module bytes (optimize level 2, shrink level 1, closed world) and return the re-encoded binary. The feature set is pinned to the part of what Wasmtime's engine enables that `curios-wasm` models, so the optimizer can never introduce a proposal the runtime rejects. Safe to call concurrently — Binaryen's settings are process-global and its optimizer is not thread-safe, so calls serialize behind an internal lock — but `bytes` must be a well-formed module: Binaryen aborts the process on malformed input instead of returning an error, which is acceptable only because the input always comes from `curios_wasm::to_bytes`.
///
/// A name section in `bytes` is kept, as far as the optimizer keeps what it names, and none is written where `bytes` has none: which names an artifact carries is decided where it is written (`curios_wasm::Names`).
pub fn optimize(mut bytes: Vec<u8>) -> Vec<u8> {
    profile!(BINARYEN_OPTIMIZE);
    let names = has_name_section(&bytes);
    static LOCK: Mutex<()> = Mutex::new(());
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

        // Closed world lets Binaryen reshape every type no import or export reaches. It also assumes that the outside neither reads nor builds what it is handed, and the host does both, but only with the flat arrays the imports are typed by, which are public types and so keep their shape.
        BinaryenSetClosedWorld(true);
        BinaryenSetOptimizeLevel(2);
        BinaryenSetShrinkLevel(1);
        // Binaryen writes names only under its debug flag, and writes an empty section under it where it was handed none, so the flag follows the input.
        BinaryenSetDebugInfo(names);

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

/// Whether `bytes`, a well-formed module, holds a custom section named `name`: read off the section headers, each its id and its length.
fn has_name_section(bytes: &[u8]) -> bool {
    fn leb(bytes: &[u8], mut at: usize) -> Option<(usize, usize)> {
        let (mut value, mut shift) = (0usize, 0);
        loop {
            let byte = *bytes.get(at)?;
            at += 1;
            value |= usize::from(byte & 0x7f) << shift;
            shift += 7;
            if byte < 0x80 {
                return Some((value, at));
            }
        }
    }

    let mut at = 8;
    while at < bytes.len() {
        let id = bytes[at];
        let Some((size, start)) = leb(bytes, at + 1) else {
            return false;
        };
        if id == 0
            && let Some((length, name)) = leb(bytes, start)
            && bytes.get(name..name + length) == Some(b"name".as_slice())
        {
            return true;
        }
        at = start + size;
    }

    false
}
