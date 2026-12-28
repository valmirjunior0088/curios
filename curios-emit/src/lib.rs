//! The Curios WebAssembly emission: [`into_wasm`](into_wasm()) emits an optimized `curios_cps::Module` as a WebAssembly-GC module, performing delayed closure conversion, verifying a private closed machine CFG, structurizing reducible control into Wasm blocks and loops, and localizing dispatcher fallback to irreducible scopes.
//!
//! The machine graph's build recognizes a function's bodyless return continuation in the current-function context, so an ordinary return, `ApplyCont(function.return_cont, [value])`, is emitted as `Return` without allocating a block, and a switch's edge to it as a block of its own that returns.
//!
//! Every program value this crate emits lives in a GC reference — a struct, an array, or an `i31` — and never in linear memory, so a module emitted here declares no memory: [WebAssembly-GC is the only back end](../../documentation/design/compilation/webassembly-gc-is-the-only-back-end.md), which this crate enforces.
//!
//! The crate owns neither representation it works between, so every name from `curios_cps` and `curios_wasm` is written with its crate.

use {
    curios_abi::ForeignStore,
    curios_common::grown,
    curios_tracing::profile,
    std::collections::{BTreeSet, HashMap, HashSet},
};

// Declared first, under `#[macro_use]`: `wasm!` reaches every module after this one by its text, and takes no path.
#[macro_use]
mod shorthand;
use shorthand::*;

mod machine;
use machine::*;

mod emission;
use emission::*;

mod symbols;
use symbols::*;

mod table;
pub use table::emitted_functions;
use table::*;

mod frame;
use frame::*;

mod context;
use context::*;

mod code_emitter;
use code_emitter::*;

mod structure;
use structure::*;

mod expr_emitter;
use expr_emitter::*;

mod hoist;
use hoist::*;

mod locals;
use locals::*;

mod spill;
use spill::*;

mod fit;
use fit::*;

mod immediate;
use immediate::*;

mod refusal;
use refusal::*;

mod module_emitter;
use module_emitter::*;

mod rope_emitter;
use rope_emitter::*;

mod big_emitter;
use big_emitter::*;

mod flt_emitter;
use flt_emitter::*;

mod turn_emitter;
use turn_emitter::*;

mod types;
use types::*;
pub use types::{bytes_sub_type, elems_sub_type, longs_sub_type, words_sub_type};

#[cfg(test)]
mod test_support;
#[cfg(test)]
mod tests;

/// The span [`into_wasm`] opens.
pub const INTO_WASM: &str = "into_wasm";

/// Emit an optimized CPS module as a wasm-GC module — the pipeline's final stage. The private machine CFG is built, its reducible control structurized into blocks and loops and its constant data hoisted, then a `Table` is computed over the whole module (the name maps, the closure type per `clsr_arities` arity, tuple arities, rope helpers) and `ModuleEmitter` declares the host imports, emits every const, closure, and function, and exports the entry as [`curios_abi::ENTRY`], with [`curios_abi::ADVANCE`] beside it where the program can suspend. Shapes past the engines' limits are then spilled, jump tables past them split and closure tables past them shared, and each function's locals folded by liveness.
///
/// The module comes beside the rows its `ffi` imports are declared as, by import name: exactly the rows whose call sites the emitted code holds, which is what a program asks an implementation of. A row a unit declares and nothing calls is not among them.
///
/// `turns` is the suspension row the entry's results may carry, which decides the entry's exports ([`curios_cps::Module::entry_suspension`]): read by whoever hands the module over, over the module as the rebuild in place left it, before the frame bound's twins, which change no value an entry returns. What the entry yields is the unit every program yields, which no host reads (`curios_abi::ENTRY`).
pub fn into_wasm(
    module: &curios_cps::Module,
    turns: Option<curios_cps::RowId>,
) -> (curios_wasm::Module, ForeignStore) {
    // On a segment of its own, as every other stage enters: the emitter below recurses per nested region, and its frames are large enough that a knot's few thousand lines of CPS would outgrow the default test-thread stack.
    grown(|| into_wasm_within(module, turns))
}

fn into_wasm_within(
    module: &curios_cps::Module,
    turns: Option<curios_cps::RowId>,
) -> (curios_wasm::Module, ForeignStore) {
    profile!(INTO_WASM);
    let representation = curios_cps::representation(module);
    let mut raw = raw_locals(&representation);
    let closures = closure_locals(&representation);
    let tuples = tuple_locals(&representation);
    let exact = representation
        .exact
        .iter()
        .map(|&value| value_name(value_id(value)))
        .collect::<HashSet<_>>();
    let machine = build(module, &representation.results, turns);
    let mut structured = structurize(&machine);
    raw.extend(structured.minted_registers());
    hoist_consts(&mut structured);
    let mut wasm_module = curios_wasm::Module::new("module");
    let table = Table::new(&structured, &raw, &closures, &tuples, &exact);
    ModuleEmitter::new(&table, &mut wasm_module).emit_module(&structured);
    spill_wide_shapes(&mut wasm_module, curios_wasm::Envelope::ENGINES);
    split_jump_tables(&mut wasm_module, curios_wasm::Envelope::ENGINES);
    share_tables(&mut wasm_module, curios_wasm::Envelope::ENGINES);
    allocate_locals(&mut wasm_module);

    let mut imported = ForeignStore::new();
    for function in table.host_funcs() {
        imported.register((*function).clone());
    }

    (wasm_module, imported)
}

/// The emission names the representation analysis knows hold closures of one arity, and that arity, translated as [`raw_locals`] translates registers.
fn closure_locals(
    representation: &curios_cps::Representation,
) -> HashMap<EmissionValueName, usize> {
    representation
        .closures
        .iter()
        .map(|(&value, &arity)| (value_name(value_id(value)), arity))
        .collect()
}

/// The emission names of the values a tuple read takes apart, each with the widths that may reach it where they are known, translated as [`raw_locals`] translates registers.
fn tuple_locals(
    representation: &curios_cps::Representation,
) -> HashMap<EmissionValueName, BTreeSet<usize>> {
    representation
        .tuples
        .iter()
        .map(|(&value, widths)| (value_name(value_id(value)), widths.clone()))
        .collect()
}

/// The emission names the representation analysis decided to hold raw, and at which carrier.
///
/// Translated here rather than threaded through the steps because both hops are total functions of an index: a machine value *is* its CPS value, and its emission name is that index spelled. Nothing has to be carried along to reconstruct it. A name codegen mints for itself — a hoisted literal, a wrapper argument — is not a CPS value, is therefore absent, and is held behind a reference, which is the correct default; the exceptions, a resume block's result parameter and a small `Nat` literal standing as an operand, are recorded where structurization mints them ([`EmissionModule::minted_registers`]).
fn raw_locals(
    representation: &curios_cps::Representation,
) -> HashMap<EmissionValueName, curios_cps::Repr> {
    representation
        .values
        .iter()
        .filter_map(|(&value, storage)| {
            storage
                .raw_carrier()
                .map(|carrier| (value_name(value_id(value)), carrier))
        })
        .collect()
}
