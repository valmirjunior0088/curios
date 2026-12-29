# A foreign module speaks past scalars

**Not refined yet.** This specification reserves marshalling the shapes past scalars and byte strings for a WebAssembly module a package names to answer `foreign` declarations. It is not an implementation plan: it waits for its consumer, a plugin that needs a shape past those, and is refined for that consumer alone. Linking such a module in a page is [a specification of its own](303-a-foreign-module-answers-in-a-page.md), and neither waits on the other.

## What is known

- **The native link is the model.** `curios-native/src/plugin.rs` fills a module into `ForeignBindings` and copies between the guest's GC arrays and the module's linear memory host-side, through the module's own allocator: `alloc`, a byte-string result coming back as the `(ptr, len)` pair of a multi-value return, or the canonical ABI's `cabi_realloc`, a result that is no single scalar coming back as one pointer to an area laid out field by field and released through the export's post-return. It refuses a module that imports anything, naming every import, and instantiates one per row. `curios-abi` is the wire contract's source of truth, and the browser's port is JavaScript beside the harness's `checked` adapter, the two held to agree (`.claude/rules/host.md`).
- **The first hop is one rule already.** A value leaves a program at the wire type it crosses at, a row's operand and a test program's answer alike (`curios_abi::ENTRY`), lowered by one function (`wire_forced`, `curios-emit/src/context.rs`) and lifted by each host as an operand is; that hop carries lists, options and handles today. The ceiling below is the second hop, from the host into a module's linear memory, and a shape this specification adds there extends it without touching the first.

## Shapes past scalars and byte strings

**The ceiling.** A `Handle`, a `List` and an `Option` are each refused where a signature is read (`crossing`, `curios-native/src/plugin.rs`), and a module with an allocator of its own answers one result or none: marshalling is the host copying between the guest's GC array and the plugin's linear memory, and only scalars and byte strings have a copy. The ceiling is a module's, whichever target links it: a gateway is handed all three as JavaScript values ([The page](../../usage.md#the-page)).

**A list of numbers' cost.** A list of `Nat`, `Int`, `Bool` or `Flt` handed back into the guest is first a list of `Val`s on the host (`Lower for Vec<T>`, `curios-native/src/lower.rs`, written through `LongsCarrier`, `WordsCarrier` and `FloatsCarrier`), 32 bytes of the host's an element of eight, or of four for a `Bool`, where Wasmtime copies a byte array whole; one handed out of the guest is read a value at a time into the vector it is (`Lift for Vec<T>`, `curios-native/src/lift.rs`). No row pays it today. The stage that marshals a list to a module reads a list's crossing at two lengths each way before it chooses the carrier.

**A handle, as an idea kept.** A handle is a reference ([A handle is a reference to what it names](../../design/runtime/a-handle-is-a-reference-to-what-it-names.md)), so its refusal rests on no table a module cannot see. It rests on a module importing nothing: one handed a handle has no row to pass it to, a close among them. A module that takes a handle is therefore a module that imports rows of the host's, which gives up that a module computes and does nothing else. And a module keeps a reference only in a table of its instance, which holds it until the run ends, so a collection lets go of a handle a module was handed only where the module kept none. Nothing has asked for a handle in a module. The refusal stands, and this chooses no design.

**Refinement**, for the shape its consumer needs: its layout on both sides, the copy the host performs, the ABI row it adds, and the native and JavaScript implementations that must agree with it.

## Completion and retirement

The delivery records its contract in `curios-abi`, `curios-native`'s README and the harness as it lands; once nothing cites this file, it is deleted.
