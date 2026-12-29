# curios-wasm

The Curios WebAssembly-GC back end: the symbolic module model, the WAT parser and the binary encoder — the pipeline's final stage. `curios-emit` emits Curios/CPS as a `Module`, and `to_bytes` produces the binary that Wasmtime (`curios-native`), the browser (`curios-js`) and Binaryen's optimizer (`curios-binaryen`) consume. It models the whole feature envelope the pipeline pins, not the subset its consumers reach: that program values live in GC references is [WebAssembly-GC is the only back end](../documentation/design/compilation/webassembly-gc-is-the-only-back-end.md), which this crate's model does not enforce, and how identities are spelled is [A printer states each fact once, where it is bound](../documentation/design/tooling/a-printer-states-each-fact-once-where-it-is-bound.md). The type grammar, the instruction set and the encoder's section order and flag tables belong to the crate rustdoc.

## Design

### Everything is symbolic, and the index spaces exist only inside the encoder

**Decision.** Items and their cross-references use the `name!` newtypes in `names` — `TypeName`, `FuncName` and the rest. The numeric index spaces of the binary format are derived from declaration order at encoding time and exist nowhere else.

**Rationale.** An index is a fact about a finished module. Built with indices, every insertion can invalidate a reference already written, so the builder owes a renumbering pass and every caller owes it correctness — a bug that yields a valid module computing the wrong thing. With names, an unresolved reference is a lookup failure at encode time, before any bytes exist, and `curios-emit` emits items in whatever order it finds natural.

**Rejected.** Carrying indices in the model and renumbering on mutation, a whole-module invariant at every mutation site.

### Nothing is emitted on a module's behalf

**Decision.** The encoder emits exactly the items the module declares: no memory a module gets for free, no element segment minted for it, no default table.

**Rationale.** A policy belonging to a consumer, written into the model, is one the model cannot state and the consumer cannot see: an always-emitted empty memory makes every program carry a section it never touches, and a minted declarative element segment encodes one emission's need for `ref.func` into every module. Each builder declares what it needs where it knows why.

**Rejected.** Either as a convenience over the general model, which makes the encoder hold a whole-module policy the builder cannot inspect.

### The encoder holds a module to every engine's limits

**Decision.** `Envelope` states each size an engine limits, once, at the smallest figure any engine that may run a module states: the JavaScript interface, V8, SpiderMonkey, JavaScriptCore, and Wasmtime by its validator and by what a store of it takes. `to_bytes` counts a module against it and answers the bytes or the first limit passed, by what holds too many of what, how many, and the most an engine takes. A module is held to the same envelope whatever it is bound for, and a limit passed is the program's refusal, `engine limit`.

**Rationale.** A size limit is no part of WebAssembly's validity, and engines differ on theirs in both directions, so a validator, which is one engine's, passes what another engine refuses: Wasmtime takes an `array.new_fixed` of any length and browsers stop at ten thousand, where browsers take a hundred thousand tables and a store of Wasmtime's ten thousand. A module refused only where it is loaded is refused after the compiler said it was written. Every module an engine is handed passes the encoder, the native build's, a page's and the playground's alike, and the encoder is what knows how many bytes a function takes.

**Rejected.** An envelope for each target, two compilers of which each program tests one; leaving a limit to the engine that states it, which the program's reader then meets in a browser's words; a limit only where a program has been seen to pass it, each learned from a failure.

### The text form is WebAssembly's

**Decision.** `Module`'s `Display` writes, and its `FromStr` reads, the WebAssembly text format: a name an identifier cannot hold — a hint with a brace, a parenthesis or a space — is written in the format's quoted form, `$"…"`, a quote, a backslash and a control character in it escaped as the bytes they are; an indirect call names its signature as a type use, `call_indirect $table (type $t)`; a passive segment names no mode; and a NaN float constant is written by its sign and its payload, `nan` for the canonical one and `nan:0x…` for any other, so the text holds the bits the module does.

**Rationale.** The text is what `wonder --stage wasm` prints, and a tool that reads WebAssembly text then reads it as it stands, to assemble, validate or measure the module beside the compiler's own encoder. A dialect of its own made every such check a conversion first, and a name it wrote bare it could not always read back: a witness's hint, which holds a space and parentheses, ended its own parser's name.

**Rejected.** Spelling a name so that it never needs quoting, which would print a Wasm name other than the hint every other rung prints for the same function.

### A memarg names its memory; only the encoder knows one of them is index 0

**Decision.** `MemArg` carries a `MemName`, and the text form always spells it — `i32.load $m offset=4`. The binary encoding omits the memory index, and the alignment bit announcing it, whenever the resolved index is 0. Offset and alignment are omitted in text at their defaults: zero, and the natural log2 alignment of the access width.

**Rationale.** The implicit index exists because multi-memory extended an immediate with no room left, keeping a single-memory module byte-identical to a pre-proposal one, so it is the encoder's fact. The text form cannot borrow the default: a memarg inside a function body may precede every memory declaration, so "the first memory" is not yet known to the parser. Spelling it always keeps one spelling per model value.

**Rejected.** An `Option<MemName>` meaning the first memory, two ways to say one thing; resolving an omitted memory after the item list is folded, which makes parsing one instruction depend on the whole module.
