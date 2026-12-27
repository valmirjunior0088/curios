# curios-js

The Curios compiler in the browser: the wasm-bindgen export of the pure compile pipeline, `compile`, in the bundle the playground loads, beside `curios-browser`'s `run`. Build steps belong to `xtask`.

## Design

### Plain cargo plus the bindings generator

**Decision.** The browser build is `cargo xtask bundle build`: `cargo build` for wasm32, then `wasm-bindgen --target web` bindings generation. No `wasm-pack`, and no `wasm-opt`: Binaryen optimization belongs only to the native `curios` product.

**Rationale.** The build needs the compiler and the bindings generator, and a packager adds a second build system to version, cache and debug for no capability. Keeping Binaryen out keeps the browser artifact the pure pipeline's output, reproducible from the workspace toolchain alone.

### Compiling is this crate's, and running is `curios-browser`'s

**Decision.** This crate is the compiler in the browser and nothing else. `compile` hands back the module and the program's `foreign` rows as `curios-browser` renders them, and the bundle exports `curios-browser`'s `run` beside it, which this crate names so the bundle links it. A refusal is thrown as its report's runs, each a text and the role the terminal paints it in, so a page paints a refusal as a terminal does and reads it as data, with nothing to re-derive from the plain text.

**Rationale.** Running a program under a JavaScript engine is one concern whoever compiled the program — this crate in the playground, the native compiler for a page — so one crate owns it, and this one depends on it rather than holding half of it.

**Rejected.** The run harness here, which the native compiler could not reach without linking this crate's exports; a `raw_module` import of a harness another crate holds, with the bundle step copying the file in beside the bindings.

### A module carries its names where its caller asks for them

**Decision.** `compile` takes, after the source, an options object whose one option is `names`: `true` writes the module's name and its functions' into its name section, which a browser's developer tools read in a stack trace, a profile or the debugger, and `false`, or the option left out, writes no name section. Options of another kind, an option the entry does not know, and a source that is no string or holds half of a surrogate pair are thrown as a `TypeError` before anything is compiled.

**Rationale.** A page's own report of a run quotes no stack, so the names serve whoever opens the developer tools, and any other compile would carry bytes nothing reads: the caller who wants them says so. The options are read in the bundle's entry, since a mistake in them is the caller's and no verdict on a program, and the entry tells a refusal from a stop by what is thrown; the bindings' `compile` takes the one boolean.

**Rejected.** Names written always, as the native product writes them; a choice for each kind of name, which no consumer of the browser's modules asks for.

### The bundle's entry starts a fresh instance after a stop, in a worker

**Decision.** The bundle's entry is `src/curios.mjs`, which `cargo xtask bundle build` sets beside the bindings, leaving `wasm-bindgen`'s files as it writes them; it exports what they export, and it runs in a worker. A refusal passes through its `compile` as thrown. Anything else thrown out of `compile` has stopped the compiler mid-step, and the entry replaces the instance in place by a fresh one of the same module, `__wbg_reset_state`, which the bindings export under `--experimental-reset-state-function`, so the stopped one is no longer held. It then throws, from the fresh instance, the report `faulted` renders where the compiler's panic hook threw `{ panicked, at, compiling }` before its trap, and otherwise the one `stopped` renders, quoting what the engine threw. A fresh instance the engine refuses is rethrown as raised, and the next `compile` asks for one again, so the stopped instance is never called again. On a page's main thread Chromium refuses to instantiate a module this size synchronously, so there the first stop rethrows that refusal, which is the engine's and no report of the compiler's, and every compile after it does too, until the page is reloaded. What a page meets and why it is answered so is [Depth is bought with stack, not with hand-rolled frames](../documentation/design/compilation/depth-is-bought-with-stack-not-with-hand-rolled-frames.md)'s.

**Rationale.** A stop leaves the instance mid-step, its memory as the stop left it, and nothing shows a compile in it sound, so the next one runs on a fresh instance. Replaced in place, the stopped instance is collected; a fresh copy of the bindings, which an asynchronous start would need since the generator's reset is synchronous and hands out neither its imports nor its module, would hold the stopped instance for as long as the page lives, a module once imported never being unloaded. A panic is told by its hook having run, never by the text a trap carries, since a stop of the engine's and the compiler's own fault both reach the page as a thrown error. The entry is a module of this crate's beside the bindings because nothing inside them can wrap their exports: a snippet the generator links is imported by the glue, and the glue's `compile` calls the instance directly. The rejection of a bundle step copying a file in beside the bindings, above, was of where running lives, a harness this crate would hold for another, and not of the step: the entry is this crate's own.

**Rejected.** Editing the generated glue, which the next generation overwrites; the stop rendered in JavaScript, which would put a second renderer of a report beside the one every refusal takes; and an asynchronous `compile` on a fresh copy of the bindings, which works on a main thread and holds each stopped instance until the page is reloaded.
