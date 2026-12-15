// The bundle's entry: what the bindings `wasm-bindgen` writes export, `compile` held to an instance no stop has left mid-step. `cargo xtask bundle build` sets this file beside them, which stay as the generator writes them. It runs in a worker: the reset after a stop instantiates the module synchronously, which a page's main thread may refuse for a module this size.
//
// An engine's call stack is its own, fixed, and differs by engine and by build, and `curios_common::recurse` grows only the stack Rust keeps in linear memory, so a program nested deep enough stops the compiler in any page with whatever the engine throws. The instance is then mid-step, its memory as the stop left it, and nothing shows a compile in it sound: it is never called again. The bindings' reset replaces it in place by a fresh one of the same module, so the stopped one is no longer held and is collected; a fresh instance the engine refuses, as Chromium's main thread refuses one, is rethrown as raised, and asked for again by the next compile.

import init, {
  __wbg_reset_state,
  compile as compiled,
  faulted,
  initSync,
  run,
  stopped,
} from "./curios_js.js";

export { initSync, run };
export default init;

// Whether the instance was stopped and no fresh one has started since.
let spent = false;

/** Compile `source` as the bindings' `compile` does, on an instance no stop has left mid-step. A refusal is thrown as the runs of its report, as theirs throws it; the compiler's own panic, which its hook throws as `{ panicked }` before the trap, as the runs of the report `faulted` renders; and anything else, the engine stopping the compiler, as the runs of the report `stopped` renders, quoting what the engine threw. Either of the last two is rendered on the fresh instance that replaces the one it stopped. */
export function compile(source) {
  if (spent) {
    __wbg_reset_state();
    spent = false;
  }
  try {
    return compiled(source);
  } catch (thrown) {
    if (Array.isArray(thrown)) {
      throw thrown;
    }
    spent = true;
    __wbg_reset_state();
    spent = false;
    throw panicked(thrown) ? faulted(thrown.panicked) : stopped(String(thrown));
  }
}

/** Whether `thrown` is what the compiler's panic hook throws, an object holding `panicked`, which no engine throws. */
function panicked(thrown) {
  return (
    typeof thrown === "object" &&
    thrown !== null &&
    Object.hasOwn(thrown, "panicked")
  );
}
