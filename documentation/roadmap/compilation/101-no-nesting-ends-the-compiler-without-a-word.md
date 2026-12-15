# No nesting ends the compiler without a word

**What breaks today.** In a page the engine's own call stack stops the compiler at about a thousand levels, after which the page compiles on with what the stop left in its memory. Natively every walk over the depth a datum gives recurses inside `curios_common::recurse`, as [Depth is bought with stack, not with hand-rolled frames](../../design/compilation/depth-is-bought-with-stack-not-with-hand-rolled-frames.md) has it, and `curios/src/tests/nesting.rs` holds each walk to it by taking every place the grammar nests through every stage at a depth no unbracketed walk survives. Instead a page whose engine stops the compiler says so and compiles the next program from a fresh start.

**Its next step is a delivery, stage 3.**

## What is wrong today

- **The bracket buys nothing in a page.** `recurse` is `stacker::maybe_grow`, which on `wasm32` switches only the stack Rust keeps in linear memory; the engine's own call stack is fixed, differs by engine and by build, and no page can raise it. Under Node 26.4.0 at its default stack the page's compiler ends in "RangeError: Maximum call stack size exceeded" at 1,000 levels of tuples, tuple types, `List(…)` types, parentheses and calls, and at 2,000 of arrows, lambdas and sums, and Node 26.13.1 compiles a top-level literal of 1,000 computed bytes that 26.4.0 does not. The same instance then compiles the next program in memory the engine left mid-step, which nothing shows sound.

## Settled

- **Two kinds of bound.** A verdict and the emitted module follow only a budget the compiler states: deterministic, the same on every host, in the units of the rung that states it. A host's resources — its memory natively, its engine's call stack in a page — are stated by no figure, and no engine is named or detected: meeting one ends the compile in a report that the host could not finish, which is no verdict on the program.
- **Natively the rule is the decision's and stays**: a walk over depth recurses inside the bracket, and no nesting limit is stated, which would make a program's acceptance follow the host's stack.
- **What holds a walk to it is a test**, `curios/src/tests/nesting.rs`:
  - *Where a node holds another* is one function over the surface tree's node kinds — terms, patterns, a literal's entries, items — matching each with no catch-all and no `..`, and handing back each node a node holds beside the growth of `Growth` (`curios/src/test_support/growth.rs`) that nests a program through that place. A new form or a new field does not compile until its arm says how it nests.
  - *Each growth it names nests there*: every growth's program is parsed at 64 levels and walked by that function, and a growth named at any place the walk meets is held to a chain of 64 through places that name it.
  - *The sweep* takes every growth so named through `check` and through the module the pipeline emits, Binaryen and Cranelift included, at 20,000 levels, on a test thread's stack, each a test of its own and so a process of its own: what one compile holds is given back before the next, and a fault names the growth it ended. The growths are listed once, each with its depth, and a test holds that list to the growths the places name. A growth with a time cost that is filed states a lower depth there, with the entry that holds the cost.
  - An arm naming a growth that nests through another place, or a place no growth's program holds, is caught by review alone.
- **The room is taken where the sweep stops**, the walks above first; the optimizer's entry takes its first segment through `grown`, as every other stage's does.
- **The evaluator's call cap is fuel.** `MAX_CALL_DEPTH` counts each top-level value `force_toplevel` forces as it counts a call that waits, and its contract says it bounds what a fold is worth, in the evaluator's own terms; a fold it stops is declined, as one out of fuel is, and its item is left as it was erased. Core's reduction budget is another rung's and is untouched.
- **A page's stop is reported, and the next program is compiled from a fresh start.** The bundle's entry is `curios.mjs`, a module of `curios-js` the bundle step sets beside the bindings, which stay as `wasm-bindgen` writes them; it exports what they export. A refusal passes through it as thrown. Anything else thrown out of `compile` replaces the instance by a fresh one of the same module (`__wbg_reset_state`), which renders the stop as the page's refusals are rendered, quoting what the engine said as it said it. A fresh instance the engine refuses is rethrown as raised and asked for again by the next compile, so the stopped one is never used again. `wasm-bindgen`'s own abort hook is not used: at 0.2.129 it writes the next call's argument into the stopped instance before it swaps in the fresh one.
- **The encoder takes its room already.** `write_scoped` (`curios-wasm/src/writer.rs`) passes `recurse` at each block, `to_bytes` enters through `grown`, and an expression's blocks are freed in a loop: a module of 80,000 nested blocks is encoded on a test thread.

## What it does not reach

- **Time.** A nesting's costs in time are compilation's findings — a body of `let`s, nested modules, matches, patterns and list literals, a chain of local functions, a term whose type nests as deep as it does, a long sum — and the sweep takes each such form at the depth its cost allows, naming the entry.
- **A page's ceiling** stays its engine's stack, about a thousand levels: what would lift it is engines' stack switching, which `recurse` could take in a page as it takes `stacker` natively, as [A recursion is as deep as the heap allows](../../design/compilation/a-recursion-is-as-deep-as-the-heap-allows.md) waits on it for a program's own recursion.
- **Memory** exhausted natively ends the process with the allocator's line, as it does for any program.

## Stages

3. **A page's stop is reported.** `curios.mjs`, the bundle step that sets it and the flag that has the bindings export the reset. **Check.** A program nested past the engine's stack ends `compile` in the report and the next program compiles to the bytes it compiled to before; a refusal is thrown as before.

## Verification and retirement

Verified by the sweep, which fails for any form taken through a walk with no bracket, and by the bundle's test of a stop. Retired with the decision stating the two kinds of bound, what holds a walk to the bracket, the evaluator's fuel and what a page does, with what was rejected; `.claude/rules/rust.md`'s sentence on walks naming the test; and the page's ceiling filed as a blocked entry, waiting on engines' stack switching.
