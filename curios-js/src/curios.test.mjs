// The bundle's entry under Node's own test runner, against the bundle `CURIOS_JS` names, the directory `cargo xtask bundle build` filed: a compile the engine stops is reported as `stopped` renders it, and the compile after it runs on a fresh instance, which a Rust test cannot reach, since the stop is the engine's. `cargo xtask bundle test` builds the bundle and runs this.
//
// Node lets its main thread instantiate a module of any size synchronously, so nothing here can fail for Chromium's rule against it: what keeps the entry clear of that rule is its contract, a worker, stated in `curios-js/README.md`. A panic of the compiler's, which the entry reports as `faulted` renders it, is held by no test here, no program being known to make the compiler panic.

import { test } from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { pathToFileURL } from "node:url";

const bundled = process.env.CURIOS_JS;

assert.ok(bundled, "CURIOS_JS names the bundle under test");

const bundle = pathToFileURL(`${bundled}/`);
const { default: init, compile } = await import(new URL("curios.mjs", bundle));

// Started as a page starts it, by the asynchronous initializer, which the reset after a stop takes the compiled module from.
await init({
  module_or_path: readFileSync(new URL("curios_js_bg.wasm", bundle)),
});

/** What `source`'s compile throws, read as a page reads a report: its runs' texts joined. */
const thrown = (source) => {
  try {
    compile(source);
  } catch (runs) {
    assert.ok(Array.isArray(runs), "a compile throws a report's runs");
    return runs.map(({ text }) => text).join("");
  }
  assert.fail("the compile threw nothing");
};

const program = '/std/print("compiled")\n';

// No engine's stack holds a compile of this, and no figure of any engine's is read off it.
const nested = `${"(".repeat(100_000)}1${")".repeat(100_000)}`;

test("a compile the engine stops is reported, quoting what the engine threw", () => {
  const report = thrown(`/std/print(/std/Nat/to_str(${nested}))\n`);

  assert.match(report, /^compiler stopped\n/);
  assert.match(
    report,
    /the engine running this page stopped the compiler before it finished: \w*Error: /,
  );
  assert.match(report, /try; curios check -/);
});

test("the program after a stop compiles to the bytes it compiles to before one", () => {
  const before = compile(program).program;
  thrown(`/std/print(/std/Nat/to_str(${nested}))\n`);

  assert.deepEqual(compile(program).program, before);
});

test("a refusal is thrown as its report's runs", () => {
  const report = thrown("/std/print(1)\n");

  assert.doesNotMatch(report, /compiler stopped/);
  assert.match(report, /\[error\]/);
});

/** How many name sections the module `program` holds. */
const nameSections = (program) =>
  WebAssembly.Module.customSections(new WebAssembly.Module(program), "name")
    .length;

test("a module carries its names where they are asked for, and none where they are not", () => {
  assert.equal(nameSections(compile(program).program), 0);
  assert.equal(nameSections(compile(program, { names: false }).program), 0);
  assert.equal(nameSections(compile(program, { names: true }).program), 1);
});

test("a source that is no text is thrown as a TypeError, before anything is compiled", () => {
  for (const source of [undefined, 5, [program], '/std/print("\ud800")\n']) {
    assert.throws(() => compile(source), TypeError);
  }
  // Both halves are one character.
  assert.ok(compile('/std/print("\ud83d\ude00")\n').program);
});

test("options the entry does not know are thrown as a TypeError, before anything is compiled", () => {
  for (const options of [
    { names: "no" },
    { names: null },
    { nmaes: true },
    null,
    "names",
    [],
  ]) {
    assert.throws(() => compile(program, options), TypeError);
  }
});
