// The browser harness under Node's own test runner, against the bundle `CURIOS_JS` names, the directory `cargo xtask bundle build` filed: fixture programs compiled by the bundle's `compile` and run by its `run` against scripted hooks. It holds what only a JavaScript host can get wrong — a `foreign` hook held to its row, what is a handle and what is not, the harness's answers to the host rows — which no Rust test reaches, since the harness runs only under a JavaScript engine. `cargo xtask bundle test` builds the bundle and runs this.

import { test } from "node:test";
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { readFileSync } from "node:fs";
import { pathToFileURL } from "node:url";
import { serialize, setFlagsFromString } from "node:v8";
import { runInNewContext } from "node:vm";

const bundled = process.env.CURIOS_JS;

assert.ok(bundled, "CURIOS_JS names the bundle under test");

const bundle = pathToFileURL(`${bundled}/`);
const { initSync, compile, run } = await import(
  new URL("curios_js.js", bundle)
);

initSync({ module: readFileSync(new URL("curios_js_bg.wasm", bundle)) });

const text = (bytes) => new TextDecoder().decode(bytes);

/** What `compiled` prints and the trap it ends in, run by a Node whose stack is `kilobytes`: compiled by this one, since the compiler needs more of a stack than the program does. */
const runWithin = (kilobytes, compiled) => {
  const child = `
import { deserialize } from "node:v8";
import { readFileSync } from "node:fs";
const bundle = ${JSON.stringify(bundle.href)};
const { initSync, run } = await import(new URL("curios_js.js", bundle));
initSync({ module: readFileSync(new URL("curios_js_bg.wasm", bundle)) });
const { stdout, trap } = await run(deserialize(readFileSync(0)), {});
process.stdout.write(JSON.stringify([new TextDecoder().decode(stdout), trap]));
`;
  const { stdout, stderr } = spawnSync(
    process.execPath,
    [`--stack-size=${kilobytes}`, "--input-type=module", "--eval", child],
    { input: serialize(compiled), encoding: "utf8" },
  );

  assert.equal(stderr, "");
  return JSON.parse(stdout);
};

/** Compile `source` and run it against `hooks`, the output streams read as text. */
const execute = async (source, hooks = {}) => {
  const outcome = await run(compile(source), hooks);

  return {
    ...outcome,
    stdout: text(outcome.stdout),
    stderr: text(outcome.stderr),
  };
};

/** `source`, run against `hooks`, is stopped with a trap `pattern` matches. */
const stopped = async (source, hooks, pattern) => {
  const { exitCode, trap } = await execute(source, hooks);

  assert.equal(exitCode, null);
  assert.match(trap, pattern);
};

const BYTE = `
use /std/{Byte, Nat, print}
foreign byte(Byte) -> Byte;
def main() -> /std/Io({}) =>
    let b = byte(7)!;
    print(Nat/to_str(Byte/to_nat(b)));
main()
`;

const FLAG = `
use /std/{print}
foreign flag() -> Bool;
def main() -> /std/Io({}) =>
    let b = flag()!;
    print(match b | true => "yes" | false => "no" end);
main()
`;

const PAIR = `
use /std/{Nat, Str, print}
foreign pair(Nat, Bytes) -> {code: Nat, ok: Bool};
def main() -> /std/Io({}) =>
    let r = pair(1, 0x[])!;
    print(Str/flatten([Nat/to_str(r.code), " ", match r.ok | true => "ok" | false => "not ok" end]));
main()
`;

const SPLIT = `
use /std/{Bytes, List, Nat, Str, print}
foreign split(Bytes) -> {head: Bytes, count: Nat, rest: List(Bytes)};
def main() -> /std/Io({}) =>
    let r = split(0x[1, 2, 3])!;
    print(Str/flatten([Nat/to_str(Bytes/to_nat(r.head)), " ", Nat/to_str(r.count), " ", Str/join(List/map(r.rest, (b) => Nat/to_str(Bytes/to_nat(b))), ",")]));
main()
`;

const TAKE = `
foreign token() -> Handle;
foreign take(Nat, Int, Bool, Byte, Flt, Bytes, List(Nat), List(Int), List(Bool), List(Bytes), List(Handle)) -> {};
/std/Io/bind(token(), (h) => take(18446744073709551615, -5, true, 200, 1.5, 0x[1, 2], [1, 2], [-1, 3], [true, false], [0x[7], 0x[]], [h]))
`;

const KEPT = `
foreign token(Nat) -> Handle;
foreign collect() -> {};
foreign take(List(Handle)) -> {};
def main() -> /std/Io({}) =>
    let one = token(1)!;
    let two = token(2)!;
    let () = collect()!;
    take([one, two]);
main()
`;

const LISTS = `
use /std/{Nat, Str, List, print}
foreign lists() -> List(Nat);
def main() -> /std/Io({}) =>
    let l = lists()!;
    print(Str/join(List/map(l, Nat/to_str), ","));
main()
`;

const OPTIONS = `
use /std/{Nat, Str, Option, print}
foreign maybe(Option(Nat), Option(Bytes)) -> Option(Nat);
def main() -> /std/Io({}) =>
    let a = maybe(Option/some(5), Option/none())!;
    let b = maybe(Option/none(), Option/some(0x[1, 2]))!;
    print(Str/flatten([Nat/to_str(Option/unwrap_or(a, 0)), " ", match b | some(_) => "some" | none() => "none" end]));
main()
`;

const FLOATS = `
use /std/{Flt, List, Option, Str, print}
foreign reversed(List(Flt)) -> List(Flt);
foreign halved(Option(Flt)) -> Option(Flt);
def said(o: Option(Flt)) -> Str => match o | some(f) => Flt/to_str(f) | none() => "none" end;
def main() -> /std/Io({}) =>
    let l = reversed([+0.1, -0.0, -inf.0, +nan.0])!;
    let empty = reversed([])!;
    let a = halved(Option/some(+3.0))!;
    let b = halved(Option/none())!;
    print(Str/flatten([Str/join(List/map(l, Flt/to_str), ","), " [", Str/join(List/map(empty, Flt/to_str), ","), "] ", said(a), " ", said(b)]));
main()
`;

const OPTIONAL_REFERENCES = `
use /std/{Str, Option, print}
foreign made(Nat) -> Option(Handle);
foreign pass(Option(Handle)) -> Option(Handle);
foreign word(Option(Bytes)) -> Option(Bytes);
def said(@A: Type, o: Option(A)) -> Str => match o | some(_) => "some " | none() => "none " end;
def main() -> /std/Io({}) =>
    let absent = made(0)!;
    let input = made(1)!;
    let mine = made(2)!;
    let a = pass(absent)!;
    let b = pass(input)!;
    let c = pass(mine)!;
    let d = word(Option/none())!;
    let e = word(Option/some(0x[1, 2]))!;
    print(Str/flatten([said(a), said(b), said(c), said(d), said(e)]));
main()
`;

const KEEP = `
use /std/{Io, Proc}
foreign keep(Bytes) -> Bytes;
foreign poke() -> {};
def main() -> /std/Io/Try(Io/Error, {}) =>
    let b = 0x[0x61, 0x62, 0x63];
    let r = keep(b)!;
    let _ = poke()!;
    let _ = Io/write(Proc/stdout, b)!;
    Io/write(Proc/stdout, r);
main()
`;

const ABORT = `
foreign abort(Byte) -> Never;
abort(3)
`;

const WRITE = `
use /std/{Io, Show, print}
foreign token() -> Handle;
def main() -> /std/Io({}) =>
    let h = token()!;
    let r = Io/Try/run(Io/write(h, 0x[0x68, 0x69]))!;
    match r
    | success(_) => print(" wrote")
    | failure(e) => print(Show/show(e))
    end;
main()
`;

const DIRECTION = `
use /std/{Io, Show, Str, Result, print}
foreign input() -> Handle;
foreign output() -> Handle;
foreign token() -> Handle;
def main() -> /std/Io({}) =>
    let said(r: Result(Io/Error, Io/Chunk)) -> Str =>
        match r | success(bytes(_, @_)) => "chunk" | success(ended()) => "eof" | failure(e) => Show/show(e) end;
    let stdin = input()!;
    let stdout = output()!;
    let w = Io/Try/run(Io/write(stdin, 0x[1]))!;
    let out = Io/Try/run(Io/read(stdout, 4))!;
    let rest = Io/Try/run(Io/read(stdin, 4))!;
    let h = token()!;
    let unknown = Io/Try/run(Io/read(h, 4))!;
    print(Str/join([match w | success(_) => "wrote" | failure(f) => Show/show(f) end, said(out), said(rest), said(unknown)], " "));
main()
`;

const HOOKS = `
foreign used() -> Nat;
foreign _unused() -> Nat;
def main() -> /std/Io({}) =>
    let _ = used()!;
    /std/print("ran");
main()
`;

test("entry exports select the direct or turn protocol for the program they run, and a program's unit is no word under either", async () => {
  for (const [source, turns, status, output] of [
    ["/std/Io/pure(())", false, 0, ""],
    ['/std/print("hello")', true, 0, "hello"],
    [
      "/std/Io/bind(/std/Io/Future/new(@{}), (f) => /std/Io/Future/wait(f))",
      true,
      1,
      "",
    ],
  ]) {
    const compiled = compile(source);
    const module = await WebAssembly.compile(compiled.program);
    const exports = new Set(
      WebAssembly.Module.exports(module).map(({ name }) => name),
    );
    assert.ok(exports.has("func/main"), source);
    assert.equal(exports.has("func/advance"), turns, source);
    const outcome = await run(compiled);
    assert.equal(outcome.exitCode, status, source);
    assert.equal(outcome.trap, null, source);
    // A program that returns says so, and one that deadlocks ends as an exit does; what the entry yields is not read.
    assert.equal(outcome.returned, status === 0, source);
    assert.equal(text(outcome.stdout), output, source);
    if (status === 1) {
      assert.match(text(outcome.stderr), /^deadlock: /);
    } else {
      assert.equal(text(outcome.stderr), "", source);
    }
  }
});

test("a literal past ten thousand elements, which an engine takes in no one instruction, is compiled and read back", async () => {
  const elements = Array.from({ length: 10_001 }, (_, i) => i).join(", ");
  // The place read is the host's to say, so no compiler reads the literal in its stead.
  const source = `
use /std/{List, Nat, Option, print}
foreign place() -> Nat;
def literal: List(Nat) = [${elements}];
def main() -> /std/Io({}) =>
    let at = place()!;
    print(Nat/to_str(Option/unwrap_or(List/try_get(literal, at), 7)));
main()
`;

  const { trap, stdout } = await execute(source, {
    foreign: { "/place": () => 10_000n },
  });

  assert.equal(trap, null);
  assert.equal(stdout, "10000");
});

test("compile hands back the program beside the foreign rows it reaches as plain data", () => {
  const { program, foreigns } = compile(PAIR);

  assert.ok(program instanceof Uint8Array);
  // The program's own row, and the standard library's a print reaches, each by the name it is declared under.
  assert.deepEqual(
    foreigns.find(({ name }) => name === "/pair"),
    {
      name: "/pair",
      params: ["Nat", "Bytes"],
      results: [
        { label: "code", type: "Nat" },
        { label: "ok", type: "Bool" },
      ],
    },
  );
  assert.ok(
    foreigns.some(({ name }) => name === "/std/internal/Handle/handle_write"),
  );
});

test("a refusal is thrown as its report's runs, each in the role the terminal paints it", () => {
  const roles = ["bold", "dim", "troubled", "aside"];
  // One the parser refuses, and one elaboration refuses.
  for (const source of ["def = ;", "use /std/{print}\n\nprint(1)"]) {
    let thrown;
    try {
      compile(source);
    } catch (error) {
      thrown = error;
    }
    assert.ok(Array.isArray(thrown), `${source} is refused with runs`);
    assert.ok(
      thrown.every(
        ({ text, role }) =>
          typeof text === "string" &&
          (role === undefined || roles.includes(role)),
      ),
    );
    assert.ok(
      thrown.some(
        ({ text, role }) => role === "troubled" && text === "[error]",
      ),
    );
    assert.ok(thrown.some(({ role }) => role === "dim"));
  }
});

test("a row that does not return is described as one, and a hook that returns from it stops the program", async () => {
  assert.deepEqual(
    compile(ABORT).foreigns.find(({ name }) => name === "/abort"),
    { name: "/abort", params: ["Byte"], never: true },
  );

  let handed;
  await stopped(
    ABORT,
    {
      foreign: {
        "/abort": (code) => {
          handed = code;
        },
      },
    },
    /^invalid answer: \/abort: what answers it returned, and the row does not return$/,
  );
  assert.equal(handed, 3);

  // A hook that keeps the row's word ends the program by throwing, and the trap quotes what it threw.
  await stopped(
    ABORT,
    {
      foreign: {
        "/abort": () => {
          throw new Error("aborted by the hook");
        },
      },
    },
    /^module failure: \/abort: what answers it threw: Error: aborted by the hook$/,
  );
});

test("a Byte crosses whole at 0 and 255, and a hook's answer outside them stops the program", async () => {
  let handed;
  const answering = (answer) => ({
    foreign: {
      "/byte": (b) => {
        handed = b;

        return answer;
      },
    },
  });

  assert.equal((await execute(BYTE, answering(0))).stdout, "0");
  assert.equal(handed, 7);
  assert.equal((await execute(BYTE, answering(255))).stdout, "255");

  for (const answer of [256, -1, 1.5, 7n, "7"]) {
    await stopped(
      BYTE,
      answering(answer),
      /^invalid answer: \/byte: the result is .+, not an integer from 0 to 255$/,
    );
  }
});

test("a Byte outside 0 to 255, or a dropped word that is no Bool, stops the program before its hook is called", async (t) => {
  // The import is handed `operands` in place of the program's own, as a module this compiler did not emit could: the byte, no token, and whether the call is dropped.
  let operands;
  const instantiate = WebAssembly.instantiate;
  t.mock.method(WebAssembly, "instantiate", (module, imports) => {
    const byte = imports.ffi?.["/byte"];

    if (byte !== undefined) {
      imports.ffi["/byte"] = () => byte(...operands);
    }

    return instantiate(module, imports);
  });

  const handed = [];
  const hooks = {
    foreign: {
      "/byte": (b) => {
        handed.push(b);

        return 0;
      },
    },
  };

  for (const word of [0, 255]) {
    operands = [word, null, 0];
    assert.equal((await execute(BYTE, hooks)).stdout, "0");
  }

  for (const [sent, pattern] of [
    [
      [256, null, 0],
      /^runtime refusal: \/byte: a Byte arrived as 256; a bug in/,
    ],
    [[-1, null, 0], /^runtime refusal: \/byte: a Byte arrived as -1; a bug in/],
    [[7, null, 2], /^runtime refusal: \/byte: a Bool arrived as 2; a bug in/],
  ]) {
    operands = sent;
    await stopped(BYTE, hooks, pattern);
  }

  assert.deepEqual(handed, [0, 255]);
});

test("a Bool is answered as a boolean, and a 1 in its place stops the program", async () => {
  const answering = (answer) => ({ foreign: { "/flag": () => answer } });

  assert.equal((await execute(FLAG, answering(true))).stdout, "yes");
  assert.equal((await execute(FLAG, answering(false))).stdout, "no");
  await stopped(
    FLAG,
    answering(1),
    /^invalid answer: \/flag: the result is number 1, not a boolean$/,
  );
});

test("a row with several results is answered by an object keyed by exactly their labels", async () => {
  let handed;
  const answering = (answer) => ({
    foreign: {
      "/pair": (...operands) => {
        handed = operands;

        return answer;
      },
    },
  });

  assert.equal(
    (await execute(PAIR, answering({ code: 3n, ok: true }))).stdout,
    "3 ok",
  );
  assert.deepEqual(handed.slice(0, -1), [1n, new Uint8Array()]);
  await stopped(PAIR, answering([3n, true]), /not an object of code, ok/);
  await stopped(PAIR, answering({ code: 3n }), /the answer holds no ok$/);
  await stopped(
    PAIR,
    answering({ code: 3n, ok: true, extra: 1 }),
    /the answer holds extra, which the row has no result of$/,
  );
  await stopped(
    PAIR,
    answering({ code: 3, ok: true }),
    /code is number 3, not a BigInt from 0n to 2⁶⁴ - 1/,
  );
});

test("a row's references may stand in any slot, and several may, each read back where it stands", async () => {
  const { stdout } = await execute(SPLIT, {
    foreign: {
      "/split": (bytes) => ({
        head: bytes.slice(0, 1),
        count: 7n,
        rest: [bytes.slice(1, 2), bytes.slice(2)],
      }),
    },
  });

  assert.equal(stdout, "1 7 2,3");
});

test("a hook is handed each operand as the JavaScript value its type names, then the signal of its cancel", async () => {
  let handed;

  const { trap } = await execute(TAKE, {
    foreign: {
      "/token": () => 1,
      "/take": (...operands) => {
        handed = operands;
      },
    },
  });

  assert.equal(trap, null);
  assert.ok(handed.at(-1) instanceof AbortSignal);
  assert.deepEqual(handed.slice(0, -1), [
    2n ** 64n - 1n,
    -5n,
    true,
    200,
    1.5,
    Uint8Array.of(1, 2),
    [1n, 2n],
    [-1n, 3n],
    [true, false],
    [Uint8Array.of(7), new Uint8Array()],
    [1],
  ]);
});

test("a list result is an array of its elements, each held to the element type", async () => {
  const answering = (answer) => ({ foreign: { "/lists": () => answer } });

  assert.equal(
    (await execute(LISTS, answering([1n, 2n ** 64n - 1n]))).stdout,
    "1,18446744073709551615",
  );
  await stopped(
    LISTS,
    answering([1n, 1]),
    /the result\[1\] is number 1, not a BigInt/,
  );
  // A hole is no element, and is never answered as a zero.
  const holed = [1n];
  holed[2] = 3n;
  await stopped(
    LISTS,
    answering(holed),
    /the result\[1\] is undefined, not a BigInt/,
  );
  await stopped(LISTS, answering(1n), /the result is 1n, not an array/);
});

test("an option is handed as its value or null, and answered the same way", async () => {
  const handed = [];

  const { stdout } = await execute(OPTIONS, {
    foreign: {
      "/maybe": (n, bytes) => {
        handed.push([n, bytes]);

        return n === null ? null : n + 1n;
      },
    },
  });

  assert.equal(stdout, "6 none");
  assert.deepEqual(handed, [
    [5n, null],
    [null, Uint8Array.of(1, 2)],
  ]);
});

test("a list of floats is an array of numbers both ways, a zero's sign and a NaN kept, and an option of one a number or null", async () => {
  const handed = [];
  const foreign = {
    "/reversed": (floats) => {
      handed.push(floats);

      return floats.toReversed();
    },
    "/halved": (float) => {
      handed.push(float);

      return float === null ? null : float / 2;
    },
  };

  const { stdout } = await execute(FLOATS, { foreign });

  assert.equal(stdout, "+nan,-inf,-0,+0.1 [] +1.5 none");
  assert.deepEqual(handed, [[0.1, -0, -Infinity, NaN], [], 3, null]);
  await stopped(
    FLOATS,
    { foreign: { ...foreign, "/reversed": () => [1, 2n] } },
    /the result\[1\] is 2n, not a number/,
  );
});

test("an option of a reference is handed as it or null, standard input's 0 and an empty byte string among them", async () => {
  const mine = { opened: "here" };
  const handed = [];

  const { stdout, trap } = await execute(OPTIONAL_REFERENCES, {
    foreign: {
      "/made": (n) => [null, 0, mine][Number(n)],
      "/pass": (handle) => {
        handed.push(handle);

        return handle;
      },
      "/word": (bytes) => {
        handed.push(bytes);

        return bytes === null ? new Uint8Array() : null;
      },
    },
  });

  assert.equal(trap, null);
  assert.equal(stdout, "none some some some none ");
  assert.deepEqual(handed, [null, 0, mine, null, Uint8Array.of(1, 2)]);
  assert.equal(handed[2], mine);
});

test("a late reply is what its promise settled with, held to its row in its own words", async () => {
  const source = `
foreign f(Nat) -> Bytes;
use /std/{Io, Bytes, Nat, print}
def main() -> Io({}) =>
    let (_, b) = Io/both(Io/bind(f(1), (_) => f(3)), f(2))!;
    print(Nat/to_str(Bytes/to_nat(b)));
main()
`;
  // The third call writes into the buffer the second one's promise has settled with.
  const buffer = new Uint8Array(1);
  let first;
  const f = (n) => {
    if (n === 1n) {
      return new Promise((resolve) => {
        first = resolve;
      });
    }

    if (n === 2n) {
      return new Promise((resolve) => {
        setTimeout(() => {
          first(new Uint8Array([1]));
          buffer[0] = 2;
          resolve(buffer);
        }, 10);
      });
    }

    buffer[0] = 3;

    return buffer;
  };

  assert.equal((await execute(source, { foreign: { "/f": f } })).stdout, "2");
  await stopped(
    source,
    { foreign: { "/f": async () => 1 } },
    /^invalid answer: \/f: the result is number 1, not a Uint8Array$/,
  );
  // A text in place of its bytes is told by its length, however long it is.
  await stopped(
    source,
    { foreign: { "/f": () => "x".repeat(100_000) } },
    /^invalid answer: \/f: the result is a string of length 100000, not a Uint8Array$/,
  );
  await stopped(
    source,
    { foreign: { "/f": () => Promise.reject(new Error("no")) } },
    /^module failure: \/f: what answers it rejected: Error: no$/,
  );
  // What was thrown need not be an error, nor spell itself.
  await stopped(
    source,
    { foreign: { "/f": () => Promise.reject(Object.create(null)) } },
    /^module failure: \/f: what answers it rejected: an object$/,
  );
});

test("a buffer a hook keeps is a copy, so changing it afterwards changes nothing the program holds", async () => {
  let kept;
  let answered;

  const { stdout } = await execute(KEEP, {
    foreign: {
      "/keep": (bytes) => {
        kept = bytes;
        answered = Uint8Array.of(0x78, 0x79, 0x7a);

        return answered;
      },
      "/poke": () => {
        kept.fill(0x21);
        answered.fill(0x21);
      },
    },
  });

  assert.equal(stdout, "abcxyz");
});

test("a handle a hook answers is a standard stream's number or an object, which names nothing here", async () => {
  const writing = (token) => ({ foreign: { "/token": () => token } });

  assert.equal((await execute(WRITE, writing(1))).stdout, "hi wrote");

  const standardError = await execute(WRITE, writing(2));

  assert.equal(standardError.stderr, "hi");
  assert.equal(standardError.stdout, " wrote");
  assert.equal(
    (await execute(WRITE, writing(0))).stdout,
    "the system's error 9",
  );

  for (const token of [{}, [], new Map()]) {
    const { stdout, stderr } = await execute(WRITE, writing(token));

    assert.equal(stdout, "nothing is there");
    assert.equal(stderr, "");
  }

  for (const token of [null, undefined, 3, 1n, "1", Uint8Array.of(1)]) {
    await stopped(
      WRITE,
      writing(token),
      /the result is .*, not 0, 1 or 2 or an object other than a Uint8Array/,
    );
  }
});

test("an object a hook answers as a handle is handed back as the same object", async () => {
  const mine = { opened: "here" };
  let handed;

  const { trap } = await execute(TAKE, {
    foreign: {
      "/token": () => mine,
      "/take": (...operands) => {
        handed = operands;
      },
    },
  });

  assert.equal(trap, null);
  assert.equal(handed.at(-2).length, 1);
  assert.equal(handed.at(-2)[0], mine);
});

test("a handle only the program keeps is still the object its hook answered after a full collection", async () => {
  setFlagsFromString("--expose-gc");
  const collect = runInNewContext("gc");
  const compiled = compile(KEPT);

  // Nothing keeps this one once the task that made it has ended, so its absence says the collection was made.
  const unkept = new WeakRef({});
  await new Promise((resolve) => setTimeout(resolve, 0));
  let collected = false;
  let handed;

  const { trap } = await run(compiled, {
    foreign: {
      "/token": (n) => ({ opened: n }),
      "/collect": () => {
        collect();
        collected = unkept.deref() === undefined;
      },
      "/take": (handles) => {
        handed = handles;
      },
    },
  });

  assert.equal(trap, null);
  assert.equal(collected, true);
  assert.deepEqual(handed, [{ opened: 1n }, { opened: 2n }]);
});

test("an object the program made is no handle, whatever its row says it is", async () => {
  // The row is described to the harness as taking a handle, where the program hands it a byte string.
  const compiled = compile(KEEP);
  const row = compiled.foreigns.find(({ name }) => name === "/keep");
  row.params = ["Handle"];
  let called = false;

  const { trap } = await run(compiled, {
    foreign: {
      "/keep": (bytes) => {
        called = true;

        return bytes;
      },
      "/poke": () => {},
    },
  });

  assert.match(
    trap,
    /^runtime refusal: \/keep: a Handle arrived as an object; a bug in/,
  );
  assert.equal(called, false);
});

test("a stream used against its direction fails with EBADF, and a handle this host never made is not found", async () => {
  const { stdout } = await execute(DIRECTION, {
    foreign: {
      "/input": () => 0,
      "/output": () => 1,
      "/token": () => ({}),
    },
  });

  assert.equal(
    stdout,
    "the system's error 9 the system's error 9 eof nothing is there",
  );
});

test("an open a page denies answers its failure and no handle", async () => {
  const { stdout, trap } = await execute(`
use /std/{File, Path, Show, print, Io}
def main() -> /std/Io({}) =>
    let r = Io/Try/run(Io/Try/scope((s) => let _ = File/open(s, Path/of_str("a"), File/Mode/read())!; Io/Try/pure({})))!;
    match r | success(_) => print("opened") | failure(e) => print(Show/show(e)) end;
main()
`);

  assert.equal(trap, null);
  assert.equal(stdout, "a: permission denied");
});

test("the working directory a page has none of is denied as the bytes it would be", async () => {
  const { stdout, trap } = await execute(`
use /std/{Proc, Show, print, Io}
def main() -> /std/Io({}) =>
    let r = Io/Try/run(Proc/cwd())!;
    match r | success(_) => print("here") | failure(e) => print(Show/show(e)) end;
main()
`);

  assert.equal(trap, null);
  assert.equal(stdout, "permission denied");
});

test("listing a directory is denied rather than refused", async () => {
  const { stdout } = await execute(`
use /std/{Show, Path, print, Io}
def main() -> /std/Io({}) =>
    let r = Io/Try/run(/std/fs/list(Path/of_str(".")))!;
    match r | success(_) => print("listed") | failure(e) => print(Show/show(e)) end;
main()
`);

  assert.equal(stdout, ".: permission denied");
});

test("a walk and a removal of a directory are denied at the path handed over", async () => {
  for (const asked of [
    'let _ = /std/fs/walk(Path/of_str("a"), (_) => Io/Try/pure(true))!; Io/Try/pure(())',
    '/std/fs/remove_dir(Path/of_str("a"))',
  ]) {
    const { stdout, trap } = await execute(`
use /std/{Show, Path, print, Io}
def asked() -> Io/Try(Io/Error, {}) => ${asked};
def main() -> /std/Io({}) =>
    let r = Io/Try/run(asked())!;
    match r | success(_) => print("done") | failure(e) => print(Show/show(e)) end;
main()
`);

    assert.equal(trap, null);
    assert.equal(stdout, "a: permission denied");
  }
});

test("a program that reads its arguments is refused by the row, which has none to hand it", async () => {
  await stopped(
    `
use /std/{List, Nat, print}
def main() -> /std/Io({}) =>
    let args = /std/Proc/args()!;
    print(Nat/to_str(List/length(args)));
main()
`,
    {},
    /^host failure: the program asks for its arguments, and the playground runs it with none$/,
  );
});

test("a random word is drawn anew each time, and random bytes are as many as were asked for", async () => {
  const { stdout } = await execute(`
use /std/{Bytes, Nat, print}
def main() -> /std/Io({}) =>
    let first = /std/rand/bytes(8)!;
    let second = /std/rand/bytes(8)!;
    let many = /std/rand/bytes(21)!;
    let _ = print(Nat/to_str(Bytes/length(many.bytes)))!;
    print(match first.bytes == second.bytes | true => " again" | false => " anew" end);
main()
`);

  assert.equal(stdout, "21 anew");
});

test("a recursion a million calls deep finishes on V8's stack, its frames past the budget on the heap", async () => {
  // The depth is read off the host, so no stage folds the recursion away; a page's stack holds a few thousand of these frames.
  const { stdout, exitCode, trap } = await execute(`
use /std/{Bytes, Nat, print}
def step(n: Nat) -> Nat =>
    match n | 0 => 0 | m + 1 => (step(m) * 3 + 1) % 1000003 end;
def ping(n: Nat) -> Nat =>
    match n | 0 => 0 | m + 1 => (pong(m) * 3 + 1) % 1000003 end;
def pong(n: Nat) -> Nat =>
    match n | 0 => 1 | m + 1 => (ping(m) * 5 + 2) % 1000003 end;
def main() -> /std/Io({}) =>
    let drawn = /std/rand/bytes(1)!;
    let n = Bytes/length(drawn.bytes) * 1000000;
    let _ = print(Nat/to_str(step(n)))!;
    let _ = print(" ")!;
    print(Nat/to_str(ping(n)));
main()
`);

  assert.deepEqual([stdout, exitCode, trap], ["111111 266667", 0, null]);
});

test("JSON nested a hundred thousand deep is decoded and encoded on a quarter of a page's stack", () => {
  const compiled = compile(`
use /std/{Bytes, Nat, Str, Json, print}
def main() -> /std/Io({}) =>
    let drawn = /std/rand/bytes(1)!;
    let n = Bytes/length(drawn.bytes) * 100000;
    let nested = Str/concat(Str/repeat("[", n), Str/repeat("]", n));
    let encoded = match Json/decode(nested) | success(json) => Str/length(Json/encode(json)) | failure(_) => 0 end;
    print(Nat/to_str(encoded));
main()
`);

  assert.deepEqual(runWithin(250, compiled), ["200000", null]);
});

test("the monotonic clock answers the nanoseconds within a second, a reading just under one included", async (t) => {
  // The engine's clock read twice: at its origin, then a tenth of a nanosecond under two seconds, which rounded would be a billion nanoseconds and the next second's.
  const readings = [0, 1999.9999999];

  t.mock.method(globalThis.performance, "now", () =>
    readings.length > 1 ? readings.shift() : readings[0],
  );

  const { stdout } = await execute(`
use /std/{Int, print}
use /std/time/{Instant, Duration}
def main() -> /std/Io({}) =>
    let a = Instant/now()!;
    let b = Instant/now()!;
    print(Int/to_str(Duration/to_nanos(Instant/diff(b, a))));
main()
`);

  assert.equal(stdout, "+1999999999");
});

test("an exit ends the run with its code and no return, whatever the code", async () => {
  for (const code of [0, 3, 255]) {
    const outcome = await execute(`
def main() -> /std/Io({}) =>
    let _ = /std/print("bye")!;
    /std/Proc/exit(@{}, ${code});
main()
`);

    assert.deepEqual(
      [outcome.stdout, outcome.exitCode, outcome.trap, outcome.returned],
      ["bye", code, null, false],
    );
  }
});

test("an exit ends the run whatever a branch beside it goes on with, a wait already over or a write", async () => {
  for (const [step, stdout] of [
    ["Io/sleep(Duration/zero)", ""],
    ['print("a")', "a"],
  ]) {
    const outcome = await execute(`
use /std/{Io, Proc, print}
use /std/time/{Duration}
def on() -> Io({}) => let () = ${step}!; on();
def main() -> Io({}) =>
    let _ = Io/both(Proc/exit(@{}, 3), on())!;
    Io/pure(());
main()
`);

    assert.deepEqual([outcome.exitCode, outcome.stdout], [3, stdout], step);
  }
});

test("an exit ends the run beside a branch that goes on reading an input at its end", async () => {
  const { exitCode, stdout } = await execute(`
use /std/{Io, Nat, Proc, print}
def on(n: Nat) -> Io({}) =>
    match n
    | 0 => print("read on")
    | k + 1 =>
        let _ = Io/Try/run(Io/read(Proc/stdin, 1))!;
        on(k)
    end;
def main() -> Io({}) =>
    let _ = Io/both(Proc/exit(@{}, 3), on(1000))!;
    Io/pure(());
main()
`);

  assert.deepEqual([exitCode, stdout], [3, ""]);
});

test("a program that finishes its standard output writes nothing more there, and a print after it ends the program saying why", async () => {
  const { stdout, stderr, exitCode } = await execute(`
use /std/{Io, Proc, print}
def main() -> /std/Io({}) =>
    let _ = print("before")!;
    let _ = Io/Try/run(Io/finish(Proc/stdout))!;
    print("after");
main()
`);

  assert.deepEqual(
    [stdout, stderr, exitCode],
    ["before", "standard output could not be written: it is closed\n", 1],
  );
});

test("a program suspended on a timer wakes into its rest, and the event loop runs while it sleeps", async () => {
  // Scheduled once the program has printed, so only a sleep that yields to the event loop lets it run before the program ends.
  let ticked = false;
  const heard = [];
  const onStdout = (bytes) => {
    heard.push(text(bytes));
    setTimeout(() => {
      ticked = true;
    }, 0);
  };

  const { exitCode } = await execute(
    `
use /std/{Io, Nat, Str, print}
use /std/time/{Instant, Duration}
def main() -> /std/Io({}) =>
    let _ = print("slept ")!;
    let start = Instant/now()!;
    let woke = Io/bind(Io/sleep(Duration/of_millis(20)), (_) => Io/pure(7))!;
    let slept = Duration/to_millis(Instant/diff(Instant/now()!, start));
    print(Str/concat(Nat/to_str(woke), match slept >= 20 | true => "" | false => " early" end));
main()
`,
    { onStdout },
  );

  assert.deepEqual([exitCode, heard.join(""), ticked], [0, "slept 7", true]);
});

test("a sleep ends no sooner than the clock the program reads says it does", async (t) => {
  // The engine's clock stands at one reading until a timer fires, and then at the next. In the first row 1024.3 is past the instant as a fraction of a millisecond and a nanosecond short of it as the program reads the clock, so the sleep goes on to the reading after; in the second the first timer ends it.
  for (const [readings, slept] of [
    [[1019.3000000000001, 1024.3, 1024.4], "+5100000"],
    [[1019.5, 1024.5, 1024.6], "+5000000"],
  ]) {
    const left = [...readings];
    const { setTimeout: timer } = globalThis;
    const now = t.mock.method(globalThis.performance, "now", () => left[0]);
    const set = t.mock.method(globalThis, "setTimeout", (fired) =>
      timer(() => {
        if (left.length > 1) {
          left.shift();
        }

        fired();
      }, 0),
    );

    const { stdout } = await execute(`
use /std/{Io, Int, print}
use /std/time/{Instant, Duration}
def main() -> Io({}) =>
    let a = Instant/now()!;
    let _ = Io/sleep(Duration/of_millis(5))!;
    let b = Instant/now()!;
    print(Int/to_str(Duration/to_nanos(Instant/diff(b, a))));
main()
`);

    set.mock.restore();
    now.mock.restore();
    assert.equal(stdout, slept);
  }
});

test("a wait past what a timer holds sets one that fits, and no more than a shorter one does", async (t) => {
  for (const [millis, shortest, longest] of [
    [2_592_000_000, 2 ** 31 - 1, 2 ** 31 - 1],
    [1_728_000_000, 1_727_990_000, 1_728_000_000],
  ]) {
    const { setTimeout: timer } = globalThis;
    const delays = [];
    const set = t.mock.method(globalThis, "setTimeout", (fired, delay) => {
      delays.push(delay);

      return timer(fired, delay);
    });

    const { stdout } = await execute(
      `
foreign slow() -> Nat;
use /std/{Io, print}
use /std/time/{Duration}
def main() -> Io({}) =>
    let came = Io/timeout(Duration/of_millis(${millis}), slow())!;
    print(match came | some(_) => "came" | none() => "timed out" end);
main()
`,
      {
        foreign: {
          "/slow": () =>
            new Promise((resolve) => {
              timer(() => resolve(1n), 50);
            }),
        },
      },
    );

    set.mock.restore();
    // A turn given to the page is a timer of nothing, and no part of the wait.
    const held = delays.filter((delay) => delay > 0);
    assert.deepEqual([stdout, held.length], ["came", 1]);
    assert.ok(held[0] >= shortest && held[0] <= longest, `${held[0]}`);
  }
});

test("a wait already over, or ended by a promise that settles at once, still lets the page run", async () => {
  for (const [again, answered] of [
    ["Io/bind(Io/sleep(Duration/of_millis(0)), (_) => poll())", (on) => on],
    ["poll()", async (on) => on],
  ]) {
    let asked = 0;
    let turns = 0;
    let began;

    const { stdout, trap } = await execute(
      `
foreign ready() -> Bool;
use /std/{Io, print}
use /std/time/{Duration}
def poll() -> Io({}) =>
    let r = ready()!;
    match r
    | true => print("ready")
    | false => ${again}
    end;
def main() -> Io({}) => poll();
main()
`,
      {
        foreign: {
          "/ready": () => {
            // A turn of the page is asked for as the program first looks, and a second once the first has come, so the program finds both only where its waits go on giving the page turns.
            if (asked === turns && turns < 2) {
              asked += 1;
              setTimeout(() => {
                turns += 1;
              }, 0);
            }

            // Ends a run whose page never has a turn, which would otherwise go on for ever. By the clock, since the harness gives a turn by it and the looks between two are as many as fit.
            began ??= performance.now();
            if (performance.now() - began > 5000) {
              throw new Error("the page had no turn in five seconds");
            }

            return answered(turns === 2);
          },
        },
      },
    );

    assert.deepEqual([stdout, trap], ["ready", null]);
  }
});

test("a reply pending through any number of waits is attached to no more for each", async (t) => {
  const { then } = Promise.prototype;
  let attached = new Map();

  t.mock.method(Promise.prototype, "then", function (...reactions) {
    attached.set(this, (attached.get(this) ?? 0) + 1);

    return then.apply(this, reactions);
  });

  // The most reactions any one promise was given over a run that sleeps `sleeps` times beside a reply that comes after the last.
  const most = async (sleeps) => {
    let answer;
    attached = new Map();

    const { stdout } = await execute(
      `
foreign slow() -> Nat;
foreign release() -> {};
use /std/{Io, Nat, print}
use /std/time/{Duration}
def ticks(n: Nat) -> Io({}) =>
    match n
    | 0 => release()
    | k + 1 =>
        let _ = Io/sleep(Duration/of_millis(1))!;
        ticks(k)
    end;
def main() -> Io({}) =>
    let (n, _) = Io/both(slow(), ticks(${sleeps}))!;
    print(Nat/to_str(n));
main()
`,
      {
        foreign: {
          "/slow": () =>
            new Promise((resolve) => {
              answer = resolve;
            }),
          "/release": () => {
            answer(6n);
          },
        },
      },
    );

    assert.equal(stdout, "6");

    return Math.max(...attached.values());
  };

  assert.equal(await most(60), await most(6));
});

test("replies that settle in one turn, or after the one that woke the wait, are each answered", async () => {
  for (const apart of [false, true]) {
    const settle = [];
    const { stdout } = await execute(
      `
foreign slow(Nat) -> Nat;
use /std/{Io, Nat, print}
def main() -> Io({}) =>
    let (a, b) = Io/both(slow(1), slow(2))!;
    print(Nat/to_str(a * 10 + b));
main()
`,
      {
        foreign: {
          "/slow": (n) =>
            new Promise((resolve) => {
              settle.push(() => resolve(n));

              if (settle.length === 2) {
                setTimeout(() => {
                  settle[0]();

                  if (apart) {
                    setTimeout(settle[1], 5);
                  } else {
                    settle[1]();
                  }
                }, 5);
              }
            }),
        },
      },
    );

    assert.equal(stdout, "12");
  }
});

test("a program suspended on no handle runs its cancel, reports the deadlock and ends with code 1", async () => {
  const { exitCode, stdout, stderr } = await execute(`
use /std/{Io, print}
use /std/ops/{Monad}
def main() -> /std/Io({}) =>
    let _ = Io/scope((scope) => let _ = Io/defer(scope, print("abandoned"))!; Monad/lift(Io/bind(Io/never(@{}), (_) => print("resumed"))))!;
    print("after");
main()
`);

  assert.deepEqual([exitCode, stdout], [1, "abandoned"]);
  assert.match(stderr, /^deadlock: /);
});

test("a deadlock is reported on no standard error the program closed, and ends with code 1 all the same", async () => {
  for (const [ended, reported] of [
    ["stderr", /^$/],
    ["stdout", /^deadlock: /],
  ]) {
    const { exitCode, stderr } = await execute(`
use /std/{Io, Proc}
def main() -> Io({}) =>
    let _ = Io/Try/run(Io/finish(Proc/${ended}))!;
    Io/never(@{});
main()
`);

    assert.equal(exitCode, 1);
    assert.match(stderr, reported);
  }
});

test("an exit releases the scope it is made in before the run ends with its code", async () => {
  const { exitCode, stdout, stderr, returned } = await execute(`
use /std/{Io, Proc, print}
use /std/ops/{Monad}
def told() -> Io({}) => print("released|");
def main() -> /std/Io({}) =>
    let _ = Io/scope((scope) => let _ = Io/defer(scope, told())!; Monad/lift(Proc/exit(@{}, 7)))!;
    print("after|");
main()
`);

  assert.deepEqual(
    [exitCode, stdout, stderr, returned],
    [7, "released|", "", false],
  );
});

test("a release that exits in a deadlock leaves the deadlock's code and its report", async () => {
  const { exitCode, stdout, stderr } = await execute(`
use /std/{Io, Proc, print}
use /std/ops/{Monad}
def release() -> Io({}) => Io/bind(print("released|"), (_) => Proc/exit(@{}, 4));
def main() -> /std/Io({}) =>
    let _ = Io/scope((scope) => let _ = Io/defer(scope, release())!; Monad/lift(Io/bind(Io/never(@{}), (_) => print("resumed|"))))!;
    print("after|");
main()
`);

  assert.deepEqual([exitCode, stdout], [1, "released|"]);
  assert.match(stderr, /^deadlock: /);
});

test("a release that exits during an exit lets the release before it run, and the first code stands", async () => {
  const { exitCode, stdout } = await execute(`
use /std/{Io, Proc, Str, print}
use /std/ops/{Monad}
def told(name: Str) -> Io({}) => print(Str/concat(name, "|"));
def main() -> /std/Io({}) =>
    let _ = Io/scope((scope) =>
        let _ = Io/defer(scope, told("first"))!;
        let _ = Io/defer(scope, Io/bind(told("second"), (_) => Proc/exit(@{}, 8)))!;
        Monad/lift(Proc/exit(@{}, 7)))!;
    print("after|");
main()
`);

  assert.deepEqual([exitCode, stdout], [7, "second|first|"]);
});

test("a release that waits on nothing in a deadlock lets the release before it run", async () => {
  const { exitCode, stdout, stderr } = await execute(`
use /std/{Io, print}
use /std/ops/{Monad}
def main() -> /std/Io({}) =>
    let _ = Io/scope((scope) =>
        let _ = Io/defer(scope, print("first|"))!;
        let _ = Io/defer(scope, Io/bind(print("second|"), (_) => Io/never(@{})))!;
        Monad/lift(Io/never(@{})))!;
    print("after|");
main()
`);

  assert.deepEqual([exitCode, stdout], [1, "second|first|"]);
  assert.match(stderr, /^deadlock: /);
});

test("a hook's promise answers its row later, and the rest of the program runs while it is pending", async () => {
  // Settled by the rest of the program alone, so a run that held the rest for the promise would never end.
  let settle;
  const { exitCode, stdout } = await execute(
    `
foreign fetch(Nat) -> Nat;
foreign settle() -> {};
use /std/{Io, Nat, print}
use /std/time/{Duration}
def rest() -> Io({}) =>
    let _ = Io/sleep(Duration/of_millis(1))!;
    let _ = print("tick ")!;
    settle();
def main() -> /std/Io({}) =>
    let (n, _) = Io/both(fetch(3), rest())!;
    print(Nat/to_str(n));
main()
`,
    {
      foreign: {
        "/fetch": (n) =>
          new Promise((resolve) => {
            settle = () => resolve(n * 2n);
          }),
        "/settle": () => {
          settle();
        },
      },
    },
  );

  assert.deepEqual([exitCode, stdout], [0, "tick 6"]);
});

const CUT = `
foreign hang(Nat) -> Nat;
use /std/{Io, print}
use /std/time/{Duration}
def main() -> /std/Io({}) =>
    let tick = Io/bind(Io/sleep(Duration/of_millis(30)), (_) => print("tick "));
    let (came, _) = Io/both(Io/timeout(Duration/of_millis(10), hang(1)), tick)!;
    print(match came | some(_) => "came" | none() => "timed out" end);
main()
`;

test("a call cut while its hook's promise is pending aborts the hook's signal, and a rejection ends it", async () => {
  let aborted = false;

  const { exitCode, stdout } = await execute(CUT, {
    foreign: {
      "/hang": (_, signal) =>
        new Promise((_, reject) => {
          signal.addEventListener("abort", () => {
            aborted = true;
            reject(signal.reason);
          });
        }),
    },
  });

  assert.deepEqual([exitCode, stdout, aborted], [0, "tick timed out", true]);
});

// What the hook settles with is outside its row, which nobody reads once the call is cut.
test("a call that is cut ends once its hook's promise settles, however late, and the rest of the program runs meanwhile", async () => {
  let settled = false;

  const { exitCode, stdout } = await execute(CUT, {
    foreign: {
      "/hang": (_, signal) =>
        new Promise((resolve) => {
          signal.addEventListener("abort", () => {
            setTimeout(() => {
              settled = true;
              resolve("no Nat");
            }, 100);
          });
        }),
    },
  });

  assert.deepEqual([exitCode, stdout, settled], [0, "tick timed out", true]);
});

test("a run that traps aborts the signal of a hook whose promise is pending, and of no other", async () => {
  const aborted = [];

  const { exitCode, trap } = await execute(
    `
foreign hang(Nat) -> Nat;
foreign soon(Nat) -> Nat;
foreign boom() -> Nat;
use /std/{Io}
def main() -> /std/Io({}) =>
    let _ = Io/both(hang(1), Io/bind(soon(1), (_) => boom()))!;
    Io/pure(());
main()
`,
    {
      foreign: {
        "/hang": (_, signal) =>
          new Promise(() => {
            signal.addEventListener("abort", () => aborted.push("hang"));
          }),
        "/soon": (n, signal) => {
          signal.addEventListener("abort", () => aborted.push("soon"));

          return Promise.resolve(n);
        },
        "/boom": () => {
          throw new Error("boom");
        },
      },
    },
  );

  assert.equal(exitCode, null);
  assert.equal(
    trap,
    "module failure: /boom: what answers it threw: Error: boom",
  );
  assert.deepEqual(aborted, ["hang"]);
});

const INTERLEAVED = `
use /std/{print, print_err}
def main() -> /std/Io({}) =>
    let _ = print("one ")!;
    let _ = print_err("two ")!;
    print("three");
main()
`;

test("each write reaches its stream's hook in the order the program made it", async () => {
  const heard = [];

  await execute(INTERLEAVED, {
    onStdout: (bytes) => heard.push(["out", text(bytes)]),
    onStderr: (bytes) => heard.push(["err", text(bytes)]),
  });

  assert.deepEqual(heard, [
    ["out", "one "],
    ["err", "two "],
    ["out", "three"],
  ]);
});

test("a stream a hook takes is the hook's, and the run keeps only the streams no hook takes", async () => {
  const heard = [];

  const outcome = await execute(INTERLEAVED, {
    onStdout: (bytes) => heard.push(text(bytes)),
  });

  assert.deepEqual(heard, ["one ", "three"]);
  assert.equal(outcome.stdout, "");
  assert.equal(outcome.stderr, "two ");
});

test("a row the program calls needs a hook, a row it never calls needs none, and a hook needs a row", async () => {
  const used = { "/used": () => 1n };

  assert.equal((await execute(HOOKS, { foreign: used })).stdout, "ran");
  await stopped(
    HOOKS,
    { foreign: {} },
    /^no implementation: the program reaches \/used, and hooks\.foreign gives nothing for it$/,
  );
  await stopped(
    HOOKS,
    { foreign: { ...used, "/other": () => 1n } },
    /^unknown declaration: hooks\.foreign answers \/other, which the program never reaches$/,
  );

  for (const [given, said] of [
    [5, "number 5"],
    [undefined, "undefined"],
  ]) {
    await stopped(
      HOOKS,
      { foreign: { "/used": given } },
      new RegExp(`hooks\\.foreign gives /used ${said}, which is no function`),
    );
  }

  // One the host would answer itself is refused as well.
  await stopped(
    HOOKS,
    { foreign: { ...used, "/std/internal/Handle/handle_write": 5 } },
    /hooks\.foreign gives \/std\/internal\/Handle\/handle_write number 5, which is no function/,
  );

  // The rows are what the import object is built from, so a module importing a row they do not describe is refused by the engine where it is instantiated, naming the import.
  const compiled = compile(HOOKS);
  const { trap } = await run(
    {
      ...compiled,
      foreigns: compiled.foreigns.filter(({ name }) => name !== "/used"),
    },
    { foreign: {} },
  );

  assert.match(trap, /\/used/);
});

test("a deadlock cancellation that suspends finishes its cleanup before reporting", async () => {
  let ticked = false;
  const heard = [];
  const outcome = await execute(
    `
use /std/{Io, print}
use /std/time/{Duration}
use /std/ops/{Monad}
def release() -> Io({}) =>
    let _ = print("closing ")!;
    let _ = Io/sleep(Duration/of_millis(10))!;
    print("closed");
def main() -> Io({}) =>
    let _ = Io/scope((scope) => let _ = Io/defer(scope, release())!; Monad/lift(Io/bind(Io/never(@{}), (_) => print("resumed"))))!;
    print("after");
main()
`,
    {
      onStdout: (bytes) => {
        heard.push(text(bytes));

        if (text(bytes) === "closing ") {
          setTimeout(() => {
            ticked = true;
          }, 0);
        }
      },
    },
  );
  assert.equal(outcome.exitCode, 1);
  assert.equal(outcome.trap, null);
  assert.equal(heard.join(""), "closing closed");
  assert.match(outcome.stderr, /^deadlock: /);
  assert.equal(ticked, true);
});
