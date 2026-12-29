// The browser run harness: instantiates a compiled curios program against a JS implementation of the host boundary and drives its entrypoint. Like any embedder, this file spells the wire names itself — the host's method names, the `sys`/`ffi` namespaces, the `func/main` export; the contract is pinned by the Rust test suite and by the Node suite beside this file, `harness.test.mjs`. The codes, the standard streams' tokens and the name the standard library declares each of the host's rows under arrive via `config`, rendered as JSON from curios-abi (see src/configuration.rs), and the `foreign` rows the program reaches arrive with the program, as `compile` described them (see src/rows.rs).
//
// A `Nat` or `Int` crosses as an `i64`, which JavaScript sees as a `BigInt` in both directions: a count arrives as one, and every status, size and time handed back must be one — the status codes in `config` arrive as decimal strings, exact in JSON whatever their size, and are read as `BigInt`s before anything answers with one. A `Bool` and a `Byte`, the exit code among them, cross as plain numbers.
//
// A handle crosses as the reference it is: a standard stream as its number, which the engine makes an i31, and any other as an object, one this harness makes or one a hook answered. Null is no handle, the padding a reply that carries none fills its slot with. Anything else, an object of the program's own among it, is refused wherever a handle is taken.
//
// The browser host is deliberately shallow: stdout/stderr stream to the hooks that take them and accumulate otherwise, stdin is at EOF, the clocks and randomness are real, and everything filesystem/network answers PERMISSION_DENIED. The only handles it makes are what a program suspends on: watches, deadlines, and the replies a hook's promise answers later. An object a hook answered names nothing here: a row the host serves answers NOT_FOUND for it, as every host answers a handle it did not open, and a row it denies answers PERMISSION_DENIED whatever it is handed.
//
// A program that can suspend exports `func/advance` beside its entry, and both answer turns: whether it suspended, what it yielded, the handles it waits on, its cancel and its rest. The run advances turn after turn, awaiting a deadline or a hook's promise between them, so the event loop runs while the program waits.

/** What this host stops a run with, thrown to unwind the wasm stack: the tag a reader knows the kind of stop by and what there is to say of this one, on one line, exactly as the native runtime says a stop. Surfaces as the run's `trap`. */
export class Stop extends Error {
  constructor(tag, said) {
    super(`${tag}: ${said}`);
  }
}

/** The largest `Nat` and the `Int` range a 64-bit wire integer holds. */
const NAT_MAX = 2n ** 64n - 1n;
const INT_MIN = -(2n ** 63n);
const INT_MAX = 2n ** 63n - 1n;

/** The longest a timer holds, in milliseconds: `setTimeout` keeps its delay in 32 signed bits, and one past them fires at once. */
const TIMER_MAX = 2 ** 31 - 1;

/** The longest a program runs on over waits that end with no timer, in nanoseconds, before the page is given a turn: a frame at sixty a second. */
const TURN_MAX = 16_000_000n;

/** A value as a refusal names it. */
const describe = (value) => {
  if (typeof value === "bigint") {
    return `${value}n`;
  }

  if (value instanceof Uint8Array) {
    return `a Uint8Array of ${value.length}`;
  }

  if (Array.isArray(value)) {
    return `an array of ${value.length}`;
  }

  if (value === null || value === undefined) {
    return String(value);
  }

  switch (typeof value) {
    case "object":
      return "an object";
    case "function":
      return "a function";
    case "string":
      return `a string of length ${value.length}`;
    default:
      return `${typeof value} ${String(value)}`;
  }
};

/** What was thrown, as a stop quotes it: an error or a text as it spells itself, and anything else, which may spell itself as nothing or fail to, as a refusal names it. */
const spelled = (thrown) =>
  thrown instanceof Error || typeof thrown === "string"
    ? String(thrown)
    : describe(thrown);

/** What a run that `error` ended is said to have stopped on: a stop's own line, and what the engine threw as the engine spells it, since no two word one alike and nothing told by an engine's text holds on another. */
const told = (error) =>
  error instanceof Stop ? error.message : spelled(error);

/** A handle this harness makes: a watch, a deadline or a reply to come. Its state is private to this class, which is what tells one from every other object, and an object a hook is handed shows nothing of it. */
class Made {
  #entry;

  constructor(entry) {
    this.#entry = entry;
  }

  /** Whether `value` is one of these, let go of or not. */
  static is(value) {
    return typeof value === "object" && value !== null && #entry in value;
  }

  /** The state of `value`, where it is one of these and has not been let go of. */
  static entry(value) {
    return Made.is(value) ? value.#entry : undefined;
  }

  /** Let go of what `value` names, where it is one of these: it names nothing from here. */
  static forget(value) {
    if (Made.is(value)) {
      value.#entry = undefined;
    }
  }
}

/**
 * Run a compiled program. `config` carries:
 * - `compiled`: what `compile` returned — `program`, the module bytes, and `foreigns`, the program's own `foreign` rows as `{ name, params, results }`, `never: true` in place of `results` for a row that does not return;
 * - `bridge`: the bridge module's bytes, from `bridge_bytes`;
 * - `status`, `stdio`, `deadlock`, `defect`: the wire code table, the numbers the standard streams are, the report of a program suspended on nothing and what closes a stop only a defect of Curios's own brings about, from the configuration curios-browser renders;
 * - `rows`: from that configuration too — the name the standard library declares each of the host's rows under, beside the host method that answers it;
 * - `args`: optional, the program's name and then its arguments, each a `Uint8Array`, which a page passes and the playground does not;
 * - `hooks`: optional `{ onStdout?, onStderr?, foreign? }` — `onStdout`/`onStderr` are streaming callbacks, each handed every write to its stream as a `Uint8Array` it owns, which the run then keeps no copy of; `foreign` implements `foreign` declarations, keyed by fully qualified name (e.g. `{ "/frobnicate": fn }`), each held to its row as `checked` states, and answers a row before the host does — at once, or later by a promise, the call suspending while it is pending and the signal the hook was handed aborted where the call is cut, which is over once the promise has settled, or where the run ends.
 *
 * Resolves to `{ stdout, stderr, exitCode, trap, returned }`: the output of each stream no hook took, accumulated, the code the program exited with (0 when `main` returns), the trap message if execution failed instead, and whether `main` returned, which an exit, `0` included, a deadlock and a trap do not — what a test program's runner reads a test's records by. What the entry yields is the unit every program yields, which is not read.
 */
export async function run(config) {
  const { instance: bridged } = await WebAssembly.instantiate(
    config.bridge,
    {},
  ).catch((refused) => {
    throw new Stop(
      "host failure",
      `the browser refuses the WebAssembly a program is compiled to: ${spelled(refused)}`,
    );
  });
  const bridge = bridged.exports;

  // A run stopped where the program and this host disagree, as no program the compiler writes and the host that runs it do.
  const defect = (said) => {
    throw new Stop("runtime refusal", `${said}; ${config.defect}`);
  };

  // Byte strings cross the boundary through the bridge's memory in one `bytes_load`/`bytes_store` call per string; the memory starts empty and grows here, JS-side, to fit the largest string seen so far.
  const memory = bridge.memory;

  const ensureCapacity = (length) => {
    const missing = length - memory.buffer.byteLength;

    if (missing > 0) {
      memory.grow(Math.ceil(missing / 65536));
    }
  };

  const decodeBytes = (ref) => {
    const length = bridge.bytes_len(ref);
    ensureCapacity(length);
    bridge.bytes_load(ref);

    return new Uint8Array(memory.buffer, 0, length).slice();
  };

  const encodeBytes = (bytes) => {
    ensureCapacity(bytes.length);
    new Uint8Array(memory.buffer).set(bytes);

    return bridge.bytes_store(bytes.length);
  };

  const emptyBytes = () => encodeBytes(new Uint8Array(0));

  // The status codes arrive as decimal strings, which JSON carries exactly, and cross as `BigInt`s, a code being a `Nat`.
  const status = Object.fromEntries(
    Object.entries(config.status).map(([name, code]) => [name, BigInt(code)]),
  );
  const { STDIN, STDOUT, STDERR } = config.stdio;
  const standard = new Set([STDIN, STDOUT, STDERR]);
  // The standard streams the program closed: each answers `CLOSED` after, as a closed handle does on every host.
  const closed = new Set();

  // The objects the hooks answered as handles, held weakly, so that one nothing else holds is let go of.
  const theirs = new WeakSet();

  const isHandle = (value) =>
    standard.has(value) || Made.is(value) || theirs.has(value);

  // A handle the program hands over, refused where it is none: a module this compiler did not emit.
  const handled = (value) =>
    isHandle(value) ? value : defect(`a handle arrived as ${describe(value)}`);

  // A handle is ready unless it is a deadline the clock has not reached: a watch is, since the standard streams always are and nothing else here is a stream, and so is any other handle, which nothing would hold.
  const ready = (handle) => Made.entry(handle)?.ready() ?? true;

  const output = { stdout: [], stderr: [] };

  const hooks = config.hooks ?? {};

  // Each write goes whole to the hook that takes its stream, as bytes nothing else holds, and is kept for the run's result only where no hook takes it: a stream a hook takes is the hook's, so a long run that writes to one keeps nothing of what it wrote.
  const emitted = (stream, bytes) => {
    const hook = stream === "stdout" ? hooks.onStdout : hooks.onStderr;

    if (hook === undefined) {
      output[stream].push(bytes);
    } else {
      hook(bytes);
    }
  };

  // The output streams take every write whole and hand it on as they take it, so nothing is held for a flush, whatever one answers while the program is leaving. Standard input is not open for writing, as on every host.
  const write = (handle, ref) => {
    const bytes = decodeBytes(ref);

    if (closed.has(handled(handle))) {
      return status.CLOSED;
    }

    switch (handle) {
      case STDOUT:
        emitted("stdout", bytes);
        break;
      case STDERR:
        emitted("stderr", bytes);
        break;
      case STDIN:
        return status.EBADF;
      default:
        return status.NOT_FOUND;
    }

    return leaving ? status.WOULD_BLOCK : status.OK;
  };

  const deniedHandle = () => [status.PERMISSION_DENIED, null];

  const deniedBytes = () => [status.PERMISSION_DENIED, emptyBytes()];

  const deniedList = () => [status.PERMISSION_DENIED, bridge.list_new(0)];

  const denied = () => status.PERMISSION_DENIED;

  // The monotonic clock in whole nanoseconds, its one reading here: what `clock_mono` answers, what a deadline is held to and what a wait sleeps by, so none is past an instant another has not reached. Floored, so it never reads ahead of the engine's clock; the milliseconds are whole before they are scaled, so no fraction carries into them.
  const monotonic = () => {
    const millis = performance.now();
    const whole = Math.floor(millis);

    return (
      BigInt(whole) * 1_000_000n +
      BigInt(Math.floor((millis - whole) * 1_000_000))
    );
  };

  // The code the program asked to exit with, the first standing: the run ends with it where the program next waits, past the cancel of what it waits in.
  let exitAsked;
  // Whether the program asked to exit and has not waited since. Until it does no handle is ready, a read finds nothing, not even the end, and a write or a flush answers as one still held, its bytes delivered all the same, so that each branch comes to wait and the exit is carried out.
  let leaving = false;

  // What this host answers of the rows the standard library declares, keyed by the host's method name, which is each declaration's own label.
  const host = {
    // Standard input is at its end, so a read of it answers `EOF` — or, asked for nothing, succeeds with nothing, since a request for nothing only asks whether the handle could be read; while the program is leaving it finds nothing there, not even the end. The output streams are not open for reading.
    handle_read: (handle, count) => {
      if (closed.has(handled(handle))) {
        return [status.CLOSED, emptyBytes()];
      }

      switch (handle) {
        case STDIN:
          if (count === 0n) {
            return [status.OK, emptyBytes()];
          }

          return [leaving ? status.WOULD_BLOCK : status.EOF, emptyBytes()];
        case STDOUT:
        case STDERR:
          return [status.EBADF, emptyBytes()];
        default:
          return [status.NOT_FOUND, emptyBytes()];
      }
    },
    handle_write: write,
    file_open: deniedHandle,
    dns_lookup: deniedList,
    socket_open: deniedHandle,
    socket_connect: denied,
    socket_finish_connect: denied,
    socket_listen: deniedHandle,
    socket_accept: deniedHandle,
    tls_start: denied,
    tls_server_config: deniedHandle,
    tls_start_server: denied,
    // A watch is ready at once, as every handle a watch could name here is.
    handle_watch: (handle) => {
      handled(handle);

      return new Made({ ready: () => true });
    },
    // The positions of the ready handles, in the list's order: a list of `Nat`, each a `BigInt`.
    handle_ready: (on) => {
      const count = bridge.list_len(on);
      const places = [];

      for (let i = 0; i < count; i += 1) {
        const there = ready(handled(bridge.list_get(on, i)));

        if (there && !leaving) {
          places.push(BigInt(i));
        }
      }

      const positions = bridge.longs_new(places.length);

      places.forEach((place, i) => {
        bridge.longs_set(positions, i, place);
      });

      return positions;
    },
    // Closing a standard stream leaves it naming nothing; closing a watch, a deadline or a reply to come forgets it, aborting the hook's signal for the last; closing anything else does nothing, as closing an unknown handle does on every host.
    handle_close: (handle) => {
      if (standard.has(handled(handle))) {
        closed.add(handle);

        return;
      }

      Made.entry(handle)?.close?.();
      Made.forget(handle);
    },
    // Nothing is held back here, every write being delivered as it is made, so a standard stream's flush has nothing to drain, and no other handle names a stream.
    handle_flush: (handle) => {
      if (closed.has(handled(handle))) {
        return status.CLOSED;
      }

      if (!standard.has(handle)) {
        return status.NOT_FOUND;
      }

      return leaving && handle !== STDIN ? status.WOULD_BLOCK : status.OK;
    },
    // An output stream is ended by being closed, every write having been delivered as it was made. Standard input has no sending half to end, and no other handle names a stream.
    handle_finish: (handle) => {
      if (closed.has(handled(handle))) {
        return status.CLOSED;
      }

      if (handle !== STDOUT && handle !== STDERR) {
        return status.NOT_FOUND;
      }

      closed.add(handle);

      return status.OK;
    },
    // Seconds floored and the nanoseconds past them, so a clock before 1970 reads as itself: its seconds below zero, its nanoseconds counting forward.
    clock_wall: () => {
      const millis = Date.now();
      const secs = Math.floor(millis / 1000);

      return [BigInt(secs), BigInt((millis - secs * 1000) * 1_000_000)];
    },
    clock_mono: () => {
      const nanos = monotonic();

      return [nanos / 1_000_000_000n, nanos % 1_000_000_000n];
    },
    // A deadline at an instant of the clock `clock_mono` reads: one already past is ready at once.
    clock_deadline: (secs, nanos) => {
      const at = secs * 1_000_000_000n + BigInt.asUintN(64, nanos);

      return new Made({ ready: () => monotonic() >= at, at });
    },
    // Nothing outside the program asks a page's run to end, so what its scopes have to release is no news here.
    releases_pending: () => {},
    // Sixty-four random bits: a `Nat`, so a `BigInt`.
    rand_word: () => crypto.getRandomValues(new BigUint64Array(1))[0],
    // The name a page runs its program under, and the arguments it passes after it. The playground has none it could truthfully call a program's, so there the call is refused, as the row's reply lets a host, rather than answered with a name and an empty list a program would read as facts; a list that holds no name is refused too.
    proc_args: () => {
      if (config.args === undefined) {
        throw new Stop(
          "host failure",
          "the program asks for its arguments, and the playground runs it with none",
        );
      }

      const [program, ...passed] = config.args;

      if (program === undefined) {
        defect("the program was started under no name");
      }

      const list = bridge.list_new(passed.length);

      passed.forEach((arg, i) => {
        bridge.list_set(list, i, encodeBytes(arg));
      });

      return [encodeBytes(program), list];
    },
    proc_env: () => null,
    // This host has no terminal to take, give back or measure, so every tty row is denied as `file_open` is.
    tty_take: denied,
    tty_give: denied,
    tty_size: () => [status.PERMISSION_DENIED, 0n, 0n],
    // No serial devices either: Web Serial asks the user to pick a port, which no row can do, so opening one is denied as `file_open` is.
    serial_open: deniedHandle,
    serial_control: denied,
    serial_drain: denied,
    serial_list: deniedList,
    // No filesystem either: every filesystem row is denied as `file_open` is, listing a directory among them.
    file_stat: () => [status.PERMISSION_DENIED, 0n, 0n, 0n, 0n],
    file_link_stat: () => [status.PERMISSION_DENIED, 0n, 0n, 0n, 0n],
    file_remove: denied,
    file_rename: denied,
    // No directory is opened, so its handle is null, and the names and the places of the directories among them are none.
    dir_list: () => [
      status.PERMISSION_DENIED,
      null,
      bridge.list_new(0),
      bridge.longs_new(0),
    ],
    dir_create: denied,
    // A denial is of the path handed over, and so of no entry beneath it, which is null.
    dir_remove: () => [status.PERMISSION_DENIED, null],
    proc_cwd: deniedBytes,
    // No process creation either. A spawn answers the child and its three streams, so its denial pads a handle and three options, each null.
    proc_spawn: () => [status.PERMISSION_DENIED, null, null, null, null],
    // An exit code is a `Byte`, which crosses as a plain number.
    proc_wait: () => [status.PERMISSION_DENIED, 0, 0n],
    proc_kill: denied,
    // The call returns: the run keeps the code, and a code outside a byte is a module this compiler did not emit.
    proc_exit: (code) => {
      if (!Number.isInteger(code) || code < 0 || code > 255) {
        defect(`an exit was asked with ${code}, which is no byte`);
      }

      exitAsked ??= code;
      leaving = true;
    },
  };

  // The compiler's own refusal: the sentence handed over is the report.
  const panic = (message) => {
    throw new Stop("panic", new TextDecoder().decode(decodeBytes(message)));
  };

  // The host's answers under the names a program imports them by.
  const answered = new Map(
    Object.entries(config.rows).map(([declared, method]) => [
      declared,
      host[method],
    ]),
  );

  const lengthOf = {
    longs: bridge.longs_len,
    words: bridge.words_len,
    floats: bridge.floats_len,
    list: bridge.list_len,
  };

  const elements = (kind, ref, get) =>
    Array.from({ length: lengthOf[kind](ref) }, (_, i) => get(ref, i));

  // A `Bool` the program sent: its word is `0` or `1`, and anything else is a module this compiler did not emit.
  const truth = (word, fail) =>
    word === 0 || word === 1 ? word === 1 : fail(`a Bool arrived as ${word}`);

  // A `Byte` the program sent: its word is from `0` to `255`, and anything else is a module this compiler did not emit.
  const octet = (word, fail) =>
    word >= 0 && word <= 255 ? word : fail(`a Byte arrived as ${word}`);

  // What a hook is handed for each type a row spells: a `BigInt` for a `Nat` or an `Int`, a boolean for a `Bool`, a number for a `Byte` or an `Flt`, a `Uint8Array` for a `Bytes`, an array of those for a `List`, and for an `Option` its one value or `null` — each a copy the hook owns. A `Handle` is handed as itself: a standard stream's number, an object a hook answered, as that object, or one this harness made, whose state no hook can read.
  const lifts = {
    Nat: (value) => BigInt.asUintN(64, value),
    Int: (value) => value,
    Bool: truth,
    Byte: octet,
    Flt: (value) => value,
    Bytes: decodeBytes,
    Handle: (value, fail) =>
      isHandle(value) ? value : fail(`a Handle arrived as ${describe(value)}`),
    "List(Nat)": (ref) =>
      elements("longs", ref, bridge.longs_get).map((value) =>
        BigInt.asUintN(64, value),
      ),
    "List(Int)": (ref) => elements("longs", ref, bridge.longs_get),
    "List(Bool)": (ref, fail) =>
      elements("words", ref, bridge.words_get).map((word) => truth(word, fail)),
    "List(Flt)": (ref) => elements("floats", ref, bridge.floats_get),
    "List(Bytes)": (ref) =>
      elements("list", ref, bridge.list_get).map(decodeBytes),
    "List(Handle)": (ref, fail) =>
      elements("list", ref, bridge.list_get).map((value) =>
        lifts.Handle(value, fail),
      ),
  };

  // An option of a reference crosses as that reference, and one of a scalar, which has no null, rides its element's list, holding the one value `some` holds. Either is null where it holds none, which a standard stream's number, 0 among them, is not.
  const references = new Set(["Bytes", "Handle"]);

  for (const leaf of references) {
    lifts[`Option(${leaf})`] = (ref, fail) =>
      ref === null ? null : lifts[leaf](ref, fail);
  }

  for (const leaf of ["Nat", "Int", "Bool", "Flt"]) {
    lifts[`Option(${leaf})`] = (ref, fail) => {
      if (ref === null) {
        return null;
      }

      const values = lifts[`List(${leaf})`](ref, fail);

      return values.length === 1
        ? values[0]
        : fail(`an Option arrived holding ${values.length} values`);
    };
  }

  // What a hook must answer for each type a row spells, the same JavaScript type it is handed, and what crosses back for it: the value checked strictly — a value of another JavaScript type is refused rather than converted, since a conversion would hide the disagreement — and every buffer copied in. A `Handle` is answered as a standard stream's number or as any object but a `Uint8Array`, which crosses as itself and is known from then on by `theirs`.
  const scalar = {
    Nat: [
      (value) => typeof value === "bigint" && value >= 0n && value <= NAT_MAX,
      (value) => BigInt.asIntN(64, value),
      "a BigInt from 0n to 2⁶⁴ - 1",
    ],
    Int: [
      (value) =>
        typeof value === "bigint" && value >= INT_MIN && value <= INT_MAX,
      (value) => value,
      "a BigInt from -2⁶³ to 2⁶³ - 1",
    ],
    Bool: [
      (value) => typeof value === "boolean",
      (value) => (value ? 1 : 0),
      "a boolean",
    ],
    Byte: [
      (value) => Number.isInteger(value) && value >= 0 && value <= 255,
      (value) => value,
      "an integer from 0 to 255",
    ],
    Flt: [(value) => typeof value === "number", (value) => value, "a number"],
    Bytes: [
      (value) => value instanceof Uint8Array,
      encodeBytes,
      "a Uint8Array",
    ],
    Handle: [
      (value) =>
        standard.has(value) ||
        (typeof value === "object" &&
          value !== null &&
          !(value instanceof Uint8Array)),
      (value) => {
        if (!isHandle(value)) {
          theirs.add(value);
        }

        return value;
      },
      "0, 1 or 2 or an object other than a Uint8Array",
    ],
  };

  const lists = {
    Nat: [bridge.longs_new, bridge.longs_set],
    Int: [bridge.longs_new, bridge.longs_set],
    Bool: [bridge.words_new, bridge.words_set],
    Flt: [bridge.floats_new, bridge.floats_set],
    Bytes: [bridge.list_new, bridge.list_set],
    Handle: [bridge.list_new, bridge.list_set],
  };

  const lower = (type, value, what, fail) => {
    const optional = /^Option\((\w+)\)$/.exec(type)?.[1];

    if (optional !== undefined) {
      if (value === null) {
        return null;
      }

      return references.has(optional)
        ? lower(optional, value, what, fail)
        : lower(`List(${optional})`, [value], what, fail);
    }

    const element = /^List\((\w+)\)$/.exec(type)?.[1];

    if (element === undefined) {
      const [holds, crossed, expected] = scalar[type];

      return holds(value)
        ? crossed(value)
        : fail(`${what} is ${describe(value)}, not ${expected}`);
    }

    if (!Array.isArray(value)) {
      return fail(`${what} is ${describe(value)}, not an array`);
    }

    const [make, put] = lists[element];
    const list = make(value.length);

    // By every index, a hole among them, which is no element and is refused as one: `forEach` would pass it over and leave a zero.
    for (const [i, item] of value.entries()) {
      put(list, i, lower(element, item, `${what}[${i}]`, fail));
    }

    return list;
  };

  // What a hook's promise answers later: the promise, the controller of the signal the hook was handed, and how what it settles with is held to its row.
  class Pending {
    constructor(promise, controller, lowered) {
      this.promise = promise;
      this.controller = controller;
      this.lowered = lowered;
    }
  }

  // What stops a call of `row` that hands over no value of the row's types: a module this compiler did not emit.
  const mishanded = (row) => (what) => defect(`${row.name}: ${what}`);

  // What stops a call of `row` answered with anything but its results.
  const misanswered = (row) => (what) => {
    throw new Stop("invalid answer", `${row.name}: ${what}`);
  };

  // What stops a call of `row` whose answer never came, `ended` saying how: what answers it threw `thrown`, or its promise rejected with it.
  const failed = (row, ended, thrown) =>
    new Stop(
      "module failure",
      `${row.name}: what answers it ${ended}: ${spelled(thrown)}`,
    );

  // A program's own `foreign` row, implemented by `hook`: the operands decoded into copies the hook owns, then an `AbortSignal` that fires where the call is cut or the run ends with it pending, and what it answers held to the row's results and copied in — nothing for a row with none, the one value for a row with one, and an object keyed by exactly the results' labels for a row with several, or a promise of one of those, which answers the row later. A row that does not return is answered by a hook that does not either, which ends the program by throwing. A violation stops the program, naming the row.
  const checked =
    (row, hook) =>
    (...operands) => {
      const fail = misanswered(row);

      const controller = new AbortController();
      const handed = row.params.map((type, i) =>
        lifts[type](operands[i], mishanded(row)),
      );
      let answer;

      try {
        answer = hook(...handed, controller.signal);
      } catch (thrown) {
        throw failed(row, "threw", thrown);
      }

      // The guest holds no code for a return from such a row, so a hook that comes back is refused here, by the row's name, and not left to the engine's trap.
      if (row.never) {
        return fail("what answers it returned, and the row does not return");
      }

      // Held to the row and copied in where it settles, since the hook may change its buffer before the call asks again. A value outside the row stops the program where the call asks again, as one answered at once does here.
      if (typeof answer?.then === "function") {
        return new Pending(answer, controller, (value) =>
          lowered(row, value, fail),
        );
      }

      return lowered(row, answer, fail);
    };

  // What a hook answered, held to its row's results and copied in.
  const lowered = (row, answer, fail) => {
    switch (row.results.length) {
      case 0:
        return answer === undefined
          ? undefined
          : fail(
              `the answer is ${describe(answer)}, and the row answers nothing`,
            );
      case 1:
        return lower(row.results[0].type, answer, "the result", fail);
      default: {
        const labels = row.results.map(({ label }) => label);

        if (
          typeof answer !== "object" ||
          answer === null ||
          Array.isArray(answer) ||
          answer instanceof Uint8Array
        ) {
          return fail(
            `the answer is ${describe(answer)}, not an object of ${labels.join(", ")}`,
          );
        }

        for (const label of Object.keys(answer)) {
          if (!labels.includes(label)) {
            fail(`the answer holds ${label}, which the row has no result of`);
          }
        }

        return row.results.map(({ label, type }) =>
          label in answer
            ? lower(type, answer[label], label, fail)
            : fail(`the answer holds no ${label}`),
        );
      }
    }
  };

  // A value of `type` standing where nothing reads it: a zero for a scalar, an empty payload for a reference, and null for a handle or an option.
  const filler = (type) => {
    const element = /^List\((\w+)\)$/.exec(type)?.[1];

    if (element !== undefined) {
      return lists[element][0](0);
    }

    if (type.startsWith("Option(")) {
      return null;
    }

    switch (type) {
      case "Nat":
      case "Int":
        return 0n;
      case "Bool":
      case "Byte":
      case "Flt":
        return 0;
      case "Handle":
        return null;
      default:
        return emptyBytes();
    }
  };

  // A row's reply with the lane's token beside it, as its import answers: the token alone for a row with no result, and after its results otherwise.
  const withToken = (row, reply, token) => {
    switch (row.results.length) {
      case 0:
        return token;
      case 1:
        return [reply, token];
      default:
        return [...reply, token];
    }
  };

  // The reply nothing reads that a call still pending, or cut, answers.
  const fillers = (row) => {
    const values = row.results.map(({ type }) => filler(type));

    return values.length === 1 ? values[0] : values;
  };

  // What ends the sleep of the wait in force, where one is.
  let wake;

  // When a timer of this run last fired, which is a turn the page had: the clock's origin where none has.
  let turned = 0n;

  // The controllers of the hooks' promises still pending. A trap ends the run with no cancel, so what is left here is aborted where the run ends, as a host drops with its store what it was still waiting on.
  const awaited = new Set();

  // File a hook's promise under a handle of its own, ready once the promise settles, and answer the token the call suspends on: that handle, as an `Option(Handle)` holding it crosses. The promise is attached to here and nowhere else, so one pending through any number of waits holds nothing of them: settling, it says so in its entry, which the next wait reads, and wakes the wait in force. A cut aborts the hook's signal and is over once the promise has settled, however it does: whatever can be aborted says so by rejecting its promise (https://dom.spec.whatwg.org/#abortcontroller-api-integration), and nobody reads what a call that was cut came to.
  const file = (pending) => {
    awaited.add(pending.controller);

    const entry = {
      settled: false,
      cut: false,
      ready: () => entry.settled,
      abort: () => {
        entry.cut = true;
        pending.controller.abort();
      },
    };

    Promise.resolve(pending.promise)
      .then(
        (value) => {
          try {
            entry.outcome = { reply: pending.lowered(value) };
          } catch (refused) {
            entry.outcome = { refused };
          }
        },
        (rejected) => {
          entry.outcome = { rejected };
        },
      )
      .then(() => {
        awaited.delete(pending.controller);
        entry.settled = true;
        wake?.();
      });

    return new Made(entry);
  };

  // Every row that returns carries the lane beside its own operands and results: the token of a call still pending and whether it is cut coming in, and the token of a call still pending going out. A first call answers at once with no token, or, where a hook answered a promise, with fillers beside the token of the reply it files. A call that asks again with the token answers the reply once the promise has settled — and stops the program, naming the row, where it rejected or settled with what is outside the row — and fillers beside the same token until then; a token that names no reply here stops the program. A call that is cut aborts the hook's signal and answers fillers beside its token too, until the promise has settled, and beside none once it has, which is how it answers from then on, however it is asked; so does one cut with no token, or with one that names nothing here.
  const laned =
    (row, answer) =>
    (...operands) => {
      const cut = truth(operands.pop(), mishanded(row));
      const pending = operands.pop();
      const handle = pending === null ? null : handled(pending);
      const entry = handle === null ? undefined : Made.entry(handle);
      const filed = entry?.settled !== undefined;

      if (cut) {
        if (!filed) {
          return withToken(row, fillers(row), null);
        }

        entry.abort();
      }

      if (handle !== null) {
        if (!filed) {
          defect(
            `${row.name}: the call asks again with a token that names no reply this host holds`,
          );
        }

        if (!entry.settled) {
          return withToken(row, fillers(row), pending);
        }

        Made.forget(handle);

        if (entry.cut) {
          return withToken(row, fillers(row), null);
        }

        if ("rejected" in entry.outcome) {
          throw failed(row, "rejected", entry.outcome.rejected);
        }

        if ("refused" in entry.outcome) {
          throw entry.outcome.refused;
        }

        return withToken(row, entry.outcome.reply, null);
      }

      const reply = answer(...operands);

      return reply instanceof Pending
        ? withToken(row, fillers(row), file(reply))
        : withToken(row, reply, null);
    };

  // The `ffi` import object, built from the rows the program reaches, which are every row its module may import: the compiler harvests them from the calls it emits, and an optimizer drops an import but never adds one, so an entry the module does not import is one it never reads. Reading the rows rather than the module's own imports is what runs a page in an engine that cannot reflect a GC module's imports, as JavaScriptCore cannot. A hook answers a row before this host does, as a module answers one before the native host, and is held to the row `compile` described; a row no hook implements is this host's where it answers that name, and otherwise refused before anything runs, as the native link refuses it. Each row that returns is entered through the lane, read off the row's description. A hook naming no row is a hook for a program other than this one, and one that is no function answers nothing: passed over, it would leave the row to this host without a word, or be called missing where it was given.
  const ffiEnv = () => {
    const implemented = hooks.foreign ?? {};
    const rows = new Set(config.compiled.foreigns.map((row) => row.name));

    for (const [name, hook] of Object.entries(implemented)) {
      if (!rows.has(name)) {
        throw new Stop(
          "unknown declaration",
          `hooks.foreign answers ${name}, which the program never reaches`,
        );
      }

      if (typeof hook !== "function") {
        throw new Stop(
          "no implementation",
          `hooks.foreign gives ${name} ${describe(hook)}, which is no function`,
        );
      }
    }

    const env = {};

    for (const row of config.compiled.foreigns) {
      const hooked = typeof implemented[row.name] === "function";

      if (!hooked && !answered.has(row.name)) {
        throw new Stop(
          "no implementation",
          `the program reaches ${row.name}, and hooks.foreign gives nothing for it`,
        );
      }

      const answer = hooked
        ? checked(row, implemented[row.name])
        : answered.get(row.name);

      env[row.name] = row.never ? answer : laned(row, answer);
    }

    return env;
  };

  const concat = (chunks) => {
    const bytes = new Uint8Array(
      chunks.reduce((length, chunk) => length + chunk.length, 0),
    );

    let offset = 0;

    for (const chunk of chunks) {
      bytes.set(chunk, offset);
      offset += chunk.length;
    }

    return bytes;
  };

  // The handles a turn waits on.
  const waits = (list) =>
    Array.from({ length: bridge.list_len(list) }, (_, i) =>
      handled(bridge.list_get(list, i)),
    );

  // Hold out until a handle of `on` is ready, and give the page a turn where it has had none for `TURN_MAX`, since a wait already over, or ended by a promise that settled at once, runs on with no task between. Ready is at once where a handle is, and otherwise at the soonest of its deadlines or at the first of its hooks' promises to settle, the things here that become ready with time — asking again after each, since a timer may fire before the clock has reached the instant, holds less than a long sleep asks, and is ended by a reply this wait is not on. A wait on neither could never end, and is refused.
  const waited = async (on) => {
    leaving = false;

    while (!on.some(ready)) {
      const entries = on
        .map((handle) => Made.entry(handle))
        .filter((entry) => entry !== undefined);
      const instants = entries
        .map((entry) => entry.at)
        .filter((at) => at !== undefined);

      if (
        instants.length === 0 &&
        entries.every((entry) => entry.settled === undefined)
      ) {
        defect("the program waits on handles nothing in this host can ready");
      }

      // Nothing runs between the look above and `wake` standing, so no reply settles unseen. A sleep a reply ends first is cleared, so no browser timer outlives the wait it was set for.
      let timeout;

      await new Promise((resolve) => {
        wake = resolve;

        if (instants.length > 0) {
          const [soonest] = instants.sort((a, b) => Number(a - b));
          const left = Number(soonest - monotonic()) / 1_000_000;

          timeout = setTimeout(
            () => {
              turned = monotonic();
              resolve();
            },
            Math.min(Math.max(0, left), TIMER_MAX),
          );
        }
      });
      wake = undefined;
      clearTimeout(timeout);
    }

    if (monotonic() - turned >= TURN_MAX) {
      await new Promise((resolve) => {
        setTimeout(resolve, 0);
      });
      turned = monotonic();
    }
  };

  // Run a cancel to its end, waiting where it suspends. Where it suspends on no handle in turn — a release that exits, or waits on nothing — nothing could wake it, and going on from it though nothing moved says so to what waits there, which is dropped: its own cancel runs, and so do the releases deferred before it.
  const finished = async (advance, cancel) => {
    let turn = advance(cancel);

    while (turn[0] === 1) {
      const on = waits(turn[2]);

      if (on.length !== 0) {
        await waited(on);
      }
      turn = advance(turn[4]);
    }
  };

  const result = () => ({
    stdout: concat(output.stdout),
    stderr: concat(output.stderr),
    exitCode: 0,
    trap: null,
    returned: false,
  });

  try {
    const module = await WebAssembly.compile(config.compiled.program);
    const instance = await WebAssembly.instantiate(module, {
      sys: { panic },
      ffi: ffiEnv(),
    });

    const advance = instance.exports["func/advance"];
    let turn = instance.exports["func/main"]();

    // A program that cannot suspend answers what it yields, the unit, which nothing here reads. One that can is advanced until it yields. Where it suspends with an exit asked, or on no handle, which is a deadlock and asks an exit with code 1 of its own, its cancel runs to its end and the run ends with the code asked, the deadlock reported.
    while (advance !== undefined && turn[0] === 1) {
      const on = waits(turn[2]);

      if (on.length === 0 || exitAsked !== undefined) {
        const deadlocked = exitAsked === undefined;
        exitAsked ??= 1;

        await finished(advance, turn[3]);

        // A standard error the program closed names nothing, so the report is written nowhere, as on every host.
        if (deadlocked && !closed.has(STDERR)) {
          emitted("stderr", new TextEncoder().encode(config.deadlock));
        }

        return { ...result(), exitCode: exitAsked };
      }

      await waited(on);
      turn = advance(turn[4]);
    }

    return exitAsked === undefined
      ? { ...result(), returned: true }
      : { ...result(), exitCode: exitAsked };
  } catch (error) {
    return { ...result(), exitCode: null, trap: told(error) };
  } finally {
    for (const controller of awaited) {
      controller.abort();
    }
  }
}
