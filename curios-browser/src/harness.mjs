// The browser run harness: instantiates a compiled curios program against a JS implementation of the host boundary and drives its entrypoint. Like any embedder, this file spells the wire names itself — the host's method names, the `sys`/`ffi` namespaces, the `func/main` export; the contract is pinned by the Rust test suite and by the Node suite beside this file, `harness.test.mjs`. The codes, the standard streams' tokens and the name the standard library declares each of the host's rows under arrive via `config`, rendered as JSON from curios-abi (see src/configuration.rs), and the `foreign` rows the program reaches arrive with the program, as `compile` described them (see src/rows.rs).
//
// A `Nat` or `Int` crosses as an `i64`, which JavaScript sees as a `BigInt` in both directions: a count arrives as one, and every status, size and time handed back must be one — the status codes in `config` arrive as decimal strings, exact in JSON whatever their size, and are read as `BigInt`s before anything answers with one. A `Bool` and a `Byte`, the exit code among them, cross as plain numbers.
//
// A handle crosses as the reference it is: a standard stream as its number, which the engine makes an i31, and any other as an object, one this harness makes or one a hook answered. Null is no handle, the padding a reply that carries none fills its slot with. Anything else, an object of the program's own among it, is refused wherever a handle is taken.
//
// The browser host is deliberately shallow: stdout/stderr stream to the hooks that take them and accumulate otherwise, stdin is at EOF, the clocks and randomness are real, and everything filesystem/network answers PERMISSION_DENIED. The only handles it makes are what a program suspends on: watches, deadlines, and the replies a hook's promise answers later. An object a hook answered names nothing here: a row the host serves answers NOT_FOUND for it, as a closed one does on every host, and a row it denies answers PERMISSION_DENIED whatever it is handed.
//
// A program that can suspend exports `func/advance` beside its entry, and both answer turns: whether it suspended, what it yielded, the handles it waits on, its cancel and its rest. The run advances turn after turn, awaiting a deadline or a hook's promise between them, so the event loop runs while the program waits.

/** Thrown by the `proc_exit` import to unwind the wasm stack with an exit code. */
export class ExitSignal extends Error {
  constructor(code) {
    super(`exit(${code})`);
    this.code = code;
  }
}

/** Thrown by the `panic` import — the compiler's own refusal, an overflow or a read past the end — to unwind the wasm stack with the sentence the program handed over. Surfaces as the run's `trap`, behind `panic:` exactly as the native runtime says it. */
export class PanicSignal extends Error {
  constructor(message) {
    super(`panic: ${message}`);
  }
}

/** The largest `Nat` and the `Int` range a 64-bit wire integer holds. */
const NAT_MAX = 2n ** 64n - 1n;
const INT_MIN = -(2n ** 63n);
const INT_MAX = 2n ** 63n - 1n;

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

  return typeof value === "object"
    ? "an object"
    : `${typeof value} ${String(value)}`;
};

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
 * - `status`, `stdio`, `deadlock`: the wire code table, the numbers the standard streams are and the report of a program suspended on nothing, from the configuration curios-browser renders;
 * - `rows`: from that configuration too — the name the standard library declares each of the host's rows under, beside the host method that answers it;
 * - `args`: optional, the program's arguments, each a `Uint8Array`, its name first, which a page passes and the playground does not;
 * - `hooks`: optional `{ onStdout?, onStderr?, foreign? }` — `onStdout`/`onStderr` are streaming callbacks, each handed every write to its stream as a `Uint8Array` it owns, which the run then keeps no copy of; `foreign` implements `foreign` declarations, keyed by fully qualified name (e.g. `{ "/frobnicate": fn }`), each held to its row as `checked` states, and answers a row before the host does — at once, or later by a promise, the call suspending while it is pending and the signal the hook was handed aborted where the call is cancelled.
 *
 * Resolves to `{ stdout, stderr, exitCode, trap, returned }`: the output of each stream no hook took, accumulated, the code the program exited with (0 when `main` returns), the trap message if execution failed instead, and whether `main` returned, which an exit, `0` included, a deadlock and a trap do not — what a test program's runner reads a test's records by. What the entry yields is the unit every program yields, which is not read.
 */
export async function run(config) {
  const bridge = (await WebAssembly.instantiate(config.bridge, {})).instance
    .exports;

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
  // The standard streams the program closed: each names nothing after, as a closed handle does on every host.
  const closed = new Set();

  // The objects the hooks answered as handles, held weakly, so that one nothing else holds is let go of.
  const theirs = new WeakSet();

  const isHandle = (value) =>
    standard.has(value) || Made.is(value) || theirs.has(value);

  // A handle the program hands over, refused where it is none: a module this compiler did not emit.
  const handled = (value) => {
    if (!isHandle(value)) {
      throw new Error(`a handle arrived as ${describe(value)}`);
    }

    return value;
  };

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

  // The output streams take every write whole and hand it on as they take it, so nothing is held for a flush. Standard input is not open for writing, as on every host.
  const write = (handle, ref) => {
    const bytes = decodeBytes(ref);

    if (closed.has(handled(handle))) {
      return status.NOT_FOUND;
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

    return status.OK;
  };

  const deniedHandle = () => [status.PERMISSION_DENIED, null];

  const deniedBytes = () => [status.PERMISSION_DENIED, emptyBytes()];

  const deniedList = () => [status.PERMISSION_DENIED, bridge.list_new(0)];

  const denied = () => status.PERMISSION_DENIED;

  // What this host answers of the rows the standard library declares, keyed by the host's method name, which is each declaration's own label.
  const host = {
    // Standard input is at its end, so a read of it answers `EOF` — or, asked for nothing, succeeds with nothing, since a request for nothing only asks whether the handle could be read. The output streams are not open for reading.
    handle_read: (handle, count) => {
      if (closed.has(handled(handle))) {
        return [status.NOT_FOUND, emptyBytes()];
      }

      switch (handle) {
        case STDIN:
          return [count === 0n ? status.OK : status.EOF, emptyBytes()];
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
        if (ready(handled(bridge.list_get(on, i)))) {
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
    // Nothing is held back in the playground — every write is delivered as it is made — so a standard stream's flush has nothing to drain, and no other handle exists here.
    handle_flush: (handle) =>
      standard.has(handled(handle)) && !closed.has(handle)
        ? status.OK
        : status.NOT_FOUND,
    // No stream here has a sending half of its own to end: the standard streams are not sockets, and no other handle exists.
    handle_finish: (handle) => {
      handled(handle);

      return status.NOT_FOUND;
    },
    // Seconds floored and the nanoseconds past them, so a clock before 1970 reads as itself: its seconds below zero, its nanoseconds counting forward.
    clock_wall: () => {
      const millis = Date.now();
      const secs = Math.floor(millis / 1000);

      return [BigInt(secs), BigInt((millis - secs * 1000) * 1_000_000)];
    },
    clock_mono: () => {
      const millis = performance.now();

      // Floor, not round: a fractional millisecond just below 1000 would otherwise round the nanos limb up to exactly 10⁹, which the seconds limb owns.
      return [
        BigInt(Math.floor(millis / 1000)),
        BigInt(Math.floor((millis % 1000) * 1_000_000)),
      ];
    },
    // A deadline at an instant of the clock `clock_mono` reads: one already past is ready at once.
    clock_deadline: (secs, nanos) => {
      const at = Number(secs) * 1000 + Number(nanos) / 1_000_000;

      return new Made({ ready: () => performance.now() >= at, at });
    },
    // Exactly `count` bytes, or a refusal where this host cannot hold that many — never fewer.
    rand_bytes: (count) => {
      const length = BigInt.asUintN(64, count);
      let bytes;

      try {
        bytes = new Uint8Array(Number(length));
      } catch {
        throw new Error(`rand_bytes: this host cannot hold ${length} bytes`);
      }

      // Web Crypto caps one `getRandomValues` at 65536 bytes (a `QuotaExceededError` past it), so a larger request is filled a slice at a time; the native host has no such ceiling, and `rand_bytes` promises none.
      for (let offset = 0; offset < bytes.length; offset += 65536) {
        crypto.getRandomValues(bytes.subarray(offset, offset + 65536));
      }

      return encodeBytes(bytes);
    },
    // The arguments a page passes. The playground has none it could truthfully call a program's, so there the call is refused, as the row's reply lets a host, rather than answered with an empty list a program would read as a fact.
    proc_args: () => {
      if (config.args === undefined) {
        throw new Error(
          "proc_args: the playground runs a program with no arguments",
        );
      }

      const list = bridge.list_new(config.args.length);

      config.args.forEach((arg, i) => {
        bridge.list_set(list, i, encodeBytes(arg));
      });

      return list;
    },
    proc_env: () => [status.NOT_FOUND, emptyBytes()],
    // The playground has no terminal to take, give back or measure, so every tty row is denied as `file_open` is.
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
    dir_list: deniedList,
    dir_create: denied,
    dir_remove: denied,
    proc_cwd: deniedBytes,
    // WASI has no process creation and neither does the playground. A spawn answers the child and its three streams, so its denial pads four handles.
    proc_spawn: () => [status.PERMISSION_DENIED, null, null, null, null],
    // An exit code is a `Byte`, which crosses as a plain number.
    proc_wait: () => [status.PERMISSION_DENIED, 0, 0n],
    proc_kill: denied,
    // The row diverges, so this never returns: the signal unwinds the guest, and a code outside a byte is a module this compiler did not emit.
    proc_exit: (code) => {
      if (!Number.isInteger(code) || code < 0 || code > 255) {
        throw new Error(`proc_exit: ${code} is not a byte`);
      }

      throw new ExitSignal(code);
    },
  };

  // The compiler's own refusal: the sentence handed over is the report.
  const panic = (message) => {
    throw new PanicSignal(new TextDecoder().decode(decodeBytes(message)));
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
    list: bridge.list_len,
  };

  const elements = (kind, ref, get) =>
    Array.from({ length: lengthOf[kind](ref) }, (_, i) => get(ref, i));

  // A `Bool` the program sent: its word is `0` or `1`, and anything else is a module this compiler did not emit.
  const truth = (word, fail) =>
    word === 0 || word === 1 ? word === 1 : fail(`a Bool arrived as ${word}`);

  // What a hook is handed for each type a row spells: a `BigInt` for a `Nat` or an `Int`, a boolean for a `Bool`, a number for a `Byte` or an `Flt`, a `Uint8Array` for a `Bytes`, an array of those for a `List`, and for an `Option` its one value or `null` — each a copy the hook owns. A `Handle` is handed as itself: a standard stream's number, an object a hook answered, as that object, or one this harness made, whose state no hook can read.
  const lifts = {
    Nat: (value) => BigInt.asUintN(64, value),
    Int: (value) => value,
    Bool: truth,
    Byte: (value) => value,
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

  for (const leaf of ["Nat", "Int", "Bool"]) {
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

    value.forEach((item, i) => {
      put(list, i, lower(element, item, `${what}[${i}]`, fail));
    });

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

  // A program's own `foreign` row, implemented by `hook`: the operands decoded into copies the hook owns, then an `AbortSignal` that fires where the call is cancelled, and what it answers held to the row's results and copied in — nothing for a row with none, the one value for a row with one, and an object keyed by exactly the results' labels for a row with several, or a promise of one of those, which answers the row later. A row that does not return is answered by a hook that does not either, which ends the program by throwing. A violation stops the program, naming the row.
  const checked =
    (row, hook) =>
    (...operands) => {
      const fail = (what) => {
        throw new Error(`ffi ${row.name}: ${what}`);
      };

      const controller = new AbortController();
      const answer = hook(
        ...row.params.map((type, i) => lifts[type](operands[i], fail)),
        controller.signal,
      );

      // The guest holds no code for a return from such a row, so a hook that comes back is refused here, by the row's name, and not left to the engine's trap.
      if (row.never) {
        return fail("the hook returned, and the row does not return");
      }

      // Held to the row once it settles, where the call asks again: a value outside the row stops the program there, as one answered at once does here.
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
              `the hook answered ${describe(answer)}, and the row answers nothing`,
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
            `the hook answered ${describe(answer)}, not an object of ${labels.join(", ")}`,
          );
        }

        for (const label of Object.keys(answer)) {
          if (!labels.includes(label)) {
            fail(`the hook answered ${label}, which the row has no result of`);
          }
        }

        return row.results.map(({ label, type }) =>
          label in answer
            ? lower(type, answer[label], label, fail)
            : fail(`the hook answered no ${label}`),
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

  // The reply nothing reads that a call still pending, or dropped, answers.
  const fillers = (row) => {
    const values = row.results.map(({ type }) => filler(type));

    return values.length === 1 ? values[0] : values;
  };

  // File a hook's promise under a handle of its own, ready once the promise settles, and answer the token the call suspends on: that handle, as an `Option(Handle)` holding it crosses. Closing the handle aborts the hook's signal.
  const filed = (pending) => {
    const entry = {
      settled: false,
      ready: () => entry.settled,
      close: () => pending.controller.abort(),
      lowered: pending.lowered,
    };

    entry.done = Promise.resolve(pending.promise)
      .then(
        (value) => {
          entry.outcome = { value };
        },
        (error) => {
          entry.outcome = { error };
        },
      )
      .then(() => {
        entry.settled = true;
      });

    return new Made(entry);
  };

  // Every row that returns carries the lane beside its own operands and results: the token of a call still pending and whether it is dropped coming in, and the token of a call still pending going out. A first call answers at once with no token, or, where a hook answered a promise, with fillers beside the token of the reply it files. A call that asks again with the token answers the reply once the promise has settled — and stops the program, naming the row, where it rejected — and fillers beside the same token until then; a token that names no reply here stops the program. A call that drops its token closes it, which aborts the hook's signal, and answers fillers, as one that drops nothing does.
  const laned =
    (row, answer) =>
    (...operands) => {
      const dropped = operands.pop();
      const pending = operands.pop();
      const handle = pending === null ? null : handled(pending);

      if (dropped === 1) {
        Made.entry(handle)?.close?.();
        Made.forget(handle);

        return withToken(row, fillers(row), null);
      }

      if (handle !== null) {
        const entry = Made.entry(handle);

        if (entry?.done === undefined) {
          throw new Error(
            `ffi ${row.name}: the call asks again with a token that names no reply this host holds`,
          );
        }

        if (!entry.settled) {
          return withToken(row, fillers(row), pending);
        }

        Made.forget(handle);

        if ("error" in entry.outcome) {
          throw new Error(
            `ffi ${row.name}: the hook's promise rejected: ${String(entry.outcome.error)}`,
          );
        }

        return withToken(row, entry.lowered(entry.outcome.value), null);
      }

      const reply = answer(...operands);

      return reply instanceof Pending
        ? withToken(row, fillers(row), filed(reply))
        : withToken(row, reply, null);
    };

  // The `ffi` import object, built from the rows the program reaches, which are every row its module may import: the compiler harvests them from the calls it emits, and an optimizer drops an import but never adds one, so an entry the module does not import is one it never reads. Reading the rows rather than the module's own imports is what runs a page in an engine that cannot reflect a GC module's imports, as JavaScriptCore cannot. A hook answers a row before this host does, as a module answers one before the native host, and is held to the row `compile` described; a row no hook implements is this host's where it answers that name, and otherwise refused before anything runs, as the native link refuses it. Each row that returns is entered through the lane, read off the row's description. A hook naming no row is a hook for a program other than this one.
  const ffiEnv = () => {
    const implemented = hooks.foreign ?? {};
    const rows = new Set(config.compiled.foreigns.map((row) => row.name));

    for (const name of Object.keys(implemented)) {
      if (!rows.has(name)) {
        throw new Error(
          `hooks.foreign implements ${name}, which the program declares no foreign row for`,
        );
      }
    }

    const env = {};

    for (const row of config.compiled.foreigns) {
      const hooked = typeof implemented[row.name] === "function";

      if (!hooked && !answered.has(row.name)) {
        throw new Error(
          `the program calls ffi ${row.name}, and hooks.foreign implements no ${row.name}`,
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

  // Hold out until a handle of `on` is ready: at once where one is, and otherwise until the soonest of its deadlines or the first of its hooks' promises to settle, the things here that become ready with time — asking again after each, since a timeout may fire before the clock `clock_mono` reads has reached its instant. A wait on neither could never end, and is refused.
  const waited = async (on) => {
    while (!on.some(ready)) {
      const entries = on
        .map((handle) => Made.entry(handle))
        .filter((entry) => entry !== undefined);
      const instants = entries
        .map((entry) => entry.at)
        .filter((at) => at !== undefined);
      const replies = entries
        .map((entry) => entry.done)
        .filter((done) => done !== undefined);

      if (instants.length === 0 && replies.length === 0) {
        throw new Error(
          "the program waits on handles nothing in this host can ready",
        );
      }

      // A sleep a reply ends first is cleared, so no browser timer outlives the wait it was set for.
      let timeout;
      const slept =
        instants.length === 0
          ? []
          : [
              new Promise((resolve) => {
                timeout = setTimeout(
                  resolve,
                  Math.max(0, Math.min(...instants) - performance.now()),
                );
              }),
            ];

      await Promise.race([...slept, ...replies]);
      clearTimeout(timeout);
    }
  };

  // Run a cancel to its end, waiting where it suspends — but not where it suspends on no handle in turn, since nothing could wake it either.
  const finished = async (advance, cancel) => {
    let turn = advance(cancel);

    while (turn[0] === 1) {
      const on = waits(turn[2]);

      if (on.length === 0) {
        return;
      }

      await waited(on);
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

    // A program that cannot suspend answers what it yields, the unit, which nothing here reads. One that can is advanced until it yields; where it suspends on no handle, its cancel runs to its end and the deadlock is reported, ending the run as an exit with code 1 would.
    while (advance !== undefined && turn[0] === 1) {
      const on = waits(turn[2]);

      if (on.length === 0) {
        await finished(advance, turn[3]);

        emitted("stderr", new TextEncoder().encode(config.deadlock));

        return { ...result(), exitCode: 1 };
      }

      await waited(on);
      turn = advance(turn[4]);
    }

    return { ...result(), returned: true };
  } catch (error) {
    if (error instanceof ExitSignal) {
      return { ...result(), exitCode: error.code };
    }

    // A panic is a trap that says why: its message is the whole report, where an engine trap is rendered as the engine spells it.
    if (error instanceof PanicSignal) {
      return { ...result(), exitCode: null, trap: error.message };
    }

    return { ...result(), exitCode: null, trap: String(error) };
  }
}
