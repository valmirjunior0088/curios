// The runner's pure pieces under Node's own test runner: which window messages it admits, what it sends over the run's socket for a write and for an outcome, and when its page follows what is appended. The loop over iframes runs under a document alone, which the end-to-end cases of `curios/tests/process/serve.rs` play the part of from the server's side, and a browser from the page's.

import { test } from "node:test";
import assert from "node:assert/strict";
import {
  NEVER_STARTED,
  PIECE,
  admitted,
  decoded,
  encoded,
  following,
  pieces,
  posted,
  wrote,
} from "./runner.mjs";

test("a message is admitted from the opened iframe's window at the runner's own origin alone", () => {
  const window = {};
  const iframe = { contentWindow: window };
  const origin = "http://127.0.0.1:8000";

  assert.equal(admitted({ source: window, origin }, iframe, origin), true);
  assert.equal(admitted({ source: {}, origin }, iframe, origin), false);
  assert.equal(
    admitted(
      { source: window, origin: "http://localhost:8000" },
      iframe,
      origin,
    ),
    false,
  );
});

test("a write is sent as it was made, in base64, and an outcome as the page posted it", () => {
  const bytes = new TextEncoder().encode("├─ /app/t; passed in 0.0s\n");
  const written = JSON.parse(wrote("stderr", bytes));

  assert.deepEqual(written, {
    wrote: {
      stream: "stderr",
      bytes: "4pSc4pSAIC9hcHAvdDsgcGFzc2VkIGluIDAuMHMK",
    },
  });
  assert.deepEqual(decoded(written.wrote.bytes), bytes);
  assert.deepEqual(
    JSON.parse(
      posted({
        exitCode: 0,
        trap: null,
        records: [
          new TextEncoder().encode("hi"),
          new TextEncoder().encode("yo"),
        ],
      }),
    ),
    { outcome: { exitCode: 0, trap: null, records: ["aGk=", "eW8="] } },
  );
  assert.deepEqual(
    JSON.parse(posted({ exitCode: 7, trap: null, records: null })),
    { outcome: { exitCode: 7, trap: null, records: null } },
  );
  assert.deepEqual(
    decoded(encoded(new Uint8Array([0, 255, 128]))),
    new Uint8Array([0, 255, 128]),
  );
});

test("a write is sent in pieces that make it up, in order, and a short one whole", () => {
  const bytes = Uint8Array.from(
    { length: 2 * PIECE + 3 },
    (_, index) => index % 251,
  );
  const sent = pieces(bytes);

  assert.deepEqual(
    sent.map((piece) => piece.length),
    [PIECE, PIECE, 3],
  );
  assert.deepEqual(new Uint8Array(Buffer.concat(sent)), bytes);
  assert.deepEqual(pieces(bytes.subarray(0, 3)), [bytes.subarray(0, 3)]);
  assert.deepEqual(pieces(new Uint8Array()), []);
});

test("the page follows what is appended while its reader stands at its end, and stays where they scrolled back to", () => {
  assert.equal(following(0, 600, 600), true);
  assert.equal(following(1400, 600, 2000), true);
  assert.equal(following(1390, 600, 2000), true);
  assert.equal(following(900, 600, 2000), false);
});

test("a page whose loader never started is reported trapped, naming the loader", () => {
  assert.equal(NEVER_STARTED.records, null);
  assert.equal(NEVER_STARTED.exitCode, null);
  assert.match(
    NEVER_STARTED.trap,
    /^host failure: the page never started its loader, index\.js;/,
  );
});
