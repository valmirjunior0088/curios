# Bytes are written as text

**Not refined yet.** This specification reserves the binary-to-text encodings of RFC 4648 over `Bytes`. It is not an implementation plan. An encoding needs no modular-word capability and no digest, which is [a specification of its own](308-bytes-are-digested.md). It answers a question a program cannot avoid once `/std` hands it HTTP, JSON and files ([`/std` answers the questions a program cannot avoid, where each has one correct answer](../../design/prelude/std-answers-the-questions-a-program-cannot-avoid-where-each-has-one-correct-answer.md)): sending Basic credentials, carrying bytes in JSON. It is one undertaking, released once its refinement below is settled and a consumer names an encoding it needs, and it then delivers every encoding the refinement keeps.

## What is missing

- **`Bytes` has no text encoding.** `/std` writes one hexadecimal digit at a time (`Char/of_hex_digit`) and reads one with `Char/try_to_hex_digit`, which `Json/decode`, `Html/parse`, `Toml`'s escapes and integers, `Flt/grammar`'s `hex_value` over a run of digits and `http/Url`'s percent-decoding call. `Uuid` reads and writes its sixteen bytes in hexadecimal by functions of its own (`try_of_digits`, `Byte/to_hex_str`), `Show(Bytes)` writes any byte string as lowercase hexadecimal, two digits a byte, and nothing reads one back, or writes or reads one as base32 or base64.

## What is known

- **The encodings are one standard.** [RFC 4648](https://www.rfc-editor.org/rfc/rfc4648) defines base16, base32, base32hex, base64 and the URL- and filename-safe base64url alphabet, and in §3.5 the canonical form a strict decoder holds an encoding to.
- **The protocols a program meets over `/std`'s HTTP ask for them.** HTTP's Basic scheme sends `user:password` in base64 ([RFC 7617](https://www.rfc-editor.org/rfc/rfc7617)); a WebSocket server answers with the base64 of the SHA-1 of the client's key and a fixed GUID ([RFC 6455 §4.2.2](https://www.rfc-editor.org/rfc/rfc6455#section-4.2.2)); a `data:` URL carries base64 ([RFC 2397](https://www.rfc-editor.org/rfc/rfc2397)); and a JSON Web Signature writes its parts in base64url ([RFC 7515](https://www.rfc-editor.org/rfc/rfc7515)).
- **Peers split.** Go ships [`encoding/base64`](https://pkg.go.dev/encoding/base64) and `encoding/hex`; Python ships [`base64`](https://docs.python.org/3/library/base64.html); Haskell's `base` and Rust's standard library leave them to packages.

## Refinement

- **Where they live.** A lowercase namespace of functions over `Bytes`, reading a digit through `Char/try_to_hex_digit`.
- **Which encodings.** The alphabets the namespace offers, base16, base64 and base64url among RFC 4648's, kept to those a program meets.
- **Decoding.** What a decoder refuses — padding, alphabet, the non-canonical encodings RFC 4648 §3.5 names — and whether it answers an `Option` or a refusal with its position.

## The delivery

**Every encoding the refinement keeps, at once.** One encoder over a group width writes each alphabet, and one decoder reads it to the canonical-decoding contract RFC 4648 §3.5 states, each tested against RFC 4648's vectors, round trips and malformed inputs, folded and executed. No digest, checksum or word representation is a prerequisite.

## Completion and retirement

The specification retires when `Bytes` reads and writes every encoding the refinement keeps, its public contracts and tests recorded with the implementation, and no reference to this filename remains.
