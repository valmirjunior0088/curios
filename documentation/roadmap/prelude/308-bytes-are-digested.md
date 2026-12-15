# Bytes are digested

**Not refined yet.** This specification reserves the standard digests and checksums of a byte string. It is not an implementation plan. A digest waits on a word decision only if its selected implementation computes its rounds in Curios, and on no encoding, which is [a specification of its own](300-bytes-are-written-as-text.md). It answers a question a program cannot avoid once `/std` hands it HTTP, JSON and files ([`/std` answers the questions a program cannot avoid, where each has one correct answer](../../design/prelude/std-answers-the-questions-a-program-cannot-avoid-where-each-has-one-correct-answer.md)): checking what was downloaded. It is one undertaking, released once its refinement below is settled and a consumer names a digest or a checksum it needs, and it then delivers every one the refinement keeps.

## What is missing

- **`/std` has no digest a peer can check.** `Hash/digest` (`curios-prelude-build/std/Hash.crs`) is eight bytes of three polynomial lanes, for dedup, cache keys and bloom filters, and its own documentation says it is not stable across compiler versions and not adversarially resistant. No SHA-1, SHA-2 or CRC-32 is computed anywhere in `/std`.

## What is known

- **The protocols a program meets over `/std`'s HTTP ask for them.** A WebSocket server answers with the base64 of the SHA-1 of the client's key and a fixed GUID ([RFC 6455 §4.2.2](https://www.rfc-editor.org/rfc/rfc6455#section-4.2.2)), and gzip ([RFC 1952](https://www.rfc-editor.org/rfc/rfc1952)), zip and PNG check what they carry with a CRC-32.
- **The digests are FIPS 180-4's.** SHA-1 and the SHA-2 family ([FIPS 180-4](https://csrc.nist.gov/pubs/fips/180-4/upd1/final)) work in 32- and 64-bit words with additions modulo the word, rotations and shifts.
- **Peers split.** Go ships `crypto/sha256` and `hash/crc32`; Python ships [`hashlib`](https://docs.python.org/3/library/hashlib.html) and `zlib.crc32`; Haskell's `base` and Rust's standard library leave them to packages.

## Refinement

- **The word.** A digest's every step is a 32- or 64-bit operation, past the `2^30` a `Nat` is held unboxed in. For digest rounds implemented in Curios, the question is [arithmetic modulo a word](../arithmetic/301-arithmetic-modulo-a-word.md)'s, settled there.
- **Where they live.** A lowercase namespace of functions over `Bytes`.
- **Which digests.** SHA-256 for integrity, SHA-1 only where a protocol requires it, CRC-32 for the formats that carry one; and whether a digest is computed in Curios or answered by a host row, which every host would then answer.
- **Whole or streamed.** A digest of one `Bytes`, or one fed piece by piece from an `Io/Reader`, so that a large body is digested as it arrives.
- **Comparison.** Whether comparing two digests takes time independent of where they differ, which a message authentication code would need and a checksum does not.

## The delivery

**Every digest and checksum the refinement keeps, at once.** Each takes the interface, whole or streamed, and the implementation, in Curios or by a host row, the refinement chose; only rounds computed in Curios wait on the modular-word decision. Check the standard's vectors and piecewise versus whole-input results where streaming is offered, against an independent reference. For a pure Curios implementation compare folded and executed results; for host rows compare native and browser replies against the same vectors.

## Completion and retirement

The specification retires when `/std` computes every digest and checksum the refinement keeps, their public contracts and tests recorded with the implementation, and no reference to this filename remains.
