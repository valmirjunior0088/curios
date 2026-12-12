# A byte is a structure, and a byte sequence a list of them

**Adopted, and not refined yet.** A byte is a natural below 256 and a byte sequence a list of them, and declared so in Curios, a structure and a `List` of it, two carriers leave the trusted base: `Byte`'s literal and its conversions with their inverse pair and bound, and `Bytes`' literal, its arm of a sequence's case split and every operation of it that mirrors `List`'s. `Byte` and `Bytes` are carriers of Core today, each read by both checkers in a way of its own. The user adopted it on 2026-12-12, out of the question [The trusted base computes, and the library proves](104-the-trusted-base-computes-and-the-library-proves.md) put of `Byte`'s inverse pair, and it is taken after that file, which leaves `Byte` shaped as the structure.

**Its next step is refinement**: each question under *Open* settled, the first by a reading, since nothing has measured what a list that holds its bytes packed, as `Bytes` does, costs a program that walks text.

## What is wrong today

- **Two carriers stand in the trusted base for what Curios could declare.** `Byte` holds a literal and two conversions with `Nat` (`Intrinsic::Byte`, `ByteToNat`, `NatToByte`), whose inverse pair conversion undoes by a rule of its own and whose bound an oracle answers. `Bytes` holds a literal and eleven intrinsics (`curios-core/src/intrinsic.rs`), five of which, `BytesAppend`, `BytesConcat`, `BytesGet`, `BytesLen` and `BytesSlice`, mirror `List`'s, and an arm of its own in the case split a sequence is taken apart by (`Carrier::Bytes`, `curios-core/src/term/shape.rs`). At `293cf6150`, outside test files, `Intrinsic::Bytes` is named on 65 lines of eight crates and `Carrier::Bytes` on 52 of nine.
- **`Byte` alone cannot move.** A `Byte` declared in `/std` while `Bytes` stays a carrier leaves an intrinsic whose element is a type the library declares: its reads and its case split hand back either that type, which the trusted base then names, or a natural with a bound, which is the carrier's bound again under another name.

## Known

- **A list is not packed today.** `Bytes` is a rope whose flat payload is `$bytes`, `array (mut i8)`, and `List` one whose payload is `$elems`, `array (mut <top>)`, a reference to an element (`curios-emit/src/types.rs`). A structure of one relevant field collapses to that field ([A variant collapses when nothing needs to distinguish it](../../design/compilation/a-variant-collapses-when-nothing-needs-to-distinguish-it.md)), so a `List` of a structure over a `Nat` holds an `i31` in a reference slot for each byte.
- **Nothing chooses a payload by the element's type.** Code over `List(T)` is compiled once for every `T`, its types erased, so a function polymorphic in the element cannot be told it holds bytes: a list's payload is chosen at run time or not at all, short of specializing code by type, which no decision holds.
- **The rope tests its shape at every load already**, a leaf, a node or a view ([A rope is entered through its final shapes](../../../curios-emit/README.md#a-rope-is-entered-through-its-final-shapes)), so a packed leaf is one more final shape, and a byte read out of one an `i31` that allocates nothing. A leaf built where erasure knows the element is a byte is built packed, one built by polymorphic code is not, and a flattening of both widens: packing is what every read tolerates, and no invariant of the type.
- **Core has to know the byte by name.** A text literal is a packed `Bytes` scalar in Core, which both checkers compare as one value. As a list of bytes it is held packed still and typed at a list of `Byte`, so the structure is one the compiler names, in `/sys` or through `SyntaxRegistry`, and no name of `/std` alone.
- **The host boundary crosses a `Bytes` as the flat `$bytes`**, and `documentation/language.md` refuses `List(Byte)` in a foreign row because `Bytes` spells it already.
- **What [104](104-the-trusted-base-computes-and-the-library-proves.md) leaves.** It keeps `Byte`'s inverse pair as a constructor view and makes its bound the constructor's proof field, so `/std` is written against `Byte` as against the structure this file declares.
- **Peers.** CPython holds a string in one, two or four bytes a character, chosen by its widest ([PEP 393](https://peps.python.org/pep-0393/)), and V8 an array by an elements kind that widens as it is written ([elements kinds](https://v8.dev/blog/elements-kinds)): a payload chosen by content at run time. OCaml holds an array of floats flat by the same means, and every polymorphic read and write tests for it, a cost its users migrate away from to a `floatarray` type of its own ([LexiFi](https://www.lexifi.com/blog/ocaml/about-unboxed-float-arrays/), [Frisch](https://arxiv.org/abs/1702.02283)). Lean keeps `ByteArray` a type apart from `Array UInt8`, "a much more efficient representation, with no pointer indirections", a conversion between the two taking linear time ([reference](https://lean-lang.org/doc/reference/4.36.0/Basic-Types/Byte-Arrays/)), which is the choice the tree makes today.

## Open

- Whether a list that may hold a packed leaf costs a walk over text, or over a list of anything else, more than a reading tells from its span.
- How a packed leaf is built where the element's type is not known, and what a host call is handed where a list of bytes is not packed.
- Where the structure the compiler names is declared, how a byte's literal and a byte key of a match are spelled over it, and what a foreign row writes for a byte sequence.
- Which of `Bytes`' operations that `List` does not mirror, its equality, its three bitwise operations and `BytesReplicate`, become definitions of `/std` and which an operation of the list.

## Stages

1. **The reading.** A packed leaf added to the list rope in a scratch copy of the tree, below the language: a walk over text and a walk over a list of naturals timed as the tree has them and over the rope that tests one shape more, by the bench's `string_walk_ladder_measurements` and `corpus_measurements` on a quiet machine, the two interleaved. It ends with the open questions put to a design, the cost it read stated beside them, and the stages after it written.

## Verification and retirement

The reading's figures are read into this file as it is refined, each to its record, with the checks and the retirement of the stages it writes.
