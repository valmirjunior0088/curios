# curios-archive

Zero-copy archiving for the workspace: the crate that wraps rkyv ([A dependency is stated once and taken where it is needed](../documentation/design/a-dependency-is-stated-once-and-taken-where-it-is-needed.md)), the `archived` attribute every stored type carries, the `Proxy`/`Via` adapter for a type rkyv cannot archive directly, and the four entry points — `to_bytes`, `from_bytes`, `access`, `deserialize` — with the error type fixed. rkyv is reached through this crate's re-export alone, by `curios-archive-derive`'s expansion and by nothing else, so no manifest but this crate's takes it, and no caller names it: a path stored as its text takes `PathText`. How to annotate a type and what each entry point returns belong to the crate rustdoc; the macro's own decisions are `curios-archive-derive/README.md`'s.

## Design

### Every build archives

**Decision.** Archiving is no Cargo feature. rkyv is an ordinary dependency of this crate, `#[archived]` derives in every build, and a crate whose types are stored says so by depending on this one.

**Rationale.** The compiler, the launcher and the browser bundle each read an archive, so a build without one is a configuration no product is and no check compiles: what only it compiles goes stale unseen, and a package built alone reaches it through a dev-dependency that names no feature. With one configuration, what a focused check compiles is what ships. Products are told apart by crate boundaries, never by features.

**Rejected.** An `archive` feature on each crate that stores a type, gating the derive's expansion and every function that reads or writes stored bytes: it keeps a second body beside each read that restores, for a build nothing runs. A check that builds the workspace with archiving off, which holds that build to compile and nothing to need it.

### A type rkyv cannot archive is described by a stand-in, once

**Decision.** `Proxy<Value>` states one conversion — this value converts to an archivable one, and back — and `Via<P>` supplies the three rkyv adapter impls (`ArchiveWith`, `SerializeWith`, `DeserializeWith`) from it. A bignum is its little-endian bytes, a hash map its sorted entries, and an interned path or spelling the segments or text the process table already holds. A path held by value is its text, `PathText`, in the bytes rkyv's own adapter writes for one: a path that is no text has no stand-in, so writing one is refused, which a stand-in's conversion, which cannot fail, has no way to say.

**Rationale.** A hand-written field adapter is that three-impl shape around one idea; written once here, a crate declaring a proxy names no rkyv trait. The stand-in is handed over borrowed rather than by value because the fixed prelude holds on the order of a hundred thousand qualifier occurrences over a couple of thousand distinct paths, and a by-value signature would clone once per occurrence on the way out.

### A value interned by its spelling is read where the spelling lies

**Decision.** `Spelled<Value>` states how a value spelled by a sequence of strings is archived as them and read back from them, and `BySpelling<P>` supplies the three rkyv adapter impls; `SpelledText` and `ByText` do the same for one string. Reading hands the implementor the archived strings where they lie (`Segments`), never strings of their own.

**Rationale.** A path or a spelling is interned once per process, and an archive names the same few thousand of them a hundred thousand times. Read through a `Proxy`, each occurrence is deserialized as strings of its own and then looked up and dropped: an allocation for the path and for each segment, every time. Read where it lies, an occurrence of a name the process holds is a lookup, and the archived form is unchanged.

**Rejected.** Archiving a path as a shared pointer, written once for an archive and restored through its pool: it moves the archived form of every unit, and a blob of its own bytes is one archive, so a path two blobs hold is restored once for each.

### A type that reaches itself is walked with room for its depth

**Decision.** The marker `#[archived_recursive]` is also an adapter, `Roomed<R>`: the field it stands on is written, checked and restored within `R`, a `Room`, which `curios-common` fills with its `recurse` ([Depth is bought with stack](../documentation/design/compilation/depth-is-bought-with-stack-not-with-hand-rolled-frames.md)). The field's archived form is wrapped in a transparent type, so no archive moves by a byte.

**Rationale.** What rkyv derives calls itself a level of the value at a time, over a depth the program sets, and calls nothing of ours between two levels but a field's adapter. Every such recursion passes a marked field, since a type that reaches itself does not compile here without one, so the one place holds them all. Checking is reached through the archived type an adapter names and through nothing else, so that type has a `CheckBytes` of its own, whose trait is `unsafe`: it forwards to the check of the field's archived form, at the address and under the promise it was given.

**Rejected.** A crate under this one that holds `recurse`, which moves its import in some ninety files to spare one trait. The stack's figures stated here as well, which are one owner's. `bytecheck`'s `verify`, which runs once the fields are checked, so after the recursion, and whose trait is `unsafe` as well. One larger segment around each entry point, which moves the depth a term may have and does not take it away. The check run at a depth limit of the library's own, on a segment sized for it, and again at twice the limit where it was too deep: it needs no `unsafe`, and rests on how much stack a level takes, on the words of an error the library keeps private, and on a whole check for each doubling.

### The entry points fix the error type

**Decision.** `to_bytes`, `from_bytes`, `access` and `deserialize` fix rkyv's error type to `Reason`, hand back a `String`, and take rkyv's serializer, validator and deserializer bounds on themselves. `to_bytes` returns rkyv's aligned buffer behind a newtype rather than a `Vec<u8>`.

**Rationale.** Every call site instantiates that generality identically, so it buys nothing and costs each caller a `curios_archive::rkyv::` path. The aligned buffer stays because converting it to a `Vec` would copy every byte of an image that can run to megabytes; the workspace builds rkyv `unaligned`, so an archive is read wherever it lands. `Reason` keeps what refused the archive and none of the fields the refusal passed on its way out: rkyv's own error is a chain as long as the value was deep where debug assertions are on, read and freed by recursion, and holds nothing at all where they are off, which is where the reason is wanted.

### A value some readers never ask for is stored apart and read when asked

**Decision.** `Deferred<T>` holds a value in hand or the bytes it was archived as, and restores it the first time it is read; its holder skips the field in its own archive, stores `Deferred::bytes` where it stores itself, and hands them back through `Deferred::stored` where it is restored. The bytes are a `Bytes`: a run of the buffer they were read from, shared with every other part read from it, or a constant of the executable, borrowed. `joined` lays several parts out behind their lengths and `parted` reads them back as runs of the one buffer, refusing a layout cut short. A value restored from bytes it never changed is stored again as those bytes (`Deferred::as_stored`). `Pooled` restores the parts of one archive through one pool kept for as long as the archive is read, so a node two parts share is restored once.

**Rationale.** A unit is read by more readers than any one compilation is, and each takes a different part: a holder that decodes everything pays for all of them at every opening. Bytes held as a run of their buffer cost a count to keep and nothing to copy, and a part never read is never validated. The pool is what keeps one node for one structure across parts restored at different times, which a term's comparison leans on: its first test is a pointer.

**Rejected.** A part of a shared archive checked where it is read: the library's validator walks from a root and narrows what each pointer may reach to what the pointers before it left, so a node first written for an earlier part is out of range from a later one, and an archive whose parts share is checked whole where it is opened. A checked view held beside the bytes it borrows, for an archive that is no constant: it takes `unsafe`, or an unchecked access after the checked one, which is the same word.
