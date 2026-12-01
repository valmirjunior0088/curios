# A type that crosses states how it crosses once

**Not refined yet.** This is a wart on a critical path: every call a program makes of its native host crosses it. A Rust type that crosses, as `u64` or `Vec<u8>` does, states the wire type it crosses as apart from the code that reads or writes it, and nothing holds the two to each other. [How a wire type crosses is stated once](../../../curios-abi/README.md#how-a-wire-type-crosses-is-stated-once), in `WireType::carrier`, so that each end's mapping is held to it by the compiler; the adapter's reading and writing are held to it by nothing. No value crosses wrongly by it today: read one by one at `baf34d4a5`, each implementation reads or writes what it states.

**Its next step is a bounded investigation.** Can each type that crosses state its wire type and its raw form once, with one piece of code reading and writing each raw form and the compiler holding the raw form to `WireType::carrier`? It ends in a design with its stages, or in what keeps the two from being stated once.

## What is wrong today

- **A type states its crossing twice.** `Lift::shape` (`curios-native/src/lift.rs`) names the wire types that `Lift::lift` then reads by a `Val` accessor chosen by hand, and `Lower::shape` (`curios-native/src/lower.rs`) those that `Lower::lower` writes by a `Val` variant, and for an array an allocator, chosen by hand. Beside those of `()` and of tuples, there are 18 implementations of the one and 13 of the other.
- **The link holds only what is stated.** `answering` (`curios-native/src/engine.rs`) compares an answer's `shape`s with the row. `every_host_answer_crosses_as_its_row` (`curios-native/src/engine/tests.rs`) links every host row and calls none, where its comment says it checks that "the row's operand and reply types lift and lower as its wire signature says". A type read otherwise than it states is met only by a test that sends a value of it across, as `curios/src/tests/host/net.rs` does of several. Which types no test sends is not known.
- **A disagreement is a panic, a refused call or a wrong value.** A number read by another number's accessor panics inside the call, where [`curios-native`'s README](../../../curios-native/README.md#an-answer-is-held-to-the-declaration-it-is-linked-to-and-a-violation-refuses-the-call) says "nothing panics the embedding process". A reply of another Wasm type is refused by Wasmtime as the call returns (`store_untyped_results`, its `func.rs`, 50.0.0). Two types of one carrier, as `Nat` and `Int` are, cross as each other unseen.
- **A wire type is stated elsewhere again.** `WireOperand::WIRE` (`curios-abi/src/host/crossing.rs`) states it for 13 operand types, which the link holds to `Lift::shape` for each a host row takes; `Element::LEAF` (`lift.rs`) for the five that a list or an option holds; and `filled` (`lower.rs`) chooses by hand what fills each wire type where a reply comes later.

## Known

- **A sketch, not prototyped.** Each type states its wire type and its raw form once: an `i32`, an `i64`, an `f64`, a reference, or an array and which one. It states beside them how it is made from that form and becomes it. One piece of code reads each raw form from a `Val` and writes it to one, and a type whose raw form is not its wire type's `carrier`, the kind of array included, does not compile. Every import stays defined by `Linker::func_new` at the type its declaration gives it, so neither an import nor the guest changes.
- **What that does not hold.** `Nat` and `Int` share a raw form, as `Bool` and `Byte` do, so a type that states one and converts as the other still compiles. That is a test's, of values at the edges of each range: a `Nat` past the largest `Int`, a negative `Int`, and a word past a `Bool`'s or a `Byte`'s.
- **What goes through it.** The host's rows and an embedder's closures (`ForeignBindings`) are answered through `Lift` and `Lower`. A module's row takes its operands from the guest and hands back its answers through them too, by each `Crossing` (`curios-native/src/plugin.rs`), whose core types `Row::of` holds to the module's export.
- **Linking a row typed is no part of it.** [A row is linked at the types it states](200-a-row-is-linked-at-the-types-it-states.md) weighs that. It tells apart neither two types of one carrier nor two kinds of array, and it leaves a module's answers untyped, so what is wrong here stands whatever is chosen there.

## Open

- Whether `WireOperand` in `curios-abi` is the one statement of a type's wire type, which `curios-native` adds the raw form to, or is read off another.
- How a list and an option are stated from what they hold, where a `Vec<u8>` is a `Bytes` and not a list, and an option of a scalar crosses as a list of one.
- Whether `filled` reads its filler off the raw form, where a handle and an option are filled with null.
- What peers do, which is not surveyed.

## Verification and retirement

A type whose stated raw form disagrees with its wire type's carrier does not compile, shown by one made to disagree. Each type that crosses is sent both ways, where it crosses both, at the edges of its range. `every_host_answer_crosses_as_its_row` says what it checks. `wonder --stage wasm` prints the same imports, and no call takes longer on the bench's `host_boundary` loops. The specification is retired with `curios-native`'s README stating where a type's crossing is stated and what holds it.
