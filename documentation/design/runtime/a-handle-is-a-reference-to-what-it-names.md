# A handle is a reference to what it names

**Decision.** A `Handle` is a reference to the resource it names. A standard stream is the i31 `0`, `1` or `2`, which a program writes as a constant; every other handle is a reference its host makes; and null is no handle: the padding a failed row answers, and how the `none` of an option of one crosses. Each crosses as `anyref`, the type every value of a program already has, so a program holds a handle as it holds any value and no instruction is emitted for one. `/sys/Handle` is the three constants and no operation: no program makes a handle or compares two.

The resource is in the reference, with what its writes still hold: natively an `Arc` of its state, in a page an object whose state is private to the harness. `curios-abi`'s `Handle` names no wasm value (`Stdin`, `Stdout`, `Stderr` or an `Arc<dyn Any + Send + Sync>`), so the table of rows and every host stay free of the engine, and each host reads its own resource out of one and refuses another's. An adapter refuses an operand that is none of these, an object the program made among them, as it refuses any operand that is no value of its type ([A host operation is a foreign declaration whose types are its whole contract](a-host-operation-is-a-foreign-declaration-whose-types-are-its-whole-contract.md)).

A handle is closed by its close, which lets go of the resource at once: the reference then holds nothing and answers `closed`, which tells a handle used after its close from a path that names nothing. The type of a resource names the scope it is opened into, `File(s)`, and so does the type of every action over it, so neither leaves the scope ([A wait is a suspension, and only the host waits](../prelude/a-wait-is-a-suspension-and-only-the-host-waits.md)). A handle no value of the program reaches is let go of where a collection finds it, and its resource with it. What closes a resource at a stated time is the scope it is opened into ([A wait is a suspension, and only the host waits](../prelude/a-wait-is-a-suspension-and-only-the-host-waits.md)).

**Rationale.**

- **A reference in error opens nothing.** No counter makes one and no table finds one, so none is ever used for a second resource, and a value that is no handle is refused where a number that is none names whatever resource has it.
- **A reference has one spelling.** A number spelled in bytes has many, and a rule of its own has to keep a padded or an empty one from naming a standard stream.
- **A program's values are references already**, so a handle takes no carrier of its own, no copy as it crosses and nothing emitted where it is held.
- **A resource's type names its scope, since a check already there then keeps it inside.** A scope's body may not answer a type that names the scope, the rule `runST` keeps a reference in its thread by, and the scope in a resource's type costs a function that takes one an implicit parameter, `(@s: Io/Scope, f: File(s))`, and a lambda nothing. An action over the resource names the scope too, so a use of it that would leave, answered from the scope, spawned into an outer one or reached through a scope stored beside it, is refused before the program runs as the resource is, and a failure no type rules out, a peer's reset or a close by hand, stays a value read where the call answers.
- **Letting go of what nothing reaches changes nothing a program reads.** A handle no value reaches is used by no step, so no host keeps a list of what is open. A peer sees such a resource close at no stated time, which is why a scope, and never a collection, is what a program closes by.

**Rejected.**

- **A 64-bit number from a counter that stops rather than wraps**, which names no resource twice and leaves nothing for a collection, but finds its resource through a table, so a number in error names another resource.
- **The token's bytes**, one handle in many spellings; **a slot and a generation**, the number and the table kept and a slot reused once its generations run out; **a 32-bit counter**, which four billion handles exhaust; **a reference that holds a number of a table**, the two together.
- **A list of every open resource**, kept so that one let go of unclosed stays open until its host ends: work at every open and close to keep a leak.
- **A collection as what closes a resource a program still means to close**, which closes it at no stated time.
