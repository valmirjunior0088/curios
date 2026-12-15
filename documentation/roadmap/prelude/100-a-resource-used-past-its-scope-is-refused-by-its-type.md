# A resource used past its scope is refused by its type

**Not refined yet.** A wart on a critical path, and one that costs more to mend the longer it stands. Every program that opens a resource or starts a task crosses it: a resource and a task are typed by the scope they are opened into, `File(s)` and `Task(s, A)`, so a value whose type names its scope does not leave it, but a use that reaches a resource some other way is accepted and is met only when it runs. A file read past its scope answers `closed`, and a join of a task its scope cancelled never answers, with nothing at run time to answer it. Whatever design refuses those routes changes what a program writes where it runs `Io`, so each program written against today's types is one more to rewrite: nothing under `curios-prelude-build/std/` or `programs/` takes a route yet, and the types it writes are the cost that grows.

**Its next step is a bounded investigation**: which design refuses the routes below, at what cost to the programs that write an `Io` type. It ends as a decision with its stages, put to the user, or as the reason the run-time answers stay, recorded in the **Rejected** paragraph of [A handle is a reference to what it names](../../design/runtime/a-handle-is-a-reference-to-what-it-names.md). It waits on no other specification, and is taken first among the library's because its cost grows with every program written before it.

## What is missing

Read at `def036d58`.

`Io/scope` and `Try/scope` hand their body a scope, `body: (Io/Scope) -> Io(A)`, and fix `A` at the call, outside the body. A body answering a value whose type names its scope asks for `A := File(s)`, which names a variable `A` cannot see, and is refused: "`s` is bound inside the argument, where `A` is not" (`curios-elab/src/error/display.rs`). That check refuses a file, a reader over it, a record whose type names it, and a box made outside the scope to hold it. It does not see a use whose type names no scope. `Io(A)` does not name the scope it runs in, and `Io/Read(File(s))` is satisfied at every `s`. So a read asks nothing of its scope but its type.

Four routes take a file past its scope. Each program is accepted by `check`, and its read answers `closed` by the decision's rule; none was run:

- **An action that reads it**, returned from the scope: `Try/scope((s) => … Try/pure(Io/read(f, 9)))`, whose answer is an `Io(…)`.
- **A child of an outer scope that reads it**: `Io/Scope/spawn(outer, Try/run(Io/read(f, 9)))` inside the inner scope.
- **A read after a close by hand**: `Io/close(f)` and then `Io/read(f, 9)`, in the scope.
- **The scope stored beside it in a structure**: `struct Held: Type { s: Io/Scope, f: File(s) }` answered from the scope. `Held` names no scope, so it leaves, and `h.f` is read outside.

A task's join is reached the same ways, and waits for ever where its scope cancelled the child before it answered. Two routes are run and wait for ever: a join in a release of a scope that cancelled its child, beside a control whose child answered first and which prints `1`; and a scope that escaped its body and is then spawned into. Three are read from their types and not run: an action that joins, returned from the scope; a child of an outer scope that joins; and a task stored beside its scope in a structure.

## What is known

- **What a stored scope is for.** None of the 121 structures of `curios-prelude-build/std/` holds a scope as a field; an owner passes it as a parameter, as `Tui`'s loop does with `children`. A structure over a scope as its parameter holds what that scope owns and is used inside it, as `Tui/Session(s)` holds a `Tty(s)` and a reader over it. A scope held as a field is what an owner that starts work later would keep, such as a server starting a child for each connection.
- **What naming a scope in `Io` would move.** `Io(` is written 223 times in `curios-prelude-build/std/` outside its tests, 19 in them and 3 in `programs/`, and `Try(Io,` 147 times across the three.
- **Haskell's `runST`** refuses a state thread's reference past it by the check this one is, over a type variable ([Launchbury and Peyton Jones, 1994](https://www.microsoft.com/en-us/research/publication/lazy-functional-state-threads/)).
- **Haskell's monadic regions** name the region in the action's type, so an action that reads a region's file is not answered outside it, and a handle of an outer region is used in an inner one by an ancestor constraint ([`regions`](https://hackage.haskell.org/package/regions-0.11/docs/regions.txt)). A file opened into a region is closed when the region ends, by the region ([`safer-file-handles`](https://hackage.haskell.org/package/safer-file-handles)). That is Kiselyov and Shan's lightweight monadic regions, and Fluet and Morrisett's monadic regions before it.
- **Scala's capture checking** names in a function's type the capabilities it holds, so a closure that holds a file states it ([capture checking](https://scala-lang.org/api/docs/experimental/capture-checking/basics.html)). It is experimental.
- **Effekt treats every function as second-class**, so a capability handed to a computation is not returned or stored as a value ([Brachthäuser, Schuster and Ostermann, OOPSLA 2020](https://ps.informatik.uni-tuebingen.de/publications/brachthaeuser20effects/)). A scope as one could not be held in a structure.
- **OCaml's Eio** answers a use past its switch when it runs ([`switch.ml`](https://ocaml.org/p/eio/1.5/src/eio.core/switch.ml.html)), as Curios does today.
- **Rust** refuses a structure holding a value and a borrow of it, the shape of `Held`.

## Open

- **Which design, or none.** The scope named in `Io`, as regions name it; what a function or an action holds named in its type, as capture checking names it; a scope that is never returned, stored or held by a value that leaves; or the run-time answers kept, with the reason stated in the decision.
- **What a program writes.** Whether the scope an action runs in can be inferred where a program does not name it, so that a signature over one scope reads as it does today, and what a report prints of it.
- **Whether a close by hand stays.** Regions have none, which is how a read past a close is refused; `/std`'s `Io/close` is used where a resource is let go of before its scope ends.
- **What a stored scope may do**: be spawned into, be opened into, or neither, once it has left the body that was handed it.
- **Where the rule lives**: in `/std`'s types alone, as Haskell's regions are a library, or in the checker.
- **Not this specification's**: what a join of a task its scope cancelled answers at run time, where a file answers `closed`. That is a fix that can be taken now.

## Retirement

Retired when the routes above are refused by their types, or when the user decides the run-time answers stay, recorded in the **Rejected** paragraph of the decision.
