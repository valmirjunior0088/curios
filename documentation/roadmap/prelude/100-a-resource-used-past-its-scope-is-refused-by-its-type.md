# A resource used past its scope is refused by its type

**A wart on a critical path, and one that costs more to mend the longer it stands.** A resource and a task are typed by the scope they are opened into, `File(s)` and `Task(s, A)`, so a value whose type names its scope does not leave it. An action names no scope, so a use that reaches the resource another way is accepted, and is met only when it runs. Each program written against today's types is one more to rewrite.

**Its next step is delivery**, stage by stage. It waits on no other specification.

## What is wrong today

Shown by the compiler built from `b154eb799`, each beside a control that uses the resource inside its scope.

- **An action returned from its scope** that reads a file answers `closed` where it is run. One that joins a task has no answer.
- **A child of an outer scope** that reads a file of an inner one answers `closed`. One that joins a task of the inner one has no answer.
- **A scope stored beside what it holds**, `struct Held: Type { s: Io/Scope, f: File(s) }`, names no scope, so it leaves, and the file is read outside.
- **A scope that has ended is still spawned into.** The child never runs, and nothing says so.
- **An action under `!` is refused where its callback's monad names the callback's parameter**, with the monad and the answer left to inference. An action under `!` is elaborated twice, the parameter under a new name each time, and `elaborate_metavar` (`curios-elab/src/elaborate/metavar.rs`) answers a hole's type in the names it was born with.
- **A value that leaves its scope through `Monad/pure` is reported as an ambiguous argument**, where one that leaves through `Io/pure` is told that its scope is bound inside the argument.

## Settled

- **An action's type names the scope it runs in.** `Io/Within(s, A)` is an `Io(A)` run inside `s`, and `Io/In(s)` its monad. `Io/scope` and `Try/scope` take a body of that monad and answer in `Io`. `Io/Scope/inside(o, body)` and `Try/inside(o, body)` open a scope inside `o` and answer in `o`'s.
- **An operation answers in its owner's monad.** A read of a `File(o)` answers in `Io/In(o)`, and `!` carries it into a scope opened inside `o`. An action over nothing a scope holds stays an `Io`.
- **A scope outlives those opened inside it, by depth.** `Io/Scope/Outlives(a, b)` is `Holds(a.depth <= b.depth)`, so the elaborator proves it through any number of scopes, and no witness is searched for or written.
- **A release runs in its scope's monad**, so it may use what was opened before it.
- **A stream's witness names the monad it is read in**, `Io/Read/On`: `Io` for a standard stream, its scope's for a resource. `both`, `all`, `select` and `timeout` are one function each, over `Io/Base`.
- **A test run in a scope is a `Test/Within(s, A)`.** `Test` itself cannot be generic over its monad, its `perform` being strictly positive only over a known one.
- **The rule is the library's.** Neither checker gains one.

## What stays a run-time answer

- **A read after a close by hand** answers `closed`. To refuse it takes a handle used once, which [A wait is a suspension, and only the host waits](../../design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md) turns down.
- **A join of a child its scope cancelled** answers `none`, and is reached from a release of that scope alone.
- **A depth taken on purpose.** A function can read a scope's depth off a proof, compare two scopes that do not nest, and use one's file in the other. It answers `closed`. Hiding the depth would end the proofs the elaborator finds.

## Stages

1. **The compiler takes a scope's body as it is written.** A hole's type is read where it stands, and a value leaving through `Monad/pure` is told of its scope. Check: the refused program runs, and both ways of leaving get one report.
2. **A scope's body is typed by its scope.** The types above, the combinators over `Io/Base`, and `Test/Within`. Check: the library and the program tests pass, with operations still answering in `Io`.
3. **Scopes and tasks.** `spawn`, `join`, `join_all` and `defer` answer in their scope's monad. Check: the three routes of a join, and a stored scope spawned into, are each refused beside a control.
4. **Streams, files and the network.** `Io/Read`, `Io/Write`, `Io/Finish`, `Reader`, `File`, `fs/temp_dir`, `Socket`, `Listener` and `http`. Check: the three routes of a file are each refused beside a control, and a caller of `http/serve` writes what it did.
5. **Terminals, serial ports and child processes.** `Tty`, `Serial`, `Proc/Child` and `Tui`. Check: each is refused past its scope beside a control.

## Verification and retirement

It retires when each route is refused by a test beside its control. It restates [A wait is a suspension, and only the host waits](../../design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md), whose rejection of this design goes, [A handle is a reference to what it names](../../design/runtime/a-handle-is-a-reference-to-what-it-names.md), and the example of [the language reference](../../language.md).
